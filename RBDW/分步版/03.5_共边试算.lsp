;; Command source: src/cad/rbdw/checkpoint_035.lsp

(defun rbdwcp:floor (value / truncated)
  (setq truncated (fix value))
  (if (< value truncated) (1- truncated) truncated))

(defun rbdwcp:round-span (lo hi ref step / tolerance)
  (if (null ref) (setq ref lo))
  ;; Allow for small coordinate discrepancies between old dimension anchors and frame geometry.
  (setq tolerance (min 1e-6 (/ 1e-5 step)))
  (list (+ ref (* step (rbdwcp:floor (+ (/ (- lo ref) step) tolerance))))
        (- ref (* step (rbdwcp:floor (+ (/ (- ref hi) step) tolerance))))))

(defun rbdwcp:interval (box dir limits / other)
  (setq other (- 1 dir))
  (if (= dir 0) (list (car limits) (nth other box) (cadr limits) (nth (+ other 2) box))
    (list (nth other box) (car limits) (nth (+ other 2) box) (cadr limits))))

(defun rbdwcp:along (box dir)
  (list (nth dir box) (nth (+ dir 2) box)))

(defun rbdwcp:overlap-p (a b)
  (and (> (- (min (nth 2 a) (nth 2 b)) (max (car a) (car b))) 1e-6)
       (> (- (min (nth 3 a) (nth 3 b)) (max (cadr a) (cadr b))) 1e-6)))

(defun rbdwcp:record-key (record)
  (list (nth 4 record) (nth 5 record)))

(defun rbdwcp:diameter (record)
  (cdr (assoc 1070 (cdr (assoc "RB09" (cdr (assoc -3 (nth 6 record))))))))

(defun rbdwcp:available-p (record box states except)
  (not (vl-some '(lambda (state)
    (and (not (member (caar state) except)) (equal (nth 4 (car state)) (nth 4 record))
         (vl-some '(lambda (other) (rbdwcp:overlap-p box other)) (cadr state)))) states)))

(defun rbdwcp:crop-band (record current candidate peer step width split / dir cross old-range high-range weak-range
    sign near outer seam cut band-axis strong-axis weak-axis blue rest trimmed ref)
  (setq dir (nth 2 record) cross (- 1 dir)
        old-range (rbdwcp:along current cross) high-range (rbdwcp:along candidate cross)
        weak-range (rbdwcp:along peer cross)
        strong-axis (rbdwcp:along candidate dir) weak-axis (rbdwcp:along peer dir)
        sign (cond ((equal (cadr old-range) (car weak-range) 1e-6) 1.0)
                   ((equal (car old-range) (cadr weak-range) 1e-6) -1.0)))
  (if (and sign (> (- (min (cadr strong-axis) (cadr weak-axis))
                        (max (car strong-axis) (car weak-axis))) 1e-6))
    (progn
      (if (> sign 0.0)
        (setq near (cadr high-range) outer (car high-range)
              seam (car weak-range) cut (cadr weak-range))
        (setq near (car high-range) outer (cadr high-range)
              seam (cadr weak-range) cut (car weak-range)))
      (if (and (> (* sign (- near seam)) 1e-6) (> (* sign (- cut near)) 1e-6))
        (progn
          (setq trimmed (rbdwcp:interval peer cross (list (min near cut) (max near cut))))
          (if (and (<= (car strong-axis) (+ (car weak-axis) 1e-6))
                   (>= (cadr strong-axis) (- (cadr weak-axis) 1e-6)))
            (list (list candidate) trimmed)
            (if split
              (progn
              ;; Measure the split from the rounded outer edge to keep the accepted width and offset.
              (setq ref (car (nth dir (nth 7 record)))
                    band-axis (rbdwcp:round-span (min (car strong-axis) (car weak-axis))
                                (max (cadr strong-axis) (cadr weak-axis)) ref step)
                    cut (if (> sign 0.0) (max outer (- near width)) (min outer (+ near width)))
                    ;; A short remainder on the recipient's own side is part of the same elongated band.
                    cut (if (< (abs (- cut outer)) (- 500.0 1e-6)) outer cut)
                    blue (rbdwcp:interval (rbdwcp:interval candidate dir band-axis) cross
                           (list (min near cut) (max near cut))))
              ;; The wide band must reach the entire corner taken from the weak rectangle.
              (if (>= (* sign (- seam cut)) -1e-6)
                (progn
                  (if (> (abs (- cut outer)) 1e-6)
                    (setq rest (rbdwcp:interval candidate cross (list (min cut outer) (max cut outer)))))
                  (list (if rest (list blue rest) (list blue)) trimmed T)))))))))))

(defun rbdwcp:round-size (size step)
  (* step (- (rbdwcp:floor (+ (- (/ size step)) (min 1e-6 (/ 1e-5 step)))))))

(defun rbdwcp:round-tail (limits original step / size rounded)
  ;; Move only the outside edge; the boundary handed over by the priority block stays fixed.
  (setq size (- (cadr limits) (car limits))
        rounded (rbdwcp:round-size size step))
  (cond
    ((equal size rounded 1e-5) limits)
    ((and (not (equal (car limits) (car original) 1e-6))
          (equal (cadr limits) (cadr original) 1e-6))
      (list (car limits) (+ (car limits) rounded)))
    ((and (equal (car limits) (car original) 1e-6)
          (not (equal (cadr limits) (cadr original) 1e-6)))
      (list (- (cadr limits) rounded) (cadr limits)))
    (T limits)))

(defun rbdwcp:round-remaining (limits original ref step / rounded lo hi near)
  ;; A prior stronger block has already taken the removed strip. Keep the remaining outer edge.
  (if (not (equal limits original 1e-6))
    limits
    (progn
      (setq lo (car limits) hi (cadr limits)
            rounded (rbdwcp:round-span lo hi ref step))
      (cond
        ((and ref (< ref (- lo 1e-5)))
          (setq near (min lo (car rounded))
                rounded (list near (+ near (rbdwcp:round-size (- hi near) step)))))
        ((and ref (> ref (+ hi 1e-5)))
          (setq near (max hi (cadr rounded))
                rounded (list (- near (rbdwcp:round-size (- near lo) step)) near))))
      (mapcar '(lambda (value proposed) (if (equal value proposed 1e-5) value proposed))
              limits rounded))))

(defun rbdwcp:repair-fixed (state states axis step / record limits low high original candidate peer box)
  ;; Recheck a remainder saved by the preceding trial version, without moving its shared boundary.
  (setq record (car state) limits (rbdwcp:along (caadr state) axis))
  (foreach peer states
    (if (and (not (eq (car peer) record))
             (equal (rbdwcp:record-key record) (rbdwcp:record-key (car peer)))
             (numberp (nth 3 (car peer))) (numberp (rbdwcp:diameter (car peer)))
             (>= (rbdwcp:diameter (car peer)) (rbdwcp:diameter record))
             (>= (nth 3 (car peer)) (- (nth 3 record) 1e-8)))
      (foreach box (cadr peer)
        (if (> (- (min (nth (+ (- 1 axis) 2) box) (nth (+ (- 1 axis) 2) (caadr state)))
                  (max (nth (- 1 axis) box) (nth (- 1 axis) (caadr state)))) 1e-6)
          (cond ((equal (nth (+ axis 2) box) (car limits) 1e-6) (setq low T))
                ((equal (nth axis box) (cadr limits) 1e-6) (setq high T)))))))
  (cond
    ((and low (not high)) (setq original (list (- (car limits) step) (cadr limits))))
    ((and high (not low)) (setq original (list (car limits) (+ (cadr limits) step)))))
  (if original
    (progn
      (setq candidate (rbdwcp:interval (caadr state) axis (rbdwcp:round-tail limits original step)))
      (if (rbdwcp:available-p record candidate states (list (car record))) candidate))))

(defun rbdwcp:scope-bounded-p (record box step / cross original proposed axis)
  (setq cross (- 1 (nth 2 record)) original (rbdwcp:along (nth 1 record) cross)
        proposed (rbdwcp:along box cross) axis (car (nth cross (nth 7 record))))
  (vl-every '(lambda (a b)
    (and (<= (abs (- a b)) (+ step 1e-5))
         (or (not (equal a axis 1e-5)) (equal a b 1e-5)))) original proposed))

(defun rbdwcp:scope-compatible-p (record other step / cross a b value)
  (setq cross (- 1 (nth 2 record)) a (car (nth cross (nth 7 record)))
        b (car (nth cross (nth 7 other))))
  (or (null a) (null b)
      (progn (setq value (/ (- a b) step))
        (equal value (float (rbdwcp:floor (+ value 0.5))) 1e-6))))

(defun rbdwcp:scope-take (record current candidate peer step width / other dir stronger)
  (setq other (car peer) dir (nth 2 record)
        stronger (> (nth 3 record) (+ (nth 3 other) 1e-8)))
  (if (and (equal (rbdwcp:record-key record) (rbdwcp:record-key other))
           (>= (rbdwcp:diameter record) (rbdwcp:diameter other))
           (or stronger (equal (nth 3 record) (nth 3 other) 1e-8))
           (rbdwcp:scope-compatible-p record other step)
           (= 1 (length (cadr peer))) (not (nth 2 peer))
           (not (rbdwcp:overlap-p current (caadr peer))))
    (rbdwcp:crop-band record current candidate (caadr peer) step width
      (or stronger
          (> (- (nth (+ dir 2) (nth 1 record)) (nth dir (nth 1 record)))
             (+ (- (nth (+ dir 2) (nth 1 other)) (nth dir (nth 1 other))) 1e-6))))))

(defun rbdwcp:scope-opposite (state candidate states eligible finished visited step width /
    record current cross group ref peer other box option proposed handover remaining limits ids)
  ;; A remainder already trimmed on one side may have a stronger taker at its other edge.
  (setq record (car state) current (caadr state) cross (- 1 (nth 2 record))
        group (nth cross (nth 7 record)) ref (car group))
  (vl-some '(lambda (other)
    (if (and (not (member other finished)) (not (member other visited))
             (equal (rbdwcp:record-key record) (rbdwcp:record-key other))
             (> (nth 3 other) (+ (nth 3 record) 1e-8))
             (setq peer (assoc other states))
             (= 1 (length (cadr peer))) (not (nth 2 peer))
             (setq box (caadr peer)) (rbdwcp:overlap-p candidate box)
             (setq option (rbdwcp:scope-option peer states step) proposed (car option))
             (rbdwcp:scope-bounded-p other proposed step)
             (setq handover (rbdwcp:scope-take other box proposed state step width))
             (not (nth 2 handover))
             (setq remaining (cadr handover) limits (rbdwcp:along remaining cross))
             (rbdwcp:scope-bounded-p record remaining step)
             (rbdwcp:whole-step-p (- (cadr limits) (car limits)) step)
             (or (not ref)
                 (vl-every '(lambda (edge) (rbdwcp:whole-step-p (- edge ref) step)) limits))
             (setq ids (list (car record) (car other)))
             (rbdwcp:available-p other proposed states ids)
             (rbdwcp:available-p record remaining states ids)
             (not (rbdwcp:overlap-p proposed remaining)))
      (list (subst (list other (list proposed) nil (nth 3 peer)) peer
              (subst (list record (list remaining) nil (nth 3 state)) state states))
            0 1))) eligible))

(defun rbdwcp:contains-box-p (outer inner)
  (and (<= (- (car outer) 1e-6) (car inner)) (<= (- (cadr outer) 1e-6) (cadr inner))
       (>= (+ (nth 2 outer) 1e-6) (nth 2 inner)) (>= (+ (nth 3 outer) 1e-6) (nth 3 inner))))

(defun rbdwcp:strip-spacing (record)
  (cdr (assoc 1040 (cdr (assoc "RB09" (cdr (assoc -3 (nth 6 record))))))))

(defun rbdwcp:covers-strip-p (record boxes strip / spacing)
  (and (nth 9 strip) (not (nth 9 record))
       (equal (rbdwcp:record-key record) (rbdwcp:record-key strip))
       (= (nth 2 record) (nth 2 strip))
       (numberp (rbdwcp:diameter record)) (>= (rbdwcp:diameter record) (rbdwcp:diameter strip))
       (numberp (setq spacing (rbdwcp:strip-spacing record)))
       (<= spacing (+ (rbdwcp:strip-spacing strip) 1e-8))
       (vl-some '(lambda (box) (rbdwcp:contains-box-p box (nth 1 strip))) boxes)))

(defun rbdwcp:resolved-strip-p (strip states / state)
  (and (nth 9 strip) (setq state (assoc strip states)) (null (cadr state))
       (vl-some '(lambda (other) (rbdwcp:covers-strip-p (car other) (cadr other) strip)) states)))

(defun rbdwcp:invalid-strip-transfer-p (states)
  (vl-some '(lambda (state)
    (and (nth 9 (car state)) (null (cadr state)) (not (rbdwcp:resolved-strip-p (car state) states)))) states))

(defun rbdwcp:scope-joint (state candidate states eligible finished visited step width /
    record current cross hits peer other result ids remaining staged answer viable direct
    pending boxes blue total paired item blocked)
  (setq record (car state) current (caadr state) cross (- 1 (nth 2 record)))
  (cond
    ((not (rbdwcp:scope-bounded-p record candidate step)) nil)
    ((equal current candidate 1e-6) (list states 0 0))
    ((rbdwcp:available-p record candidate states (list (car record)))
      (list (subst (list record (list candidate) (nth 2 state) (nth 3 state)) state states) 0 0))
    (T
      (setq hits (vl-remove-if-not '(lambda (row)
        (and (not (eq (car row) record)) (equal (nth 4 record) (nth 4 (car row)))
             (not (nth 9 (car row)))
             (vl-some '(lambda (box) (rbdwcp:overlap-p candidate box)) (cadr row)))) states)
            hits (vl-sort hits '(lambda (a b) (rbdwcp:before-p (car a) (car b))))
            direct (mapcar 'car hits) ids (cons (car record) (mapcar 'car direct))
            viable T boxes (list candidate) staged states total 0 paired 0)
      ;; Stage all adjacent transfers before any remainder is allowed to expand.
      (foreach peer hits
        (if viable
          (progn
            (setq other (car peer))
            (if (and (member other eligible) (not (member other finished)) (not (member other visited))
                     (setq result (rbdwcp:scope-take record current candidate peer step width))
                     (rbdwcp:scope-bounded-p other (cadr result) step)
                     (not (and blue (nth 2 result))))
              (progn
                (if (nth 2 result) (setq blue T boxes (car result) total 1))
                (setq remaining (rbdwcp:interval (cadr result) cross
                       (rbdwcp:round-tail (rbdwcp:along (cadr result) cross)
                                         (rbdwcp:along (caadr peer) cross) step))
                      pending (cons (list other remaining) pending)
                      staged (subst (list other (list (cadr result)) nil
                                      (logior (cond ((nth 3 peer)) (0)) (lsh 1 cross))) peer staged)))
              (setq viable nil)))))
      ;; A passive strip only leaves the plan if a complete recipient box takes it over.
      (if viable
        (foreach peer staged
          (if (and (= 1 (length (cadr peer))) (rbdwcp:covers-strip-p record boxes (car peer)))
            (setq ids (cons (caar peer) ids)
                  staged (subst (list (car peer) nil nil (nth 3 peer)) peer staged)))))
      (if (and viable
               (vl-every '(lambda (box) (rbdwcp:available-p record box states ids)) boxes)
               (not (vl-some '(lambda (peer)
                 (vl-some '(lambda (box) (rbdwcp:overlap-p box (caadr (assoc peer staged)))) boxes)) direct)))
        (progn
          (setq staged (subst (list record boxes blue (nth 3 state)) state staged))
          (setq blocked (append direct finished))
          (foreach item (reverse pending)
            (if viable
              (if (setq answer
                    (cond
                      ((rbdwcp:scope-joint (assoc (car item) staged) (cadr item) staged
                         eligible blocked (cons record visited) step width))
                      ((rbdwcp:scope-opposite (assoc (car item) staged) (cadr item) staged
                         eligible blocked (cons record visited) step width))))
                (setq staged (car answer) total (+ total (cadr answer)) paired (+ paired (caddr answer)))
                (setq viable nil))))
          (if viable (list staged total paired)))))))

(defun rbdwcp:whole-step-p (value step / units)
  (setq units (/ value step))
  (equal units (float (rbdwcp:floor (+ units 0.5))) 1e-6))

(defun rbdwcp:scope-away (record current candidate states step / cross limits ref size peer box low high)
  (setq cross (- 1 (nth 2 record)) limits (rbdwcp:along current cross)
        ref (car (nth cross (nth 7 record)))
        size (rbdwcp:round-size (- (cadr limits) (car limits)) step))
  (if (and (not (equal size (- (cadr limits) (car limits)) 1e-5))
           (or (not ref) (< ref (car limits)) (> ref (cadr limits))))
    (progn
      (foreach peer states
        (if (and (equal (nth 4 record) (nth 4 (car peer)))
                 (numberp (nth 3 (car peer))) (> (nth 3 (car peer)) (+ (nth 3 record) 1e-8)))
          (foreach box (cadr peer)
            (if (rbdwcp:overlap-p candidate box)
              (cond ((equal (nth (+ cross 2) box) (car limits) 1e-6) (setq low T))
                    ((equal (nth cross box) (cadr limits) 1e-6) (setq high T)))))))
      (cond ((and low (not high))
             (rbdwcp:interval current cross (list (car limits) (+ (car limits) size))))
            ((and high (not low))
             (rbdwcp:interval current cross (list (- (cadr limits) size) (cadr limits))))))))

(defun rbdwcp:scope-option (state states step / record cross limits current fixed group candidate)
  (setq record (car state) cross (- 1 (nth 2 record)) group (nth cross (nth 7 record))
        current (caadr state) limits (rbdwcp:along current cross)
        fixed (/= 0 (logand (lsh 1 cross) (cond ((nth 3 state)) (0)))))
  (if (and (= 1 (length (cadr state))) group (not (nth 4 group)))
    (progn
      (setq candidate
        (cond
          ((and fixed (rbdwcp:whole-step-p (- (cadr limits) (car limits)) step)) current)
          (fixed (rbdwcp:repair-fixed state states cross step))
          (T (rbdwcp:interval current cross
               (rbdwcp:round-remaining limits (rbdwcp:along (nth 1 record) cross) (car group) step)))))
      (list candidate fixed group))))

(defun rbdwcp:plan-scope (states ordered step width / record state cross dims current limits option
    candidate result bands kept finished fixed alternate held paired initial)
  (setq initial states bands 0 kept 0 paired 0)
  ;; Phase 2 is transactional in scope only. Failure cannot undo the accepted bar lengths.
  (foreach record ordered
    (setq state (assoc record states) cross (- 1 (nth 2 record)))
    (if (setq option (rbdwcp:scope-option state states step))
      (progn
        (setq current (caadr state) limits (rbdwcp:along current cross)
              candidate (car option) fixed (cadr option) dims (caddr option))
        (setq result (if candidate
          (rbdwcp:scope-joint state candidate states ordered finished nil step width)))
        (if (and (null result) candidate (not fixed)
                 (setq alternate (rbdwcp:scope-away record current candidate states step))
                 (setq result (rbdwcp:scope-joint state alternate states ordered finished nil step width)))
          (princ "\n共边已保留，余宽从另一侧补足。定位按实际边界标注。"))
        (if (and (null result) (null (car dims)) (not fixed))
          (setq candidate (rbdwcp:interval current cross
                            (rbdwcp:round-span (car limits) (cadr limits) (cadr limits) step))
                result (rbdwcp:scope-joint state candidate states ordered finished nil step width)))
        (if result
          (setq states (car result) bands (+ bands (cadr result)) paired (+ paired (caddr result)))
          (progn
            (setq kept (1+ kept) held (cons record held))
            (princ (strcat "\n共边范围试算受阻，保留该方向，已通过的筋长保持；左下 "
              (rtos (car current) 2 3) "," (rtos (cadr current) 2 3) "。"))))))
    (setq finished (cons record finished)))
  (if (rbdwcp:invalid-strip-transfer-p states)
    (progn
      (princ "\n后续共边调整无法保持窄条完整覆盖，按保留窄条重新试算。")
      (rbdwcp:plan-scope
        (mapcar '(lambda (entry)
          (if (nth 9 (car entry))
            (cons (reverse (cdr (reverse (car entry)))) (cdr entry))
            entry)) initial)
        ordered step width))
    (list states bands kept held paired)))

(defun rbdwcp:before-p (a b / a-length b-length)
  (setq a-length (- (nth (+ (nth 2 a) 2) (nth 1 a)) (nth (nth 2 a) (nth 1 a)))
        b-length (- (nth (+ (nth 2 b) 2) (nth 1 b)) (nth (nth 2 b) (nth 1 b))))
  (cond ((not (equal (nth 3 a) (nth 3 b) 1e-8)) (> (nth 3 a) (nth 3 b)))
        ((not (equal a-length b-length 1e-6)) (> a-length b-length))
        (T (< (cdr (assoc 5 (nth 6 a))) (cdr (assoc 5 (nth 6 b)))))))

(defun rbdwcp:check-box (box / x y pad-x pad-y)
  (setq x (- (nth 2 box) (car box)) y (- (nth 3 box) (cadr box))
        pad-x (max 75.0 (/ (- 300.0 x) 2.0)) pad-y (max 75.0 (/ (- 300.0 y) 2.0)))
  (list (- (car box) pad-x) (- (cadr box) pad-y)
        (+ (nth 2 box) pad-x) (+ (nth 3 box) pad-y)))

(defun rbdw:rounding-drawing-p (state)
  (and state (equal (car state) (getvar "DWGPREFIX")) (equal (cadr state) (getvar "DWGNAME"))))

(defun rbdwcp:box-sizes (box dir)
  (strcat "筋长 " (rtos (- (nth (+ dir 2) box) (nth dir box)) 2 3)
    "，布筋范围 " (rtos (- (nth (- 3 dir) box) (nth (- 1 dir) box)) 2 3)))

(defun rbdwcp:preview-clear (/ items index)
  (setq items (ssget "_X" '((0 . "LWPOLYLINE") (8 . "RBDW-PREVIEW")
                           (410 . "Model") (-3 ("RBDW-PREVIEW")))) index 0)
  (repeat (if items (sslength items) 0)
    (entdel (ssname items index))
    (setq index (1+ index)))
  (redraw))

(defun rbdwcp:preview-box (box color / x1 y1 x2 y2)
  (if (not (tblsearch "LAYER" "RBDW-PREVIEW"))
    (entmake '((0 . "LAYER") (100 . "AcDbSymbolTableRecord") (100 . "AcDbLayerTableRecord")
               (2 . "RBDW-PREVIEW") (70 . 0) (62 . 4) (6 . "Continuous") (290 . 0))))
  (regapp "RBDW-PREVIEW")
  (setq x1 (car box) y1 (cadr box) x2 (caddr box) y2 (cadddr box))
  (entmakex (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") '(8 . "RBDW-PREVIEW")
              (cons 62 color) '(100 . "AcDbPolyline") '(90 . 4) '(70 . 1)
              (list 10 x1 y1) (list 10 x2 y1) (list 10 x2 y2) (list 10 x1 y2)
              '(-3 ("RBDW-PREVIEW" (1000 . "CHECKPOINT"))))))

(defun rbdwcp:ready-p (stage / previous)
  (cond
    ((<= (getvar "CVPORT") 1)
      (princ "\n请在模型空间运行细分步骤。") nil)
    ((not (rbdw:rounding-drawing-p *rbdwcp-session*))
      (princ "\n请先运行 RBDW031，读取本图的范围和参考轴。") nil)
    ((< *rbdwcp-stage* stage)
      (setq previous (itoa (+ 31 *rbdwcp-stage*)))
      (princ (strcat "\n请先完成 RBDW0" previous "。")) nil)
    (T T)))

(defun rbdwcp:show-result (states held / state record old boxes box)
  (rbdwcp:preview-clear)
  (foreach state states
    (setq record (car state) old (nth 1 record) boxes (cadr state))
    (if (nth 8 record)
      (progn
        (if (not (equal (list old) boxes 1e-6))
          (progn
            (rbdwcp:preview-box old 6)
            (princ (strcat "\n" (cdr (assoc 5 (nth 6 record))) " 原 "
              (rbdwcp:box-sizes old (nth 2 record)) "。"))))
        (foreach box boxes
          (rbdwcp:preview-box box (if (member record held) 2 4))
          (if (not (equal box old 1e-6))
            (princ (strcat "\n  本步结果 " (rbdwcp:box-sizes box (nth 2 record)) "。")))))))
  (princ "\n青色是本步范围，洋红是改动前，黄色是受阻保留。"))

(defun c:RBDW035 (/ input step states pending remaining item)
  (if (rbdwcp:ready-p 4)
    (progn
      (setq input (nth 5 *rbdwcp-session*) step (nth 3 *rbdwcp-session*)
            *rbdwcp-scopes* (rbdwcp:plan-scope (car *rbdwcp-aligned*) (cadr input) step (nth 4 *rbdwcp-session*))
            *rbdwcp-stage* 5)
      (setq states (car *rbdwcp-scopes*) pending (nth 5 input)
            remaining (vl-remove-if '(lambda (strip) (rbdwcp:resolved-strip-p strip states)) pending))
      (rbdwcp:show-result states (nth 3 *rbdwcp-scopes*))
      (foreach item remaining (rbdwcp:preview-box (rbdwcp:check-box (nth 1 item)) 6))
      (if pending
        (princ (strcat "\n03.5 窄条完整接手 "
          (itoa (- (length pending) (length remaining))) " 块，保留待核 " (itoa (length remaining)) " 块。")))
      (princ (strcat "\n03.5 共边试算，局部加长 " (itoa (cadr *rbdwcp-scopes*))
        " 处，双侧联合取整 " (itoa (nth 4 *rbdwcp-scopes*))
        " 处，范围保留 " (itoa (caddr *rbdwcp-scopes*)) " 项。确认后 RBDW036 出图。"))))
  (princ))

(defun c:RBDWPREVIEWCLEAR ()
  (rbdwcp:preview-clear)
  (princ "\n已清除本图的 RBDW 预览框。")
  (princ))

(princ "\n已加载 03.5_共边试算。命令 RBDW035。") (princ)