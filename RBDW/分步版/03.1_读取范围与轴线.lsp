;; Command source: src/cad/rbdw/checkpoint_031.lsp

(defun rbdw:bounds (points / xs ys)
  (setq xs (mapcar 'car points) ys (mapcar 'cadr points))
  (list (apply 'min xs) (apply 'min ys) (apply 'max xs) (apply 'max ys)))

(defun rbdw:inside (box point)
  (and (<= (car box) (car point) (nth 2 box))
       (<= (cadr box) (cadr point) (nth 3 box))))

(defun rbdw:vertices (data / row points)
  (foreach row data (if (= (car row) 10) (setq points (cons (cdr row) points))))
  (reverse points))

(defun rbdw:flat-polyline (data)
  (and (or (null (assoc 210 data)) (equal (cdr (assoc 210 data)) '(0.0 0.0 1.0) 1e-8))
       (or (null (assoc 38 data)) (equal (cdr (assoc 38 data)) 0.0 1e-8))
       (not (vl-some '(lambda (row) (and (= (car row) 42) (/= (cdr row) 0.0))) data))))

(defun rbdw:rect (data / points box corners)
  (setq points (rbdw:vertices data) box (rbdw:bounds points)
        corners (list (list (car box) (cadr box)) (list (nth 2 box) (cadr box))
          (list (car box) (nth 3 box)) (list (nth 2 box) (nth 3 box))))
  (if (and (= (length points) 4) (rbdw:flat-polyline data)
           (/= 0 (logand 1 (cdr (assoc 70 data))))
           (> (- (nth 2 box) (car box)) 1e-6)
           (> (- (nth 3 box) (cadr box)) 1e-6)
           (vl-every '(lambda (p)
               (vl-some '(lambda (q) (equal p q 1e-6)) points)) corners))
    box))

(defun rbdw:range-layer (layer)
  (setq layer (strcase layer))
  (cond ((wcmatch layer "RB09-[XY]-[BT]-RANGE") layer)
        ((wcmatch layer "RB09-[XY]-[BT]-DRAW")
          (strcat (substr layer 1 (- (strlen layer) 4)) "RANGE"))))

(defun rbdw:ref-info (data / mark points values box)
  (setq mark (cdr (assoc "RBDW-REF" (cdr (assoc -3 data))))
        points (mapcar 'cdr (vl-remove-if-not '(lambda (row) (= (car row) 1010)) mark))
        values (mapcar 'cdr (vl-remove-if-not '(lambda (row) (= (car row) 1040)) mark))
        box (rbdw:rect data))
  (if (and (equal (car mark) '(1000 . "AXES-1")) (= 2 (length points)) (= 2 (length values))
           (equal box (rbdw:bounds points) 1e-6))
    (list (if (/= 0 (logand 1 (cdr (assoc 1070 mark)))) (car values))
          (if (/= 0 (logand 2 (cdr (assoc 1070 mark)))) (cadr values))
          (cdr (cadr mark)) (equal (cdr (caddr mark)) "PENDING"))))

(defun rbdw:ranges (window layer / set index data vertices mark box boxes sources skipped)
  (setq set (ssget "_X" '((0 . "LWPOLYLINE") (8 . "RB09-?-?-RANGE")
                         (410 . "Model") (-3 ("RB09")))) index 0 skipped 0)
  (repeat (if set (sslength set) 0)
    (setq data (entget (ssname set (float index)) '("RB09" "RBWF")) index (1+ index)
          mark (cdr (assoc "RB09" (cdr (assoc -3 data))))
          vertices (rbdw:vertices data))
    (if (and (rbdw:range-layer (cdr (assoc 8 data)))
             (or (not layer) (= (strcase (cdr (assoc 8 data))) layer))
             (equal (car mark) '(1000 . "STEP09-1"))
             (equal (cadr mark) '(1000 . "RECT-1"))
             vertices
             (or (null window) (vl-every '(lambda (p) (rbdw:inside window (trans p 0 1))) vertices)))
      (if (setq box (rbdw:rect data))
        (progn
          (setq sources (cons (list box data) sources))
          (if (not (vl-some '(lambda (other) (equal box other 1e-6)) boxes))
            (setq boxes (cons box boxes))))
        (setq skipped (1+ skipped)))))
  (list (reverse boxes) skipped sources))

(defun rbdw:point-across (point dir across)
  (if (= dir 0) (list (car point) across (caddr point))
    (list across (cadr point) (caddr point))))

(defun rbdw:original-anchors (data / a b saved dir across)
  (setq a (cdr (assoc 13 data)) b (cdr (assoc 14 data))
        saved (cdr (assoc 1011 (cdr (assoc "RBDW-ANCHOR" (cdr (assoc -3 data)))))))
  (if (and saved a b)
    (progn
      (setq dir (if (equal 0.0 (cdr (assoc 50 data)) 1e-8) 0 1)
            across (nth (- 1 dir) saved))
      (list (rbdw:point-across a dir across) (rbdw:point-across b dir across)))
    (list a b)))

(defun rbdw:axis-coordinate (value)
  (if value (rtos value 2 3) "无"))

(defun rbdw02:dimension (data window / anchors a b rotation dir)
  (setq anchors (rbdw:original-anchors data) a (car anchors) b (cadr anchors)
        rotation (cdr (assoc 50 data))
        dir (cond ((equal rotation 0.0 1e-8) 0)
                  ((equal rotation (/ pi 2.0) 1e-8) 1)))
  (if (and dir a b (= 0 (logand 7 (cdr (assoc 70 data))))
           (member (cdr (assoc 1 data)) '(nil "" "<>"))
           (or (null window)
               (and (rbdw:inside window (trans a 0 1)) (rbdw:inside window (trans b 0 1))))
           (equal (nth (- 1 dir) a) (nth (- 1 dir) b) 1e-6))
    (list (list dir (nth (- 1 dir) a))
          (min (nth dir a) (nth dir b)) (max (nth dir a) (nth dir b)) (cdr (assoc -1 data)))))

(defun rbdw02:dimension-index (window / set i item key group index)
  (setq set (ssget "_X" '((0 . "DIMENSION") (8 . "RBDW-DIM") (410 . "Model"))) i 0)
  (repeat (if set (sslength set) 0)
    (if (setq item (rbdw02:dimension (entget (ssname set (float i)) '("RBDW-ANCHOR")) window))
      (progn
        (setq key (car item) group (assoc key index))
        (if group
          (setq index (subst (cons key (cons (cdr item) (cdr group))) group index))
          (setq index (cons (list key (cdr item)) index)))))
    (setq i (1+ i)))
  index)

(defun rbdw02:owner (data / info)
  (setq info (cdr (assoc "RBWF" (cdr (assoc -3 data)))))
  (if (and (equal (car info) '(1000 . "STEP-WORKFLOW-1"))
           (equal (caddr info) '(1000 . "09")))
    (cdr (cadr info))))

(defun rbdw02:bar-direction (data / mark vector)
  (setq mark (cdr (assoc "RB09" (cdr (assoc -3 data))))
        vector (cdr (assoc 1013 mark)))
  (cond
    ((and vector (equal (abs (car vector)) 1.0 1e-6)) 0)
    ((and vector (equal (abs (cadr vector)) 1.0 1e-6)) 1)))

(defun rbdw03:primary (spans lo hi / full first second)
  (setq full (vl-some '(lambda (span)
    (if (and (equal lo (car span) 1e-6) (equal hi (cadr span) 1e-6)) span)) spans))
  (if full
    (list full)
    (vl-some '(lambda (first)
      (if (and (equal lo (car first) 1e-6) (< (+ lo 1e-6) (cadr first) (- hi 1e-6))
               (setq second (vl-some '(lambda (span)
                 (if (and (equal (cadr first) (car span) 1e-6)
                          (equal hi (cadr span) 1e-6)) span)) spans)))
        (list first second))) spans)))

(defun rbdw03:line-position (span dir)
  (nth (- 1 dir) (cdr (assoc 10 (entget (caddr span))))))

(defun rbdw03:hidden-by-command-p (data)
  (equal (cdr (assoc "RBDW03" (cdr (assoc -3 data)))) '((1000 . "HIDDEN"))))

(defun rbdw03:auto-dim-p (entity / data)
  (setq data (entget entity '("RBDW03")))
  (and (= 0 (logand 128 (cdr (assoc 70 data))))
       (or (not (equal 1 (cdr (assoc 60 data)))) (rbdw03:hidden-by-command-p data))))

(defun rbdwcp:along (box dir)
  (list (nth dir box) (nth (+ dir 2) box)))

(defun rbdwcp:overlap-p (a b)
  (and (> (- (min (nth 2 a) (nth 2 b)) (max (car a) (car b))) 1e-6)
       (> (- (min (nth 3 a) (nth 3 b)) (max (cadr a) (cadr b))) 1e-6)))

(defun rbdwcp:record-key (record)
  (list (nth 4 record) (nth 5 record)))

(defun rbdwcp:diameter (record)
  (cdr (assoc 1070 (cdr (assoc "RB09" (cdr (assoc -3 (nth 6 record))))))))

(defun rbdwcp:fixed-axes (record / stamp)
  (setq stamp (cdr (assoc "RBDW04" (cdr (assoc -3 (nth 6 record))))))
  (cond ((cdr (assoc 1070 stamp))) (0)))

(defun rbdwcp:strip-spacing (record)
  (cdr (assoc 1040 (cdr (assoc "RB09" (cdr (assoc -3 (nth 6 record))))))))

(defun rbdwcp:points (data / kind)
  (setq kind (cdr (assoc 0 data)))
  (cond ((= kind "LWPOLYLINE") (rbdw:vertices data))
        ((= kind "LINE") (list (cdr (assoc 10 data)) (cdr (assoc 11 data))))
        ((= kind "SOLID") (mapcar '(lambda (code) (cdr (assoc code data))) '(10 11 12 13)))
        ((= kind "TEXT") (list (if (= 0 (cdr (assoc 72 data))) (cdr (assoc 10 data)) (cdr (assoc 11 data)))))
        ((= kind "CIRCLE") (list (cdr (assoc 10 data))))))

(defun rbdwcp:contains-p (box point)
  (and (<= (- (car box) 1e-6) (car point) (+ (nth 2 box) 1e-6))
       (<= (- (cadr box) 1e-6) (cadr point) (+ (nth 3 box) 1e-6))))

(defun rbdwcp:thick-p (data)
  (and (equal (cdr (assoc 0 data)) "LWPOLYLINE")
       (= (cdr (assoc 90 data)) 2) (> (cdr (assoc 43 data)) 0.0)
       (member (cdr (assoc 62 data)) '(1 3))))

(defun rbdwcp:scope-arrow-p (data scope cross / tip points end0 end1 lo hi)
  (setq points (rbdwcp:points data) tip (car points)
        end0 (cdr (assoc 10 scope)) end1 (cdr (assoc 11 scope))
        lo (min (nth cross end0) (nth cross end1)) hi (max (nth cross end0) (nth cross end1)))
  (and (or (equal tip end0 1e-6) (equal tip end1 1e-6))
       (vl-every '(lambda (p) (< lo (nth cross p) hi)) (cdr points))))

(defun rbdwcp:drawing (record pieces)
  (rbdwcp:draw-pieces record pieces nil))

(defun rbdwcp:draw-pieces (record pieces unlabeled / box dir layer owner data points limits bars scope selected tips label yellow)
  (setq box (nth 1 record) dir (nth 2 record) layer (nth 4 record) owner (nth 5 record))
  (foreach data pieces
    (if (and (= (cdr (assoc 8 data)) (strcat (substr layer 1 8) "-DRAW"))
             (equal owner (rbdw02:owner data)) (setq points (rbdwcp:points data)))
      (progn
        (setq limits (rbdw:bounds points))
        (if (and (rbdwcp:thick-p data)
                 (< (max (nth dir limits) (nth dir box)) (- (min (nth (+ dir 2) limits) (nth (+ dir 2) box)) 1e-6))
                 (< (+ (nth (- 1 dir) box) 1e-6) (nth (- 1 dir) limits) (- (nth (- 3 dir) box) 1e-6)))
          (setq bars (cons limits bars)))
        (if (and (= 2 (cdr (assoc 62 data))) (member (cdr (assoc 0 data)) '("SOLID" "CIRCLE"))
                 (rbdwcp:contains-p box (car points)) (not (equal (cdr (assoc 60 data)) 1)))
          (setq yellow (cons data yellow)))
        (if (and (vl-every '(lambda (p) (rbdwcp:contains-p box p)) points)
                 (not (equal (cdr (assoc 60 data)) 1)))
          (cond
            ((rbdwcp:thick-p data) (setq selected (cons data selected)))
            ((and (= 2 (cdr (assoc 62 data))) (= "LINE" (cdr (assoc 0 data)))
                  (equal (rbdwcp:along limits (- 1 dir)) (rbdwcp:along box (- 1 dir)) 1e-6))
              (setq scope (cons data scope) selected (cons data selected)))
            ((and (= "TEXT" (cdr (assoc 0 data))) (wcmatch (cdr (assoc 1 data)) "*@*"))
              (setq label (cons data label) selected (cons data selected)))
            ((and (= 3 (cdr (assoc 62 data))) (member (cdr (assoc 0 data)) '("LINE" "SOLID")))
              (setq selected (cons data selected)))
            ((and (= 7 (cdr (assoc 62 data))) (= "TEXT" (cdr (assoc 0 data)))
                  (not (wcmatch (cdr (assoc 1 data)) "*[~0-9]*")))
              (setq selected (cons data selected))))))))
  (if (and (= 1 (length bars)) (equal (rbdwcp:along (car bars) dir) (rbdwcp:along box dir) 1e-6)
           (if unlabeled (null label) (= 1 (length label))) (= 1 (length scope)))
    (progn
      (foreach data yellow
        (setq points (car (rbdwcp:points data)))
        (cond
          ((and (= "SOLID" (cdr (assoc 0 data))) (rbdwcp:scope-arrow-p data (car scope) (- 1 dir)))
            (setq tips (cons (car points) tips) selected (cons data selected)))
          ((and (= "CIRCLE" (cdr (assoc 0 data)))
                (equal (nth dir points) (nth dir (cdr (assoc 10 (car scope)))) 1e-6)
                (equal (nth (- 1 dir) points) (nth (- 1 dir) (car bars)) 1e-6))
            (setq selected (cons data selected)))))
      (if (and (= 2 (length tips))
               (or (not unlabeled)
                   (and (not (equal (car tips) (cadr tips) 1e-6))
                        (vl-every '(lambda (item)
                          (equal '(1000 . "STEP09-1")
                            (cadr (assoc "RB09" (cdr (assoc -3 item)))))) selected))))
        selected))))

(defun rbdwcp:unlabeled-strip (record pieces step / limits mark dia spacing)
  (setq limits (rbdwcp:along (nth 1 record) (- 1 (nth 2 record)))
        mark (cdr (assoc "RB09" (cdr (assoc -3 (nth 6 record)))))
        dia (rbdwcp:diameter record) spacing (rbdwcp:strip-spacing record))
  (if (and (equal (car mark) '(1000 . "STEP09-1")) (equal (cadr mark) '(1000 . "RECT-1"))
           (numberp dia) (> dia 0) (numberp spacing) (> spacing 0)
           (<= (- (cadr limits) (car limits)) (+ step 1e-6)))
    (rbdwcp:draw-pieces record pieces T)))

(defun rbdwcp:dimension-group (box dir index / spans primary lo hi full owned main)
  (setq lo (nth dir box) hi (nth (+ dir 2) box)
        spans (vl-remove-if-not '(lambda (item) (rbdw03:auto-dim-p (caddr item)))
                (cdr (assoc (list dir (nth (if (= dir 0) 1 2) box)) index)))
        full (vl-remove-if-not '(lambda (item) (equal (list lo hi) (list (car item) (cadr item)) 1e-6)) spans)
        primary (cond ((rbdw03:primary (vl-remove-if '(lambda (item) (member item full)) spans) lo hi))
                      (full (list (car full))))
        main (car primary))
  (if primary
    (progn
      (setq owned (vl-remove-if-not '(lambda (item) (vl-some '(lambda (span)
        (equal (list (car span) (cadr span)) (list (car item) (cadr item)) 1e-6))
        (append primary full))) spans))
      (list (if (cdr primary) (cadar primary)) (mapcar 'caddr owned) (entget (caddr main))))))

(defun rbdwcp:stamp-version (record)
  (cdadr (assoc "RBDW04" (cdr (assoc -3 (nth 6 record))))))

(defun rbdwcp:outside-ref (span lo hi reach / start end)
  (setq start (car span) end (cadr span))
  (cond ((and (< start (- lo 1e-6)) (<= (- lo 1e-6) end (+ lo reach 1e-6))) start)
        ((and (> end (+ hi 1e-6)) (<= (- hi reach 1e-6) start (+ hi 1e-6))) end)))

(defun rbdwcp:offset-candidates (record dir base index primary step / box version anchor lo hi row span cross id exact legacy results)
  (setq box (nth 1 record) version (rbdwcp:stamp-version record)
        anchor (nth (if (= dir 0) 1 2) box) lo (nth dir box) hi (nth (+ dir 2) box))
  ;; A normal offset shares the original witness line, regardless of the placed dimension line.
  (if (and base (null (car base)))
    (foreach row (if (= version "ROUNDED-2") index (list (assoc (list dir anchor) index)))
      (if (and row (= (caar row) dir) (<= (abs (- (cadar row) anchor)) (+ step 1e-6)))
        (foreach span (cdr row)
          (setq id (caddr span) cross (cadar row)
                exact (if (equal cross anchor 1e-6) (rbdwcp:outside-ref span lo hi 0.0))
                ;; Old redraws can leave the original offset inside the enlarged range.
                legacy (if (and (= version "ROUNDED-2") (null exact) (not (assoc id primary)))
                           (rbdwcp:outside-ref span lo hi (min step (/ (- hi lo) 2.0)))))
          (if (and (or exact legacy) (rbdw03:auto-dim-p id)
                   (or (not (assoc id primary))
                       (and exact (equal (rbdw03:line-position span dir)
                                   (nth (- 1 dir) (cdr (assoc 10 (caddr base)))) 1e-6))))
            (setq results (cons (list id (if exact exact legacy) (not exact)) results)))))))
  results)

(defun rbdwcp:bind-offset (base options counts / match refs ids legacy)
  ;; Duplicated old/new offsets with the same reference describe one datum.
  (if base
    (cond
      ((null options) base)
      (T
        (foreach match options
          (if (= 1 (cdr (assoc (car match) counts)))
            (progn
              (setq ids (cons (car match) ids) legacy (or legacy (caddr match)))
              (if (not (vl-some '(lambda (ref) (equal ref (cadr match) 1e-6)) refs))
                (setq refs (cons (cadr match) refs))))
            (setq refs (cons 'AMBIGUOUS refs))))
        (if (and (= 1 (length refs)) (numberp (car refs)))
          (list (car refs) (append ids (cadr base)) (caddr base) legacy)
          (append base '(nil AMBIGUOUS)))))))

(defun rbdwcp:dim-ids (groups)
  (apply 'append (mapcar 'cadr groups)))

(defun rbdwcp:before-p (a b / a-length b-length)
  (setq a-length (- (nth (+ (nth 2 a) 2) (nth 1 a)) (nth (nth 2 a) (nth 1 a)))
        b-length (- (nth (+ (nth 2 b) 2) (nth 1 b)) (nth (nth 2 b) (nth 1 b))))
  (cond ((not (equal (nth 3 a) (nth 3 b) 1e-8)) (> (nth 3 a) (nth 3 b)))
        ((not (equal a-length b-length 1e-6)) (> a-length b-length))
        (T (< (cdr (assoc 5 (nth 6 a))) (cdr (assoc 5 (nth 6 b)))))))

(defun rbdwcp:recorded-groups (record groups / info index group ref output)
  (if (setq info (rbdw:ref-info (nth 6 record)))
    (progn
      (setq index 0)
      (foreach group groups
        (setq ref (nth index info)
              ;; With a recorded datum, dimensions are output. Hidden/shared layout cannot invalidate it.
              output (cons (list ref (if group (cadr group)) (list (cons 3 (nth 2 info)))
                            (nth 3 info)) output)
              index (1+ index)))
      (reverse output))
    groups))

(defun rbdwcp:read-for-batch (window step references batch handles / set i frame layer box mark direction owner dia spacing frames
    pieces data drafts ordered candidate record dims room row claims bases primary matches options counts match
    old-count replacement saved pending strip strips)
  (setq set (ssget "_X" '((0 . "LWPOLYLINE") (8 . "RB09-?-?-RANGE") (410 . "Model"))) i 0)
  (repeat (if set (sslength set) 0)
    (setq frame (entget (ssname set (float i)) '("RB09" "RBWF" "RBDW04" "RBDW-REF")) i (1+ i))
    (if (and (not (equal (cdr (assoc 60 frame)) 1)) (setq box (rbdw:rect frame)))
      (progn
        (setq mark (cdr (assoc "RB09" (cdr (assoc -3 frame)))) direction (rbdw02:bar-direction frame)
              dia (cdr (assoc 1070 mark)) spacing (cdr (assoc 1040 mark))
              layer (strcase (cdr (assoc 8 frame))) owner (rbdw02:owner frame)
              replacement (cdr (assoc (cdr (assoc -1 frame)) references)))
        (if replacement
          (progn
            (setq saved (assoc "RBDW-REF" (cdr (assoc -3 frame))))
            (if (not (and (rbdw:ref-info frame) (equal (cddddr saved) (cddddr replacement) 1e-6)
                          (equal (caddr saved) (caddr replacement))))
              (setq frame (rbdw:with-reference frame replacement)))))
        (setq
              row (list (cdr (assoc -1 frame)) box direction
                    (if (and dia spacing (> spacing 0.0)) (/ (* dia dia) spacing)) layer owner frame))
        (setq frames (cons row frames))
        (if (and (or (null batch) (and (equal batch (rbdwcp:record-key row))
                                      (member (cdr (assoc 5 frame)) handles)))
                 (or (null references) replacement)
                 direction (nth 3 row) owner (not (equal 4 (cdr (assoc 62 frame))))
                 (member (rbdwcp:stamp-version row) '(nil "ROUNDED-1" "ROUNDED-2" "ROUNDED-3" "ROUNDED-4"))
                 (vl-every '(lambda (p) (rbdw:inside window (trans p 0 1))) (rbdw:vertices frame)))
          (setq drafts (cons row drafts))))))
  (if drafts
    (progn
      (setq set (ssget "_X" '((0 . "TEXT,LINE,LWPOLYLINE,SOLID,CIRCLE") (8 . "RB09-?-?-DRAW")
                              (410 . "Model") (-3 ("RB09")))) i 0)
      (repeat (if set (sslength set) 0)
        (setq data (entget (ssname set (float i)) '("RB09" "RBWF")) i (1+ i)
              pieces (cons data pieces)))
      (setq room (rbdw02:dimension-index nil) old-count 0)
      (foreach candidate frames
        (setq dims (mapcar '(lambda (dir) (rbdwcp:dimension-group (nth 1 candidate) dir room)) '(0 1))
              bases (cons (list candidate dims) bases))
        (foreach data (rbdwcp:dim-ids dims) (setq primary (cons (cons data T) primary))))
      (foreach record bases
        (setq candidate (car record) dims (cadr record)
              options (mapcar '(lambda (dir) (rbdwcp:offset-candidates candidate dir (nth dir dims) room primary step)) '(0 1))
              matches (cons (list candidate dims options) matches))
        (foreach match (apply 'append options)
          (if (setq row (assoc (car match) counts))
            (setq counts (subst (cons (car row) (1+ (cdr row))) row counts))
            (setq counts (cons (cons (car match) 1) counts)))))
      (foreach record matches
        (setq candidate (car record) dims (cadr record) options (caddr record)
              dims (rbdwcp:recorded-groups candidate
                     (mapcar '(lambda (base found) (rbdwcp:bind-offset base found counts)) dims options))
              claims (cons (cons (car candidate) (rbdwcp:dim-ids dims)) claims))
        (if (member candidate drafts)
          (progn
            (setq old-count (1+ old-count))
            (cond
              ((and (car dims) (cadr dims) (not (vl-some '(lambda (group) (and group (nth 4 group))) dims))
                    (setq data (rbdwcp:drawing candidate pieces)))
                (setq row (append candidate (list dims data))
                      frames (subst row candidate frames) ordered (cons row ordered)))
              ((and batch (setq data (rbdwcp:unlabeled-strip candidate pieces step)))
                ;; Keep the original dimensions available for cleanup, with no redraw request on this record.
                (setq dims (mapcar '(lambda (group) (if group (list (car group) (cadr group) (caddr group)))) dims)
                      row (append candidate (list dims data T))
                      frames (subst row candidate frames) strips (cons row strips)))))))))
  (foreach candidate drafts
    (cond
      ((setq strip (assoc (car candidate) strips)) (setq pending (cons strip pending)))
      ((not (assoc (car candidate) ordered))
        (setq pending (cons candidate pending))
        (redraw (car candidate) 3)
        (princ (strcat "\n待核范围左下 " (rtos (car (nth 1 candidate)) 2 3) ","
                       (rtos (cadr (nth 1 candidate)) 2 3)
                       "：尺寸基准不唯一或图元不完整。")))))
  ;; Other batches can claim existing dimensions, but are not obstacles to this batch.
  (if batch
    (setq frames (vl-remove-if-not '(lambda (item) (equal batch (rbdwcp:record-key item))) frames)))
  (list (mapcar '(lambda (item) (list item (list (nth 1 item)) nil (rbdwcp:fixed-axes item))) frames)
        (vl-sort ordered 'rbdwcp:before-p)
        (- (cond (old-count) (0)) (length ordered) (length strips)) claims (reverse pending) strips))

(defun rbdwcp:check-box (box / x y pad-x pad-y)
  (setq x (- (nth 2 box) (car box)) y (- (nth 3 box) (cadr box))
        pad-x (max 75.0 (/ (- 300.0 x) 2.0)) pad-y (max 75.0 (/ (- 300.0 y) 2.0)))
  (list (- (car box) pad-x) (- (cadr box) pad-y)
        (+ (nth 2 box) pad-x) (+ (nth 3 box) pad-y)))

(defun rbdwcp:box-sizes (box dir)
  (strcat "筋长 " (rtos (- (nth (+ dir 2) box) (nth dir box)) 2 3)
    "，布筋范围 " (rtos (- (nth (- 3 dir) box) (nth (- 1 dir) box)) 2 3)))

(defun rbdwcp:review-input (read / record box groups)
  (rbdwcp:preview-clear)
  (princ (strcat "\n03.1 可取整 " (itoa (length (cadr read))) " 块，图元或尺寸待核 " (itoa (caddr read)) " 块。"))
  (foreach record (cadr read)
    (setq box (nth 1 record) groups (nth 7 record))
    (rbdwcp:preview-box box 4)
    (princ (strcat "\n范围左下 " (rtos (car box) 2 1) "," (rtos (cadr box) 2 1)
      "，" (rbdwcp:box-sizes box (nth 2 record)) "；取整参考 X="
      (rbdw:axis-coordinate (caar groups)) " / Y=" (rbdw:axis-coordinate (caadr groups)) "。"))))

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

(defun rbdwb:key (data / layer owner)
  (if (and data (setq layer (rbdw:range-layer (cdr (assoc 8 data))))
                (setq owner (rbdw02:owner data)))
    (list layer owner)))

(defun rbdwb:groups (window direction / source data pattern key group groups unknown)
  (setq pattern (if (= direction 0) "RB09-X-?-RANGE" "RB09-Y-?-RANGE"))
  (foreach source (caddr (rbdw:ranges window nil))
    (setq data (cadr source))
    (if (and (wcmatch (strcase (cdr (assoc 8 data))) pattern)
             (not (equal 1 (cdr (assoc 60 data)))))
      (if (and (equal direction (rbdw02:bar-direction data)) (setq key (rbdwb:key data)))
        (if (setq group (assoc key groups))
          (setq groups (subst (cons key (cons source (cdr group))) group groups))
          (setq groups (cons (list key source) groups)))
        (setq unknown (cons source unknown)))))
  (list (reverse groups) unknown))

(defun rbdwb:from-pick (entity groups / data key group points)
  (setq data (entget entity '("RB09" "RBWF")))
  (if (and (wcmatch (strcase (cdr (assoc 8 data))) "RB09-?-?-DRAW")
           (assoc "RB09" (cdr (assoc -3 data)))
           (or (rbdwcp:thick-p data)
               (and (= "TEXT" (cdr (assoc 0 data))) (wcmatch (cdr (assoc 1 data)) "*@*")))
           (setq key (rbdwb:key data) group (assoc key groups) points (rbdwcp:points data))
           (vl-some '(lambda (source)
             (vl-every '(lambda (point) (rbdwcp:contains-p (car source) point)) points)) (cdr group)))
    group))

(defun rbdwb:description (group)
  (strcat (substr (caar group) 6 1) " 向"
    (if (= (substr (caar group) 8 1) "B") "底筋 " "面筋 ")
    (cadar group) "（" (itoa (length (cdr group))) " 块）"))

(defun rbdwb:numbered-choice (groups / i group sample number choice done)
  (setq i 0)
  (foreach group groups
    (setq i (1+ i))
    (princ (strcat "\n  " (itoa i) ". " (rbdwb:description group))))
  (while (not done)
    (if (setq sample (entsel "\n点要处理的一根筋线或规格字，回车按编号选："))
      (if (setq choice (rbdwb:from-pick (car sample) groups))
        (setq done T)
        (princ "\n这个对象对不上框内所选方向的批次，请重选。"))
      (progn
        (initget 6)
        (setq number (getint "\n输入上面的批次编号，回车退出："))
        (cond ((null number) (setq done T))
              ((<= number i) (setq choice (nth (1- number) groups) done T))
              (T (princ "\n没有这个编号，请重选。"))))))
  choice)

(defun rbdwb:ambiguous (group unknown / source candidates boxes)
  (setq candidates (append (cdr group) unknown))
  (foreach source (cdr group)
    (if (vl-some '(lambda (other)
          (and (not (eq source other)) (rbdwcp:overlap-p (car source) (car other)))) candidates)
      (setq boxes (cons (car source) boxes))))
  boxes)

(defun rbdwb:show (group unknown ambiguous / source)
  (rbdwcp:preview-clear)
  (foreach source (cdr group)
    (rbdwcp:preview-box (car source) (if (member (car source) ambiguous) 6 4)))
  (foreach source unknown (rbdwcp:preview-box (rbdwcp:check-box (car source)) 6))
  (if unknown
    (princ (strcat "\n有 " (itoa (length unknown)) " 块的方向或批次记录对不上，洋红框待核。"))))

(defun rbdwb:selection (read / groups unknown group ambiguous choice selected)
  (setq groups (car read) unknown (cadr read))
  (cond
    ((null groups)
      (rbdwb:show nil unknown nil)
      (princ "\n框内没有所选方向、批次明确的 RBZD 范围。若复制后缺框，可运行 RBDWRECOVER。"))
    ((null (cdr groups))
      (setq group (car groups) ambiguous (rbdwb:ambiguous group unknown))
      (rbdwb:show group unknown ambiguous)
      (if ambiguous
        (princ "\n同批范围重叠，或与归属不明的范围重叠。请缩小选区或核对复制图后重试。")
        (setq selected group)))
    (T
      (princ (strcat "\n框内识别到 " (itoa (length groups)) " 批配筋。"))
      (while (and (null selected) (setq group (rbdwb:numbered-choice groups)))
        (setq ambiguous (rbdwb:ambiguous group unknown))
        (rbdwb:show group unknown ambiguous)
        (if ambiguous
          (princ "\n该批范围有重叠或归属不明，洋红框处待核。请改选其他批次。")
          (progn
            (princ (strcat "\n青框预览 " (rbdwb:description group) "。"))
            (initget "Confirm Reselect")
            (setq choice (getkword "\n[确认(Confirm)/重选(Reselect)] <确认>："))
            (if (/= choice "Reselect") (setq selected group)))))
      (if (null selected) (rbdwcp:preview-clear))))
  selected)

(defun rbdwb:handles (group)
  (mapcar '(lambda (source) (cdr (assoc 5 (cadr source)))) (cdr group)))

(defun c:RBDW031 (/ *error* direction a b window alternatives group handles step width input item)
  (defun *error* (message)
    (rbdwcp:preview-clear)
    (setq *rbdwcp-session* nil *rbdwcp-stage* 0)
    (if (and message (not (wcmatch (strcase message) "*CANCEL*,*QUIT*,*BREAK*,*取消*")))
      (princ (strcat "\n03.1 已停止。 " message)))
    (princ))
  (setq *rbdwcp-session* nil *rbdwcp-stage* 0)
  (cond
    ((<= (getvar "CVPORT") 1) (princ "\n请在模型空间运行 RBDW031。"))
    (T
      (rbdwcp:preview-clear)
      (initget 1 "X Y")
      (setq direction (if (= (getkword "\n03.1 选择钢筋方向 [X/Y]：") "X") 0 1))
      (if (and (setq a (getpoint "\n框选已定位范围，第一个角点："))
               (setq b (getcorner a "\n对角点："))
               (setq window (rbdw:bounds (list a b))
                     alternatives (rbdwb:groups window direction)
                     group (rbdwb:selection alternatives)))
        (progn
          (princ (strcat "\n本次处理 " (rbdwb:description group) "。"))
          (initget 6) (setq step (cond ((getreal "\n尺寸取整步长(mm)<50>：")) (50.0)))
          (initget 6) (setq width (cond ((getreal "\n局部加长基准范围(mm)<1000>：")) (1000.0)))
          (setq handles (rbdwb:handles group)
                input (rbdwcp:read-for-batch window step nil (car group) handles))
          (if (or (cadr input) (nth 4 input))
            (progn
              (setq *rbdwcp-session* (list (getvar "DWGPREFIX") (getvar "DWGNAME") window step width input
                                           (car group) direction handles)
                    *rbdwcp-stage* 1)
              (rbdwcp:review-input input)
              (foreach item (nth 5 input)
                (princ (strcat "\n接手候选窄条 "
                  (cdr (assoc 5 (nth 6 item))) "，规格 Φ"
                  (itoa (rbdwcp:diameter item)) "@" (rtos (rbdwcp:strip-spacing item) 2 3)
                  "，" (rbdwcp:box-sizes (nth 1 item) (nth 2 item)) "。")))
              (foreach item (nth 4 input) (rbdwcp:preview-box (rbdwcp:check-box (nth 1 item)) 6))
              (foreach item (cadr alternatives) (rbdwcp:preview-box (rbdwcp:check-box (car item)) 6))
              (princ "\n03.1 输入已读取。下一步 RBDW032。"))
            (princ "\n所选批次没有可读取的范围，请先确认 RBDW01 的定位记录。"))))))
  (princ))

(defun c:RBDWPREVIEWCLEAR ()
  (rbdwcp:preview-clear)
  (princ "\n已清除本图的 RBDW 预览框。")
  (princ))

(princ "\n已加载 03.1_读取范围与轴线。命令 RBDW031。") (princ)