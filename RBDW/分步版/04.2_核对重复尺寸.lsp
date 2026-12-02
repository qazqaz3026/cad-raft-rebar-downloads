;; Command source: src/cad/rbdw/layout_042.lsp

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

(defun rbdw02:bar-direction (data / mark vector)
  (setq mark (cdr (assoc "RB09" (cdr (assoc -3 data))))
        vector (cdr (assoc 1013 mark)))
  (cond
    ((and vector (equal (abs (car vector)) 1.0 1e-6)) 0)
    ((and vector (equal (abs (cadr vector)) 1.0 1e-6)) 1)))

(defun rbdw:rounding-drawing-p (state)
  (and state (equal (car state) (getvar "DWGPREFIX")) (equal (cadr state) (getvar "DWGNAME"))))

(defun rbdw03:outline-box (component / boxes)
  (setq boxes (mapcar 'cadr component))
  (list (apply 'min (mapcar 'car boxes)) (apply 'min (mapcar 'cadr boxes))
        (apply 'max (mapcar 'caddr boxes)) (apply 'max (mapcar 'cadddr boxes))))

(defun rbdw03:outline-point (dir length across)
  (if (= dir 0) (list length across 0.0) (list across length 0.0)))

(defun rbdw03:line-position (span dir)
  (nth (- 1 dir) (cdr (assoc 10 (entget (caddr span))))))

(defun rbdw03:hidden-by-command-p (data)
  (equal (cdr (assoc "RBDW03" (cdr (assoc -3 data)))) '((1000 . "HIDDEN"))))

(defun rbdw03:auto-dim-p (entity / data)
  (setq data (entget entity '("RBDW03")))
  (and (= 0 (logand 128 (cdr (assoc 70 data))))
       (or (not (equal 1 (cdr (assoc 60 data)))) (rbdw03:hidden-by-command-p data))))

(defun rbdw03:overlap (a b)
  (and (< (max (car a) (car b)) (min (nth 2 a) (nth 2 b)))
       (< (max (cadr a) (cadr b)) (min (nth 3 a) (nth 3 b)))))

(defun rbdw03:visible-p (data / layer)
  (setq layer (tblsearch "LAYER" (cdr (assoc 8 data))))
  (and (not (equal 1 (cdr (assoc 60 data))))
       (> (cdr (assoc 62 layer)) 0) (= 0 (logand 1 (cdr (assoc 70 layer))))))

(defun rbdwlp:near-p (a b)
  (and (numberp a) (numberp b) (equal a b 1e-6)))

(defun rbdwlp:scoped-claims (component dir claims / row rows)
  (foreach row claims
    (if (and (= dir (cadr row)) (vl-every '(lambda (item) (member item component)) (cdddr row))
             (rbdw03:auto-dim-p (car row)))
      (setq rows (cons row rows))))
  rows)

(defun rbdwlp:repeat-rows (rows / row span duplicate seen repeats other part parts)
  (foreach row rows
    (setq span (caddr row) duplicate nil parts nil)
    (cond
      ((rbdwlp:near-p (car span) (cadr span)) (setq duplicate T))
      ((vl-some '(lambda (s) (equal (list (car span) (cadr span)) s 1e-6)) seen) (setq duplicate T))
      (T
        (setq seen (cons (list (car span) (cadr span)) seen))
        (foreach other rows
          (setq part (caddr other))
          (if (and (member (car (cdddr row)) (cdddr other))
                   (<= (- (car span) 1e-6) (car part)) (< (car part) (cadr part))
                   (<= (cadr part) (+ (cadr span) 1e-6))
                   (< (- (cadr part) (car part)) (- (cadr span) (car span) 1e-6)))
            (setq parts (cons part parts))))
        (if (rbdwlp:covers-p (car span) (cadr span) parts) (setq duplicate T))))
    (if duplicate (setq repeats (cons row repeats))))
  repeats)

(defun rbdwlp:covers-p (lo hi spans / at span)
  (setq at lo)
  (foreach span (vl-sort spans '(lambda (a b)
    (if (= (car a) (car b)) (> (cadr a) (cadr b)) (< (car a) (car b)))))
    (if (and (<= (car span) (+ at 1e-6)) (> (cadr span) at)) (setq at (cadr span))))
  (>= at (- hi 1e-6)))

(defun rbdwlp:intervals (component dir rows / style ticks owned spans box ref lo hi valid item span clean intervals)
  (setq spans (mapcar 'caddr rows) valid T)
  (foreach item component
    (setq box (cadr item) lo (nth dir box) hi (nth (+ dir 2) box) ref (if (caddr item) (nth dir (caddr item)))
          owned (vl-remove-if-not '(lambda (row) (member item (cdddr row))) rows))
    (if (rbdwlp:covers-p lo hi (mapcar 'caddr owned))
      (progn
        (setq ticks (cons lo (cons hi ticks)))
        (if (and (numberp ref) (< (+ lo 1e-6) ref (- hi 1e-6))) (setq ticks (cons ref ticks))))
      (setq valid nil)))
  (if (and valid rows)
    (progn
      (setq style (cdr (assoc 3 (entget (caar rows)))))
      (if (vl-every '(lambda (row) (equal style (cdr (assoc 3 (entget (car row)))))) rows)
        (progn
          (foreach span spans (setq ticks (cons (car span) (cons (cadr span) ticks))))
          (foreach ref (vl-sort ticks '<)
            (if (not (rbdwlp:near-p ref (car clean))) (setq clean (cons ref clean))))
          (setq ticks (reverse clean))
          (while (cdr ticks)
            (if (rbdwlp:covers-p (car ticks) (cadr ticks) spans)
              (setq intervals (cons (list (car ticks) (cadr ticks)) intervals)))
            (setq ticks (cdr ticks)))
          (if intervals (list (reverse intervals) style)))))))

(defun rbdwlp:length-p (component dir)
  (equal dir (rbdw02:bar-direction (nth 4 (car component)))))

(defun rbdwlp:group-span (data dir / points)
  (setq points (mapcar '(lambda (point) (nth dir point)) (rbdw:original-anchors data)))
  (list (apply 'min points) (apply 'max points)))

(defun rbdwlp:original-length-p (data dir rows / a b span)
  (setq data (entget (cdr (assoc -1 data)) '("RBDW-ANCHOR")))
  (setq a (nth (- 1 dir) (car (rbdw:original-anchors data)))
        b (nth (- 1 dir) (cadr (rbdw:original-anchors data)))
        span (rbdwlp:group-span data dir))
  (and (rbdwlp:near-p a b)
       (vl-some '(lambda (row)
         (and (equal span (list (car (caddr row)) (cadr (caddr row))) 1e-6)
              (vl-some '(lambda (owner / box)
                (setq box (cadr owner))
                (<= (- (nth (- 1 dir) box) 1e-6) a (+ (nth (- 3 dir) box) 1e-6))) (cdddr row)))) rows)))

(defun rbdwlp:length-repeats (component dir rows / owner owned info seen repeats)
  (foreach owner component
    (setq owned (vl-remove-if-not '(lambda (row) (equal (list owner) (cdddr row))) rows)
          info (rbdwlp:intervals (list owner) dir owned))
    (if (and info (equal (length (car info)) (length owned))
             (vl-every '(lambda (row / span)
               (setq span (list (car (caddr row)) (cadr (caddr row))))
               (vl-some '(lambda (part) (equal span part 1e-6)) (car info))) owned))
      (if (vl-some '(lambda (other) (equal info other 1e-6)) seen)
        (setq repeats (append owned repeats))
        (setq seen (cons info seen)))))
  repeats)

(defun rbdwlp:contains-box-p (outer inner)
  (and (<= (- (car outer) 1e-6) (car inner) (caddr inner) (+ (caddr outer) 1e-6))
       (<= (- (cadr outer) 1e-6) (cadr inner) (cadddr inner) (+ (cadddr outer) 1e-6))))

(defun rbdwlp:length-fallback (component dir rows existing / outline key old spans replace hide restore repeats)
  (setq outline (rbdw03:outline-box component) key (nth 3 (car component))
        old (vl-remove-if-not '(lambda (entry)
          (and (equal key (car entry)) (rbdw03:overlap outline (cadr entry))
               (equal (cdr (assoc 50 (caddr entry))) (if (= dir 0) 0.0 (/ pi 2.0)) 1e-6))) existing)
        spans (mapcar 'caddr rows))
  ;; Replace a legacy length chain only with the originals of the full selection.
  (setq replace (and old (rbdwlp:intervals component dir rows)
    (vl-every '(lambda (entry / box data span owners)
      (setq box (cadr entry) data (caddr entry) span (rbdwlp:group-span data dir)
            owners (vl-remove-if-not '(lambda (item) (rbdwlp:contains-box-p box (cadr item))) component))
      (and owners (equal box (rbdw03:outline-box owners) 1e-6)
           (rbdw03:auto-dim-p (cdr (assoc -1 data))) (member (cdr (assoc 1 data)) '(nil "" "<>"))
           (rbdwlp:covers-p (car span) (cadr span) spans))) old)
    (vl-some '(lambda (entry) (not (rbdwlp:original-length-p (caddr entry) dir rows))) old)))
  (if replace
    (setq hide (mapcar '(lambda (entry) (cdr (assoc -1 (caddr entry)))) old)
          restore (mapcar 'car (vl-remove-if-not '(lambda (row / data)
            (setq data (entget (car row) '("RBDW03")))
            (and (not (rbdwlp:near-p (car (caddr row)) (cadr (caddr row))))
                 (equal 1 (cdr (assoc 60 data))) (rbdw03:hidden-by-command-p data))) rows))))
  (if (or replace (not old))
    (setq repeats (rbdwlp:length-repeats component dir
      (vl-remove-if-not '(lambda (row)
        (or (member (car row) restore) (rbdw03:visible-p (entget (car row))))) rows))))
  (list (vl-remove-if '(lambda (id) (assoc id repeats)) restore)
        (append hide (mapcar 'car (vl-remove-if '(lambda (row) (member (car row) restore)) repeats))) repeats))

(defun rbdwlp:preview-layer ()
  (if (not (tblsearch "LAYER" "RBDW04-PREVIEW"))
    (entmake '((0 . "LAYER") (100 . "AcDbSymbolTableRecord") (100 . "AcDbLayerTableRecord")
               (2 . "RBDW04-PREVIEW") (70 . 0) (62 . 4) (6 . "Continuous") (290 . 0))))
  (regapp "RBDW04-PREVIEW"))

(defun rbdwlp:preview-clear (/ set i)
  (setq set (ssget "_X" '((8 . "RBDW04-PREVIEW") (410 . "Model") (-3 ("RBDW04-PREVIEW")))) i 0)
  (repeat (if set (sslength set) 0)
    (entdel (ssname set (float i))) (setq i (1+ i)))
  (redraw))

(defun rbdwlp:preview (data color / apps row geometry)
  (setq apps (vl-remove-if '(lambda (app) (= "RBDW-GROUP" (car app))) (cdr (assoc -3 data))))
  (foreach row (vl-remove (assoc -3 data) data)
    (if (= 8 (car row))
      (setq geometry (cons (cons 62 color) (cons '(8 . "RBDW04-PREVIEW") geometry)))
      (setq geometry (cons row geometry))))
  (entmake (append (reverse geometry)
                   (list (cons -3 (cons '("RBDW04-PREVIEW" (1000 . "CHECKPOINT")) apps))))))

(defun rbdwlp:wire (points color closed)
  (rbdwlp:preview (append '((0 . "LWPOLYLINE") (100 . "AcDbEntity") (8 . "RBDW04-PREVIEW") (100 . "AcDbPolyline"))
      (list (cons 90 (length points)) (cons 70 (if closed 1 0)))
      (mapcar '(lambda (p) (list 10 (car p) (cadr p))) points)) color))

(defun rbdwlp:box (box color / a b)
  (setq a (cadr box) b (cadddr box))
  (rbdwlp:wire (list (list (car box) a) (list (caddr box) a) (list (caddr box) b) (list (car box) b)) color T))

(defun rbdwlp:show-groups (components / index component item)
  (setq index 0)
  (foreach component components
    (foreach item component (rbdwlp:box (cadr item) (if (= 0 (rem index 2)) 4 6)))
    (setq index (1+ index))))

(defun rbdwlp:show-repeats (rows / row data dir span lane)
  (foreach row rows
    (setq dir (cadr row) span (caddr row) lane (rbdw03:line-position span dir))
    (if (not (rbdwlp:near-p (car span) (cadr span)))
      (rbdwlp:wire (list (rbdw03:outline-point dir (car span) lane)
                         (rbdw03:outline-point dir (cadr span) lane)) 6 nil))))

(defun rbdwlp:ready-p (stage)
  (cond
    ((<= (getvar "CVPORT") 1) (princ "\n请在模型空间运行 04 分步。") nil)
    ((not (rbdw:rounding-drawing-p *rbdwlp-session*)) (princ "\n请先运行 RBDW041 框选本图。") nil)
    ((< *rbdwlp-stage* stage) (princ (strcat "\n请先完成 RBDW0" (itoa (+ *rbdwlp-stage* 41)) "。")) nil)
    (T T)))

(defun rbdwlp:start-preview ()
  (rbdwlp:preview-layer)
  (rbdwlp:preview-clear))

(defun c:RBDW04CLEAR ()
  (rbdwlp:preview-clear) (princ "\n已清除本图 04 预览。") (princ))

(defun c:RBDW042 (/ input components component dir rows candidates repeats)
  (if (rbdwlp:ready-p 1)
    (progn
      (setq input (nth 3 *rbdwlp-session*) components (nth 4 *rbdwlp-session*))
      (foreach component components
        (foreach dir '(0 1)
          (setq rows (rbdwlp:scoped-claims component dir (cadr input))
                candidates (if (rbdwlp:length-p component dir)
                             (caddr (rbdwlp:length-fallback component dir rows (caddr input)))
                             (rbdwlp:repeat-rows rows))
                repeats (append candidates repeats))))
      (setq *rbdwlp-stage* 2)
      (rbdwlp:start-preview) (rbdwlp:show-groups components) (rbdwlp:show-repeats repeats)
      (princ (strcat "\n04.2 可省的原尺寸候选 " (itoa (length repeats))
                     " 条。洋红线标出重复段；最终按已找到位置的方向处理。下一步 RBDW043。"))))
  (princ))

(defun c:RBDW04CLEAR ()
  (rbdwlp:preview-clear) (princ "\n已清除本图 04 预览。") (princ))

(princ "\n已加载 04.2_核对重复尺寸。命令 RBDW042。") (princ)