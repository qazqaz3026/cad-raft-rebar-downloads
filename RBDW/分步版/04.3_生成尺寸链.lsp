;; Command source: src/cad/rbdw/layout_043.lsp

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

(defun rbdw03:outline-edge-coverage (component dir side outline / item box index spans lo hi covered edge)
  (setq index (+ (- 1 dir) (* side 2)) edge (nth index outline) covered 0.0)
  (foreach item component
    (setq box (cadr item))
    (if (equal (nth index box) edge 1e-6)
      (setq spans (cons (list (nth dir box) (nth (+ dir 2) box)) spans))))
  (foreach item (vl-sort spans '(lambda (a b)
    (if (equal (car a) (car b) 1e-6) (< (cadr a) (cadr b)) (< (car a) (car b)))))
    (setq lo (if hi (max hi (car item)) (car item))
          covered (+ covered (max 0.0 (- (cadr item) lo)))
          hi (max (cond (hi) (lo)) (cadr item))))
  covered)

(defun rbdw03:outline-sides (component dir box / low high)
  (setq low (rbdw03:outline-edge-coverage component dir 0 box)
        high (rbdw03:outline-edge-coverage component dir 1 box))
  (if (or (> low (+ high 1e-6)) (and (equal low high 1e-6) (= dir 0))) '(0 1) '(1 0)))

(defun rbdw03:outline-point (dir length across)
  (if (= dir 0) (list length across 0.0) (list across length 0.0)))

(defun rbdw03:outline-dxf (row box key / dir interval lane a b overrides)
  (setq dir (car row) interval (cadr row) lane (nth 2 row)
        a (rbdw03:outline-point dir (car interval) (nth 3 row))
        b (rbdw03:outline-point dir (cadr interval) (nth 4 row))
        overrides (list "ACAD" '(1000 . "DSTYLE") '(1002 . "{")
                        '(1070 . 77) (cons 1070 (nth 6 row)) '(1070 . 174) '(1070 . 1)))
  (if (nth 7 row)
    (setq overrides (append overrides (list '(1070 . 49) (cons 1040 (nth 7 row)) '(1070 . 290) '(1070 . 1)))))
  (list '(0 . "DIMENSION") '(100 . "AcDbEntity") '(8 . "RBDW-DIM-GROUP")
        '(100 . "AcDbDimension") (cons 10 (rbdw03:outline-point dir (cadr interval) lane))
        '(70 . 32) (cons 3 (nth 5 row)) '(100 . "AcDbAlignedDimension")
        (cons 13 a) (cons 14 b) (cons 50 (if (= dir 0) 0.0 (/ pi 2.0))) '(100 . "AcDbRotatedDimension")
        (list -3 (list "RBDW-GROUP" (cons 1000 (car key)) (cons 1000 (cadr key))
                  (cons 1010 (append (list (car box) (cadr box)) '(0.0)))
                  (cons 1010 (append (cddr box) '(0.0))))
          (append overrides (list '(1002 . "}"))))))

(defun rbdw03:hidden-by-command-p (data)
  (equal (cdr (assoc "RBDW03" (cdr (assoc -3 data)))) '((1000 . "HIDDEN"))))

(defun rbdw03:auto-dim-p (entity / data)
  (setq data (entget entity '("RBDW03")))
  (and (= 0 (logand 128 (cdr (assoc 70 data))))
       (or (not (equal 1 (cdr (assoc 60 data)))) (rbdw03:hidden-by-command-p data))))

(defun rbdw03:overlap (a b)
  (and (< (max (car a) (car b)) (min (nth 2 a) (nth 2 b)))
       (< (max (cadr a) (cadr b)) (min (nth 3 a) (nth 3 b)))))

(defun rbdw03:style-number (style code fallback / value)
  (setq value (cdr (assoc code style)))
  (if (numberp value) value fallback))

(defun rbdw03:size (data / style scale)
  (setq style (tblsearch "DIMSTYLE" (cdr (assoc 3 data)))
        scale (rbdw03:style-number style 40 (getvar "DIMSCALE")))
  (if (<= scale 0.0) (setq scale (/ 1.0 (getvar "CANNOSCALEVALUE"))))
  (mapcar '(lambda (value) (* scale (abs value)))
    (list (rbdw03:style-number style 140 (getvar "DIMTXT"))
          (rbdw03:style-number style 41 (getvar "DIMASZ"))
          (rbdw03:style-number style 147 (getvar "DIMGAP")))))

(defun rbdwlp:near-p (a b)
  (and (numberp a) (numberp b) (equal a b 1e-6)))

(defun rbdwlp:scoped-claims (component dir claims / row rows)
  (foreach row claims
    (if (and (= dir (cadr row)) (vl-every '(lambda (item) (member item component)) (cdddr row))
             (rbdw03:auto-dim-p (car row)))
      (setq rows (cons row rows))))
  rows)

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

(defun rbdwlp:existing-p (component dir existing / box key)
  (setq box (rbdw03:outline-box component) key (nth 3 (car component)))
  (vl-some '(lambda (row)
    (and (equal key (car row)) (rbdw03:overlap box (cadr row))
         (equal (cdr (assoc 50 (caddr row))) (if (= dir 0) 0.0 (/ pi 2.0)) 1e-6))) existing))

(defun rbdwlp:length-p (component dir)
  (equal dir (rbdw02:bar-direction (nth 4 (car component)))))

(defun rbdwlp:chains (components input / component dir rows info result)
  (foreach component components
    (foreach dir '(1 0)
      (setq rows (rbdwlp:scoped-claims component dir (cadr input))
            info (if (and (not (and (cdr component) (rbdwlp:length-p component dir)))
                          (not (rbdwlp:existing-p component dir (caddr input))))
                   (rbdwlp:intervals component dir rows)))
      (setq result (cons (list component dir rows info) result))))
  (reverse result))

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

(defun rbdwlp:show-chains (chains / entry component dir info box style size side anchor lane pair item)
  (foreach entry chains
    (setq component (car entry) dir (cadr entry) info (nth 3 entry) box (rbdw03:outline-box component))
    (if info
      (progn
        (setq style (cadr info) size (apply '+ (rbdw03:size (list (cons 3 style))))
              side (car (rbdw03:outline-sides component dir box))
              anchor (nth (+ (- 1 dir) (* side 2)) box) lane (+ anchor (* (if (= side 0) -1.4 1.4) size)))
        (foreach pair (car info)
          (rbdwlp:preview (rbdw03:outline-dxf (list dir pair lane anchor anchor style 1 nil)
                             box (nth 3 (car component))) 4)))
      (foreach item component (rbdwlp:box (cadr item) 2)))))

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

(defun c:RBDW043 (/ chains count)
  (if (rbdwlp:ready-p 2)
    (progn
      (setq chains (rbdwlp:chains (nth 4 *rbdwlp-session*) (nth 3 *rbdwlp-session*))
            count (length (vl-remove-if-not '(lambda (row) (nth 3 row)) chains))
            *rbdwlp-chains* chains *rbdwlp-stage* 3)
      (rbdwlp:start-preview) (rbdwlp:show-chains chains)
      (princ (strcat "\n04.3 青色预览 " (itoa count) " 条分段尺寸链，黄框方向供复核。下一步 RBDW044 选边避让。"))))
  (princ))

(defun c:RBDW04CLEAR ()
  (rbdwlp:preview-clear) (princ "\n已清除本图 04 预览。") (princ))

(princ "\n已加载 04.3_生成尺寸链。命令 RBDW043。") (princ)