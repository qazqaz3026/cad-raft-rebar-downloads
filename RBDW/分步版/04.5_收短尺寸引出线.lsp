;; Command source: src/cad/rbdw/layout_045.lsp

(defun rbdw:rounding-drawing-p (state)
  (and state (equal (car state) (getvar "DWGPREFIX")) (equal (cadr state) (getvar "DWGNAME"))))

(defun rbdw03:outline-scale (style / scale)
  (setq scale (rbdw03:style-number (tblsearch "DIMSTYLE" style) 40 (getvar "DIMSCALE")))
  (if (> scale 0.0) scale (/ 1.0 (getvar "CANNOSCALEVALUE"))))

(defun rbdw03:outline-point (dir length across)
  (if (= dir 0) (list length across 0.0) (list across length 0.0)))

(defun rbdw03:line-position (span dir)
  (nth (- 1 dir) (cdr (assoc 10 (entget (caddr span))))))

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

(defun rbdwlp:show-repeats (rows / row data dir span lane)
  (foreach row rows
    (setq dir (cadr row) span (caddr row) lane (rbdw03:line-position span dir))
    (if (not (rbdwlp:near-p (car span) (cadr span)))
      (rbdwlp:wire (list (rbdw03:outline-point dir (car span) lane)
                         (rbdw03:outline-point dir (cadr span) lane)) 6 nil))))

(defun rbdwlp:show-layout (plan / data entry item)
  (foreach data (car plan) (rbdwlp:preview data 4))
  (foreach item (nth 6 plan)
    (setq data (entget item '("ACAD")))
    (rbdwlp:preview (vl-remove (assoc 60 data) data) 4))
  (foreach entry (nth 4 plan)
    (foreach item (car entry) (rbdwlp:box (cadr item) 2)))
  (rbdwlp:show-repeats (nth 5 plan)))

(defun rbdwlp:extension-override (key overrides / pair)
  (if (setq pair (member (cons 1070 key) overrides)) (cdadr pair)))

(defun rbdwlp:shorten (data / across lane a b style scale gap reach floor limit enabled fixed stamp acad overrides row)
  (setq across (if (equal 0.0 (cdr (assoc 50 data)) 1e-8) 1 0)
        lane (nth across (cdr (assoc 10 data))) a (nth across (cdr (assoc 13 data)))
        b (nth across (cdr (assoc 14 data))) style (tblsearch "DIMSTYLE" (cdr (assoc 3 data)))
        scale (rbdw03:outline-scale (cdr (assoc 3 data)))
        gap (* scale (max 0.0 (rbdw03:style-number style 42 (getvar "DIMEXO"))))
        reach (- (max (abs (- lane a)) (abs (- lane b))) gap)
        floor (* 2.5 (car (rbdw03:size data)))
        stamp (assoc -3 data) acad (assoc "ACAD" (cdr stamp)) overrides (cdr acad)
        enabled (rbdwlp:extension-override 290 overrides)
        enabled (cond (enabled) ((rbdw03:style-number style 290 (getvar "DIMFXLON"))))
        fixed (rbdwlp:extension-override 49 overrides))
  (if (member enabled '(1 T))
    (setq reach (min reach (* scale (cond (fixed) ((rbdw03:style-number style 49 (getvar "DIMFXL"))))))))
  (setq limit (max (* 0.80 reach) floor))
  (if (< limit (- reach 1e-6))
    (progn
      ;; CAD caps the long extension and leaves its partner alone when the origin is closer.
      (foreach row '(49 290)
        (if (setq fixed (member (cons 1070 row) overrides))
          (setq overrides (append (reverse (cdr (member (car fixed) (reverse overrides)))) (cddr fixed)))))
      (setq overrides (append (reverse (cdr (reverse overrides)))
                      (list '(1070 . 49) (cons 1040 (/ limit scale)) '(1070 . 290) '(1070 . 1) '(1002 . "}"))))
      (subst (cons -3 (subst (cons "ACAD" overrides) acad (cdr stamp))) stamp data))))

(defun rbdwlp:trim-layout (plan / count data short trimmed)
  (setq count 0)
  (foreach data (car plan)
    (if (setq short (rbdwlp:shorten data)) (setq count (1+ count)))
    (setq trimmed (cons (cond (short) (data)) trimmed)))
  (list (cons (reverse trimmed) (cdr plan)) count))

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

(defun c:RBDW045 (/ result)
  (if (rbdwlp:ready-p 4)
    (progn
      (setq result (rbdwlp:trim-layout *rbdwlp-plan*) *rbdwlp-trimmed* result *rbdwlp-stage* 5)
      (rbdwlp:start-preview) (rbdwlp:show-layout (car result))
      (princ (strcat "\n04.5 已预览 " (itoa (cadr result)) " 条尺寸的引出线收短效果。下一步 RBDW046 确认应用。"))))
  (princ))

(defun c:RBDW04CLEAR ()
  (rbdwlp:preview-clear) (princ "\n已清除本图 04 预览。") (princ))

(princ "\n已加载 04.5_收短尺寸引出线。命令 RBDW045。") (princ)