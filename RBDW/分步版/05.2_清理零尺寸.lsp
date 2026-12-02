;; Command source: src/cad/rbdw/sheet_052.lsp

(defun rbdw:bounds (points / xs ys)
  (setq xs (mapcar 'car points) ys (mapcar 'cadr points))
  (list (apply 'min xs) (apply 'min ys) (apply 'max xs) (apply 'max ys)))

(defun rbdw:inside (box point)
  (and (<= (car box) (car point) (nth 2 box))
       (<= (cadr box) (cadr point) (nth 3 box))))

(defun rbdw:vertices (data / row points)
  (foreach row data (if (= (car row) 10) (setq points (cons (cdr row) points))))
  (reverse points))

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

(defun rbdw03:outline-scale (style / scale)
  (setq scale (rbdw03:style-number (tblsearch "DIMSTYLE" style) 40 (getvar "DIMSCALE")))
  (if (> scale 0.0) scale (/ 1.0 (getvar "CANNOSCALEVALUE"))))

(defun rbdw03:overlap (a b)
  (and (< (max (car a) (car b)) (min (nth 2 a) (nth 2 b)))
       (< (max (cadr a) (cadr b)) (min (nth 3 a) (nth 3 b)))))

(defun rbdw03:visible-p (data / layer)
  (setq layer (tblsearch "LAYER" (cdr (assoc 8 data))))
  (and (not (equal 1 (cdr (assoc 60 data))))
       (> (cdr (assoc 62 layer)) 0) (= 0 (logand 1 (cdr (assoc 70 layer))))))

(defun rbdw03:pad (box amount)
  (mapcar '+ box (list (- amount) (- amount) amount amount)))

(defun rbdw03:rotated-box (origin angle lo hi / co si)
  (setq co (cos angle) si (sin angle))
  (rbdw:bounds (mapcar '(lambda (point)
    (list (+ (car origin) (- (* (car point) co) (* (cadr point) si)))
          (+ (cadr origin) (+ (* (car point) si) (* (cadr point) co)))))
    (list lo hi (list (car lo) (cadr hi)) (list (car hi) (cadr lo))))))

(defun rbdw03:entity-bounds (data / kind point extent radius width height align dx dy rotation)
  (setq kind (cdr (assoc 0 data)) point (cdr (assoc 10 data)))
  (cond
    ((= kind "LINE") (rbdw:bounds (list point (cdr (assoc 11 data)))))
    ((= kind "SOLID")
      (rbdw:bounds (mapcar '(lambda (code) (cdr (assoc code data))) '(10 11 12 13))))
    ((= kind "LWPOLYLINE")
      (rbdw03:pad (rbdw:bounds (rbdw:vertices data)) (/ (cond ((cdr (assoc 43 data))) (0.0)) 2.0)))
    ((= kind "CIRCLE")
      (setq radius (cdr (assoc 40 data)))
      (rbdw03:pad (rbdw:bounds (list point)) radius))
    ((and (= kind "TEXT") (setq extent (textbox data)))
      (rbdw03:rotated-box point (cond ((cdr (assoc 50 data))) (0.0)) (car extent) (cadr extent)))
    ((= kind "MTEXT")
      (setq align (1- (cond ((cdr (assoc 71 data))) (1)))
            width (cond ((cdr (assoc 42 data))) ((cdr (assoc 41 data))) (0.0))
            height (cond ((cdr (assoc 43 data))) ((cdr (assoc 40 data))) (0.0))
            rotation (cond ((cdr (assoc 50 data)))
                           ((assoc 11 data) (angle '(0.0 0.0 0.0) (cdr (assoc 11 data))))
                           (T 0.0))
            dx (* -0.5 (rem align 3) width) dy (* 0.5 (fix (/ align 3)) height))
      (if (and (> width 0.0) (> height 0.0))
        (rbdw03:rotated-box point rotation (list dx (- dy height)) (list (+ dx width) dy))))))

(defun rbdw03:rendered-label (data / name entity part box points)
  (if (setq name (cdr (assoc 2 data)))
    (progn
      (setq entity (cdr (assoc -2 (tblsearch "BLOCK" name))))
      (while (and entity (/= "ENDBLK" (cdr (assoc 0 (setq part (entget entity))))))
        (if (and (member (cdr (assoc 0 part)) '("TEXT" "MTEXT")) (setq box (rbdw03:entity-bounds part)))
          (setq points (cons (list (car box) (cadr box)) (cons (list (nth 2 box) (nth 3 box)) points))))
        (setq entity (entnext entity)))))
  (if points (rbdw:bounds points)))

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

(defun rbdw03:band (dir lo hi across half)
  (if (= 0 dir) (list lo (- across half) hi (+ across half))
    (list (- across half) lo (+ across half) hi)))

(defun rbdw03:shift-point (point dir delta)
  (if (= dir 0) (list (car point) (+ (cadr point) delta) (caddr point))
    (list (+ (car point) delta) (cadr point) (caddr point))))

(defun rbdwlp:extension-override (key overrides / pair)
  (if (setq pair (member (cons 1070 key) overrides)) (cdadr pair)))

(defun rbdw051:in-window-p (row window / box center)
  (setq box (nth 5 row))
  (if box (setq center (list (/ (+ (car box) (caddr box)) 2.0) (/ (+ (cadr box) (cadddr box)) 2.0) 0.0)))
  (or (and center (rbdw:inside window (trans center 0 1)))
      (vl-every '(lambda (pt) (rbdw:inside window (trans pt 0 1))) (nth 4 row))))

(defun rbdw051:target-p (row / data layer)
  (setq data (car row) layer (tblsearch "LAYER" (cdr (assoc 8 data))))
  (and (= 0 (logand 4 (cdr (assoc 70 layer))))
       (member (cdr (assoc 1 data)) '(nil "" "<>"))))

(defun rbdw05:read (with-labels / set i data axis points span rows)
  (setq set (ssget "_X" '((0 . "DIMENSION") (8 . "RBDW-DIM,RBDW-DIM-GROUP") (410 . "Model"))) i 0)
  (repeat (if set (sslength set) 0)
    (setq data (entget (ssname set (float i)) '("*")) i (1+ i) axis nil)
    (if (and (rbdw03:visible-p data) (assoc 10 data) (assoc 13 data) (assoc 14 data)
             (= 0 (logand 7 (cdr (assoc 70 data))))
             (or (null (assoc 210 data)) (equal (cdr (assoc 210 data)) '(0.0 0.0 1.0) 1e-8)))
      (setq axis (cond ((equal (cdr (assoc 50 data)) 0.0 1e-8) 0)
                       ((equal (cdr (assoc 50 data)) (/ pi 2.0) 1e-8) 1))))
    (if axis
      (progn
        (setq points (rbdw:original-anchors data) span (mapcar '(lambda (pt) (nth axis pt)) points))
        (setq rows (cons (list data axis (min (car span) (cadr span)) (max (car span) (cadr span))
                          points (if with-labels (rbdw03:rendered-label data))) rows)))))
  (reverse rows))

(defun rbdw05:editable-p (row window / data layer)
  (setq data (car row) layer (tblsearch "LAYER" (cdr (assoc 8 data))))
  (and (= 0 (logand 4 (cdr (assoc 70 layer))))
       (= 0 (logand 128 (cdr (assoc 70 data))))
       (member (cdr (assoc 1 data)) '(nil "" "<>"))
       (vl-every '(lambda (pt) (rbdw:inside window (trans pt 0 1))) (nth 4 row))))

(defun rbdw05:specs (/ set i data text box boxes)
  (setq set (ssget "_X" '((0 . "TEXT,MTEXT") (8 . "RB09-?-?-DRAW") (410 . "Model"))) i 0)
  (repeat (if set (sslength set) 0)
    (setq data (entget (ssname set (float i))) i (1+ i) text (cdr (assoc 1 data)))
    (if (and text (or (vl-string-search "@" text) (vl-string-search "＠" text))
             (rbdw03:visible-p data) (setq box (rbdw03:entity-bounds data)))
      (setq boxes (cons box boxes))))
  boxes)

(defun rbdw05:lane (row)
  (nth (- 1 (cadr row)) (cdr (assoc 10 (car row)))))

(defun rbdw05:chain-key (row / data stamp)
  (setq data (car row) stamp (assoc "RBDW-GROUP" (cdr (assoc -3 data))))
  (list (cadr row) (rbdw05:lane row)
        (if stamp stamp (nth (- 1 (cadr row)) (car (nth 4 row))))))

(defun rbdw05:units (rows window / row key bucket buckets ordered item run units)
  (foreach row rows
    (if (and (nth 5 row) (> (- (cadddr row) (caddr row)) (+ 50.0 1e-6)) (rbdw05:editable-p row window))
      (progn
        (setq key (rbdw05:chain-key row) bucket (assoc key buckets))
        (setq buckets (cons (cons key (cons row (cdr bucket))) (vl-remove bucket buckets))))))
  (foreach bucket (reverse buckets)
    (setq run nil ordered (vl-sort (cdr bucket) '(lambda (a b)
      (if (= (caddr a) (caddr b))
        (< (cdr (assoc 5 (car a))) (cdr (assoc 5 (car b)))) (< (caddr a) (caddr b))))))
    (foreach item ordered
      (if (and run (not (equal (cadddr (car run)) (caddr item) 1e-6)))
        (setq units (cons (reverse run) units) run nil))
      (setq run (cons item run)))
    (if run (setq units (cons (reverse run) units))))
  (reverse units))

(defun rbdw05:overlaps-p (box boxes)
  (and box (vl-some '(lambda (other) (rbdw03:overlap box other)) boxes)))

(defun rbdw05:translated (data dir delta / item output)
  (foreach item data
    (if (member (car item) '(10 11))
      (setq item (cons (car item) (rbdw03:shift-point (cdr item) dir delta))))
    (setq output (cons item output)))
  (reverse output))

(defun rbdw05:effective (length gap cap)
  (max 0.0 (if cap (min cap (- length gap)) (- length gap))))

(defun rbdw05:route-ok-p (row delta / data dir lane next style scale os cap fixed gap size)
  (setq data (car row) dir (cadr row) lane (rbdw05:lane row) next (+ lane delta)
        style (tblsearch "DIMSTYLE" (cdr (assoc 3 data))) scale (rbdw03:outline-scale (cdr (assoc 3 data)))
        size (car (rbdw03:size data)) os (cdr (assoc "ACAD" (cdr (assoc -3 data))))
        fixed (cond ((rbdwlp:extension-override 290 os)) ((rbdw03:style-number style 290 (getvar "DIMFXLON"))))
        gap (* scale (cond ((rbdwlp:extension-override 42 os)) ((rbdw03:style-number style 42 (getvar "DIMEXO"))))))
  (if (member fixed '(1 T))
    (setq cap (* scale (cond ((rbdwlp:extension-override 49 os)) ((rbdw03:style-number style 49 (getvar "DIMFXL")))))))
  (vl-every '(lambda (code / along old new)
    (setq along (nth (- 1 dir) (cdr (assoc code data)))
          old (rbdw05:effective (abs (- lane along)) gap cap)
          new (rbdw05:effective (abs (- next along)) gap cap))
    (and (>= (* (- lane along) (- next along)) 0.0)
         (<= new (+ 1e-6 (if cap old (max old (* 3.5 size))))))) '(13 14)))

(defun rbdw05:clear (/ set i)
  (setq set (ssget "_X" '((8 . "RBDW05-PREVIEW") (410 . "Model") (-3 ("RBDW05-PREVIEW")))) i 0)
  (repeat (if set (sslength set) 0)
    (entdel (ssname set (float i))) (setq i (1+ i)))
  (redraw))

(defun rbdw05:preview-layer (/ layer)
  (if (not (tblsearch "LAYER" "RBDW05-PREVIEW"))
    (entmake '((0 . "LAYER") (100 . "AcDbSymbolTableRecord") (100 . "AcDbLayerTableRecord")
               (2 . "RBDW05-PREVIEW") (70 . 0) (62 . 4) (6 . "Continuous") (290 . 0))))
  (regapp "RBDW05-PREVIEW")
  (if (setq layer (tblsearch "LAYER" "RBDW05-PREVIEW"))
    (and (> (cdr (assoc 62 layer)) 0) (= 0 (logand 5 (cdr (assoc 70 layer)))))))

(defun rbdw05:mark (box color / a b c d)
  (setq a (car box) b (cadr box) c (caddr box) d (cadddr box))
  (entmake (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") '(8 . "RBDW05-PREVIEW") (cons 62 color)
                 '(100 . "AcDbPolyline") '(90 . 4) '(70 . 1)
                 (list 10 a b) (list 10 c b) (list 10 c d) (list 10 a d)
                 '(-3 ("RBDW05-PREVIEW" (1000 . "CHECKPOINT"))))))

(defun rbdw05:preview-dim (data / acad geometry item)
  (setq acad (assoc "ACAD" (cdr (assoc -3 data))))
  (foreach item data
    (cond
      ((member (car item) '(-1 -3 2 5 42 60 62 67 102 330 360 410 420 430)) nil)
      ((= 8 (car item)) (setq geometry (cons '(62 . 4) (cons '(8 . "RBDW05-PREVIEW") geometry))))
      (T (setq geometry (cons item geometry)))))
  (if (entmake (append (reverse geometry)
                 (list (cons -3 (append '(("RBDW05-PREVIEW" (1000 . "CHECKPOINT"))) (if acad (list acad)))))))
    (entlast)))

(defun rbdw05:shift-box (box dir delta)
  (mapcar '+ box (if (= dir 0) (list 0.0 delta 0.0 delta) (list delta 0.0 delta 0.0))))

(defun rbdw05:line-box (row delta / size)
  (setq size (rbdw03:size (car row)))
  (rbdw03:band (cadr row) (- (caddr row) (cadr size)) (+ (cadddr row) (cadr size))
               (+ (rbdw05:lane row) delta) (max 1e-6 (* 0.08 (car size)))))

(defun rbdw05:clearance-p (row label delta specs number-boxes / pad trace)
  (setq pad (* 0.12 (car (rbdw03:size (car row)))) trace (rbdw05:line-box row delta))
  (and label (not (rbdw05:overlaps-p (rbdw03:pad label pad) (append specs number-boxes)))
       (not (rbdw05:overlaps-p trace (append specs number-boxes)))))

(defun rbdw05:trial (rows delta specs boxes / row data entity label made edits marks pass)
  (setq pass T)
  (foreach row rows
    (if pass
      (progn
        (setq data (rbdw05:translated (car row) (cadr row) delta) entity (rbdw05:preview-dim data))
        (if entity (setq made (cons entity made)))
        (if (and entity (setq label (rbdw03:rendered-label (entget entity)))
                 (rbdw05:clearance-p row label delta specs (append marks boxes)))
          (setq edits (cons (list (car row) data) edits) marks (cons label marks))
          (setq pass nil)))))
  (if pass (list edits marks) (progn (foreach entity made (entdel entity)) nil)))

(defun rbdw05:move-unit (rows specs boxes / unit factor delta result)
  (setq unit (apply 'max (mapcar '(lambda (row) (max 1e-6 (car (rbdw03:size (car row))))) rows)))
  (foreach factor '(0.8 -0.8 1.2 -1.2 1.7 -1.7 2.4 -2.4 3.2 -3.2)
    (if (and (null result) (setq delta (* unit factor))
             (vl-every '(lambda (row)
               (and (rbdw05:route-ok-p row delta)
                    (rbdw05:clearance-p row (rbdw05:shift-box (nth 5 row) (cadr row) delta)
                                        delta specs boxes))) rows))
      (setq result (rbdw05:trial rows delta specs boxes))))
  result)

(defun rbdw05:plan-layout (rows window / specs units unit clashes boxes result edits moved placed blocked row)
  (setq specs (rbdw05:specs) units (rbdw05:units rows window))
  (foreach unit units
    (if (setq clashes (vl-remove-if-not '(lambda (row) (rbdw05:overlaps-p (nth 5 row) specs)) unit))
      (progn
        (setq boxes (append placed (vl-remove nil (mapcar '(lambda (row)
                  (if (not (or (member row unit) (member row moved))) (nth 5 row))) rows))))
        (if (setq result (rbdw05:move-unit unit specs boxes))
          (setq edits (append (car result) edits) placed (append (cadr result) placed) moved (append unit moved))
          (setq blocked (append clashes blocked))))))
  (foreach row blocked (rbdw05:mark (rbdw03:pad (nth 5 row) (* 0.2 (car (rbdw03:size (car row))))) 2))
  (princ (strcat "\n05.1 青色拟移动 " (itoa (length edits)) " 条，黄框保留原位 " (itoa (length blocked)) " 条。"))
  edits)

(defun rbdw052:zero-text-p (text / number)
  (if (member (substr text 1 4) '("\\A0;" "\\A1;" "\\A2;"))
    (setq text (substr text 5)))
  (and (wcmatch text "*0*") (not (wcmatch text "*[~0.,]*"))
       (setq number (distof (vl-string-translate "," "." text) 2))
       (= number 0.0)))

(defun rbdw052:rendered-zero-p (data / block entity part texts)
  (if (setq block (cdr (assoc 2 data)))
    (setq entity (cdr (assoc -2 (tblsearch "BLOCK" block)))))
  (while (and entity (/= "ENDBLK" (cdr (assoc 0 (setq part (entget entity))))))
    (if (member (cdr (assoc 0 part)) '("TEXT" "MTEXT"))
      (setq texts (cons (cdr (assoc 1 part)) texts)))
    (setq entity (entnext entity)))
  (and (= 1 (length texts)) (car texts) (rbdw052:zero-text-p (car texts))))

(defun rbdw052:zero-p (data span / measured)
  (setq measured (cdr (assoc 42 data)))
  (and (numberp measured)
       ;; Half the drawing's 0.001 mm resolution. Also require CAD to show zero.
       (or (and (<= span 1e-6) (<= (abs measured) 1e-6))
           (and (< span 0.0005) (< (abs measured) 0.0005)
                (rbdw052:rendered-zero-p data)))))

(defun rbdw05:plan-zero (rows window)
  (rbdw052:plan-selected (vl-remove-if-not '(lambda (row) (rbdw051:in-window-p row window)) rows)))

(defun rbdw052:plan-selected (rows / row data label size p stamp edits)
  (foreach row rows
    (setq data (car row))
    (if (and (rbdw052:zero-p data (- (cadddr row) (caddr row))) (rbdw051:target-p row))
      (progn
        (setq label (nth 5 row) p (cdr (assoc 10 data)) stamp (assoc -3 data)
              size (max 1e-6 (* 0.5 (car (rbdw03:size data)))))
        (rbdw05:mark (rbdw03:pad (cond (label) ((rbdw:bounds (list p)))) size) 6)
        (setq edits (cons (list data (if (assoc 60 data)
          (subst '(60 . 1) (assoc 60 data) data)
          (append (vl-remove stamp data) '((60 . 1)) (if stamp (list stamp))))) edits)))))
  (princ (strcat "\n05.2 洋红框标出 " (itoa (length edits)) " 条零尺寸（含三位小数下的显示零）。"))
  edits)

(defun rbdw05:write (edits / group result touched entry entity data)
  (setq group (= 1 (logand 9 (getvar "UNDOCTL"))))
  (if group (command "_.UNDO" "_Begin"))
  (setq result (vl-catch-all-apply '(lambda ()
    (foreach entry edits
      (setq data (car entry) entity (cdr (assoc -1 data)))
      (if (not (equal data (entget entity '("*")))) (exit))
      (if (not (entmod (cadr entry))) (exit))
      (setq touched (cons data touched))
      (entupd entity)) T) nil))
  (if (vl-catch-all-error-p result)
    (progn (foreach data touched (entmod data) (entupd (cdr (assoc -1 data)))) (setq result nil)))
  (if group (command "_.UNDO" "_End"))
  result)

(defun rbdw05:run (mode / *error* a b window rows edits answer)
  (defun *error* (message)
    (rbdw05:clear) (if message (princ (strcat "\n本步已结束。" message))) (princ))
  (cond
    ((<= (getvar "CVPORT") 1) (princ "\n请在模型空间运行图面整理。"))
    ((and (setq a (getpoint "\n框选已出图的钢筋和定位尺寸，第一个角点："))
          (setq b (getcorner a "\n对角点：")))
     (setq window (rbdw:bounds (list a b)) rows (rbdw05:read T))
     (if (rbdw05:preview-layer)
       (progn
         (rbdw05:clear)
         (setq edits (if (eq mode 'LAYOUT) (rbdw05:plan-layout rows window) (rbdw05:plan-zero rows window)))
         (if edits
           (progn
             (initget "Apply") (setq answer (getkword "\n应用预览 [应用(Apply)] <保留原图>："))
             (if (= answer "Apply")
               (progn
                 (rbdw05:clear)
                 (if (rbdw05:write edits)
                   (princ (strcat "\n已应用 " (itoa (length edits)) " 条尺寸的整理。"))
                   (princ "\n整理失败，已恢复原尺寸。")))))))
       (princ "\n请打开、解冻并解锁 RBDW05-PREVIEW 图层。"))))
  (princ))

(defun c:RBDW05CLEAR () (rbdw05:clear) (princ "\n已清除第 05 步的预览。") (princ))

(defun c:RBDW052 () (rbdw05:run 'ZERO))

(defun c:RBDW05CLEAR () (rbdw05:clear) (princ "\n已清除第 05 步的预览。") (princ))

(princ "\n已加载 05.2_清理零尺寸。命令 RBDW052。") (princ)