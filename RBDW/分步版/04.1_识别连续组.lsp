;; Command source: src/cad/rbdw/layout_041.lsp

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

(defun rbdw03:outline-components (sources / source data owner ref buckets key bucket pool queue current other result component)
  (foreach source sources
    (setq data (cadr source) owner (rbdw02:owner data))
    (if owner
      (progn
        (setq key (list (strcase (cdr (assoc 8 data))) owner)
              ref (rbdw:ref-info (entget (cdr (assoc -1 data)) '("RBDW-REF")))
              current (list 0 (car source) ref key data)
              bucket (assoc key buckets))
        (if bucket
          (setq buckets (subst (cons key (cons current (cdr bucket))) bucket buckets))
          (setq buckets (cons (list key current) buckets))))))
  (foreach bucket buckets
    (setq pool (cdr bucket))
    (while pool
      (setq component nil queue (list (car pool)) pool (cdr pool))
      (while queue
        (setq current (car queue) queue (cdr queue) component (cons current component))
        (foreach other pool
          (if (or (rbdw03:chain-adjacent-p current other)
                  (rbdw03:chain-adjacent-p (cons 1 (cdr current)) other))
            (setq queue (cons other queue) pool (vl-remove other pool)))))
      (if (cdr component) (setq result (cons component result)))))
  (vl-sort result '(lambda (a b)
    (< (cdr (assoc 5 (nth 4 (car a)))) (cdr (assoc 5 (nth 4 (car b))))))))

(defun rbdw03:outline-existing (/ set i entity data stamp points out)
  (setq set (ssget "_X" '((0 . "DIMENSION") (8 . "RBDW-DIM-GROUP") (410 . "Model") (-3 ("RBDW-GROUP"))))
        i 0)
  (repeat (if set (sslength set) 0)
    (setq entity (ssname set (float i)) i (1+ i) data (entget entity '("RBDW-GROUP" "ACAD"))
          stamp (cdr (assoc "RBDW-GROUP" (cdr (assoc -3 data))))
          points (mapcar 'cdr (vl-remove-if-not '(lambda (entry) (= 1010 (car entry))) stamp)))
    (if (and (= 2 (length points)) (rbdw03:visible-p data))
      (setq out (cons (list (mapcar 'cdr (list (car stamp) (cadr stamp))) (rbdw:bounds points) data) out))))
  out)

(defun rbdw03:visible-p (data / layer)
  (setq layer (tblsearch "LAYER" (cdr (assoc 8 data))))
  (and (not (equal 1 (cdr (assoc 60 data))))
       (> (cdr (assoc 62 layer)) 0) (= 0 (logand 1 (cdr (assoc 70 layer))))))

(defun rbdw03:chain-adjacent-p (a b / dir first second across)
  (setq dir (car a) first (cadr a) second (cadr b) across (- 1 dir))
  (and (or (equal (nth (+ dir 2) first) (nth dir second) 1e-6)
           (equal (nth (+ dir 2) second) (nth dir first) 1e-6))
       (< (+ (max (nth across first) (nth across second)) 1e-6)
          (min (nth (+ across 2) first) (nth (+ across 2) second)))))

(defun rbdwlp:source (source / data reference)
  (setq data (cadr source) reference (entget (cdr (assoc -1 data)) '("RBDW-REF")))
  (list 0 (car source) (rbdw:ref-info reference)
        (list (strcase (cdr (assoc 8 data))) (rbdw02:owner data)) data))

(defun rbdwlp:near-p (a b)
  (and (numberp a) (numberp b) (equal a b 1e-6)))

(defun rbdwlp:adjacent-p (a b)
  (or (rbdw03:chain-adjacent-p a b) (rbdw03:chain-adjacent-p (cons 1 (cdr a)) b)))

(defun rbdwlp:unbranched (component / edges count pieces item)
  (foreach item component
    (setq count (length (vl-remove-if-not '(lambda (other) (rbdwlp:adjacent-p item other)) component))
          edges (+ (cond (edges) (0)) count))
    (if (> count 2) (setq pieces T)))
  (and (not pieces) (< (cond (edges) (0)) (* 2 (length component)))))

(defun rbdwlp:components (sources / authored items result component item)
  (setq authored (mapcar 'rbdwlp:source sources) items authored)
  (foreach component (rbdw03:outline-components sources)
    (foreach item component (setq items (vl-remove item items)))
    (if (rbdwlp:unbranched component)
      (setq result (cons component result))
      (foreach item component (setq result (cons (list item) result)))))
  (append (reverse result) (mapcar 'list items)))

(defun rbdwlp:span-p (span lo hi axis / a b)
  (setq a (car span) b (cadr span))
  (and (or (rbdwlp:near-p a lo) (rbdwlp:near-p a hi) (rbdwlp:near-p b lo) (rbdwlp:near-p b hi))
       (vl-every '(lambda (p) (or (rbdwlp:near-p p lo) (rbdwlp:near-p p hi) (rbdwlp:near-p p axis)))
                 (list a b))))

(defun rbdwlp:claims (all index / item box dir lo hi ref span row claims)
  (foreach item all
    (setq box (cadr item))
    (foreach dir '(0 1)
      (setq lo (nth dir box) hi (nth (+ dir 2) box) ref (if (caddr item) (nth dir (caddr item))))
      (foreach span (cdr (assoc (list dir (nth (if (= 0 dir) 1 2) box)) index))
        (if (rbdwlp:span-p span lo hi ref)
          (progn
            (setq row (assoc (caddr span) claims))
            (if row
              (setq claims (cons (append row (list item)) (vl-remove row claims)))
              (setq claims (cons (list (caddr span) dir span item) claims))))))))
  claims)

(defun rbdwlp:read (window / ranges selected all index claims existing)
  (setq ranges (caddr (rbdw:ranges window nil)) all (mapcar 'rbdwlp:source (caddr (rbdw:ranges nil nil)))
        selected (mapcar 'rbdwlp:source ranges) index (rbdw02:dimension-index nil)
        claims (vl-remove-if-not '(lambda (row)
                  (vl-some '(lambda (item) (member item selected)) (cdddr row))) (rbdwlp:claims all index))
        existing (rbdw03:outline-existing))
  (list ranges claims existing
    (mapcar '(lambda (row) (entget (car row) '("*"))) claims)
    selected))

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

(defun rbdwlp:start-preview ()
  (rbdwlp:preview-layer)
  (rbdwlp:preview-clear))

(defun c:RBDW04CLEAR ()
  (rbdwlp:preview-clear) (princ "\n已清除本图 04 预览。") (princ))

(defun c:RBDW041 (/ a b window input components)
  (cond
    ((<= (getvar "CVPORT") 1) (princ "\n请在模型空间运行 RBDW041。"))
    ((and (setq a (getpoint "\n04.1 框选 036 已出图的钢筋范围，第一个角点："))
          (setq b (getcorner a "\n对角点：")))
     (setq window (rbdw:bounds (list a b)) input (rbdwlp:read window)
           components (rbdwlp:components (car input)))
     (rbdwlp:start-preview)
     (if components
       (progn
         (setq *rbdwlp-session* (list (getvar "DWGPREFIX") (getvar "DWGNAME") window input components)
               *rbdwlp-stage* 1)
         (rbdwlp:show-groups components)
         (princ (strcat "\n04.1 已读 " (itoa (length (car input))) " 块，分为 " (itoa (length components))
                        " 组。青、洋红相间显示。下一步 RBDW042。")))
       (progn
         (setq *rbdwlp-session* nil)
         (princ "\n框内没有完整的 RB09 出图范围。")))))
  (princ))

(defun c:RBDW04CLEAR ()
  (rbdwlp:preview-clear) (princ "\n已清除本图 04 预览。") (princ))

(princ "\n已加载 04.1_识别连续组。命令 RBDW041。") (princ)