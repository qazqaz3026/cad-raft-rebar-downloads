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
             (vl-every '(lambda (p) (rbdw:inside window (trans p 0 1))) vertices))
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

(defun rbdw:preview-line (a b color)
  (grdraw (trans a 0 1) (trans b 0 1) color 1))

(defun rbdw:preview-box (box color / a b c d)
  (setq a (list (car box) (cadr box)) b (list (nth 2 box) (cadr box))
        c (cddr box) d (list (car box) (nth 3 box)))
  (rbdw:preview-line a b color) (rbdw:preview-line b c color)
  (rbdw:preview-line c d color) (rbdw:preview-line d a color))

(defun rbdw:preview-span (a b position dir color / p q)
  (setq p (rbdw:point-across a dir position) q (rbdw:point-across b dir position))
  (rbdw:preview-line a p color)
  (rbdw:preview-line p q color)
  (rbdw:preview-line q b color))

(defun rbdw:axis-coordinate (value)
  (if value (rtos value 2 3) "无"))

;; Original origins still identify the span after the annotation is routed.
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

(defun rbdw02:split-span (spans lo hi / cut)
  (vl-some '(lambda (left)
    (setq cut (cadr left))
    (and (equal (car left) lo 1e-6) (< (+ lo 1e-6) cut (- hi 1e-6))
         (vl-some '(lambda (right)
           (and (equal (car right) cut 1e-6) (equal (cadr right) hi 1e-6))) spans))) spans))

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

(defun rbdw02:coverage (sources index / source box data draw owner dir lo hi spans split full item covered totals)
  (foreach source sources
    (setq box (car source) data (cadr source)
          draw (strcat (substr (strcase (cdr (assoc 8 data))) 1 8) "-DRAW")
          owner (rbdw02:owner data))
    (foreach dir '(0 1)
      (setq lo (nth dir box) hi (nth (+ dir 2) box)
            spans (cdr (assoc (list dir (nth (if (= 0 dir) 1 2) box)) index))
            split (rbdw02:split-span spans lo hi) full nil)
      (foreach item spans
        (if (and (equal (car item) lo 1e-6) (equal (cadr item) hi 1e-6))
          (progn
            (setq full T)
            (if (and split (not (member (caddr item) totals)))
              (setq totals (cons (caddr item) totals))))))
      (if (and (or split full) owner (equal dir (rbdw02:bar-direction data)))
        (setq covered (cons (list draw owner box dir lo hi) covered)))))
  (list totals covered))

(defun rbdw02:legacy-length-p (data marks / text point owner)
  (setq text (cdr (assoc 1 data)) point (cdr (assoc 11 data)) owner (rbdw02:owner data))
  (and owner point text (/= text "") (not (wcmatch text "*[~0-9]*"))
       (equal 7 (cdr (assoc 62 data))) (equal 1 (cdr (assoc 72 data)))
       (vl-some '(lambda (mark)
         (and (equal (strcase (cdr (assoc 8 data))) (car mark)) (equal owner (cadr mark))
              (rbdw:inside (caddr mark) point)
              (equal (nth (nth 3 mark) point) (/ (+ (nth 4 mark) (nth 5 mark)) 2.0) 1e-6)
              (<= (abs (- (atof text) (- (nth 5 mark) (nth 4 mark)))) 0.500001))) marks)))

(defun rbdw02:legacy-lengths (marks / set i entity out)
  (if marks
    (progn
      (setq set (ssget "_X" '((0 . "TEXT") (8 . "RB09-?-?-DRAW") (410 . "Model") (-3 ("RBWF")))) i 0)
      (repeat (if set (sslength set) 0)
        (setq entity (ssname set (float i)) i (1+ i))
        (if (rbdw02:legacy-length-p (entget entity '("RBWF")) marks)
          (setq out (cons entity out))))))
  out)

;; Legacy RB09 stores the green net-length line halves and SOLIDs separately.
;; Match the original geometry even when the old text has already been removed.
(defun rbdw02:green-index (/ set i data owner key group index)
  (setq set (ssget "_X" '((0 . "LINE,SOLID") (8 . "RB09-?-?-DRAW") (62 . 3)
                          (410 . "Model") (-3 ("RBWF")))) i 0)
  (repeat (if set (sslength set) 0)
    (setq data (entget (ssname set (float i)) '("RBWF")) i (1+ i))
    (if (setq owner (rbdw02:owner data))
      (progn
        (setq key (list (strcase (cdr (assoc 8 data))) owner) group (assoc key index))
        (if group (setq index (subst (cons key (cons data (cdr group))) group index))
          (setq index (cons (list key data) index))))))
  index)

(defun rbdw02:green-half (data mark / p q dir cross lo hi)
  (if (= "LINE" (cdr (assoc 0 data)))
    (progn
      (setq p (cdr (assoc 10 data)) q (cdr (assoc 11 data))
            dir (nth 3 mark) cross (nth (- 1 dir) p)
            lo (min (nth dir p) (nth dir q)) hi (max (nth dir p) (nth dir q)))
      (if (and (rbdw:inside (nth 2 mark) p) (rbdw:inside (nth 2 mark) q)
               (equal cross (nth (- 1 dir) q) 1e-6) (> hi (+ lo 1e-6)))
        (list lo hi cross data)))))

(defun rbdw02:green-arrow-p (data dir tip cross depth sign / p a b base half)
  (if (= "SOLID" (cdr (assoc 0 data)))
    (progn
      (setq p (cdr (assoc 10 data)) a (cdr (assoc 11 data)) b (cdr (assoc 12 data))
            base (+ tip (* sign depth)) half (* 0.20 depth))
      (and (equal (nth dir p) tip 1e-6) (equal (nth (- 1 dir) p) cross 1e-6)
           (equal (nth dir a) base 1e-6) (equal (nth dir b) base 1e-6)
           (equal (min (nth (- 1 dir) a) (nth (- 1 dir) b)) (- cross half) 1e-6)
           (equal (max (nth (- 1 dir) a) (nth (- 1 dir) b)) (+ cross half) 1e-6)
           (equal b (cdr (assoc 13 data)) 1e-6)))))

(defun rbdw02:green-for-mark (mark items / box dir across lo hi middle depth data half left right
    a b cross start finish out seen)
  (setq box (nth 2 mark) dir (nth 3 mark) lo (nth 4 mark) hi (nth 5 mark)
        across (- (nth (- 3 dir) box) (nth (- 1 dir) box))
        middle (/ (+ lo hi) 2.0) depth (min 200.0 (* 0.20 across) (* 0.12 (- hi lo))))
  (foreach data items
    (if (setq half (rbdw02:green-half data mark))
      (cond
        ((and (equal lo (car half) 1e-6) (< (cadr half) middle)) (setq left (cons half left)))
        ((and (equal hi (cadr half) 1e-6) (> (car half) middle)) (setq right (cons half right))))))
  (foreach a left
    (setq cross (caddr a)
          seen (vl-remove-if-not '(lambda (b)
            (and (equal cross (caddr b) 1e-6) (equal (+ (cadr a) (car b)) (+ lo hi) 1e-6))) right))
    (if (= 1 (length seen))
      (progn
        (setq b (car seen)
              start (vl-remove-if-not '(lambda (d) (rbdw02:green-arrow-p d dir lo cross depth 1.0)) items)
              finish (vl-remove-if-not '(lambda (d) (rbdw02:green-arrow-p d dir hi cross depth -1.0)) items))
        (if (and (= 1 (length start)) (= 1 (length finish)))
          (setq out (cons (mapcar '(lambda (d) (cdr (assoc -1 d)))
                       (list (nth 3 a) (nth 3 b) (car start) (car finish))) out))))))
  (if (= 1 (length out)) (car out)))

(defun rbdw02:legacy-green (marks / index mark entity out)
  (if marks
    (progn
      (setq index (rbdw02:green-index))
      (foreach mark marks
        (foreach entity (rbdw02:green-for-mark mark (cdr (assoc (list (car mark) (cadr mark)) index)))
          (if (not (member entity out)) (setq out (cons entity out)))))))
  out)

(defun rbdw02:remove (entities / *error* entity erased)
  (defun *error* (message)
    (foreach entity erased (entdel entity))
    (princ (strcat "\n标注整理已撤回。原因：" message)) (princ))
  (foreach entity entities
    (if (entdel entity) (setq erased (cons entity erased)) (exit)))
  T)

(defun rbdw02:run (review / a b window sources coverage totals lengths green entity)
  (cond
    ((<= (getvar "CVPORT") 1) (princ "\n请在模型空间运行 RBDW02。"))
    ((and (setq a (getpoint "\n框选已识别的钢筋范围，第一个角点："))
          (setq b (getcorner a "\n对角点：")))
      (setq window (rbdw:bounds (list a b)) sources (caddr (rbdw:ranges window nil)))
      (if sources
        (progn
          (setq coverage (rbdw02:coverage sources (rbdw02:dimension-index window))
                totals (car coverage) lengths (rbdw02:legacy-lengths (cadr coverage))
                green (rbdw02:legacy-green (cadr coverage)))
          (cond
            (review
              (redraw)
              (foreach entity (append totals lengths green) (redraw entity 3))
              (princ (strcat "\n02A 待省略的重复 CAD 尺寸 " (itoa (length totals))
                " 条，待移除的旧净长文字 " (itoa (length lengths)) " 个，旧绿色箭头 " (itoa (/ (length green) 4))
                " 组。候选已临时高亮。")))
            ((or totals lengths green)
              (if (rbdw02:remove (append totals lengths green))
                (princ (strcat "\n02 标注整理完成。移除重复总尺寸 " (itoa (length totals))
                  " 条，移除已有定位尺寸覆盖的净长文字 " (itoa (length lengths))
                  " 个，绿色净长线和箭头 " (itoa (/ (length green) 4)) " 组。"))))
            ((cadr coverage) (princ "\n02 无需清理。已核对定位尺寸，没找到重复总尺寸或对应的旧净长标记。"))
            ((vl-some '(lambda (source)
                (rbdw:ref-info (entget (cdr (assoc -1 (cadr source))) '("RBDW-REF")))) sources)
              (princ "\n02 已有范围和参考轴记录，尚未生成正式尺寸。旧标记暂时保留，继续 RBDW03 取整并同步出图。"))
            (T (princ "\n02 未找到能完整表示筋长的定位尺寸，原净长标记保留。可先运行 RBDW01。"))))
        (princ "\n框内没有完整的 RBZD 钢筋范围。"))))
  (princ))

(defun c:RBDW02A () (rbdw02:run T))
(defun c:RBDW02 () (rbdw02:run nil))

(princ "\n已加载 RBDW02 标注整理。检查命令 RBDW02A。") (princ)
