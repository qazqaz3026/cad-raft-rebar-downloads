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

(defun rbdw:reference-record (box axes / xref yref)
  (setq xref (rbdw:reference box 0 axes) yref (rbdw:reference box 1 axes))
  (if (or xref yref)
    (list "RBDW-REF" '(1000 . "AXES-1") (cons 1000 (getvar "DIMSTYLE"))
          '(1000 . "PENDING") (cons 1070 (+ (if xref 1 0) (if yref 2 0)))
          (cons 1040 (cond (xref) (0.0))) (cons 1040 (cond (yref) (0.0)))
          (cons 1010 (list (car box) (cadr box) 0.0))
          (cons 1010 (list (nth 2 box) (nth 3 box) 0.0)))))

(defun rbdw:with-reference (data mark / apps)
  (setq apps (assoc -3 data))
  (append (vl-remove apps data)
    (list (cons -3 (cons mark (vl-remove-if '(lambda (row) (= (car row) "RBDW-REF")) (cdr apps)))))))

(defun rbdw:associate (sources axes / source data mark count)
  (regapp "RBDW-REF")
  (setq count 0)
  (foreach source sources
    (if (setq mark (rbdw:reference-record (car source) axes))
      (progn
        (setq data (entget (cdr (assoc -1 (cadr source))) '("*")))
        (if (entmod (rbdw:with-reference data mark))
          (setq count (1+ count))))))
  (princ (strcat "\n01 已识别并记录 " (itoa count)
    " 个范围及参考轴，尚未生成正式尺寸。继续 RBDW02 核对旧标记，再 RBDW03 取整并同步出图。")))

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

(defun rbdw:window-span (a b window unbounded / start end i origin step low high first last)
  (setq start (trans a 0 1) end (trans b 0 1)
        low (if (not unbounded) 0.0) high (if (not unbounded) 1.0))
  (foreach i '(0 1)
    (setq origin (nth i start) step (- (nth i end) origin)
          first (nth i window) last (nth (+ i 2) window))
    (cond
      ((equal step 0.0 1e-10)
        (if (not (<= first origin last)) (setq low 1.0 high 0.0)))
      (T
        (setq first (/ (- first origin) step) last (/ (- last origin) step)
              low (if low (max low (min first last)) (min first last))
              high (if high (min high (max first last)) (max first last))))))
  (if (and low high (< low high)) (list low high)))

(defun rbdw:axis-segment (a b unbounded window / dx dy direction span start delta p q)
  (setq dx (abs (- (car a) (car b))) dy (abs (- (cadr a) (cadr b)))
        direction (cond ((and (< dx 1e-6) (> dy 1e-6)) 0)
                        ((and (< dy 1e-6) (> dx 1e-6)) 1)))
  (if (and direction (setq span (rbdw:window-span a b window unbounded)))
    (progn
      (setq start (nth (- 1 direction) a) delta (- (nth (- 1 direction) b) start)
            p (+ start (* delta (car span))) q (+ start (* delta (cadr span))))
      (list direction (nth direction a) (min p q) (max p q)))))

(defun rbdw:layer (data inherited / name)
  (setq name (strcase (cdr (assoc 8 data))))
  (if (and inherited (= name "0")) inherited name))

(defun rbdw:insert-point (point placement / data base normal scale angle local co si x y)
  (setq data (car placement) base (cadr placement)
        normal (cond ((cdr (assoc 210 data))) ('(0.0 0.0 1.0)))
        scale (mapcar '(lambda (code) (cond ((cdr (assoc code data))) (1.0))) '(41 42 43))
        angle (cond ((cdr (assoc 50 data))) (0.0))
        local (mapcar '* (mapcar '- point base) scale)
        co (cos angle) si (sin angle) x (car local) y (cadr local))
  (trans (mapcar '+ (cdr (assoc 10 data))
           (list (- (* co x) (* si y)) (+ (* si x) (* co y)) (caddr local))) normal 0))

(defun rbdw:axis (data placements window / kind a b points placement)
  (setq kind (cdr (assoc 0 data)))
  (cond
    ((= kind "LINE") (setq a (cdr (assoc 10 data)) b (cdr (assoc 11 data))))
    ((= kind "XLINE")
      (setq a (cdr (assoc 10 data)) b (mapcar '+ a (cdr (assoc 11 data)))))
    ((and (= kind "LWPOLYLINE") (rbdw:flat-polyline data)
          (= 2 (length (setq points (rbdw:vertices data)))))
      (setq a (append (car points) '(0.0)) b (append (cadr points) '(0.0)))))
  (if (and a b (not (equal 1 (cdr (assoc 60 data)))))
    (progn
      (foreach placement placements
        (setq a (rbdw:insert-point a placement) b (rbdw:insert-point b placement)))
      (if (and (equal (caddr a) 0.0 1e-6) (equal (caddr b) 0.0 1e-6))
        (rbdw:axis-segment a b (= kind "XLINE") window)))))

(defun rbdw:block-axes (insert placements inherited layer window result / data block entity name axis)
  (setq data (entget insert) block (tblsearch "BLOCK" (cdr (assoc 2 data))))
  (if (and block (= 0 (logand 28 (cdr (assoc 70 block))))
           (<= (cond ((cdr (assoc 70 data))) (1)) 1)
           (<= (cond ((cdr (assoc 71 data))) (1)) 1)
           (not (equal 1 (cdr (assoc 60 data)))))
    (progn
      (setq inherited (rbdw:layer data inherited)
            placements (cons (list data (cdr (assoc 10 block))) placements)
            entity (cdr (assoc -2 block)))
      (while (and entity (/= (cdr (assoc 0 (setq data (entget entity)))) "ENDBLK"))
        (setq name (cdr (assoc 0 data)))
        (cond
          ((= name "INSERT") (setq result (rbdw:block-axes entity placements inherited layer window result)))
          ((and (= layer (rbdw:layer data inherited))
                (setq axis (rbdw:axis data placements window)))
            (setq result (cons axis result))))
        (setq entity (entnext entity)))))
  result)

(defun rbdw:axes (layer root window / set index data axis result)
  (if root
    (rbdw:block-axes root nil nil layer window nil)
    (progn
      (setq set (ssget "_X" '((0 . "LINE,XLINE,LWPOLYLINE") (410 . "Model"))) index 0)
      (repeat (if set (sslength set) 0)
        (setq data (entget (ssname set (float index))) index (1+ index))
        (if (and (= layer (rbdw:layer data nil)) (setq axis (rbdw:axis data nil window)))
          (setq result (cons axis result))))
      result)))

(defun rbdw:reference (box direction axes / lo hi start finish mid axis value distance score best best-distance best-score)
  (setq lo (nth direction box) hi (nth (+ direction 2) box)
        start (nth (- 1 direction) box) finish (nth (- 3 direction) box)
        mid (/ (+ lo hi) 2.0))
  (foreach axis axes
    (if (and (= direction (car axis))
             (<= (max start (nth 2 axis)) (min finish (nth 3 axis))))
      (progn
        (setq value (cadr axis) distance (max 0.0 (- lo value) (- value hi))
              score (abs (- value mid)))
        (if (or (null best-distance) (< distance (- best-distance 1e-6))
                (and (equal distance best-distance 1e-6)
                     (or (< score (- best-score 1e-6))
                         (and (equal score best-score 1e-6) (< value best)))))
          (setq best value best-distance distance best-score score)))))
  best)

(defun rbdw:segments (lo hi ref)
  (cond
    ((or (null ref) (equal ref lo 1e-6) (equal ref hi 1e-6)) (list (list lo hi)))
    ((< ref lo) (list (list ref lo) (list lo hi)))
    ((> ref hi) (list (list lo hi) (list hi ref)))
    (T (list (list lo ref) (list ref hi)))))

(defun rbdw:zero-dimension-p (length style / unit decimals factor increment displayed)
  (setq unit (cond ((cdr (assoc 277 style))) ((cdr (assoc 270 style))))
        decimals (cdr (assoc 271 style))
        factor (cdr (assoc 144 style)) increment (cdr (assoc 45 style))
        displayed (* (abs length) (if (and factor (> factor 0.0)) factor 1.0)))
  (if (and increment (> increment 0.0))
    (setq displayed (* increment (fix (+ 0.5 (/ displayed increment))))))
  (or (<= (abs length) 1e-6)
      (= displayed 0.0)
      (and (member unit '(2 6)) decimals (< displayed (* 0.5 (expt 10.0 (- decimals)))))))

(defun rbdw:visible-segments (lo hi ref style)
  (if ref
    (cond ((rbdw:zero-dimension-p (- ref lo) style) (setq ref lo))
          ((rbdw:zero-dimension-p (- hi ref) style) (setq ref hi))))
  (vl-remove-if '(lambda (pair) (rbdw:zero-dimension-p (- (cadr pair) (car pair)) style))
    (rbdw:segments lo hi ref)))

(defun rbdw:plan (boxes axes gap / box x y pair plans x-count y-count linked style)
  (setq x-count 0 y-count 0 linked 0 style (tblsearch "DIMSTYLE" (getvar "DIMSTYLE")))
  (foreach box boxes
    (setq x (rbdw:reference box 0 axes) y (rbdw:reference box 1 axes))
    (if x (setq x-count (1+ x-count)))
    (if y (setq y-count (1+ y-count)))
    (if (or x y)
      (progn
        (setq linked (1+ linked))
        (foreach pair (rbdw:visible-segments (car box) (nth 2 box) x style)
          (setq plans (cons (list (list (car pair) (cadr box) 0.0)
                                   (list (cadr pair) (cadr box) 0.0)
                                   (list (cadr pair) (- (cadr box) gap) 0.0) 0.0) plans)))
        (foreach pair (rbdw:visible-segments (cadr box) (nth 3 box) y style)
          (setq plans (cons (list (list (nth 2 box) (car pair) 0.0)
                                   (list (nth 2 box) (cadr pair) 0.0)
                                   (list (+ (nth 2 box) gap) (cadr pair) 0.0) (/ pi 2.0)) plans))))))
  (list (reverse plans) x-count y-count linked))

(defun rbdw:dimension-key (a b rotation)
  (list a b rotation))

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

(defun rbdw:dimension-equivalent-p (old new style)
  (and (car old) (cadr old) (equal (caddr old) (caddr new) 1e-6)
       (rbdw:zero-dimension-p (distance (car old) (car new)) style)
       (rbdw:zero-dimension-p (distance (cadr old) (cadr new)) style)))

(defun rbdw:render (plans / *error* set index data anchors prior item key made result style)
  (defun *error* (message)
    (foreach item made (entdel item))
    (princ (strcat "\n定位标注已撤回。原因：" message)) (princ))
  (if (not (tblsearch "LAYER" "RBDW-DIM"))
    (entmake '((0 . "LAYER") (100 . "AcDbSymbolTableRecord") (100 . "AcDbLayerTableRecord")
                 (2 . "RBDW-DIM") (70 . 0) (62 . 3) (6 . "Continuous"))))
  (setq set (ssget "_X" '((0 . "DIMENSION") (8 . "RBDW-DIM") (410 . "Model"))) index 0
        style (tblsearch "DIMSTYLE" (getvar "DIMSTYLE")))
  (repeat (if set (sslength set) 0)
    (setq data (entget (ssname set (float index)) '("RBDW-ANCHOR")) index (1+ index)
          anchors (rbdw:original-anchors data))
    (setq prior (cons (rbdw:dimension-key (car anchors) (cadr anchors)
                       (cdr (assoc 50 data))) prior)))
  (foreach item plans
    (setq key (rbdw:dimension-key (car item) (cadr item) (nth 3 item)))
    (if (not (vl-some '(lambda (old) (rbdw:dimension-equivalent-p old key style)) prior))
      (progn
        (setq result (entmake
          (list '(0 . "DIMENSION") '(100 . "AcDbEntity") '(8 . "RBDW-DIM")
            '(100 . "AcDbDimension") (cons 10 (nth 2 item)) '(70 . 32)
            (cons 3 (getvar "DIMSTYLE")) '(100 . "AcDbAlignedDimension")
            (cons 13 (car item)) (cons 14 (cadr item))
            (cons 50 (nth 3 item)) '(100 . "AcDbRotatedDimension"))))
        (if (null result) (exit))
        (setq made (cons (entlast) made) prior (cons key prior)))))
  (length made))

(defun rbdw:dimension-gap (/ style-scale)
  (setq style-scale (getvar "DIMSCALE"))
  (if (<= style-scale 0.0) (setq style-scale (/ 1.0 (getvar "CANNOSCALEVALUE"))))
  (* 2.0 style-scale (max 1.0 (getvar "DIMTXT") (getvar "DIMASZ"))))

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

(defun rbdw:review-plan (boxes axes / box item a b dir gap)
  (redraw)
  (setq gap (rbdw:dimension-gap))
  (foreach box boxes
    (princ (strcat "\n范围左下 " (rtos (car box) 2 1) "," (rtos (cadr box) 2 1)
      "，参考竖轴 X=" (rbdw:axis-coordinate (rbdw:reference box 0 axes))
      "，参考横轴 Y=" (rbdw:axis-coordinate (rbdw:reference box 1 axes)) "。"))
    (rbdw:preview-box box 4)
    (foreach item (car (rbdw:plan (list box) axes gap))
      (setq a (car item) b (cadr item) dir (if (equal (nth 3 item) 0.0 1e-8) 0 1))
      (rbdw:preview-span a b (nth (- 1 dir) (nth 2 item)) dir 3)
      (princ (strcat "\n  " (if (= dir 0) "X" "Y") " 向草拟尺寸 "
        (rtos (abs (- (nth dir a) (nth dir b))) 2 3) "。"))))
  (princ "\n01B 参考轴和尺寸草图已列出。青框是原范围，绿线是拟标位置。"))

(defun rbdw:pick-plan (boxes window review / sample data root layer insert axes vertical horizontal axis plan)
  (while (and (null (car plan))
              (setq sample (nentselp "\n点框内一根轴线（可点块内线），回车取消：")))
    (setq data (entget (car sample)))
    (cond
      ((not (rbdw:inside window (cadr sample))) (princ "\n点位在框外，请重选框内的轴线。"))
      ((not (member (cdr (assoc 0 data)) '("LINE" "XLINE" "LWPOLYLINE")))
        (princ "\n请点轴线本身，可以直接点轴网块里的线。"))
      (T
        (setq root (last (cadddr sample)) layer nil)
        (foreach insert (reverse (cadddr sample))
          (setq layer (rbdw:layer (entget insert) layer)))
        (setq layer (rbdw:layer data layer)
              axes (rbdw:axes layer root window) vertical 0 horizontal 0)
        (foreach axis axes
          (if (= (car axis) 0) (setq vertical (1+ vertical))
            (setq horizontal (1+ horizontal))))
        (setq plan (rbdw:plan boxes axes (rbdw:dimension-gap)))
        (princ (strcat "\n框内轴网" (if root "块图层：" "图层：") layer
          "，读到竖轴 " (itoa vertical) " 根，横轴 " (itoa horizontal)
          " 根。X 向关联 " (itoa (cadr plan)) "/" (itoa (length boxes))
          "，Y 向关联 " (itoa (caddr plan)) "/" (itoa (length boxes)) "。"))
        (cond
          ((null axes) (princ "\n框内该图层没有可读的横轴或竖轴，请重选。"))
          ((null (car plan))
            (princ "\n框内轴线和钢筋范围没有匹配到，请检查位置或重选轴线。"))))))
  (if (car plan)
    (progn (if review (rbdw:review-plan boxes axes)) (append plan (list axes)))))

(defun rbdw:annotate (ranges plan / linked missing skipped count)
  (setq linked (nth 3 plan)
    missing (- (* 2 linked) (cadr plan) (caddr plan))
    skipped (- (length ranges) linked)
    count (rbdw:render (car plan)))
  (princ (strcat "\n已关联 " (itoa linked) " 个范围，新增 " (itoa count) " 条定位尺寸，图层 RBDW-DIM。"))
  (if (> missing 0)
    (princ (strcat " 有 " (itoa missing) " 个方向缺参考轴，只标该方向全尺寸。")))
  (if (> skipped 0)
    (princ (strcat " 有 " (itoa skipped) " 个范围两向均缺参考轴，已略过。"))))

(defun rbdw:locate (mode / a b window sample layer ranges plan box)
  (cond
    ((<= (getvar "CVPORT") 1) (princ "\n请在模型空间运行 RBDW。"))
    ((and (setq a (getpoint "\n框选钢筋和定位用的轴线，第一个角点："))
          (setq b (getcorner a "\n对角点：")))
      (setq window (rbdw:bounds (list a b))
            sample (car (entsel "\n点附加筋线（X 红 / Y 绿）或规格文字（如 Φ10@150），或回车处理框内全部配筋："))
            layer (if sample (rbdw:range-layer (cdr (assoc 8 (entget sample))))))
      (cond
        ((and sample (not layer)) (princ "\n请点 RB09 出图对象。"))
        (T
          (setq ranges (rbdw:ranges window layer))
          (if (> (cadr ranges) 0)
            (princ (strcat "\n略过 " (itoa (cadr ranges)) " 个非正交或不完整范围。")))
          (cond
            ((not (car ranges)) (princ "\n框内没有完整的 RBZD 出图范围。若复制后缺框，可运行 RBDWRECOVER 检查。"))
            ((eq mode 'RANGE)
              (redraw)
              (foreach box (car ranges) (rbdw:preview-box box 4))
              (princ (strcat "\n01A 读到 " (itoa (length (car ranges))) " 个完整配筋范围，青框为临时显示。")))
            ((setq plan (rbdw:pick-plan (car ranges) window (eq mode 'AXES)))
              (cond ((eq mode 'CONTEXT) (list window (caddr ranges) (nth 4 plan)))
                    ((eq mode 'RECORD) (rbdw:associate (caddr ranges) (nth 4 plan)))
                    ((null mode) (rbdw:annotate (car ranges) plan)))))))))
)

(defun c:RBDW01A () (rbdw:locate 'RANGE) (princ))

(defun c:RBDW01B () (rbdw:locate 'AXES) (princ))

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

(defun rbdw04:floor (value / truncated)
  (setq truncated (fix value))
  (if (< value truncated) (1- truncated) truncated))

(defun rbdw04:round-span (lo hi ref step / tolerance)
  (if (null ref) (setq ref lo))
  ;; Allow for small coordinate discrepancies between old dimension anchors and frame geometry.
  (setq tolerance (min 1e-6 (/ 1e-5 step)))
  (list (+ ref (* step (rbdw04:floor (+ (/ (- lo ref) step) tolerance))))
        (- ref (* step (rbdw04:floor (+ (/ (- ref hi) step) tolerance))))))

(defun rbdw04:interval (box dir limits / other)
  (setq other (- 1 dir))
  (if (= dir 0) (list (car limits) (nth other box) (cadr limits) (nth (+ other 2) box))
    (list (nth other box) (car limits) (nth (+ other 2) box) (cadr limits))))

(defun rbdw04:along (box dir)
  (list (nth dir box) (nth (+ dir 2) box)))

(defun rbdw04:overlap-p (a b)
  (and (> (- (min (nth 2 a) (nth 2 b)) (max (car a) (car b))) 1e-6)
       (> (- (min (nth 3 a) (nth 3 b)) (max (cadr a) (cadr b))) 1e-6)))

(defun rbdw04:record-key (record)
  (list (nth 4 record) (nth 5 record)))

(defun rbdw04:diameter (record)
  (cdr (assoc 1070 (cdr (assoc "RB09" (cdr (assoc -3 (nth 6 record))))))))

(defun rbdw04:available-p (record box states except)
  (not (vl-some '(lambda (state)
    (and (not (member (caar state) except)) (equal (nth 4 (car state)) (nth 4 record))
         (vl-some '(lambda (other) (rbdw04:overlap-p box other)) (cadr state)))) states)))

(defun rbdw04:crop-band (record current candidate peer step width split / dir cross old-range high-range weak-range
    sign near outer seam cut band-axis strong-axis weak-axis blue rest trimmed ref)
  (setq dir (nth 2 record) cross (- 1 dir)
        old-range (rbdw04:along current cross) high-range (rbdw04:along candidate cross)
        weak-range (rbdw04:along peer cross)
        strong-axis (rbdw04:along candidate dir) weak-axis (rbdw04:along peer dir)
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
          (setq trimmed (rbdw04:interval peer cross (list (min near cut) (max near cut))))
          (if (and (<= (car strong-axis) (+ (car weak-axis) 1e-6))
                   (>= (cadr strong-axis) (- (cadr weak-axis) 1e-6)))
            (list (list candidate) trimmed)
            (if split
              (progn
              ;; Measure the split from the rounded outer edge to keep the accepted width and offset.
              (setq ref (car (nth dir (nth 7 record)))
                    band-axis (rbdw04:round-span (min (car strong-axis) (car weak-axis))
                                (max (cadr strong-axis) (cadr weak-axis)) ref step)
                    cut (if (> sign 0.0) (max outer (- near width)) (min outer (+ near width)))
                    ;; A short remainder on the recipient's own side is part of the same elongated band.
                    cut (if (< (abs (- cut outer)) (- 500.0 1e-6)) outer cut)
                    blue (rbdw04:interval (rbdw04:interval candidate dir band-axis) cross
                           (list (min near cut) (max near cut))))
              ;; The wide band must reach the entire corner taken from the weak rectangle.
              (if (>= (* sign (- seam cut)) -1e-6)
                (progn
                  (if (> (abs (- cut outer)) 1e-6)
                    (setq rest (rbdw04:interval candidate cross (list (min cut outer) (max cut outer)))))
                  (list (if rest (list blue rest) (list blue)) trimmed T)))))))))))

(defun rbdw04:fixed-axes (record / stamp)
  (setq stamp (cdr (assoc "RBDW04" (cdr (assoc -3 (nth 6 record))))))
  (cond ((cdr (assoc 1070 stamp))) (0)))

(defun rbdw04:round-size (size step)
  (* step (- (rbdw04:floor (+ (- (/ size step)) (min 1e-6 (/ 1e-5 step)))))))

(defun rbdw04:round-tail (limits original step / size rounded)
  ;; Move only the outside edge; the boundary handed over by the priority block stays fixed.
  (setq size (- (cadr limits) (car limits))
        rounded (rbdw04:round-size size step))
  (cond
    ((equal size rounded 1e-5) limits)
    ((and (not (equal (car limits) (car original) 1e-6))
          (equal (cadr limits) (cadr original) 1e-6))
      (list (car limits) (+ (car limits) rounded)))
    ((and (equal (car limits) (car original) 1e-6)
          (not (equal (cadr limits) (cadr original) 1e-6)))
      (list (- (cadr limits) rounded) (cadr limits)))
    (T limits)))

(defun rbdw04:place-length (state candidate states / record current)
  (setq record (car state) current (caadr state))
  (cond
    ((equal current candidate 1e-6) (list states nil))
    ((rbdw04:available-p record candidate states (list (car record)))
      (list (subst (list record (list candidate) (nth 2 state) (nth 3 state)) state states) nil))))

(defun rbdw04:round-remaining (limits original ref step / rounded lo hi near)
  ;; A prior stronger block has already taken the removed strip. Keep the remaining outer edge.
  (if (not (equal limits original 1e-6))
    limits
    (progn
      (setq lo (car limits) hi (cadr limits)
            rounded (rbdw04:round-span lo hi ref step))
      (cond
        ((and ref (< ref (- lo 1e-5)))
          (setq near (min lo (car rounded))
                rounded (list near (+ near (rbdw04:round-size (- hi near) step)))))
        ((and ref (> ref (+ hi 1e-5)))
          (setq near (max hi (cadr rounded))
                rounded (list (- near (rbdw04:round-size (- near lo) step)) near))))
      (mapcar '(lambda (value proposed) (if (equal value proposed 1e-5) value proposed))
              limits rounded))))

(defun rbdw04:repair-fixed (state states axis step / record limits low high original candidate peer box)
  ;; Recheck a remainder saved by the preceding trial version, without moving its shared boundary.
  (setq record (car state) limits (rbdw04:along (caadr state) axis))
  (foreach peer states
    (if (and (not (eq (car peer) record))
             (equal (rbdw04:record-key record) (rbdw04:record-key (car peer)))
             (numberp (nth 3 (car peer))) (numberp (rbdw04:diameter (car peer)))
             (>= (rbdw04:diameter (car peer)) (rbdw04:diameter record))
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
      (setq candidate (rbdw04:interval (caadr state) axis (rbdw04:round-tail limits original step)))
      (if (rbdw04:available-p record candidate states (list (car record))) candidate))))

(defun rbdw04:scope-bounded-p (record box step / cross original proposed axis)
  (setq cross (- 1 (nth 2 record)) original (rbdw04:along (nth 1 record) cross)
        proposed (rbdw04:along box cross) axis (car (nth cross (nth 7 record))))
  (vl-every '(lambda (a b)
    (and (<= (abs (- a b)) (+ step 1e-5))
         (or (not (equal a axis 1e-5)) (equal a b 1e-5)))) original proposed))

(defun rbdw04:scope-compatible-p (record other step / cross a b value)
  (setq cross (- 1 (nth 2 record)) a (car (nth cross (nth 7 record)))
        b (car (nth cross (nth 7 other))))
  (or (null a) (null b)
      (progn (setq value (/ (- a b) step))
        (equal value (float (rbdw04:floor (+ value 0.5))) 1e-6))))

(defun rbdw04:scope-take (record current candidate peer step width / other dir stronger)
  (setq other (car peer) dir (nth 2 record)
        stronger (> (nth 3 record) (+ (nth 3 other) 1e-8)))
  (if (and (equal (rbdw04:record-key record) (rbdw04:record-key other))
           (>= (rbdw04:diameter record) (rbdw04:diameter other))
           (or stronger (equal (nth 3 record) (nth 3 other) 1e-8))
           (rbdw04:scope-compatible-p record other step)
           (= 1 (length (cadr peer))) (not (nth 2 peer))
           (not (rbdw04:overlap-p current (caadr peer))))
    (rbdw04:crop-band record current candidate (caadr peer) step width
      (or stronger
          (> (- (nth (+ dir 2) (nth 1 record)) (nth dir (nth 1 record)))
             (+ (- (nth (+ dir 2) (nth 1 other)) (nth dir (nth 1 other))) 1e-6))))))

(defun rbdw04:scope-opposite (state candidate states eligible finished visited step width /
    record current cross group ref peer other box option proposed handover remaining limits ids)
  ;; A remainder already trimmed on one side may have a stronger taker at its other edge.
  (setq record (car state) current (caadr state) cross (- 1 (nth 2 record))
        group (nth cross (nth 7 record)) ref (car group))
  (vl-some '(lambda (other)
    (if (and (not (member other finished)) (not (member other visited))
             (equal (rbdw04:record-key record) (rbdw04:record-key other))
             (> (nth 3 other) (+ (nth 3 record) 1e-8))
             (setq peer (assoc other states))
             (= 1 (length (cadr peer))) (not (nth 2 peer))
             (setq box (caadr peer)) (rbdw04:overlap-p candidate box)
             (setq option (rbdw04:scope-option peer states step) proposed (car option))
             (rbdw04:scope-bounded-p other proposed step)
             (setq handover (rbdw04:scope-take other box proposed state step width))
             (not (nth 2 handover))
             (setq remaining (cadr handover) limits (rbdw04:along remaining cross))
             (rbdw04:scope-bounded-p record remaining step)
             (rbdw04:whole-step-p (- (cadr limits) (car limits)) step)
             (or (not ref)
                 (vl-every '(lambda (edge) (rbdw04:whole-step-p (- edge ref) step)) limits))
             (setq ids (list (car record) (car other)))
             (rbdw04:available-p other proposed states ids)
             (rbdw04:available-p record remaining states ids)
             (not (rbdw04:overlap-p proposed remaining)))
      (list (subst (list other (list proposed) nil (nth 3 peer)) peer
              (subst (list record (list remaining) nil (nth 3 state)) state states))
            0 1))) eligible))

(defun rbdw04:contains-box-p (outer inner)
  (and (<= (- (car outer) 1e-6) (car inner)) (<= (- (cadr outer) 1e-6) (cadr inner))
       (>= (+ (nth 2 outer) 1e-6) (nth 2 inner)) (>= (+ (nth 3 outer) 1e-6) (nth 3 inner))))

(defun rbdw04:strip-spacing (record)
  (cdr (assoc 1040 (cdr (assoc "RB09" (cdr (assoc -3 (nth 6 record))))))))

(defun rbdw04:covers-strip-p (record boxes strip / spacing)
  (and (nth 9 strip) (not (nth 9 record))
       (equal (rbdw04:record-key record) (rbdw04:record-key strip))
       (= (nth 2 record) (nth 2 strip))
       (numberp (rbdw04:diameter record)) (>= (rbdw04:diameter record) (rbdw04:diameter strip))
       (numberp (setq spacing (rbdw04:strip-spacing record)))
       (<= spacing (+ (rbdw04:strip-spacing strip) 1e-8))
       (vl-some '(lambda (box) (rbdw04:contains-box-p box (nth 1 strip))) boxes)))

(defun rbdw04:resolved-strip-p (strip states / state)
  (and (nth 9 strip) (setq state (assoc strip states)) (null (cadr state))
       (vl-some '(lambda (other) (rbdw04:covers-strip-p (car other) (cadr other) strip)) states)))

(defun rbdw04:invalid-strip-transfer-p (states)
  (vl-some '(lambda (state)
    (and (nth 9 (car state)) (null (cadr state)) (not (rbdw04:resolved-strip-p (car state) states)))) states))

(defun rbdw04:scope-joint (state candidate states eligible finished visited step width /
    record current cross hits peer other result ids remaining staged answer viable direct
    pending boxes blue total paired item blocked)
  (setq record (car state) current (caadr state) cross (- 1 (nth 2 record)))
  (cond
    ((not (rbdw04:scope-bounded-p record candidate step)) nil)
    ((equal current candidate 1e-6) (list states 0 0))
    ((rbdw04:available-p record candidate states (list (car record)))
      (list (subst (list record (list candidate) (nth 2 state) (nth 3 state)) state states) 0 0))
    (T
      (setq hits (vl-remove-if-not '(lambda (row)
        (and (not (eq (car row) record)) (equal (nth 4 record) (nth 4 (car row)))
             (not (nth 9 (car row)))
             (vl-some '(lambda (box) (rbdw04:overlap-p candidate box)) (cadr row)))) states)
            hits (vl-sort hits '(lambda (a b) (rbdw04:before-p (car a) (car b))))
            direct (mapcar 'car hits) ids (cons (car record) (mapcar 'car direct))
            viable T boxes (list candidate) staged states total 0 paired 0)
      ;; Stage all adjacent transfers before any remainder is allowed to expand.
      (foreach peer hits
        (if viable
          (progn
            (setq other (car peer))
            (if (and (member other eligible) (not (member other finished)) (not (member other visited))
                     (setq result (rbdw04:scope-take record current candidate peer step width))
                     (rbdw04:scope-bounded-p other (cadr result) step)
                     (not (and blue (nth 2 result))))
              (progn
                (if (nth 2 result) (setq blue T boxes (car result) total 1))
                (setq remaining (rbdw04:interval (cadr result) cross
                       (rbdw04:round-tail (rbdw04:along (cadr result) cross)
                                         (rbdw04:along (caadr peer) cross) step))
                      pending (cons (list other remaining) pending)
                      staged (subst (list other (list (cadr result)) nil
                                      (logior (cond ((nth 3 peer)) (0)) (lsh 1 cross))) peer staged)))
              (setq viable nil)))))
      ;; A passive strip only leaves the plan if a complete recipient box takes it over.
      (if viable
        (foreach peer staged
          (if (and (= 1 (length (cadr peer))) (rbdw04:covers-strip-p record boxes (car peer)))
            (setq ids (cons (caar peer) ids)
                  staged (subst (list (car peer) nil nil (nth 3 peer)) peer staged)))))
      (if (and viable
               (vl-every '(lambda (box) (rbdw04:available-p record box states ids)) boxes)
               (not (vl-some '(lambda (peer)
                 (vl-some '(lambda (box) (rbdw04:overlap-p box (caadr (assoc peer staged)))) boxes)) direct)))
        (progn
          (setq staged (subst (list record boxes blue (nth 3 state)) state staged))
          (setq blocked (append direct finished))
          (foreach item (reverse pending)
            (if viable
              (if (setq answer
                    (cond
                      ((rbdw04:scope-joint (assoc (car item) staged) (cadr item) staged
                         eligible blocked (cons record visited) step width))
                      ((rbdw04:scope-opposite (assoc (car item) staged) (cadr item) staged
                         eligible blocked (cons record visited) step width))))
                (setq staged (car answer) total (+ total (cadr answer)) paired (+ paired (caddr answer)))
                (setq viable nil))))
          (if viable (list staged total paired)))))))

(defun rbdw04:whole-step-p (value step / units)
  (setq units (/ value step))
  (equal units (float (rbdw04:floor (+ units 0.5))) 1e-6))

(defun rbdw04:scope-away (record current candidate states step / cross limits ref size peer box low high)
  (setq cross (- 1 (nth 2 record)) limits (rbdw04:along current cross)
        ref (car (nth cross (nth 7 record)))
        size (rbdw04:round-size (- (cadr limits) (car limits)) step))
  (if (and (not (equal size (- (cadr limits) (car limits)) 1e-5))
           (or (not ref) (< ref (car limits)) (> ref (cadr limits))))
    (progn
      (foreach peer states
        (if (and (equal (nth 4 record) (nth 4 (car peer)))
                 (numberp (nth 3 (car peer))) (> (nth 3 (car peer)) (+ (nth 3 record) 1e-8)))
          (foreach box (cadr peer)
            (if (rbdw04:overlap-p candidate box)
              (cond ((equal (nth (+ cross 2) box) (car limits) 1e-6) (setq low T))
                    ((equal (nth cross box) (cadr limits) 1e-6) (setq high T)))))))
      (cond ((and low (not high))
             (rbdw04:interval current cross (list (car limits) (+ (car limits) size))))
            ((and high (not low))
             (rbdw04:interval current cross (list (- (cadr limits) size) (cadr limits))))))))

(defun rbdw04:shared-length-p (a b side / dir cross x y)
  (setq dir (nth 2 a) cross (- 1 dir) x (rbdw04:along (nth 1 a) cross)
        y (rbdw04:along (nth 1 b) cross))
  (and (= dir (nth 2 b)) (equal (rbdw04:record-key a) (rbdw04:record-key b))
       (equal (nth (+ dir (* side 2)) (nth 1 a)) (nth (+ dir (* side 2)) (nth 1 b)) 1e-6)
       (<= (- (max (car x) (car y)) (min (cadr x) (cadr y))) 1e-6)))

(defun rbdw04:keep-shared-length (states ordered / done held record side members queue item peer dir positions
    original state limits box)
  (setq held 0)
  (foreach record ordered
    (foreach side '(0 1)
      (if (not (member (list record side) done))
        (progn
          (setq members (list record) queue (list record) dir (nth 2 record))
          (while queue
            (setq item (car queue) queue (cdr queue))
            (foreach peer ordered
              (if (and (not (member peer members)) (rbdw04:shared-length-p item peer side))
                (setq members (cons peer members) queue (cons peer queue)))))
          (setq positions nil original (nth (+ dir (* side 2)) (nth 1 record)))
          (foreach item members
            (setq done (cons (list item side) done)
                  positions (cons (nth (+ dir (* side 2)) (caadr (assoc item states))) positions)))
          (if (not (vl-every '(lambda (value) (equal value (car positions) 1e-6)) positions))
            (progn
              ;; Reverting only this outside endpoint cannot remove original reinforcement coverage.
              (foreach item members
                (setq state (assoc item states) limits (rbdw04:along (caadr state) dir)
                      box (rbdw04:interval (caadr state) dir
                            (if (= side 0) (list original (cadr limits)) (list (car limits) original)))
                      states (subst (list item (list box) (nth 2 state) (nth 3 state)) state states)))
              (setq held (1+ held))
              (princ "\n共同筋端取整条件不一致，保留共同边的位置；其他已通过的端部取整保持。")))))))
  (list states held))

(defun rbdw04:plan-length (states ordered step / record state dir dims current limits original rounded candidate result kept)
  (setq kept 0)
  ;; Phase 1 completes independent bar lengths for the whole selection before any scope handover.
  (foreach record ordered
    (setq state (assoc record states) dir (nth 2 record) dims (nth dir (nth 7 record)))
    (if (and (= 1 (length (cadr state))) dims (not (nth 4 dims)))
      (progn
        (setq current (caadr state) limits (rbdw04:along current dir)
              original (rbdw04:along (nth 1 record) dir)
              rounded (rbdw04:round-remaining limits original (car dims) step)
              candidate (rbdw04:interval current dir rounded)
              result (rbdw04:place-length state candidate states))
        (if (and (null result) (null (car dims)))
          (setq candidate (rbdw04:interval current dir
                            (rbdw04:round-span (car limits) (cadr limits) (cadr limits) step))
                result (rbdw04:place-length state candidate states)))
        (if result (setq states (car result)) (setq kept (1+ kept))))))
  (list states kept))

(defun rbdw04:scope-option (state states step / record cross limits current fixed group candidate)
  (setq record (car state) cross (- 1 (nth 2 record)) group (nth cross (nth 7 record))
        current (caadr state) limits (rbdw04:along current cross)
        fixed (/= 0 (logand (lsh 1 cross) (cond ((nth 3 state)) (0)))))
  (if (and (= 1 (length (cadr state))) group (not (nth 4 group)))
    (progn
      (setq candidate
        (cond
          ((and fixed (rbdw04:whole-step-p (- (cadr limits) (car limits)) step)) current)
          (fixed (rbdw04:repair-fixed state states cross step))
          (T (rbdw04:interval current cross
               (rbdw04:round-remaining limits (rbdw04:along (nth 1 record) cross) (car group) step)))))
      (list candidate fixed group))))

(defun rbdw04:plan-scope (states ordered step width / record state cross dims current limits option
    candidate result bands kept finished fixed alternate held paired initial)
  (setq initial states bands 0 kept 0 paired 0)
  ;; Phase 2 is transactional in scope only. Failure cannot undo the accepted bar lengths.
  (foreach record ordered
    (setq state (assoc record states) cross (- 1 (nth 2 record)))
    (if (setq option (rbdw04:scope-option state states step))
      (progn
        (setq current (caadr state) limits (rbdw04:along current cross)
              candidate (car option) fixed (cadr option) dims (caddr option))
        (setq result (if candidate
          (rbdw04:scope-joint state candidate states ordered finished nil step width)))
        (if (and (null result) candidate (not fixed)
                 (setq alternate (rbdw04:scope-away record current candidate states step))
                 (setq result (rbdw04:scope-joint state alternate states ordered finished nil step width)))
          (princ "\n共边已保留，余宽从另一侧补足。定位按实际边界标注。"))
        (if (and (null result) (null (car dims)) (not fixed))
          (setq candidate (rbdw04:interval current cross
                            (rbdw04:round-span (car limits) (cadr limits) (cadr limits) step))
                result (rbdw04:scope-joint state candidate states ordered finished nil step width)))
        (if result
          (setq states (car result) bands (+ bands (cadr result)) paired (+ paired (caddr result)))
          (progn
            (setq kept (1+ kept) held (cons record held))
            (princ (strcat "\n共边范围试算受阻，保留该方向，已通过的筋长保持；左下 "
              (rtos (car current) 2 3) "," (rtos (cadr current) 2 3) "。"))))))
    (setq finished (cons record finished)))
  (if (rbdw04:invalid-strip-transfer-p states)
    (progn
      (princ "\n后续共边调整无法保持窄条完整覆盖，按保留窄条重新试算。")
      (rbdw04:plan-scope
        (mapcar '(lambda (entry)
          (if (nth 9 (car entry))
            (cons (reverse (cdr (reverse (car entry)))) (cdr entry))
            entry)) initial)
        ordered step width))
    (list states bands kept held paired)))

(defun rbdw04:plan (states ordered step width / lengths aligned scopes)
  (setq lengths (rbdw04:plan-length states ordered step)
        aligned (rbdw04:keep-shared-length (car lengths) ordered)
        scopes (rbdw04:plan-scope (car aligned) ordered step width))
  (list (car scopes) (cadr scopes) (+ (cadr lengths) (cadr aligned) (caddr scopes))))

(defun rbdw04:points (data / kind)
  (setq kind (cdr (assoc 0 data)))
  (cond ((= kind "LWPOLYLINE") (rbdw:vertices data))
        ((= kind "LINE") (list (cdr (assoc 10 data)) (cdr (assoc 11 data))))
        ((= kind "SOLID") (mapcar '(lambda (code) (cdr (assoc code data))) '(10 11 12 13)))
        ((= kind "TEXT") (list (if (= 0 (cdr (assoc 72 data))) (cdr (assoc 10 data)) (cdr (assoc 11 data)))))
        ((= kind "CIRCLE") (list (cdr (assoc 10 data))))))

(defun rbdw04:contains-p (box point)
  (and (<= (- (car box) 1e-6) (car point) (+ (nth 2 box) 1e-6))
       (<= (- (cadr box) 1e-6) (cadr point) (+ (nth 3 box) 1e-6))))

(defun rbdw04:thick-p (data)
  (and (equal (cdr (assoc 0 data)) "LWPOLYLINE")
       (= (cdr (assoc 90 data)) 2) (> (cdr (assoc 43 data)) 0.0)
       (member (cdr (assoc 62 data)) '(1 3))))

(defun rbdw04:scope-arrow-p (data scope cross / tip points end0 end1 lo hi)
  (setq points (rbdw04:points data) tip (car points)
        end0 (cdr (assoc 10 scope)) end1 (cdr (assoc 11 scope))
        lo (min (nth cross end0) (nth cross end1)) hi (max (nth cross end0) (nth cross end1)))
  (and (or (equal tip end0 1e-6) (equal tip end1 1e-6))
       (vl-every '(lambda (p) (< lo (nth cross p) hi)) (cdr points))))

(defun rbdw04:drawing (record pieces)
  (rbdw04:draw-pieces record pieces nil))

(defun rbdw04:draw-pieces (record pieces unlabeled / box dir layer owner data points limits bars scope selected tips label yellow)
  (setq box (nth 1 record) dir (nth 2 record) layer (nth 4 record) owner (nth 5 record))
  (foreach data pieces
    (if (and (= (cdr (assoc 8 data)) (strcat (substr layer 1 8) "-DRAW"))
             (equal owner (rbdw02:owner data)) (setq points (rbdw04:points data)))
      (progn
        (setq limits (rbdw:bounds points))
        (if (and (rbdw04:thick-p data)
                 (< (max (nth dir limits) (nth dir box)) (- (min (nth (+ dir 2) limits) (nth (+ dir 2) box)) 1e-6))
                 (< (+ (nth (- 1 dir) box) 1e-6) (nth (- 1 dir) limits) (- (nth (- 3 dir) box) 1e-6)))
          (setq bars (cons limits bars)))
        (if (and (= 2 (cdr (assoc 62 data))) (member (cdr (assoc 0 data)) '("SOLID" "CIRCLE"))
                 (rbdw04:contains-p box (car points)) (not (equal (cdr (assoc 60 data)) 1)))
          (setq yellow (cons data yellow)))
        (if (and (vl-every '(lambda (p) (rbdw04:contains-p box p)) points)
                 (not (equal (cdr (assoc 60 data)) 1)))
          (cond
            ((rbdw04:thick-p data) (setq selected (cons data selected)))
            ((and (= 2 (cdr (assoc 62 data))) (= "LINE" (cdr (assoc 0 data)))
                  (equal (rbdw04:along limits (- 1 dir)) (rbdw04:along box (- 1 dir)) 1e-6))
              (setq scope (cons data scope) selected (cons data selected)))
            ((and (= "TEXT" (cdr (assoc 0 data))) (wcmatch (cdr (assoc 1 data)) "*@*"))
              (setq label (cons data label) selected (cons data selected)))
            ((and (= 3 (cdr (assoc 62 data))) (member (cdr (assoc 0 data)) '("LINE" "SOLID")))
              (setq selected (cons data selected)))
            ((and (= 7 (cdr (assoc 62 data))) (= "TEXT" (cdr (assoc 0 data)))
                  (not (wcmatch (cdr (assoc 1 data)) "*[~0-9]*")))
              (setq selected (cons data selected))))))))
  (if (and (= 1 (length bars)) (equal (rbdw04:along (car bars) dir) (rbdw04:along box dir) 1e-6)
           (if unlabeled (null label) (= 1 (length label))) (= 1 (length scope)))
    (progn
      (foreach data yellow
        (setq points (car (rbdw04:points data)))
        (cond
          ((and (= "SOLID" (cdr (assoc 0 data))) (rbdw04:scope-arrow-p data (car scope) (- 1 dir)))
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

(defun rbdw04:unlabeled-strip (record pieces step / limits mark dia spacing)
  (setq limits (rbdw04:along (nth 1 record) (- 1 (nth 2 record)))
        mark (cdr (assoc "RB09" (cdr (assoc -3 (nth 6 record)))))
        dia (rbdw04:diameter record) spacing (rbdw04:strip-spacing record))
  (if (and (equal (car mark) '(1000 . "STEP09-1")) (equal (cadr mark) '(1000 . "RECT-1"))
           (numberp dia) (> dia 0) (numberp spacing) (> spacing 0)
           (<= (- (cadr limits) (car limits)) (+ step 1e-6)))
    (rbdw04:draw-pieces record pieces T)))

(defun rbdw04:dimension-group (box dir index / spans primary lo hi full owned main)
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

(defun rbdw04:stamp-version (record)
  (cdadr (assoc "RBDW04" (cdr (assoc -3 (nth 6 record))))))

(defun rbdw04:outside-ref (span lo hi reach / start end)
  (setq start (car span) end (cadr span))
  (cond ((and (< start (- lo 1e-6)) (<= (- lo 1e-6) end (+ lo reach 1e-6))) start)
        ((and (> end (+ hi 1e-6)) (<= (- hi reach 1e-6) start (+ hi 1e-6))) end)))

(defun rbdw04:offset-candidates (record dir base index primary step / box version anchor lo hi row span cross id exact legacy results)
  (setq box (nth 1 record) version (rbdw04:stamp-version record)
        anchor (nth (if (= dir 0) 1 2) box) lo (nth dir box) hi (nth (+ dir 2) box))
  ;; A normal offset shares the original witness line, regardless of the placed dimension line.
  (if (and base (null (car base)))
    (foreach row (if (= version "ROUNDED-2") index (list (assoc (list dir anchor) index)))
      (if (and row (= (caar row) dir) (<= (abs (- (cadar row) anchor)) (+ step 1e-6)))
        (foreach span (cdr row)
          (setq id (caddr span) cross (cadar row)
                exact (if (equal cross anchor 1e-6) (rbdw04:outside-ref span lo hi 0.0))
                ;; Old redraws can leave the original offset inside the enlarged range.
                legacy (if (and (= version "ROUNDED-2") (null exact) (not (assoc id primary)))
                           (rbdw04:outside-ref span lo hi (min step (/ (- hi lo) 2.0)))))
          (if (and (or exact legacy) (rbdw03:auto-dim-p id)
                   (or (not (assoc id primary))
                       (and exact (equal (rbdw03:line-position span dir)
                                   (nth (- 1 dir) (cdr (assoc 10 (caddr base)))) 1e-6))))
            (setq results (cons (list id (if exact exact legacy) (not exact)) results)))))))
  results)

(defun rbdw04:bind-offset (base options counts / match refs ids legacy)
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

(defun rbdw04:dim-ids (groups)
  (apply 'append (mapcar 'cadr groups)))

(defun rbdw04:before-p (a b / a-length b-length)
  (setq a-length (- (nth (+ (nth 2 a) 2) (nth 1 a)) (nth (nth 2 a) (nth 1 a)))
        b-length (- (nth (+ (nth 2 b) 2) (nth 1 b)) (nth (nth 2 b) (nth 1 b))))
  (cond ((not (equal (nth 3 a) (nth 3 b) 1e-8)) (> (nth 3 a) (nth 3 b)))
        ((not (equal a-length b-length 1e-6)) (> a-length b-length))
        (T (< (cdr (assoc 5 (nth 6 a))) (cdr (assoc 5 (nth 6 b)))))))

(defun rbdw04:recorded-groups (record groups / info index group ref output)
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

(defun rbdw04:read (window step)
  (rbdw04:read-for window step nil))

(defun rbdw04:read-for (window step references)
  (rbdw04:read-for-batch window step references nil nil))

(defun rbdw04:read-for-batch (window step references batch handles / set i frame layer box mark direction owner dia spacing frames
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
        (if (and (or (null batch) (and (equal batch (rbdw04:record-key row))
                                      (member (cdr (assoc 5 frame)) handles)))
                 (or (null references) replacement)
                 direction (nth 3 row) owner (not (equal 4 (cdr (assoc 62 frame))))
                 (member (rbdw04:stamp-version row) '(nil "ROUNDED-1" "ROUNDED-2" "ROUNDED-3" "ROUNDED-4"))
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
        (setq dims (mapcar '(lambda (dir) (rbdw04:dimension-group (nth 1 candidate) dir room)) '(0 1))
              bases (cons (list candidate dims) bases))
        (foreach data (rbdw04:dim-ids dims) (setq primary (cons (cons data T) primary))))
      (foreach record bases
        (setq candidate (car record) dims (cadr record)
              options (mapcar '(lambda (dir) (rbdw04:offset-candidates candidate dir (nth dir dims) room primary step)) '(0 1))
              matches (cons (list candidate dims options) matches))
        (foreach match (apply 'append options)
          (if (setq row (assoc (car match) counts))
            (setq counts (subst (cons (car row) (1+ (cdr row))) row counts))
            (setq counts (cons (cons (car match) 1) counts)))))
      (foreach record matches
        (setq candidate (car record) dims (cadr record) options (caddr record)
              dims (rbdw04:recorded-groups candidate
                     (mapcar '(lambda (base found) (rbdw04:bind-offset base found counts)) dims options))
              claims (cons (cons (car candidate) (rbdw04:dim-ids dims)) claims))
        (if (member candidate drafts)
          (progn
            (setq old-count (1+ old-count))
            (cond
              ((and (car dims) (cadr dims) (not (vl-some '(lambda (group) (and group (nth 4 group))) dims))
                    (setq data (rbdw04:drawing candidate pieces)))
                (setq row (append candidate (list dims data))
                      frames (subst row candidate frames) ordered (cons row ordered)))
              ((and batch (setq data (rbdw04:unlabeled-strip candidate pieces step)))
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
    (setq frames (vl-remove-if-not '(lambda (item) (equal batch (rbdw04:record-key item))) frames)))
  (list (mapcar '(lambda (item) (list item (list (nth 1 item)) nil (rbdw04:fixed-axes item))) frames)
        (vl-sort ordered 'rbdw04:before-p)
        (- (cond (old-count) (0)) (length ordered) (length strips)) claims (reverse pending) strips))

(defun rbdw04:project (point before after)
  (append (mapcar '(lambda (dir)
    (+ (nth dir after) (* (- (nth dir point) (nth dir before))
        (/ (- (nth (+ dir 2) after) (nth dir after)) (- (nth (+ dir 2) before) (nth dir before)))))) '(0 1))
    (cddr point)))

(defun rbdw04:clone (data before after stamp blue / output code row kind size apps info entry)
  (setq kind (cdr (assoc 0 data)))
  (if (member kind '("TEXT" "CIRCLE"))
    (setq size (min (cdr (assoc 40 data)) (* (if (= kind "TEXT") 0.2 0.1)
                    (min (- (nth 2 after) (car after)) (- (nth 3 after) (cadr after)))))))
  (foreach row data
    (setq code (car row))
    (cond
      ((or (member code '(-1 330 5 410 67)) (and blue (member code '(62 420 430)))) nil)
      ((and blue (= code 8)) (setq output (cons '(62 . 4) (cons row output))))
      ((and size (= code 40)) (setq output (cons (cons code size) output)))
      ((member code (cond ((= kind "CIRCLE") '(10)) ((= kind "SOLID") '(10 11 12 13))
                          ((= kind "LWPOLYLINE") '(10)) (T '(10 11))))
        (setq output (cons (cons code (rbdw04:project (cdr row) before after)) output)))
      ((and stamp (= code -3))
        (setq apps (vl-remove-if '(lambda (entry) (= (car entry) "RBDW04")) (cdr row)))
        (if (setq info (assoc "RBDW-REF" apps))
          (progn
            (setq entry (append (list (car info) (cadr info) (caddr info) '(1000 . "ROUNDED"))
                         (vl-remove-if '(lambda (value) (= (car value) 1010)) (cddddr info))
                         (list (cons 1010 (list (car after) (cadr after) 0.0))
                               (cons 1010 (list (nth 2 after) (nth 3 after) 0.0))))
                  apps (subst entry info apps))))
        (setq output (cons (cons -3 (cons stamp apps)) output)))
      (T (setq output (cons row output)))))
  (reverse output))

(defun rbdw04:legacy-p (data / kind color)
  (setq kind (cdr (assoc 0 data)) color (cdr (assoc 62 data)))
  (or (and (= color 3) (member kind '("LINE" "SOLID")))
      (and (= color 7) (= kind "TEXT"))))

(defun rbdw04:dim-dxf (box dir group / lo hi anchor reference style gap a b plans pair)
  (setq lo (nth dir box) hi (nth (+ dir 2) box) reference (car group)
        anchor (nth (if (= dir 0) 1 2) box) style (cdr (assoc 3 (caddr group)))
        gap (rbdw:dimension-gap))
  (foreach pair (rbdw:visible-segments lo hi reference (tblsearch "DIMSTYLE" style))
    (setq a (if (= dir 0) (list (car pair) anchor 0.0) (list anchor (car pair) 0.0))
          b (if (= dir 0) (list (cadr pair) anchor 0.0) (list anchor (cadr pair) 0.0)))
    (setq plans (cons (list '(0 . "DIMENSION") '(100 . "AcDbEntity") '(8 . "RBDW-DIM")
       '(100 . "AcDbDimension") (cons 10 (rbdw:point-across b dir (+ anchor (if (= dir 0) (- gap) gap))))
       '(70 . 32) (cons 3 style) '(100 . "AcDbAlignedDimension")
       (cons 13 a) (cons 14 b) (cons 50 (if (= dir 0) 0.0 (/ pi 2.0))) '(100 . "AcDbRotatedDimension")) plans)))
  plans)

(defun rbdw04:dim-key (data / anchors)
  (setq anchors (rbdw:original-anchors data))
  (list (car anchors) (cadr anchors) (cdr (assoc 50 data))))

(defun rbdw04:package (states claims / state record boxes old box data generated erased stamp changed held blue dimensions keys key claim)
  (setq states (vl-remove-if '(lambda (state)
    (and (equal (list (cadar state)) (cadr state) 1e-6)
         (not (vl-some '(lambda (group) (nth 3 group)) (nth 7 (car state)))))) states)
        changed (mapcar 'caar states))
  (foreach claim claims
    (if (not (member (car claim) changed)) (setq held (append (cdr claim) held))))
  (foreach data held (setq keys (cons (rbdw04:dim-key (entget data '("RBDW-ANCHOR"))) keys)))
  (foreach state states
    (setq record (car state) boxes (cadr state) old (nth 1 record) blue (nth 2 state)
          stamp (list "RBDW04" '(1000 . "ROUNDED-4") (cons 1070 (cond ((nth 3 state)) (0)))))
    (foreach data (append (list (car record)) (mapcar '(lambda (d) (cdr (assoc -1 d))) (nth 8 record))
                    (rbdw04:dim-ids (nth 7 record)))
      (if (not (or (member data erased) (member data held))) (setq erased (cons data erased))))
    (foreach box boxes
      (setq generated (cons (rbdw04:clone (nth 6 record) old box stamp blue) generated) blue nil)
      (foreach data (nth 8 record)
        (if (not (rbdw04:legacy-p data))
          (setq generated (cons (rbdw04:clone data old box nil nil) generated))))
      (setq dimensions (append (rbdw04:dim-dxf box 0 (car (nth 7 record)))
                                (rbdw04:dim-dxf box 1 (cadr (nth 7 record)))))
      (foreach data dimensions
        (setq key (rbdw04:dim-key data))
        (if (not (vl-some '(lambda (known) (equal key known 1e-6)) keys))
          (setq generated (cons data generated) keys (cons key keys))))))
  (list generated erased (length changed)))

(defun rbdw04:check-box (box / x y pad-x pad-y)
  (setq x (- (nth 2 box) (car box)) y (- (nth 3 box) (cadr box))
        pad-x (max 75.0 (/ (- 300.0 x) 2.0)) pad-y (max 75.0 (/ (- 300.0 y) 2.0)))
  (list (- (car box) pad-x) (- (cadr box) pad-y)
        (+ (nth 2 box) pad-x) (+ (nth 3 box) pad-y)))

(defun rbdw04:check-outline (handle box)
  (append '((0 . "LWPOLYLINE") (100 . "AcDbEntity") (8 . "RBDW-CHECK") (62 . 6)
            (100 . "AcDbPolyline") (90 . 4) (70 . 1) (43 . 25.0))
          (list (list 10 (car box) (cadr box)) (list 10 (nth 2 box) (cadr box))
                (cons 10 (cddr box)) (list 10 (car box) (nth 3 box))
                (list -3 (list "RBDW04" '(1000 . "REVIEW-1") (cons 1005 handle))))))

(defun rbdw04:review-marks (window pending / targets set index entity data info handle target source old new erase box)
  (setq targets (mapcar '(lambda (item)
                           (cons (cdr (assoc 5 (nth 6 item))) (rbdw04:check-box (nth 1 item)))) pending)
        set (ssget "_X" '((0 . "LWPOLYLINE") (8 . "RBDW-CHECK") (410 . "Model") (-3 ("RBDW04"))))
        index 0)
  (repeat (if set (sslength set) 0)
    (setq entity (ssname set index) index (1+ index) data (entget entity '("RBDW04"))
          info (cdr (assoc "RBDW04" (cdr (assoc -3 data)))))
    (if (and (equal (car info) '(1000 . "REVIEW-1")) (setq handle (cdr (assoc 1005 info))))
      (cond
        ((setq target (assoc handle targets))
          (setq targets (vl-remove target targets))
          (if (not (equal (rbdw:rect data) (cdr target) 1e-6))
            (setq erase (cons entity erase) new (cons (rbdw04:check-outline handle (cdr target)) new))))
        ((if (and (handent handle) (setq source (entget (handent handle))))
           (and (setq box (rbdw:rect source))
                (vl-every '(lambda (p) (rbdw:inside window (trans p 0 1))) (rbdw:vertices source)))
           (and (setq old (rbdw:rect data))
                (rbdw:inside window (trans (mapcar '(lambda (a b) (/ (+ a b) 2.0)) old (cddr old)) 0 1))))
          (setq erase (cons entity erase))))))
  (foreach target targets (setq new (cons (rbdw04:check-outline (car target) (cdr target)) new)))
  (list new erase))

(defun rbdw04:locked-p (data / name layer)
  (setq name (cdr (assoc 8 data)) layer (tblsearch "LAYER" name))
  (if layer (/= 0 (logand 4 (cdr (assoc 70 layer))))
    (not (member name '("RBDW-CHECK" "RBDW-DIM")))))

(defun rbdw04:write (geometry originals / result made erased layer data entity)
  (regapp "RBDW04")
  (setq result (vl-catch-all-apply '(lambda ()
    (foreach layer '(("RBDW-CHECK" . 6) ("RBDW-DIM" . 3))
      (if (and (not (tblsearch "LAYER" (car layer)))
               (vl-some '(lambda (item) (= (car layer) (cdr (assoc 8 item)))) geometry)
               (not (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
                 '(100 . "AcDbLayerTableRecord") (cons 2 (car layer)) '(70 . 0)
                 (cons 62 (cdr layer)) '(6 . "Continuous")))))
        (exit)))
    (foreach data geometry
      (if (entmake data) (setq made (cons (entlast) made)) (exit)))
    (foreach entity originals
      (if (entdel entity) (setq erased (cons entity erased)) (exit)))
    (list made erased)) nil))
  (if (vl-catch-all-error-p result)
    (progn (foreach entity made (entdel entity)) (foreach entity erased (entdel entity)) nil)
    result))

(defun rbdw04:apply (geometry originals / group result)
  (setq group (= 0 (logand 8 (getvar "UNDOCTL"))))
  (if group (command "_.UNDO" "_Begin"))
  (setq result (rbdw04:write geometry originals))
  (if group (command "_.UNDO" "_End"))
  (if result
    (setq *rbdw04-last-change* (list (getvar "DWGPREFIX") (getvar "DWGNAME")
      (mapcar 'entget (car result)) (cadr result))))
  result)

(defun rbdw04:restore (replacement originals / restored removed data entity status group)
  (setq group (= 0 (logand 8 (getvar "UNDOCTL"))))
  (if group (command "_.UNDO" "_Begin"))
  (setq status (vl-catch-all-apply '(lambda ()
    (foreach entity originals (if (entdel entity) (setq restored (cons entity restored)) (exit)))
    (foreach data replacement
      (setq entity (cdr (assoc -1 data)))
      (if (entdel entity) (setq removed (cons entity removed)) (exit))) T) nil))
  (if (vl-catch-all-error-p status)
    (progn (foreach entity removed (entdel entity)) (foreach entity restored (entdel entity)) (setq status nil)))
  (if group (command "_.UNDO" "_End"))
  status)

(defun rbdw:rounding-drawing-p (state)
  (and state (equal (car state) (getvar "DWGPREFIX")) (equal (cadr state) (getvar "DWGNAME"))))

(defun rbdw:rounding-current-p (state)
  (and (rbdw:rounding-drawing-p state)
       (not (vl-some 'entget (nth 3 state)))
       (vl-every '(lambda (data) (equal data (entget (cdr (assoc -1 data))) 1e-6)) (nth 2 state))))

(defun c:RBDW04BACK () (c:RBDW03BACK))

(defun rbdw04:box-sizes (box dir)
  (strcat "筋长 " (rtos (- (nth (+ dir 2) box) (nth dir box)) 2 3)
    "，布筋范围 " (rtos (- (nth (- 3 dir) box) (nth (- 1 dir) box)) 2 3)))

(defun rbdw04:review-input (read / record box groups)
  (redraw)
  (princ (strcat "\n03A 可取整 " (itoa (length (cadr read))) " 块，图元或尺寸待核 " (itoa (caddr read)) " 块。"))
  (foreach record (cadr read)
    (setq box (nth 1 record) groups (nth 7 record))
    (rbdw:preview-box box 4)
    (princ (strcat "\n范围左下 " (rtos (car box) 2 1) "," (rtos (cadr box) 2 1)
      "，" (rbdw04:box-sizes box (nth 2 record)) "；取整参考 X="
      (rbdw:axis-coordinate (caar groups)) " / Y=" (rbdw:axis-coordinate (caadr groups)) "。"))))

(defun rbdw04:review-result (plan / state record old-box boxes box)
  (redraw)
  (foreach state (car plan)
    (setq record (car state) old-box (nth 1 record) boxes (cadr state))
    (if (and (nth 8 record) (not (equal (list old-box) boxes 1e-6)))
      (progn
        (rbdw:preview-box old-box 6)
        (princ (strcat "\n原范围左下 " (rtos (car old-box) 2 1) "," (rtos (cadr old-box) 2 1)
          "，" (rbdw04:box-sizes old-box (nth 2 record)) "。"))
        (foreach box boxes
          (rbdw:preview-box box 4)
          (princ (strcat "\n  试算后 " (rbdw04:box-sizes box (nth 2 record)) "。"))))))
  (princ "\n03B 试算完成。洋红是原范围，青色是拟写入范围。"))

(defun rbdw04:run (mode / *error* a b window step width read plan package answer pending marks geometry originals item)
  (defun *error* (message)
    (princ (strcat "\n03 未完成。原因：" message))
    (princ))
  (cond
    ((<= (getvar "CVPORT") 1) (princ "\n请在模型空间运行 RBDW03。"))
    ((and (setq a (getpoint "\n框选已识别的钢筋范围，第一个角点："))
          (setq b (getcorner a "\n对角点：")))
      (setq window (rbdw:bounds (list a b)))
      (initget 6) (setq step (cond ((getreal "\n尺寸取整步长(mm)<50>：")) (50.0)))
      (if (not (eq mode 'INPUT))
        (progn (initget 6) (setq width (cond ((getreal "\n局部加长基准范围(mm)<1000>：")) (1000.0)))))
      (setq read (rbdw04:read window step) pending (nth 4 read))
      (cond
        ((eq mode 'INPUT) (rbdw04:review-input read))
        (T
          (if (cadr read)
            (progn
              (rbdw04:review-input read)
              (setq plan (rbdw04:plan (car read) (cadr read) step width)
                    package (rbdw04:package (car plan) (nth 3 read)))
              (princ (strcat "\n试排更新 " (itoa (nth 2 package)) " 块原范围，其中局部加长 " (itoa (cadr plan))
                             " 处；冲突保留 " (itoa (caddr plan)) " 项（含共边联合待核），图元或尺寸待核 "
                             (itoa (length pending)) " 块。")))
            (princ (strcat "\n03 没有可取整的完整钢筋组，图元或尺寸待核 " (itoa (length pending)) " 块。")))
          (cond
            ((eq mode 'PREVIEW)
              (if plan (rbdw04:review-result plan))
              (foreach item pending (rbdw:preview-box (rbdw04:check-box (nth 1 item)) 6)))
            (T
              (setq marks (rbdw04:review-marks window pending)
                    geometry (append (car package) (car marks))
                    originals (append (cadr package) (cadr marks)))
              (if (or geometry originals)
                (progn
                  (initget "Apply") (setq answer (getkword "\n应用试排及待核标记 [应用(Apply)] <保留原图>："))
                  (if (= answer "Apply")
                    (cond
                      ((vl-some 'rbdw04:locked-p (append geometry (mapcar 'entget originals)))
                        (princ "\n涉及锁定图层，原图已保留。"))
                      ((rbdw04:apply geometry originals)
                        (if package
                          (princ "\n03 取整完成，已同步范围、筋线、布筋箭头和 CAD 尺寸。下一步 RBDW04 排版。"))
                        (princ (strcat "\n已核对待核框 " (itoa (length pending))
                          " 处，洋红粗框位于 RBDW-CHECK 图层。RBDW03BACK 可退回。")))
                      (T (princ "\n取整或待核标记写入失败，已恢复原图。"))))))))))))
  (princ))

(defun c:RBDW03A () (rbdw04:run 'INPUT))

(defun c:RBDW03B () (rbdw04:run 'PREVIEW))

(defun c:RBDW03 () (rbdw04:run nil))

(defun rbdw03:outline-box (component / boxes)
  (setq boxes (mapcar 'cadr component))
  (list (apply 'min (mapcar 'car boxes)) (apply 'min (mapcar 'cadr boxes))
        (apply 'max (mapcar 'caddr boxes)) (apply 'max (mapcar 'cadddr boxes))))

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

(defun rbdw03:outline-ticks (component dir / item scope lo hi ref ticks refs declared style a b axis intervals
    clean gap anchors)
  (foreach item component
    (setq scope (cadr item) a (nth dir scope) b (nth (+ dir 2) scope)
          ref (caddr item) axis (if ref (nth dir ref))
          ticks (cons a (cons b ticks)))
    (if (numberp axis)
      (progn
        (setq refs (cons axis refs) style (caddr ref))
        (if (<= (- a 1e-6) axis (+ b 1e-6)) (setq declared (cons axis declared))))))
  (if refs
    (progn
      (setq ticks (vl-sort ticks '<) lo (car ticks) hi (last ticks)
            style (if (and style (tblsearch "DIMSTYLE" style)) style (getvar "DIMSTYLE")))
      (if declared
        (progn
          ;; Nearby alternative datums can locate the same chain. Prefer the one shared by more ranges.
          (setq gap (* 2.0 (car (rbdw03:size (list (cons 3 style)))))
                declared (vl-sort declared '(lambda (x y / nx ny)
                  (setq nx (length (vl-remove-if-not '(lambda (v) (equal v x 1e-6)) refs))
                        ny (length (vl-remove-if-not '(lambda (v) (equal v y 1e-6)) refs)))
                  (if (= nx ny) (< x y) (> nx ny)))))
          (foreach axis declared
            (if (not (vl-some '(lambda (other) (< (abs (- other axis)) gap)) anchors))
              (progn
                (setq anchors (cons axis anchors))
                (if (not (vl-some '(lambda (tick) (equal tick axis 1e-5)) ticks))
                  (setq ticks (cons axis ticks)))))))
        (progn
          (setq refs (vl-sort refs '(lambda (left right / da db)
            (setq da (min (abs (- left lo)) (abs (- left hi)))
                  db (min (abs (- right lo)) (abs (- right hi))))
            (if (equal da db 1e-6) (< left right) (< da db)))))
          (if (not (vl-some '(lambda (tick) (equal tick (car refs) 1e-6)) ticks))
            (setq ticks (cons (car refs) ticks)))))
      (foreach axis (vl-sort ticks '<)
        (if (or (not clean) (> (- axis (car clean)) 1e-5)) (setq clean (cons axis clean))))
      (setq ticks (reverse clean))
      (while (cdr ticks)
        (setq intervals (cons (list (car ticks) (cadr ticks)) intervals) ticks (cdr ticks)))
      (list (reverse intervals) style))))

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

(defun rbdw03:outline-claim (component index / item box ref dir spans lo hi axis span a b result)
  (foreach item component
    (setq box (cadr item) ref (caddr item))
    (foreach dir '(0 1)
      (setq lo (nth dir box) hi (nth (+ dir 2) box) axis (if ref (nth dir ref))
            spans (cdr (assoc (list dir (nth (if (= dir 0) 1 2) box)) index)))
      (foreach span spans
        (setq a (car span) b (cadr span))
        (if (and (or (and (<= (- lo 1e-6) a b (+ hi 1e-6))
                          (or (equal a lo 1e-6) (equal b hi 1e-6)))
                     (and axis (or (equal (list a b) (list axis lo) 1e-6)
                                   (equal (list a b) (list hi axis) 1e-6))))
                 (not (member (caddr span) result)))
          (setq result (cons (caddr span) result))))))
  result)

(defun rbdw03:outline-label (interval dir lane side size / lo hi mid txt gap pad measure textlen inward center)
  (setq lo (car interval) hi (cadr interval) mid (/ (+ lo hi) 2.0)
        txt (car size) gap (max (caddr size) (* 0.15 txt))
        pad (* 0.20 txt) measure (- hi lo)
        textlen (* 0.63 txt (strlen (rtos measure 2 (if (equal measure (float (fix (+ measure 0.5))) 1e-5) 0 3))))
        inward (if (= dir 0) 1.0 -1.0)
        center (+ lane (* inward (if (= side 1) 1.0 -1.0) (+ gap (/ txt 2.0)))))
  (list (rbdw03:band dir (- lo (cadr size)) (+ hi (cadr size)) lane gap)
        (rbdw03:band dir (- mid (/ textlen 2.0) pad) (+ mid (/ textlen 2.0) pad) center (+ (/ txt 2.0) gap))))

(defun rbdw03:outline-labels (intervals dir lane size obstacles / interval side marks rows saved valid)
  (setq valid T)
  (foreach interval (vl-sort intervals '(lambda (a b / wa wb)
    (setq wa (- (cadr a) (car a)) wb (- (cadr b) (car b)))
    (if (equal wa wb 1e-6) (< (car a) (car b)) (> wa wb))))
    (if valid
      (progn
        (setq side 1 marks (rbdw03:outline-label interval dir lane side size))
        (if (not (rbdw03:clear-p (list marks) (append saved obstacles)))
          (setq side 4 marks (rbdw03:outline-label interval dir lane side size)))
        (if (rbdw03:clear-p (list marks) (append saved obstacles))
          (setq rows (cons (list (car interval) side marks) rows)
                saved (cons (list (cadr marks) nil) saved))
          (setq valid nil)))))
  (if valid (mapcar '(lambda (interval) (cdr (assoc (car interval) rows))) intervals)))

(defun rbdw03:outline-witness (component dir tick lane outline obstacles max-extension / item box lo hi across-lo across-hi origins origin end)
  (foreach item component
    (setq box (cadr item) lo (nth dir box) hi (nth (+ dir 2) box)
          across-lo (nth (- 1 dir) box) across-hi (nth (- 3 dir) box))
    (if (or (equal tick lo 1e-6) (equal tick hi 1e-6)
            (and (caddr item) (equal tick (nth dir (caddr item)) 1e-6) (<= lo tick hi)))
      (setq origins (cons (max across-lo (min lane across-hi)) origins))))
  (if (not origins) (setq origins (list (rbdw03:near-edge (list dir outline) lane))))
  (setq origin (rbdw03:witness-start dir tick lane origins obstacles))
  (if origin (list origin nil)
    (progn
      (setq origin (rbdw03:witness-start dir tick lane origins nil)
            end (+ lane (if (< origin lane) (- max-extension) max-extension)))
      ;; Limit the display length without moving the measured point off the edge.
      (if (rbdw03:witness-start dir tick lane (list end) obstacles)
        (list origin T)))))

(defun rbdw03:outline-scale (style / scale)
  (setq scale (rbdw03:style-number (tblsearch "DIMSTYLE" style) 40 (getvar "DIMSCALE")))
  (if (> scale 0.0) scale (/ 1.0 (getvar "CANNOSCALEVALUE"))))

(defun rbdw03:outline-direction (component dir box obstacles)
  (rbdw03:outline-place component dir box (rbdw03:outline-ticks component dir) obstacles))

(defun rbdw03:outline-place (component dir box info obstacles)
  (rbdw03:outline-place-near component dir box info obstacles nil nil))

(defun rbdw03:outline-place-near (component dir box info obstacles reach side-limit / style size step side edge sign factor lane labels
    interval row starts ticks result dims reservations inside-depth extension fixed scale)
  (if info
    (progn
      (setq style (cadr info) size (rbdw03:size (list (cons 3 style)))
            step (max 0.001 (apply '+ size))
            scale (rbdw03:outline-scale style)
            extension (* 0.50 (car size))
            inside-depth (/ (- (nth (- 3 dir) box) (nth (- 1 dir) box)) 2.0)
            ticks (cons (caar (car info)) (mapcar 'cadr (car info))))
      (foreach side (rbdw03:outline-sides component dir box)
        (setq edge (nth (+ (- 1 dir) (* side 2)) box) sign (if (= side 0) -1.0 1.0))
        (foreach factor '(1.4 2.1 -0.6 -1.2 -2.0 -3.0 3.0 4.0 5.0 6.0)
          (if (and (null result)
                   (or (null side-limit) (= side side-limit))
                   (or (> factor 0.0) (<= (* (- factor) step) inside-depth))
                   (setq lane (+ edge (* sign factor step)))
                   (or (null reach) (vl-every '(lambda (item / limits)
                     (setq limits (cadr item))
                     (<= (- (nth (- 1 dir) limits) reach) lane (+ (nth (- 3 dir) limits) reach))) component))
                   (setq labels (rbdw03:outline-labels (car info) dir lane size obstacles)))
            (progn
              (setq starts (mapcar '(lambda (tick)
                 (rbdw03:outline-witness component dir tick lane box obstacles extension)) ticks))
              (if (not (member nil starts))
                (progn
                  (setq dims nil reservations nil)
                  (foreach interval (car info)
                    (setq row (car labels) labels (cdr labels)
                          fixed (if (or (cadar starts) (cadadr starts)) (/ extension scale))
                          dims (cons (list dir interval lane (caar starts) (caadr starts) style (car row) fixed) dims)
                          starts (cdr starts)
                          reservations (append (rbdw03:reservations (cadr row)) reservations)))
                  (setq result (list (reverse dims) reservations))))))))
      result)))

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

(defun rbdw03:outline-inside-p (box window)
  (and (rbdw:inside window (trans (list (car box) (cadr box) 0.0) 0 1))
       (rbdw:inside window (trans (append (cddr box) '(0.0)) 0 1))
       (rbdw:inside window (trans (list (car box) (nth 3 box) 0.0) 0 1))
       (rbdw:inside window (trans (list (nth 2 box) (cadr box) 0.0) 0 1))))

(defun rbdw03:outline-key (data)
  (mapcar '(lambda (code) (cdr (assoc code data))) '(3 10 13 14 50 -3)))

(defun rbdw03:outline-plan (ranges index window / components existing component outline key peer held claim base obstacles
    x y row data ready old match made erase hidden accepted preview count region blocked)
  (setq components (rbdw03:outline-components (caddr ranges)) existing (rbdw03:outline-existing) count 0)
  (foreach component components
    (setq outline (rbdw03:outline-box component) key (nth 3 (car component))
          old (vl-remove-if-not '(lambda (item)
                  (and (equal key (car item)) (rbdw03:overlap outline (cadr item)))) existing)
          blocked (vl-some '(lambda (item) (not (rbdw03:outline-inside-p (cadr item) window))) old)
          claim (rbdw03:outline-claim component index))
    (cond
      (blocked (setq accepted (append (mapcar 'cadr component) accepted)))
      ((and claim (not (vl-some '(lambda (entity) (not (rbdw03:auto-dim-p entity))) claim)))
       (setq base (apply 'max (rbdw03:size (entget (car claim))))
             region (rbdw03:pad outline (* 14.0 base))
             obstacles (append held (rbdw03:graphics region (* 0.16 base) (append claim hidden))))
       (foreach peer existing
         (if (and (not (member peer old)) (rbdw03:overlap region (cadr peer))
                  (setq data (rbdw03:rendered-label (caddr peer))))
           (setq obstacles (cons (list data T T) obstacles))))
       (if (and (setq y (rbdw03:outline-direction component 1 outline obstacles))
                (setq x (rbdw03:outline-direction component 0 outline (append (cadr y) obstacles))))
         (progn
           (setq ready (append (car x) (car y)) held (append (cadr x) (cadr y) held)
                 preview (append ready preview) hidden (append claim hidden)
                 accepted (append (mapcar 'cadr component) accepted) count (1+ count))
           (foreach row ready
             (setq data (rbdw03:outline-dxf row outline key))
             (if (setq match (vl-some '(lambda (item)
               (if (equal (rbdw03:outline-key data) (rbdw03:outline-key (caddr item)) 1e-6) item)) old))
               (setq old (vl-remove match old))
               (setq made (cons data made))))
           (foreach row old (setq erase (cons (cdr (assoc -1 (caddr row))) erase))))))))
  (list made erase hidden accepted preview count))

(defun rbdw03:outline-preview (plan / row dir interval lane a b length-limit)
  (foreach row (nth 4 plan)
    (setq dir (car row) interval (cadr row) lane (nth 2 row)
          a (nth 3 row) b (nth 4 row))
    (if (nth 7 row)
      (setq length-limit (* (nth 7 row) (rbdw03:outline-scale (nth 5 row)))
            a (max (- lane length-limit) (min a (+ lane length-limit)))
            b (max (- lane length-limit) (min b (+ lane length-limit)))))
    (rbdw:preview-span (rbdw03:outline-point dir (car interval) a)
                       (rbdw03:outline-point dir (cadr interval) b) lane dir 4))
  (princ (strcat "\n04B 青线预览整组分段尺寸，" (itoa (nth 5 plan)) " 组。")))

(defun rbdw03:outline-apply (plan / made removed status old data entity)
  (setq status (vl-catch-all-apply '(lambda ()
    (regapp "RBDW-GROUP")
    (if (and (car plan) (not (tblsearch "LAYER" "RBDW-DIM-GROUP"))
             (not (entmake '((0 . "LAYER") (100 . "AcDbSymbolTableRecord") (100 . "AcDbLayerTableRecord")
                             (2 . "RBDW-DIM-GROUP") (70 . 0) (62 . 3) (6 . "Continuous")))))
      (exit))
    (foreach data (car plan)
      (if (entmake data) (setq made (cons (entlast) made)) (exit)))
    (foreach entity (cadr plan)
      (if (and (not (member entity removed)) (entdel entity)) (setq removed (cons entity removed))))
    (if (not (rbdw03:apply nil (rbdw03:visibility (append (nth 2 plan) (nth 6 plan)) (nth 2 plan)))) (exit))
    (list made removed)) nil))
  (if (vl-catch-all-error-p status)
    (progn
      (foreach entity made (entdel entity))
      (foreach entity removed (entdel entity))
      (princ "\n整组尺寸写入失败，保留原标注。") nil)
    status))

(defun rbdw03:outline-index (index hidden / row spans result)
  (foreach row index
    (if (setq spans (vl-remove-if '(lambda (span) (member (caddr span) hidden)) (cdr row)))
      (setq result (cons (cons (car row) spans) result))))
  (reverse result))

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

(defun rbdw03:offset-p (span group / dir box lo hi main)
  (setq dir (car group) box (cadr group) main (car (caddr group))
        lo (nth dir box) hi (nth (+ 2 dir) box))
  (and (or (and (< (car span) lo) (equal (cadr span) lo 1e-6))
           (and (> (cadr span) hi) (equal (car span) hi 1e-6)))
       (equal (rbdw03:line-position span dir) (rbdw03:line-position main dir) 1e-6)))

(defun rbdw03:axis-primary (spans lo hi axis / left right)
  (if (and (numberp axis) (< (+ lo 1e-6) axis (- hi 1e-6)))
    (progn
      (foreach span spans
        (cond
          ((equal (list lo axis) (list (car span) (cadr span)) 1e-6) (setq left span))
          ((equal (list axis hi) (list (car span) (cadr span)) 1e-6) (setq right span))))
      (if (and left right) (list left right)))))

(defun rbdw03:group-offset-p (span group / axis)
  (setq axis (nth 4 group))
  (or (rbdw03:offset-p span group)
      (and (numberp axis)
           (or (equal (list (car span) (cadr span)) (list axis (nth (car group) (cadr group))) 1e-6)
               (equal (list (car span) (cadr span)) (list (nth (+ 2 (car group)) (cadr group)) axis) 1e-6))
           (rbdw03:auto-dim-p (caddr span)))))

(defun rbdw03:groups (boxes index)
  (rbdw03:identified-groups boxes index nil))

(defun rbdw03:identified-groups (boxes index sources / box dir key group primary spans used entry span neighbors offsets already result
    source refs axis lo hi)
  (foreach box boxes
    (setq source (rbdw03:source box sources)
          refs (if source (rbdw:ref-info (entget (cdr (assoc -1 source)) '("RBDW-REF")))))
    (foreach dir '(0 1)
      (setq key (list dir (nth (if (= dir 0) 1 2) box))
            spans (cdr (assoc key index))
            lo (nth dir box) hi (nth (+ dir 2) box)
            axis (if (and refs (numberp (rbdw02:bar-direction source))
                          (/= dir (rbdw02:bar-direction source))) (nth dir refs))
            primary (cond ((rbdw03:axis-primary spans lo hi axis)) ((rbdw03:primary spans lo hi))))
      (if primary
        (setq group (cons (list dir box primary key axis) group)
              used (append (mapcar 'caddr primary) used)))))
  (foreach entry (reverse group)
    (setq spans (cdr (assoc (nth 3 entry) index)) offsets nil)
    (foreach span spans
      (if (and (not (member (caddr span) used)) (rbdw03:auto-dim-p (caddr span))
               (rbdw03:group-offset-p span entry))
        (progn
          (setq neighbors (vl-remove-if-not '(lambda (other)
            (and (equal (nth 3 other) (nth 3 entry)) (rbdw03:group-offset-p span other))) group))
          (if (= 1 (length neighbors)) (setq offsets (cons span offsets))))))
    (if (= 1 (length offsets))
      (setq entry (cons (car entry) (cons (cadr entry) (cons (append (caddr entry) offsets) (cdddr entry))))))
    (if (not (vl-some '(lambda (span)
        (or (member (caddr span) already) (not (rbdw03:auto-dim-p (caddr span))))) (caddr entry)))
      (setq result (cons entry result) already (append (mapcar 'caddr (caddr entry)) already))))
  (reverse result))

(defun rbdw03:axis-totals (groups index / group axis box dir span result)
  (foreach group groups
    (setq axis (nth 4 group) box (cadr group) dir (car group))
    (if (rbdw03:axis-primary (caddr group) (nth dir box) (nth (+ 2 dir) box) axis)
      (foreach span (cdr (assoc (nth 3 group) index))
        (if (and (equal (list (car span) (cadr span)) (list (nth dir box) (nth (+ 2 dir) box)) 1e-6)
                 (rbdw03:auto-dim-p (caddr span)))
          (setq result (cons (caddr span) result))))))
  result)

(defun rbdw03:zero-spans (index / row span data out)
  (foreach row index
    (foreach span (cdr row)
      (if (and (rbdw03:auto-dim-p (caddr span))
               (setq data (entget (caddr span)))
               (rbdw:zero-dimension-p (- (cadr span) (car span))
                 (tblsearch "DIMSTYLE" (cdr (assoc 3 data)))))
        (setq out (cons (caddr span) out)))))
  out)

(defun rbdw03:unique-index (index / row span kept prior signature key duplicates result)
  (foreach row index
    (setq kept nil prior nil)
    (foreach span (cdr row)
      (setq signature (list (car span) (cadr span) (cdr (assoc 3 (entget (caddr span))))))
      (if (and (rbdw03:auto-dim-p (caddr span))
               (vl-some '(lambda (key) (equal key signature 1e-6)) prior))
        (setq duplicates (cons (caddr span) duplicates))
        (progn
          (setq kept (cons span kept))
          (if (rbdw03:auto-dim-p (caddr span)) (setq prior (cons signature prior))))))
    (setq result (cons (cons (car row) (reverse kept)) result)))
  (list (reverse result) duplicates))

(defun rbdw03:source (box sources / matches)
  (setq matches (vl-remove-if-not '(lambda (source) (equal box (car source) 1e-6)) sources))
  (if (= 1 (length matches)) (cadar matches)))

(defun rbdw03:shared-buckets (groups sources zeros / group box dir data owner layer
    span key bucket item buckets)
  (foreach group groups
    (setq dir (car group) box (cadr group))
    (if (setq data (rbdw03:source box sources))
      (progn
        (setq layer (strcase (cdr (assoc 8 data))) owner (rbdw02:owner data))
        (foreach span (caddr group)
          (if (not (member (caddr span) zeros))
            (progn
              (setq key (list layer owner dir (car span) (cadr span)
                          (cdr (assoc 3 (entget (caddr span)))))
                    bucket (vl-some '(lambda (entry) (if (equal key (car entry) 1e-6) entry)) buckets)
                    item (list (nth (- 1 dir) box) (nth (- 3 dir) box) (caddr span)
                               (if (equal dir (rbdw02:bar-direction data))
                                 (list (nth dir box) (nth (+ 2 dir) box)))))
              (if bucket
                (setq buckets (subst (cons (car bucket) (cons item (cdr bucket))) bucket buckets))
                (setq buckets (cons (list key item) buckets)))))))))
  buckets)

(defun rbdw03:shared-runs (items / item edge current runs)
  (foreach item items
    (if (and edge (> (car item) (+ edge 1e-6)))
      (setq runs (cons current runs) current nil edge nil))
    (setq current (cons item current)
          edge (if edge (max edge (cadr item)) (cadr item))))
  (if current (setq runs (cons current runs)))
  runs)

(defun rbdw03:shared-spans (groups sources zeros / bucket dir ordered run item keeper span top hidden outer upper)
  (foreach bucket (rbdw03:shared-buckets groups sources zeros)
    (setq dir (nth 2 (car bucket))
          ordered (vl-sort (cdr bucket) '(lambda (a b)
            (if (equal (car a) (car b) 1e-6) (< (cadr a) (cadr b)) (< (car a) (car b))))))
    (foreach run (rbdw03:shared-runs ordered)
      (if (cdr run)
        (progn
          (setq span (nth 3 (car run))
                top (and (= dir 0) span (vl-every '(lambda (item) (equal span (nth 3 item) 1e-6)) run))
                keeper (last run))
          (if (or top (= dir 1))
            (foreach item run
              (if (> (cadr item) (cadr keeper)) (setq keeper item))))
          (foreach item run
            (if (not (equal item keeper))
              (setq hidden (cons (caddr item) hidden))))
          (if top (setq upper (cons (caddr keeper) upper))
            (setq outer (cons (caddr keeper) outer)))))))
  (list hidden outer upper))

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

(defun rbdw03:bars (region / set i data width points a b dir box rows)
  (setq set (ssget "_X" '((0 . "LWPOLYLINE") (8 . "RB09-?-?-DRAW")
                          (90 . 2) (410 . "Model"))) i 0)
  (repeat (if set (sslength set) 0)
    (setq data (entget (ssname set (float i)) '("RBWF")) i (1+ i)
          width (cdr (assoc 43 data)))
    (if (and (member (cdr (assoc 62 data)) '(1 3)) width (> width 0.0)
             (rbdw03:visible-p data) (rbdw:flat-polyline data))
      (progn
        (setq points (rbdw:vertices data) a (car points) b (cadr points)
              dir (cond ((equal (cadr a) (cadr b) 1e-6) 0)
                        ((equal (car a) (car b) 1e-6) 1)))
        (if (and dir (rbdw03:overlap region (rbdw03:pad (rbdw:bounds points) (/ width 2.0))))
          (progn
            (setq box (rbdw:bounds points))
            (setq rows (cons (list (strcase (cdr (assoc 8 data))) (rbdw02:owner data) dir
                    (nth dir box) (nth (+ dir 2) box) (nth (- 1 dir) a)) rows)))))))
  rows)

(defun rbdw03:bar-tracks (group sources bars / box dir data layer owner bar lo hi out complete)
  (setq box (cadr group) dir (car group))
  (if (and (setq data (rbdw03:source box sources)) (equal dir (rbdw02:bar-direction data)))
    (progn
      (setq layer (strcat (substr (strcase (cdr (assoc 8 data))) 1 8) "-DRAW")
            owner (rbdw02:owner data))
      (setq lo (nth dir box) hi (nth (+ dir 2) box))
      (foreach bar bars
        (if (and (equal (car bar) layer) (equal (cadr bar) owner) (= (nth 2 bar) dir)
                 (< (max lo (nth 3 bar)) (min hi (nth 4 bar)))
                 (<= (nth (- 1 dir) box) (nth 5 bar) (nth (- 3 dir) box)))
          (cond
            ((and (<= (nth 3 bar) (+ lo 1e-6)) (>= (nth 4 bar) (- hi 1e-6)))
              (setq complete (cons bar complete)))
            ((or (equal (nth 3 bar) lo 1e-6) (equal (nth 4 bar) hi 1e-6))
              (setq out (cons bar out))))))))
  (if complete complete out))

(defun rbdw03:neighbor-bars (group source origins bars / box dir layer bar neighbors)
  (if (and source origins)
    (progn
      (setq box (cadr group) dir (car group)
            layer (strcat (substr (strcase (cdr (assoc 8 source))) 1 8) "-DRAW"))
      (foreach bar bars
        (if (and (equal (car bar) layer) (= (nth 2 bar) dir)
                 (< (max (nth 3 bar) (nth dir box)) (min (nth 4 bar) (nth (+ dir 2) box)))
                 (not (vl-some '(lambda (origin) (equal origin (nth 5 bar) 1e-6)) origins)))
          (setq neighbors (cons (nth 5 bar) neighbors))))))
  neighbors)

(defun rbdw03:near-edge (group lane / dir box lo hi)
  (setq dir (car group) box (cadr group) lo (nth (- 1 dir) box) hi (nth (- 3 dir) box))
  (if (< (abs (- lane lo)) (abs (- lane hi))) lo hi))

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

(defun rbdw03:footprints (span dir lane / data size txt arrow pad lo hi middle half label delta)
  (setq data (entget (caddr span)) size (rbdw03:size data) txt (car size)
        arrow (cadr size) pad (max (caddr size) (* 0.20 txt) 0.001)
        lo (car span) hi (cadr span) middle (/ (+ lo hi) 2.0)
        half (+ (* 0.42 txt (strlen (rtos (- hi lo) 2 3))) pad)
        label (if (cdddr span) (nth 3 span) (rbdw03:rendered-label data))
        delta (- lane (nth (- 1 dir) (cdr (assoc 10 data)))))
  (if (< (- hi lo) (+ (* 2.0 half) (* 2.0 arrow)))
    (setq half (+ (/ (- hi lo) 2.0) (* 2.0 half) arrow)))
  (list (rbdw03:band dir (- lo arrow) (+ hi arrow) lane pad)
        (if label
          (rbdw03:pad (mapcar '+ label (if (= dir 0) (list 0.0 delta 0.0 delta)
                                         (list delta 0.0 delta 0.0))) pad)
          (rbdw03:band dir (- middle half) (+ middle half) lane (+ txt pad)))))

(defun rbdw03:graphics (region margin moving / set i entity data box kind dim mark result)
  (setq set (ssget "_X" '((0 . "TEXT,MTEXT,LINE,LWPOLYLINE,SOLID,CIRCLE,DIMENSION")
                           (8 . "RB09-?-?-DRAW,RBDW-DIM") (410 . "Model"))) i 0)
  (repeat (if set (sslength set) 0)
    (setq entity (ssname set (float i)) i (1+ i) data (entget entity '("RBDW-ANCHOR")) kind (cdr (assoc 0 data)))
    (if (and (not (member entity moving)) (rbdw03:visible-p data))
      (cond
        ((and (= kind "DIMENSION") (setq dim (rbdw02:dimension data nil)))
          (foreach mark (rbdw03:reservations
                          (rbdw03:footprints (cdr dim) (caar dim) (rbdw03:line-position (cdr dim) (caar dim))))
            (if (rbdw03:overlap region (car mark)) (setq result (cons mark result)))))
        ((and (setq box (rbdw03:entity-bounds data))
              (rbdw03:overlap region (setq box (rbdw03:pad box margin))))
          (setq result (cons (list box (or (member kind '("TEXT" "MTEXT"))
                        (and (= kind "LWPOLYLINE") (not (equal 2 (cdr (assoc 62 data))))))
                        (member kind '("TEXT" "MTEXT"))) result))))))
  result)

(defun rbdw03:clear-p (marks obstacles)
  ;; The scope line may cross the ruler, but must not run through a number.
  (not (vl-some '(lambda (mark)
    (vl-some '(lambda (obstacle)
      (or (rbdw03:overlap (cadr mark) (car obstacle))
          (and (cadr obstacle) (rbdw03:overlap (car mark) (car obstacle))))) obstacles)) marks)))

(defun rbdw03:track-coordinates (group measured / bar candidates)
  (foreach bar (nth 7 group)
    (if (<= (- (nth 3 bar) 1e-6) measured (+ (nth 4 bar) 1e-6))
      (setq candidates (cons (nth 5 bar) candidates))))
  candidates)

(defun rbdw03:witness-start (dir measured lane candidates obstacles / ordered)
  (setq ordered
    (vl-sort candidates '(lambda (a b / da db)
      (setq da (abs (- lane a)) db (abs (- lane b)))
      (if (equal da db 1e-8) (< a b) (< da db)))))
  (vl-some '(lambda (origin / segment)
    (setq segment (rbdw03:band (- 1 dir) (min lane origin) (max lane origin) measured 0.001))
    (if (not (vl-some '(lambda (obstacle)
               (and (nth 2 obstacle) (rbdw03:overlap segment (car obstacle)))) obstacles))
      origin)) ordered))

(defun rbdw03:routes (group lane obstacles / span dir box inside edge first second a b bar-a bar-b result valid)
  (setq valid T dir (car group) box (cadr group)
        inside (<= (nth (- 1 dir) box) lane (nth (- 3 dir) box))
        edge (rbdw03:near-edge group lane))
  (foreach span (caddr group)
    (setq first (rbdw03:track-coordinates group (car span))
          second (rbdw03:track-coordinates group (cadr span))
          a (rbdw03:witness-start dir (car span) lane (cons edge first) obstacles)
          b (rbdw03:witness-start dir (cadr span) lane (cons edge second) obstacles))
    (if (and a b)
      (progn
        ;; A ruler outside the range can identify the same endpoints from the near edge.
        (if (and inside (or first second) (not (or (member a first) (member b second))))
          (progn
            (setq bar-a (rbdw03:witness-start dir (car span) lane first obstacles)
                  bar-b (rbdw03:witness-start dir (cadr span) lane second obstacles))
            (cond
              ((and bar-a (or (null bar-b) (< (abs (- lane bar-a)) (abs (- lane bar-b)))))
                (setq a bar-a))
              (bar-b (setq b bar-b)))))
        (setq result (cons (list a b) result)))
      (setq valid nil)))
  (if valid (reverse result)))

(defun rbdw03:reservations (marks)
  (list (list (car marks) T) (list (cadr marks) T T)))

(defun rbdw03:lane-marks (spans dir lane)
  (mapcar '(lambda (span) (rbdw03:footprints span dir lane)) spans))

(defun rbdw03:overlapping-labels-p (marks / label previous hit)
  (foreach mark marks
    (setq label (cadr mark))
    (if (vl-some '(lambda (old) (rbdw03:overlap old label)) previous) (setq hit T))
    (setq previous (cons label previous)))
  hit)

(defun rbdw03:nearest-distance (coordinate origins)
  (apply 'min (mapcar '(lambda (origin) (abs (- origin coordinate))) origins)))

(defun rbdw03:text-center-across (label dir)
  (/ (+ (nth (- 1 dir) label) (nth (- 3 dir) label)) 2.0))

(defun rbdw03:belongs-p (group marks / dir origins neighbors)
  (setq dir (car group) origins (nth 5 group) neighbors (nth 6 group))
  (or (nth 4 group) (null origins) (null neighbors)
      (vl-every '(lambda (mark / coordinate)
        (setq coordinate (rbdw03:text-center-across (cadr mark) dir))
        (< (+ (rbdw03:nearest-distance coordinate origins) 1e-6)
           (rbdw03:nearest-distance coordinate neighbors))) marks)))

(defun rbdw03:lane-rank (lane low high spacing outer-direction / clearance)
  (setq clearance (min (- lane low) (- high lane)))
  (cond
    ((or (and (equal outer-direction 0) (< lane low))
         (and (or (equal outer-direction 1) (eq outer-direction 'TOP)) (> lane high))) -1)
    ((>= (+ clearance 1e-6) spacing) 0)
    ((> clearance 0.0) 1)
    (T 2)))

(defun rbdw03:lanes (group obstacles retained / dir box anchor other spans size step lane low high result
    inside-low inside-high reach extent obstacle bounds a b gap candidate sign rank-a rank-b outer bar center try-left
    origins marks mark footprint offset label-offsets scored)
  (setq dir (car group) box (cadr group) spans (caddr group)
        anchor (nth (if (= dir 0) 1 2) box) other (nth (if (= dir 0) 3 0) box)
        size (rbdw03:size (entget (caddr (car spans)))) step (max 0.001 (+ (car size) (apply 'max (cdr size))))
        lane (rbdw03:line-position (car spans) dir) sign (if (< lane anchor) -1.0 1.0)
        inside-low (min anchor other) inside-high (max anchor other) outer (nth 4 group)
        center (/ (+ inside-low inside-high) 2.0)
        origins (if (not outer) (nth 5 group))
        try-left (and (= dir 1) (not outer) (> lane center)
                      (or (not (rbdw03:clear-p (rbdw03:lane-marks spans dir lane) obstacles))
                          (not (rbdw03:routes group lane obstacles))))
        reach (if *rbdw03-extra-range-lanes* (* 4.0 step)
                (min (- inside-high inside-low) (* 2.0 step)))
        low (- inside-low reach) high (+ inside-high reach)
        extent (list (apply 'min (mapcar 'car spans)) (apply 'max (mapcar 'cadr spans)))
        result (list lane (+ anchor (* sign step)) (- anchor (* sign step))
                    (+ other step) (- other step) (/ (+ anchor other) 2.0) low high))
  (if retained (setq result (cons retained result)))
  (if origins
    (progn
      (setq marks (rbdw03:lane-marks spans dir 0.0)
            label-offsets (mapcar '(lambda (mark) (rbdw03:text-center-across (cadr mark) dir)) marks))
      (foreach bar origins
        (foreach offset label-offsets
          (setq result (cons (+ (- bar offset) step) (cons (- (- bar offset) step) result)))))))
  (foreach obstacle obstacles
    (setq bounds (car obstacle) a (nth dir bounds) b (nth (+ 2 dir) bounds))
    (if (and (< a (cadr extent)) (> b (car extent)))
      (foreach candidate (list (- (nth (- 1 dir) bounds) (* 1.1 step))
                               (+ (nth (- 3 dir) bounds) (* 1.1 step)))
        (if (<= low candidate high) (setq result (cons candidate result))))
      (foreach mark marks
        (foreach footprint mark
          (if (< (max a (nth dir footprint)) (min b (nth (+ dir 2) footprint)))
            (foreach candidate (list (- (nth (- 1 dir) bounds) (nth (- 3 dir) footprint) 1e-6)
                                     (+ (- (nth (- 3 dir) bounds) (nth (- 1 dir) footprint)) 1e-6))
              (if (<= low candidate high) (setq result (cons candidate result)))))))))
  (foreach candidate (vl-sort result '<)
    (if (<= low candidate high)
      (setq scored (cons (list candidate
        (if origins
          (apply 'max (mapcar '(lambda (offset) (rbdw03:nearest-distance (+ candidate offset) origins)) label-offsets))
          (abs (- candidate (rbdw03:near-edge group candidate))))) scored))))
  (mapcar 'car (vl-sort scored '(lambda (first second)
    (setq a (car first) b (car second))
    (setq rank-a (rbdw03:lane-rank a inside-low inside-high step outer)
          rank-b (rbdw03:lane-rank b inside-low inside-high step outer)
          gap (- (cadr first) (cadr second)))
    (cond
      ((and origins (not (equal gap 0.0 1e-8))) (< gap 0.0))
      ((and try-left (< a center) (>= b center)) T)
      ((and try-left (>= a center) (< b center)) nil)
      ((/= rank-a rank-b) (< rank-a rank-b))
      ((equal gap 0.0 1e-8)
        (setq gap (- (abs (- a lane)) (abs (- b lane))))
        (if (equal gap 0.0 1e-8) (< a b) (< gap 0.0)))
      (T (< gap 0.0)))))))

(defun rbdw03:group-reservations (group lane / dir span records)
  (setq dir (car group))
  (foreach span (caddr group)
    (setq records (append (rbdw03:reservations
                    (rbdw03:footprints span dir (if lane lane (rbdw03:line-position span dir)))) records)))
  records)

(defun rbdw03:try-placement (group obstacles retained / dir spans lane marks routes)
  (setq dir (car group) spans (caddr group))
  (vl-some '(lambda (lane)
    (setq marks (rbdw03:lane-marks spans dir lane))
    (if (and (rbdw03:belongs-p group marks) (rbdw03:clear-p marks obstacles)
             (setq routes (rbdw03:routes group lane obstacles)))
      (list lane routes))) (rbdw03:lanes group obstacles retained)))

(defun rbdw03:chain-adjacent-p (a b / dir first second across)
  (setq dir (car a) first (cadr a) second (cadr b) across (- 1 dir))
  (and (or (equal (nth (+ dir 2) first) (nth dir second) 1e-6)
           (equal (nth (+ dir 2) second) (nth dir first) 1e-6))
       (< (+ (max (nth across first) (nth across second)) 1e-6)
          (min (nth (+ across 2) first) (nth (+ across 2) second)))))

(defun rbdw03:shown-span-p (spans lo hi excluded)
  (vl-some '(lambda (span)
    (and (equal (list lo hi) (list (car span) (cadr span)) 1e-6)
         (not (member (caddr span) excluded))
         (not (equal 1 (cdr (assoc 60 (entget (caddr span)))))))) spans))

(defun rbdw03:scope-offset-totals (sources index excluded / source data owner dir box refs axis key
    records group peer lo hi axis-low far total parts offset candidates span result)
  (foreach source sources
    (setq data (cadr source) box (car source))
    (if (and (setq owner (rbdw02:owner data)) (numberp (setq dir (rbdw02:bar-direction data)))
             (setq refs (rbdw:ref-info (entget (cdr (assoc -1 data)) '("RBDW-REF"))))
             (numberp (setq axis (nth (- 1 dir) refs))))
      (progn
        (setq dir (- 1 dir) key (list dir (nth (if (= dir 0) 1 2) box)))
        (setq records (cons (list dir box axis key (list (strcase (cdr (assoc 8 data))) owner)) records)))))
  ;; The outside offset plus the full scope already measures from the axis to the far edge.
  ;; The next scope may have the same interval as its own offset, on any dimension lane.
  (foreach group records
    (setq dir (car group) box (cadr group) axis (caddr group)
          lo (nth dir box) hi (nth (+ dir 2) box) axis-low (< axis (- lo 1e-6)))
    (if (or axis-low (> axis (+ hi 1e-6)))
      (progn
        (setq far (if axis-low hi lo)
              total (if axis-low (list axis hi) (list lo axis))
              offset (if axis-low (list axis lo) (list hi axis))
              parts (cdr (assoc (nth 3 group) index)))
        (if (and (rbdw03:shown-span-p parts lo hi excluded)
                 (rbdw03:shown-span-p parts (car offset) (cadr offset) excluded))
          (foreach peer records
            (if (and (equal (nth 4 group) (nth 4 peer)) (= dir (car peer))
                     (equal axis (caddr peer) 1e-6)
                     (equal far (nth (+ dir (if axis-low 0 2)) (cadr peer)) 1e-6)
                     (rbdw03:chain-adjacent-p group peer))
              (foreach span (cdr (assoc (nth 3 peer) index))
                (if (and (equal total (list (car span) (cadr span)) 1e-6)
                         (rbdw03:auto-dim-p (caddr span)) (not (member (caddr span) excluded)))
                  (setq result (cons (caddr span) result))))))))))
  result)

(defun rbdw03:scope-chains (groups sources / group source dir owner key bucket buckets pool queue component
    connected peer chain previous valid result)
  (foreach group groups
    (setq dir (car group) source (rbdw03:source (cadr group) sources))
    (if (and source (setq owner (rbdw02:owner source)) (numberp (rbdw02:bar-direction source))
             (/= dir (rbdw02:bar-direction source)))
      (progn
        (setq key (list (strcase (cdr (assoc 8 source))) owner dir) bucket (assoc key buckets))
        (if bucket
          (setq buckets (subst (cons key (cons group (cdr bucket))) bucket buckets))
          (setq buckets (cons (list key group) buckets))))))
  (foreach bucket buckets
    (setq pool (cdr bucket) dir (nth 2 (car bucket)))
    (while pool
      (setq queue (list (car pool)) pool (cdr pool) component nil)
      (while queue
        (setq connected (car queue) queue (cdr queue) component (cons connected component))
        (foreach peer pool
          (if (rbdw03:chain-adjacent-p connected peer)
            (setq queue (cons peer queue) pool (vl-remove peer pool)))))
      (if (cdr component)
        (progn
          (setq chain (vl-sort component '(lambda (a b) (< (nth dir (cadr a)) (nth dir (cadr b)))))
                valid (= (length chain) (length component)) previous (car chain))
          (foreach connected (cdr chain)
            (if (not (rbdw03:chain-adjacent-p previous connected)) (setq valid nil))
            (setq previous connected))
          (if valid (setq result (cons chain result)))))))
  (reverse result))

(defun rbdw03:chain-spans (chain suppressed / dir group box lo hi prim span core offsets ticks hidden left right valid anchored a b)
  (setq dir (caar chain) valid T)
  (foreach group chain
    (setq box (cadr group)
          prim (rbdw03:primary (caddr group) (nth dir box) (nth (+ dir 2) box)))
    (if (or (null prim) (vl-some '(lambda (item) (member (caddr item) suppressed)) prim))
      (setq valid nil))
    (if (and (cadr prim) (numberp (nth 4 group)) (equal (cadar prim) (nth 4 group) 1e-6))
      (setq anchored T))
    (setq core (append core prim)
          offsets (append offsets (vl-remove-if '(lambda (item)
             (or (member item prim) (member (caddr item) suppressed))) (caddr group)))))
  (if valid
    (progn
      (setq lo (caar core) hi (cadr (last core))
            ticks (cons lo (mapcar 'cadr core)))
      (foreach span offsets
        (setq a (vl-some '(lambda (tick) (equal tick (car span) 1e-6)) ticks)
              b (vl-some '(lambda (tick) (equal tick (cadr span) 1e-6)) ticks))
        (cond
          ((or (and a b)
               (and anchored (or a b) (<= (- lo 1e-6) (car span) (cadr span) (+ hi 1e-6))))
            (setq hidden (cons (caddr span) hidden)))
          ((and (< (car span) lo) (equal (cadr span) lo 1e-6))
            (setq left (cons span left)))
          ((and (> (cadr span) hi) (equal (car span) hi 1e-6))
            (setq right (cons span right)))))
      (list (append (if (not (cdr left)) left) core (if (not (cdr right)) right)) hidden))))

(defun rbdw03:chain-start (chain dir at lane box obstacles / group scope a b origins)
  (foreach group chain
    (setq scope (cadr group) a (nth dir scope) b (nth (+ dir 2) scope))
    (if (<= (- a 1e-6) at (+ b 1e-6))
      (setq origins (cons (rbdw03:near-edge group lane) origins))))
  (rbdw03:witness-start dir at lane
    (if origins origins (list (rbdw03:near-edge (list dir box) lane))) obstacles))

(defun rbdw03:alternate-label (span dir lane mark / data style side label across low high)
  (setq data (entget (caddr span) '("ACAD"))
        style (tblsearch "DIMSTYLE" (cdr (assoc 3 data)))
        side (rbdw03:style-number style 77 (getvar "DIMTAD"))
        label (cadr mark) across (- 1 dir))
  (if (and (member side '(1 4))
           (not (member '(1000 . "DSTYLE") (cdr (assoc "ACAD" (cdr (assoc -3 data))))))
           (rbdw03:rendered-label data))
    (progn
      (setq low (nth across label) high (nth (+ across 2) label))
      (list (list (car mark) (rbdw03:band dir (nth dir label) (nth (+ dir 2) label)
                    (- (* 2.0 lane) (/ (+ low high) 2.0)) (/ (- high low) 2.0)))
            (if (= side 1) 4 1)))))

(defun rbdw03:chain-labels (spans dir lane obstacles / rows span mark row selected placed alternate side valid)
  (setq valid T)
  (foreach span spans
    (setq rows (cons (list span (rbdw03:footprints span dir lane)) rows)))
  ;; Keep the larger dimensions on their normal side before trying the alternate side for short ones.
  (foreach row (vl-sort rows '(lambda (a b / first second da db)
    (setq first (car a) second (car b)
          da (- (cadr first) (car first)) db (- (cadr second) (car second)))
    (if (equal da db 1e-6) (< (car first) (car second)) (> da db))))
    (if valid
      (progn
        (setq span (car row) mark (cadr row) side nil)
        (if (not (rbdw03:clear-p (list mark) (append placed obstacles)))
          (if (and (setq alternate (rbdw03:alternate-label span dir lane mark))
                   (rbdw03:clear-p (list (car alternate)) (append placed obstacles)))
            (setq mark (car alternate) side (cadr alternate))
            (setq valid nil)))
        (if valid
          (setq selected (cons (list (caddr span) mark side) selected)
                placed (cons (list (cadr mark) nil) placed))))))
  (if valid
    (mapcar '(lambda (item) (cdr (assoc (caddr item) selected))) spans)))

(defun rbdw03:chain-placement (chain spans obstacles / dir boxes box group low high lanes same original marks
    ticks starts routes labels *rbdw03-extra-range-lanes*)
  (setq dir (caar chain) boxes (mapcar 'cadr chain)
        box (list (apply 'min (mapcar 'car boxes)) (apply 'min (mapcar 'cadr boxes))
                  (apply 'max (mapcar 'caddr boxes)) (apply 'max (mapcar 'cadddr boxes)))
        group (list dir box spans nil 1)
        low (nth (- 1 dir) box) high (nth (- 3 dir) box)
        original (rbdw03:line-position (car spans) dir)
        same (vl-every '(lambda (span) (equal original (rbdw03:line-position span dir) 1e-6)) spans)
        *rbdw03-extra-range-lanes* T
        lanes (rbdw03:lanes group obstacles nil)
        ticks (cons (caar spans) (mapcar 'cadr spans)))
  (if same (setq lanes (cons original (vl-remove original lanes))))
  (vl-some '(lambda (lane)
    (if (and (or (< lane (- low 1e-6)) (> lane (+ high 1e-6)))
             (setq labels (rbdw03:chain-labels spans dir lane obstacles)))
      (progn
        (setq starts (mapcar '(lambda (point) (rbdw03:chain-start chain dir point lane box obstacles)) ticks))
        (if (not (member nil starts))
          (progn
            (setq routes nil)
            (while (cdr starts)
              (setq routes (cons (list (car starts) (cadr starts)) routes) starts (cdr starts)))
            (setq marks (mapcar 'car labels))
            (list lane (reverse routes) (apply 'append (mapcar 'rbdw03:reservations marks))
                  (mapcar 'cadr labels))))))) lanes))

(defun rbdw03:chain-layout (groups sources suppressed obstacles / chain parts spans attempt free group span routes pair
    dir data moves placed hidden consumed bands sides side)
  (setq bands 0)
  (foreach chain (rbdw03:scope-chains groups sources)
    (if (setq parts (rbdw03:chain-spans chain suppressed))
      (progn
        (setq spans (car parts) free (append obstacles placed))
        ;; Dimensions outside this chain keep their current footprints while choosing a common lane.
        (foreach group groups
          (foreach span (caddr group)
            (if (and (not (member (caddr span) suppressed)) (not (member (caddr span) consumed))
                     (not (member (caddr span) (cadr parts))) (not (member span spans)))
              (setq free (append (rbdw03:reservations
                (rbdw03:footprints span (car group) (rbdw03:line-position span (car group)))) free)))))
        (if (setq attempt (rbdw03:chain-placement chain spans free))
          (progn
            (setq dir (caar chain) routes (cadr attempt) sides (nth 3 attempt) bands (1+ bands)
                  hidden (append (cadr parts) hidden) consumed (append (cadr parts) consumed)
                  placed (append (caddr attempt) placed))
            (foreach span spans
              (setq data (entget (caddr span)) pair (car routes) routes (cdr routes)
                    side (car sides) sides (cdr sides)
                    consumed (cons (caddr span) consumed))
              (if (or side (not (equal (car attempt) (rbdw03:line-position span dir) 1e-6))
                      (not (equal pair (mapcar '(lambda (point) (nth (- 1 dir) point))
                                              (rbdw03:witness-points data dir)) 1e-6)))
                (setq moves (cons (append (list (caddr span) dir (car attempt)) pair (if side (list side))) moves)))))))))
  (list moves hidden placed consumed bands))

(defun rbdw03:witness-points (data dir / a b)
  (setq a (cdr (assoc 13 data)) b (cdr (assoc 14 data)))
  (if (> (nth dir a) (nth dir b)) (list b a) (list a b)))

(defun rbdw03:relayout-pair (entry placed obstacles / group box step nearby item fixed plan reservations replacement)
  ;; A range dimension may move to the other side to make room for its neighbor's bar length.
  (setq group (car entry)
        step (apply 'max (rbdw03:size (entget (caddr (car (caddr group)))))))
  (setq box (rbdw03:pad (cadr group) (* 3.0 step))
        nearby (vl-remove-if-not '(lambda (item)
          (and (not (nth 5 (car item)))
               (vl-some '(lambda (mark) (rbdw03:overlap (car mark) box)) (caddr item)))) placed))
  (vl-some '(lambda (other)
    (setq fixed obstacles)
    (foreach item placed
      (if (not (or (eq item entry) (eq item other)))
        (setq fixed (append (caddr item) fixed))))
    (if (setq plan (rbdw03:try-placement group fixed nil))
      (progn
        (setq reservations (rbdw03:group-reservations group (car plan)))
        (if (setq replacement (rbdw03:try-placement (car other) (append reservations fixed) (caadr other)))
          (list (list group plan reservations) other
            (list (car other) replacement (rbdw03:group-reservations (car other) (car replacement)))))))) nearby))

(defun rbdw03:layout (groups obstacles / group dir span plan entry records data pending near
    occupied placed other pair routes moves skipped update *rbdw03-extra-range-lanes*)
  (setq occupied obstacles
        pending (mapcar '(lambda (group) (rbdw03:group-reservations group nil)) groups))
  (foreach group groups
    (setq pending (cdr pending)
          plan (rbdw03:try-placement group (append occupied (apply 'append pending)) nil)
          records (rbdw03:group-reservations group (car plan))
          placed (cons (list group plan records) placed)
          occupied (append records occupied)))
  (setq placed (reverse placed))
  ;; A later range dimension can free a closer position for an earlier bar label.
  (foreach entry placed
    (if (or (null (cadr entry)) (and (nth 5 (car entry)) (not (nth 4 (car entry)))))
      (progn
        (setq near obstacles)
        (foreach other placed
          (if (not (equal other entry)) (setq near (append (caddr other) near))))
        (if (setq plan (rbdw03:try-placement (car entry) near (car (cadr entry))))
          (setq placed (subst (list (car entry) plan (rbdw03:group-reservations (car entry) (car plan)))
                              entry placed))))))
  (foreach entry placed
    (if (and (member entry placed) (null (cadr entry)) (nth 5 (car entry))
             (setq update (rbdw03:relayout-pair entry placed obstacles)))
      (setq placed (subst (caddr update) (cadr update) (subst (car update) entry placed)))))
  (if *rbdw03-finish-range*
    (progn
      (setq *rbdw03-extra-range-lanes* T)
      (foreach entry placed
        (if (and (null (cadr entry)) (null (nth 5 (car entry))))
          (progn
            (setq near obstacles)
            (foreach other placed
              (if (not (eq other entry)) (setq near (append (caddr other) near))))
            (if (setq plan (rbdw03:try-placement (car entry) near nil))
              (setq placed (subst (list (car entry) plan (rbdw03:group-reservations (car entry) (car plan)))
                                  entry placed))))))))
  (foreach entry placed
    (setq group (car entry) dir (car group) plan (cadr entry) routes (cadr plan))
    (if plan
      (foreach span (caddr group)
        (setq data (entget (caddr span)) pair (car routes) routes (cdr routes))
        (if (or (not (equal (car plan) (rbdw03:line-position span dir) 1e-6))
                (not (equal pair (mapcar '(lambda (point) (nth (- 1 dir) point))
                                          (rbdw03:witness-points data dir)) 1e-6)))
          (setq moves (cons (append (list (caddr span) dir (car plan)) pair) moves))))
      (setq skipped (cons group skipped))))
  (list moves (length skipped) skipped))

(defun rbdw03:shift-point (point dir delta)
  (if (= dir 0) (list (car point) (+ (cadr point) delta) (caddr point))
    (list (+ (car point) delta) (cadr point) (caddr point))))

(defun rbdw03:visibility (entities suppressed / entity data hide result)
  (foreach entity entities
    (setq data (entget entity '("RBDW03")) hide (not (null (member entity suppressed))))
    (if (not (eq hide (rbdw03:hidden-by-command-p data)))
      (setq result (cons (list entity hide) result))))
  result)

(defun rbdw03:apply (moves visibility / *error* move entity data prior lane dir delta code pair change stamp starts
    side apps acad backup)
  (defun *error* (message)
    (foreach data prior (entmod data) (entupd (cdr (assoc -1 data))))
    (princ (strcat "\n排版已撤回。原因：" message)) (princ))
  (if moves (regapp "RBDW-ANCHOR"))
  (foreach move moves
    (setq entity (car move) side (nth 5 move)
          data (entget entity (if side '("RBDW-ANCHOR" "ACAD") '("RBDW-ANCHOR"))) lane (cdr (assoc 10 data))
          dir (cadr move) delta (- (caddr move) (nth (- 1 dir) lane))
          stamp (assoc -3 data) apps (cdr stamp) backup apps)
    (if (not (assoc "RBDW-ANCHOR" apps))
      (setq backup (cons '("RBDW-ANCHOR") backup)
            apps (cons (list "RBDW-ANCHOR" (cons 1011 (cdr (assoc 13 data)))) apps)))
    (if side
      (progn
        (setq acad (assoc "ACAD" apps))
        (if (not acad) (setq backup (cons '("ACAD") backup)))
        (setq apps (cons (append (cond (acad) ('("ACAD")))
                           (list '(1000 . "DSTYLE") '(1002 . "{") '(1070 . 77) (cons 1070 side) '(1002 . "}")))
                         (vl-remove acad apps)))))
    (setq data (vl-remove stamp data) prior (cons (append data (list (cons -3 backup))) prior)
          data (append data (list (cons -3 apps))))
    (foreach code '(10 11)
      (if (setq pair (assoc code data))
        (setq data (subst (cons code (rbdw03:shift-point (cdr pair) dir delta)) pair data))))
    (setq starts (list (nth 3 move) (nth 4 move)))
    (if (> (nth dir (cdr (assoc 13 data))) (nth dir (cdr (assoc 14 data))))
      (setq starts (reverse starts)))
    (foreach code '(13 14)
      (setq pair (assoc code data))
      (setq data (subst (cons code (rbdw:point-across (cdr pair) dir (car starts))) pair data)
            starts (cdr starts)))
    (if (not (entmod data)) (exit))
    (entupd entity))
  (if visibility (regapp "RBDW03"))
  (foreach change visibility
    (setq entity (car change) data (entget entity '("RBDW03"))
          pair (assoc -3 data)
          prior (cons (if pair data (append data '((-3 ("RBDW03"))))) prior)
          data (if pair (vl-remove pair data) data)
          pair (assoc 60 data)
          code (cons 60 (if (cadr change) 1 0))
          data (if pair (subst code pair data) (append data (list code))))
    (if (not (entmod (append data (list (list -3 (list "RBDW03"
                   (cons 1000 (if (cadr change) "HIDDEN" "VISIBLE"))))))))
      (exit))
    (entupd entity))
  T)

(defun rbdw03:layout-groups (groups suppressed outer upper sources bars / group dir span spans candidates
    origins neighbors tracks chain entry lengths ranges)
  (foreach group groups
    (if (setq spans (vl-remove-if '(lambda (span) (member (caddr span) suppressed)) (caddr group)))
      (progn
        (setq dir (car group) tracks (rbdw03:bar-tracks group sources bars)
              origins (mapcar '(lambda (bar) (nth 5 bar)) tracks)
              neighbors (rbdw03:neighbor-bars group (rbdw03:source (cadr group) sources) origins bars)
              spans (mapcar '(lambda (span)
                      (append span (list (rbdw03:rendered-label (entget (caddr span)))))) spans)
              candidates (if (and (cdr spans) (vl-every '(lambda (span) (nth 3 span)) spans)
                               (rbdw03:overlapping-labels-p
                                 (rbdw03:lane-marks spans dir (rbdw03:line-position (car spans) dir))))
                           (mapcar 'list spans) (list spans)))
        (foreach chain candidates
          (setq entry (list dir (cadr group) chain (nth 3 group)
                        (cond ((vl-some '(lambda (span) (member (caddr span) upper)) chain) 'TOP)
                              ((vl-some '(lambda (span) (member (caddr span) outer)) chain) dir))
                        origins neighbors tracks))
          (if origins (setq lengths (cons entry lengths)) (setq ranges (cons entry ranges)))))))
  (append (reverse lengths) (reverse ranges)))

(defun rbdw03:report-coverage (boxes groups shared / box group dir flags missing-x missing-y shared-count)
  (setq missing-x 0 missing-y 0 shared-count 0)
  (foreach box boxes
    (setq flags nil)
    (foreach group groups
      (if (equal box (cadr group) 1e-6)
        (progn
          (setq dir (car group) flags (cons dir flags))
          (if (vl-some '(lambda (span) (member (caddr span) shared)) (caddr group))
            (setq shared-count (1+ shared-count))))))
    (if (not (member 0 flags)) (setq missing-x (1+ missing-x)))
    (if (not (member 1 flags)) (setq missing-y (1+ missing-y))))
  (princ (strcat "\n04 尺寸复核。缺少可归组尺寸 X 向 " (itoa missing-x) " 块，Y 向 "
    (itoa missing-y) " 块。含共用尺寸 " (itoa shared-count) " 组。")))

(defun rbdw03:preview-layout (layout / move data dir a b spans group box)
  (redraw)
  (foreach move (car layout)
    (setq data (entget (car move)) dir (cadr move)
          spans (rbdw03:witness-points data dir)
          a (rbdw:point-across (car spans) dir (nth 3 move))
          b (rbdw:point-across (cadr spans) dir (nth 4 move)))
    (rbdw:preview-span a b (nth 2 move) dir 4))
  (foreach group (caddr layout)
    (setq box (cadr group))
    (rbdw:preview-box box 1)
    (princ (strcat "\n无空位：" (if (= (car group) 0) "横向" "纵向") "尺寸，范围左下 "
      (rtos (car box) 2 1) "," (rtos (cadr box) 2 1) "。")))
  (princ (strcat "\n04B 拟移动 " (itoa (length (car layout))) " 条，" (itoa (cadr layout))
    " 组附近未找到空位。青线为拟移位置，红框为原位保留的组。")))

(defun rbdw03:rearrange (ranges index mode / boxes sources unique duplicates groups zeros shared suppressed moving group span base
    margin region layout entity applied obstacles chains rest remaining totals offsets)
  (setq boxes (car ranges) sources (caddr ranges)
        zeros (rbdw03:zero-spans index)
        unique (rbdw03:unique-index index)
        duplicates (vl-remove-if '(lambda (entity) (member entity zeros)) (cadr unique))
        groups (rbdw03:identified-groups boxes (car unique) sources)
        totals (rbdw03:axis-totals groups (car unique))
        shared (rbdw03:shared-spans groups sources zeros)
        suppressed (append zeros duplicates (car shared) totals)
        offsets (rbdw03:scope-offset-totals sources (car unique) suppressed)
        suppressed (append offsets suppressed)
        moving suppressed)
  (foreach group groups
    (foreach span (caddr group)
      (if (not (member (caddr span) moving)) (setq moving (cons (caddr span) moving)))))
  (cond
    ((eq mode 'GROUPS)
      (redraw)
      (foreach entity suppressed (redraw entity 3))
      (princ (strcat "\n04A 已归组 " (itoa (length groups)) " 组，待隐藏零尺寸 "
        (itoa (length zeros)) " 条、共边重复 " (itoa (length (car shared))) " 条、同段重复 "
        (itoa (length duplicates)) " 条。")))
    (moving
      (setq base (apply 'max (mapcar '(lambda (entity)
                   (apply 'max (rbdw03:size (entget entity)))) moving))
            margin (* 0.18 base)
            region (rbdw03:pad (rbdw:bounds (apply 'append (mapcar '(lambda (box)
                     (list (list (car box) (cadr box)) (list (nth 2 box) (nth 3 box)))) boxes))) (* 12.0 base))
            obstacles (rbdw03:graphics region margin moving)
            chains (rbdw03:chain-layout groups sources suppressed obstacles))
      (foreach group groups
        (if (setq rest (vl-remove-if '(lambda (item) (member (caddr item) (nth 3 chains))) (caddr group)))
          (setq remaining (cons (cons (car group) (cons (cadr group) (cons rest (cdddr group)))) remaining))))
      (setq suppressed (append (cadr chains) suppressed)
            layout (rbdw03:layout
                     (rbdw03:layout-groups (reverse remaining) suppressed (cadr shared) (caddr shared) sources
                       (rbdw03:bars region))
                     (append (caddr chains) obstacles))
            layout (cons (append (car chains) (car layout)) (cdr layout)))
      (if (> (nth 4 chains) 0)
        (princ (strcat "\n连续布筋范围同侧标注 " (itoa (nth 4 chains)) " 组，省略可由尺寸链读出的偏距 "
          (itoa (length (cadr chains))) " 条。")))
      (if offsets
        (princ (strcat "\n已有分段覆盖的重复总尺寸 " (itoa (length offsets)) " 条。")))
      (cond
        ((eq mode 'PREVIEW) (rbdw03:preview-layout layout))
        ((rbdw03:apply (car layout) (rbdw03:visibility moving suppressed))
          (setq applied T)
          (princ (strcat "\n04 图面排版完成。移动 " (itoa (length (car layout))) " 条尺寸，"
          (itoa (cadr layout)) " 组附近未找到空位。省略零尺寸 " (itoa (length zeros))
          " 条，共用边重复尺寸 " (itoa (length (car shared))) " 条，同段重复尺寸 "
          (itoa (length duplicates)) " 条。")))))
    (T (princ "\n框内没有可按钢筋范围归组的定位尺寸。")))
  (rbdw03:report-coverage boxes groups (car shared))
  applied)

(defun rbdw03:run (mode / a b window ranges layer group-layer prior index plan success accepted hidden remaining
    created removed outside-old *rbdw03-finish-range*)
  (setq layer (tblsearch "LAYER" "RBDW-DIM"))
  (setq group-layer (tblsearch "LAYER" "RBDW-DIM-GROUP"))
  (cond
    ((<= (getvar "CVPORT") 1) (princ "\n请在模型空间运行 RBDW04。"))
    ((and (null mode) layer (/= 0 (logand 4 (cdr (assoc 70 layer))))) (princ "\n请先解锁 RBDW-DIM 图层。"))
    ((and (null mode) group-layer (or (/= 0 (logand 5 (cdr (assoc 70 group-layer))))
                                     (< (cdr (assoc 62 group-layer)) 0)))
      (princ "\n请先打开、解冻并解锁 RBDW-DIM-GROUP 图层。"))
    ((and (setq a (getpoint "\n框选要排版的钢筋范围，第一个角点："))
          (setq b (getcorner a "\n对角点：")))
      (setq window (rbdw:bounds (list a b)) ranges (rbdw:ranges window nil))
      (if (car ranges)
        (progn
          (setq prior (if (and (null mode) (rbdw:rounding-current-p *rbdw04-last-change*)) *rbdw04-last-change*)
                *rbdw03-finish-range* T index (rbdw02:dimension-index window))
          (if (not (eq mode 'GROUPS))
            (setq plan (rbdw03:outline-plan ranges index window)))
          (if (and plan (nth 3 plan))
            (cond
              ((eq mode 'PREVIEW) (setq accepted (nth 3 plan) hidden (nth 2 plan)))
              ((setq success (rbdw03:outline-apply plan))
                (setq accepted (nth 3 plan) hidden (nth 2 plan) created (car success) removed (cadr success))
                (princ (strcat "\n04 整组分段标注完成 " (itoa (nth 5 plan))
                  " 组。按齐边优先选同侧，输出分段尺寸。")))))
          (setq remaining (vl-remove-if '(lambda (box) (member box accepted)) (car ranges)))
          (if remaining
            (rbdw03:rearrange (list remaining (cadr ranges)
                (vl-remove-if '(lambda (source) (member (car source) accepted)) (caddr ranges)))
              (rbdw03:outline-index index hidden) mode))
          (if (and accepted (eq mode 'PREVIEW))
            (progn
              (if (not remaining) (redraw))
              (rbdw03:outline-preview plan)))
          (if prior
            (progn
              (setq outside-old (vl-remove-if '(lambda (entity) (assoc entity
                    (mapcar '(lambda (data) (cons (cdr (assoc -1 data)) T)) (nth 2 prior)))) removed))
              (setq *rbdw04-last-change* (list (car prior) (cadr prior)
                (vl-remove nil (append (mapcar 'entget created)
                  (mapcar '(lambda (data) (entget (cdr (assoc -1 data)))) (nth 2 prior))))
                (append outside-old (nth 3 prior)))))))
        (princ "\n框内没有完整的钢筋范围。"))))
  (princ))

(defun c:RBDW04A () (rbdw03:run 'GROUPS))

(defun c:RBDW04B () (rbdw03:run 'PREVIEW))

(defun c:RBDW04 () (rbdw03:run nil))

(defun rbdwrec:within (window points)
  (and points (vl-every '(lambda (p) (and p (rbdw:inside window (trans p 0 1)))) points)))

(defun rbdwrec:objects (window / set index data layer box frames pieces)
  (setq set (ssget "_X" '((8 . "RB09-?-?-DRAW,RB09-?-?-RANGE") (410 . "Model"))) index 0)
  (repeat (if set (sslength set) 0)
    (setq data (entget (ssname set (float index)) '("RB09" "RBWF")) index (1+ index)
          layer (strcase (cdr (assoc 8 data))))
    (cond
      ((wcmatch layer "RB09-[XY]-[BT]-RANGE")
        (if (and (= "LWPOLYLINE" (cdr (assoc 0 data))) (setq box (rbdw:rect data)))
          (setq frames (cons (list layer box) frames))))
      ((and (wcmatch layer "RB09-[XY]-[BT]-DRAW")
            (equal '(1000 . "STEP09-1") (cadr (assoc "RB09" (cdr (assoc -3 data)))))
            (not (equal 1 (cdr (assoc 60 data))))
            (rbdw02:owner data)
            (rbdwrec:within window (rbdw04:points data)))
        (setq pieces (cons data pieces)))))
  (list frames pieces))

(defun rbdwrec:spec (text / at prefix spacing symbol i)
  (if (setq at (vl-string-search "@" text))
    (progn
      (setq spacing (vl-string-trim " " (substr text (+ at 2)))
            prefix (vl-string-right-trim " " (substr text 1 at)))
      (if (setq symbol (vl-string-search "%%132" prefix))
        (setq prefix (substr prefix (+ symbol 6))))
      (setq i (strlen prefix))
      (while (and (> i 0) (wcmatch (substr prefix i 1) "#")) (setq i (1- i)))
      (setq prefix (atoi (substr prefix (1+ i))))
      (if (and (< 0 prefix 32768) (not (wcmatch spacing "*[~0-9.]*"))
               (setq spacing (distof spacing 2)) (> spacing 0.0))
        (list prefix spacing)))))

(defun rbdwrec:scope-box (scope bar-box dir pieces / a b scope-box low high cross center)
  (setq a (cdr (assoc 10 scope)) b (cdr (assoc 11 scope)) cross (- 1 dir)
        scope-box (rbdw:bounds (list a b)) low (nth cross scope-box) high (nth (+ cross 2) scope-box)
        center (nth cross bar-box))
  (if (and (equal (nth dir a) (nth dir b) 1e-6) (equal (caddr a) (caddr b) 1e-6)
           (equal (caddr a) 0.0 1e-6)
           (<= (- (nth dir bar-box) 1e-6) (nth dir a) (+ (nth (+ dir 2) bar-box) 1e-6))
           (< low center high)
           (vl-some '(lambda (data / p)
             (and (= "CIRCLE" (cdr (assoc 0 data))) (equal 2 (cdr (assoc 62 data)))
                  (setq p (cdr (assoc 10 data))) (equal (nth dir p) (nth dir a) 1e-6)
                  (equal (nth cross p) center 1e-6))) pieces))
    (rbdw04:interval bar-box cross (list low high))))

(defun rbdwrec:match (box dir layer owner scope pieces / drawing mark green ends tips)
  (if (setq drawing (rbdw04:drawing (list nil box dir nil layer owner) pieces))
    (progn
      (setq mark (list (strcat (substr layer 1 8) "-DRAW") owner box dir (nth dir box) (nth (+ dir 2) box))
            green (vl-remove-if-not '(lambda (data) (equal 3 (cdr (assoc 62 data)))) drawing)
            ends (list (cdr (assoc 10 scope)) (cdr (assoc 11 scope)))
            tips (vl-remove-if-not '(lambda (data) (and (equal 2 (cdr (assoc 62 data)))
                (= "SOLID" (cdr (assoc 0 data))) (rbdw04:scope-arrow-p data scope (- 1 dir)))) drawing))
      (if (and (vl-every '(lambda (p) (vl-some '(lambda (data) (equal p (cdr (assoc 10 data)) 1e-6)) tips)) ends)
               (rbdw02:green-for-mark mark green)
               (vl-some '(lambda (data) (and (= "TEXT" (cdr (assoc 0 data)))
                 (equal 7 (cdr (assoc 62 data))) (rbdw02:legacy-length-p data (list mark)))) drawing))
        (vl-some '(lambda (data)
          (if (and (= "TEXT" (cdr (assoc 0 data))) (wcmatch (cdr (assoc 1 data)) "*@*"))
            (rbdwrec:spec (cdr (assoc 1 data))))) drawing)))))

(defun rbdwrec:plan (window / objects frames pieces bar layer dir owner bar-box matching scope box spec options found waiting unresolved)
  (setq objects (rbdwrec:objects window) frames (car objects) pieces (cadr objects))
  (foreach bar pieces
    (if (and (rbdw04:thick-p bar) (rbdw:flat-polyline bar))
      (progn
        (setq layer (rbdw:range-layer (cdr (assoc 8 bar))) dir (if (= "X" (substr layer 6 1)) 0 1)
              bar-box (rbdw:bounds (rbdw:vertices bar)) owner (rbdw02:owner bar))
        (if (and (> (- (nth (+ dir 2) bar-box) (nth dir bar-box)) 1e-6)
                 (equal (nth (- 1 dir) bar-box) (nth (- 3 dir) bar-box) 1e-6)
                 (not (vl-some '(lambda (f)
                   (and (= layer (car f)) (vl-every '(lambda (p) (rbdw04:contains-p (cadr f) p))
                     (rbdw:vertices bar)))) frames)))
          (progn
            (setq matching (vl-remove-if-not '(lambda (data)
              (and (= (cdr (assoc 8 data)) (cdr (assoc 8 bar))) (equal owner (rbdw02:owner data)))) pieces)
                  options nil waiting (cons (cdr (assoc -1 bar)) waiting))
            (foreach scope matching
              (if (and (= "LINE" (cdr (assoc 0 scope))) (equal 2 (cdr (assoc 62 scope)))
                       (setq box (rbdwrec:scope-box scope bar-box dir matching))
                       (rbdwrec:within window (list (list (car box) (cadr box)) (cddr box)
                         (list (car box) (nth 3 box)) (list (nth 2 box) (cadr box))))
                       (not (vl-some '(lambda (f) (and (= layer (car f)) (rbdw04:overlap-p box (cadr f)))) frames))
                       (setq spec (rbdwrec:match box dir layer owner scope matching)))
                (setq options (cons (list layer box dir owner spec (cdr (assoc -1 bar))) options))))
            (if (= 1 (length options)) (setq found (cons (car options) found))))))))
  (setq found (vl-remove-if '(lambda (entry)
    (vl-some '(lambda (other) (and (not (eq entry other)) (= (car entry) (car other))
      (rbdw04:overlap-p (cadr entry) (cadr other)))) found)) found))
  (setq unresolved (vl-remove-if '(lambda (id) (vl-some '(lambda (entry) (eq id (nth 5 entry))) found)) waiting))
  (list found (length unresolved) unresolved))

(defun rbdwrec:source-layer (owner / dict entry text settings)
  (if (and (setq dict (dictsearch (namedobjdict) "RBWF_SETTINGS_V1"))
           (setq entry (dictsearch (cdr (assoc -1 dict)) owner))
           (setq text (apply 'strcat (mapcar 'cdr (vl-remove-if-not '(lambda (p) (= (car p) 1)) entry))))
           (setq settings (vl-catch-all-apply 'read (list text)))
           (not (vl-catch-all-error-p settings)) (listp settings))
    (cdr (assoc 'text-layer settings))))

(defun rbdwrec:dxf (entry / layer box dir owner spec)
  (setq layer (car entry) box (cadr entry) dir (nth 2 entry) owner (nth 3 entry) spec (nth 4 entry))
  (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 layer)
    '(100 . "AcDbPolyline") '(90 . 4) '(70 . 1)
    (list 10 (car box) (cadr box)) (list 10 (nth 2 box) (cadr box))
    (list 10 (nth 2 box) (nth 3 box)) (list 10 (car box) (nth 3 box))
    (list -3 (list "RB09" '(1000 . "STEP09-1") '(1000 . "RECT-1") (cons 1070 (car spec))
      (cons 1040 (cadr spec)) (if (= dir 0) '(1013 1.0 0.0 0.0) '(1013 0.0 1.0 0.0))
      (cons 1000 (cond ((rbdwrec:source-layer owner)) (""))))
      (list "RBWF" '(1000 . "STEP-WORKFLOW-1") (cons 1000 owner) '(1000 . "09")))))

(defun rbdwrec:write (entries / group result entry layer made)
  (setq group (= 0 (logand 8 (getvar "UNDOCTL"))))
  (if group (command "_.UNDO" "_Begin"))
  (setq result (vl-catch-all-apply '(lambda ()
    (foreach entry entries
      (setq layer (car entry))
      (if (not (tblsearch "LAYER" layer))
        (if (not (entmake (list '(0 . "LAYER") (cons 2 layer) '(70 . 0)
                 (cons 62 (if (= (nth 2 entry) 0) -1 -3)) '(6 . "Continuous")))) (exit)))
      (if (entmake (rbdwrec:dxf entry)) (setq made (cons (entlast) made)) (exit)))
    T) nil))
  (if (vl-catch-all-error-p result) (foreach entry made (entdel entry)))
  (if group (command "_.UNDO" "_End"))
  (not (vl-catch-all-error-p result)))

(defun c:RBDWRECOVER (/ a b plan boxes entry layer id point)
  (cond
    ((<= (getvar "CVPORT") 1) (princ "\n请在模型空间运行 RBDWRECOVER。"))
    ((and (setq a (getpoint "\n框选完整的 RBZD 筋线、规格和箭头，第一个角点："))
          (setq b (getcorner a "\n对角点：")))
      (setq plan (rbdwrec:plan (rbdw:bounds (list a b))) boxes (car plan))
      (redraw)
      (foreach entry boxes (rbdw:preview-box (cadr entry) 4))
      (foreach id (caddr plan)
        (redraw id 3)
        (setq point (car (rbdw:vertices (entget id))))
        (princ (strcat "\n待核筋端 " (rtos (car point) 2 1) "," (rtos (cadr point) 2 1) "。")))
      (princ (strcat "\n可补回 " (itoa (length boxes)) " 个隐藏范围，另有 "
        (itoa (cadr plan)) " 处缺框待核。青框是可补范围，待核筋线已高亮。"))
      (if boxes
        (progn
          (initget "Apply")
          (if (= "Apply" (getkword "\n补回青框 [应用(Apply)] <保留原图>："))
            (cond
              ((vl-some '(lambda (entry) (and (setq layer (tblsearch "LAYER" (car entry)))
                (/= 0 (logand 4 (cdr (assoc 70 layer)))))) boxes)
                (princ "\n范围图层已锁定，请解锁后再补。"))
              ((rbdwrec:write boxes)
                (princ (strcat "\n已补回 " (itoa (length boxes)) " 个范围，可继续运行 RBDW01A 或 RBDW01。")))
              (T (princ "\n写入未完成，已撤回本次新增范围。"))))))))
  (princ))

(defun rbdwcp:preview-clear (/ items index)
  (setq items (ssget "_X" '((0 . "LWPOLYLINE") (8 . "RBDW-PREVIEW")
                           (410 . "Model") (-3 ("RBDW-PREVIEW")))) index 0)
  (repeat (if items (sslength items) 0)
    (entdel (ssname items index))
    (setq index (1+ index)))
  (redraw))

(defun c:RBDWPREVIEWCLEAR ()
  (rbdwcp:preview-clear)
  (princ "\n已清除本图的 RBDW 预览框。")
  (princ))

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

(defun rbdwcp:show-length (states kept)
  (rbdwcp:show-result states nil)
  (princ (strcat "\n本步保留 " (itoa kept) " 项。")))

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
           (or (rbdw04:thick-p data)
               (and (= "TEXT" (cdr (assoc 0 data))) (wcmatch (cdr (assoc 1 data)) "*@*")))
           (setq key (rbdwb:key data) group (assoc key groups) points (rbdw04:points data))
           (vl-some '(lambda (source)
             (vl-every '(lambda (point) (rbdw04:contains-p (car source) point)) points)) (cdr group)))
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
          (and (not (eq source other)) (rbdw04:overlap-p (car source) (car other)))) candidates)
      (setq boxes (cons (car source) boxes))))
  boxes)

(defun rbdwb:show (group unknown ambiguous / source)
  (rbdwcp:preview-clear)
  (foreach source (cdr group)
    (rbdwcp:preview-box (car source) (if (member (car source) ambiguous) 6 4)))
  (foreach source unknown (rbdwcp:preview-box (rbdw04:check-box (car source)) 6))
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

(defun rbdwb:current-p (window direction key handles / read group current)
  (setq read (rbdwb:groups window direction) group (assoc key (car read))
        current (rbdwb:handles group))
  (and group (= (length current) (length handles))
       (vl-every '(lambda (handle) (member handle current)) handles)
       (null (rbdwb:ambiguous group (cadr read)))))

(defun rbdwb:review-marks (window pending handles / marks)
  (setq marks (rbdw04:review-marks window pending))
  (list (car marks)
    (vl-remove-if-not '(lambda (entity / mark)
      (setq mark (assoc "RBDW04" (cdr (assoc -3 (entget entity '("RBDW04"))))))
      (member (cdr (assoc 1005 (cdr mark))) handles)) (cadr marks))))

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

(defun rbdwlp:width-p (component dir / direction)
  (setq direction (rbdw02:bar-direction (nth 4 (car component))))
  (and (numberp direction) (/= direction dir)))

(defun rbdwlp:scope-span-p (row / span dir)
  (setq span (caddr row) dir (cadr row))
  (vl-some '(lambda (item / box)
    (setq box (cadr item))
    (<= (- (nth dir box) 1e-6) (car span) (cadr span) (+ (nth (+ dir 2) box) 1e-6))) (cdddr row)))

(defun rbdwlp:order-repeats (component dir rows / box side edge width)
  (setq box (rbdw03:outline-box component) side (car (rbdw03:outline-sides component dir box))
        edge (nth (+ (- 1 dir) (* side 2)) box) width (rbdwlp:width-p component dir))
  (vl-sort rows
    '(lambda (a b / first second a-width b-width)
      (setq first (abs (- edge (rbdw03:line-position (caddr a) dir)))
            second (abs (- edge (rbdw03:line-position (caddr b) dir)))
            a-width (and width (rbdwlp:scope-span-p a)) b-width (and width (rbdwlp:scope-span-p b)))
      (cond ((not (eq a-width b-width)) a-width)
            ((rbdwlp:near-p first second)
              (< (cdr (assoc 5 (entget (car a)))) (cdr (assoc 5 (entget (car b))))))
            (T (< first second))))))

(defun rbdwlp:visible-repeats (component dir rows)
  (rbdwlp:repeat-rows (rbdwlp:order-repeats component dir
    (vl-remove-if-not '(lambda (row) (rbdw03:visible-p (entget (car row)))) rows))))

(defun rbdwlp:scope-side (dir rows / row cross lane anchor sides)
  (setq cross (- 1 dir))
  (foreach row rows
    (setq lane (rbdw03:line-position (caddr row) dir)
          anchor (nth cross (car (rbdw:original-anchors (entget (car row) '("RBDW-ANCHOR"))))))
    (if (not (equal lane anchor 1e-6))
      (setq sides (cons (if (< lane anchor) 0 1) sides))))
  (if (and sides (vl-every '(lambda (side) (= side (car sides))) sides)) (car sides)))

(defun rbdwlp:group-span (data dir / points)
  (setq points (mapcar '(lambda (point) (nth dir point)) (rbdw:original-anchors data)))
  (list (apply 'min points) (apply 'max points)))

(defun rbdwlp:local-cover-p (span spans)
  (rbdwlp:covers-p (car span) (cadr span) (vl-remove-if-not '(lambda (part)
    (<= (- (car span) 1e-6) (car part) (cadr part) (+ (cadr span) 1e-6))) spans)))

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

(defun rbdwlp:scope-fallback (component dir rows existing / outline side cross ordered repeats original spans
    entry data span box lane keep hide restore row)
  (setq outline (rbdw03:outline-box component) side (rbdwlp:scope-side dir rows) cross (- 1 dir)
        ordered (rbdwlp:order-repeats component dir rows)
        repeats (rbdwlp:repeat-rows ordered)
        original (vl-remove-if '(lambda (row) (member row repeats)) ordered)
        spans (mapcar 'caddr original))
  (foreach entry existing
    (setq box (cadr entry) data (caddr entry))
    (if (and (equal (car entry) (nth 3 (car component)))
             (equal (cdr (assoc 50 data)) (if (= dir 0) 0.0 (/ pi 2.0)) 1e-6)
             (rbdw03:overlap outline box))
      (progn
        (setq span (rbdwlp:group-span data dir) lane (nth cross (cdr (assoc 10 data))))
        ;; Replace an opposite-side chain only when the selection contains it
        ;; and the original measurements can account for its entire span.
        (if (and (cdr component) (numberp side)
                 (if (= side 0) (> lane (+ (nth (+ cross 2) outline) 1e-6))
                   (< lane (- (nth cross outline) 1e-6)))
                 (vl-every '(lambda (range) (<= (car range) (+ (cadr range) 1e-6)))
                   (mapcar 'list (list (car outline) (cadr outline) (caddr box) (cadddr box))
                                 (list (car box) (cadr box) (caddr outline) (cadddr outline))))
                 (rbdw03:auto-dim-p (cdr (assoc -1 data)))
                 (rbdwlp:local-cover-p span spans))
          (setq hide (cons (cdr (assoc -1 data)) hide))
          (setq keep (cons span keep))))))
  (foreach row original
    (setq data (entget (car row) '("RBDW03")))
    ;; Only restore dimensions previously hidden by layout and left uncovered.
    (if (and (equal 1 (cdr (assoc 60 data))) (rbdw03:hidden-by-command-p data)
             (not (rbdwlp:local-cover-p (caddr row) keep)))
      (setq restore (cons (car row) restore))))
  (setq repeats (vl-remove-if-not '(lambda (row) (rbdw03:visible-p (entget (car row)))) repeats))
  (list restore (append hide (mapcar 'car repeats)) repeats))

(defun rbdwlp:place (chains existing / chain component dir rows info box width region size ids bounds
    placed reservations made hidden held layout dim row repeats retained reach fallback restore)
  (foreach chain chains
    (setq component (car chain) dir (cadr chain) rows (nth 2 chain) info (nth 3 chain)
          box (rbdw03:outline-box component) width (rbdwlp:width-p component dir)
          ids (mapcar 'car rows) layout nil)
    (if info
      (progn
        (setq size (apply 'max (rbdw03:size (list (cons 3 (cadr info)))))
              ;; Keep a scope chain within annotation distance of every range it represents.
              reach (if width (* 2.5 size))
              region (rbdw03:pad box (* 14.0 size))
              bounds (rbdw03:graphics region (* 0.16 size) (append ids hidden)))
        (foreach dim existing
          (if (and (setq row (rbdw03:rendered-label (caddr dim))) (rbdw03:overlap row region))
            (setq bounds (cons (list row T T) bounds))))
        (setq layout (rbdw03:outline-place-near component dir box info (append reservations bounds) reach
                         (if (and width (cdr component)) (rbdwlp:scope-side dir rows))))))
    (if layout
      (progn
        (setq hidden (append ids hidden) reservations (append (cadr layout) reservations)
              made (append (mapcar '(lambda (row) (rbdw03:outline-dxf row box (nth 3 (car component))))
                                  (car layout)) made)
              placed (cons chain placed)))
      (cond
        ((and width rows)
          (setq fallback (rbdwlp:scope-fallback component dir rows existing)
                restore (append (car fallback) restore)
                hidden (append (cadr fallback) hidden)
                repeats (append (caddr fallback) repeats))
          (if (not (rbdwlp:existing-p component dir existing)) (setq held (cons chain held))))
        ((and rows (rbdwlp:length-p component dir))
          (setq fallback (rbdwlp:length-fallback component dir rows existing)
                restore (append (car fallback) restore) hidden (append (cadr fallback) hidden)
                repeats (append (caddr fallback) repeats)))
        ((not (rbdwlp:existing-p component dir existing))
          (setq retained (rbdwlp:visible-repeats component dir rows)
                hidden (append (mapcar 'car retained) hidden) repeats (append retained repeats)
                held (cons chain held))))))
  (list made nil hidden placed held repeats restore))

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

(defun rbdwlp:history (result prior / created dims)
  (if prior
    (progn
      (setq created (mapcar 'entget (car result))
            dims (mapcar '(lambda (data) (entget (cdr (assoc -1 data)))) (nth 2 prior)))
      (setq *rbdw04-last-change* (list (car prior) (cadr prior) (append created dims) (nth 3 prior))))))

(defun rbdwlp:write (plan / base grouped prior result)
  (setq base (tblsearch "LAYER" "RBDW-DIM") grouped (tblsearch "LAYER" "RBDW-DIM-GROUP"))
  (cond
    ((or (and base (/= 0 (logand 4 (cdr (assoc 70 base)))))
         (and grouped (or (/= 0 (logand 5 (cdr (assoc 70 grouped)))) (< (cdr (assoc 62 grouped)) 0))))
     (princ "\n请打开、解冻并解锁排版所用的尺寸图层。") nil)
    (T
      (if (rbdw:rounding-current-p *rbdw04-last-change*) (setq prior *rbdw04-last-change*))
      (if (setq result (rbdw03:outline-apply plan)) (rbdwlp:history result prior))
      result)))

(defun c:RBDW04CLEAR ()
  (rbdwlp:preview-clear) (princ "\n已清除本图 04 预览。") (princ))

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

(defun rbdw051:bars (/ set i data p q axis width box result)
  (setq set (ssget "_X" '((0 . "LWPOLYLINE") (8 . "RB09-?-?-DRAW") (90 . 2) (410 . "Model"))) i 0)
  (repeat (if set (sslength set) 0)
    (setq data (entget (ssname set (float i)) '("RBWF")) i (1+ i) width (cdr (assoc 43 data)) axis nil)
    (if (and (member (cdr (assoc 62 data)) '(1 3)) width (> width 0.0)
             (rbdw03:visible-p data) (rbdw:flat-polyline data))
      (progn
        (setq p (rbdw:vertices data) q (cadr p) p (car p)
              axis (cond ((equal (cadr p) (cadr q) 1e-6) 0)
                         ((equal (car p) (car q) 1e-6) 1)))
        (if axis
          (progn
            (setq box (rbdw:bounds (list p q)))
            (setq result (cons (list (strcase (cdr (assoc 8 data))) (rbdw02:owner data) axis
                   (nth axis box) (nth (+ axis 2) box) (nth (- 1 axis) p)
                   (rbdw03:pad box (/ width 2.0))) result)))))))
  result)

(defun rbdw051:bar-sources (bars / source box data dir layer owner match out)
  (foreach source (caddr (rbdw:ranges nil nil))
    (setq box (car source) data (cadr source) dir (rbdw02:bar-direction data)
          owner (rbdw02:owner data) layer (strcase (cdr (assoc 8 data))))
    (if (and dir owner)
      (progn
        (setq match (vl-remove-if-not '(lambda (bar)
          (and (= dir (nth 2 bar)) (equal owner (cadr bar))
               (= (car bar) (strcat (substr layer 1 8) "-DRAW"))
               (equal (nth dir box) (nth 3 bar) 1e-6) (equal (nth (+ dir 2) box) (nth 4 bar) 1e-6)
               (< (nth (- 1 dir) box) (nth 5 bar) (nth (- 3 dir) box)))) bars))
        (if (= 1 (length match))
          (setq out (cons (list box (car match)
            (rbdw:ref-info (entget (cdr (assoc -1 data)) '("RBDW-REF")))) out))))))
  out)

(defun rbdw051:length-source (row sources / dir cross data stamp a b matches)
  (setq dir (cadr row) data (car row) stamp (assoc "RBDW-GROUP" (cdr (assoc -3 data)))
        cross (- 1 dir) a (nth cross (car (nth 4 row))) b (nth cross (cadr (nth 4 row))))
  (if (equal a b 1e-6)
    (progn
      (setq matches (vl-remove-if-not '(lambda (src / box bar ref)
        (setq box (car src) bar (cadr src) ref (if (caddr src) (nth dir (caddr src))))
        (and (= dir (nth 2 bar))
             (if stamp
               (and (equal (cdadr stamp) (rbdw:range-layer (car bar)))
                    (equal (caddr stamp) (cons 1000 (cadr bar)))
                    (<= (- (nth cross box) 1e-6) a (+ (nth (+ cross 2) box) 1e-6)))
               (equal a (nth (if (= dir 0) 1 2) box) 1e-6))
             (rbdwlp:span-p (cddr row) (nth 3 bar) (nth 4 bar) ref))) sources))
      (if (= 1 (length matches)) (car matches)))))

(defun rbdw051:length-units (targets sources / row source bucket groups unit part result)
  (foreach row targets
    (if (and (nth 5 row) (> (- (cadddr row) (caddr row)) 1e-6)
             (setq source (rbdw051:length-source row sources)))
      (progn
        (setq bucket (assoc source groups)
              groups (cons (cons source (cons row (cdr bucket))) (vl-remove bucket groups))))))
  (foreach bucket (reverse groups)
    (setq unit nil)
    (foreach part (vl-sort (cdr bucket) '(lambda (a b)
      (if (= (caddr a) (caddr b))
        (< (cdr (assoc 5 (car a))) (cdr (assoc 5 (car b)))) (< (caddr a) (caddr b)))))
      (if (and unit (not (equal (cadddr (car unit)) (caddr part) 1e-6)))
        (setq result (cons (cons (car bucket) (reverse unit)) result) unit nil))
      (setq unit (cons part unit)))
    (if unit (setq result (cons (cons (car bucket) (reverse unit)) result))))
  (reverse result))

(defun rbdw051:bar-data (row bar lane / data dir old stamp apps)
  (setq dir (cadr row) data (rbdw05:translated (car row) dir (- lane (rbdw05:lane row)))
        stamp (assoc -3 data) apps (cdr stamp))
  (foreach old '(13 14)
    (setq data (subst (cons old (rbdw:point-across (cdr (assoc old data)) dir (nth 5 bar))) (assoc old data) data)))
  (if (/= 0 (logand 128 (cdr (assoc 70 data))))
    (setq data (subst (cons 70 (- (cdr (assoc 70 data)) 128)) (assoc 70 data) data)))
  (if (not (assoc "RBDW-ANCHOR" apps))
    (setq data (append (vl-remove stamp data) (list (cons -3 (cons
      (list "RBDW-ANCHOR" (cons 1011 (car (nth 4 row)))) apps))))))
  data)

(defun rbdw051:witness-clear-p (row bar lane boxes / dir across width a b)
  (setq dir (cadr row) across (nth 5 bar) width (* 0.04 (car (rbdw03:size (car row))))
        a (min across lane) b (max across lane))
  (vl-every '(lambda (x)
    (not (rbdw05:overlaps-p (rbdw03:band (- 1 dir) a b x (max 1e-6 width)) boxes)))
    (list (caddr row) (cadddr row))))

(defun rbdw051:label-level (box dir / axis)
  (setq axis (- 1 dir))
  (/ (+ (nth axis box) (nth (+ axis 2) box)) 2.0))

(defun rbdw051:row-level-p (row lane level / height)
  (setq height (car (rbdw03:size (car row))))
  (and (equal lane (rbdw05:lane row) 1e-6)
       (equal level (rbdw051:label-level (nth 5 row) (cadr row)) (* 0.10 height))))

(defun rbdw051:same-row-p (unit / first)
  (setq first (car unit))
  (vl-every '(lambda (row) (rbdw051:row-level-p row (rbdw05:lane first)
        (rbdw051:label-level (nth 5 first) (cadr first)))) (cdr unit)))

(defun rbdw051:bar-label (data row obstacles alternatives level / alternative attempt draw label result height)
  (setq height (car (rbdw03:size data)))
  (foreach alternative alternatives
    (if (not result)
      (progn
        (setq attempt (if alternative (rbdw051:with-overrides data '(77)
                   (list '(1070 . 77) (cons 1070 alternative))) data))
        (if (setq draw (rbdw05:preview-dim attempt))
          (if (and (setq label (rbdw03:rendered-label (entget draw)))
                   (or (not level) (equal level (rbdw051:label-level label (cadr row)) (* 0.10 height)))
                   (not (rbdw05:overlaps-p (rbdw03:pad label (* 0.09 height)) obstacles)))
            (setq result (list attempt label draw))
            (entdel draw))))))
  result)

(defun rbdw051:check-bar (unit bar lane specs boxes conflicts align / row pass draw next data label level edits placed previews)
  (setq pass T)
  (foreach row unit
    (if pass
      (progn
        (setq next (- lane (rbdw05:lane row)) data (rbdw051:bar-data row bar lane))
        (if (and (>= (apply 'min (rbdw051:witness-lengths data (cadr row))) (- (rbdw051:min-witness data) 1e-6))
                 (not (rbdw05:overlaps-p (rbdw05:line-box row next) (append specs boxes)))
                 (rbdw051:witness-clear-p row bar lane conflicts)
                 (setq draw (rbdw051:bar-label data row
                   (append specs boxes (mapcar '(lambda (r) (nth 5 r)) placed))
                   (if (eq align 'FREE) '(nil 4 1) (list align)) level)))
          (progn
            (setq data (car draw) label (cadr draw) previews (cons (caddr draw) previews)
                  edits (cons (list (car row) data) edits)
                  placed (cons (list data (cadr row) (caddr row) (cadddr row) (nth 4 row) label) placed))
            (if (not (eq align 'FREE)) (setq level (rbdw051:label-level label (cadr row)))))
          (setq pass nil)))))
  (if pass (list edits placed) (progn (foreach draw previews (entdel draw)) nil)))

(defun rbdw051:bar-lanes (factors cross side size reach existing / factor sign lane lanes)
  (foreach factor factors
    (foreach sign (list side (- side))
      (setq lane (+ cross (* sign (max reach (* size factor)))))
      (if (not (vl-some '(lambda (n) (equal lane n 1e-6)) (append existing lanes)))
        (setq lanes (cons lane lanes)))))
  (reverse lanes))

(defun rbdw051:bar-inner-factors (factors / left right fraction result)
  (setq left (car factors))
  (foreach right (cdr factors)
    (foreach fraction '(0.25 0.50 0.75)
      (setq result (cons (+ left (* fraction (- right left))) result)))
    (setq left right))
  (reverse result))

(defun rbdw051:choose-bar-lane (unit bar lanes specs boxes conflicts / lane align result)
  (foreach lane lanes
    (foreach align '(nil 4 1)
      (if (not result) (setq result (rbdw051:check-bar unit bar lane specs boxes conflicts align)))))
  result)

(defun rbdw051:bar-position (unit bar specs boxes conflicts / size current cross side lanes near-lanes factors reach bar-box across lane result)
  (setq size (apply 'max (mapcar '(lambda (row) (car (rbdw03:size (car row)))) unit))
        current (rbdw05:lane (car unit)) cross (nth 5 bar)
        side (if (= 0 (cadr (car unit))) 1.0 -1.0)
        bar-box (nth 6 bar) across (- 1 (cadr (car unit)))
        factors '(0.80 1.15 1.55 2.05 2.55 3.15 3.80)
        reach (+ 1e-6 (apply 'max (mapcar '(lambda (row)
           (+ (rbdw051:min-witness (car row))
              (max (car (rbdw051:extension (car row)))
                   (/ (- (nth (+ across 2) bar-box) (nth across bar-box)) 2.0)))) unit))))
  (if (and (<= (abs (- current cross)) (* 2.0 size))
           (vl-every '(lambda (row) (equal current (rbdw05:lane row) 1e-6)) unit))
    (progn
      (setq lanes (list current))
      (if (not (equal current cross 1e-6))
        (setq side (if (< current cross) -1.0 1.0)))))
  (setq lanes (append lanes (rbdw051:bar-lanes factors cross side size reach lanes)))
  (setq result (rbdw051:choose-bar-lane unit bar lanes specs boxes conflicts))
  (if (not result)
    (progn
      (setq near-lanes (rbdw051:bar-lanes (rbdw051:bar-inner-factors factors) cross side size reach lanes)
            result (rbdw051:choose-bar-lane unit bar near-lanes specs boxes conflicts))
      ;; Keep the dimension line shared even when labels cannot use one baseline.
      (if (and (not result) (vl-every 'rbdw051:long-p unit))
        (foreach lane (append lanes near-lanes)
          (if (not result) (setq result (rbdw051:check-bar unit bar lane specs boxes conflicts 'FREE)))))))
  result)

(defun rbdw051:bar-wants-p (row bar specs others / size lane)
  (setq size (car (rbdw03:size (car row))) lane (rbdw05:lane row))
  (or (and (> (abs (- lane (nth 5 bar))) (* 1.75 size))
           (not (equal (nth (- 1 (cadr row)) (cdr (assoc 13 (car row)))) (nth 5 bar) 1e-6)))
      (< (apply 'min (rbdw051:witness-lengths (car row) (cadr row))) (- (rbdw051:min-witness (car row)) 1e-6))
      (rbdw05:overlaps-p (nth 5 row) (append specs others))
      (rbdw05:overlaps-p (rbdw05:line-box row 0.0) specs)))

(defun rbdw051:long-p (row)
  (> (- (cadddr row) (caddr row)) (+ 50.0 1e-6)))

(defun rbdw051:bar-plan (targets rows / bars sources outlines unit bar others occupied specs conflicts result edits assigned placed held row)
  (setq bars (rbdw051:bars) sources (rbdw051:bar-sources bars) outlines (mapcar '(lambda (bar) (nth 6 bar)) bars)
        specs (append (rbdw051:spec-gaps (rbdw05:specs)) outlines))
  (foreach unit (rbdw051:length-units targets sources)
    (setq bar (cadr (car unit)) unit (cdr unit) assigned (append unit assigned)
          others (vl-remove-if '(lambda (row) (or (member row unit) (assoc (car row) edits))) rows)
          occupied (vl-remove nil (mapcar '(lambda (row) (nth 5 row)) (append placed others))))
    (if (and (vl-some 'rbdw051:long-p unit)
             (or (not (rbdw051:same-row-p unit))
                 (vl-some '(lambda (row) (rbdw051:bar-wants-p row bar specs
                    (append occupied (mapcar '(lambda (r) (nth 5 r)) (vl-remove row unit))))) unit)))
      (progn
        (setq conflicts (vl-remove (nth 6 bar) outlines))
        (if (setq result (rbdw051:bar-position unit bar specs occupied conflicts))
          (setq edits (append (car result) edits) placed (append (cadr result) placed))
          (setq held (append unit held))))))
  (list edits held assigned placed outlines))

(defun rbdw051:in-window-p (row window / box center)
  (setq box (nth 5 row))
  (if box (setq center (list (/ (+ (car box) (caddr box)) 2.0) (/ (+ (cadr box) (cadddr box)) 2.0) 0.0)))
  (or (and center (rbdw:inside window (trans center 0 1)))
      (vl-every '(lambda (pt) (rbdw:inside window (trans pt 0 1))) (nth 4 row))))

(defun rbdw051:target-p (row / data layer)
  (setq data (car row) layer (tblsearch "LAYER" (cdr (assoc 8 data))))
  (and (= 0 (logand 4 (cdr (assoc 70 layer))))
       (member (cdr (assoc 1 data)) '(nil "" "<>"))))

(defun rbdw051:chains (rows / row key bucket buckets sorted previous run units)
  (foreach row rows
    (setq key (rbdw05:chain-key row) bucket (assoc key buckets)
          buckets (cons (cons key (cons row (cdr bucket))) (vl-remove bucket buckets))))
  (foreach bucket (reverse buckets)
    (setq run nil sorted (vl-sort (cdr bucket) '(lambda (a b)
      (if (= (caddr a) (caddr b))
        (< (cdr (assoc 5 (car a))) (cdr (assoc 5 (car b)))) (< (caddr a) (caddr b))))))
    (foreach row sorted
      (if (and run (not (equal (cadddr previous) (caddr row) 1e-6)))
        (setq units (cons (reverse run) units) run nil))
      (setq previous row run (cons row run)))
    (if run (setq units (cons (reverse run) units))))
  (reverse units))

(defun rbdw051:units (rows)
  (rbdw051:chains (vl-remove-if-not '(lambda (row)
    (and (nth 5 row) (rbdw051:long-p row) (= 0 (logand 128 (cdr (assoc 70 (car row))))))) rows)))

(defun rbdw051:close-numbers-p (row other / a b dir cross)
  (setq a (nth 5 row) b (nth 5 other) dir (cadr row) cross (- 1 dir))
  (and b
       (or (rbdw03:overlap a b)
           (and (= dir (cadr other))
                (< (max (nth cross a) (nth cross b)) (min (nth (+ cross 2) a) (nth (+ cross 2) b)))
                (< (max (- (nth dir a) (nth (+ dir 2) b)) (- (nth dir b) (nth (+ dir 2) a)))
                   (* 0.75 (min (car (rbdw03:size (car row))) (car (rbdw03:size (car other))))))))))

(defun rbdw051:spec-gaps (specs)
  (mapcar '(lambda (box) (rbdw03:pad box (* 0.20 (min (- (caddr box) (car box)) (- (cadddr box) (cadr box)))))) specs))

(defun rbdw051:clashes (unit specs others / row close out)
  (foreach row unit
    (setq close (vl-remove-if-not '(lambda (other) (rbdw051:close-numbers-p row other)) others))
    (if (or close (rbdw05:overlaps-p (nth 5 row) specs)) (setq out (cons (cons row close) out))))
  (reverse out))

(defun rbdw051:buffers (clashes / item row other out)
  (foreach item clashes
    (setq row (car item))
    (foreach other (cdr item)
      (setq out (cons (rbdw03:pad (nth 5 other) (* 0.75 (min (car (rbdw03:size (car row)))
                              (car (rbdw03:size (car other)))))) out))))
  out)

(defun rbdw051:with-overrides (data keys additions / stamp apps acad os pair at)
  (setq stamp (assoc -3 data) apps (cdr stamp) acad (assoc "ACAD" apps) os (cdr acad))
  (foreach pair keys
    (if (setq at (member (cons 1070 pair) os))
      (setq os (append (reverse (cdr (member (car at) (reverse os)))) (cddr at)))))
  (setq os (if os (reverse (cdr (reverse os))) '((1000 . "DSTYLE") (1002 . "{")))
        acad (cons "ACAD" (append os additions '((1002 . "}")))))
  (append (vl-remove stamp data) (list (cons -3 (cons acad
    (vl-remove-if '(lambda (app) (= (car app) "ACAD")) apps))))))

(defun rbdw051:within-span-p (row box)
  (and box (<= (- (caddr row) 1e-6) (nth (cadr row) box))
           (<= (nth (+ (cadr row) 2) box) (+ (cadddr row) 1e-6))))

(defun rbdw051:text-only (row specs boxes traces / source original point dir size offset along across obstacles guess data entity label result)
  (setq source (car row) original (assoc 11 source) point (cdr original) dir (cadr row)
        size (car (rbdw03:size source)) obstacles (append specs boxes traces))
  (if (and point (> size 0.0))
    (foreach offset '((0.5 0.0) (-0.5 0.0) (0.9 0.0) (-0.9 0.0)
                      (0.0 1.0) (0.0 -1.0) (0.5 1.0) (-0.5 1.0) (0.5 -1.0) (-0.5 -1.0)
                      (0.0 1.4) (0.0 -1.4) (0.0 1.8) (0.0 -1.8) (0.0 2.4) (0.0 -2.4))
      (if (and (not result)
               (setq along (* size (car offset)) across (* size (cadr offset))
                     guess (rbdw05:shift-box (rbdw05:shift-box (nth 5 row) dir across) (- 1 dir) along))
               (or (= along 0.0) (rbdw051:within-span-p row guess))
               (not (rbdw05:overlaps-p (rbdw03:pad guess (* 0.12 size)) obstacles)))
        (progn
          (setq data (subst (cons 11 (rbdw03:shift-point (rbdw03:shift-point point dir across) (- 1 dir) along)) original source)
                data (subst (cons 70 (logior 128 (cdr (assoc 70 source)))) (assoc 70 source) data)
                data (rbdw051:with-overrides data '(279) '((1070 . 279) (1070 . 2))))
          (if (setq entity (rbdw05:preview-dim data))
            (if (and (setq label (rbdw03:rendered-label (entget entity)))
                     (or (= along 0.0) (rbdw051:within-span-p row label))
                     (not (rbdw05:overlaps-p (rbdw03:pad label (* 0.12 size)) obstacles)))
              (setq result (list (list (list source data)) (list label)))
              (entdel entity)))))))
  result)

(defun rbdw051:plan-moves (targets rows bars / specs unit others clashes boxes obstacles traces result edits placed moved blocked clashes-count item row)
  (setq specs (append (rbdw051:spec-gaps (rbdw05:specs)) bars) clashes-count 0
        traces (mapcar '(lambda (entry) (rbdw05:line-box entry 0.0)) rows))
  (foreach unit (rbdw051:units targets)
    (setq others (vl-remove-if '(lambda (row) (or (member row unit) (member row moved))) rows))
    (if (setq clashes (rbdw051:clashes unit specs others))
      (progn
        (setq clashes-count (+ clashes-count (length clashes))
              boxes (append placed (vl-remove nil (mapcar '(lambda (row) (nth 5 row)) others))))
        (if (setq result (rbdw05:move-unit unit specs (append (rbdw051:buffers clashes) boxes)))
          (setq edits (append (car result) edits) placed (append (cadr result) placed) moved (append unit moved))
          (foreach item clashes
            (setq row (car item) boxes (append placed (vl-remove nil
              (mapcar '(lambda (other) (if (not (or (equal other row) (member other moved))) (nth 5 other))) rows))))
            (setq obstacles (append (rbdw051:buffers (list item)) boxes)
                  result (cond ((rbdw05:move-unit (list row) specs obstacles))
                               ((rbdw051:text-only row specs obstacles traces))))
            (if result
              (setq edits (append (car result) edits) placed (append (cadr result) placed) moved (cons row moved))
              (setq blocked (cons row blocked))))))))
  (list edits blocked clashes-count))

(defun rbdw051:extension (data / style style-data os scale gap on cap)
  (setq style (cdr (assoc 3 data)) style-data (tblsearch "DIMSTYLE" style)
        scale (rbdw03:outline-scale style) os (cdr (assoc "ACAD" (cdr (assoc -3 data))))
        gap (* scale (max 0.0 (cond ((rbdwlp:extension-override 42 os)) ((rbdw03:style-number style-data 42 (getvar "DIMEXO"))))))
        on (cond ((rbdwlp:extension-override 290 os)) ((rbdw03:style-number style-data 290 (getvar "DIMFXLON"))))
        cap (if (member on '(1 T))
                (* scale (cond ((rbdwlp:extension-override 49 os)) ((rbdw03:style-number style-data 49 (getvar "DIMFXL")))))))
  (list gap cap scale))

(defun rbdw051:min-witness (data)
  (* 0.25 (car (rbdw03:size data))))

(defun rbdw051:witness-offsets (data dir / lane across)
  (setq across (- 1 dir) lane (nth across (cdr (assoc 10 data))))
  (mapcar '(lambda (code) (- (nth across (cdr (assoc code data))) lane)) '(13 14)))

(defun rbdw051:witness-lengths (data dir / style)
  (setq style (rbdw051:extension data))
  (mapcar '(lambda (distance) (rbdw05:effective (abs distance) (car style) (cadr style)))
    (rbdw051:witness-offsets data dir)))

(defun rbdw051:witness-side (unit / offsets)
  (setq offsets (apply 'append (mapcar '(lambda (row) (rbdw051:witness-offsets (car row) (cadr row))) unit)))
  (cond ((> (apply 'min offsets) 0.0) 1) ((< (apply 'max offsets) 0.0) -1)))

(defun rbdw051:cap (data limit scale)
  (rbdw051:with-overrides data '(49 290)
    (list '(1070 . 49) (cons 1040 (/ limit scale)) '(1070 . 290) '(1070 . 1))))

(defun rbdw051:shorten (data dir / style reach limit)
  (setq style (rbdw051:extension data)
        reach (- (apply 'max (mapcar 'abs (rbdw051:witness-offsets data dir))) (car style))
        limit (max (* 3.75 (car (rbdw03:size data))) (* 0.80 reach)))
  (if (< limit (- (if (cadr style) (min reach (cadr style)) reach) 1e-6))
    (rbdw051:cap data limit (caddr style))))

(defun rbdw051:even-witnesses (rows / unit reaches shortest minimum row longer data result count protected)
  (setq count 0)
  (foreach unit (rbdw051:chains rows)
    (if (and (cdr unit) (rbdw051:witness-side unit))
      (progn
        (setq reaches (apply 'append (mapcar '(lambda (r) (rbdw051:witness-lengths (car r) (cadr r))) unit))
              shortest (apply 'min reaches)
              minimum (apply 'max (mapcar '(lambda (r) (rbdw051:min-witness (car r))) unit)))
        (if (and (>= shortest (- minimum 1e-6))
                 (or (> (- (apply 'max reaches) shortest) minimum)
                     (vl-some '(lambda (r)
                       (equal shortest (cadr (rbdw051:extension (car r))) 1e-6)) unit)))
          (foreach row unit
            (setq data (car row) protected (cons data protected)
                  longer (apply 'max (rbdw051:witness-lengths data (cadr row))))
            (if (> longer (+ shortest 1e-6))
              (setq result (cons (list data (rbdw051:cap data shortest (caddr (rbdw051:extension data)))) result)
                    count (1+ count))))))))
  (list result count protected))

(defun rbdw051:rail-labels (unit obstacles / side row preview draw label baseline edits placed drawings pass result)
  (foreach side '(1 4)
    (if (not result)
      (progn
        (setq pass T baseline nil edits nil placed nil drawings nil)
        (foreach row unit
          (if pass
            (if (setq draw (rbdw051:bar-label (car row) row
                 (append obstacles (mapcar '(lambda (r) (nth 5 r)) placed)) (list side) baseline))
              (setq label (cadr draw) baseline (rbdw051:label-level label (cadr row))
                    drawings (cons (caddr draw) drawings) edits (cons (list (car row) (car draw)) edits)
                    placed (cons (list (car draw) (cadr row) (caddr row) (cadddr row) (nth 4 row) label) placed))
              (setq pass nil))))
        (if pass (setq result (list edits placed)) (foreach preview drawings (entdel preview))))))
  result)

(defun rbdw051:group-labels (targets rows bars / specs eligible unit obstacles result edits placed)
  (setq specs (append (rbdw051:spec-gaps (rbdw05:specs)) bars)
        eligible (vl-remove-if-not '(lambda (row / data)
          (setq data (car row))
          (and (nth 5 row) (> (- (cadddr row) (caddr row)) 1e-6)
               (= 0 (logand 128 (cdr (assoc 70 data))))
               (assoc "RBDW-GROUP" (cdr (assoc -3 data))))) targets))
  (foreach unit (rbdw051:chains eligible)
    (if (and (cdr unit) (rbdw051:witness-side unit) (not (rbdw051:same-row-p unit)))
      (progn
        (setq obstacles (vl-remove nil (mapcar '(lambda (row) (nth 5 row)) (append placed
          (vl-remove-if '(lambda (row) (or (member row unit) (assoc (car row) edits))) rows)))))
        (if (setq result (rbdw051:rail-labels unit (append specs obstacles)))
          (setq edits (append (car result) edits) placed (append (cadr result) placed))))))
  (list edits placed))

(defun rbdw051:plan (rows window)
  (rbdw051:plan-selected rows
    (vl-remove-if-not '(lambda (row) (rbdw051:in-window-p row window)) rows)))

(defun rbdw051:plan-selected (rows selected / targets length-plan assigned remaining occupied grouped result moves edited entry source display short boxed all-edits aligned final edits blocked count)
  (setq targets (vl-remove-if-not 'rbdw051:target-p selected)
        length-plan (rbdw051:bar-plan targets rows) assigned (nth 2 length-plan)
        remaining (vl-remove-if '(lambda (row) (member row assigned)) targets)
        occupied (append (nth 3 length-plan) (vl-remove-if '(lambda (row) (assoc (car row) (car length-plan))) rows))
        grouped (rbdw051:group-labels remaining occupied (nth 4 length-plan))
        result (rbdw051:plan-moves (vl-remove-if '(lambda (row) (assoc (car row) (car grouped))) remaining)
          (append (cadr grouped) (vl-remove-if '(lambda (row) (assoc (car row) (car grouped))) occupied)) (nth 4 length-plan))
        moves (append (car length-plan) (car grouped) (car result)) blocked (append (cadr length-plan) (cadr result)) count 0)
  (if (car length-plan) (regapp "RBDW-ANCHOR"))
  (rbdw05:clear)
  (foreach entry targets
    (setq source (car entry) edited (assoc source moves) display (cond ((cadr edited)) (source)))
    (if (> (- (cadddr entry) (caddr entry)) 1e-6)
      (setq boxed (cons (cons display (cdr entry)) boxed)))
    (setq all-edits (cons (list entry display) all-edits)))
  (setq aligned (rbdw051:even-witnesses (reverse boxed)))
  (foreach edited all-edits
    (setq entry (car edited) source (car entry) display (cadr edited)
          final (cond ((cadr (assoc display (car aligned)))) (display)))
    (if (and (> (- (cadddr entry) (caddr entry)) 1e-6)
             (not (member display (nth 2 aligned)))
             (setq short (rbdw051:shorten display (cadr entry))))
      (setq final short count (1+ count)))
    (if (not (equal source final)) (setq edits (cons (list source final) edits))))
  (foreach edited edits (rbdw05:preview-dim (cadr edited)))
  (foreach entry blocked (rbdw05:mark (rbdw03:pad (nth 5 entry) (* 0.20 (car (rbdw03:size (car entry))))) 2))
  (princ (strcat "\n05.1 框内识别 " (itoa (length selected)) " 条，匹配实际筋线 " (itoa (length assigned))
      " 条，拟调整位置 " (itoa (length moves)) " 条，拟收短引出线 " (itoa count) " 条，同排收齐 " (itoa (cadr aligned))
      " 条，黄框保留位置 " (itoa (length blocked)) " 条。"))
  edits)

(defun rbdw051:run (/ *error* a b window edits answer)
  (defun *error* (message)
    (rbdw05:clear) (if message (princ (strcat "\n05.1 已结束。" message))) (princ))
  (cond
    ((<= (getvar "CVPORT") 1) (princ "\n请在模型空间运行 RBDW051。"))
    ((and (setq a (getpoint "\n框选需整理的尺寸及附加筋，第一个角点：")) (setq b (getcorner a "\n对角点：")))
     (if (rbdw05:preview-layer)
       (progn
         (rbdw05:clear)
         (setq window (rbdw:bounds (list a b)) edits (rbdw051:plan (rbdw05:read T) window))
         (if edits
           (progn
             (initget "Apply") (setq answer (getkword "\n应用青色预览 [应用(Apply)] <保留原图>："))
             (if (= answer "Apply")
               (progn
                 (rbdw05:clear)
                 (if (rbdw05:write edits)
                   (princ (strcat "\n已应用 " (itoa (length edits)) " 条尺寸的整理。"))
                   (princ "\n整理失败，已恢复原尺寸。")))))))
       (princ "\n请打开、解冻并解锁 RBDW05-PREVIEW 图层。"))))
  (princ))

(defun rbdw:run-references (sources axes / source mark result)
  (foreach source sources
    (if (setq mark (rbdw:reference-record (car source) axes))
      (setq result (cons (cons (cdr (assoc -1 (cadr source))) mark) result))))
  result)

(defun rbdw:run-layout-only (refs / binding entity data apps stamp saved info picked result)
  ;; An accepted extension is excluded from 03, but its existing dimensions
  ;; still belong to 04 when the picked datum agrees. Existing dimensions
  ;; retain their own style even when the current drawing style changes.
  (foreach binding refs
    (setq entity (car binding) data (entget entity '("RBDW04" "RBDW-REF"))
          apps (cdr (assoc -3 data)) stamp (cdadr (assoc "RBDW04" apps))
          saved (assoc "RBDW-REF" apps) picked (cdr binding))
    (if (and (equal 4 (cdr (assoc 62 data)))
             (member stamp '("ROUNDED-1" "ROUNDED-2" "ROUNDED-3" "ROUNDED-4"))
             (setq info (rbdw:ref-info data)) (not (nth 3 info))
             (equal (cddddr saved) (cddddr picked) 1e-6))
      (setq result (cons entity result))))
  result)

(defun rbdw:run-cleanup (read package source-ids / record box marks sources coverage totals entity entities)
  (foreach record (cadr read)
    (setq box (nth 1 record))
    (if (member (car record) (cadr package))
      (setq marks (cons (list (strcat (substr (nth 4 record) 1 8) "-DRAW")
                              (nth 5 record) box (nth 2 record)
                              (nth (nth 2 record) box) (nth (+ (nth 2 record) 2) box)) marks))
      (setq sources (cons (list box (nth 6 record)) sources))))
  (setq coverage (rbdw02:coverage sources (rbdw02:dimension-index nil))
        totals (vl-remove-if '(lambda (entity)
          (vl-some '(lambda (claim)
            (and (member entity (cdr claim)) (not (member (car claim) source-ids)))) (nth 3 read))) (car coverage))
        marks (append marks (cadr coverage))
        entities (append totals (rbdw02:legacy-lengths marks) (rbdw02:legacy-green marks)))
  (foreach entity (cadr package) (setq entities (vl-remove entity entities)))
  entities)

(defun rbdw:run-context (/ direction a b window group axis-plan)
  (cond
    ((<= (getvar "CVPORT") 1) (princ "\n请在模型空间运行 RBDW。") nil)
    (T
      (rbdwcp:preview-clear)
      (initget 1 "X Y")
      (setq direction (if (= (getkword "\n选择钢筋方向 [X/Y]：") "X") 0 1))
      (if (and (setq a (getpoint "\n框选钢筋和定位用的轴线，第一个角点："))
               (setq b (getcorner a "\n对角点："))
               (setq window (rbdw:bounds (list a b))
                     group (rbdwb:selection (rbdwb:groups window direction)))
               (setq axis-plan (rbdw:pick-plan (mapcar 'car (cdr group)) window nil)))
        (list window direction group (nth 4 axis-plan))))))

(defun rbdw:run-preview (plan pending / state old box)
  (rbdwcp:preview-clear)
  (foreach state (car plan)
    (setq old (nth 1 (car state)))
    (if (and (nth 8 (car state)) (not (equal (list old) (cadr state) 1e-6)))
      (progn
        (rbdwcp:preview-box old 6)
        (foreach box (cadr state) (rbdwcp:preview-box box 4)))))
  (foreach state pending (rbdwcp:preview-box (rbdw04:check-box (nth 1 state)) 6)))

(defun rbdw:run-locked-p (data / name)
  (setq name (cdr (assoc 8 data)))
  (and (or (/= name "RBDW-DIM") (tblsearch "LAYER" name)) (rbdw04:locked-p data)))

(defun rbdw:run-write (geometry originals)
  (regapp "RBDW-REF")
  (if (or (not (vl-some '(lambda (data) (= (cdr (assoc 8 data)) "RBDW-DIM")) geometry))
          (tblsearch "LAYER" "RBDW-DIM")
          (entmake '((0 . "LAYER") (100 . "AcDbSymbolTableRecord") (100 . "AcDbLayerTableRecord")
                     (2 . "RBDW-DIM") (70 . 0) (62 . 3) (6 . "Continuous"))))
    (rbdw04:write geometry originals)))

(defun rbdw:run-remember (data / entity)
  (setq entity (cdr (assoc -1 data)))
  (if (not (or (member entity run-made) (assoc entity run-before)))
    (setq run-before (cons (cons entity data) run-before))))

(defun rbdw:run-layout (sources all / selected index claims existing components plan result dims row keys owners)
  (setq selected (mapcar 'rbdwlp:source sources)
        all (mapcar 'rbdwlp:source all)
        index (rbdw02:dimension-index nil))
  ;; Fresh dimensions were written for this batch. Coincident ranges from an
  ;; unselected batch cannot claim them. Keep the stricter check for older dimensions.
  (foreach row (rbdwlp:claims all index)
    (setq owners (vl-remove-if-not '(lambda (owner) (member owner selected)) (cdddr row)))
    (if (and owners (or (equal owners (cdddr row)) (member (car row) run-made)))
      (setq claims (cons (append (list (car row) (cadr row) (caddr row)) owners) claims))))
  (setq claims (reverse claims)
        existing (rbdw03:outline-existing)
        components (rbdwlp:components sources)
        plan (car (rbdwlp:trim-layout (rbdwlp:place (rbdwlp:chains components (list sources claims existing)) existing))))
  (foreach row (append (nth 2 plan) (nth 6 plan)) (rbdw:run-remember (entget row '("*"))))
  (if (or (car plan) (nth 2 plan) (nth 6 plan))
    (progn
      (if (not (setq result (rbdwlp:write plan))) (exit))
      (setq run-made (append (car result) run-made))
      (princ (strcat "\n04 已写入 " (itoa (length (car result))) " 条排版尺寸，省去 " (itoa (length (nth 2 plan)))
                     " 条旧尺寸，恢复原尺寸 " (itoa (length (nth 6 plan))) " 条。"))))
  (setq keys (mapcar '(lambda (component)
    (list (nth 3 (car component)) (rbdw03:outline-box component))) components))
  (foreach row existing
    (if (vl-some '(lambda (key) (equal key (list (car row) (cadr row)) 1e-6)) keys)
      (setq dims (cons (cdr (assoc -1 (caddr row))) dims))))
  (append (car result) dims (mapcar 'car claims)
    (vl-remove-if-not '(lambda (entity) (= "RBDW-DIM" (cdr (assoc 8 (entget entity))))) run-made)))

(defun rbdw:run-sheet-write (edits / entry)
  (rbdw05:clear)
  (foreach entry edits (rbdw:run-remember (car entry)))
  (if (and edits (not (rbdw05:write edits))) (exit)))

(defun rbdw:run-selected (rows ids)
  (vl-remove-if-not '(lambda (row) (member (cdr (assoc -1 (car row))) ids)) rows))

(defun rbdw:run-pipeline (geometry originals source-ids / result all sources ids rows *rbdw04-last-change*)
  (if (or geometry originals)
    (progn
      (if (not (setq result (rbdw:run-write geometry originals))) (exit))
      (setq run-made (car result) run-erased (cadr result))))
  (setq all (caddr (rbdw:ranges nil nil)) ids (append run-made source-ids)
        sources (vl-remove-if-not '(lambda (source)
          (member (cdr (assoc -1 (cadr source))) ids)) all))
  (if (and sources (setq ids (rbdw:run-layout sources all)))
    (progn
      (if (not (rbdw05:preview-layer)) (exit))
      (rbdw05:clear)
      (setq rows (rbdw05:read T))
      (rbdw:run-sheet-write (rbdw051:plan-selected rows (rbdw:run-selected rows ids)))
      (rbdw:run-sheet-write (rbdw052:plan-selected (rbdw:run-selected (rbdw05:read T) ids)))))
  T)

(defun rbdw:run-begin ()
  (if (= 1 (logand 9 (getvar "UNDOCTL")))
    (progn
      (command-s "_.UNDO" "_Begin")
      (/= 0 (logand 8 (getvar "UNDOCTL"))))))

(defun rbdw:run-original-dimension (before after / stamp apps app)
  (setq stamp (assoc -3 before) apps (cdr stamp) before (vl-remove stamp before))
  (foreach app (cdr (assoc -3 after))
    (if (not (assoc (car app) apps)) (setq apps (cons (list (car app)) apps))))
  (if (and (not (assoc 60 before)) (assoc 60 after))
    (setq before (append before '((60 . 0)))))
  (append before (if apps (list (cons -3 apps)))))

(defun rbdw:run-restore (made erased edits / reverse-edits)
  (setq reverse-edits (mapcar '(lambda (entry)
    (list (cadr entry) (rbdw:run-original-dimension (car entry) (cadr entry)))) edits))
  (cond
    ((and edits (not (rbdw05:write reverse-edits))) nil)
    ((or (not (or made erased)) (rbdw04:restore made erased)) T)
    (T (if edits (rbdw05:write (mapcar '(lambda (entry)
      (list (entget (cdr (assoc -1 (car entry))) '("*")) (cadr entry))) edits))) nil)))

(defun rbdw:run-apply (geometry originals source-ids / opened result run-made run-erased run-before modified row data made)
  (setq opened (rbdw:run-begin)
        result (vl-catch-all-apply 'rbdw:run-pipeline (list geometry originals source-ids)))
  (rbdw05:clear)
  (foreach row run-before
    (if (and (setq data (entget (car row) '("*"))) (not (equal (cdr row) data)))
      (setq modified (cons (list (cdr row) data) modified))))
  (setq made (mapcar 'entget run-made))
  (cond
    ((vl-catch-all-error-p result)
      (princ (strcat (if (rbdw:run-restore made run-erased modified)
         "\nRBDW 写入中止，原图已恢复。原因："
         "\nRBDW 写入中止，请核对图面或使用 CAD 撤销。原因：")
         (vl-catch-all-error-message result))))
    ((or made run-erased modified)
      (setq *rbdw04-last-change* (list (getvar "DWGPREFIX") (getvar "DWGNAME") made run-erased modified))
      (princ "\nRBDW 已完成取整、尺寸排版和图面整理。"))
    (T (princ "\nRBDW 无需更新，所选范围已完成。")))
  (if opened (command-s "_.UNDO" "_End")))

(defun c:RBDW03BACK (/ state edits opened)
  (setq state *rbdw04-last-change* edits (if state (nth 4 state)))
  (cond
    ((not (rbdw:rounding-drawing-p state))
      (princ "\n本图没有可以退回的 RBDW 记录。"))
    ((or (not (rbdw:rounding-current-p state))
         (not (vl-every '(lambda (entry) (equal (cadr entry) (entget (cdr (assoc -1 (car entry))) '("*")))) edits)))
      (princ "\n本次图元已有后续改动，请使用 CAD 撤销。"))
    (T
      (setq opened (rbdw:run-begin))
      (if (rbdw:run-restore (nth 2 state) (nth 3 state) edits)
        (progn
          (setq *rbdw04-last-change* nil)
          (princ "\n已退回上一次 RBDW，原钢筋和标注已恢复。"))
        (princ "\n未能退回，上一次 RBDW 结果已保留。"))
      (if opened (command-s "_.UNDO" "_End"))))
  (princ))

(defun c:RBDW (/ *error* context window direction group key handles refs step width read plan states pending
                 package marks geometry originals answer source-ids layout-only)
  (defun *error* (message)
    (rbdwcp:preview-clear)
    (if (and message (not (wcmatch (strcase message) "*CANCEL*,*QUIT*,*BREAK*,*取消*")))
      (princ (strcat "\nRBDW 已停止。" message)))
    (princ))
  (if (setq context (rbdw:run-context))
    (progn
      (setq window (car context) direction (cadr context) group (caddr context)
            key (car group) handles (rbdwb:handles group)
            refs (rbdw:run-references (cdr group) (nth 3 context)))
      (princ (strcat "\n本次处理 " (rbdwb:description group) "。"))
      (initget 6) (setq step (cond ((getreal "\n尺寸取整步长(mm)<50>：")) (50.0)))
      (initget 6) (setq width (cond ((getreal "\n局部加长基准范围(mm)<1000>：")) (1000.0)))
      (setq read (rbdw04:read-for-batch window step refs key handles)
            source-ids (mapcar 'car (cadr read))
            layout-only (rbdw:run-layout-only refs))
      (if (or source-ids layout-only (nth 4 read))
        (progn
          (setq plan (rbdw04:plan (car read) (cadr read) step width)
                states (car plan)
                pending (vl-remove-if '(lambda (item) (rbdw04:resolved-strip-p item states)) (nth 4 read))
                package (rbdw04:package states (nth 3 read))
                marks (rbdwb:review-marks window pending handles)
                geometry (append (car package) (car marks))
                originals (append (cadr package) (rbdw:run-cleanup read package source-ids) (cadr marks)))
          (princ (strcat "\n拟更新 " (itoa (nth 2 package)) " 块，局部加长 " (itoa (cadr plan))
                    " 处，冲突保留 " (itoa (caddr plan)) " 项，图元或尺寸待核 " (itoa (length pending)) " 块。"))
          (if layout-only
            (princ (strcat "\n已有局部加长范围 " (itoa (length layout-only)) " 块参加尺寸排版。")))
          (cond
            ((rbdw04:invalid-strip-transfer-p states)
              (princ "\n窄条覆盖校核未通过，原图已保留。"))
            ((vl-some 'rbdw:run-locked-p (append geometry (mapcar 'entget originals)))
              (princ "\n请先解锁涉及的配筋或尺寸图层。"))
            (T
              (rbdw:run-preview plan pending)
              (initget "Apply")
              (setq answer (getkword "\n同步钢筋、排版并清理零尺寸 [应用(Apply)] <保留原图>："))
              (if (= answer "Apply")
                (if (and (rbdwb:current-p window direction key handles)
                         (equal read (rbdw04:read-for-batch window step refs key handles) 1e-8)
                         (equal layout-only (rbdw:run-layout-only refs)))
                  (progn
                    (rbdwcp:preview-clear)
                    (rbdw:run-apply geometry originals (append source-ids layout-only)))
                  (princ "\n图上输入已有变化，请重新运行 RBDW。"))))))
        (princ "\n框内没有可处理的完整钢筋组。"))))
  (rbdwcp:preview-clear)
  (princ))

(princ "\n已加载 RBDW 轴网定位一键版。输入 RBDW 开始。")

(princ)

(defun c:RBDW051 () (rbdw051:run))

(defun c:RBDW052 () (rbdw05:run 'ZERO))

; 元柳桜
