;; Command source: src/cad/rbdw/checkpoint_034.lsp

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

(defun rbdwcp:whole-step-p (value step / units)
  (setq units (/ value step))
  (equal units (float (rbdwcp:floor (+ units 0.5))) 1e-6))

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

(defun c:RBDW034 (/ input states step record state option candidate available count hits)
  (if (rbdwcp:ready-p 3)
    (progn
      (setq input (nth 5 *rbdwcp-session*) states (car *rbdwcp-aligned*)
            step (nth 3 *rbdwcp-session*) count 0 hits 0)
      (rbdwcp:preview-clear)
      (foreach record (cadr input)
        (setq state (assoc record states) option (rbdwcp:scope-option state states step))
        (if (and (setq candidate (car option)) (not (equal candidate (caadr state) 1e-6)))
          (progn
            (setq available (rbdwcp:available-p record candidate states (list (car record)))
                  count (1+ count) hits (+ hits (if available 0 1)))
            (rbdwcp:preview-box candidate (if available 4 2))
            (princ (strcat "\n" (cdr (assoc 5 (nth 6 record))) " "
              (rbdwcp:box-sizes (caadr state) (nth 2 record)) " → "
              (rbdwcp:box-sizes candidate (nth 2 record))
              (if available "。" "；候选与相邻范围相碰。"))))
          (rbdwcp:preview-box (caadr state) 4)))
      (setq *rbdwcp-stage* 4)
      (princ (strcat "\n03.4 布筋宽度候选 " (itoa count) " 块，黄色相碰 " (itoa hits)
        " 块。下一步 RBDW035 处理共边。"))))
  (princ))

(defun c:RBDWPREVIEWCLEAR ()
  (rbdwcp:preview-clear)
  (princ "\n已清除本图的 RBDW 预览框。")
  (princ))

(princ "\n已加载 03.4_布筋宽度候选。命令 RBDW034。") (princ)