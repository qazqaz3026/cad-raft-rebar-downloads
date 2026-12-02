;; Command source: src/cad/rbdw/checkpoint_032.lsp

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

(defun rbdwcp:available-p (record box states except)
  (not (vl-some '(lambda (state)
    (and (not (member (caar state) except)) (equal (nth 4 (car state)) (nth 4 record))
         (vl-some '(lambda (other) (rbdwcp:overlap-p box other)) (cadr state)))) states)))

(defun rbdwcp:round-size (size step)
  (* step (- (rbdwcp:floor (+ (- (/ size step)) (min 1e-6 (/ 1e-5 step)))))))

(defun rbdwcp:place-length (state candidate states / record current)
  (setq record (car state) current (caadr state))
  (cond
    ((equal current candidate 1e-6) (list states nil))
    ((rbdwcp:available-p record candidate states (list (car record)))
      (list (subst (list record (list candidate) (nth 2 state) (nth 3 state)) state states) nil))))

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

(defun rbdwcp:plan-length (states ordered step / record state dir dims current limits original rounded candidate result kept)
  (setq kept 0)
  ;; Phase 1 completes independent bar lengths for the whole selection before any scope handover.
  (foreach record ordered
    (setq state (assoc record states) dir (nth 2 record) dims (nth dir (nth 7 record)))
    (if (and (= 1 (length (cadr state))) dims (not (nth 4 dims)))
      (progn
        (setq current (caadr state) limits (rbdwcp:along current dir)
              original (rbdwcp:along (nth 1 record) dir)
              rounded (rbdwcp:round-remaining limits original (car dims) step)
              candidate (rbdwcp:interval current dir rounded)
              result (rbdwcp:place-length state candidate states))
        (if (and (null result) (null (car dims)))
          (setq candidate (rbdwcp:interval current dir
                            (rbdwcp:round-span (car limits) (cadr limits) (cadr limits) step))
                result (rbdwcp:place-length state candidate states)))
        (if result (setq states (car result)) (setq kept (1+ kept))))))
  (list states kept))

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

(defun rbdwcp:show-length (states kept)
  (rbdwcp:show-result states nil)
  (princ (strcat "\n本步保留 " (itoa kept) " 项。")))

(defun c:RBDW032 (/ input)
  (if (rbdwcp:ready-p 1)
    (progn
      (setq input (nth 5 *rbdwcp-session*)
            *rbdwcp-lengths* (rbdwcp:plan-length (car input) (cadr input) (nth 3 *rbdwcp-session*))
            *rbdwcp-stage* 2)
      (rbdwcp:show-length (car *rbdwcp-lengths*) (cadr *rbdwcp-lengths*))
      (princ "\n03.2 筋长取整。下一步 RBDW033 核对齐边筋端。")))
  (princ))

(defun c:RBDWPREVIEWCLEAR ()
  (rbdwcp:preview-clear)
  (princ "\n已清除本图的 RBDW 预览框。")
  (princ))

(princ "\n已加载 03.2_筋长取整。命令 RBDW032。") (princ)