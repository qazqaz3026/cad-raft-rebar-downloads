;; Command source: src/cad/rbdw/checkpoint_033.lsp

(defun rbdwcp:interval (box dir limits / other)
  (setq other (- 1 dir))
  (if (= dir 0) (list (car limits) (nth other box) (cadr limits) (nth (+ other 2) box))
    (list (nth other box) (car limits) (nth (+ other 2) box) (cadr limits))))

(defun rbdwcp:along (box dir)
  (list (nth dir box) (nth (+ dir 2) box)))

(defun rbdwcp:record-key (record)
  (list (nth 4 record) (nth 5 record)))

(defun rbdwcp:shared-length-p (a b side / dir cross x y)
  (setq dir (nth 2 a) cross (- 1 dir) x (rbdwcp:along (nth 1 a) cross)
        y (rbdwcp:along (nth 1 b) cross))
  (and (= dir (nth 2 b)) (equal (rbdwcp:record-key a) (rbdwcp:record-key b))
       (equal (nth (+ dir (* side 2)) (nth 1 a)) (nth (+ dir (* side 2)) (nth 1 b)) 1e-6)
       (<= (- (max (car x) (car y)) (min (cadr x) (cadr y))) 1e-6)))

(defun rbdwcp:keep-shared-length (states ordered / done held record side members queue item peer dir positions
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
              (if (and (not (member peer members)) (rbdwcp:shared-length-p item peer side))
                (setq members (cons peer members) queue (cons peer queue)))))
          (setq positions nil original (nth (+ dir (* side 2)) (nth 1 record)))
          (foreach item members
            (setq done (cons (list item side) done)
                  positions (cons (nth (+ dir (* side 2)) (caadr (assoc item states))) positions)))
          (if (not (vl-every '(lambda (value) (equal value (car positions) 1e-6)) positions))
            (progn
              ;; Reverting only this outside endpoint cannot remove original reinforcement coverage.
              (foreach item members
                (setq state (assoc item states) limits (rbdwcp:along (caadr state) dir)
                      box (rbdwcp:interval (caadr state) dir
                            (if (= side 0) (list original (cadr limits)) (list (car limits) original)))
                      states (subst (list item (list box) (nth 2 state) (nth 3 state)) state states)))
              (setq held (1+ held))
              (princ "\n共同筋端取整条件不一致，保留共同边的位置；其他已通过的端部取整保持。")))))))
  (list states held))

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

(defun c:RBDW033 (/ input)
  (if (rbdwcp:ready-p 2)
    (progn
      (setq input (nth 5 *rbdwcp-session*)
            *rbdwcp-aligned* (rbdwcp:keep-shared-length (car *rbdwcp-lengths*) (cadr input))
            *rbdwcp-stage* 3)
      (rbdwcp:show-length (car *rbdwcp-aligned*) (cadr *rbdwcp-aligned*))
      (princ "\n03.3 齐边筋端核对。下一步 RBDW034 看布筋宽度候选。")))
  (princ))

(defun c:RBDWPREVIEWCLEAR ()
  (rbdwcp:preview-clear)
  (princ "\n已清除本图的 RBDW 预览框。")
  (princ))

(princ "\n已加载 03.3_齐边筋端核对。命令 RBDW033。") (princ)