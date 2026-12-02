;; Common state and layer I/O for independently loadable trial steps.
;; Native entity metadata stays intact. RBWF adds the calculation-sheet identity.

(defun rbwf:default (value fallback) (if value value fallback))

(defun rbwf:get (key row) (cdr (assoc key row)))

(defun rbwf:put (key value row / pair)
  (setq pair (assoc key row))
  (if pair (subst (cons key value) pair row) (cons (cons key value) row)))

(defun rbwf:set (key value)
  (setq *rbwf-group* (rbwf:put key value *rbwf-group*) *rbwf-saved* nil)
  value)

(defun rbwf:split (text separator / at out)
  (while (setq at (vl-string-search separator text))
    (setq out (cons (substr text 1 at) out) text (substr text (+ at 2))))
  (reverse (cons text out)))

(defun rbwf:starts (value prefix)
  (= (substr value 1 (strlen prefix)) prefix))

(defun rbwf:stage (token)
  (cdr (assoc token '(("RB01" . "01") ("RB02" . "02") ("RB03" . "03")
    ("RB04.1" . "04.1") ("RB05" . "05") ("RB06" . "06") ("RB07" . "07")
    ("RB08" . "08") ("RB08.1" . "08.1") ("RB081" . "08.1")
    ("RB08.2" . "08.2") ("RB082" . "08.2") ("RB09" . "09")))))

(defun rbwf:join (items separator / result item)
  (foreach item items
    (setq result (if result (strcat result separator item) item)))
  result)

(defun rbwf:parse-layer (layer / parts stage role legacy axis face)
  (if layer
    (progn
      (setq layer (strcase layer) parts (rbwf:split layer "-") stage (rbwf:stage (car parts)))
      (cond
        ((and stage (member (cadr parts) '("X" "Y")) (member (caddr parts) '("B" "T")))
          (setq axis (cadr parts) face (caddr parts)
                role (rbwf:default (rbwf:join (cdddr parts) "-") "DRAW")))
        ((rbwf:starts layer "RBCELL-") (setq stage "01" role (substr layer 8)))
        ((rbwf:starts layer "RBISLAND-")
          (setq stage "01" role (if (= layer "RBISLAND-OUTLINE") "ISLAND" "ISLAND-CHECK")))
        ((= layer "RBZONE-PREVIEW") (setq stage "02" role "RANGE"))
        ((= layer "RBZONE-CHECK") (setq stage "02" role "CHECK"))
        ((= layer "RBMERGE-PREVIEW") (setq stage "03" role "RANGE"))
        ((rbwf:starts layer "RBRECT-P-")
          (setq stage "04.1" role (cdr (assoc (substr layer 10)
            '(("RANGE" . "RANGE") ("REVIEW" . "CHECK") ("UNSIZED" . "UNSIZED"))))))
        ((rbwf:starts layer "RBRECT-A-") (setq stage "04.1" role (strcat "A-" (substr layer 10)))))
      (if (and stage role)
        (progn
          (setq legacy
            (cond ((= stage "01") (strcat "RBCELL-" role))
              ((= stage "02") (if (= role "RANGE") "RBZONE-PREVIEW" "RBZONE-CHECK"))
              ((= stage "03") "RBMERGE-PREVIEW")
              ((= stage "04.1")
                (cond ((= role "CHECK") "RBRECT-P-REVIEW")
                  ((rbwf:starts role "A-") (strcat "RBRECT-" role))
                  (T (strcat "RBRECT-P-" role))))
              (T (strcat (cond ((= stage "08.1") "RB081") ((= stage "08.2") "RB082") (T (strcat "RB" stage)))
                     "-" axis "-" face (if (= role "DRAW") "" (strcat "-" role))))))
          (list stage axis face role legacy))))))

(defun rbwf:legacy (layer / info)
  (if (setq info (rbwf:parse-layer layer)) (nth 4 info) layer))

(defun rbwf:canonical (layer / info axis face)
  (if (setq info (rbwf:parse-layer layer))
    (progn
      (setq axis (rbwf:default (cadr info) (rbwf:get 'axis *rbwf-group*))
            face (rbwf:default (caddr info) (rbwf:get 'face *rbwf-group*)))
      (if (and axis face)
        (strcat "RB" (car info) "-" axis "-" face "-"
          (if (and (= (car info) "09") (member (nth 3 info) '("BAR" "ARROW" "TEXT")))
            "DRAW" (nth 3 info))) layer))
    layer))

(defun rbwf:mask (pattern / piece out extra)
  (foreach piece (rbwf:split pattern ",")
    (setq out (cons piece out)
      extra
        (cond
          ((rbwf:starts piece "RBCELL-") (strcat "RB01-?-?-" (substr piece 8)))
          ((rbwf:starts piece "RBISLAND-") "RB01-?-?-ISLAND*")
          ((= piece "RBZONE-PREVIEW") "RB02-?-?-RANGE")
          ((= piece "RBZONE-CHECK") "RB02-?-?-CHECK")
          ((rbwf:starts piece "RBZONE-") "RB02-?-?-*")
          ((rbwf:starts piece "RBMERGE-") "RB03-?-?-*")
          ((rbwf:starts piece "RBRECT-") "RB04.1-?-?-*")
          ((rbwf:starts piece "RB081-") (strcat "RB08.1-" (substr piece 7)))
          ((rbwf:starts piece "RB082-") (strcat "RB08.2-" (substr piece 7)))))
    (if extra (setq out (cons extra out))))
  (rbwf:join (reverse out) ","))

(defun rbwf:app (data name)
  (cdr (assoc name (cdr (assoc -3 data)))))

(defun rbwf:owner (entity / info)
  (setq info (rbwf:app (entget entity '("RBWF")) "RBWF"))
  (if (= (cdr (car info)) "STEP-WORKFLOW-1") (cdr (cadr info))))

(defun rbwf:bounds (points / first bounds point)
  (setq first (car points) bounds (list (car first) (cadr first) (car first) (cadr first)))
  (foreach point (cdr points)
    (setq bounds (list (min (car bounds) (car point)) (min (cadr bounds) (cadr point))
      (max (caddr bounds) (car point)) (max (cadddr bounds) (cadr point)))))
  bounds)

(defun rbwf:entity-box (data / points point pair)
  (if (= (cdr (assoc 0 data)) "LWPOLYLINE")
    (progn
      (foreach pair data (if (= (car pair) 10) (setq points (cons (cdr pair) points))))
      (if points (rbwf:bounds points)))
    (if (setq point (cdr (assoc 10 data))) (rbwf:bounds (list point)))))

(defun rbwf:overlap (a b)
  (and a b
    (< (max (car a) (car b)) (- (min (caddr a) (caddr b)) 1e-6))
    (< (max (cadr a) (cadr b)) (- (min (cadddr a) (cadddr b)) 1e-6))))

(defun rbwf:contains (outer inner)
  (and outer inner (<= (car outer) (+ (car inner) 1e-6))
    (<= (cadr outer) (+ (cadr inner) 1e-6))
    (>= (caddr outer) (- (caddr inner) 1e-6))
    (>= (cadddr outer) (- (cadddr inner) 1e-6))))

(defun rbwf:dictionary (/ entry child)
  (if (setq entry (dictsearch (namedobjdict) "RBWF_SETTINGS_V1"))
    (cdr (assoc -1 entry))
    (if (setq child (entmakex '((0 . "DICTIONARY") (100 . "AcDbDictionary"))))
      (dictadd (namedobjdict) "RBWF_SETTINGS_V1" child))))

(defun rbwf:read-group (id / entry text row result)
  (if (setq entry (dictsearch (rbwf:dictionary) id))
    (progn
      (foreach row entry (if (= (car row) 1) (setq text (strcat (if text text "") (cdr row)))))
      (if text
        (progn
          (setq result (vl-catch-all-apply 'read (list text)))
          (if (and (not (vl-catch-all-error-p result)) (listp result)
                   (= (rbwf:get 'id result) id) (= (rbwf:get 'version result) 1))
            result))))))

(defun rbwf:storage-chunk-length (text limit / engine page cursor width byte cut size)
  ;; Legacy AutoLISP counts MBCS bytes in strlen/substr. Never cut a DBCS
  ;; character in half before passing the string to the DWG XRECORD API.
  ;; Unicode LISPSYS 1/2 already count characters and need no byte scan.
  (setq engine (getvar "LISPSYS") page (getvar "DWGCODEPAGE")
        size (strlen text) cursor 0 cut 0)
  (if (and (not (member engine '(1 2)))
           (member page '("ANSI_936" "ANSI_949" "ANSI_950" "ANSI_932")))
    (progn
      (while (< cursor (min limit size))
        (setq byte (vl-string-elt text cursor)
          width (if
            (if (= page "ANSI_932")
              (or (<= 129 byte 159) (<= 224 byte 252))
              (<= 129 byte 254)) 2 1))
        (if (<= (+ cursor width) (min limit size))
          (setq cursor (+ cursor width) cut cursor)
          (setq cursor limit)))
      cut)
    (min limit size)))

(defun rbwf:save-group (/ text payload entity old dictionary chunk-length)
  (if (and *rbwf-group* (not *rbwf-saved*))
    (progn
      (setq dictionary (rbwf:dictionary) text (vl-prin1-to-string *rbwf-group*))
      (while (> (strlen text) 240)
        (setq chunk-length (rbwf:storage-chunk-length text 240)
          payload (cons (cons 1 (substr text 1 chunk-length)) payload)
          text (substr text (1+ chunk-length))))
      (setq payload (reverse (cons (cons 1 text) payload))
            entity (entmakex (append '((0 . "XRECORD") (100 . "AcDbXrecord") (280 . 1)) payload)))
      (if entity
        (progn
          (setq old (dictremove dictionary (rbwf:get 'id *rbwf-group*)))
          (if (dictadd dictionary (rbwf:get 'id *rbwf-group*) entity)
            (progn (if old (entdel old)) (setq *rbwf-saved* T))
            (progn (if old (dictadd dictionary (rbwf:get 'id *rbwf-group*) old))
              (entdel entity)))))
      (if (not *rbwf-saved*) (progn (princ "\n无法保存本组条件，本次停止。") (exit)))))
  *rbwf-saved*)

(defun rbwf:new-id (/ i dictionary)
  (setq dictionary (rbwf:dictionary) i 1)
  (while (dictsearch dictionary (strcat "GROUP_" (itoa i))) (setq i (1+ i)))
  (strcat "GROUP_" (itoa i)))

(defun rbwf:scan (window stages / ss i entity data info rows patterns step)
  (foreach step stages (setq patterns (cons (cdr (assoc step (rbwf:view-patterns))) patterns)))
  (setq ss (ssget "_X" (list '(0 . "LWPOLYLINE") '(410 . "Model")
    (cons 8 (rbwf:join patterns ",")))) i 0)
  (repeat (if ss (sslength ss) 0)
    (setq entity (ssname ss i) i (1+ i) data (entget entity '("*"))
          info (rbwf:parse-layer (cdr (assoc 8 data))))
    (if (and info (or (null *rbwf-group*) (rbwf:eligible entity))
             (member (car info) stages) (rbwf:overlap window (rbwf:entity-box data))
             (or (member (nth 3 info) '("RANGE" "DEMAND" "CHECK")) (= (car info) "04.1")))
      (setq rows (cons (list entity data info (rbwf:owner entity)) rows))))
  rows)

(defun rbwf:source-stages (step)
  (cdr (assoc step '(("01" "01") ("02" "01") ("03" "02")
    ("04.1" "03") ("05" "04.1" "03") ("06" "05" "04.1" "03")
    ("07" "06" "05" "03") ("08" "07") ("08.1" "08")
    ("08.2" "08.1" "08") ("09" "08.2" "08.1" "08")))))

(defun rbwf:preferred-rows (rows stages / stage selected)
  (foreach stage stages
    (if (null selected)
      (setq selected (vl-remove-if-not '(lambda (row) (= (caaddr row) stage)) rows))))
  selected)

(defun rbwf:legacy-settings (rows / row info app stage result spacing source direction)
  (foreach row rows
    (setq stage (caaddr row)
          app (rbwf:app (cadr row) (cond ((= stage "01") "RBCELL")
            ((= stage "08.1") "RB081") ((= stage "08.2") "RB082") (T (strcat "RB" stage)))))
    (cond
      ((and (= stage "01") (= (cdr (cadr app)) "GRID-DATA-1"))
        (setq spacing (cdr (nth 4 app)) source (cdr (nth 6 app)) direction (cdr (nth 5 app))))
      ((and (member stage '("07" "08" "08.1" "08.2")) (= (cdr (cadr app)) "RECT-1"))
        (setq spacing (cdr (nth 3 app)) source (cdr (nth 5 app)) direction (cdr (nth 4 app)))))
    (if (and (numberp spacing) (> spacing 0) (= (type source) 'STR))
      (setq result (list (cons 'spacing spacing) (cons 'text-layer source)
        (cons 'direction direction)))))
  result)

(defun rbwf:matching-old-group (window known axis face / dictionary row key group found)
  (setq dictionary (rbwf:dictionary) row (dictnext dictionary T))
  (while row
    (setq key (cdr (assoc 3 row)) row (dictnext dictionary))
    (if (and key (setq group (rbwf:read-group key))
             (rbwf:contains (rbwf:get 'window group) window)
             (or (null axis) (= axis (rbwf:get 'axis group)))
             (or (null face) (= face (rbwf:get 'face group)))
             (or (null (rbwf:get 'text-layer known))
               (= (strcase (rbwf:get 'text-layer known)) (strcase (rbwf:default (rbwf:get 'text-layer group) "")))))
      (setq found (cons group found))))
  (if (= (length found) 1) (car found)))

(defun rbwf:prepare (step a b / points stages rows row owner owners axes faces info known group guess)
  (setq points (mapcar '(lambda (point) (trans (append point '(0.0)) 1 0))
    (list (list (car a) (cadr a)) (list (car a) (cadr b))
          (list (car b) (cadr a)) (list (car b) (cadr b))))
    *rbwf-window* (rbwf:bounds points)
    stages (rbwf:source-stages step)
    rows (rbwf:preferred-rows (rbwf:scan *rbwf-window* stages) stages))
  (foreach row rows
    (if (and (setq owner (nth 3 row)) (not (member owner owners))) (setq owners (cons owner owners)))
    (setq info (caddr row))
    (if (and (cadr info) (not (member (cadr info) axes))) (setq axes (cons (cadr info) axes)))
    (if (and (caddr info) (not (member (caddr info) faces))) (setq faces (cons (caddr info) faces))))
  (if (or (> (length owners) 1) (> (length axes) 1) (> (length faces) 1))
    (progn (princ "\n框内包含多组计算图、筋向或板面，请按一组结果分别框选。") (exit)))
  (setq known (rbwf:legacy-settings rows))
  (if (null known)
    (setq known (rbwf:legacy-settings (rbwf:scan *rbwf-window* '("01")))))
  (setq group (if owners (rbwf:read-group (car owners))
                (rbwf:matching-old-group *rbwf-window* known (car axes) (car faces))))
  (if (and owners (null group))
    (progn (princ "\n本组条件记录缺失，请对照原计算图重新建立本组数据。") (exit)))
  (if (and group (/= step "01") (numberp (rbwf:get 'spacing known))
           (numberp (rbwf:get 'spacing group))
           (not (equal (rbwf:get 'spacing known) (rbwf:get 'spacing group) 1e-8)))
    (progn (princ "\n本组间距已重设，上游结果仍是旧间距，请重新生成对应上游步骤。") (exit)))
  (setq *rbwf-group* (rbwf:default group
    (list (cons 'id (rbwf:new-id)) '(version . 1) (cons 'window *rbwf-window*))))
  (foreach info known (rbwf:set (car info) (cdr info)))
  (if (car axes) (rbwf:set 'axis (car axes)))
  (if (car faces) (rbwf:set 'face (car faces)))
  (if (null (rbwf:get 'axis *rbwf-group*))
    (progn
      (setq guess (rbwf:get 'direction known)
            guess (if (and guess (< (abs (car guess)) (abs (cadr guess)))) "Y" "X"))
      (initget "X Y")
      (rbwf:set 'axis (rbwf:default (getkword (strcat "\n本组计算图筋向 [X红/Y绿]<" guess ">：")) guess))))
  (if (null (rbwf:get 'face *rbwf-group*))
    (progn (initget "B T") (rbwf:set 'face (rbwf:default (getkword "\n本组板面 [B底/T顶]<B>：") "B"))))
  (princ (strcat "\n本组 " (rbwf:get 'axis *rbwf-group*) "-" (rbwf:get 'face *rbwf-group*)
    "，后续分步沿用本组条件。"))
  *rbwf-group*)

(defun rbwf:eligible (entity / owner info)
  (setq owner (rbwf:owner entity)
        info (rbwf:parse-layer (cdr (assoc 8 (entget entity)))))
  (or (null *rbwf-group*) (null info)
    (if owner (= owner (rbwf:get 'id *rbwf-group*))
      (and (or (null (cadr info)) (= (cadr info) (rbwf:get 'axis *rbwf-group*)))
           (or (null (caddr info)) (= (caddr info) (rbwf:get 'face *rbwf-group*)))))))

(defun rbwf:ssget (mode filters / native pair output i entity result)
  (foreach pair filters
    (setq native (cons (if (= (car pair) 8) (cons 8 (rbwf:mask (cdr pair))) pair) native)))
  (setq native (ssget mode (reverse native)) i 0)
  (repeat (if native (sslength native) 0)
    (setq entity (ssname native i) i (1+ i))
    (if (rbwf:eligible entity)
      (progn (if (null result) (setq result (ssadd))) (ssadd entity result))))
  result)

(defun rbwf:entget (entity apps / data layer)
  (setq data (if apps (entget entity apps) (entget entity)) layer (assoc 8 data))
  (if (and layer *rbwf-group*) (subst (cons 8 (rbwf:legacy (cdr layer))) layer data) data))

(defun rbwf:table-name (type name)
  (if (= (strcase type) "LAYER") (rbwf:canonical name) name))

(defun rbwf:tblsearch (type name / data row fallback)
  (setq data (tblsearch type (rbwf:table-name type name)))
  (if (and (null data)
           (or (/= (strcase type) "LAYER") (null *rbwf-group*)
               (= name (rbwf:table-name type name))))
    (setq data (tblsearch type name)))
  (if (and (null data) (= (strcase type) "LAYER") (null *rbwf-group*))
    (progn
      (setq row (tblnext "LAYER" T))
      (while row
        (if (= (strcase name) (rbwf:legacy (cdr (assoc 2 row))))
          (if (/= 0 (logand 4 (cdr (assoc 70 row)))) (setq data row) (setq fallback row)))
        (setq row (tblnext "LAYER")))
      (if (null data) (setq data fallback))))
  data)

(defun rbwf:rewrite-dxf (data / pair name)
  (if (= (cdr (assoc 0 data)) "LAYER")
    (progn (setq pair (assoc 2 data)) (subst (cons 2 (rbwf:canonical (cdr pair))) pair data))
    (if (setq pair (assoc 8 data))
      (subst (cons 8 (rbwf:canonical (cdr pair))) pair data) data)))

(defun rbwf:entmake (data / layer info stamp existing made)
  (setq data (rbwf:rewrite-dxf data) layer (cdr (assoc 8 data)) info (rbwf:parse-layer layer))
  (if (and info *rbwf-group*)
    (progn
      (rbwf:save-group)
      (if (not (tblsearch "APPID" "RBWF")) (regapp "RBWF"))
      (setq stamp (list "RBWF" '(1000 . "STEP-WORKFLOW-1")
        (cons 1000 (rbwf:get 'id *rbwf-group*)) (cons 1000 *rbwf-step*))
        existing (assoc -3 data))
      (setq data (if existing
        (subst (append existing (list stamp)) existing data)
        (append data (list (list -3 stamp)))))))
  (setq made (entmake data))
  (if (and made info) (setq *rbwf-created* (cons (entlast) *rbwf-created*)))
  made)

(defun rbwf:entmod (data)
  (entmod (rbwf:rewrite-dxf data)))

(defun rbwf:handoff-key (name)
  (if (and *rbwf-group* (member name '("RBZONE_STEP2_V1" "RBMERGE_STEP3_V1")))
    (strcat name "_" (rbwf:get 'id *rbwf-group*)) name))

(defun rbwf:dictsearch (dict name / data anchor handle values)
  (setq data (dictsearch dict (rbwf:handoff-key name)))
  (if (and (null data) (/= name (rbwf:handoff-key name)) (setq data (dictsearch dict name)))
    (progn
      (setq values (vl-remove-if-not '(lambda (pair) (= (car pair) 1)) data)
            handle (cdr (cadr values)) anchor (if (= (type handle) 'STR) (handent handle)))
      (if (or (null anchor) (not (rbwf:eligible anchor))
              (not (rbwf:overlap (rbwf:entity-box (entget anchor)) *rbwf-window*)))
        (setq data nil))))
  data)

(defun rbwf:dictremove (dict name) (dictremove dict (rbwf:handoff-key name)))
(defun rbwf:dictadd (dict name entity) (dictadd dict (rbwf:handoff-key name) entity))

(defun rbwf:getpoint (prompt)
  (if *rbwf-first-point*
    (progn (setq *rbwf-first-point* nil) *rbwf-a*) (getpoint prompt)))

(defun rbwf:getcorner (a prompt)
  (if *rbwf-second-point*
    (progn (setq *rbwf-second-point* nil) *rbwf-b*) (getcorner a prompt)))

(defun rbwf:getkword (prompt / answer)
  (setq answer
    (cond ((vl-string-search "本次计算书筋向" prompt) (rbwf:get 'axis *rbwf-group*))
      ((vl-string-search "标注板面" prompt) (rbwf:get 'face *rbwf-group*))))
  (if answer (progn (initget 0) answer) (getkword prompt)))

(defun rbwf:threshold (key label default force / value)
  (setq value (rbwf:get key *rbwf-group*))
  (if (or force (null value))
    (progn
      (initget 6)
      (setq value (rbwf:default (getreal (strcat "\n" label "(mm)<"
            (rtos (if value value default) 2 3) ">：")) (rbwf:default value default)))
      (rbwf:set key value)))
  value)

(defun rbwf:thresholds (force / spacing)
  (setq spacing (rbwf:get 'spacing *rbwf-group*))
  (if (not (and (numberp spacing) (> spacing 0)))
    (progn (princ "\n没有读取到本组间距，无法确定钢筋范围长度阈值。") (exit)))
  (setq *rbwf-direction-limit*
    (rbwf:threshold 'direction-limit "钢筋方向长度阈值" 3000.0 force))
  (rbwf:threshold 'range-limit "钢筋范围长度阈值" (* 2.0 spacing) force)
  (princ (strcat "\n沿用钢筋方向长度阈值 "
    (rtos (rbwf:get 'direction-limit *rbwf-group*) 2 3)
    " mm，钢筋范围长度阈值 " (rtos (rbwf:get 'range-limit *rbwf-group*) 2 3) " mm。")))

(defun rbwf:getreal (prompt / key value)
  (setq key (cond
    ((or (vl-string-search "收薄框厚度阈值" prompt) (vl-string-search "窄带布筋宽度阈值" prompt))
      'range-limit)
    ((vl-string-search "顺筋向短块长度阈值" prompt) 'direction-limit)
    ((vl-string-search "每块允许的最大需求差" prompt) 'spread)))
  (if (and key (setq value (rbwf:get key *rbwf-group*)))
    (progn (initget 0) value)
    (progn
      (setq value (getreal prompt))
      (if key (rbwf:set key (rbwf:default value (if (= key 'spread) 5.0 3000.0))))
      value)))

(defun rbwf:cap-layer (layer automatic custom / mode)
  (setq mode (rbwf:get 'ct-mode *rbwf-group*))
  (cond ((= mode "N") nil) ((= mode "P") (member layer custom))
    ((= mode "A") automatic) (T (or (member layer custom) automatic))))

(defun rbwf:basic-settings (settings / pair)
  (if (and (numberp (rbwf:get 'spacing *rbwf-group*))
           (not (equal (rbwf:get 'spacing settings) (rbwf:get 'spacing *rbwf-group*) 1e-8)))
    (rbwf:set 'range-limit nil))
  (rbwf:set 'basic settings)
  (foreach pair settings (rbwf:set (car pair) (cdr pair)))
  settings)

(defun rbwf:run (step entry / *rbwf-group* *rbwf-step* *rbwf-window* *rbwf-a* *rbwf-b*
    *rbwf-first-point* *rbwf-second-point* *rbwf-created* *rbwf-saved* *rbwf-direction-limit* *rbwf-last-error*
    *rbcell-settings* *rbcell-last* *rbmerge-handoff* *rbzone-handoff* result)
  (if (<= (getvar "CVPORT") 1) (progn (princ "\n请在模型空间运行。") (exit)))
  (setq *rbwf-step* step *rbwf-a* (getpoint (strcat "\n框选第" step "步要处理的范围，第一个角点：")))
  (if (null *rbwf-a*) (exit))
  (setq *rbwf-b* (getcorner *rbwf-a* "\n对角点："))
  (if (null *rbwf-b*) (exit))
  (rbwf:prepare step *rbwf-a* *rbwf-b*)
  (setq *rbcell-settings* (rbwf:get 'basic *rbwf-group*)
        *rbwf-first-point* T *rbwf-second-point* T)
  (if (member step '("08" "08.1")) (rbwf:thresholds nil))
  (setq result (vl-catch-all-apply entry nil))
  (if (vl-catch-all-error-p result)
    (princ (strcat "\n分步停止：" (rbwf:default *rbwf-last-error* (vl-catch-all-error-message result))))
    (if *rbwf-created* (rbwf:save-group)))
  (princ))

(defun c:RBSTEPSET (/ *rbwf-group* *rbwf-step* *rbwf-window* *rbwf-saved* *rbwf-direction-limit* a b)
  (setq a (getpoint "\n框选要重设阈值的08或08.1结果，第一个角点："))
  (if a (setq b (getcorner a "\n对角点：")))
  (if b
    (progn
      (setq *rbwf-step* "09")
      (rbwf:prepare "09" a b)
      (rbwf:thresholds T) (rbwf:save-group)
      (princ "\n本组阈值已更新，重跑08及后续步骤时生效。")))
  (princ))

(defun rbwf:view-patterns ()
  '(("01" . "RB01-*,RBCELL-*,RBISLAND-*") ("02" . "RB02-*,RBZONE-*")
    ("03" . "RB03-*,RBMERGE-*") ("04.1" . "RB04.1-*,RBRECT-*")
    ("05" . "RB05-*") ("06" . "RB06-*") ("07" . "RB07-*") ("08" . "RB08-*")
    ("08.1" . "RB08.1-*,RB081-*") ("08.2" . "RB08.2-*,RB082-*") ("09" . "RB09-*")))

(defun rbwf:set-layer-visible (name show / data color flags)
  (setq data (entget (tblobjname "LAYER" name))
    color (abs (cdr (assoc 62 data))) flags (cdr (assoc 70 data)))
  (if show (setq flags (logand flags -2))
    (progn
      (setq color (- color))
      (if (= (strcase name) (strcase (getvar "CLAYER"))) (setvar "CLAYER" "0"))))
  (if (not (entmod (subst (cons 62 color) (assoc 62 data) (subst (cons 70 flags) (assoc 70 data) data))))
    (princ (strcat "\n无法切换图层 " name "，请检查图层状态。"))))

(defun rbwf:show-stages (selected review-frames / patterns row name entry info show)
  (setq patterns (rbwf:view-patterns) row (tblnext "LAYER" T))
  (while row
    (setq name (cdr (assoc 2 row)) entry (vl-some '(lambda (entry)
      (if (wcmatch (strcase name) (cdr entry)) entry)) patterns))
    (if entry
      (progn
        (setq show (member (car entry) selected) info (rbwf:parse-layer name))
        (if (and (= (car entry) "09") (= (nth 3 info) "RANGE") (not review-frames)) (setq show nil))
        (rbwf:set-layer-visible name show)))
    (setq row (tblnext "LAYER")))
  (princ))

(defun c:RBOUTPUTFRAME (/ row names name show)
  (setq row (tblnext "LAYER" T))
  (while row
    (setq name (cdr (assoc 2 row)))
    (if (wcmatch (strcase name) "RB09-?-?-RANGE")
      (progn
        (setq names (cons name names))
        (if (or (< (cdr (assoc 62 row)) 0) (/= (logand 1 (cdr (assoc 70 row))) 0)) (setq show T))))
    (setq row (tblnext "LAYER")))
  (if names
    (progn
      (foreach name names (rbwf:set-layer-visible name show))
      (princ (if show "\n已显示09范围框供复查。再次RBOUTPUTFRAME隐藏。"
        "\n已隐藏09范围框，筋线、标注和待核标记保留。")))
    (princ "\n图中没有识别到09范围框图层。"))
  (princ))

(defun c:RBVIEW (/ patterns row name available input part selected entry)
  (setq patterns (rbwf:view-patterns))
  (foreach entry patterns
    (if (ssget "_X" (list (cons 8 (cdr entry)) '(410 . "Model")))
      (setq available (cons (car entry) available))))
  (setq input (strcase (vl-string-trim " " (getstring T "\n显示步骤 [如08、08.1、08.2、08+08.2、09、ALL]<最新一步>："))))
  (setq selected (cond ((= input "") (list (car available))) ((= input "ALL") available)
    (T (mapcar '(lambda (part)
        (cond ((member part '("4" "04" "4.1")) "04.1")
          ((and (= (strlen part) 1) (wcmatch part "[1-9]")) (strcat "0" part))
          ((= part "8.1") "08.1") ((= part "8.2") "08.2") (T part))) (rbwf:split input "+")))))
  (if (not (and available (vl-every '(lambda (part) (member part available)) selected)))
    (princ "\n没有识别到所输入的步骤，请检查图中结果。")
    (rbwf:show-stages selected (or (= input "ALL") (not (equal selected '("09"))))))
  (princ))



(defun rbwf:local-box (polygon origin angle / c s point x y points)
  (setq c (cos angle) s (sin angle))
  (foreach point polygon
    (setq x (- (car point) (car origin)) y (- (cadr point) (cadr origin))
          points (cons (list (+ (* x c) (* y s)) (- (* y c) (* x s))) points)))
  (rbwf:bounds points))

(defun rbwf:box-area (box)
  (* (max 0.0 (- (caddr box) (car box))) (max 0.0 (- (cadddr box) (cadr box)))))

(defun rbwf:cut-box (box cutter / left bottom right top result part)
  (setq left (max (car box) (car cutter)) bottom (max (cadr box) (cadr cutter))
        right (min (caddr box) (caddr cutter)) top (min (cadddr box) (cadddr cutter)))
  (if (or (>= left right) (>= bottom top)) (list box)
    (progn
      (foreach part (list
        (list (car box) (cadr box) (caddr box) bottom)
        (list (car box) top (caddr box) (cadddr box))
        (list (car box) bottom left top)
        (list right bottom (caddr box) top))
        (if (> (rbwf:box-area part) 0.01) (setq result (cons part result))))
      result)))

(defun rbwf:covers-base (base latest / rect cover pieces next piece cutter good)
  (setq good T)
  (foreach rect base
    (setq pieces (list (nth 5 rect)))
    (foreach cover latest
      (if (and (< (abs (sin (- (nth 4 rect) (nth 4 cover)))) 1e-8)
               (>= (+ 1e-7 (/ (* (car (nth 3 cover)) (car (nth 3 cover))) (cadr (nth 3 cover))))
                   (/ (* (car (nth 3 rect)) (car (nth 3 rect))) (cadr (nth 3 rect)))))
        (progn
          (setq cutter (rbwf:local-box (cadr cover) (nth 6 rect) (nth 4 rect)) next nil)
          (foreach piece pieces (setq next (append (rbwf:cut-box piece cutter) next)))
          (setq pieces next))))
    (if (> (apply '+ (mapcar 'rbwf:box-area pieces)) 0.01) (setq good nil)))
  good)

(defun rbwf:extension-notes (/ ss i entity data notes)
  (setq ss (ssget "_X" '((0 . "LWPOLYLINE")
    (8 . "RB08.1-?-?-EXTENSION,RB081-?-?-EXTENSION,RB08.2-?-?-EXTENSION,RB082-?-?-EXTENSION") (410 . "Model"))) i 0)
  (repeat (if ss (sslength ss) 0)
    (setq entity (ssname ss i) i (1+ i) data (rbwf:entget entity nil))
    (if (and (rbwf:eligible entity) (rbwf:overlap (rbwf:entity-box data) *rbwf-window*))
      (setq notes (cons data notes))))
  notes)


(defun rbwf:capacity (rect)
  (/ (* (car (nth 3 rect)) (car (nth 3 rect))) (cadr (nth 3 rect))))

(defun rbwf:residual-boxes (rect latest / pieces cover cutter next piece)
  (setq pieces (list (nth 5 rect)))
  (foreach cover latest
    (if (and (< (abs (sin (- (nth 4 rect) (nth 4 cover)))) 1e-8)
             (>= (+ 1e-7 (rbwf:capacity cover)) (rbwf:capacity rect)))
      (progn
        (setq cutter (rbwf:local-box (cadr cover) (nth 6 rect) (nth 4 rect)) next nil)
        (foreach piece pieces (setq next (append (rbwf:cut-box piece cutter) next)))
        (setq pieces next))))
  pieces)

(defun rbwf:rectangle (source box / c s origin polygon point world)
  (setq c (cos (nth 4 source)) s (sin (nth 4 source)) origin (nth 6 source))
  (foreach point (list (list (car box) (cadr box)) (list (caddr box) (cadr box))
    (list (caddr box) (cadddr box)) (list (car box) (cadddr box)))
    (setq world (list (+ (car origin) (* (car point) c) (- (* (cadr point) s)))
      (+ (cadr origin) (* (car point) s) (* (cadr point) c)))
      polygon (cons world polygon)))
  (setq polygon (reverse polygon))
  (list 0 polygon (rbwf:bounds polygon) (nth 3 source) (nth 4 source) box origin))

(defun rbwf:complete-layout (base latest / rect cover clipped bad remainder box)
  (foreach rect base
    (foreach cover latest
      (setq clipped (rbwf:local-box (cadr cover) (nth 6 rect) (nth 4 rect)))
      (if (and (rbwf:overlap (nth 5 rect) clipped)
          (or (>= (abs (sin (- (nth 4 rect) (nth 4 cover)))) 1e-8)
              (< (+ 1e-7 (rbwf:capacity cover)) (rbwf:capacity rect))))
        (if (not (member cover bad)) (setq bad (cons cover bad)))))
    (foreach box (rbwf:residual-boxes rect latest)
      (setq remainder (cons (rbwf:rectangle rect box) remainder))))
  (if bad (list base 0 bad)
    (if (rbwf:covers-base base (append latest (reverse remainder)))
      (list (append latest (reverse remainder)) (length remainder) nil)
      (list base 0 latest))))

(defun rbwf:note-frame (polygon layer / data point)
  (setq data (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 layer)
    '(100 . "AcDbPolyline") (cons 90 (length polygon)) '(70 . 1)))
  (foreach point polygon (setq data (append data (list (cons 10 point)))))
  data)

(defun rbwf:clean-notes (notes / note layer output clean)
  (foreach note notes
    (setq layer (cdr (assoc 8 note)))
    (if (rbwf:starts layer "RB081-") (setq layer (strcat "RB08" (substr layer 6))))
    (if (rbwf:starts layer "RB082-") (setq layer (strcat "RB08" (substr layer 6))))
    (setq clean (vl-remove-if '(lambda (pair) (member (car pair) '(-1 5 330 -3 67 410))) note)
          clean (subst (cons 8 layer) (assoc 8 clean) clean))
    (if (not (vl-some '(lambda (old) (equal old clean 1e-8)) output))
      (setq output (cons clean output))))
  (reverse output))

(defun rbwf:band-source (window reader / refined base latest prefix notes combined rect)
  (setq refined (rbwf:scan *rbwf-window* '("08.1")))
  (if refined
    (progn
      (setq latest (apply reader (list window "RB081"))
            prefix (strcat "RB08" (substr (cadr latest) 6))
            notes (append (nth 3 latest) (rbwf:extension-notes)))
      (if (rbwf:scan *rbwf-window* '("08"))
        (progn
          (setq base (apply reader (list window "RB08"))
                combined (rbwf:complete-layout (car base) (car latest))
                notes (append notes (nth 3 base)))
          (cond
            ((nth 2 combined)
              (princ "\n08.1与当前08方向或规格不一致，本次按08完整出图，冲突位置画橙框。")
              (foreach rect (nth 2 combined)
                (setq notes (cons (rbwf:note-frame (cadr rect) (strcat prefix "-CHECK")) notes))))
            ((> (cadr combined) 0)
              (princ (strcat "\n09读取08.1，并沿用08补齐 " (itoa (cadr combined)) " 块尚未优化的范围。")))
            (T (princ "\n09读取本组08.1结果出图。"))))
        (progn (setq combined (list (car latest) 0 nil))
          (princ "\n09读取本组08.1结果出图。")))
      (list (car combined) prefix (nth 2 latest) (rbwf:clean-notes notes)
        (nth 4 latest) (nth 5 latest) (nth 6 latest)))
    (progn
      (princ "\n选区没有本组08.1，09读取本组08结果出图。")
      (apply reader (list window "RB08")))))

(defun rbwf:output-source (window reader / base latest combined prefix notes rect)
  (if (rbwf:scan *rbwf-window* '("08.2"))
    (progn
      (setq latest (apply reader (list window "RB082"))
            prefix (strcat "RB08" (substr (cadr latest) 6))
            notes (append (nth 3 latest) (rbwf:extension-notes)))
      (if (rbwf:scan *rbwf-window* '("08.1" "08"))
        (progn
          (setq base (rbwf:band-source window reader)
                combined (rbwf:complete-layout (car base) (car latest))
                notes (append notes (nth 3 base)))
          (cond
            ((nth 2 combined)
              (princ "\n08.2与前一步方向或规格不一致，保留前一步完整出图，冲突位置画橙框。")
              (foreach rect (nth 2 combined)
                (setq notes (cons (rbwf:note-frame (cadr rect) (strcat prefix "-CHECK")) notes))))
            ((> (cadr combined) 0)
              (princ (strcat "\n09读取08.2，并补齐未做08.2的 " (itoa (cadr combined)) " 块范围。")))
            (T (princ "\n09优先读取本组08.2贯通分带结果。"))))
        (setq combined (list (car latest) 0 nil)))
      (list (car combined) prefix (nth 2 latest) (rbwf:clean-notes notes)
        (nth 4 latest) (nth 5 latest) (nth 6 latest)))
    (rbwf:band-source window reader)))

(defun rbcell:rb2:g (k p) (cdr (assoc k p)))
(defun rbcell:rb2:polys (box tree) (mapcar (quote cadr) (rbcell:rb2:query box tree)))
(defun rbcell:rb2:put (k v p) (if (assoc k p) (subst (cons k v) (assoc k p) p) (cons (cons k v) p)))
(defun
  rbcell:rb2:query
  (box tree / out cell)
  (if
    (and tree (rbcell:rbt:bounds-overlap box (car tree)))
    (if
      (cadr tree)
      (progn
        (foreach cell (cadr tree) (if (rbcell:rbt:bounds-overlap box (nth 2 cell)) (setq out (cons cell out))))
        out)
      (append (rbcell:rb2:query box (nth 2 tree)) (rbcell:rb2:query box (nth 3 tree))))))
(defun
  rbcell:rb2:read
  (box p / ss i en d ps pt v angle nums meshes cts snapshots skipped factor caplayers)
  (setq caplayers (rbcell:rb42:cap-layers box p) *rbcell-rb42-last-cap-layers* caplayers)
  (setq
    *rbcell-rbt-mesh-layer*
    (rbcell:rb2:g (quote mesh-layer) p)
    ss
    (rbwf:ssget "_X" (list (quote (0 . "TEXT,LWPOLYLINE")) (quote (410 . "Model"))))
    i
    0
    skipped
    0
    factor
    (if (= (rbcell:rb2:g (quote unit) p) "MM2") 0.01 1.0))
  (repeat
    (if ss (sslength ss) 0)
    (setq en (ssname ss i) d (rbwf:entget en nil) i (1+ i))
    (cond
      ((and
          (= (cdr (assoc 0 d)) "TEXT")
          (= (cdr (assoc 8 d)) (rbcell:rb2:g (quote text-layer) p))
          (setq pt (rbcell:rbtk:anchor d))
          (rbcell:rbz:within pt box))
        (if
          (and (setq v (rbcell:rbtf:number (rbcell:rbtf:text d))) (>= v 0.0))
          (setq
            nums
            (cons (list (cdr (assoc 5 d)) (* v factor) pt (rbcell:rb4:angle d)) nums)
            snapshots
            (cons (cons en d) snapshots))
          (setq skipped (1+ skipped))))
      ((and
          (= (cdr (assoc 0 d)) "LWPOLYLINE")
          (or
            (= (cdr (assoc 8 d)) (rbcell:rb2:g (quote mesh-layer) p))
            (and
              (member (cdr (assoc 8 d)) caplayers)
              (or (/= (rbcell:rb2:g (quote ct-mode) p) "P") (/= 0 (logand 1 (cdr (assoc 70 d)))))))
          (rbcell:rbtio:mesh-near d box))
        (rbcell:rbt:need (setq ps (rbcell:rbtk:vertices d)) "计算网格/承台含不支持的形状，未生成；接受闭合凸三角形或四边形。")
        (if
          (= (cdr (assoc 8 d)) (rbcell:rb2:g (quote mesh-layer) p))
          (setq meshes (cons (list (cdr (assoc 5 d)) ps (rbcell:rbtk:bounds ps)) meshes))
          (setq cts (cons ps cts)))
        (setq snapshots (cons (cons en d) snapshots)))))
  (princ
    (strcat "\n承台边界：" (if caplayers (vl-princ-to-string caplayers) "未指定/未匹配图层") "，读取" (itoa (length cts)) "个。"))
  (if (= (rbcell:rb2:g (quote ct-mode) p) "P") (rbcell:rbt:need cts "指定图层在框内没有可读取的承台闭合边界。"))
  (if (and (/= (rbcell:rb2:g (quote ct-mode) p) "N") (null cts)) (princ "\n未读到承台；若图中有承台，请用C重设并用P点选边界图层。"))
  (rbcell:rbt:need nums "框内没有读到计算数字，请检查选区或数字图层。")
  (rbcell:rbt:need (<= (length nums) 15000) "单张超过15000个数字，请分区试用。")
  (list nums meshes cts snapshots skipped))
(defun
  rbcell:rb2:tree
  (polys / i out p)
  (setq i 0)
  (foreach p polys (setq i (1+ i) out (cons (list i p (rbcell:rbtk:bounds p)) out)))
  (rbcell:rbtk:index out))
(defun
  rbcell:rb42:auto-caps
  (box mesh / ss i d layer layers)
  (setq ss (rbwf:ssget "_X" (quote ((0 . "LWPOLYLINE") (410 . "Model")))) i 0)
  (repeat
    (if ss (sslength ss) 0)
    (setq d (rbwf:entget (ssname ss i) nil) layer (cdr (assoc 8 d)) i (1+ i))
    (if
      (and (/= layer mesh) (rbcell:rb42:cap-name layer) (rbcell:rbtio:mesh-near d box) (not (member layer layers)))
      (setq layers (cons layer layers))))
  (reverse layers))
(defun
  rbcell:rb42:cap-layers
  (box p / mode layers)
  (setq mode (rbcell:rb2:g (quote ct-mode) p))
  (cond
    ((= mode "N") nil)
    ((= mode "A") (rbcell:rb42:auto-caps box (rbcell:rb2:g (quote mesh-layer) p)))
    ((rbcell:rb2:g (quote ct-layers) p) (rbcell:rb2:g (quote ct-layers) p))
    ((rbcell:rb2:g (quote ct-layer) p) (list (rbcell:rb2:g (quote ct-layer) p)))))
(defun
  rbcell:rb42:cap-name
  (layer / upper)
  (setq upper (strcase layer))
  (or (wcmatch layer "*承台*,*承臺*") (wcmatch upper "*PILE*CAP*,CAP,CAPS,CT")))
(defun rbcell:rb4:angle (data) (rbcell:rbtk:axis-angle (if (assoc 50 data) (cdr (assoc 50 data)) 0.0)))
(defun
  rbcell:rbt:bounds-overlap
  (a b)
  (and (< (car a) (nth 2 b)) (< (car b) (nth 2 a)) (< (cadr a) (nth 3 b)) (< (cadr b) (nth 3 a))))
(defun
  rbcell:rbt:clean-poly
  (ps / result p)
  (foreach p ps (if (or (null result) (> (distance p (car result)) 1e-05)) (setq result (cons p result))))
  (setq result (reverse result))
  (if
    (and (> (length result) 1) (< (distance (car result) (last result)) 1e-05))
    (setq result (reverse (cdr (reverse result)))))
  (if (and (>= (length result) 3) (> (abs (rbcell:rbtk:area result)) 0.0001)) result))
(defun
  rbcell:rbt:clip-cts
  (ps cts / parts nextpart ct piece)
  (setq parts (list ps))
  (foreach
    ct
    cts
    (setq nextpart nil)
    (foreach piece parts (setq nextpart (append nextpart (rbcell:rbt:subtract piece ct))))
    (setq parts nextpart))
  parts)
(defun
  rbcell:rbt:conform
  (polys / allpoints points item p tail a b len2 ratio candidates q vertices)
  (foreach item polys (foreach p (cadr item) (setq allpoints (cons p allpoints))))
  (setq allpoints (rbcell:rbtk:sorted allpoints))
  (foreach
    item
    polys
    (setq vertices nil tail (append (cadr item) (list (caadr item))))
    (while
      (cdr tail)
      (setq a (car tail) b (cadr tail) tail (cdr tail) candidates nil len2 (expt (distance a b) 2.0))
      (foreach
        p
        allpoints
        (if
          (and
            (<= (min (car a) (car b)) (car p) (max (car a) (car b)))
            (<= (min (cadr a) (cadr b)) (cadr p) (max (cadr a) (cadr b))))
          (progn
            (setq
              ratio
              (/
                (+ (* (- (car p) (car a)) (- (car b) (car a))) (* (- (cadr p) (cadr a)) (- (cadr b) (cadr a))))
                len2))
            (if
              (and
                (>= ratio 0.0)
                (< ratio (- 1.0 1e-10))
                (<= (abs (rbcell:rbtk:cross a b p)) (* 0.001 (sqrt len2))))
              (setq candidates (cons (list ratio p) candidates))))))
      (setq candidates (vl-sort candidates (quote (lambda (x y) (< (car x) (car y))))))
      (foreach
        q
        candidates
        (if
          (or (null vertices) (> (distance (car vertices) (cadr q)) 0.001))
          (setq vertices (cons (cadr q) vertices)))))
    (setq
      vertices
      (reverse vertices)
      points
      (cons (list (car item) vertices (rbcell:rbtk:bounds vertices)) points)))
  (reverse points))
(defun
  rbcell:rbt:half
  (ps a b sign / out prev dp dc curr ratio hit)
  (if
    ps
    (progn
      (setq prev (last ps) dp (* sign (rbcell:rbtk:cross a b prev)))
      (foreach
        curr
        ps
        (setq dc (* sign (rbcell:rbtk:cross a b curr)))
        (if
          (not (eq (>= dp 0.0) (>= dc 0.0)))
          (progn
            (setq
              ratio
              (/ dp (- dp dc))
              hit
              (list
                (+ (car prev) (* ratio (- (car curr) (car prev))))
                (+ (cadr prev) (* ratio (- (cadr curr) (cadr prev))))))
            (setq out (cons hit out))))
        (if (>= dc 0.0) (setq out (cons curr out)))
        (setq prev curr dp dc))
      (rbcell:rbt:clean-poly (reverse out)))))
(defun
  rbcell:rbt:intersection
  (subject clip / tail remaining)
  (if (< (rbcell:rbtk:area clip) 0.0) (setq clip (reverse clip)))
  (setq remaining subject tail (append clip (list (car clip))))
  (while
    (and remaining (cdr tail))
    (setq remaining (rbcell:rbt:half remaining (car tail) (cadr tail) 1.0) tail (cdr tail)))
  remaining)
(defun rbcell:rbt:need (test message) (if (not test) (rbcell:rbtk:fail message)))
(defun
  rbcell:rbt:project-residual
  (value base mode ignored)
  (cond
    ((and ignored (= mode "Total") (equal value ignored 1e-08)) 0.0)
    ((= mode "Total") (max 0.0 (- value base)))
    (t value)))
(defun
  rbcell:rbt:subtract
  (subject cutter / remaining out outside tail)
  (if (< (rbcell:rbtk:area cutter) 0.0) (setq cutter (reverse cutter)))
  (setq remaining subject tail (append cutter (list (car cutter))))
  (while
    (and remaining (cdr tail))
    (setq outside (rbcell:rbt:half remaining (car tail) (cadr tail) -1.0))
    (if outside (setq out (cons outside out)))
    (setq remaining (rbcell:rbt:half remaining (car tail) (cadr tail) 1.0) tail (cdr tail)))
  (reverse out))
(defun
  rbcell:rbtf:locked
  (layer / data)
  (setq data (rbwf:tblsearch "LAYER" layer))
  (or (null data) (/= 0 (logand 4 (cdr (assoc 70 data))))))
(defun
  rbcell:rbtf:number
  (s / i c digits dots valid)
  (setq s (vl-string-trim (strcat " " (chr 9) (chr 10) (chr 13)) s) i 1 digits 0 dots 0 valid t)
  (if (and (> (strlen s) 0) (member (substr s 1 1) (quote ("+" "-")))) (setq i 2))
  (while
    (and valid (<= i (strlen s)))
    (setq c (ascii (substr s i 1)) i (1+ i))
    (cond
      ((and (>= c 48) (<= c 57)) (setq digits (1+ digits)))
      ((and (= c 46) (= dots 0)) (setq dots 1))
      (t (setq valid nil))))
  (if (and valid (> digits 0)) (distof s 2)))
(defun
  rbcell:rbtf:text
  (data / result pair)
  (setq result "")
  (foreach pair data (if (member (car pair) (quote (1 3))) (setq result (strcat result (cdr pair)))))
  result)
(defun
  rbcell:rbtio:ensure-layer
  (name color)
  (if
    (rbwf:tblsearch "LAYER" name)
    (not (rbcell:rbtf:locked name))
    (rbwf:entmake
      (list
        (quote (0 . "LAYER"))
        (quote (100 . "AcDbSymbolTableRecord"))
        (quote (100 . "AcDbLayerTableRecord"))
        (cons 2 name)
        (quote (70 . 0))
        (cons 62 color)
        (quote (6 . "Continuous"))))))
(defun
  rbcell:rbtio:mesh-near
  (data bounds / pair p box)
  (foreach
    pair
    data
    (if
      (= (car pair) 10)
      (progn
        (setq p (cdr pair))
        (setq
          box
          (if
            box
            (list
              (min (car box) (car p))
              (min (cadr box) (cadr p))
              (max (nth 2 box) (car p))
              (max (nth 3 box) (cadr p)))
            (list (car p) (cadr p) (car p) (cadr p)))))))
  (or
    (null bounds)
    (null box)
    (and
      (<= (car box) (+ (nth 2 bounds) 1.0))
      (>= (nth 2 box) (- (car bounds) 1.0))
      (<= (cadr box) (+ (nth 3 bounds) 1.0))
      (>= (nth 3 box) (- (cadr bounds) 1.0)))))
(defun
  rbcell:rbtk:allowed
  (/ dia spacing result)
  (foreach
    dia
    (rbcell:rbtk:cfg (quote diameters))
    (foreach
      spacing
      (rbcell:rbtk:cfg (quote spacings))
      (setq result (cons (list (rbcell:rbtk:bar-area dia spacing) dia spacing) result))))
  (vl-sort
    result
    (quote
      (lambda (a b) (rbcell:rbtk:less (list (car a) (cadr a) (- (caddr a))) (list (car b) (cadr b) (- (caddr b))))))))
(defun
  rbcell:rbtk:anchor
  (data / h v p)
  (setq h (if (assoc 72 data) (cdr (assoc 72 data)) 0) v (if (assoc 73 data) (cdr (assoc 73 data)) 0))
  (if
    (and (= (cdr (assoc 0 data)) "TEXT") (rbcell:rbtk:xy data) (not (member h (quote (3 5)))))
    (progn
      (setq p (cdr (assoc (if (or (/= h 0) (/= v 0)) 11 10) data)))
      (if (and p (or (< (length p) 3) (< (abs (caddr p)) 1e-06))) (list (car p) (cadr p))))))
(defun
  rbcell:rbtk:area
  (points / result a b tail)
  (setq result 0.0 tail (append points (list (car points))))
  (while
    (cdr tail)
    (setq
      a
      (car tail)
      b
      (cadr tail)
      tail
      (cdr tail)
      result
      (+ result (- (* (car a) (cadr b)) (* (car b) (cadr a))))))
  (/ result 2.0))
(defun
  rbcell:rbtk:associate
  (p index tol / inside edges cell status)
  (foreach
    cell
    (rbcell:rbtk:query p index tol)
    (setq status (rbcell:rbtk:inside p (cadr cell) tol))
    (cond
      ((eq status (quote inside)) (setq inside (cons (car cell) inside)))
      ((eq status (quote boundary)) (setq edges (cons (car cell) edges)))))
  (if (and (null edges) (= (length inside) 1)) (car inside)))
(defun
  rbcell:rbtk:axis-angle
  (angle)
  (setq angle (rem angle pi))
  (if (< angle 0.0) (setq angle (+ angle pi)))
  (if (< (min angle (- pi angle)) 1e-10) 0.0 angle))
(defun
  rbcell:rbtk:axis-delta
  (a b / d)
  (setq d (abs (- (rbcell:rbtk:axis-angle a) (rbcell:rbtk:axis-angle b))))
  (min d (- pi d)))
(defun rbcell:rbtk:bar-area (diameter spacing) (/ (* (/ (* pi (* diameter diameter)) 4.0) 1000.0) spacing))
(defun
  rbcell:rbtk:boundary
  (handles
    polygons
    tol
    /
    edges
    coordinates
    counter
    handle
    vertices
    tail
    a
    b
    ka
    kb
    ordered
    key
    group
    edge
    pending
    coords
    outpairs
    inpairs
    outgoing
    incoming
    successors
    used
    successor
    reverse-angle
    candidates
    candidate
    delta
    best
    best-delta
    tree
    start
    current
    walk
    stack
    hit
    part
    points
    loops
    entry
    count)
  (setq counter 0)
  (foreach
    handle
    (rbcell:rbtk:sorted handles)
    (setq vertices (rbcell:rbtk:get handle polygons))
    (if (< (rbcell:rbtk:area vertices) 0) (setq vertices (reverse vertices)))
    (setq tail (append vertices (list (car vertices))))
    (while
      (cdr tail)
      (setq
        a
        (car tail)
        b
        (cadr tail)
        tail
        (cdr tail)
        ka
        (rbcell:rbtk:pkey a tol)
        kb
        (rbcell:rbtk:pkey b tol)
        coordinates
        (cons (list ka counter a) (cons (list kb (1+ counter) b) coordinates))
        counter
        (+ counter 2)
        edges
        (cons (list (if (rbcell:rbtk:less ka kb) (list ka kb) (list kb ka)) handle ka kb) edges))))
  (setq ordered (rbcell:rbtk:sorted coordinates))
  (while
    ordered
    (setq key (caar ordered) coords (cons (cons key (caddar ordered)) coords))
    (while (and ordered (equal key (caar ordered))) (setq ordered (cdr ordered))))
  (setq coords (rbcell:rbtk:map coords) ordered (rbcell:rbtk:sorted edges))
  (while
    ordered
    (setq key (caar ordered) group nil)
    (while (and ordered (equal key (caar ordered))) (setq group (cons (car ordered) group) ordered (cdr ordered)))
    (cond
      ((= (length group) 1) (setq edge (car group) pending (cons (list (nth 2 edge) (nth 3 edge)) pending)))
      ((and
          (= (length group) 2)
          (equal (nth 2 (car group)) (nth 3 (cadr group)))
          (equal (nth 3 (car group)) (nth 2 (cadr group))))
        nil)
      (t (rbcell:rbtk:fail "网格边重复或重叠，无法生成可靠边界。"))))
  (setq pending (rbcell:rbtk:sorted pending))
  (foreach edge pending (setq outpairs (cons edge outpairs) inpairs (cons (reverse edge) inpairs)))
  (setq outgoing (rbcell:rbtk:relations outpairs) incoming (rbcell:rbtk:relations inpairs))
  (foreach
    edge
    pending
    (setq ka (car edge) kb (cadr edge))
    (if
      (/= (length (rbcell:rbtk:get ka outgoing)) (length (rbcell:rbtk:get ka incoming)))
      (rbcell:rbtk:fail "网格边界不平衡，请检查网格是否连续。"))
    (setq
      a
      (rbcell:rbtk:get ka coords)
      b
      (rbcell:rbtk:get kb coords)
      reverse-angle
      (atan (- (cadr a) (cadr b)) (- (car a) (car b)))
      best
      nil
      best-delta
      nil)
    (foreach
      candidate
      (rbcell:rbtk:get kb outgoing)
      (setq
        a
        (rbcell:rbtk:get candidate coords)
        delta
        (rem (- reverse-angle (atan (- (cadr a) (cadr b)) (- (car a) (car b)))) (* 2.0 pi)))
      (if (< delta 0) (setq delta (+ delta (* 2.0 pi))))
      (if
        (or (null best) (< delta best-delta) (and (= delta best-delta) (rbcell:rbtk:less candidate best)))
        (setq best candidate best-delta delta)))
    (setq successor (list kb best) successors (cons (cons edge successor) successors) used (cons successor used)))
  (if (/= (length (rbcell:rbtk:sorted used)) (length pending)) (rbcell:rbtk:fail "网格边界存在交叉或不连续，未绘图。"))
  (setq tree (rbcell:rbtk:map successors))
  (while
    pending
    (setq start (car pending) current start walk nil count 0)
    (while
      (or (= count 0) (not (equal current start)))
      (if (not (member current pending)) (rbcell:rbtk:fail "网格边界未闭合，未绘图。"))
      (setq
        walk
        (cons (car current) walk)
        pending
        (vl-remove current pending)
        current
        (rbcell:rbtk:get current tree)
        count
        (1+ count)))
    (setq walk (reverse walk) stack nil)
    (foreach
      key
      (append walk (list (car walk)))
      (if
        (setq hit (member key stack))
        (progn
          (setq part nil tail stack)
          (while (not (equal (car tail) key)) (setq part (cons (car tail) part) tail (cdr tail)))
          (setq
            part
            (cons key part)
            points
            (mapcar (quote (lambda (k) (rbcell:rbtk:get k coords))) part)
            stack
            hit)
          (if
            (or (< (length points) 3) (< (abs (rbcell:rbtk:area points)) (* tol tol)))
            (rbcell:rbtk:fail "网格边界退化，未绘图。"))
          (setq loops (cons points loops)))
        (setq stack (cons key stack)))))
  (reverse loops))
(defun
  rbcell:rbtk:bounds
  (points / box p)
  (foreach
    p
    points
    (setq
      box
      (if
        box
        (list
          (min (car box) (car p))
          (min (cadr box) (cadr p))
          (max (nth 2 box) (car p))
          (max (nth 3 box) (cadr p)))
        (list (car p) (cadr p) (car p) (cadr p)))))
  box)
(defun
  rbcell:rbtk:box-point
  (box p tol)
  (and (<= (- (car box) tol) (car p) (+ (nth 2 box) tol)) (<= (- (cadr box) tol) (cadr p) (+ (nth 3 box) tol))))
(defun
  rbcell:rbtk:box-union
  (a b)
  (if a (list (min (car a) (car b)) (min (cadr a) (cadr b)) (max (nth 2 a) (nth 2 b)) (max (nth 3 a) (nth 3 b))) b))
(defun rbcell:rbtk:cfg (key) (cdr (assoc key *rbcell-rbtk-config*)))
(defun
  rbcell:rbtk:choose
  (deficit epsilon allowed / found)
  (while
    (and allowed (null found))
    (if (>= (+ (caar allowed) epsilon) deficit) (setq found (cdar allowed)))
    (setq allowed (cdr allowed)))
  found)
(defun
  rbcell:rbtk:cross
  (a b c)
  (- (* (- (car b) (car a)) (- (cadr c) (cadr b))) (* (- (cadr b) (cadr a)) (- (car c) (car b)))))
(defun rbcell:rbtk:drop (n items) (repeat n (setq items (cdr items))) items)
(defun rbcell:rbtk:fail (message) (setq *rbwf-last-error* message) (setq *rbcell-rbtk-last-error* message) (exit))
(defun
  rbcell:rbtk:get
  (key tree / found result entry)
  (while
    (and tree (not found))
    (setq entry (car tree))
    (cond
      ((equal key (car entry)) (setq result (cdr entry) found t))
      ((rbcell:rbtk:less key (car entry)) (setq tree (cadr tree)))
      (t (setq tree (caddr tree)))))
  result)
(defun
  rbcell:rbtk:index
  (cells / box cell axis ordered half left right)
  (foreach cell cells (setq box (rbcell:rbtk:box-union box (nth 2 cell))))
  (cond
    ((null cells) nil)
    ((<= (length cells) 12) (list box cells nil nil))
    (t
      (setq axis (if (>= (- (nth 2 box) (car box)) (- (nth 3 box) (cadr box))) 0 1))
      (setq
        ordered
        (vl-sort
          cells
          (quote
            (lambda
              (a b / ca cb)
              (setq
                ca
                (+ (nth axis (nth 2 a)) (nth (+ axis 2) (nth 2 a)))
                cb
                (+ (nth axis (nth 2 b)) (nth (+ axis 2) (nth 2 b))))
              (if (= ca cb) (< (car a) (car b)) (< ca cb)))))
        half
        (fix (/ (length ordered) 2))
        left
        (rbcell:rbtk:index (rbcell:rbtk:take half ordered))
        right
        (rbcell:rbtk:index (rbcell:rbtk:drop half ordered)))
      (list box nil left right))))
(defun
  rbcell:rbtk:inside
  (p vertices tol / inside boundary tail a b dx dy len2 ratio q)
  (setq inside nil boundary nil tail (append vertices (list (car vertices))))
  (while
    (cdr tail)
    (setq
      a
      (car tail)
      b
      (cadr tail)
      tail
      (cdr tail)
      dx
      (- (car b) (car a))
      dy
      (- (cadr b) (cadr a))
      len2
      (+ (* dx dx) (* dy dy))
      ratio
      (if
        (> len2 0)
        (max 0.0 (min 1.0 (/ (+ (* (- (car p) (car a)) dx) (* (- (cadr p) (cadr a)) dy)) (float len2))))
        0.0)
      q
      (list (+ (car a) (* ratio dx)) (+ (cadr a) (* ratio dy))))
    (if (<= (distance p q) tol) (setq boundary t))
    (if
      (and
        (not (eq (> (cadr a) (cadr p)) (> (cadr b) (cadr p))))
        (< (car p) (+ (car a) (/ (* (- (cadr p) (cadr a)) dx) (float dy)))))
      (setq inside (not inside))))
  (cond (boundary (quote boundary)) (inside (quote inside)) (t (quote outside))))
(defun
  rbcell:rbtk:less
  (a b)
  (cond
    ((equal a b) nil)
    ((and (listp a) (listp b))
      (while (and a b (equal (car a) (car b))) (setq a (cdr a) b (cdr b)))
      (cond ((null a) (not (null b))) ((null b) nil) (t (rbcell:rbtk:less (car a) (car b)))))
    (t (< a b))))
(defun
  rbcell:rbtk:map
  (entries / *rbcell-rbtk-map-tail*)
  (setq *rbcell-rbtk-map-tail* (vl-sort entries (quote (lambda (a b) (rbcell:rbtk:less (car a) (car b))))))
  (rbcell:rbtk:map-count (length *rbcell-rbtk-map-tail*)))
(defun
  rbcell:rbtk:map-count
  (n / left entry right half)
  (if
    (> n 0)
    (progn
      (setq
        half
        (fix (/ n 2))
        left
        (rbcell:rbtk:map-count half)
        entry
        (car *rbcell-rbtk-map-tail*)
        *rbcell-rbtk-map-tail*
        (cdr *rbcell-rbtk-map-tail*)
        right
        (rbcell:rbtk:map-count (- n half 1)))
      (list entry left right))))
(defun
  rbcell:rbtk:pkey
  (p tol)
  (list (rbcell:rbtk:round-even (/ (car p) tol)) (rbcell:rbtk:round-even (/ (cadr p) tol))))
(defun
  rbcell:rbtk:query
  (p tree tol / result cell)
  (if
    (and tree (rbcell:rbtk:box-point (car tree) p tol))
    (if
      (cadr tree)
      (progn
        (foreach cell (cadr tree) (if (rbcell:rbtk:box-point (nth 2 cell) p tol) (setq result (cons cell result))))
        result)
      (append (rbcell:rbtk:query p (nth 2 tree) tol) (rbcell:rbtk:query p (nth 3 tree) tol)))))
(defun
  rbcell:rbtk:readable
  (angle)
  (setq angle (rem angle (* 2.0 pi)))
  (if (< angle 0) (setq angle (+ angle (* 2.0 pi))))
  (if (and (> angle (/ pi 2.0)) (<= angle (* pi 1.5))) (rem (+ angle pi) (* 2.0 pi)) angle))
(defun
  rbcell:rbtk:relations
  (pairs / ordered key vals entries pair)
  (setq ordered (rbcell:rbtk:sorted pairs))
  (while
    ordered
    (setq key (caar ordered) vals nil)
    (while (and ordered (equal key (caar ordered))) (setq vals (cons (cadar ordered) vals) ordered (cdr ordered)))
    (setq entries (cons (cons key (reverse vals)) entries)))
  (rbcell:rbtk:map entries))
(defun
  rbcell:rbtk:round-even
  (value / magnitude fraction whole rounded)
  (setq
    magnitude
    (abs value)
    fraction
    (rem magnitude 1.0)
    whole
    (- magnitude fraction)
    rounded
    (+ whole (if (or (> fraction 0.5) (and (= fraction 0.5) (/= (rem whole 2.0) 0))) 1.0 0.0)))
  (if (< value 0) (- rounded) rounded))
(defun rbcell:rbtk:sorted (items) (vl-sort items (quote rbcell:rbtk:less)))
(defun
  rbcell:rbtk:take
  (n items / out)
  (repeat n (setq out (cons (car items) out) items (cdr items)))
  (reverse out))
(defun
  rbcell:rbtk:vertices
  (data / points pair valid signs n tail value)
  (setq
    valid
    (and
      (= (cdr (assoc 0 data)) "LWPOLYLINE")
      (assoc 70 data)
      (/= 0 (logand 1 (cdr (assoc 70 data))))
      (rbcell:rbtk:xy data)
      (or (null (assoc 38 data)) (< (abs (cdr (assoc 38 data))) 1e-06))))
  (foreach
    pair
    data
    (cond
      ((= (car pair) 10) (setq points (cons (list (cadr pair) (caddr pair)) points)))
      ((and (= (car pair) 42) (> (abs (cdr pair)) 1e-12)) (setq valid nil))))
  (setq points (reverse points) n (length points))
  (if
    (and valid (member n (quote (3 4))))
    (progn
      (setq tail (append points (list (car points) (cadr points))))
      (repeat
        n
        (setq
          value
          (rbcell:rbtk:cross (car tail) (cadr tail) (caddr tail))
          tail
          (cdr tail)
          signs
          (cons (cond ((> value 1e-08) 1) ((< value -1e-08) -1) (t 0)) signs)))
      (if
        (or
          (equal signs (mapcar (quote (lambda (x) 1)) signs))
          (equal signs (mapcar (quote (lambda (x) -1)) signs)))
        points))))
(defun
  rbcell:rbtk:xy
  (data / normal)
  (setq normal (cdr (assoc 210 data)))
  (or (null normal) (equal normal (quote (0.0 0.0 1.0)) 1e-09)))
(defun
  rbcell:rbz:within
  (point box)
  (and box (<= (car box) (car point) (nth 2 box)) (<= (cadr box) (cadr point) (nth 3 box))))
(defun
  rbcell:island-near
  (box)
  (list (- (car box) 0.01) (- (cadr box) 0.01) (+ (nth 2 box) 0.01) (+ (nth 3 box) 0.01)))
(defun
  rbcell:island-overlap
  (a b axis)
  (- (min (nth (+ axis 2) a) (nth (+ axis 2) b)) (max (nth axis a) (nth axis b))))
(defun
  rbcell:island-edge-touch
  (a b / tail other p q u v axis tol shared)
  (setq tail (append a (list (car a))) tol 0.01)
  (while
    (and (cdr tail) (not shared))
    (setq
      p
      (car tail)
      q
      (cadr tail)
      tail
      (cdr tail)
      axis
      (if (> (abs (- (car p) (car q))) (abs (- (cadr p) (cadr q)))) 0 1)
      other
      (append b (list (car b))))
    (while
      (and (cdr other) (not shared))
      (setq u (car other) v (cadr other) other (cdr other))
      (if
        (and
          (>
            (-
              (min (max (nth axis p) (nth axis q)) (max (nth axis u) (nth axis v)))
              (max (min (nth axis p) (nth axis q)) (min (nth axis u) (nth axis v))))
            tol)
          (<= (abs (rbcell:rbtk:cross p q u)) (* tol (distance p q)))
          (<= (abs (rbcell:rbtk:cross p q v)) (* tol (distance p q))))
        (setq shared t))))
  shared)
(defun
  rbcell:island-overlaps
  (atoms / tree a b origin pa pb hits)
  (setq tree (rbcell:rbtk:index atoms))
  (foreach
    a
    atoms
    (foreach
      b
      (rbcell:rb2:query (nth 2 a) tree)
      (if
        (and
          (> (car b) (car a))
          (> (rbcell:island-overlap (nth 2 a) (nth 2 b) 0) 0.0)
          (> (rbcell:island-overlap (nth 2 a) (nth 2 b) 1) 0.0))
        (progn
          (setq
            origin
            (caadr a)
            pa
            (mapcar (quote (lambda (p) (mapcar (quote -) p origin))) (cadr a))
            pb
            (mapcar (quote (lambda (p) (mapcar (quote -) p origin))) (cadr b)))
          (if
            (> (abs (rbcell:rbtk:area (rbcell:rbt:intersection pa pb))) 0.01)
            (setq hits (cons (car a) (cons (car b) hits))))))))
  hits)
(defun
  rbcell:island-trace
  (zone conform / members id poly indexed loops area outer)
  (setq members (cadr zone) id 0 area 0.0 outer 0)
  (foreach poly members (setq id (1+ id) indexed (cons (list id poly (rbcell:rbtk:bounds poly)) indexed)))
  (if conform (setq indexed (rbcell:rbt:conform indexed)))
  (setq
    loops
    (rbcell:rbtk:boundary
      (mapcar (quote car) indexed)
      (rbcell:rbtk:map (mapcar (quote (lambda (item) (cons (car item) (cadr item)))) indexed))
      0.001))
  (foreach
    poly
    loops
    (setq area (+ area (rbcell:rbtk:area poly)))
    (if (> (rbcell:rbtk:area poly) 0.0) (setq outer (1+ outer))))
  (if (and (= outer 1) (<= (abs (- area (nth 3 zone))) (max 1.0 (* 1e-07 (nth 3 zone))))) loops))
(defun
  rbcell:island-outline
  (zone / loops *rbcell-rbtk-last-error*)
  (if
    (= (length (cadr zone)) 1)
    (cadr zone)
    (progn
      (setq loops (vl-catch-all-apply (quote rbcell:island-trace) (list zone nil)))
      (if (vl-catch-all-error-p loops) (setq loops nil))
      (if
        (and (null loops) (<= (length (cadr zone)) 200))
        (progn
          (setq loops (vl-catch-all-apply (quote rbcell:island-trace) (list zone t)))
          (if (vl-catch-all-error-p loops) (setq loops nil))))
      loops)))
(defun rbcell:island-in-window (point box) (rbcell:rbz:within (trans (append point (quote (0.0))) 0 1) box))
(defun
  rbcell:island-read
  (settings / ss i data layer pt poly points texts meshes unsupported id)
  (setq ss (rbwf:ssget "_X" (quote ((0 . "TEXT,LWPOLYLINE") (410 . "Model")))) i 0 id 0)
  (repeat
    (if ss (sslength ss) 0)
    (setq data (rbwf:entget (ssname ss i) nil) i (1+ i) layer (cdr (assoc 8 data)))
    (cond
      ((and
          (= layer (car settings))
          (setq pt (rbcell:rbtk:anchor data))
          (rbcell:rbtf:number (rbcell:rbtf:text data)))
        (setq texts (cons pt texts)))
      ((and (= layer (cadr settings)) (= (cdr (assoc 0 data)) "LWPOLYLINE"))
        (setq id (1+ id))
        (if
          (setq poly (rbcell:rbtk:vertices data))
          (setq meshes (cons (list id poly (rbcell:rbtk:bounds poly)) meshes))
          (progn
            (setq points (mapcar (quote cdr) (vl-remove-if-not (quote (lambda (pair) (= (car pair) 10))) data)))
            (if points (setq unsupported (cons (list id nil (rbcell:rbtk:bounds points)) unsupported))))))))
  (list texts meshes unsupported))
(defun
  rbcell:island-collect
  (input box / tree unsupported point inside cell candidate occupied seeds unresolved uncertain)
  (setq tree (rbcell:rbtk:index (cadr input)) unsupported (rbcell:rbtk:index (nth 2 input)))
  (foreach
    point
    (car input)
    (setq
      inside
      (rbcell:island-in-window point box)
      cell
      (if (not (rbcell:rbtk:query point unsupported 0.001)) (rbcell:rbtk:associate point tree 0.001)))
    (cond
      (cell (setq occupied (cons cell occupied)) (if inside (setq seeds (cons cell seeds))))
      (t
        (if inside (setq unresolved (cons point unresolved)))
        (foreach
          candidate
          (rbcell:rbtk:query point tree 0.001)
          (if
            (not (eq (quote outside) (rbcell:rbtk:inside point (cadr candidate) 0.001)))
            (setq uncertain (cons (car candidate) uncertain)))))))
  (list (rbcell:rbtk:sorted occupied) (rbcell:rbtk:sorted seeds) unresolved (rbcell:rbtk:sorted uncertain)))
(defun
  rbcell:island-groups
  (meshes
    occupied
    seeds
    uncertain
    /
    tree
    filled
    selected
    doubts
    used
    overlaps
    seed
    mesh
    front
    here
    peer
    group
    open
    suspect
    unknown
    out)
  (setq
    filled
    (rbcell:rbtk:map (mapcar (quote (lambda (id) (cons id t))) occupied))
    selected
    (rbcell:rbtk:map (mapcar (quote (lambda (id) (cons id t))) seeds))
    doubts
    (rbcell:rbtk:map (mapcar (quote (lambda (id) (cons id t))) uncertain))
    meshes
    (vl-remove-if-not
      (quote (lambda (item) (or (rbcell:rbtk:get (car item) filled) (rbcell:rbtk:get (car item) doubts))))
      meshes)
    tree
    (rbcell:rbtk:index meshes)
    overlaps
    (rbcell:rbtk:map
      (mapcar
        (quote (lambda (id) (cons id t)))
        (rbcell:rbtk:sorted
          (rbcell:island-overlaps
            (vl-remove-if-not (quote (lambda (item) (rbcell:rbtk:get (car item) selected))) meshes))))))
  (foreach
    mesh
    (vl-sort meshes (quote (lambda (a b) (< (car a) (car b)))))
    (setq seed (car mesh))
    (if
      (and (rbcell:rbtk:get seed selected) (not (member seed used)))
      (progn
        (setq front (list mesh) group nil open nil suspect nil unknown nil used (cons seed used))
        (while
          front
          (setq here (car front) front (cdr front) group (cons (cadr here) group))
          (if (rbcell:rbtk:get (car here) overlaps) (setq suspect t))
          (if (rbcell:rbtk:get (car here) doubts) (setq unknown t))
          (foreach
            peer
            (rbcell:rb2:query (rbcell:island-near (nth 2 here)) tree)
            (if
              (and (not (member (car peer) used)) (rbcell:island-edge-touch (cadr here) (cadr peer)))
              (cond
                ((rbcell:rbtk:get (car peer) selected) (setq used (cons (car peer) used) front (cons peer front)))
                ((rbcell:rbtk:get (car peer) filled) (setq open t))
                (t (setq unknown t))))))
        (setq out (cons (list (reverse group) open suspect unknown) out)))))
  (reverse out))
(defun
  rbcell:island-preview
  (groups unresolved / group origin local poly area loops layer point geometry full cut review)
  (setq full 0 cut 0 review 0)
  (foreach
    group
    groups
    (setq
      origin
      (caar (car group))
      local
      (mapcar (quote (lambda (poly) (mapcar (quote (lambda (pt) (mapcar (quote -) pt origin))) poly))) (car group))
      area
      (apply (quote +) (mapcar (quote (lambda (poly) (abs (rbcell:rbtk:area poly)))) local))
      loops
      (if (not (nth 2 group)) (rbcell:island-outline (list 0 local nil area))))
    (cond
      ((or (null loops) (nth 3 group)) (setq review (1+ review)))
      ((cadr group) (setq cut (1+ cut)))
      (t (setq full (1+ full))))
    (setq layer (if (and loops (not (cadr group)) (not (nth 3 group))) "RBCELL-ISLAND" "RBCELL-ISLAND-CHECK"))
    (foreach
      poly
      (if loops loops local)
      (setq
        geometry
        (cons (rbcell:frame (mapcar (quote (lambda (pt) (mapcar (quote +) pt origin))) poly) layer) geometry))))
  (foreach
    point
    unresolved
    (setq
      geometry
      (cons
        (list
          (quote (0 . "CIRCLE"))
          (quote (100 . "AcDbEntity"))
          (quote (8 . "RBCELL-ISLAND-CHECK"))
          (quote (100 . "AcDbCircle"))
          (cons 10 (append point (quote (0.0))))
          (quote (40 . 150.0)))
        geometry)))
  (list (reverse geometry) full cut review))
(setq *rbcell-rbtk-config* (quote ((diameters . (8 10 12 14 16 18 20 22 25 28 32)))))
(defun
  rbcell:cap-edge-residue
  (piece cap / tail a b edge len pad found)
  (setq tail (append cap (list (car cap))))
  (while
    (and (cdr tail) (not found))
    (setq
      a
      (car tail)
      b
      (cadr tail)
      tail
      (cdr tail)
      edge
      (mapcar (quote -) b a)
      len
      (distance a b)
      pad
      (* 0.001 len))
    (if
      (and
        (> len 0.001)
        (vl-every
          (quote
            (lambda
              (point / delta projection)
              (setq
                delta
                (mapcar (quote -) point a)
                projection
                (+ (* (car delta) (car edge)) (* (cadr delta) (cadr edge))))
              (and (<= (- pad) projection (+ (* len len) pad)) (<= (abs (rbcell:rbtk:cross a b point)) pad))))
          piece))
      (setq found t)))
  found)
(defun
  rbcell:outside-caps
  (poly bounds cap-tree / origin local caps pieces)
  (setq caps (rbcell:rb2:polys bounds cap-tree))
  (if
    (null caps)
    (list poly)
    (progn
      (setq
        origin
        (car poly)
        local
        (mapcar (quote (lambda (pt) (mapcar (quote -) pt origin))) poly)
        caps
        (mapcar (quote (lambda (cap) (mapcar (quote (lambda (pt) (mapcar (quote -) pt origin))) cap))) caps)
        caps
        (vl-remove-if-not
          (quote (lambda (cap) (> (abs (rbcell:rbtk:area (rbcell:rbt:intersection local cap))) 1e-06)))
          caps)
        pieces
        (rbcell:rbt:clip-cts local caps))
      (mapcar
        (quote (lambda (piece) (mapcar (quote (lambda (pt) (mapcar (quote +) pt origin))) piece)))
        (vl-remove-if
          (quote (lambda (piece) (vl-some (quote (lambda (cap) (rbcell:cap-edge-residue piece cap))) caps)))
          pieces)))))
(defun
  rbcell:analyze
  (input
    p
    config
    /
    mesh-tree
    cap-tree
    assigned
    unresolved
    number
    handle
    number-map
    cell
    numbers
    peak
    pieces
    status
    need
    spec
    rows
    spacing
    allowed
    *rbcell-rbtk-config*)
  (setq
    spacing
    (rbcell:rb2:g (quote spacing) p)
    *rbcell-rbtk-config*
    (rbcell:rb2:put (quote spacings) (list spacing) config)
    allowed
    (rbcell:rbtk:allowed)
    mesh-tree
    (rbcell:rbtk:index (cadr input))
    cap-tree
    (rbcell:rb2:tree (nth 2 input)))
  (foreach
    number
    (car input)
    (if
      (setq handle (rbcell:rbtk:associate (nth 2 number) mesh-tree 0.001))
      (setq assigned (cons (list handle number) assigned))
      (setq unresolved (cons number unresolved))))
  (setq number-map (rbcell:rbtk:relations assigned))
  (foreach
    cell
    (cadr input)
    (if
      (setq numbers (rbcell:rbtk:get (car cell) number-map))
      (progn
        (setq peak (car numbers) spec nil)
        (foreach number (cdr numbers) (if (> (cadr number) (cadr peak)) (setq peak number)))
        (setq
          need
          (rbcell:rbt:project-residual (cadr peak) (rbcell:rb2:g (quote base) p) (rbcell:rb2:g (quote mode) p) nil)
          pieces
          (rbcell:outside-caps (cadr cell) (nth 2 cell) cap-tree))
        (cond
          ((null pieces) (setq status (quote cap)))
          ((vl-some (quote (lambda (n) (> (rbcell:rbtk:axis-delta (nth 3 n) (nth 3 peak)) 1e-06))) numbers)
            (setq status (quote conflict)))
          ((<= need 1e-08) (setq status (quote zero)))
          ((setq spec (rbcell:rbtk:choose (* 100.0 need) 1e-07 allowed)) (setq status (quote demand)))
          (t (setq status (quote over-limit))))
        (setq
          rows
          (cons
            (list
              (cons (quote mesh) (car cell))
              (cons (quote numbers) numbers)
              (cons (quote direction) (nth 3 peak))
              (cons (quote demand) need)
              (cons (quote pieces) pieces)
              (cons (quote status) status)
              (cons (quote spec) spec))
            rows)))))
  (list
    (cons (quote settings) p)
    (cons (quote cells) (reverse rows))
    (cons (quote unplaced) (reverse unresolved))
    (cons (quote skipped) (nth 4 input))))
(defun
  rbcell:frame
  (poly layer)
  (append
    (list
      (quote (0 . "LWPOLYLINE"))
      (quote (100 . "AcDbEntity"))
      (cons 8 layer)
      (quote (100 . "AcDbPolyline"))
      (cons 90 (length poly))
      (quote (70 . 1)))
    (mapcar (quote (lambda (pt) (cons 10 pt))) poly)))
(defun
  rbcell:mark
  (pt height label angle layer)
  (setq pt (append pt (quote (0.0))))
  (list
    (quote (0 . "TEXT"))
    (quote (100 . "AcDbEntity"))
    (cons 8 layer)
    (quote (100 . "AcDbText"))
    (cons 10 pt)
    (cons 40 height)
    (cons 1 label)
    (cons 50 angle)
    (quote (7 . "Standard"))
    (quote (72 . 1))
    (cons 11 pt)
    (quote (100 . "AcDbText"))
    (quote (73 . 2))))
(defun
  rbcell:label-point
  (poly / n center bottom pt)
  (setq
    n
    (float (length poly))
    center
    (list (/ (apply (quote +) (mapcar (quote car) poly)) n) (/ (apply (quote +) (mapcar (quote cadr) poly)) n))
    bottom
    (car poly))
  (foreach pt poly (if (< (cadr pt) (cadr bottom)) (setq bottom pt)))
  (mapcar (quote (lambda (a b) (+ (* a 0.65) (* b 0.35)))) center bottom))
(defun
  rbcell:piece-xdata
  (row settings / direction)
  (setq direction (rbcell:rb2:g (quote direction) row))
  (list
    (list
      -3
      (list
        "RBCELL"
        (quote (1000 . "CELL-AUDIT-1"))
        (quote (1000 . "GRID-DATA-1"))
        (cons 1000 (vl-symbol-name (rbcell:rb2:g (quote status) row)))
        (cons 1040 (rbcell:rb2:g (quote demand) row))
        (cons 1040 (rbcell:rb2:g (quote spacing) settings))
        (list 1013 (cos direction) (sin direction) 0.0)
        (cons 1000 (rbcell:rb2:g (quote text-layer) settings))))))
(defun
  rbcell:geometry
  (audit / rows row status spec layer label pieces poly primary box size item pt dxf)
  (setq rows (rbcell:rb2:g (quote cells) audit))
  (foreach
    row
    rows
    (setq status (rbcell:rb2:g (quote status) row))
    (if
      (member status (quote (demand conflict over-limit)))
      (progn
        (setq
          spec
          (rbcell:rb2:g (quote spec) row)
          pieces
          (rbcell:rb2:g (quote pieces) row)
          primary
          (car pieces)
          layer
          (if (eq status (quote demand)) "RBCELL-DEMAND" "RBCELL-CHECK")
          label
          (cond
            (spec (strcat "D" (itoa (car spec)) "@" (rtos (cadr spec) 2 2)))
            ((eq status (quote conflict)) "DIR?")
            (t "LIMIT!")))
        (foreach
          poly
          pieces
          (setq
            dxf
            (cons
              (append (rbcell:frame poly layer) (rbcell:piece-xdata row (rbcell:rb2:g (quote settings) audit)))
              dxf))
          (if
            (>
              (abs (rbcell:rbtk:area (mapcar (quote (lambda (pt) (mapcar (quote -) pt (car poly)))) poly)))
              (abs (rbcell:rbtk:area (mapcar (quote (lambda (pt) (mapcar (quote -) pt (car primary)))) primary))))
            (setq primary poly)))
        (setq
          box
          (rbcell:rbtk:bounds primary)
          size
          (min
            150.0
            (/ (min (- (nth 2 box) (car box)) (- (nth 3 box) (cadr box))) 5.0)
            (/ (- (nth 2 box) (car box)) (+ (strlen label) 1.0))))
        (if
          (> size 0.01)
          (setq
            dxf
            (cons
              (rbcell:mark
                (rbcell:label-point primary)
                size
                label
                (rbcell:rbtk:readable (rbcell:rb2:g (quote direction) row))
                layer)
              dxf))))))
  (foreach
    item
    (rbcell:rb2:g (quote unplaced) audit)
    (setq
      pt
      (nth 2 item)
      dxf
      (cons
        (list
          (quote (0 . "CIRCLE"))
          (quote (100 . "AcDbEntity"))
          (quote (8 . "RBCELL-CHECK"))
          (quote (100 . "AcDbCircle"))
          (cons 10 (append pt (quote (0.0))))
          (quote (40 . 150.0)))
        dxf)))
  (reverse dxf))
(defun
  rbcell:draw
  (geometry / item made attempt)
  (if
    geometry
    (progn
      (rbcell:rbt:need
        (and
          (rbcell:rbtio:ensure-layer "RBCELL-DEMAND" 4)
          (rbcell:rbtio:ensure-layer "RBCELL-CHECK" 30)
          (rbcell:rbtio:ensure-layer "RBCELL-ISLAND" 151)
          (rbcell:rbtio:ensure-layer "RBCELL-ISLAND-CHECK" 30)
          (or (rbwf:tblsearch "APPID" "RBCELL") (regapp "RBCELL")))
        "无法建立核对图层或标记。")
      (setq
        attempt
        (vl-catch-all-apply
          (quote
            (lambda
              ()
              (foreach
                item
                geometry
                (rbcell:rbt:need
                  (rbwf:entmake
                    (if (assoc -3 item) item (append item (quote ((-3 ("RBCELL" (1000 . "CELL-AUDIT-1"))))))))
                  "核对图元写入失败。")
                (setq made (cons (entlast) made)))))
          nil))
      (if
        (vl-catch-all-error-p attempt)
        (progn (foreach item made (entdel item)) (rbcell:rbt:need nil "绘制核对标记失败，本次标记已清除。")))))
  made)
(defun
  rbcell:report
  (audit / rows row item counts status prior count)
  (setq rows (rbcell:rb2:g (quote cells) audit))
  (foreach
    row
    rows
    (setq status (rbcell:rb2:g (quote status) row) prior (assoc status counts))
    (if
      prior
      (setq counts (subst (cons status (1+ (cdr prior))) prior counts))
      (setq counts (cons (cons status 1) counts))))
  (princ (strcat "\n逐格核对：" (itoa (length rows)) "格有数字。"))
  (foreach
    item
    (quote ((demand . "建议配筋") (zero . "零需求") (cap . "承台内") (over-limit . "规格超限") (conflict . "方向冲突")))
    (setq count (cdr (assoc (car item) counts)))
    (if count (princ (strcat " " (cdr item) (itoa count) "格。"))))
  (princ (strcat "\n未能唯一落格：" (itoa (length (rbcell:rb2:g (quote unplaced) audit))) "个数字，位置用橙圈标记。"))
  (if
    (> (rbcell:rb2:g (quote skipped) audit) 0)
    (princ (strcat " 已跳过非数字或负值文字" (itoa (rbcell:rb2:g (quote skipped) audit)) "个。")))
  (princ))
(defun
  rbcell:literal-layer
  (layer / char start position)
  (foreach
    char
    (quote ("`" "*" "?" "~" "[" "]" "#" "@" "." ","))
    (setq start 0)
    (while
      (setq position (vl-string-search char layer start))
      (setq layer (vl-string-subst (strcat "`" char) char layer position) start (+ position 2))))
  layer)
(defun
  rbcell:pick-cap-layers
  (excluded / picked index data layer layers)
  (princ "\n点选或框选承台轮廓。选中的对象会高亮，空格或回车确认。")
  (setq
    picked
    (ssget
      (append
        (quote
          ((0 . "LWPOLYLINE")
            (410 . "Model")
            (-4 . "&=")
            (70 . 1)
            (-4 . "<NOT")
            (-4 . "<OR")
            (-3 ("RBWF"))
            (-3 ("RBCELL"))))
        (mapcar (quote (lambda (layer) (cons 8 (rbcell:literal-layer layer)))) excluded)
        (quote ((-4 . "OR>") (-4 . "NOT>")))))
    index
    0)
  (repeat
    (if picked (sslength picked) 0)
    (setq data (rbwf:entget (ssname picked index) nil) index (1+ index) layer (cdr (assoc 8 data)))
    (cond
      ((member (strcase layer) excluded))
      ((not (rbcell:rbtk:vertices data)) (princ (strcat "\n已略过图层「" layer "」上不支持的轮廓。")))
      ((not (member layer layers)) (setq layers (cons layer layers)))))
  (reverse layers))
(defun
  rbcell:enter-cap-layers
  (excluded / input record layer layers)
  (while
    (and (setq input (getstring t "\n输入承台图层名，直接回车确认：")) (/= input ""))
    (cond
      ((not (setq record (rbwf:tblsearch "LAYER" input))) (princ "\n未找到这个图层。"))
      ((member (strcase (setq layer (cdr (assoc 2 record)))) excluded) (princ "\n计算网格和数字图层不能选为承台图层。"))
      ((not (member layer layers)) (setq layers (cons layer layers)) (princ (strcat "\n已添加承台图层：" layer)))))
  (reverse layers))
(defun
  rbcell:cap-layer-selection
  (mode mesh-layer text-layer / excluded layers layer)
  (setq
    excluded
    (mapcar (quote strcase) (list mesh-layer text-layer))
    layers
    (if (= mode "P") (rbcell:pick-cap-layers excluded) (rbcell:enter-cap-layers excluded)))
  (rbcell:rbt:need layers "未选承台图层。需要跳过承台时，请在承台边界选择 N。")
  (princ (strcat "\n已确认 " (itoa (length layers)) " 个承台图层："))
  (foreach layer layers (princ (strcat "\n  " layer)))
  layers)
(defun
  rbwf01:settings
  (box / en data text-layer mesh-layer mode unit base diameter interval spacing cap-mode cap-layers)
  (setq en (car (entsel "\n点框内一个计算数字：")) data (if en (rbwf:entget en nil)))
  (rbcell:rbt:need
    (and
      data
      (= (cdr (assoc 0 data)) "TEXT")
      (rbcell:rbtf:number (rbcell:rbtf:text data))
      (rbcell:rbz:within (rbcell:rbtk:anchor data) box))
    "请选择框内纯数字TEXT。")
  (setq text-layer (cdr (assoc 8 data)) en (car (entsel "\n点框内一个计算网格的边：")) data (if en (rbwf:entget en nil)))
  (rbcell:rbt:need (and data (rbcell:rbtk:vertices data) (rbcell:rbtio:mesh-near data box)) "请选择框内闭合三角形或四边形网格。")
  (setq mesh-layer (cdr (assoc 8 data)) base 0.0)
  (initget "T R")
  (setq mode (if (= (rbwf:getkword "\n数字含义 [总需求T/附加差值R]<R>：") "T") "Total" "Residual"))
  (initget "C M")
  (setq unit (if (= (rbwf:getkword "\n面积单位 [平方厘米每米C/平方毫米每米M]<C>：") "M") "MM2" "CM2"))
  (if
    (= mode "Total")
    (progn
      (initget 7)
      (setq diameter (rbwf:getreal "\n通长筋直径(mm)："))
      (initget 7)
      (setq interval (rbwf:getreal "\n通长筋间距(mm)："))
      (setq base (/ (rbcell:rbtk:bar-area diameter interval) 100.0))))
  (initget 6)
  (setq spacing (rbwf:getreal (strcat "\n附加筋间距(mm)<" (rtos (if interval interval 160.0) 2 3) ">：")))
  (initget "A P L N")
  (setq cap-mode (rbwf:getkword "\n承台边界 [自动识别A/选图层P/输层名L/不设N]<A>："))
  (if
    (member cap-mode (quote ("P" "L")))
    (setq cap-layers (rbcell:cap-layer-selection cap-mode mesh-layer text-layer) cap-mode "P"))
  (list
    (cons (quote text-layer) text-layer)
    (cons (quote mesh-layer) mesh-layer)
    (cons (quote mode) mode)
    (cons (quote unit) unit)
    (cons (quote base) base)
    (cons (quote spacing) (if spacing spacing (if interval interval 160.0)))
    (cons (quote ct-mode) (if cap-mode cap-mode "A"))
    (cons (quote ct-layers) cap-layers)))
(defun
  rbcell:islands
  (settings window audit / input selection groups placed-diagnostics)
  (setq
    input
    (rbcell:island-read
      (list (rbcell:rb2:g (quote text-layer) settings) (rbcell:rb2:g (quote mesh-layer) settings)))
    selection
    (rbcell:island-collect input window)
    groups
    (rbcell:island-groups (cadr input) (car selection) (cadr selection) (nth 3 selection))
    placed-diagnostics
    (mapcar (quote (lambda (number) (nth 2 number))) (rbcell:rb2:g (quote unplaced) audit)))
  (rbcell:island-preview
    groups
    (vl-remove-if (quote (lambda (point) (member point placed-diagnostics))) (nth 2 selection))))
(defun
  rbwf01:entry
  (/ *error* a b window box p choice input audit geometry islands *rbcell-rbtk-last-error* *rbcell-rbt-mesh-layer*)
  (defun
    *error*
    (msg)
    (princ (strcat "\n逐格核对停止：" (if *rbcell-rbtk-last-error* *rbcell-rbtk-last-error* msg)))
    (princ))
  (rbcell:rbt:need (> (getvar "CVPORT") 1) "请在模型空间使用。")
  (setq a (rbwf:getpoint "\n框选计算图，第一个角点："))
  (rbcell:rbt:need a "已取消。")
  (setq b (rbwf:getcorner a "\n对角点："))
  (rbcell:rbt:need b "已取消。")
  (setq
    window
    (rbcell:rbtk:bounds (list a b))
    box
    (rbcell:rbtk:bounds
      (mapcar
        (quote (lambda (point) (trans point 1 0)))
        (list a b (list (car a) (cadr b)) (list (car b) (cadr a)))))
    p
    *rbcell-settings*)
  (rbcell:rbt:need (and (> (nth 2 window) (car window)) (> (nth 3 window) (cadr window))) "请框出有面积的范围。")
  (if
    p
    (progn
      (princ
        (strcat
          "\n已存条件："
          (if (= (rbcell:rb2:g (quote mode) p) "Total") "总需求扣通长" "附加差值")
          "，单位 "
          (rbcell:rb2:g (quote unit) p)
          "，附加筋间距 "
          (rtos (rbcell:rb2:g (quote spacing) p) 2 2)
          " mm。"))
      (initget "K C")
      (setq choice (rbwf:getkword "\n沿用K/重设C [K/C]<K>："))))
  (if (or (null p) (= choice "C")) (setq p (rbcell:settings box)))
  (setq
    input
    (rbcell:rb2:read box p)
    input
    (cons
      (vl-remove-if-not (quote (lambda (number) (rbcell:island-in-window (nth 2 number) window))) (car input))
      (cdr input)))
  (rbcell:rbt:need (car input) "框内没有可核对的计算数字。")
  (setq
    audit
    (rbcell:analyze input p *rbcell-rbtk-config*)
    islands
    (rbcell:islands p window audit)
    geometry
    (rbcell:geometry audit))
  (rbcell:draw (append (car islands) geometry))
  (princ
    (strcat
      "\n完整孤岛 "
      (itoa (cadr islands))
      " 片，连到框外 "
      (itoa (nth 2 islands))
      " 片，轮廓待核 "
      (itoa (nth 3 islands))
      " 片。"))
  (setq *rbcell-settings* p *rbcell-last* audit)
  (rbcell:report audit)
  (if geometry (princ "\n蓝色为孤岛，青色为逐格建议，橙色为待核。下一步运行RBZONE。RBCELLCLEAR可清除本步预览。"))
  (princ))
(defun
  c:rbcellclear
  (/ ss i en data marked erased attempt)
  (setq
    ss
    (rbwf:ssget
      "_X"
      (quote
        ((8 . "RBCELL-DEMAND,RBCELL-CHECK,RBCELL-ISLAND,RBCELL-ISLAND-CHECK") (410 . "Model") (-3 ("RBCELL")))))
    i
    0)
  (repeat
    (if ss (sslength ss) 0)
    (setq en (ssname ss i) i (1+ i) data (rbwf:entget en (quote ("RBCELL"))))
    (if (equal (cdr (assoc 1000 (cdadr (assoc -3 data)))) "CELL-AUDIT-1") (setq marked (cons en marked))))
  (cond
    ((null marked) (princ "\n本图没有逐格核对标记。"))
    ((vl-some (quote (lambda (en) (rbcell:rbtf:locked (cdr (assoc 8 (rbwf:entget en nil)))))) marked)
      (princ "\n请先解锁逐格核对图层。"))
    (t
      (setq
        attempt
        (vl-catch-all-apply
          (quote (lambda () (foreach en marked (if (entdel en) (setq erased (cons en erased)) (exit)))))
          nil))
      (if
        (vl-catch-all-error-p attempt)
        (progn (foreach en erased (entdel en)) (princ "\n清除失败，本图核对标记已恢复。"))
        (progn (setq *rbcell-last* nil) (princ (strcat "\n已清除孤岛与逐格核对标记" (itoa (length erased)) "个。"))))))
  (princ))
(princ "\n已加载01：孤岛识别与逐格需求核对。命令 RBCELL。")
(princ)
(defun c:rbcell () (rbwf:run "01" 'rbwf01:entry))
(defun rbcell:settings (box / settings)
  (setq settings (rbwf01:settings box))
  (rbwf:basic-settings settings))

(princ "\n第01步已加载，共用本组条件，已修复中文条件保存。RBVIEW查看，RBSTEPSET重设阈值。")
(princ)