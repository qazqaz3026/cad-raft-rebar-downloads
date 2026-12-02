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

(defun rbzone:rb2:g (k p) (cdr (assoc k p)))
(defun rbzone:rb2:put (k v p) (if (assoc k p) (subst (cons k v) (assoc k p) p) (cons (cons k v) p)))
(defun
  rbzone:rb2:query
  (box tree / out cell)
  (if
    (and tree (rbzone:rbt:bounds-overlap box (car tree)))
    (if
      (cadr tree)
      (progn
        (foreach cell (cadr tree) (if (rbzone:rbt:bounds-overlap box (nth 2 cell)) (setq out (cons cell out))))
        out)
      (append (rbzone:rb2:query box (nth 2 tree)) (rbzone:rb2:query box (nth 3 tree))))))
(defun
  rbzone:rbt:bounds-overlap
  (a b)
  (and (< (car a) (nth 2 b)) (< (car b) (nth 2 a)) (< (cadr a) (nth 3 b)) (< (cadr b) (nth 3 a))))
(defun
  rbzone:rbt:clean-poly
  (ps / result p)
  (foreach p ps (if (or (null result) (> (distance p (car result)) 1e-05)) (setq result (cons p result))))
  (setq result (reverse result))
  (if
    (and (> (length result) 1) (< (distance (car result) (last result)) 1e-05))
    (setq result (reverse (cdr (reverse result)))))
  (if (and (>= (length result) 3) (> (abs (rbzone:rbtk:area result)) 0.0001)) result))
(defun
  rbzone:rbt:conform
  (polys / allpoints points item p tail a b len2 ratio candidates q vertices)
  (foreach item polys (foreach p (cadr item) (setq allpoints (cons p allpoints))))
  (setq allpoints (rbzone:rbtk:sorted allpoints))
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
                (<= (abs (rbzone:rbtk:cross a b p)) (* 0.001 (sqrt len2))))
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
      (cons (list (car item) vertices (rbzone:rbtk:bounds vertices)) points)))
  (reverse points))
(defun
  rbzone:rbt:half
  (ps a b sign / out prev dp dc curr ratio hit)
  (if
    ps
    (progn
      (setq prev (last ps) dp (* sign (rbzone:rbtk:cross a b prev)))
      (foreach
        curr
        ps
        (setq dc (* sign (rbzone:rbtk:cross a b curr)))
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
      (rbzone:rbt:clean-poly (reverse out)))))
(defun
  rbzone:rbt:intersection
  (subject clip / tail remaining)
  (if (< (rbzone:rbtk:area clip) 0.0) (setq clip (reverse clip)))
  (setq remaining subject tail (append clip (list (car clip))))
  (while
    (and remaining (cdr tail))
    (setq remaining (rbzone:rbt:half remaining (car tail) (cadr tail) 1.0) tail (cdr tail)))
  remaining)
(defun rbzone:rbt:need (test message) (if (not test) (rbzone:rbtk:fail message)))
(defun
  rbzone:rbtf:locked
  (layer / data)
  (setq data (rbwf:tblsearch "LAYER" layer))
  (or (null data) (/= 0 (logand 4 (cdr (assoc 70 data))))))
(defun
  rbzone:rbtf:number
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
  rbzone:rbtf:text
  (data / result pair)
  (setq result "")
  (foreach pair data (if (member (car pair) (quote (1 3))) (setq result (strcat result (cdr pair)))))
  result)
(defun
  rbzone:rbtio:ensure-layer
  (name color)
  (if
    (rbwf:tblsearch "LAYER" name)
    (not (rbzone:rbtf:locked name))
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
  rbzone:rbtk:allowed
  (/ dia spacing result)
  (foreach
    dia
    (rbzone:rbtk:cfg (quote diameters))
    (foreach
      spacing
      (rbzone:rbtk:cfg (quote spacings))
      (setq result (cons (list (rbzone:rbtk:bar-area dia spacing) dia spacing) result))))
  (vl-sort
    result
    (quote
      (lambda (a b) (rbzone:rbtk:less (list (car a) (cadr a) (- (caddr a))) (list (car b) (cadr b) (- (caddr b))))))))
(defun
  rbzone:rbtk:anchor
  (data / h v p)
  (setq h (if (assoc 72 data) (cdr (assoc 72 data)) 0) v (if (assoc 73 data) (cdr (assoc 73 data)) 0))
  (if
    (and (= (cdr (assoc 0 data)) "TEXT") (rbzone:rbtk:xy data) (not (member h (quote (3 5)))))
    (progn
      (setq p (cdr (assoc (if (or (/= h 0) (/= v 0)) 11 10) data)))
      (if (and p (or (< (length p) 3) (< (abs (caddr p)) 1e-06))) (list (car p) (cadr p))))))
(defun rbzone:rbtk:angle-key (angle) (rbzone:rbtk:round-even (/ (rbzone:rbtk:axis-angle angle) 1e-06)))
(defun
  rbzone:rbtk:area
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
  rbzone:rbtk:axis-angle
  (angle)
  (setq angle (rem angle pi))
  (if (< angle 0.0) (setq angle (+ angle pi)))
  (if (< (min angle (- pi angle)) 1e-10) 0.0 angle))
(defun rbzone:rbtk:bar-area (diameter spacing) (/ (* (/ (* pi (* diameter diameter)) 4.0) 1000.0) spacing))
(defun
  rbzone:rbtk:boundary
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
    (rbzone:rbtk:sorted handles)
    (setq vertices (rbzone:rbtk:get handle polygons))
    (if (< (rbzone:rbtk:area vertices) 0) (setq vertices (reverse vertices)))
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
        (rbzone:rbtk:pkey a tol)
        kb
        (rbzone:rbtk:pkey b tol)
        coordinates
        (cons (list ka counter a) (cons (list kb (1+ counter) b) coordinates))
        counter
        (+ counter 2)
        edges
        (cons (list (if (rbzone:rbtk:less ka kb) (list ka kb) (list kb ka)) handle ka kb) edges))))
  (setq ordered (rbzone:rbtk:sorted coordinates))
  (while
    ordered
    (setq key (caar ordered) coords (cons (cons key (caddar ordered)) coords))
    (while (and ordered (equal key (caar ordered))) (setq ordered (cdr ordered))))
  (setq coords (rbzone:rbtk:map coords) ordered (rbzone:rbtk:sorted edges))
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
      (t (rbzone:rbtk:fail "网格边重复或重叠，无法生成可靠边界。"))))
  (setq pending (rbzone:rbtk:sorted pending))
  (foreach edge pending (setq outpairs (cons edge outpairs) inpairs (cons (reverse edge) inpairs)))
  (setq outgoing (rbzone:rbtk:relations outpairs) incoming (rbzone:rbtk:relations inpairs))
  (foreach
    edge
    pending
    (setq ka (car edge) kb (cadr edge))
    (if
      (/= (length (rbzone:rbtk:get ka outgoing)) (length (rbzone:rbtk:get ka incoming)))
      (rbzone:rbtk:fail "网格边界不平衡，请检查网格是否连续。"))
    (setq
      a
      (rbzone:rbtk:get ka coords)
      b
      (rbzone:rbtk:get kb coords)
      reverse-angle
      (atan (- (cadr a) (cadr b)) (- (car a) (car b)))
      best
      nil
      best-delta
      nil)
    (foreach
      candidate
      (rbzone:rbtk:get kb outgoing)
      (setq
        a
        (rbzone:rbtk:get candidate coords)
        delta
        (rem (- reverse-angle (atan (- (cadr a) (cadr b)) (- (car a) (car b)))) (* 2.0 pi)))
      (if (< delta 0) (setq delta (+ delta (* 2.0 pi))))
      (if
        (or (null best) (< delta best-delta) (and (= delta best-delta) (rbzone:rbtk:less candidate best)))
        (setq best candidate best-delta delta)))
    (setq successor (list kb best) successors (cons (cons edge successor) successors) used (cons successor used)))
  (if (/= (length (rbzone:rbtk:sorted used)) (length pending)) (rbzone:rbtk:fail "网格边界存在交叉或不连续，未绘图。"))
  (setq tree (rbzone:rbtk:map successors))
  (while
    pending
    (setq start (car pending) current start walk nil count 0)
    (while
      (or (= count 0) (not (equal current start)))
      (if (not (member current pending)) (rbzone:rbtk:fail "网格边界未闭合，未绘图。"))
      (setq
        walk
        (cons (car current) walk)
        pending
        (vl-remove current pending)
        current
        (rbzone:rbtk:get current tree)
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
            (mapcar (quote (lambda (k) (rbzone:rbtk:get k coords))) part)
            stack
            hit)
          (if
            (or (< (length points) 3) (< (abs (rbzone:rbtk:area points)) (* tol tol)))
            (rbzone:rbtk:fail "网格边界退化，未绘图。"))
          (setq loops (cons points loops)))
        (setq stack (cons key stack)))))
  (reverse loops))
(defun
  rbzone:rbtk:bounds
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
  rbzone:rbtk:box-union
  (a b)
  (if a (list (min (car a) (car b)) (min (cadr a) (cadr b)) (max (nth 2 a) (nth 2 b)) (max (nth 3 a) (nth 3 b))) b))
(defun rbzone:rbtk:cfg (key) (cdr (assoc key *rbzone-rbtk-config*)))
(defun
  rbzone:rbtk:choose
  (deficit epsilon allowed / found)
  (while
    (and allowed (null found))
    (if (>= (+ (caar allowed) epsilon) deficit) (setq found (cdar allowed)))
    (setq allowed (cdr allowed)))
  found)
(defun
  rbzone:rbtk:cross
  (a b c)
  (- (* (- (car b) (car a)) (- (cadr c) (cadr b))) (* (- (cadr b) (cadr a)) (- (car c) (car b)))))
(defun rbzone:rbtk:drop (n items) (repeat n (setq items (cdr items))) items)
(defun rbzone:rbtk:fail (message) (setq *rbwf-last-error* message) (setq *rbzone-rbtk-last-error* message) (exit))
(defun
  rbzone:rbtk:get
  (key tree / found result entry)
  (while
    (and tree (not found))
    (setq entry (car tree))
    (cond
      ((equal key (car entry)) (setq result (cdr entry) found t))
      ((rbzone:rbtk:less key (car entry)) (setq tree (cadr tree)))
      (t (setq tree (caddr tree)))))
  result)
(defun
  rbzone:rbtk:index
  (cells / box cell axis ordered half left right)
  (foreach cell cells (setq box (rbzone:rbtk:box-union box (nth 2 cell))))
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
        (rbzone:rbtk:index (rbzone:rbtk:take half ordered))
        right
        (rbzone:rbtk:index (rbzone:rbtk:drop half ordered)))
      (list box nil left right))))
(defun
  rbzone:rbtk:inside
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
  rbzone:rbtk:less
  (a b)
  (cond
    ((equal a b) nil)
    ((and (listp a) (listp b))
      (while (and a b (equal (car a) (car b))) (setq a (cdr a) b (cdr b)))
      (cond ((null a) (not (null b))) ((null b) nil) (t (rbzone:rbtk:less (car a) (car b)))))
    (t (< a b))))
(defun
  rbzone:rbtk:local-points
  (points origin angle / c s x y out p)
  (setq c (cos angle) s (sin angle))
  (foreach
    p
    points
    (setq
      x
      (- (car p) (car origin))
      y
      (- (cadr p) (cadr origin))
      out
      (cons (list (+ (* c x) (* s y)) (+ (- (* s x)) (* c y))) out)))
  (reverse out))
(defun
  rbzone:rbtk:map
  (entries / *rbzone-rbtk-map-tail*)
  (setq *rbzone-rbtk-map-tail* (vl-sort entries (quote (lambda (a b) (rbzone:rbtk:less (car a) (car b))))))
  (rbzone:rbtk:map-count (length *rbzone-rbtk-map-tail*)))
(defun
  rbzone:rbtk:map-count
  (n / left entry right half)
  (if
    (> n 0)
    (progn
      (setq
        half
        (fix (/ n 2))
        left
        (rbzone:rbtk:map-count half)
        entry
        (car *rbzone-rbtk-map-tail*)
        *rbzone-rbtk-map-tail*
        (cdr *rbzone-rbtk-map-tail*)
        right
        (rbzone:rbtk:map-count (- n half 1)))
      (list entry left right))))
(defun
  rbzone:rbtk:pkey
  (p tol)
  (list (rbzone:rbtk:round-even (/ (car p) tol)) (rbzone:rbtk:round-even (/ (cadr p) tol))))
(defun
  rbzone:rbtk:readable
  (angle)
  (setq angle (rem angle (* 2.0 pi)))
  (if (< angle 0) (setq angle (+ angle (* 2.0 pi))))
  (if (and (> angle (/ pi 2.0)) (<= angle (* pi 1.5))) (rem (+ angle pi) (* 2.0 pi)) angle))
(defun
  rbzone:rbtk:relations
  (pairs / ordered key vals entries pair)
  (setq ordered (rbzone:rbtk:sorted pairs))
  (while
    ordered
    (setq key (caar ordered) vals nil)
    (while (and ordered (equal key (caar ordered))) (setq vals (cons (cadar ordered) vals) ordered (cdr ordered)))
    (setq entries (cons (cons key (reverse vals)) entries)))
  (rbzone:rbtk:map entries))
(defun
  rbzone:rbtk:round-even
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
(defun rbzone:rbtk:sorted (items) (vl-sort items (quote rbzone:rbtk:less)))
(defun
  rbzone:rbtk:take
  (n items / out)
  (repeat n (setq out (cons (car items) out) items (cdr items)))
  (reverse out))
(defun
  rbzone:rbtk:world-point
  (p origin angle)
  (list
    (+ (car origin) (* (cos angle) (car p)) (- (* (sin angle) (cadr p))))
    (+ (cadr origin) (* (sin angle) (car p)) (* (cos angle) (cadr p)))))
(defun
  rbzone:rbtk:xy
  (data / normal)
  (setq normal (cdr (assoc 210 data)))
  (or (null normal) (equal normal (quote (0.0 0.0 1.0)) 1e-09)))
(defun
  rbzone:rbz:within
  (point box)
  (and box (<= (car box) (car point) (nth 2 box)) (<= (cadr box) (cadr point) (nth 3 box))))
(defun
  rbzone:frame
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
  rbzone:mark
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
  rbzone:label-point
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
(setq *rbzone-rbtk-config* (quote ((diameters . (8 10 12 14 16 18 20 22 25 28 32)))))
(defun rbzone:near (box) (list (- (car box) 0.01) (- (cadr box) 0.01) (+ (nth 2 box) 0.01) (+ (nth 3 box) 0.01)))
(defun rbzone:span (box axis) (- (nth (+ axis 2) box) (nth axis box)))
(defun rbzone:overlap (a b axis) (- (min (nth (+ axis 2) a) (nth (+ axis 2) b)) (max (nth axis a) (nth axis b))))
(defun
  rbzone:edge-touch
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
          (<= (abs (rbzone:rbtk:cross p q u)) (* tol (distance p q)))
          (<= (abs (rbzone:rbtk:cross p q v)) (* tol (distance p q))))
        (setq shared t))))
  shared)
(defun
  rbzone:spec-options
  (spacing config / *rbzone-rbtk-config*)
  (setq *rbzone-rbtk-config* (rbzone:rb2:put (quote spacings) (list spacing) config))
  (rbzone:rbtk:allowed))
(defun
  rbzone:lower-first
  (a b)
  (if
    (= (nth 5 a) (nth 5 b))
    (rbzone:rbtk:less (list (nth 2 a) (car a)) (list (nth 2 b) (car b)))
    (< (nth 5 a) (nth 5 b))))
(defun
  rbzone:visited
  (id lo hi node / mid)
  (if
    node
    (if
      (= lo hi)
      t
      (progn
        (setq mid (+ lo (fix (/ (- hi lo) 2))))
        (if (<= id mid) (rbzone:visited id lo mid (car node)) (rbzone:visited id (1+ mid) hi (cdr node)))))))
(defun
  rbzone:visit
  (id lo hi node / mid)
  (if
    (= lo hi)
    t
    (progn
      (setq mid (+ lo (fix (/ (- hi lo) 2))))
      (if
        (<= id mid)
        (cons (rbzone:visit id lo mid (car node)) (cdr node))
        (cons (car node) (rbzone:visit id (1+ mid) hi (cdr node)))))))
(defun
  rbzone:components
  (zones last-id spread / tree used out seed front current peer pieces bounds area low high)
  (setq tree (rbzone:rbtk:index zones))
  (foreach
    seed
    (vl-sort zones (quote rbzone:lower-first))
    (if
      (not (rbzone:visited (car seed) 1 last-id used))
      (progn
        (setq
          used
          (rbzone:visit (car seed) 1 last-id used)
          front
          (list seed)
          pieces
          nil
          bounds
          nil
          area
          0.0
          low
          (nth 4 seed)
          high
          (nth 5 seed))
        (while
          front
          (setq
            current
            (car front)
            front
            (cdr front)
            pieces
            (cons (caadr current) pieces)
            bounds
            (rbzone:rbtk:box-union bounds (nth 2 current))
            area
            (+ area (nth 3 current))
            low
            (min low (nth 4 current))
            high
            (max high (nth 5 current)))
          (foreach
            peer
            (rbzone:rb2:query (rbzone:near (nth 2 current)) tree)
            (if
              (and
                (<= (- (nth 5 peer) (nth 5 seed)) (+ spread 1e-08))
                (not (rbzone:visited (car peer) 1 last-id used))
                (rbzone:edge-touch (caadr current) (caadr peer)))
              (setq used (rbzone:visit (car peer) 1 last-id used) front (cons peer front)))))
        (setq out (cons (list (car seed) (reverse pieces) bounds area low high) out)))))
  (reverse out))
(defun
  rbzone:overlaps
  (atoms / tree a b origin pa pb hits)
  (setq tree (rbzone:rbtk:index atoms))
  (foreach
    a
    atoms
    (foreach
      b
      (rbzone:rb2:query (nth 2 a) tree)
      (if
        (and
          (> (car b) (car a))
          (> (rbzone:overlap (nth 2 a) (nth 2 b) 0) 0.0)
          (> (rbzone:overlap (nth 2 a) (nth 2 b) 1) 0.0))
        (progn
          (setq
            origin
            (caadr a)
            pa
            (mapcar (quote (lambda (p) (mapcar (quote -) p origin))) (cadr a))
            pb
            (mapcar (quote (lambda (p) (mapcar (quote -) p origin))) (cadr b)))
          (if
            (> (abs (rbzone:rbtk:area (rbzone:rbt:intersection pa pb))) 0.01)
            (setq hits (cons (car a) (cons (car b) hits))))))))
  hits)
(defun
  rbzone:ordered-keys
  (tree tail)
  (if tree (rbzone:ordered-keys (cadr tree) (cons (caar tree) (rbzone:ordered-keys (caddr tree) tail))) tail))
(defun
  rbzone:plan
  (audit spread / row id atoms atom poly demand angle bad excluded entries item tree part origin zones out blocked)
  (setq id 0 blocked 0)
  (foreach
    row
    (rbzone:rb2:g (quote cells) audit)
    (cond
      ((eq (rbzone:rb2:g (quote status) row) (quote demand))
        (setq demand (rbzone:rb2:g (quote demand) row) angle (rbzone:rb2:g (quote direction) row))
        (foreach
          poly
          (rbzone:rb2:g (quote pieces) row)
          (setq
            id
            (1+ id)
            atoms
            (cons (list id poly (rbzone:rbtk:bounds poly) demand angle (rbzone:rb2:g (quote island) row)) atoms))))
      ((member (rbzone:rb2:g (quote status) row) (quote (over-limit conflict))) (setq blocked (1+ blocked)))))
  (setq bad (rbzone:overlaps atoms))
  (foreach
    atom
    atoms
    (if
      (member (car atom) bad)
      (setq excluded (cons (cadr atom) excluded))
      (setq
        entries
        (cons (list (list (if (nth 5 atom) (nth 5 atom) 0) (rbzone:rbtk:angle-key (nth 4 atom))) atom) entries))))
  (setq tree (rbzone:rbtk:relations entries))
  (foreach
    item
    (rbzone:ordered-keys tree nil)
    (setq part (rbzone:rbtk:get item tree) origin (caadar part) angle (nth 4 (car part)) zones nil)
    (foreach
      atom
      part
      (setq
        poly
        (rbzone:rbtk:local-points (cadr atom) origin angle)
        demand
        (nth 3 atom)
        zones
        (cons
          (list (car atom) (list poly) (rbzone:rbtk:bounds poly) (abs (rbzone:rbtk:area poly)) demand demand)
          zones)))
    (setq out (cons (list origin angle (rbzone:components zones id spread)) out)))
  (list (reverse out) excluded (+ blocked (length (rbzone:rb2:g (quote unplaced) audit)))))
(defun
  rbzone:trace
  (zone conform / members id poly indexed loops area outer)
  (setq members (cadr zone) id 0 area 0.0 outer 0)
  (foreach poly members (setq id (1+ id) indexed (cons (list id poly (rbzone:rbtk:bounds poly)) indexed)))
  (if conform (setq indexed (rbzone:rbt:conform indexed)))
  (setq
    loops
    (rbzone:rbtk:boundary
      (mapcar (quote car) indexed)
      (rbzone:rbtk:map (mapcar (quote (lambda (item) (cons (car item) (cadr item)))) indexed))
      0.001))
  (foreach
    poly
    loops
    (setq area (+ area (rbzone:rbtk:area poly)))
    (if (> (rbzone:rbtk:area poly) 0.0) (setq outer (1+ outer))))
  (if (and (= outer 1) (<= (abs (- area (nth 3 zone))) (max 1.0 (* 1e-07 (nth 3 zone))))) loops))
(defun
  rbzone:outline
  (zone / loops *rbzone-rbtk-last-error*)
  (if
    (= (length (cadr zone)) 1)
    (cadr zone)
    (progn
      (setq loops (vl-catch-all-apply (quote rbzone:trace) (list zone nil)))
      (if (vl-catch-all-error-p loops) (setq loops nil))
      (if
        (and (null loops) (<= (length (cadr zone)) 200))
        (progn
          (setq loops (vl-catch-all-apply (quote rbzone:trace) (list zone t)))
          (if (vl-catch-all-error-p loops) (setq loops nil))))
      loops)))
(defun
  rbzone:split-edges
  (members / id nodes poly point tree out split tail a b edge len t0 pts entry)
  (setq id 0)
  (foreach
    poly
    members
    (foreach point poly (setq id (1+ id) nodes (cons (list id point (rbzone:rbtk:bounds (list point))) nodes))))
  (setq tree (rbzone:rbtk:index nodes))
  (foreach
    poly
    members
    (setq split nil tail (append poly (list (car poly))))
    (while
      (cdr tail)
      (setq a (car tail) b (cadr tail) tail (cdr tail) edge (mapcar (quote -) b a) len (distance a b) pts nil)
      (if
        (> len 0.001)
        (foreach
          entry
          (rbzone:rb2:query (rbzone:near (rbzone:rbtk:bounds (list a b))) tree)
          (setq
            point
            (cadr entry)
            t0
            (/ (+ (* (car edge) (- (car point) (car a))) (* (cadr edge) (- (cadr point) (cadr a)))) len))
          (if
            (and (> t0 0.001) (< t0 (- len 0.001)) (<= (abs (rbzone:rbtk:cross a b point)) (* 0.001 len)))
            (setq pts (cons (list t0 point) pts)))))
      (setq split (cons a split))
      (foreach
        entry
        (rbzone:rbtk:sorted pts)
        (if (> (distance (cadr entry) (car split)) 0.001) (setq split (cons (cadr entry) split)))))
    (setq out (cons (reverse split) out)))
  (reverse out))
(defun
  rbzone:no-folds
  (loops / id edges tree poly tail segment edge peer fold)
  (setq id 0)
  (foreach
    poly
    loops
    (setq tail (append poly (list (car poly))))
    (while
      (cdr tail)
      (setq
        segment
        (list (car tail) (cadr tail))
        tail
        (cdr tail)
        id
        (1+ id)
        edges
        (cons (list id segment (rbzone:rbtk:bounds segment)) edges))))
  (setq tree (rbzone:rbtk:index edges))
  (while
    (and edges (not fold))
    (setq edge (car edges) edges (cdr edges))
    (foreach
      peer
      (rbzone:rb2:query (rbzone:near (nth 2 edge)) tree)
      (if (and (> (car peer) (car edge)) (rbzone:edge-touch (cadr edge) (cadr peer))) (setq fold t))))
  (not fold))
(defun
  rbzone:snap-piece
  (poly tol offset / result point key)
  (foreach
    point
    poly
    (setq key (mapcar (quote (lambda (n) (* n tol))) (rbzone:rbtk:pkey (mapcar (quote -) point offset) tol)))
    (if (not (equal key (car result))) (setq result (cons key result))))
  (if (equal (car result) (last result)) (setq result (cdr result)))
  (reverse result))
(defun
  rbzone:snapped-zone
  (zone tol offset / result poly snapped bounds width height invalid)
  (foreach
    poly
    (cadr zone)
    (setq snapped (rbzone:snap-piece poly tol offset))
    (if
      (and (>= (length snapped) 3) (> (abs (rbzone:rbtk:area snapped)) (* tol tol)))
      (setq result (cons snapped result))
      (progn
        (setq bounds (rbzone:rbtk:bounds poly) width (rbzone:span bounds 0) height (rbzone:span bounds 1))
        (if (> (abs (rbzone:rbtk:area poly)) (* tol (+ width height tol))) (setq invalid t)))))
  (if (and result (not invalid)) (cons (car zone) (cons (reverse result) (cddr zone)))))
(defun
  rbzone:remove-retraces
  (poly tol / count scan remaining changed)
  (setq changed t)
  (while
    (and changed (> (setq count (length poly)) 4))
    (setq scan (append poly poly) remaining count changed nil)
    (while
      (and (> remaining 0) (not changed))
      (if
        (and (<= (distance (car scan) (caddr scan)) tol) (> (distance (car scan) (cadr scan)) (* 10.0 tol)))
        (setq poly (cons (car scan) (rbzone:rbtk:take (- count 3) (cdddr scan))) changed t)
        (setq scan (cdr scan) remaining (1- remaining)))))
  poly)
(defun
  rbzone:try-split
  (zone tol / result cleaned *rbzone-rbtk-last-error*)
  (setq
    result
    (vl-catch-all-apply
      (quote (lambda () (rbzone:trace (cons (car zone) (cons (rbzone:split-edges (cadr zone)) (cddr zone))) nil)))
      nil))
  (if
    (and (not (vl-catch-all-error-p result)) result)
    (progn
      (setq
        cleaned
        (if tol (mapcar (quote (lambda (poly) (rbzone:remove-retraces poly (* 1.5 tol)))) result) result))
      (if
        (and
          (vl-every
            (quote (lambda (pair) (> (* (rbzone:rbtk:area (car pair)) (rbzone:rbtk:area (cadr pair))) 0.0)))
            (mapcar (quote list) result cleaned))
          (<=
            (abs (- (apply (quote +) (mapcar (quote rbzone:rbtk:area) cleaned)) (nth 3 zone)))
            (max 1.0 (* 1e-07 (nth 3 zone))))
          (rbzone:no-folds cleaned))
        cleaned))))
(defun
  rbzone:zone-outline
  (zone / result tol phase offset snapped previous-error)
  (if
    (= (length (cadr zone)) 1)
    (cadr zone)
    (progn
      (setq previous-error *rbwf-last-error* result (rbzone:try-split zone nil))
      (foreach
        tol
        (quote (0.001 0.002 0.005))
        (foreach
          phase
          (quote ((0.0 0.0) (0.5 0.0) (0.0 0.5) (0.5 0.5)))
          (if
            (and
              (null result)
              (setq offset (mapcar (quote (lambda (x) (* x tol))) phase))
              (setq snapped (rbzone:snapped-zone zone tol offset)))
            (if
              (setq result (rbzone:try-split snapped tol))
              (setq
                result
                (mapcar
                  (quote (lambda (poly) (mapcar (quote (lambda (pt) (mapcar (quote +) pt offset))) poly)))
                  result))))))
      (if
        (null result)
        (progn
          (setq result (rbzone:outline zone))
          (if (and result (not (rbzone:no-folds result))) (setq result nil))))
      (if result (setq *rbwf-last-error* previous-error))
      result)))
(defun
  rbzone:corners
  (box)
  (list
    (list (car box) (cadr box))
    (list (nth 2 box) (cadr box))
    (list (nth 2 box) (nth 3 box))
    (list (car box) (nth 3 box))))
(defun
  rbzone:source-box
  (data / measured start angle h)
  (setq
    measured
    (textbox data)
    start
    (cdr (assoc 10 data))
    angle
    (cond ((cdr (assoc 50 data))) (t 0.0))
    h
    (cdr (assoc 40 data)))
  (if
    (and measured start h)
    (rbzone:rbtk:bounds
      (mapcar
        (quote (lambda (p) (rbzone:rbtk:world-point p start angle)))
        (rbzone:corners
          (list
            (- (caar measured) (* 0.15 h))
            (- (cadar measured) (* 0.15 h))
            (+ (caadr measured) (* 0.15 h))
            (+ (cadadr measured) (* 0.15 h))))))))
(defun
  rbzone:center
  (poly / n)
  (setq n (float (length poly)))
  (list (/ (apply (quote +) (mapcar (quote car) poly)) n) (/ (apply (quote +) (mapcar (quote cadr) poly)) n)))
(defun
  rbzone:sites
  (piece / center out p q tail)
  (setq center (rbzone:center piece) out (list center) tail (append piece (list (car piece))))
  (while
    (cdr tail)
    (setq p (car tail) q (cadr tail) tail (cdr tail))
    (setq
      out
      (cons (mapcar (quote (lambda (a b) (+ (* 0.45 a) (* 0.55 b)))) center p) out)
      out
      (cons (mapcar (quote (lambda (a b c) (+ (* 0.45 a) (* 0.275 (+ b c))))) center p q) out)))
  (reverse out))
(defun
  rbzone:label
  (zone
    item
    label
    layer
    obstacles
    /
    base
    factor
    size
    metrics
    w
    h
    center
    options
    piece
    p
    corner
    best
    score
    result
    dims
    candidate)
  (setq
    base
    (min 180.0 (/ (min (rbzone:span (nth 2 zone) 0) (rbzone:span (nth 2 zone) 1)) 5.0))
    center
    (rbzone:center (rbzone:corners (nth 2 zone)))
    metrics
    (textbox (list (quote (0 . "TEXT")) (quote (7 . "Standard")) (cons 1 label) (quote (40 . 1.0))))
    w
    (if metrics (+ (- (caadr metrics) (caar metrics)) 0.3) (strlen label))
    h
    (if metrics (+ (- (cadadr metrics) (cadar metrics)) 0.35) 1.5))
  (foreach piece (cadr zone) (foreach p (rbzone:sites piece) (setq options (cons (cons p piece) options))))
  (foreach
    factor
    (quote (1.0 0.78 0.6 0.45 0.32 0.22 0.15))
    (if
      (and (not result) (> (setq size (* base factor)) 0.01))
      (progn
        (setq dims (list (* 0.5 size w) (* 0.5 size h)) best nil)
        (foreach
          candidate
          options
          (setq p (car candidate) score (distance p center))
          (if
            (and
              (or (null best) (< score best))
              (setq corner (rbzone:corners (append (mapcar (quote -) p dims) (mapcar (quote +) p dims))))
              (vl-every
                (quote (lambda (pt) (eq (quote inside) (rbzone:rbtk:inside pt (cdr candidate) 0.001))))
                corner)
              (not
                (rbzone:rb2:query
                  (rbzone:rbtk:bounds
                    (mapcar (quote (lambda (pt) (rbzone:rbtk:world-point pt (car item) (cadr item)))) corner))
                  obstacles)))
            (setq
              best
              score
              result
              (rbzone:mark
                (rbzone:rbtk:world-point p (car item) (cadr item))
                size
                label
                (rbzone:rbtk:readable (cadr item))
                layer)))))))
  result)
(defun
  rbzone:preview-with
  (plan
    spacing
    config
    obstacles
    /
    item
    zone
    loops
    layer
    label
    poly
    label-dxf
    allowed
    spec
    geometry
    fallbacks
    count
    crowded
    verified)
  (setq allowed (rbzone:spec-options spacing config) fallbacks 0 count 0 crowded 0)
  (foreach poly (cadr plan) (setq geometry (cons (rbzone:frame poly "RBZONE-CHECK") geometry)))
  (foreach
    item
    (car plan)
    (foreach
      zone
      (nth 2 item)
      (setq count (1+ count) loops (rbzone:zone-outline zone) layer (if loops "RBZONE-PREVIEW" "RBZONE-CHECK"))
      (if loops (setq verified (cons (cons (car zone) loops) verified)) (setq fallbacks (1+ fallbacks)))
      (foreach
        poly
        (if loops loops (cadr zone))
        (setq
          geometry
          (cons
            (rbzone:frame
              (mapcar (quote (lambda (pt) (rbzone:rbtk:world-point pt (car item) (cadr item)))) poly)
              layer)
            geometry)))
      (setq
        spec
        (rbzone:rbtk:choose (* 100.0 (nth 5 zone)) 1e-07 allowed)
        label
        (strcat "D" (itoa (car spec)) "@" (rtos (cadr spec) 2 2))
        label-dxf
        (rbzone:label zone item label layer obstacles))
      (if label-dxf (setq geometry (cons label-dxf geometry)) (setq crowded (1+ crowded)))))
  (list (reverse geometry) count fallbacks crowded verified))
(defun rbzone:preview (plan spacing config) (rbzone:preview-with plan spacing config nil))
(defun
  rbzone:source-check
  (audit
    box
    /
    number
    handles
    known
    ss
    i
    data
    value
    anchor
    text-box
    missing
    unresolved
    obstacles
    id
    row
    source-layer)
  (setq source-layer (rbzone:rb2:g (quote text-layer) (rbzone:rb2:g (quote settings) audit)) id 0 i 0)
  (foreach
    row
    (rbzone:rb2:g (quote cells) audit)
    (foreach number (rbzone:rb2:g (quote numbers) row) (setq handles (cons (cons (car number) t) handles))))
  (foreach
    number
    (rbzone:rb2:g (quote unplaced) audit)
    (setq handles (cons (cons (car number) t) handles) unresolved (cons (list (nth 2 number) nil) unresolved)))
  (setq known (rbzone:rbtk:map handles) ss (rbwf:ssget "_X" (quote ((0 . "TEXT") (410 . "Model")))))
  (repeat
    (if ss (sslength ss) 0)
    (setq data (rbwf:entget (ssname ss i) nil) i (1+ i))
    (if
      (and
        (= (cdr (assoc 8 data)) source-layer)
        (setq value (rbzone:rbtf:number (rbzone:rbtf:text data)))
        (setq anchor (rbzone:rbtk:anchor data))
        (rbzone:inside-window (list nil nil anchor) box))
      (progn
        (if
          (and
            (not (rbzone:rb2:g (quote saved) audit))
            (> value 0.0)
            (not (rbzone:rbtk:get (cdr (assoc 5 data)) known)))
          (setq missing (cons (list anchor (cdr (assoc 40 data))) missing)))
        (if
          (setq text-box (rbzone:source-box data))
          (setq id (1+ id) obstacles (cons (list id nil text-box) obstacles))))))
  (list (rbzone:rbtk:index obstacles) missing unresolved))
(defun
  rbzone:diagnostic
  (item)
  (list
    (quote (0 . "CIRCLE"))
    (quote (100 . "AcDbEntity"))
    (quote (8 . "RBZONE-CHECK"))
    (quote (100 . "AcDbCircle"))
    (cons 10 (append (car item) (quote (0.0))))
    (cons 40 (max 40.0 (* 0.9 (if (cadr item) (cadr item) 130.0))))))
(defun
  rbzone:draw
  (geometry / data made result)
  (if
    geometry
    (progn
      (rbzone:rbt:need
        (and
          (rbzone:rbtio:ensure-layer "RBZONE-PREVIEW" 6)
          (rbzone:rbtio:ensure-layer "RBZONE-CHECK" 30)
          (or (rbwf:tblsearch "APPID" "RBZONE") (regapp "RBZONE")))
        "无法建立分区预览图层或标记。")
      (setq
        result
        (vl-catch-all-apply
          (quote
            (lambda
              ()
              (foreach
                data
                geometry
                (rbzone:rbt:need
                  (rbwf:entmake (append data (quote ((-3 ("RBZONE" (1000 . "CELL-ZONE-1")))))))
                  "无法写入预览。")
                (setq made (cons (entlast) made)))))
          nil))
      (if
        (vl-catch-all-error-p result)
        (progn (foreach data made (entdel data)) (rbzone:rbt:need nil "本次分区预览未写入。")))
      made)))
(defun
  rbzone:handoff-anchor
  (handle / en data)
  (if
    (and (eq (type handle) (quote str)) (setq en (handent handle)) (setq data (rbwf:entget en (quote ("RBZONE")))))
    (and (= (cdr (assoc 0 data)) "LWPOLYLINE") (equal (cdr (assoc 1000 (cdadr (assoc -3 data)))) "CELL-ZONE-1"))))
(defun
  rbzone:pack
  (value tail / item)
  (cond
    ((listp value)
      (setq tail (cons (quote (90 . -2)) tail))
      (foreach item (reverse value) (setq tail (rbzone:pack item tail)))
      (cons (quote (90 . -1)) tail))
    ((eq (type value) (quote int)) (cons (cons 91 value) tail))
    ((numberp value) (cons (cons 40 value) tail))
    (t (cons (cons 1 value) tail))))
(defun
  rbzone:unpack
  (/ item values)
  (setq item (car *rbzone-record-tail*) *rbzone-record-tail* (cdr *rbzone-record-tail*))
  (cond
    ((equal item (quote (90 . -1)))
      (while
        (and *rbzone-record-tail* (not (equal (car *rbzone-record-tail*) (quote (90 . -2)))))
        (setq values (cons (rbzone:unpack) values)))
      (if (null *rbzone-record-tail*) (exit))
      (setq *rbzone-record-tail* (cdr *rbzone-record-tail*))
      (reverse values))
    ((member (car item) (quote (1 40 91))) (cdr item))
    (t (exit))))
(defun
  rbzone:handoff-write
  (handoff / dict name entity old payload fields)
  (setq dict (namedobjdict) name "RBZONE_STEP2_V1")
  (if
    handoff
    (progn
      (setq
        fields
        (cadr handoff)
        payload
        (append
          (list (quote (1 . "RBZONE-STEP2-1")) (cons 1 (nth 3 handoff)))
          (rbzone:pack
            (list
              (car handoff)
              (rbzone:rb2:g (quote spacing) fields)
              (rbzone:rb2:g (quote text-layer) fields)
              (nth 2 handoff))
            nil)))
      (if
        (setq entity (entmakex (append (quote ((0 . "XRECORD") (100 . "AcDbXrecord") (280 . 1))) payload)))
        (progn
          (setq old (rbwf:dictremove dict name))
          (if
            (rbwf:dictadd dict name entity)
            (progn (if old (vl-catch-all-apply (quote entdel) (list old))) t)
            (progn (if old (rbwf:dictadd dict name old)) (vl-catch-all-apply (quote entdel) (list entity)) nil)))))
    (progn (if (setq old (rbwf:dictremove dict name)) (vl-catch-all-apply (quote entdel) (list old))) t)))
(defun
  rbzone:handoff-read
  (/ data content handle value *rbzone-record-tail*)
  (if
    (setq data (rbwf:dictsearch (namedobjdict) "RBZONE_STEP2_V1"))
    (progn
      (setq content (member (quote (1 . "RBZONE-STEP2-1")) data) handle (cdr (cadr content)))
      (if
        (and content (rbzone:handoff-anchor handle))
        (progn
          (setq *rbzone-record-tail* (cddr content) value (vl-catch-all-apply (quote rbzone:unpack) nil))
          (if
            (and
              (not (vl-catch-all-error-p value))
              (= (length value) 4)
              (null *rbzone-record-tail*)
              (numberp (cadr value))
              (> (cadr value) 0))
            (list
              (car value)
              (list (cons (quote spacing) (cadr value)) (cons (quote text-layer) (nth 2 value)))
              (nth 3 value)
              handle)))))))
(defun rbzone:inside-window (number box) (rbzone:rbz:within (trans (append (nth 2 number) (quote (0.0))) 0 1) box))
(defun
  rbzone:window
  (audit box / cells unplaced)
  (setq
    cells
    (vl-remove-if-not
      (quote
        (lambda
          (row)
          (vl-some (quote (lambda (number) (rbzone:inside-window number box))) (rbzone:rb2:g (quote numbers) row))))
      (rbzone:rb2:g (quote cells) audit))
    unplaced
    (vl-remove-if-not
      (quote (lambda (number) (rbzone:inside-window number box)))
      (rbzone:rb2:g (quote unplaced) audit)))
  (rbzone:rb2:put (quote unplaced) unplaced (rbzone:rb2:put (quote cells) cells audit)))
(defun
  rbzone:record
  (data / meta state demand spacing axis layer)
  (setq meta (cdadr (assoc -3 data)))
  (if
    (and
      (equal (car meta) (quote (1000 . "CELL-AUDIT-1")))
      (equal (cadr meta) (quote (1000 . "GRID-DATA-1")))
      (equal (mapcar (quote car) (cddr meta)) (quote (1000 1040 1040 1013 1000))))
    (progn
      (setq
        state
        (cdr (nth 2 meta))
        demand
        (cdr (nth 3 meta))
        spacing
        (cdr (nth 4 meta))
        axis
        (cdr (nth 5 meta))
        layer
        (cdr (nth 6 meta)))
      (if
        (and
          (numberp demand)
          (numberp spacing)
          (> spacing 0.0)
          (> (distance (quote (0.0 0.0)) (list (car axis) (cadr axis))) 0.99)
          (< (abs (caddr axis)) 1e-06)
          (member state (quote ("DEMAND" "OVER-LIMIT" "CONFLICT"))))
        (list
          (cond ((= state "DEMAND") (quote demand)) ((= state "CONFLICT") (quote conflict)) (t (quote over-limit)))
          demand
          spacing
          (rbzone:rbtk:axis-angle (atan (cadr axis) (car axis)))
          layer)))))
(defun
  rbzone:saved
  (box / ss i data poly pos values key previous records rows item spacings layer legacy)
  (setq
    ss
    (rbwf:ssget
      "_X"
      (quote ((0 . "LWPOLYLINE") (8 . "RBCELL-DEMAND,RBCELL-CHECK") (410 . "Model") (-3 ("RBCELL")))))
    i
    0
    legacy
    0)
  (repeat
    (if ss (sslength ss) 0)
    (setq data (rbwf:entget (ssname ss i) (quote ("RBCELL"))) i (1+ i))
    (setq poly (mapcar (quote cdr) (vl-remove-if-not (quote (lambda (p) (= (car p) 10))) data)))
    (if
      (and (>= (length poly) 3) (setq pos (rbzone:center poly)) (rbzone:inside-window (list nil nil pos) box))
      (if
        (and
          (setq values (rbzone:record data))
          (rbzone:rbtk:xy data)
          (= 1 (logand 1 (cdr (assoc 70 data))))
          (not (vl-some (quote (lambda (p) (and (= (car p) 42) (/= (cdr p) 0.0)))) data)))
        (progn
          (setq
            key
            (append
              (list (rbzone:rbtk:sorted poly) (rbzone:rbtk:angle-key (nth 3 values)) (nth 1 values) (nth 2 values))
              (list (vl-symbol-name (car values)))))
          (setq records (cons (list key poly values) records)))
        (setq legacy (1+ legacy)))))
  (foreach
    item
    (vl-sort records (quote (lambda (a b) (rbzone:rbtk:less (car a) (car b)))))
    (if
      (not (equal (car item) previous))
      (progn
        (setq previous (car item) values (nth 2 item) layer (nth 4 values))
        (if (not (member (nth 2 values) spacings)) (setq spacings (cons (nth 2 values) spacings)))
        (setq
          rows
          (cons
            (list
              (cons (quote status) (car values))
              (cons (quote demand) (nth 1 values))
              (cons (quote direction) (nth 3 values))
              (cons (quote pieces) (list (cadr item))))
            rows)))))
  (list
    (if
      rows
      (list
        (quote (saved . t))
        (cons (quote cells) (reverse rows))
        (list (quote settings) (cons (quote spacing) (car spacings)) (cons (quote text-layer) layer))))
    legacy
    spacings))
(defun
  rbzone:prefer-saved
  (saved live / rows row poly keys index)
  (if
    saved
    (progn
      (foreach
        row
        (rbzone:rb2:g (quote cells) live)
        (if
          (member (rbzone:rb2:g (quote status) row) (quote (demand conflict over-limit)))
          (foreach
            poly
            (rbzone:rb2:g (quote pieces) row)
            (setq keys (cons (cons (rbzone:rbtk:sorted poly) t) keys)))))
      (setq index (rbzone:rbtk:map keys))
      (vl-some
        (quote
          (lambda (row) (not (rbzone:rbtk:get (rbzone:rbtk:sorted (car (rbzone:rb2:g (quote pieces) row))) index))))
        (rbzone:rb2:g (quote cells) saved)))))
(defun
  rbwf02:entry
  (/ *error* *rbzone-rbtk-last-error* a b box audit spread plan preview scan stored live entities anchor saved)
  (defun
    *error*
    (msg)
    (princ (strcat "\n分区预览停止：" (if *rbzone-rbtk-last-error* *rbzone-rbtk-last-error* msg)))
    (princ))
  (rbzone:rbt:need (> (getvar "CVPORT") 1) "请在模型空间使用。")
  (setq a (rbwf:getpoint "\n框选已逐格核对的孤岛范围，第一个角点："))
  (rbzone:rbt:need a "已取消。")
  (setq b (rbwf:getcorner a "\n对角点："))
  (rbzone:rbt:need b "已取消。")
  (setq box (rbzone:rbtk:bounds (list a b)))
  (rbzone:rbt:need (and (> (rbzone:span box 0) 0.0) (> (rbzone:span box 1) 0.0)) "请框出有面积的范围。")
  (setq
    stored
    (rbzone:saved box)
    live
    (if *rbcell-last* (rbzone:window *rbcell-last* box))
    audit
    (if (rbzone:prefer-saved (car stored) live) (car stored) live))
  (rbzone:rbt:need (<= (length (nth 2 stored)) 1) "框内的第1步结果使用了不同的钢筋间距，请分别框选。")
  (rbzone:rbt:need audit "框内没有可读取的第1步数据。旧版核对框请用新版RBCELL重生成一次。")
  (setq scan (rbzone:source-check audit box))
  (if
    (rbzone:rb2:g (quote saved) audit)
    (princ (strcat "\n从框内读取到" (itoa (length (rbzone:rb2:g (quote cells) audit))) "片第1步结果。")))
  (if
    (and (> (cadr stored) 0) (or (rbzone:rb2:g (quote saved) audit) (not (rbzone:rb2:g (quote cells) audit))))
    (princ (strcat "\n有" (itoa (cadr stored)) "个旧框或已改形的框未读入，请在对应原计算图重新运行RBCELL。")))
  (rbzone:rbt:need
    (or (rbzone:rb2:g (quote cells) audit) (rbzone:rb2:g (quote unplaced) audit) (cadr scan))
    "框内没有可分区的逐格结果。请重选新版核对框，或先用RBCELL核对这块。")
  (initget 6)
  (setq spread (rbwf:getreal "\n每块允许的最大需求差(cm2/m，从本块最低值起算)<5>："))
  (if (null spread) (setq spread 5.0))
  (princ (strcat "\n正在按框内" (itoa (length (rbzone:rb2:g (quote cells) audit))) "个已核对网格划区。"))
  (setq
    plan
    (rbzone:plan audit spread)
    preview
    (rbzone:preview-with
      plan
      (rbzone:rb2:g (quote spacing) (rbzone:rb2:g (quote settings) audit))
      *rbzone-rbtk-config*
      (car scan)))
  (setq
    entities
    (rbzone:draw (append (car preview) (mapcar (quote rbzone:diagnostic) (append (cadr scan) (nth 2 scan)))))
    anchor
    (vl-some
      (quote
        (lambda
          (en / data)
          (setq data (rbwf:entget en nil))
          (if
            (and (= (cdr (assoc 0 data)) "LWPOLYLINE") (= (cdr (assoc 8 data)) "RBZONE-PREVIEW"))
            (cdr (assoc 5 data)))))
      entities)
    *rbzone-last*
    plan
    *rbzone-handoff*
    (if anchor (list plan (rbzone:rb2:g (quote settings) audit) (nth 4 preview) anchor))
    saved
    (vl-catch-all-apply (quote rbzone:handoff-write) (list *rbzone-handoff*)))
  (if
    *rbzone-handoff*
    (princ
      (if
        (and saved (not (vl-catch-all-error-p saved)))
        "\n第2步数据已写入本图，可以运行RBMERGE。"
        "\n第2步数据仅保留在当前会话，请在本图直接运行RBMERGE。")))
  (princ (strcat "\n分区预览：" (itoa (cadr preview)) "块，各块按最高需求选筋。"))
  (if (> (nth 2 preview) 0) (princ (strcat "\n" (itoa (nth 2 preview)) "块外轮廓未能拼合，保留橙色逐格框。")))
  (if (cadr plan) (princ (strcat "\n" (itoa (length (cadr plan))) "片网格重叠，已用橙色标记。")))
  (if (> (nth 2 plan) 0) (princ (strcat "\n第1步尚有" (itoa (nth 2 plan)) "处待核，见逐格标记。")))
  (if (cadr scan) (princ (strcat "\n有" (itoa (length (cadr scan))) "个正值不在最近一次RBCELL结果里（橙圈）；请先重新核对该范围。")))
  (if (nth 2 scan) (princ (strcat "\n有" (itoa (length (nth 2 scan))) "个数字未能唯一落格（橙圈）；请检查对应计算网格。")))
  (if (> (nth 3 preview) 0) (princ (strcat "\n有" (itoa (nth 3 preview)) "块位置太挤，只画范围；可用第1步核对规格。")))
  (princ "\n洋红框为分区预览。RBZONECLEAR 可清除第2步图元。")
  (princ))
(defun
  c:rbzoneclear
  (/ ss i en marked data erased result)
  (setq ss (rbwf:ssget "_X" (quote ((8 . "RBZONE-PREVIEW,RBZONE-CHECK") (410 . "Model") (-3 ("RBZONE"))))) i 0)
  (repeat
    (if ss (sslength ss) 0)
    (setq en (ssname ss i) i (1+ i) data (rbwf:entget en (quote ("RBZONE"))))
    (if (equal (cdr (assoc 1000 (cdadr (assoc -3 data)))) "CELL-ZONE-1") (setq marked (cons en marked))))
  (cond
    ((null marked) (princ "\n本图没有分区预览。"))
    ((vl-some (quote (lambda (e) (rbzone:rbtf:locked (cdr (assoc 8 (rbwf:entget e nil)))))) marked)
      (princ "\n请先解锁分区预览图层。"))
    (t
      (setq
        result
        (vl-catch-all-apply
          (quote (lambda () (foreach en marked (if (entdel en) (setq erased (cons en erased)) (exit)))))
          nil))
      (if
        (vl-catch-all-error-p result)
        (progn (foreach en erased (entdel en)) (princ "\n清除失败，本图分区预览已恢复。"))
        (progn
          (setq *rbzone-last* nil *rbzone-handoff* nil)
          (vl-catch-all-apply (quote rbzone:handoff-write) (list nil))
          (princ "\n已清除分区预览。")))))
  (princ))
(princ "\n已加载第2步：最低值分区（支持第3步图内交接）。命令 RBZONE。")
(princ)
(defun c:rbzone () (rbwf:run "02" 'rbwf02:entry))
(princ "\n第02步已加载，共用本组条件，已修复中文条件保存。RBVIEW查看，RBSTEPSET重设阈值。")
(princ)