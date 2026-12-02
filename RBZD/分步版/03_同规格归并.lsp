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

(defun
  rb03:center
  (poly / n)
  (setq n (float (length poly)))
  (list (/ (apply (quote +) (mapcar (quote car) poly)) n) (/ (apply (quote +) (mapcar (quote cadr) poly)) n)))
(defun
  rb03:components
  (zones last-id spread / tree used out seed front current peer pieces bounds area low high)
  (setq tree (rb03:rbtk:index zones))
  (foreach
    seed
    (vl-sort zones (quote rb03:lower-first))
    (if
      (not (rb03:visited (car seed) 1 last-id used))
      (progn
        (setq
          used
          (rb03:visit (car seed) 1 last-id used)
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
            (rb03:rbtk:box-union bounds (nth 2 current))
            area
            (+ area (nth 3 current))
            low
            (min low (nth 4 current))
            high
            (max high (nth 5 current)))
          (foreach
            peer
            (rb03:rb2:query (rb03:near (nth 2 current)) tree)
            (if
              (and
                (<= (- (nth 5 peer) (nth 5 seed)) (+ spread 1e-08))
                (not (rb03:visited (car peer) 1 last-id used))
                (rb03:edge-touch (caadr current) (caadr peer)))
              (setq used (rb03:visit (car peer) 1 last-id used) front (cons peer front)))))
        (setq out (cons (list (car seed) (reverse pieces) bounds area low high) out)))))
  (reverse out))
(defun
  rb03:corners
  (box)
  (list
    (list (car box) (cadr box))
    (list (nth 2 box) (cadr box))
    (list (nth 2 box) (nth 3 box))
    (list (car box) (nth 3 box))))
(defun
  rb03:draw
  (geometry / data made result)
  (if
    geometry
    (progn
      (rb03:rbt:need
        (and
          (rb03:rbtio:ensure-layer "RBZONE-PREVIEW" 6)
          (rb03:rbtio:ensure-layer "RBZONE-CHECK" 30)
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
                (rb03:rbt:need
                  (rbwf:entmake (append data (quote ((-3 ("RBZONE" (1000 . "CELL-ZONE-1")))))))
                  "无法写入预览。")
                (setq made (cons (entlast) made)))))
          nil))
      (if (vl-catch-all-error-p result) (progn (foreach data made (entdel data)) (rb03:rbt:need nil "本次分区预览未写入。")))
      made)))
(defun
  rb03:edge-touch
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
          (<= (abs (rb03:rbtk:cross p q u)) (* tol (distance p q)))
          (<= (abs (rb03:rbtk:cross p q v)) (* tol (distance p q))))
        (setq shared t))))
  shared)
(defun
  rb03:frame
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
  rb03:handoff-anchor
  (handle / en data)
  (if
    (and (eq (type handle) (quote str)) (setq en (handent handle)) (setq data (rbwf:entget en (quote ("RBZONE")))))
    (and (= (cdr (assoc 0 data)) "LWPOLYLINE") (equal (cdr (assoc 1000 (cdadr (assoc -3 data)))) "CELL-ZONE-1"))))
(defun
  rb03:handoff-read
  (/ data content handle value *rb03-record-tail*)
  (if
    (setq data (rbwf:dictsearch (namedobjdict) "RBZONE_STEP2_V1"))
    (progn
      (setq content (member (quote (1 . "RBZONE-STEP2-1")) data) handle (cdr (cadr content)))
      (if
        (and content (rb03:handoff-anchor handle))
        (progn
          (setq *rb03-record-tail* (cddr content) value (vl-catch-all-apply (quote rb03:unpack) nil))
          (if
            (and
              (not (vl-catch-all-error-p value))
              (= (length value) 4)
              (null *rb03-record-tail*)
              (numberp (cadr value))
              (> (cadr value) 0))
            (list
              (car value)
              (list (cons (quote spacing) (cadr value)) (cons (quote text-layer) (nth 2 value)))
              (nth 3 value)
              handle)))))))
(defun rb03:inside-window (number box) (rb03:rbz:within (trans (append (nth 2 number) (quote (0.0))) 0 1) box))
(defun
  rb03:label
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
    (min 180.0 (/ (min (rb03:span (nth 2 zone) 0) (rb03:span (nth 2 zone) 1)) 5.0))
    center
    (rb03:center (rb03:corners (nth 2 zone)))
    metrics
    (textbox (list (quote (0 . "TEXT")) (quote (7 . "Standard")) (cons 1 label) (quote (40 . 1.0))))
    w
    (if metrics (+ (- (caadr metrics) (caar metrics)) 0.3) (strlen label))
    h
    (if metrics (+ (- (cadadr metrics) (cadar metrics)) 0.35) 1.5))
  (foreach piece (cadr zone) (foreach p (rb03:sites piece) (setq options (cons (cons p piece) options))))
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
              (setq corner (rb03:corners (append (mapcar (quote -) p dims) (mapcar (quote +) p dims))))
              (vl-every
                (quote (lambda (pt) (eq (quote inside) (rb03:rbtk:inside pt (cdr candidate) 0.001))))
                corner)
              (not
                (rb03:rb2:query
                  (rb03:rbtk:bounds
                    (mapcar (quote (lambda (pt) (rb03:rbtk:world-point pt (car item) (cadr item)))) corner))
                  obstacles)))
            (setq
              best
              score
              result
              (rb03:mark
                (rb03:rbtk:world-point p (car item) (cadr item))
                size
                label
                (rb03:rbtk:readable (cadr item))
                layer)))))))
  result)
(defun
  rb03:lower-first
  (a b)
  (if
    (= (nth 5 a) (nth 5 b))
    (rb03:rbtk:less (list (nth 2 a) (car a)) (list (nth 2 b) (car b)))
    (< (nth 5 a) (nth 5 b))))
(defun
  rb03:mark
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
(defun rb03:near (box) (list (- (car box) 0.01) (- (cadr box) 0.01) (+ (nth 2 box) 0.01) (+ (nth 3 box) 0.01)))
(defun
  rb03:no-folds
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
        (cons (list id segment (rb03:rbtk:bounds segment)) edges))))
  (setq tree (rb03:rbtk:index edges))
  (while
    (and edges (not fold))
    (setq edge (car edges) edges (cdr edges))
    (foreach
      peer
      (rb03:rb2:query (rb03:near (nth 2 edge)) tree)
      (if (and (> (car peer) (car edge)) (rb03:edge-touch (cadr edge) (cadr peer))) (setq fold t))))
  (not fold))
(defun
  rb03:ordered-keys
  (tree tail)
  (if tree (rb03:ordered-keys (cadr tree) (cons (caar tree) (rb03:ordered-keys (caddr tree) tail))) tail))
(defun
  rb03:outline
  (zone / loops *rb03-rbtk-last-error*)
  (if
    (= (length (cadr zone)) 1)
    (cadr zone)
    (progn
      (setq loops (vl-catch-all-apply (quote rb03:trace) (list zone nil)))
      (if (vl-catch-all-error-p loops) (setq loops nil))
      (if
        (and (null loops) (<= (length (cadr zone)) 200))
        (progn
          (setq loops (vl-catch-all-apply (quote rb03:trace) (list zone t)))
          (if (vl-catch-all-error-p loops) (setq loops nil))))
      loops)))
(defun rb03:overlap (a b axis) (- (min (nth (+ axis 2) a) (nth (+ axis 2) b)) (max (nth axis a) (nth axis b))))
(defun
  rb03:overlaps
  (atoms / tree a b origin pa pb hits)
  (setq tree (rb03:rbtk:index atoms))
  (foreach
    a
    atoms
    (foreach
      b
      (rb03:rb2:query (nth 2 a) tree)
      (if
        (and
          (> (car b) (car a))
          (> (rb03:overlap (nth 2 a) (nth 2 b) 0) 0.0)
          (> (rb03:overlap (nth 2 a) (nth 2 b) 1) 0.0))
        (progn
          (setq
            origin
            (caadr a)
            pa
            (mapcar (quote (lambda (p) (mapcar (quote -) p origin))) (cadr a))
            pb
            (mapcar (quote (lambda (p) (mapcar (quote -) p origin))) (cadr b)))
          (if
            (> (abs (rb03:rbtk:area (rb03:rbt:intersection pa pb))) 0.01)
            (setq hits (cons (car a) (cons (car b) hits))))))))
  hits)
(defun
  rb03:pack
  (value tail / item)
  (cond
    ((listp value)
      (setq tail (cons (quote (90 . -2)) tail))
      (foreach item (reverse value) (setq tail (rb03:pack item tail)))
      (cons (quote (90 . -1)) tail))
    ((eq (type value) (quote int)) (cons (cons 91 value) tail))
    ((numberp value) (cons (cons 40 value) tail))
    (t (cons (cons 1 value) tail))))
(defun
  rb03:plan
  (audit spread / row id atoms atom poly demand angle bad excluded entries item tree part origin zones out blocked)
  (setq id 0 blocked 0)
  (foreach
    row
    (rb03:rb2:g (quote cells) audit)
    (cond
      ((eq (rb03:rb2:g (quote status) row) (quote demand))
        (setq demand (rb03:rb2:g (quote demand) row) angle (rb03:rb2:g (quote direction) row))
        (foreach
          poly
          (rb03:rb2:g (quote pieces) row)
          (setq
            id
            (1+ id)
            atoms
            (cons (list id poly (rb03:rbtk:bounds poly) demand angle (rb03:rb2:g (quote island) row)) atoms))))
      ((member (rb03:rb2:g (quote status) row) (quote (over-limit conflict))) (setq blocked (1+ blocked)))))
  (setq bad (rb03:overlaps atoms))
  (foreach
    atom
    atoms
    (if
      (member (car atom) bad)
      (setq excluded (cons (cadr atom) excluded))
      (setq
        entries
        (cons (list (list (if (nth 5 atom) (nth 5 atom) 0) (rb03:rbtk:angle-key (nth 4 atom))) atom) entries))))
  (setq tree (rb03:rbtk:relations entries))
  (foreach
    item
    (rb03:ordered-keys tree nil)
    (setq part (rb03:rbtk:get item tree) origin (caadar part) angle (nth 4 (car part)) zones nil)
    (foreach
      atom
      part
      (setq
        poly
        (rb03:rbtk:local-points (cadr atom) origin angle)
        demand
        (nth 3 atom)
        zones
        (cons
          (list (car atom) (list poly) (rb03:rbtk:bounds poly) (abs (rb03:rbtk:area poly)) demand demand)
          zones)))
    (setq out (cons (list origin angle (rb03:components zones id spread)) out)))
  (list (reverse out) excluded (+ blocked (length (rb03:rb2:g (quote unplaced) audit)))))
(defun rb03:rb2:g (k p) (cdr (assoc k p)))
(defun rb03:rb2:put (k v p) (if (assoc k p) (subst (cons k v) (assoc k p) p) (cons (cons k v) p)))
(defun
  rb03:rb2:query
  (box tree / out cell)
  (if
    (and tree (rb03:rbt:bounds-overlap box (car tree)))
    (if
      (cadr tree)
      (progn
        (foreach cell (cadr tree) (if (rb03:rbt:bounds-overlap box (nth 2 cell)) (setq out (cons cell out))))
        out)
      (append (rb03:rb2:query box (nth 2 tree)) (rb03:rb2:query box (nth 3 tree))))))
(defun
  rb03:rbt:bounds-overlap
  (a b)
  (and (< (car a) (nth 2 b)) (< (car b) (nth 2 a)) (< (cadr a) (nth 3 b)) (< (cadr b) (nth 3 a))))
(defun
  rb03:rbt:clean-poly
  (ps / result p)
  (foreach p ps (if (or (null result) (> (distance p (car result)) 1e-05)) (setq result (cons p result))))
  (setq result (reverse result))
  (if
    (and (> (length result) 1) (< (distance (car result) (last result)) 1e-05))
    (setq result (reverse (cdr (reverse result)))))
  (if (and (>= (length result) 3) (> (abs (rb03:rbtk:area result)) 0.0001)) result))
(defun
  rb03:rbt:conform
  (polys / allpoints points item p tail a b len2 ratio candidates q vertices)
  (foreach item polys (foreach p (cadr item) (setq allpoints (cons p allpoints))))
  (setq allpoints (rb03:rbtk:sorted allpoints))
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
              (and (>= ratio 0.0) (< ratio (- 1.0 1e-10)) (<= (abs (rb03:rbtk:cross a b p)) (* 0.001 (sqrt len2))))
              (setq candidates (cons (list ratio p) candidates))))))
      (setq candidates (vl-sort candidates (quote (lambda (x y) (< (car x) (car y))))))
      (foreach
        q
        candidates
        (if
          (or (null vertices) (> (distance (car vertices) (cadr q)) 0.001))
          (setq vertices (cons (cadr q) vertices)))))
    (setq vertices (reverse vertices) points (cons (list (car item) vertices (rb03:rbtk:bounds vertices)) points)))
  (reverse points))
(defun
  rb03:rbt:half
  (ps a b sign / out prev dp dc curr ratio hit)
  (if
    ps
    (progn
      (setq prev (last ps) dp (* sign (rb03:rbtk:cross a b prev)))
      (foreach
        curr
        ps
        (setq dc (* sign (rb03:rbtk:cross a b curr)))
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
      (rb03:rbt:clean-poly (reverse out)))))
(defun
  rb03:rbt:intersection
  (subject clip / tail remaining)
  (if (< (rb03:rbtk:area clip) 0.0) (setq clip (reverse clip)))
  (setq remaining subject tail (append clip (list (car clip))))
  (while
    (and remaining (cdr tail))
    (setq remaining (rb03:rbt:half remaining (car tail) (cadr tail) 1.0) tail (cdr tail)))
  remaining)
(defun rb03:rbt:need (test message) (if (not test) (rb03:rbtk:fail message)))
(defun
  rb03:rbtf:locked
  (layer / data)
  (setq data (rbwf:tblsearch "LAYER" layer))
  (or (null data) (/= 0 (logand 4 (cdr (assoc 70 data))))))
(defun
  rb03:rbtf:number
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
  rb03:rbtf:text
  (data / result pair)
  (setq result "")
  (foreach pair data (if (member (car pair) (quote (1 3))) (setq result (strcat result (cdr pair)))))
  result)
(defun
  rb03:rbtio:ensure-layer
  (name color)
  (if
    (rbwf:tblsearch "LAYER" name)
    (not (rb03:rbtf:locked name))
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
  rb03:rbtk:allowed
  (/ dia spacing result)
  (foreach
    dia
    (rb03:rbtk:cfg (quote diameters))
    (foreach
      spacing
      (rb03:rbtk:cfg (quote spacings))
      (setq result (cons (list (rb03:rbtk:bar-area dia spacing) dia spacing) result))))
  (vl-sort
    result
    (quote
      (lambda (a b) (rb03:rbtk:less (list (car a) (cadr a) (- (caddr a))) (list (car b) (cadr b) (- (caddr b))))))))
(defun
  rb03:rbtk:anchor
  (data / h v p)
  (setq h (if (assoc 72 data) (cdr (assoc 72 data)) 0) v (if (assoc 73 data) (cdr (assoc 73 data)) 0))
  (if
    (and (= (cdr (assoc 0 data)) "TEXT") (rb03:rbtk:xy data) (not (member h (quote (3 5)))))
    (progn
      (setq p (cdr (assoc (if (or (/= h 0) (/= v 0)) 11 10) data)))
      (if (and p (or (< (length p) 3) (< (abs (caddr p)) 1e-06))) (list (car p) (cadr p))))))
(defun rb03:rbtk:angle-key (angle) (rb03:rbtk:round-even (/ (rb03:rbtk:axis-angle angle) 1e-06)))
(defun
  rb03:rbtk:area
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
  rb03:rbtk:axis-angle
  (angle)
  (setq angle (rem angle pi))
  (if (< angle 0.0) (setq angle (+ angle pi)))
  (if (< (min angle (- pi angle)) 1e-10) 0.0 angle))
(defun rb03:rbtk:bar-area (diameter spacing) (/ (* (/ (* pi (* diameter diameter)) 4.0) 1000.0) spacing))
(defun
  rb03:rbtk:boundary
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
    (rb03:rbtk:sorted handles)
    (setq vertices (rb03:rbtk:get handle polygons))
    (if (< (rb03:rbtk:area vertices) 0) (setq vertices (reverse vertices)))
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
        (rb03:rbtk:pkey a tol)
        kb
        (rb03:rbtk:pkey b tol)
        coordinates
        (cons (list ka counter a) (cons (list kb (1+ counter) b) coordinates))
        counter
        (+ counter 2)
        edges
        (cons (list (if (rb03:rbtk:less ka kb) (list ka kb) (list kb ka)) handle ka kb) edges))))
  (setq ordered (rb03:rbtk:sorted coordinates))
  (while
    ordered
    (setq key (caar ordered) coords (cons (cons key (caddar ordered)) coords))
    (while (and ordered (equal key (caar ordered))) (setq ordered (cdr ordered))))
  (setq coords (rb03:rbtk:map coords) ordered (rb03:rbtk:sorted edges))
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
      (t (rb03:rbtk:fail "网格边重复或重叠，无法生成可靠边界。"))))
  (setq pending (rb03:rbtk:sorted pending))
  (foreach edge pending (setq outpairs (cons edge outpairs) inpairs (cons (reverse edge) inpairs)))
  (setq outgoing (rb03:rbtk:relations outpairs) incoming (rb03:rbtk:relations inpairs))
  (foreach
    edge
    pending
    (setq ka (car edge) kb (cadr edge))
    (if
      (/= (length (rb03:rbtk:get ka outgoing)) (length (rb03:rbtk:get ka incoming)))
      (rb03:rbtk:fail "网格边界不平衡，请检查网格是否连续。"))
    (setq
      a
      (rb03:rbtk:get ka coords)
      b
      (rb03:rbtk:get kb coords)
      reverse-angle
      (atan (- (cadr a) (cadr b)) (- (car a) (car b)))
      best
      nil
      best-delta
      nil)
    (foreach
      candidate
      (rb03:rbtk:get kb outgoing)
      (setq
        a
        (rb03:rbtk:get candidate coords)
        delta
        (rem (- reverse-angle (atan (- (cadr a) (cadr b)) (- (car a) (car b)))) (* 2.0 pi)))
      (if (< delta 0) (setq delta (+ delta (* 2.0 pi))))
      (if
        (or (null best) (< delta best-delta) (and (= delta best-delta) (rb03:rbtk:less candidate best)))
        (setq best candidate best-delta delta)))
    (setq successor (list kb best) successors (cons (cons edge successor) successors) used (cons successor used)))
  (if (/= (length (rb03:rbtk:sorted used)) (length pending)) (rb03:rbtk:fail "网格边界存在交叉或不连续，未绘图。"))
  (setq tree (rb03:rbtk:map successors))
  (while
    pending
    (setq start (car pending) current start walk nil count 0)
    (while
      (or (= count 0) (not (equal current start)))
      (if (not (member current pending)) (rb03:rbtk:fail "网格边界未闭合，未绘图。"))
      (setq
        walk
        (cons (car current) walk)
        pending
        (vl-remove current pending)
        current
        (rb03:rbtk:get current tree)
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
          (setq part (cons key part) points (mapcar (quote (lambda (k) (rb03:rbtk:get k coords))) part) stack hit)
          (if
            (or (< (length points) 3) (< (abs (rb03:rbtk:area points)) (* tol tol)))
            (rb03:rbtk:fail "网格边界退化，未绘图。"))
          (setq loops (cons points loops)))
        (setq stack (cons key stack)))))
  (reverse loops))
(defun
  rb03:rbtk:bounds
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
  rb03:rbtk:box-union
  (a b)
  (if a (list (min (car a) (car b)) (min (cadr a) (cadr b)) (max (nth 2 a) (nth 2 b)) (max (nth 3 a) (nth 3 b))) b))
(defun rb03:rbtk:cfg (key) (cdr (assoc key *rb03-rbtk-config*)))
(defun
  rb03:rbtk:choose
  (deficit epsilon allowed / found)
  (while
    (and allowed (null found))
    (if (>= (+ (caar allowed) epsilon) deficit) (setq found (cdar allowed)))
    (setq allowed (cdr allowed)))
  found)
(defun
  rb03:rbtk:cross
  (a b c)
  (- (* (- (car b) (car a)) (- (cadr c) (cadr b))) (* (- (cadr b) (cadr a)) (- (car c) (car b)))))
(defun rb03:rbtk:drop (n items) (repeat n (setq items (cdr items))) items)
(defun rb03:rbtk:fail (message) (setq *rbwf-last-error* message) (setq *rb03-rbtk-last-error* message) (exit))
(defun
  rb03:rbtk:get
  (key tree / found result entry)
  (while
    (and tree (not found))
    (setq entry (car tree))
    (cond
      ((equal key (car entry)) (setq result (cdr entry) found t))
      ((rb03:rbtk:less key (car entry)) (setq tree (cadr tree)))
      (t (setq tree (caddr tree)))))
  result)
(defun
  rb03:rbtk:index
  (cells / box cell axis ordered half left right)
  (foreach cell cells (setq box (rb03:rbtk:box-union box (nth 2 cell))))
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
        (rb03:rbtk:index (rb03:rbtk:take half ordered))
        right
        (rb03:rbtk:index (rb03:rbtk:drop half ordered)))
      (list box nil left right))))
(defun
  rb03:rbtk:inside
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
  rb03:rbtk:less
  (a b)
  (cond
    ((equal a b) nil)
    ((and (listp a) (listp b))
      (while (and a b (equal (car a) (car b))) (setq a (cdr a) b (cdr b)))
      (cond ((null a) (not (null b))) ((null b) nil) (t (rb03:rbtk:less (car a) (car b)))))
    (t (< a b))))
(defun
  rb03:rbtk:local-points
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
  rb03:rbtk:map
  (entries / *rb03-rbtk-map-tail*)
  (setq *rb03-rbtk-map-tail* (vl-sort entries (quote (lambda (a b) (rb03:rbtk:less (car a) (car b))))))
  (rb03:rbtk:map-count (length *rb03-rbtk-map-tail*)))
(defun
  rb03:rbtk:map-count
  (n / left entry right half)
  (if
    (> n 0)
    (progn
      (setq
        half
        (fix (/ n 2))
        left
        (rb03:rbtk:map-count half)
        entry
        (car *rb03-rbtk-map-tail*)
        *rb03-rbtk-map-tail*
        (cdr *rb03-rbtk-map-tail*)
        right
        (rb03:rbtk:map-count (- n half 1)))
      (list entry left right))))
(defun
  rb03:rbtk:pkey
  (p tol)
  (list (rb03:rbtk:round-even (/ (car p) tol)) (rb03:rbtk:round-even (/ (cadr p) tol))))
(defun
  rb03:rbtk:readable
  (angle)
  (setq angle (rem angle (* 2.0 pi)))
  (if (< angle 0) (setq angle (+ angle (* 2.0 pi))))
  (if (and (> angle (/ pi 2.0)) (<= angle (* pi 1.5))) (rem (+ angle pi) (* 2.0 pi)) angle))
(defun
  rb03:rbtk:relations
  (pairs / ordered key vals entries pair)
  (setq ordered (rb03:rbtk:sorted pairs))
  (while
    ordered
    (setq key (caar ordered) vals nil)
    (while (and ordered (equal key (caar ordered))) (setq vals (cons (cadar ordered) vals) ordered (cdr ordered)))
    (setq entries (cons (cons key (reverse vals)) entries)))
  (rb03:rbtk:map entries))
(defun
  rb03:rbtk:round-even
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
(defun rb03:rbtk:sorted (items) (vl-sort items (quote rb03:rbtk:less)))
(defun rb03:rbtk:take (n items / out) (repeat n (setq out (cons (car items) out) items (cdr items))) (reverse out))
(defun
  rb03:rbtk:world-point
  (p origin angle)
  (list
    (+ (car origin) (* (cos angle) (car p)) (- (* (sin angle) (cadr p))))
    (+ (cadr origin) (* (sin angle) (car p)) (* (cos angle) (cadr p)))))
(defun
  rb03:rbtk:xy
  (data / normal)
  (setq normal (cdr (assoc 210 data)))
  (or (null normal) (equal normal (quote (0.0 0.0 1.0)) 1e-09)))
(defun
  rb03:rbz:within
  (point box)
  (and box (<= (car box) (car point) (nth 2 box)) (<= (cadr box) (cadr point) (nth 3 box))))
(defun
  rb03:remove-retraces
  (poly tol / count scan remaining changed)
  (setq changed t)
  (while
    (and changed (> (setq count (length poly)) 4))
    (setq scan (append poly poly) remaining count changed nil)
    (while
      (and (> remaining 0) (not changed))
      (if
        (and (<= (distance (car scan) (caddr scan)) tol) (> (distance (car scan) (cadr scan)) (* 10.0 tol)))
        (setq poly (cons (car scan) (rb03:rbtk:take (- count 3) (cdddr scan))) changed t)
        (setq scan (cdr scan) remaining (1- remaining)))))
  poly)
(defun
  rb03:save-rect-handoff
  (handoff / dict name entity old payload fields)
  (setq dict (namedobjdict) name "RBMERGE_STEP3_V1")
  (if
    handoff
    (progn
      (setq
        fields
        (cadr handoff)
        payload
        (append
          (list (quote (1 . "RBMERGE-STEP3-1")) (cons 1 (nth 3 handoff)))
          (rb03:pack
            (list
              (car handoff)
              (rb03:rb2:g (quote spacing) fields)
              (rb03:rb2:g (quote text-layer) fields)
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
  rb03:sites
  (piece / center out p q tail)
  (setq center (rb03:center piece) out (list center) tail (append piece (list (car piece))))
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
  rb03:snap-piece
  (poly tol offset / result point key)
  (foreach
    point
    poly
    (setq key (mapcar (quote (lambda (n) (* n tol))) (rb03:rbtk:pkey (mapcar (quote -) point offset) tol)))
    (if (not (equal key (car result))) (setq result (cons key result))))
  (if (equal (car result) (last result)) (setq result (cdr result)))
  (reverse result))
(defun
  rb03:snapped-zone
  (zone tol offset / result poly snapped bounds width height invalid)
  (foreach
    poly
    (cadr zone)
    (setq snapped (rb03:snap-piece poly tol offset))
    (if
      (and (>= (length snapped) 3) (> (abs (rb03:rbtk:area snapped)) (* tol tol)))
      (setq result (cons snapped result))
      (progn
        (setq bounds (rb03:rbtk:bounds poly) width (rb03:span bounds 0) height (rb03:span bounds 1))
        (if (> (abs (rb03:rbtk:area poly)) (* tol (+ width height tol))) (setq invalid t)))))
  (if (and result (not invalid)) (cons (car zone) (cons (reverse result) (cddr zone)))))
(defun
  rb03:source-box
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
    (rb03:rbtk:bounds
      (mapcar
        (quote (lambda (p) (rb03:rbtk:world-point p start angle)))
        (rb03:corners
          (list
            (- (caar measured) (* 0.15 h))
            (- (cadar measured) (* 0.15 h))
            (+ (caadr measured) (* 0.15 h))
            (+ (cadadr measured) (* 0.15 h))))))))
(defun
  rb03:source-check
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
  (setq source-layer (rb03:rb2:g (quote text-layer) (rb03:rb2:g (quote settings) audit)) id 0 i 0)
  (foreach
    row
    (rb03:rb2:g (quote cells) audit)
    (foreach number (rb03:rb2:g (quote numbers) row) (setq handles (cons (cons (car number) t) handles))))
  (foreach
    number
    (rb03:rb2:g (quote unplaced) audit)
    (setq handles (cons (cons (car number) t) handles) unresolved (cons (list (nth 2 number) nil) unresolved)))
  (setq known (rb03:rbtk:map handles) ss (rbwf:ssget "_X" (quote ((0 . "TEXT") (410 . "Model")))))
  (repeat
    (if ss (sslength ss) 0)
    (setq data (rbwf:entget (ssname ss i) nil) i (1+ i))
    (if
      (and
        (= (cdr (assoc 8 data)) source-layer)
        (setq value (rb03:rbtf:number (rb03:rbtf:text data)))
        (setq anchor (rb03:rbtk:anchor data))
        (rb03:inside-window (list nil nil anchor) box))
      (progn
        (if
          (and
            (not (rb03:rb2:g (quote saved) audit))
            (> value 0.0)
            (not (rb03:rbtk:get (cdr (assoc 5 data)) known)))
          (setq missing (cons (list anchor (cdr (assoc 40 data))) missing)))
        (if
          (setq text-box (rb03:source-box data))
          (setq id (1+ id) obstacles (cons (list id nil text-box) obstacles))))))
  (list (rb03:rbtk:index obstacles) missing unresolved))
(defun rb03:span (box axis) (- (nth (+ axis 2) box) (nth axis box)))
(defun
  rb03:spec-options
  (spacing config / *rb03-rbtk-config*)
  (setq *rb03-rbtk-config* (rb03:rb2:put (quote spacings) (list spacing) config))
  (rb03:rbtk:allowed))
(defun
  rb03:split-edges
  (members / id nodes poly point tree out split tail a b edge len t0 pts entry)
  (setq id 0)
  (foreach
    poly
    members
    (foreach point poly (setq id (1+ id) nodes (cons (list id point (rb03:rbtk:bounds (list point))) nodes))))
  (setq tree (rb03:rbtk:index nodes))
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
          (rb03:rb2:query (rb03:near (rb03:rbtk:bounds (list a b))) tree)
          (setq
            point
            (cadr entry)
            t0
            (/ (+ (* (car edge) (- (car point) (car a))) (* (cadr edge) (- (cadr point) (cadr a)))) len))
          (if
            (and (> t0 0.001) (< t0 (- len 0.001)) (<= (abs (rb03:rbtk:cross a b point)) (* 0.001 len)))
            (setq pts (cons (list t0 point) pts)))))
      (setq split (cons a split))
      (foreach
        entry
        (rb03:rbtk:sorted pts)
        (if (> (distance (cadr entry) (car split)) 0.001) (setq split (cons (cadr entry) split)))))
    (setq out (cons (reverse split) out)))
  (reverse out))
(defun
  rb03:trace
  (zone conform / members id poly indexed loops area outer)
  (setq members (cadr zone) id 0 area 0.0 outer 0)
  (foreach poly members (setq id (1+ id) indexed (cons (list id poly (rb03:rbtk:bounds poly)) indexed)))
  (if conform (setq indexed (rb03:rbt:conform indexed)))
  (setq
    loops
    (rb03:rbtk:boundary
      (mapcar (quote car) indexed)
      (rb03:rbtk:map (mapcar (quote (lambda (item) (cons (car item) (cadr item)))) indexed))
      0.001))
  (foreach
    poly
    loops
    (setq area (+ area (rb03:rbtk:area poly)))
    (if (> (rb03:rbtk:area poly) 0.0) (setq outer (1+ outer))))
  (if (and (= outer 1) (<= (abs (- area (nth 3 zone))) (max 1.0 (* 1e-07 (nth 3 zone))))) loops))
(defun
  rb03:try-split
  (zone tol / result cleaned *rb03-rbtk-last-error*)
  (setq
    result
    (vl-catch-all-apply
      (quote (lambda () (rb03:trace (cons (car zone) (cons (rb03:split-edges (cadr zone)) (cddr zone))) nil)))
      nil))
  (if
    (and (not (vl-catch-all-error-p result)) result)
    (progn
      (setq
        cleaned
        (if tol (mapcar (quote (lambda (poly) (rb03:remove-retraces poly (* 1.5 tol)))) result) result))
      (if
        (and
          (vl-every
            (quote (lambda (pair) (> (* (rb03:rbtk:area (car pair)) (rb03:rbtk:area (cadr pair))) 0.0)))
            (mapcar (quote list) result cleaned))
          (<=
            (abs (- (apply (quote +) (mapcar (quote rb03:rbtk:area) cleaned)) (nth 3 zone)))
            (max 1.0 (* 1e-07 (nth 3 zone))))
          (rb03:no-folds cleaned))
        cleaned))))
(defun
  rb03:unpack
  (/ item values)
  (setq item (car *rb03-record-tail*) *rb03-record-tail* (cdr *rb03-record-tail*))
  (cond
    ((equal item (quote (90 . -1)))
      (while
        (and *rb03-record-tail* (not (equal (car *rb03-record-tail*) (quote (90 . -2)))))
        (setq values (cons (rb03:unpack) values)))
      (if (null *rb03-record-tail*) (exit))
      (setq *rb03-record-tail* (cdr *rb03-record-tail*))
      (reverse values))
    ((member (car item) (quote (1 40 91))) (cdr item))
    (t (exit))))
(defun
  rb03:visit
  (id lo hi node / mid)
  (if
    (= lo hi)
    t
    (progn
      (setq mid (+ lo (fix (/ (- hi lo) 2))))
      (if
        (<= id mid)
        (cons (rb03:visit id lo mid (car node)) (cdr node))
        (cons (car node) (rb03:visit id (1+ mid) hi (cdr node)))))))
(defun
  rb03:visited
  (id lo hi node / mid)
  (if
    node
    (if
      (= lo hi)
      t
      (progn
        (setq mid (+ lo (fix (/ (- hi lo) 2))))
        (if (<= id mid) (rb03:visited id lo mid (car node)) (rb03:visited id (1+ mid) hi (cdr node)))))))
(defun
  rb03:zone-outline
  (zone / result tol phase offset snapped)
  (if
    (= (length (cadr zone)) 1)
    (cadr zone)
    (progn
      (setq result (rb03:try-split zone nil))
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
              (setq snapped (rb03:snapped-zone zone tol offset)))
            (if
              (setq result (rb03:try-split snapped tol))
              (setq
                result
                (mapcar
                  (quote (lambda (poly) (mapcar (quote (lambda (pt) (mapcar (quote +) pt offset))) poly)))
                  result))))))
      (if
        (null result)
        (progn (setq result (rb03:outline zone)) (if (and result (not (rb03:no-folds result))) (setq result nil))))
      result)))
(setq *rb03-rbtk-config* (quote ((diameters . (8 10 12 14 16 18 20 22 25 28 32)))))
(defun
  rb03:in-window
  (zone family box)
  (vl-every
    (quote
      (lambda
        (poly)
        (vl-every
          (quote
            (lambda
              (point)
              (rb03:inside-window (list nil nil (rb03:rbtk:world-point point (car family) (cadr family))) box)))
          poly)))
    (cadr zone)))
(defun
  rb03:adjacency
  (records / id record zone piece atoms index a b links)
  (setq id 0)
  (foreach
    record
    records
    (setq zone (car record))
    (foreach
      piece
      (cadr zone)
      (setq id (1+ id) atoms (cons (list id piece (rb03:rbtk:bounds piece) (car zone) (cadr record)) atoms))))
  (setq index (rb03:rbtk:index atoms))
  (foreach
    a
    atoms
    (foreach
      b
      (rb03:rb2:query (rb03:near (nth 2 a)) index)
      (if
        (and
          (> (car b) (car a))
          (/= (nth 3 a) (nth 3 b))
          (equal (nth 4 a) (nth 4 b))
          (rb03:edge-touch (cadr a) (cadr b)))
        (setq links (cons (list (nth 3 a) (nth 3 b)) (cons (list (nth 3 b) (nth 3 a)) links))))))
  (rb03:rbtk:relations links))
(defun
  rb03:groups
  (records / index neighbors limit used seed id front member-id group peer result)
  (if
    records
    (progn
      (setq
        index
        (rb03:rbtk:map (mapcar (quote (lambda (record) (cons (caar record) record))) records))
        neighbors
        (rb03:adjacency records)
        limit
        (apply (quote max) (mapcar (quote caar) records)))
      (foreach
        seed
        records
        (setq id (caar seed))
        (if
          (not (rb03:visited id 1 limit used))
          (progn
            (setq front (list id) used (rb03:visit id 1 limit used) group nil)
            (while
              front
              (setq member-id (car front) front (cdr front) group (cons (rb03:rbtk:get member-id index) group))
              (foreach
                peer
                (rb03:rbtk:get member-id neighbors)
                (if
                  (not (rb03:visited peer 1 limit used))
                  (setq used (rb03:visit peer 1 limit used) front (cons peer front)))))
            (setq result (cons (reverse group) result)))))
      (reverse result))))
(defun
  rb03:combine
  (group allowed / zone record piece members bounds low high area combined loops spec)
  (setq area 0.0 low (nth 4 (caar group)) high low)
  (foreach
    record
    group
    (setq
      zone
      (car record)
      low
      (min low (nth 4 zone))
      high
      (max high (nth 5 zone))
      bounds
      (rb03:rbtk:box-union bounds (nth 2 zone))
      area
      (+ area (nth 3 zone)))
    (foreach piece (cadr zone) (setq members (cons piece members))))
  (setq
    combined
    (list (caaar group) (reverse members) bounds area low high)
    spec
    (rb03:rbtk:choose (* 100.0 high) 1e-07 allowed))
  (if (and (equal spec (cadar group)) (setq loops (rb03:zone-outline combined))) (list combined spec loops)))
(defun
  rb03:plan
  (handoff
    box
    /
    family
    zone
    rows
    selected
    records
    group
    combined
    record
    spec
    loops
    map-verified
    allowed
    count-in
    count-out
    skipped
    failed)
  (setq
    map-verified
    (rb03:rbtk:map (nth 2 handoff))
    allowed
    (rb03:spec-options (rb03:rb2:g (quote spacing) (cadr handoff)) *rb03-rbtk-config*)
    count-in
    0
    count-out
    0
    skipped
    0
    failed
    0)
  (foreach
    family
    (caar handoff)
    (setq records nil selected nil)
    (foreach
      zone
      (nth 2 family)
      (if
        (rb03:in-window zone family box)
        (if
          (and
            (setq loops (rb03:rbtk:get (car zone) map-verified))
            (setq spec (rb03:rbtk:choose (* 100.0 (nth 5 zone)) 1e-07 allowed)))
          (setq records (cons (list zone spec loops) records) count-in (1+ count-in))
          (setq skipped (1+ skipped)))))
    (foreach
      group
      (rb03:groups (reverse records))
      (cond
        ((null (cdr group)) (setq selected (cons (car group) selected)))
        ((setq combined (rb03:combine group allowed)) (setq selected (cons combined selected)))
        (t (setq failed (1+ failed)) (foreach record group (setq selected (cons record selected))))))
    (if
      selected
      (setq
        rows
        (cons (list (car family) (cadr family) (reverse selected)) rows)
        count-out
        (+ count-out (length selected)))))
  (list (reverse rows) count-in count-out skipped failed))
(defun
  rb03:geometry
  (plan obstacles / family record poly spec label dxf out)
  (foreach
    family
    (car plan)
    (foreach
      record
      (nth 2 family)
      (foreach
        poly
        (nth 2 record)
        (setq
          out
          (cons
            (rb03:frame
              (mapcar (quote (lambda (pt) (rb03:rbtk:world-point pt (car family) (cadr family)))) poly)
              "RBMERGE-PREVIEW")
            out)))
      (setq spec (cadr record) label (strcat "D" (itoa (car spec)) "@" (rtos (cadr spec) 2 2)))
      (if (setq dxf (rb03:label (car record) family label "RBMERGE-PREVIEW" obstacles)) (setq out (cons dxf out)))))
  (reverse out))
(defun
  rb03:draw
  (geometry / result made data)
  (rb03:rbt:need
    (and (rb03:rbtio:ensure-layer "RBMERGE-PREVIEW" 4) (or (rbwf:tblsearch "APPID" "RBMERGE") (regapp "RBMERGE")))
    "无法建立第3步预览图层或标记。")
  (setq
    result
    (vl-catch-all-apply
      (quote
        (lambda
          ()
          (foreach
            data
            geometry
            (rb03:rbt:need
              (rbwf:entmake (append data (quote ((-3 ("RBMERGE" (1000 . "CELL-MERGE-1")))))))
              "无法写入第3步图元。")
            (setq made (cons (entlast) made)))))
      nil))
  (if (vl-catch-all-error-p result) (progn (foreach data made (entdel data)) (rb03:rbt:need nil "第3步预览未写入。")))
  made)
(defun
  rb03:handoff-memory
  (handoff)
  (if (and (listp handoff) (>= (length handoff) 4) (rb03:handoff-anchor (nth 3 handoff))) handoff))
(defun
  rbwf03:entry
  (/ *error* *rb03-rbtk-last-error* a b box result obstacles handoff entities anchor stored)
  (defun
    *error*
    (message)
    (princ (strcat "\n同规格归并停止：" (if *rb03-rbtk-last-error* *rb03-rbtk-last-error* message)))
    (princ))
  (rb03:rbt:need (> (getvar "CVPORT") 1) "请在模型空间使用。")
  (setq handoff (rb03:handoff-read))
  (if (null handoff) (setq handoff (rb03:handoff-memory *rbzone-handoff*)))
  (rb03:rbt:need handoff "本图没有可用的第2步分区数据。请APPLOAD新版02，运行RBZONE，看到可以运行RBMERGE后再试。")
  (setq a (rbwf:getpoint "\n框选要归并的第2步结果，第一个角点："))
  (rb03:rbt:need a "已取消。")
  (setq b (rbwf:getcorner a "\n对角点（请完整框住要归并的块）："))
  (rb03:rbt:need b "已取消。")
  (setq box (rb03:rbtk:bounds (list a b)))
  (rb03:rbt:need (and (> (rb03:span box 0) 0.0) (> (rb03:span box 1) 0.0)) "请框出有面积的范围。")
  (setq result (rb03:plan handoff box))
  (rb03:rbt:need (> (cadr result) 0) "框内没有完整且已通过轮廓检查的第2步分区。")
  (setq obstacles (car (rb03:source-check (list (quote (saved . t)) (cons (quote settings) (cadr handoff))) box)))
  (setq
    entities
    (rb03:draw (rb03:geometry result obstacles))
    anchor
    (vl-some
      (quote
        (lambda
          (en / data)
          (setq data (rbwf:entget en nil))
          (if (= (cdr (assoc 0 data)) "LWPOLYLINE") (cdr (assoc 5 data)))))
      entities)
    *rbmerge-handoff*
    (list result (cadr handoff) nil anchor)
    stored
    (vl-catch-all-apply (quote rb03:save-rect-handoff) (list *rbmerge-handoff*)))
  (princ
    (if
      (and stored (not (vl-catch-all-error-p stored)))
      "\n第3步数据已写入本图，可以运行RBRECT。"
      "\n第3步数据仅保留在本次会话，可以在当前图运行RBRECT。"))
  (princ (strcat "\n第3步预览：" (itoa (cadr result)) "块整理为" (itoa (nth 2 result)) "块。"))
  (if (> (nth 3 result) 0) (princ (strcat "\n" (itoa (nth 3 result)) "块第2步轮廓待核，未参与归并。")))
  (if (> (nth 4 result) 0) (princ (strcat "\n" (itoa (nth 4 result)) "组未通过归并复核，沿用第2步原范围。")))
  (princ "\n青色为第3步。可用RBVIEW输入03查看归并后的边界；RBMERGECLEAR清除第3步。")
  (princ))
(defun
  c:rbmergeclear
  (/ *error* *rb03-rbtk-last-error* ss i en data marked erased result)
  (defun
    *error*
    (message)
    (princ (strcat "\n清除停止：" (if *rb03-rbtk-last-error* *rb03-rbtk-last-error* message)))
    (princ))
  (setq ss (rbwf:ssget "_X" (quote ((8 . "RBMERGE-PREVIEW") (410 . "Model") (-3 ("RBMERGE"))))) i 0)
  (repeat
    (if ss (sslength ss) 0)
    (setq en (ssname ss i) i (1+ i) data (rbwf:entget en (quote ("RBMERGE"))))
    (if (equal (cdr (assoc 1000 (cdadr (assoc -3 data)))) "CELL-MERGE-1") (setq marked (cons en marked))))
  (if
    marked
    (progn
      (rb03:rbt:need (not (rb03:rbtf:locked "RBMERGE-PREVIEW")) "请先解锁第3步预览图层。")
      (setq
        result
        (vl-catch-all-apply
          (quote (lambda () (foreach en marked (if (entdel en) (setq erased (cons en erased)) (exit)))))
          nil))
      (if (vl-catch-all-error-p result) (progn (foreach en erased (entdel en)) (rb03:rbt:need nil "清除失败，旧预览已恢复。")))))
  (setq *rbmerge-handoff* nil)
  (vl-catch-all-apply (quote rb03:save-rect-handoff) (list nil))
  (princ (strcat "\n已清除第3步预览" (itoa (length erased)) "个。"))
  (princ))
(princ "\n已加载第3步：同规格归并（读取图内第2步结果）。命令 RBMERGE。")
(princ)
(defun c:rbmerge () (rbwf:run "03" 'rbwf03:entry))
(princ "\n第03步已加载，共用本组条件，已修复中文条件保存。RBVIEW查看，RBSTEPSET重设阈值。")
(princ)