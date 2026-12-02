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
  rb041:adjacency
  (records / id record zone piece atoms index a b links)
  (setq id 0)
  (foreach
    record
    records
    (setq zone (car record))
    (foreach
      piece
      (cadr zone)
      (setq id (1+ id) atoms (cons (list id piece (rb041:rbtk:bounds piece) (car zone) (cadr record)) atoms))))
  (setq index (rb041:rbtk:index atoms))
  (foreach
    a
    atoms
    (foreach
      b
      (rb041:rb2:query (rb041:near (nth 2 a)) index)
      (if
        (and
          (> (car b) (car a))
          (/= (nth 3 a) (nth 3 b))
          (equal (nth 4 a) (nth 4 b))
          (rb041:edge-touch (cadr a) (cadr b)))
        (setq links (cons (list (nth 3 a) (nth 3 b)) (cons (list (nth 3 b) (nth 3 a)) links))))))
  (rb041:rbtk:relations links))
(defun
  rb041:candidate-groups
  (records / index neighbors limit used seed id front member-id group peer result)
  (if
    records
    (progn
      (setq
        index
        (rb041:rbtk:map (mapcar (quote (lambda (record) (cons (caar record) record))) records))
        neighbors
        (rb041:candidate-adjacency records)
        limit
        (apply (quote max) (mapcar (quote caar) records)))
      (foreach
        seed
        records
        (setq id (caar seed))
        (if
          (not (rb041:visited id 1 limit used))
          (progn
            (setq front (list id) used (rb041:visit id 1 limit used) group nil)
            (while
              front
              (setq member-id (car front) front (cdr front) group (cons (rb041:rbtk:get member-id index) group))
              (foreach
                peer
                (rb041:rbtk:get member-id neighbors)
                (if
                  (not (rb041:visited peer 1 limit used))
                  (setq used (rb041:visit peer 1 limit used) front (cons peer front)))))
            (setq result (cons (reverse group) result)))))
      (reverse result))))
(defun
  rb041:center
  (poly / n)
  (setq n (float (length poly)))
  (list (/ (apply (quote +) (mapcar (quote car) poly)) n) (/ (apply (quote +) (mapcar (quote cadr) poly)) n)))
(defun
  rb041:combine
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
      (rb041:rbtk:box-union bounds (nth 2 zone))
      area
      (+ area (nth 3 zone)))
    (foreach piece (cadr zone) (setq members (cons piece members))))
  (setq
    combined
    (list (caaar group) (reverse members) bounds area low high)
    spec
    (rb041:rbtk:choose (* 100.0 high) 1e-07 allowed))
  (if (and (equal spec (cadar group)) (setq loops (rb041:zone-outline combined))) (list combined spec loops)))
(defun
  rb041:corners
  (box)
  (list
    (list (car box) (cadr box))
    (list (nth 2 box) (cadr box))
    (list (nth 2 box) (nth 3 box))
    (list (car box) (nth 3 box))))
(defun
  rb041:draw
  (geometry / result made data)
  (rb041:rbt:need
    (and (rb041:rbtio:ensure-layer "RBMERGE-PREVIEW" 4) (or (rbwf:tblsearch "APPID" "RBMERGE") (regapp "RBMERGE")))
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
            (rb041:rbt:need
              (rbwf:entmake (append data (quote ((-3 ("RBMERGE" (1000 . "CELL-MERGE-1")))))))
              "无法写入第3步图元。")
            (setq made (cons (entlast) made)))))
      nil))
  (if (vl-catch-all-error-p result) (progn (foreach data made (entdel data)) (rb041:rbt:need nil "第3步预览未写入。")))
  made)
(defun
  rb041:edge-touch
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
          (<= (abs (rb041:rbtk:cross p q u)) (* tol (distance p q)))
          (<= (abs (rb041:rbtk:cross p q v)) (* tol (distance p q))))
        (setq shared t))))
  shared)
(defun
  rb041:frame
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
  rb041:geometry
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
            (rb041:frame
              (mapcar (quote (lambda (pt) (rb041:rbtk:world-point pt (car family) (cadr family)))) poly)
              "RBMERGE-PREVIEW")
            out)))
      (setq spec (cadr record) label (strcat "D" (itoa (car spec)) "@" (rtos (cadr spec) 2 2)))
      (if (setq dxf (rb041:label (car record) family label "RBMERGE-PREVIEW" obstacles)) (setq out (cons dxf out)))))
  (reverse out))
(defun
  rb041:groups
  (records / index neighbors limit used seed id front member-id group peer result)
  (if
    records
    (progn
      (setq
        index
        (rb041:rbtk:map (mapcar (quote (lambda (record) (cons (caar record) record))) records))
        neighbors
        (rb041:adjacency records)
        limit
        (apply (quote max) (mapcar (quote caar) records)))
      (foreach
        seed
        records
        (setq id (caar seed))
        (if
          (not (rb041:visited id 1 limit used))
          (progn
            (setq front (list id) used (rb041:visit id 1 limit used) group nil)
            (while
              front
              (setq member-id (car front) front (cdr front) group (cons (rb041:rbtk:get member-id index) group))
              (foreach
                peer
                (rb041:rbtk:get member-id neighbors)
                (if
                  (not (rb041:visited peer 1 limit used))
                  (setq used (rb041:visit peer 1 limit used) front (cons peer front)))))
            (setq result (cons (reverse group) result)))))
      (reverse result))))
(defun
  rb041:handoff-anchor
  (handle / en data)
  (if
    (and
      (eq (type handle) (quote str))
      (setq en (handent handle))
      (setq data (rbwf:entget en (quote ("RBMERGE")))))
    (and (= (cdr (assoc 0 data)) "LWPOLYLINE") (equal (cdr (assoc 1000 (cdadr (assoc -3 data)))) "CELL-MERGE-1"))))
(defun
  rb041:handoff-memory
  (handoff)
  (if (and (listp handoff) (>= (length handoff) 4) (rb041:handoff-anchor (nth 3 handoff))) handoff))
(defun
  rb041:handoff-read
  (/ data content handle value *rb041-record-tail*)
  (if
    (setq data (rbwf:dictsearch (namedobjdict) "RBMERGE_STEP3_V1"))
    (progn
      (setq content (member (quote (1 . "RBMERGE-STEP3-1")) data) handle (cdr (cadr content)))
      (if
        (and content (rb041:handoff-anchor handle))
        (progn
          (setq *rb041-record-tail* (cddr content) value (vl-catch-all-apply (quote rb041:unpack) nil))
          (if
            (and
              (not (vl-catch-all-error-p value))
              (= (length value) 4)
              (null *rb041-record-tail*)
              (numberp (cadr value))
              (> (cadr value) 0))
            (list
              (car value)
              (list (cons (quote spacing) (cadr value)) (cons (quote text-layer) (nth 2 value)))
              (nth 3 value)
              handle)))))))
(defun
  rb041:in-window
  (zone family box)
  (vl-every
    (quote
      (lambda
        (poly)
        (vl-every
          (quote
            (lambda
              (point)
              (rb041:inside-window (list nil nil (rb041:rbtk:world-point point (car family) (cadr family))) box)))
          poly)))
    (cadr zone)))
(defun rb041:inside-window (number box) (rb041:rbz:within (trans (append (nth 2 number) (quote (0.0))) 0 1) box))
(defun
  rb041:label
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
    (min 180.0 (/ (min (rb041:span (nth 2 zone) 0) (rb041:span (nth 2 zone) 1)) 5.0))
    center
    (rb041:center (rb041:corners (nth 2 zone)))
    metrics
    (textbox (list (quote (0 . "TEXT")) (quote (7 . "Standard")) (cons 1 label) (quote (40 . 1.0))))
    w
    (if metrics (+ (- (caadr metrics) (caar metrics)) 0.3) (strlen label))
    h
    (if metrics (+ (- (cadadr metrics) (cadar metrics)) 0.35) 1.5))
  (foreach piece (cadr zone) (foreach p (rb041:sites piece) (setq options (cons (cons p piece) options))))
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
              (setq corner (rb041:corners (append (mapcar (quote -) p dims) (mapcar (quote +) p dims))))
              (vl-every
                (quote (lambda (pt) (eq (quote inside) (rb041:rbtk:inside pt (cdr candidate) 0.001))))
                corner)
              (not
                (rb041:rb2:query
                  (rb041:rbtk:bounds
                    (mapcar (quote (lambda (pt) (rb041:rbtk:world-point pt (car item) (cadr item)))) corner))
                  obstacles)))
            (setq
              best
              score
              result
              (rb041:mark
                (rb041:rbtk:world-point p (car item) (cadr item))
                size
                label
                (rb041:rbtk:readable (cadr item))
                layer)))))))
  result)
(defun
  rb041:mark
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
(defun rb041:near (box) (list (- (car box) 0.01) (- (cadr box) 0.01) (+ (nth 2 box) 0.01) (+ (nth 3 box) 0.01)))
(defun
  rb041:no-folds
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
        (cons (list id segment (rb041:rbtk:bounds segment)) edges))))
  (setq tree (rb041:rbtk:index edges))
  (while
    (and edges (not fold))
    (setq edge (car edges) edges (cdr edges))
    (foreach
      peer
      (rb041:rb2:query (rb041:near (nth 2 edge)) tree)
      (if (and (> (car peer) (car edge)) (rb041:edge-touch (cadr edge) (cadr peer))) (setq fold t))))
  (not fold))
(defun
  rb041:outline
  (zone / loops *rb041-rbtk-last-error*)
  (if
    (= (length (cadr zone)) 1)
    (cadr zone)
    (progn
      (setq loops (vl-catch-all-apply (quote rb041:trace) (list zone nil)))
      (if (vl-catch-all-error-p loops) (setq loops nil))
      (if
        (and (null loops) (<= (length (cadr zone)) 200))
        (progn
          (setq loops (vl-catch-all-apply (quote rb041:trace) (list zone t)))
          (if (vl-catch-all-error-p loops) (setq loops nil))))
      loops)))
(defun
  rb041:outside-caps
  (poly bounds cap-tree / origin local caps)
  (setq caps (rb041:rb2:polys bounds cap-tree))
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
          (quote (lambda (cap) (> (abs (rb041:rbtk:area (rb041:rbt:intersection local cap))) 1e-06)))
          caps))
      (mapcar
        (quote (lambda (piece) (mapcar (quote (lambda (pt) (mapcar (quote +) pt origin))) piece)))
        (rb041:rbt:clip-cts local caps)))))
(defun rb041:overlap (a b axis) (- (min (nth (+ axis 2) a) (nth (+ axis 2) b)) (max (nth axis a) (nth axis b))))
(defun
  rb041:plan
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
    (rb041:rbtk:map (nth 2 handoff))
    allowed
    (rb041:spec-options (rb041:rb2:g (quote spacing) (cadr handoff)) *rb041-rbtk-config*)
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
        (rb041:in-window zone family box)
        (if
          (and
            (setq loops (rb041:rbtk:get (car zone) map-verified))
            (setq spec (rb041:rbtk:choose (* 100.0 (nth 5 zone)) 1e-07 allowed)))
          (setq records (cons (list zone spec loops) records) count-in (1+ count-in))
          (setq skipped (1+ skipped)))))
    (foreach
      group
      (rb041:groups (reverse records))
      (cond
        ((null (cdr group)) (setq selected (cons (car group) selected)))
        ((setq combined (rb041:combine group allowed)) (setq selected (cons combined selected)))
        (t (setq failed (1+ failed)) (foreach record group (setq selected (cons record selected))))))
    (if
      selected
      (setq
        rows
        (cons (list (car family) (cadr family) (reverse selected)) rows)
        count-out
        (+ count-out (length selected)))))
  (list (reverse rows) count-in count-out skipped failed))
(defun rb041:rb2:g (k p) (cdr (assoc k p)))
(defun rb041:rb2:polys (box tree) (mapcar (quote cadr) (rb041:rb2:query box tree)))
(defun rb041:rb2:put (k v p) (if (assoc k p) (subst (cons k v) (assoc k p) p) (cons (cons k v) p)))
(defun
  rb041:rb2:query
  (box tree / out cell)
  (if
    (and tree (rb041:rbt:bounds-overlap box (car tree)))
    (if
      (cadr tree)
      (progn
        (foreach cell (cadr tree) (if (rb041:rbt:bounds-overlap box (nth 2 cell)) (setq out (cons cell out))))
        out)
      (append (rb041:rb2:query box (nth 2 tree)) (rb041:rb2:query box (nth 3 tree))))))
(defun
  rb041:rb42:cap-name
  (layer / upper)
  (setq upper (strcase layer))
  (or (wcmatch layer "*承台*,*承臺*") (wcmatch upper "*PILE*CAP*,CAP,CAPS,CT")))
(defun
  rb041:rbt:bounds-overlap
  (a b)
  (and (< (car a) (nth 2 b)) (< (car b) (nth 2 a)) (< (cadr a) (nth 3 b)) (< (cadr b) (nth 3 a))))
(defun
  rb041:rbt:clean-poly
  (ps / result p)
  (foreach p ps (if (or (null result) (> (distance p (car result)) 1e-05)) (setq result (cons p result))))
  (setq result (reverse result))
  (if
    (and (> (length result) 1) (< (distance (car result) (last result)) 1e-05))
    (setq result (reverse (cdr (reverse result)))))
  (if (and (>= (length result) 3) (> (abs (rb041:rbtk:area result)) 0.0001)) result))
(defun
  rb041:rbt:clip-cts
  (ps cts / parts nextpart ct piece)
  (setq parts (list ps))
  (foreach
    ct
    cts
    (setq nextpart nil)
    (foreach piece parts (setq nextpart (append nextpart (rb041:rbt:subtract piece ct))))
    (setq parts nextpart))
  parts)
(defun
  rb041:rbt:conform
  (polys / allpoints points item p tail a b len2 ratio candidates q vertices)
  (foreach item polys (foreach p (cadr item) (setq allpoints (cons p allpoints))))
  (setq allpoints (rb041:rbtk:sorted allpoints))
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
                (<= (abs (rb041:rbtk:cross a b p)) (* 0.001 (sqrt len2))))
              (setq candidates (cons (list ratio p) candidates))))))
      (setq candidates (vl-sort candidates (quote (lambda (x y) (< (car x) (car y))))))
      (foreach
        q
        candidates
        (if
          (or (null vertices) (> (distance (car vertices) (cadr q)) 0.001))
          (setq vertices (cons (cadr q) vertices)))))
    (setq vertices (reverse vertices) points (cons (list (car item) vertices (rb041:rbtk:bounds vertices)) points)))
  (reverse points))
(defun
  rb041:rbt:half
  (ps a b sign / out prev dp dc curr ratio hit)
  (if
    ps
    (progn
      (setq prev (last ps) dp (* sign (rb041:rbtk:cross a b prev)))
      (foreach
        curr
        ps
        (setq dc (* sign (rb041:rbtk:cross a b curr)))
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
      (rb041:rbt:clean-poly (reverse out)))))
(defun
  rb041:rbt:intersection
  (subject clip / tail remaining)
  (if (< (rb041:rbtk:area clip) 0.0) (setq clip (reverse clip)))
  (setq remaining subject tail (append clip (list (car clip))))
  (while
    (and remaining (cdr tail))
    (setq remaining (rb041:rbt:half remaining (car tail) (cadr tail) 1.0) tail (cdr tail)))
  remaining)
(defun rb041:rbt:need (test message) (if (not test) (rb041:rbtk:fail message)))
(defun
  rb041:rbt:subtract
  (subject cutter / remaining out outside tail)
  (if (< (rb041:rbtk:area cutter) 0.0) (setq cutter (reverse cutter)))
  (setq remaining subject tail (append cutter (list (car cutter))))
  (while
    (and remaining (cdr tail))
    (setq outside (rb041:rbt:half remaining (car tail) (cadr tail) -1.0))
    (if outside (setq out (cons outside out)))
    (setq remaining (rb041:rbt:half remaining (car tail) (cadr tail) 1.0) tail (cdr tail)))
  (reverse out))
(defun
  rb041:rbtf:locked
  (layer / data)
  (setq data (rbwf:tblsearch "LAYER" layer))
  (or (null data) (/= 0 (logand 4 (cdr (assoc 70 data))))))
(defun
  rb041:rbtf:number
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
  rb041:rbtf:text
  (data / result pair)
  (setq result "")
  (foreach pair data (if (member (car pair) (quote (1 3))) (setq result (strcat result (cdr pair)))))
  result)
(defun
  rb041:rbtio:ensure-layer
  (name color)
  (if
    (rbwf:tblsearch "LAYER" name)
    (not (rb041:rbtf:locked name))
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
  rb041:rbtk:allowed
  (/ dia spacing result)
  (foreach
    dia
    (rb041:rbtk:cfg (quote diameters))
    (foreach
      spacing
      (rb041:rbtk:cfg (quote spacings))
      (setq result (cons (list (rb041:rbtk:bar-area dia spacing) dia spacing) result))))
  (vl-sort
    result
    (quote
      (lambda (a b) (rb041:rbtk:less (list (car a) (cadr a) (- (caddr a))) (list (car b) (cadr b) (- (caddr b))))))))
(defun
  rb041:rbtk:anchor
  (data / h v p)
  (setq h (if (assoc 72 data) (cdr (assoc 72 data)) 0) v (if (assoc 73 data) (cdr (assoc 73 data)) 0))
  (if
    (and (= (cdr (assoc 0 data)) "TEXT") (rb041:rbtk:xy data) (not (member h (quote (3 5)))))
    (progn
      (setq p (cdr (assoc (if (or (/= h 0) (/= v 0)) 11 10) data)))
      (if (and p (or (< (length p) 3) (< (abs (caddr p)) 1e-06))) (list (car p) (cadr p))))))
(defun rb041:rbtk:angle-key (angle) (rb041:rbtk:round-even (/ (rb041:rbtk:axis-angle angle) 1e-06)))
(defun
  rb041:rbtk:area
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
  rb041:rbtk:axis-angle
  (angle)
  (setq angle (rem angle pi))
  (if (< angle 0.0) (setq angle (+ angle pi)))
  (if (< (min angle (- pi angle)) 1e-10) 0.0 angle))
(defun rb041:rbtk:bar-area (diameter spacing) (/ (* (/ (* pi (* diameter diameter)) 4.0) 1000.0) spacing))
(defun
  rb041:rbtk:boundary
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
    (rb041:rbtk:sorted handles)
    (setq vertices (rb041:rbtk:get handle polygons))
    (if (< (rb041:rbtk:area vertices) 0) (setq vertices (reverse vertices)))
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
        (rb041:rbtk:pkey a tol)
        kb
        (rb041:rbtk:pkey b tol)
        coordinates
        (cons (list ka counter a) (cons (list kb (1+ counter) b) coordinates))
        counter
        (+ counter 2)
        edges
        (cons (list (if (rb041:rbtk:less ka kb) (list ka kb) (list kb ka)) handle ka kb) edges))))
  (setq ordered (rb041:rbtk:sorted coordinates))
  (while
    ordered
    (setq key (caar ordered) coords (cons (cons key (caddar ordered)) coords))
    (while (and ordered (equal key (caar ordered))) (setq ordered (cdr ordered))))
  (setq coords (rb041:rbtk:map coords) ordered (rb041:rbtk:sorted edges))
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
      (t (rb041:rbtk:fail "网格边重复或重叠，无法生成可靠边界。"))))
  (setq pending (rb041:rbtk:sorted pending))
  (foreach edge pending (setq outpairs (cons edge outpairs) inpairs (cons (reverse edge) inpairs)))
  (setq outgoing (rb041:rbtk:relations outpairs) incoming (rb041:rbtk:relations inpairs))
  (foreach
    edge
    pending
    (setq ka (car edge) kb (cadr edge))
    (if
      (/= (length (rb041:rbtk:get ka outgoing)) (length (rb041:rbtk:get ka incoming)))
      (rb041:rbtk:fail "网格边界不平衡，请检查网格是否连续。"))
    (setq
      a
      (rb041:rbtk:get ka coords)
      b
      (rb041:rbtk:get kb coords)
      reverse-angle
      (atan (- (cadr a) (cadr b)) (- (car a) (car b)))
      best
      nil
      best-delta
      nil)
    (foreach
      candidate
      (rb041:rbtk:get kb outgoing)
      (setq
        a
        (rb041:rbtk:get candidate coords)
        delta
        (rem (- reverse-angle (atan (- (cadr a) (cadr b)) (- (car a) (car b)))) (* 2.0 pi)))
      (if (< delta 0) (setq delta (+ delta (* 2.0 pi))))
      (if
        (or (null best) (< delta best-delta) (and (= delta best-delta) (rb041:rbtk:less candidate best)))
        (setq best candidate best-delta delta)))
    (setq successor (list kb best) successors (cons (cons edge successor) successors) used (cons successor used)))
  (if (/= (length (rb041:rbtk:sorted used)) (length pending)) (rb041:rbtk:fail "网格边界存在交叉或不连续，未绘图。"))
  (setq tree (rb041:rbtk:map successors))
  (while
    pending
    (setq start (car pending) current start walk nil count 0)
    (while
      (or (= count 0) (not (equal current start)))
      (if (not (member current pending)) (rb041:rbtk:fail "网格边界未闭合，未绘图。"))
      (setq
        walk
        (cons (car current) walk)
        pending
        (vl-remove current pending)
        current
        (rb041:rbtk:get current tree)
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
          (setq part (cons key part) points (mapcar (quote (lambda (k) (rb041:rbtk:get k coords))) part) stack hit)
          (if
            (or (< (length points) 3) (< (abs (rb041:rbtk:area points)) (* tol tol)))
            (rb041:rbtk:fail "网格边界退化，未绘图。"))
          (setq loops (cons points loops)))
        (setq stack (cons key stack)))))
  (reverse loops))
(defun
  rb041:rbtk:bounds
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
  rb041:rbtk:box-union
  (a b)
  (if a (list (min (car a) (car b)) (min (cadr a) (cadr b)) (max (nth 2 a) (nth 2 b)) (max (nth 3 a) (nth 3 b))) b))
(defun rb041:rbtk:cfg (key) (cdr (assoc key *rb041-rbtk-config*)))
(defun
  rb041:rbtk:choose
  (deficit epsilon allowed / found)
  (while
    (and allowed (null found))
    (if (>= (+ (caar allowed) epsilon) deficit) (setq found (cdar allowed)))
    (setq allowed (cdr allowed)))
  found)
(defun
  rb041:rbtk:cross
  (a b c)
  (- (* (- (car b) (car a)) (- (cadr c) (cadr b))) (* (- (cadr b) (cadr a)) (- (car c) (car b)))))
(defun rb041:rbtk:drop (n items) (repeat n (setq items (cdr items))) items)
(defun rb041:rbtk:fail (message) (setq *rbwf-last-error* message) (setq *rb041-rbtk-last-error* message) (exit))
(defun
  rb041:rbtk:get
  (key tree / found result entry)
  (while
    (and tree (not found))
    (setq entry (car tree))
    (cond
      ((equal key (car entry)) (setq result (cdr entry) found t))
      ((rb041:rbtk:less key (car entry)) (setq tree (cadr tree)))
      (t (setq tree (caddr tree)))))
  result)
(defun
  rb041:rbtk:index
  (cells / box cell axis ordered half left right)
  (foreach cell cells (setq box (rb041:rbtk:box-union box (nth 2 cell))))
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
        (rb041:rbtk:index (rb041:rbtk:take half ordered))
        right
        (rb041:rbtk:index (rb041:rbtk:drop half ordered)))
      (list box nil left right))))
(defun
  rb041:rbtk:inside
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
  rb041:rbtk:less
  (a b)
  (cond
    ((equal a b) nil)
    ((and (listp a) (listp b))
      (while (and a b (equal (car a) (car b))) (setq a (cdr a) b (cdr b)))
      (cond ((null a) (not (null b))) ((null b) nil) (t (rb041:rbtk:less (car a) (car b)))))
    (t (< a b))))
(defun
  rb041:rbtk:local-points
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
  rb041:rbtk:map
  (entries / *rb041-rbtk-map-tail*)
  (setq *rb041-rbtk-map-tail* (vl-sort entries (quote (lambda (a b) (rb041:rbtk:less (car a) (car b))))))
  (rb041:rbtk:map-count (length *rb041-rbtk-map-tail*)))
(defun
  rb041:rbtk:map-count
  (n / left entry right half)
  (if
    (> n 0)
    (progn
      (setq
        half
        (fix (/ n 2))
        left
        (rb041:rbtk:map-count half)
        entry
        (car *rb041-rbtk-map-tail*)
        *rb041-rbtk-map-tail*
        (cdr *rb041-rbtk-map-tail*)
        right
        (rb041:rbtk:map-count (- n half 1)))
      (list entry left right))))
(defun
  rb041:rbtk:pkey
  (p tol)
  (list (rb041:rbtk:round-even (/ (car p) tol)) (rb041:rbtk:round-even (/ (cadr p) tol))))
(defun
  rb041:rbtk:readable
  (angle)
  (setq angle (rem angle (* 2.0 pi)))
  (if (< angle 0) (setq angle (+ angle (* 2.0 pi))))
  (if (and (> angle (/ pi 2.0)) (<= angle (* pi 1.5))) (rem (+ angle pi) (* 2.0 pi)) angle))
(defun
  rb041:rbtk:relations
  (pairs / ordered key vals entries pair)
  (setq ordered (rb041:rbtk:sorted pairs))
  (while
    ordered
    (setq key (caar ordered) vals nil)
    (while (and ordered (equal key (caar ordered))) (setq vals (cons (cadar ordered) vals) ordered (cdr ordered)))
    (setq entries (cons (cons key (reverse vals)) entries)))
  (rb041:rbtk:map entries))
(defun
  rb041:rbtk:round-even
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
(defun rb041:rbtk:sorted (items) (vl-sort items (quote rb041:rbtk:less)))
(defun
  rb041:rbtk:take
  (n items / out)
  (repeat n (setq out (cons (car items) out) items (cdr items)))
  (reverse out))
(defun
  rb041:rbtk:vertices
  (data / points pair valid signs n tail value)
  (setq
    valid
    (and
      (= (cdr (assoc 0 data)) "LWPOLYLINE")
      (assoc 70 data)
      (/= 0 (logand 1 (cdr (assoc 70 data))))
      (rb041:rbtk:xy data)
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
          (rb041:rbtk:cross (car tail) (cadr tail) (caddr tail))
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
  rb041:rbtk:world-point
  (p origin angle)
  (list
    (+ (car origin) (* (cos angle) (car p)) (- (* (sin angle) (cadr p))))
    (+ (cadr origin) (* (sin angle) (car p)) (* (cos angle) (cadr p)))))
(defun
  rb041:rbtk:xy
  (data / normal)
  (setq normal (cdr (assoc 210 data)))
  (or (null normal) (equal normal (quote (0.0 0.0 1.0)) 1e-09)))
(defun
  rb041:rbz:within
  (point box)
  (and box (<= (car box) (car point) (nth 2 box)) (<= (cadr box) (cadr point) (nth 3 box))))
(defun
  rb041:record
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
          (rb041:rbtk:axis-angle (atan (cadr axis) (car axis)))
          layer)))))
(defun
  rb041:remove-retraces
  (poly tol / count scan remaining changed)
  (setq changed t)
  (while
    (and changed (> (setq count (length poly)) 4))
    (setq scan (append poly poly) remaining count changed nil)
    (while
      (and (> remaining 0) (not changed))
      (if
        (and (<= (distance (car scan) (caddr scan)) tol) (> (distance (car scan) (cadr scan)) (* 10.0 tol)))
        (setq poly (cons (car scan) (rb041:rbtk:take (- count 3) (cdddr scan))) changed t)
        (setq scan (cdr scan) remaining (1- remaining)))))
  poly)
(defun
  rb041:sites
  (piece / center out p q tail)
  (setq center (rb041:center piece) out (list center) tail (append piece (list (car piece))))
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
  rb041:snap-piece
  (poly tol offset / result point key)
  (foreach
    point
    poly
    (setq key (mapcar (quote (lambda (n) (* n tol))) (rb041:rbtk:pkey (mapcar (quote -) point offset) tol)))
    (if (not (equal key (car result))) (setq result (cons key result))))
  (if (equal (car result) (last result)) (setq result (cdr result)))
  (reverse result))
(defun
  rb041:snapped-zone
  (zone tol offset / result poly snapped bounds width height invalid)
  (foreach
    poly
    (cadr zone)
    (setq snapped (rb041:snap-piece poly tol offset))
    (if
      (and (>= (length snapped) 3) (> (abs (rb041:rbtk:area snapped)) (* tol tol)))
      (setq result (cons snapped result))
      (progn
        (setq bounds (rb041:rbtk:bounds poly) width (rb041:span bounds 0) height (rb041:span bounds 1))
        (if (> (abs (rb041:rbtk:area poly)) (* tol (+ width height tol))) (setq invalid t)))))
  (if (and result (not invalid)) (cons (car zone) (cons (reverse result) (cddr zone)))))
(defun
  rb041:source-box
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
    (rb041:rbtk:bounds
      (mapcar
        (quote (lambda (p) (rb041:rbtk:world-point p start angle)))
        (rb041:corners
          (list
            (- (caar measured) (* 0.15 h))
            (- (cadar measured) (* 0.15 h))
            (+ (caadr measured) (* 0.15 h))
            (+ (cadadr measured) (* 0.15 h))))))))
(defun
  rb041:source-check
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
  (setq source-layer (rb041:rb2:g (quote text-layer) (rb041:rb2:g (quote settings) audit)) id 0 i 0)
  (foreach
    row
    (rb041:rb2:g (quote cells) audit)
    (foreach number (rb041:rb2:g (quote numbers) row) (setq handles (cons (cons (car number) t) handles))))
  (foreach
    number
    (rb041:rb2:g (quote unplaced) audit)
    (setq handles (cons (cons (car number) t) handles) unresolved (cons (list (nth 2 number) nil) unresolved)))
  (setq known (rb041:rbtk:map handles) ss (rbwf:ssget "_X" (quote ((0 . "TEXT") (410 . "Model")))))
  (repeat
    (if ss (sslength ss) 0)
    (setq data (rbwf:entget (ssname ss i) nil) i (1+ i))
    (if
      (and
        (= (cdr (assoc 8 data)) source-layer)
        (setq value (rb041:rbtf:number (rb041:rbtf:text data)))
        (setq anchor (rb041:rbtk:anchor data))
        (rb041:inside-window (list nil nil anchor) box))
      (progn
        (if
          (and
            (not (rb041:rb2:g (quote saved) audit))
            (> value 0.0)
            (not (rb041:rbtk:get (cdr (assoc 5 data)) known)))
          (setq missing (cons (list anchor (cdr (assoc 40 data))) missing)))
        (if
          (setq text-box (rb041:source-box data))
          (setq id (1+ id) obstacles (cons (list id nil text-box) obstacles))))))
  (list (rb041:rbtk:index obstacles) missing unresolved))
(defun rb041:span (box axis) (- (nth (+ axis 2) box) (nth axis box)))
(defun
  rb041:spec-options
  (spacing config / *rb041-rbtk-config*)
  (setq *rb041-rbtk-config* (rb041:rb2:put (quote spacings) (list spacing) config))
  (rb041:rbtk:allowed))
(defun
  rb041:split-edges
  (members / id nodes poly point tree out split tail a b edge len t0 pts entry)
  (setq id 0)
  (foreach
    poly
    members
    (foreach point poly (setq id (1+ id) nodes (cons (list id point (rb041:rbtk:bounds (list point))) nodes))))
  (setq tree (rb041:rbtk:index nodes))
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
          (rb041:rb2:query (rb041:near (rb041:rbtk:bounds (list a b))) tree)
          (setq
            point
            (cadr entry)
            t0
            (/ (+ (* (car edge) (- (car point) (car a))) (* (cadr edge) (- (cadr point) (cadr a)))) len))
          (if
            (and (> t0 0.001) (< t0 (- len 0.001)) (<= (abs (rb041:rbtk:cross a b point)) (* 0.001 len)))
            (setq pts (cons (list t0 point) pts)))))
      (setq split (cons a split))
      (foreach
        entry
        (rb041:rbtk:sorted pts)
        (if (> (distance (cadr entry) (car split)) 0.001) (setq split (cons (cadr entry) split)))))
    (setq out (cons (reverse split) out)))
  (reverse out))
(defun
  rb041:trace
  (zone conform / members id poly indexed loops area outer)
  (setq members (cadr zone) id 0 area 0.0 outer 0)
  (foreach poly members (setq id (1+ id) indexed (cons (list id poly (rb041:rbtk:bounds poly)) indexed)))
  (if conform (setq indexed (rb041:rbt:conform indexed)))
  (setq
    loops
    (rb041:rbtk:boundary
      (mapcar (quote car) indexed)
      (rb041:rbtk:map (mapcar (quote (lambda (item) (cons (car item) (cadr item)))) indexed))
      0.001))
  (foreach
    poly
    loops
    (setq area (+ area (rb041:rbtk:area poly)))
    (if (> (rb041:rbtk:area poly) 0.0) (setq outer (1+ outer))))
  (if (and (= outer 1) (<= (abs (- area (nth 3 zone))) (max 1.0 (* 1e-07 (nth 3 zone))))) loops))
(defun
  rb041:try-split
  (zone tol / result cleaned *rb041-rbtk-last-error*)
  (setq
    result
    (vl-catch-all-apply
      (quote (lambda () (rb041:trace (cons (car zone) (cons (rb041:split-edges (cadr zone)) (cddr zone))) nil)))
      nil))
  (if
    (and (not (vl-catch-all-error-p result)) result)
    (progn
      (setq
        cleaned
        (if tol (mapcar (quote (lambda (poly) (rb041:remove-retraces poly (* 1.5 tol)))) result) result))
      (if
        (and
          (vl-every
            (quote (lambda (pair) (> (* (rb041:rbtk:area (car pair)) (rb041:rbtk:area (cadr pair))) 0.0)))
            (mapcar (quote list) result cleaned))
          (<=
            (abs (- (apply (quote +) (mapcar (quote rb041:rbtk:area) cleaned)) (nth 3 zone)))
            (max 1.0 (* 1e-07 (nth 3 zone))))
          (rb041:no-folds cleaned))
        cleaned))))
(defun
  rb041:unpack
  (/ item values)
  (setq item (car *rb041-record-tail*) *rb041-record-tail* (cdr *rb041-record-tail*))
  (cond
    ((equal item (quote (90 . -1)))
      (while
        (and *rb041-record-tail* (not (equal (car *rb041-record-tail*) (quote (90 . -2)))))
        (setq values (cons (rb041:unpack) values)))
      (if (null *rb041-record-tail*) (exit))
      (setq *rb041-record-tail* (cdr *rb041-record-tail*))
      (reverse values))
    ((member (car item) (quote (1 40 91))) (cdr item))
    (t (exit))))
(defun
  rb041:visit
  (id lo hi node / mid)
  (if
    (= lo hi)
    t
    (progn
      (setq mid (+ lo (fix (/ (- hi lo) 2))))
      (if
        (<= id mid)
        (cons (rb041:visit id lo mid (car node)) (cdr node))
        (cons (car node) (rb041:visit id (1+ mid) hi (cdr node)))))))
(defun
  rb041:visited
  (id lo hi node / mid)
  (if
    node
    (if
      (= lo hi)
      t
      (progn
        (setq mid (+ lo (fix (/ (- hi lo) 2))))
        (if (<= id mid) (rb041:visited id lo mid (car node)) (rb041:visited id (1+ mid) hi (cdr node)))))))
(defun
  rb041:zone-outline
  (zone / result tol phase offset snapped)
  (if
    (= (length (cadr zone)) 1)
    (cadr zone)
    (progn
      (setq result (rb041:try-split zone nil))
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
              (setq snapped (rb041:snapped-zone zone tol offset)))
            (if
              (setq result (rb041:try-split snapped tol))
              (setq
                result
                (mapcar
                  (quote (lambda (poly) (mapcar (quote (lambda (pt) (mapcar (quote +) pt offset))) poly)))
                  result))))))
      (if
        (null result)
        (progn
          (setq result (rb041:outline zone))
          (if (and result (not (rb041:no-folds result))) (setq result nil))))
      result)))
(defun
  rb041:area
  (poly / origin)
  (if
    poly
    (progn
      (setq origin (car poly))
      (abs (rb041:rbtk:area (mapcar (quote (lambda (pt) (mapcar (quote -) pt origin))) poly))))
    0.0))
(defun rb041:box-area (box) (* (rb041:span box 0) (rb041:span box 1)))
(defun
  rb041:leaf
  (pieces / poly bounds area)
  (setq area 0.0)
  (foreach
    poly
    pieces
    (setq bounds (rb041:rbtk:box-union bounds (rb041:rbtk:bounds poly)) area (+ area (rb041:area poly))))
  (if (> area 0.01) (list bounds pieces area)))
(defun
  rb041:split
  (leaf axis cut / a b poly bounds first second p)
  (if (= axis 0) (setq a (list cut 0.0) b (list cut 1.0)) (setq a (list 1.0 cut) b (list 0.0 cut)))
  (foreach
    poly
    (cadr leaf)
    (setq bounds (rb041:rbtk:bounds poly))
    (cond
      ((<= (nth (+ axis 2) bounds) cut) (setq first (cons poly first)))
      ((>= (nth axis bounds) cut) (setq second (cons poly second)))
      (t
        (if (setq p (rb041:rbt:half poly a b 1.0)) (setq first (cons p first)))
        (if (setq p (rb041:rbt:half poly a b -1.0)) (setq second (cons p second))))))
  (if (and (setq first (rb041:leaf first)) (setq second (rb041:leaf second))) (list first second)))
(defun
  rb041:hole-area
  (box holes / hole area rectangle)
  (setq area 0.0)
  (foreach
    hole
    holes
    (if
      (rb041:rbt:bounds-overlap box (car hole))
      (progn
        (if (null rectangle) (setq rectangle (rb041:corners box)))
        (setq area (+ area (rb041:area (rb041:rbt:intersection (cadr hole) rectangle)))))))
  area)
(defun
  rb041:complete-split
  (leaf pair)
  (<= (abs (- (+ (nth 2 (car pair)) (nth 2 (cadr pair))) (nth 2 leaf))) (max 1.0 (* 1e-07 (nth 2 leaf)))))
(defun
  rb041:cuts
  (box axis points holes / lo hi gap positions length-list index sample coord hole h)
  (setq lo (nth axis box) hi (nth (+ axis 2) box) gap (max 0.01 (* 0.005 (- hi lo))))
  (foreach
    coord
    points
    (if (< (+ lo gap) (nth axis coord) (- hi gap)) (setq positions (cons (nth axis coord) positions))))
  (setq positions (vl-sort positions (quote <)) length-list (length positions) index 0)
  (if
    (> length-list 24)
    (progn
      (foreach
        coord
        positions
        (if
          (< (fix (/ (* 24.0 index) length-list)) (fix (/ (* 24.0 (1+ index)) length-list)))
          (setq sample (cons coord sample)))
        (setq index (1+ index)))
      (setq positions sample)))
  (foreach
    hole
    holes
    (setq h (car hole))
    (foreach
      coord
      (list (nth axis h) (nth (+ axis 2) h))
      (if (< (+ lo 0.01) coord (- hi 0.01)) (setq positions (cons coord positions)))))
  (vl-sort positions (quote <)))
(defun
  rb041:best-cut
  (leaf axis points holes / box old-area old-hole cut pair x y saving hole-a hole-b score best best-score)
  (setq box (car leaf) old-area (rb041:box-area box) old-hole (rb041:hole-area box holes))
  (foreach
    cut
    (rb041:cuts box axis points holes)
    (if
      (setq pair (rb041:split leaf axis cut))
      (progn
        (setq
          x
          (car pair)
          y
          (cadr pair)
          saving
          (- old-area (rb041:box-area (car x)) (rb041:box-area (car y)))
          hole-a
          (rb041:hole-area (car x) holes)
          hole-b
          (rb041:hole-area (car y) holes))
        (if
          (and
            (rb041:complete-split leaf pair)
            (or
              (> saving (max 1.0 (* 0.035 (nth 2 leaf))))
              (and (> old-hole 1.0) (or (<= (min hole-a hole-b) 1.0) (> (- old-hole hole-a hole-b) 1.0)))))
          (progn
            (setq
              score
              (+
                saving
                (* 4.0 (- old-hole hole-a hole-b))
                (if (and (> old-hole 1.0) (<= (min hole-a hole-b) 1.0)) (* 0.1 old-hole) 0.0)))
            (if (or (null best) (> score best-score)) (setq best pair best-score score)))))))
  best)
(defun
  rb041:descend
  (candidate points holes depth relaxed / a b)
  (if
    (and
      candidate
      (setq a (rb041:search (car candidate) points holes (1- depth) relaxed))
      (setq b (rb041:search (cadr candidate) points holes (1- depth) relaxed)))
    (append a b)))
(defun
  rb041:shallow-strip
  (leaf / box axis thickness core core-area covered polygon)
  (setq box (car leaf) axis (if (> (rb041:span box 0) (rb041:span box 1)) 1 0) thickness (rb041:span box axis))
  (setq
    core
    (if
      (= axis 0)
      (list (+ (car box) (* 0.2 thickness)) (cadr box) (- (nth 2 box) (* 0.2 thickness)) (nth 3 box))
      (list (car box) (+ (cadr box) (* 0.2 thickness)) (nth 2 box) (- (nth 3 box) (* 0.2 thickness))))
    core-area
    (rb041:box-area core)
    core
    (rb041:corners core)
    covered
    0.0)
  (foreach polygon (cadr leaf) (setq covered (+ covered (rb041:area (rb041:rbt:intersection polygon core)))))
  (>= covered (- core-area (max 1.0 (* 1e-07 core-area)))))
(defun
  rb041:search
  (leaf points holes depth relaxed / box hole extra result)
  (setq box (car leaf) hole (rb041:hole-area box holes) extra (- (rb041:box-area box) (nth 2 leaf)))
  (cond
    ((and
        (<= hole 1.0)
        (or
          (<= extra (max 1.0 (* 0.15 (nth 2 leaf))))
          (and (<= extra (* 0.25 (nth 2 leaf))) (rb041:shallow-strip leaf))))
      (list leaf))
    (t
      (if
        (> depth 0)
        (if
          (null (setq result (rb041:descend (rb041:best-cut leaf 1 points holes) points holes depth relaxed)))
          (setq result (rb041:descend (rb041:best-cut leaf 0 points holes) points holes depth relaxed))))
      (cond (result result) ((and relaxed (<= hole 1.0)) (list (append leaf (quote (t)))))))))
(defun
  rb041:decompose
  (leaf points holes depth / result)
  (if (setq result (rb041:search leaf points holes depth nil)) result (rb041:search leaf points holes depth t)))
(defun
  rb041:hole-split
  (leaf holes / box hole axis cut parts left right safe best best-safe)
  (setq box (car leaf))
  (foreach
    hole
    holes
    (if
      (> (rb041:hole-area box (list hole)) 1.0)
      (foreach
        axis
        (quote (1 0))
        (foreach
          cut
          (list (nth axis (car hole)) (nth (+ axis 2) (car hole)))
          (if
            (and
              (< (+ (nth axis box) 0.01) cut (- (nth (+ axis 2) box) 0.01))
              (setq parts (rb041:split leaf axis cut))
              (rb041:complete-split leaf parts))
            (progn
              (setq
                left
                (car parts)
                right
                (cadr parts)
                safe
                (+
                  (if (<= (rb041:hole-area (car left) holes) 1.0) (nth 2 left) 0.0)
                  (if (<= (rb041:hole-area (car right) holes) 1.0) (nth 2 right) 0.0)))
              (if (or (null best) (> safe best-safe)) (setq best parts best-safe safe))))))))
  best)
(defun
  rb041:around-holes
  (leaf points holes depth / pair)
  (cond
    ((<= (rb041:hole-area (car leaf) holes) 1.0) (rb041:decompose leaf points nil 3))
    ((and (> depth 0) (setq pair (rb041:hole-split leaf holes)))
      (append
        (rb041:around-holes (car pair) points holes (1- depth))
        (rb041:around-holes (cadr pair) points holes (1- depth))))))
(defun
  rb041:larger-first
  (a b / sa sb aa ab)
  (setq
    sa
    (cadr (cadr a))
    sb
    (cadr (cadr b))
    aa
    (apply (quote rb041:rbtk:bar-area) sa)
    ab
    (apply (quote rb041:rbtk:bar-area) sb))
  (if (= aa ab) (< (car (caadr a)) (car (caadr b))) (> aa ab)))
(defun
  rb041:window-in-family
  (box family)
  (rb041:rbtk:local-points
    (mapcar (quote (lambda (pt) (trans pt 1 0))) (rb041:corners box))
    (car family)
    (cadr family)))
(defun
  rb041:read-caps
  (box / world ss i data layer custom polygon caps)
  (setq
    world
    (rb041:rbtk:bounds (mapcar (quote (lambda (pt) (trans pt 1 0))) (rb041:corners box)))
    custom
    (rb041:rb2:g (quote ct-layers) *rbcell-settings*)
    ss
    (rbwf:ssget "_X" (quote ((0 . "LWPOLYLINE") (410 . "Model"))))
    i
    0)
  (repeat
    (if ss (sslength ss) 0)
    (setq data (rbwf:entget (ssname ss i) nil) i (1+ i) layer (cdr (assoc 8 data)))
    (if
      (and
        (rbwf:cap-layer layer (rb041:rb42:cap-name layer) custom)
        (setq polygon (rb041:rbtk:vertices data))
        (rb041:rbt:bounds-overlap world (rb041:rbtk:bounds polygon)))
      (setq caps (cons polygon caps))))
  caps)
(defun
  rb041:polygon-index
  (polygons / id polygon entries)
  (setq id 0)
  (foreach polygon polygons (setq id (1+ id) entries (cons (list id polygon (rb041:rbtk:bounds polygon)) entries)))
  (rb041:rbtk:index entries))
(defun
  rb041:local-caps
  (zone family index / world local poly entry caps)
  (setq world (rb041:rbtk:bounds (rb041:world (rb041:corners (nth 2 zone)) family)))
  (foreach
    entry
    (rb041:rb2:query world index)
    (setq poly (rb041:rbtk:local-points (cadr entry) (car family) (cadr family)) local (rb041:rbtk:bounds poly))
    (if (rb041:rbt:bounds-overlap (nth 2 zone) local) (setq caps (cons (list local poly) caps))))
  caps)
(defun
  rb041:outside-caps
  (pieces caps / cap piece parts)
  (foreach
    cap
    caps
    (setq parts nil)
    (foreach
      piece
      pieces
      (setq
        parts
        (append
          (if
            (and
              (rb041:rbt:bounds-overlap (rb041:rbtk:bounds piece) (car cap))
              (> (rb041:area (rb041:rbt:intersection piece (cadr cap))) 0.01))
            (rb041:rbt:subtract piece (cadr cap))
            (list piece))
          parts)))
    (setq pieces (reverse parts)))
  pieces)
(defun
  rb041:local-patch
  (leaf loops holes / box minimum poly tail a b skew)
  (setq box (car leaf) minimum (min (rb041:span box 0) (rb041:span box 1)))
  (if
    (and
      (<= (length (cadr leaf)) 6)
      (<= (rb041:box-area box) (* 2.5 (nth 2 leaf)))
      (<= (rb041:hole-area box holes) 1.0))
    (progn
      (foreach
        poly
        loops
        (setq tail (append poly (list (car poly))))
        (while
          (cdr tail)
          (setq a (car tail) b (cadr tail) tail (cdr tail))
          (if
            (and (> (abs (- (car a) (car b))) (* 0.1 minimum)) (> (abs (- (cadr a) (cadr b))) (* 0.1 minimum)))
            (setq skew t))))
      (if skew (list (append leaf (quote (t))))))))
(defun
  rb041:contains-box
  (outer inner)
  (and
    (<= (car outer) (+ (car inner) 0.001))
    (<= (cadr outer) (+ (cadr inner) 0.001))
    (>= (nth 2 outer) (- (nth 2 inner) 0.001))
    (>= (nth 3 outer) (- (nth 3 inner) 0.001))))
(defun
  rb041:uncovered
  (source candidates / covers polygon box pieces piece remainder)
  (setq covers (mapcar (quote (lambda (part) (list (car part) (rb041:corners (car part))))) candidates))
  (foreach
    polygon
    source
    (setq box (rb041:rbtk:bounds polygon))
    (if
      (not (vl-some (quote (lambda (cover) (rb041:contains-box (car cover) box))) covers))
      (progn
        (setq pieces (rb041:outside-caps (list polygon) covers))
        (foreach piece pieces (if (> (rb041:area piece) 0.01) (setq remainder (cons piece remainder)))))))
  (reverse remainder))
(defun
  rb041:cover-remainder
  (source candidates holes / polygon leaf id record group pieces group-leaf covers part out)
  (setq id 0)
  (foreach
    polygon
    (rb041:uncovered source candidates)
    (if
      (setq leaf (rb041:leaf (list polygon)))
      (progn
        (setq
          id
          (1+ id)
          record
          (cons (list (list id (cadr leaf) (car leaf) (nth 2 leaf)) (quote (0 0.0)) nil) record)))))
  (foreach
    group
    (rb041:groups record)
    (setq
      pieces
      (mapcar (quote (lambda (entry) (caadr (car entry)))) group)
      group-leaf
      (rb041:leaf pieces)
      covers
      (if
        (<= (rb041:box-area (car group-leaf)) (* 2.5 (nth 2 group-leaf)))
        (list group-leaf)
        (rb041:decompose group-leaf (apply (quote append) pieces) nil 2)))
    (foreach
      part
      covers
      (setq out (cons (list (car part) (cadr part) (nth 2 part) t (> (rb041:hole-area (car part) holes) 1.0)) out))))
  (setq covers (append candidates (reverse out)))
  (foreach
    polygon
    (rb041:uncovered source covers)
    (if
      (setq leaf (rb041:leaf (list polygon)))
      (setq covers (cons (append leaf (list t (> (rb041:hole-area (car leaf) holes) 1.0))) covers))))
  covers)
(defun
  rb041:tilted-leaf
  (leaf
    loops
    family
    window
    protected
    /
    shape
    base
    area
    tail
    edge
    delta
    longest
    edges
    item
    axes
    world
    trial
    bounds
    score
    best
    best-area)
  (setq area (nth 2 leaf) base (rb041:box-area (car leaf)))
  (if
    (and (car loops) (null (cdr loops)) (<= (length (cadr leaf)) 6) (>= base (* 1.65 area)))
    (progn
      (setq
        shape
        (apply (quote append) (cadr leaf))
        world
        (rb041:world shape family)
        tail
        (append (car loops) (list (caar loops)))
        longest
        0.0)
      (while
        (cdr tail)
        (setq
          edge
          (distance (car tail) (cadr tail))
          delta
          (rem (rb041:rbtk:axis-angle (angle (car tail) (cadr tail))) (/ pi 2.0)))
        (if (> delta (/ pi 4.0)) (setq delta (- delta (/ pi 2.0))))
        (setq longest (max longest edge) edges (cons (list edge delta) edges) tail (cdr tail)))
      (foreach
        item
        edges
        (setq delta (cadr item))
        (if
          (and
            (>= (car item) (* 0.5 longest))
            (>= (abs delta) (/ pi 12.0))
            (not (vl-some (quote (lambda (x) (equal x delta 1e-06))) axes)))
          (progn
            (setq
              axes
              (cons delta axes)
              trial
              (list (car family) (+ (cadr family) delta))
              bounds
              (rb041:rbtk:bounds (rb041:rbtk:local-points world (car trial) (cadr trial)))
              score
              (rb041:box-area bounds))
            (if
              (and
                (<= score (min (* 1.5 area) (* 0.7 base)))
                (or (null best-area) (< score best-area))
                (rb041:clear-extension bounds trial window protected))
              (setq best (list bounds nil area (> score (* 1.15 area)) nil trial) best-area score)))))))
  best)
(defun
  rb041:notch-split
  (leaf
    loops
    candidate
    holes
    /
    loop
    tail
    vertex
    axis
    cut
    tried
    pair
    original
    limit
    area
    parallel
    parallel-area
    across
    across-area
    best)
  (setq loop (car loops))
  (if
    (and
      candidate
      (null (nth 5 candidate))
      loop
      (null (cdr loops))
      (<= (length loop) 32)
      (<= (length (cadr leaf)) 24))
    (progn
      (setq
        original
        (rb041:box-area (car candidate))
        limit
        (* 0.95 original)
        tail
        (cons (last loop) (append loop (list (car loop)))))
      (while
        (cddr tail)
        (setq vertex (cadr tail))
        (if
          (< (rb041:rbtk:cross (car tail) vertex (caddr tail)) -0.01)
          (foreach
            axis
            (quote (1 0))
            (setq cut (nth axis vertex))
            (if
              (and
                (not (member (list axis cut) tried))
                (setq pair (rb041:split leaf axis cut))
                (rb041:complete-split leaf pair)
                (<= (rb041:hole-area (caar pair) holes) 1.0)
                (<= (rb041:hole-area (caadr pair) holes) 1.0)
                (< (setq area (+ (rb041:box-area (caar pair)) (rb041:box-area (caadr pair)))) limit))
              (if
                (= axis 1)
                (if (or (null parallel-area) (< area parallel-area)) (setq parallel pair parallel-area area))
                (if (or (null across-area) (< area across-area)) (setq across pair across-area area))))
            (setq tried (cons (list axis cut) tried))))
        (setq tail (cdr tail)))))
  (setq best (if (and parallel (or (null across) (<= parallel-area (* 1.01 across-area)))) parallel across))
  (mapcar
    (quote (lambda (part) (append part (list (> (rb041:box-area (car part)) (* 1.15 (nth 2 part))) nil nil t))))
    best))
(defun
  rb041:plan
  (handoff
    box
    caps
    /
    family
    record
    zone
    leaf
    loops
    hole
    points
    candidates
    selected
    entry
    rows
    local-window
    local-bounds
    clipped
    cap-index
    local-caps
    source
    tilted
    protected
    poly
    split)
  (setq clipped 0 cap-index (rb041:polygon-index caps))
  (foreach
    family
    (caar handoff)
    (setq local-window (rb041:window-in-family box family) local-bounds (rb041:rbtk:bounds local-window))
    (foreach
      record
      (nth 2 family)
      (setq zone (car record))
      (cond
        ((rb041:in-window zone family box) (setq selected (cons (list family record) selected)))
        ((and
            (rb041:rbt:bounds-overlap (nth 2 zone) local-bounds)
            (vl-some
              (quote (lambda (poly) (> (rb041:area (rb041:rbt:intersection poly local-window)) 1.0)))
              (cadr zone)))
          (setq clipped (1+ clipped))))))
  (setq protected caps)
  (foreach
    entry
    selected
    (foreach
      poly
      (nth 2 (cadr entry))
      (if (< (rb041:rbtk:area poly) 0.0) (setq protected (cons (rb041:world poly (car entry)) protected)))))
  (setq protected (rb041:polygon-index protected))
  (foreach
    entry
    (vl-sort selected (quote rb041:larger-first))
    (setq
      family
      (car entry)
      record
      (cadr entry)
      zone
      (car record)
      loops
      (nth 2 record)
      points
      (apply (quote append) loops)
      hole
      (mapcar
        (quote (lambda (poly) (list (rb041:rbtk:bounds poly) poly)))
        (vl-remove-if-not (quote (lambda (p) (< (rb041:rbtk:area p) 0.0))) loops))
      local-caps
      (rb041:local-caps zone family cap-index)
      source
      (rb041:outside-caps (cadr zone) local-caps)
      leaf
      (rb041:leaf source)
      hole
      (append hole local-caps)
      tilted
      (if leaf (rb041:tilted-leaf leaf loops family box protected))
      candidates
      (cond (tilted (list tilted)) (leaf (rb041:local-patch leaf loops hole))))
    (if (and leaf (null candidates)) (setq candidates (rb041:decompose leaf points hole 3)))
    (if (and leaf hole (null candidates)) (setq candidates (rb041:around-holes leaf points hole 5)))
    (if
      (and
        (car candidates)
        (null (cdr candidates))
        (setq split (rb041:notch-split leaf loops (car candidates) hole)))
      (setq candidates split))
    (if (and leaf (null tilted)) (setq candidates (rb041:cover-remainder source candidates hole)))
    (setq rows (cons (list family record candidates (if leaf (nth 2 leaf) 0.0) 0.0) rows)))
  (list (reverse rows) clipped))
(defun
  rb041:world
  (poly family)
  (mapcar (quote (lambda (point) (rb041:rbtk:world-point point (car family) (cadr family)))) poly))
(defun
  rb041:alignable
  (box peer / width shared-length side)
  (setq
    width
    (min (rb041:span box 1) (rb041:span peer 1))
    shared-length
    (min (rb041:span box 0) (rb041:span peer 0))
    side
    (min (abs (- (cadr box) (nth 3 peer))) (abs (- (nth 3 box) (cadr peer)))))
  (and (<= side (max 2.0 (min 50.0 (* 0.05 width)))) (>= (rb041:overlap box peer 0) (* 0.7 shared-length))))
(defun
  rb041:clear-extension
  (box family window protected / world bounds)
  (setq world (rb041:world (rb041:corners box) family) bounds (rb041:rbtk:bounds world))
  (and
    (vl-every (quote (lambda (point) (rb041:inside-window (list nil nil point) window))) world)
    (not
      (vl-some
        (quote (lambda (hit) (> (rb041:area (rb041:rbt:intersection (cadr hit) world)) 1.0)))
        (rb041:rb2:query bounds protected)))))
(defun
  rb041:align-box
  (box
    family
    spec
    window
    index
    protected
    /
    world
    bound
    entry
    peer
    end
    opposite
    distance-along
    max-extension
    close-end
    proposal
    best
    best-distance)
  (setq
    world
    (rb041:world (rb041:corners box) family)
    bound
    (rb041:rbtk:bounds world)
    max-extension
    (min 500.0 (* 0.25 (rb041:span box 0))))
  (foreach
    entry
    (rb041:rb2:query (mapcar (quote +) bound (quote (-50.0 -50.0 50.0 50.0))) index)
    (if
      (and
        (equal spec (nth 3 entry))
        (= (rb041:rbtk:angle-key (cadr family)) (nth 4 entry))
        (setq peer (rb041:rbtk:bounds (rb041:rbtk:local-points (cadr entry) (car family) (cadr family))))
        (rb041:alignable box peer))
      (foreach
        end
        (quote (0 2))
        (setq
          opposite
          (- 2 end)
          distance-along
          (* (if (= end 0) -1.0 1.0) (- (nth end peer) (nth end box)))
          close-end
          (max 30.0 (min 75.0 (* 0.08 (min (rb041:span box 0) (rb041:span peer 0))))))
        (if
          (and
            (> distance-along 0.01)
            (<= distance-along max-extension)
            (<= (abs (- (nth opposite peer) (nth opposite box))) close-end)
            (or (null best) (< distance-along best-distance)))
          (progn
            (setq
              proposal
              (if (= end 0) (cons (car peer) (cdr box)) (list (car box) (cadr box) (nth 2 peer) (nth 3 box))))
            (if
              (rb041:clear-extension proposal family window protected)
              (setq best proposal best-distance distance-along)))))))
  best)
(defun
  rb041:align
  (rows window caps / row family record leaf poly world entries id protected index updated new-box out count)
  (setq id 0 count 0)
  (foreach
    row
    rows
    (setq family (car row) record (cadr row))
    (foreach
      poly
      (nth 2 record)
      (if (< (rb041:rbtk:area poly) 0.0) (setq caps (cons (rb041:world poly family) caps))))
    (foreach
      leaf
      (caddr row)
      (if
        (null (nth 5 leaf))
        (setq
          world
          (rb041:world (rb041:corners (car leaf)) family)
          id
          (1+ id)
          entries
          (cons
            (list id world (rb041:rbtk:bounds world) (cadr record) (rb041:rbtk:angle-key (cadr family)))
            entries)))))
  (setq index (rb041:rbtk:index entries) protected (rb041:polygon-index caps))
  (foreach
    row
    rows
    (setq family (car row) record (cadr row) updated nil)
    (foreach
      leaf
      (caddr row)
      (if
        (and
          (null (nth 5 leaf))
          (null (nth 6 leaf))
          (setq new-box (rb041:align-box (car leaf) family (cadr record) window index protected)))
        (setq leaf (cons new-box (cdr leaf)) count (1+ count)))
      (setq updated (cons leaf updated)))
    (setq out (cons (append (list family record (reverse updated)) (cdddr row)) out)))
  (list (reverse out) count))
(defun
  rb041:candidate-adjacency
  (records / index record zone a b links along across)
  (setq index (rb041:rbtk:index (mapcar (quote (lambda (r) (list (caar r) (cadr r) (nth 2 (car r))))) records)))
  (foreach
    record
    records
    (setq zone (car record) a (nth 2 zone))
    (foreach
      b
      (rb041:rb2:query (mapcar (quote +) a (quote (-1.01 -1.01 1.01 1.01))) index)
      (if
        (and (> (car b) (car zone)) (equal (cadr b) (cadr record)))
        (progn
          (setq along (rb041:overlap a (nth 2 b) 0) across (rb041:overlap a (nth 2 b) 1))
          (if
            (or (and (> along 1.0) (>= across -1.0)) (and (> across 1.0) (>= along -1.0)))
            (setq links (cons (list (car zone) (car b)) (cons (list (car b) (car zone)) links))))))))
  (rb041:rbtk:relations links))
(defun
  rb041:union-area
  (boxes / coordinates lo hi bands box interval end width area)
  (foreach box boxes (setq coordinates (cons (car box) (cons (nth 2 box) coordinates))))
  (setq coordinates (vl-sort coordinates (quote <)) area 0.0)
  (while
    (cdr coordinates)
    (setq lo (car coordinates) hi (cadr coordinates) coordinates (cdr coordinates) bands nil width 0.0 end nil)
    (foreach
      box
      boxes
      (if (and (< (car box) hi) (> (nth 2 box) lo)) (setq bands (cons (list (cadr box) (nth 3 box)) bands))))
    (foreach
      interval
      (vl-sort bands (quote rb041:rbtk:less))
      (if
        (or (null end) (> (cadr interval) end))
        (setq
          width
          (+ width (- (cadr interval) (if end (max end (car interval)) (car interval))))
          end
          (cadr interval))))
    (setq area (+ area (* (- hi lo) width))))
  area)
(defun
  rb041:compact-box
  (group angle window protected / record bounds boxes occupied family world box)
  (if
    (and (cdr group) (<= (length group) 48))
    (progn
      (foreach
        record
        group
        (setq box (nth 2 (car record)) boxes (cons box boxes) bounds (rb041:rbtk:box-union bounds box)))
      (setq occupied (rb041:union-area boxes))
      (if
        (and (> occupied 0.01) (<= (rb041:box-area bounds) (* 1.28 occupied)))
        (progn
          (setq
            family
            (nth 3 (car group))
            world
            (rb041:world (rb041:corners bounds) (list (quote (0.0 0.0)) angle))
            box
            (rb041:rbtk:bounds (rb041:rbtk:local-points world (car family) (cadr family))))
          (if
            (rb041:clear-extension box family window protected)
            (list box nil occupied (> (rb041:box-area bounds) (* 1.15 occupied)))))))))
(defun
  rb041:coalesce
  (rows
    window
    caps
    /
    id
    row
    family
    record
    poly
    leaf
    world
    pairs
    key
    members
    frame
    groups
    group
    bounds
    entry
    changes
    joined
    keys
    index)
  (setq id 0 joined 0)
  (foreach
    row
    rows
    (setq family (car row) record (cadr row) key (rb041:rbtk:angle-key (cadr family)))
    (foreach
      poly
      (nth 2 record)
      (if (< (rb041:rbtk:area poly) 0.0) (setq caps (cons (rb041:world poly family) caps))))
    (foreach
      leaf
      (caddr row)
      (setq id (1+ id))
      (if
        (and (null (nth 4 leaf)) (null (nth 5 leaf)) (null (nth 6 leaf)))
        (setq
          world
          (rb041:world (rb041:corners (car leaf)) family)
          pairs
          (cons (list key (list id world (cadr record) family)) pairs)))))
  (setq
    index
    (rb041:rbtk:relations pairs)
    keys
    (rb041:rbtk:sorted (mapcar (quote car) pairs))
    caps
    (rb041:polygon-index caps))
  (foreach
    key
    keys
    (setq members nil frame (cadr (nth 3 (car (rb041:rbtk:get key index)))))
    (foreach
      entry
      (rb041:rbtk:get key index)
      (setq
        bounds
        (rb041:rbtk:bounds (rb041:rbtk:local-points (cadr entry) (quote (0.0 0.0)) frame))
        members
        (cons (list (list (car entry) nil bounds) (nth 2 entry) nil (nth 3 entry)) members)))
    (foreach
      group
      (rb041:candidate-groups members)
      (if
        (setq bounds (rb041:compact-box group frame window caps))
        (progn
          (setq joined (+ joined (1- (length group))) changes (cons (cons (caaar group) bounds) changes))
          (foreach entry (cdr group) (setq changes (cons (cons (caar entry) (quote skip)) changes)))))))
  (list (rb041:rbtk:map changes) joined))
(defun
  rb041:axis-data
  (bar-angle frame-angle)
  (list
    (list
      -3
      (list
        "RBRECT"
        (quote (1000 . "CELL-RECT-1"))
        (quote (1000 . "FRAME-AXES-1"))
        (list 1013 (cos bar-angle) (sin bar-angle) 0.0)
        (list 1013 (cos frame-angle) (sin frame-angle) 0.0)))))
(defun
  rb041:geometry
  (rows
    obstacles
    changes
    /
    row
    family
    spec
    leaf
    corners
    box
    label
    marker
    geometry
    count
    review
    wide
    partial
    remaining
    lost
    source
    blocked
    layer
    needs-review
    id
    replacement
    frame-family
    frame-data)
  (setq count 0 review 0 wide 0 partial 0 remaining 0.0 blocked 0 id 0)
  (foreach
    row
    rows
    (setq
      source
      (if (cdddr row) (nth 3 row) (nth 3 (car (cadr row))))
      lost
      (if
        (> (length row) 4)
        (nth 4 row)
        (- source (apply (quote +) (mapcar (quote (lambda (part) (nth 2 part))) (caddr row))))))
    (if
      (and (caddr row) (> lost (max 1.0 (* 1e-07 source))))
      (setq partial (1+ partial) remaining (+ remaining lost)))
    (if
      (caddr row)
      (progn
        (setq
          family
          (car row)
          spec
          (cadr (cadr row))
          label
          (strcat "D" (itoa (car spec)) "@" (rtos (cadr spec) 2 2)))
        (foreach
          leaf
          (caddr row)
          (setq id (1+ id) replacement (rb041:rbtk:get id changes))
          (if
            (not (eq replacement (quote skip)))
            (progn
              (if replacement (setq leaf replacement))
              (setq
                box
                (car leaf)
                corners
                (rb041:corners box)
                frame-family
                (if (nth 5 leaf) (nth 5 leaf) family)
                needs-review
                (nth 4 leaf)
                layer
                (if needs-review "RBRECT-P-REVIEW" "RBRECT-P-RANGE")
                frame-data
                (rb041:frame (rb041:world corners frame-family) layer)
                count
                (1+ count))
              (if
                (nth 5 leaf)
                (setq
                  frame-data
                  (append frame-data (rb041:axis-data (cadr family) (cadr frame-family)))
                  corners
                  (rb041:rbtk:local-points (rb041:world corners frame-family) (car family) (cadr family))
                  box
                  (rb041:rbtk:bounds corners)))
              (setq geometry (cons frame-data geometry))
              (if (and (cdddr leaf) (nth 3 leaf)) (setq wide (1+ wide)))
              (if needs-review (setq blocked (1+ blocked)))
              (if
                (setq
                  marker
                  (rb041:label (list 0 (list corners) box (rb041:box-area box)) family label layer obstacles))
                (setq geometry (cons marker geometry)))))))
      (if (> source 0.01) (setq review (1+ review)))))
  (list (reverse geometry) count review wide partial remaining blocked))
(defun
  rb041:review-cells
  (window
    settings
    obstacles
    /
    ss
    i
    data
    values
    poly
    status
    layer
    name
    key
    seen
    entries
    item
    geometry
    mark
    family
    local
    bounds
    limits
    conflicts)
  (setq
    layer
    "RBRECT-P-UNSIZED"
    limits
    0
    conflicts
    0
    ss
    (rbwf:ssget "_X" (quote ((0 . "LWPOLYLINE") (8 . "RBCELL-CHECK") (410 . "Model") (-3 ("RBCELL")))))
    i
    0)
  (repeat
    (if ss (sslength ss) 0)
    (setq data (rbwf:entget (ssname ss i) (quote ("RBCELL"))) i (1+ i))
    (if
      (and
        (setq values (rb041:record data))
        (member (car values) (quote (over-limit conflict)))
        (equal (nth 2 values) (rb041:rb2:g (quote spacing) settings) 1e-08)
        (equal (strcase (nth 4 values)) (strcase (rb041:rb2:g (quote text-layer) settings)))
        (rb041:rbtk:xy data)
        (= 1 (logand 1 (cdr (assoc 70 data))))
        (not (vl-some (quote (lambda (p) (and (= (car p) 42) (/= (cdr p) 0.0)))) data))
        (setq poly (mapcar (quote cdr) (vl-remove-if-not (quote (lambda (p) (= (car p) 10))) data)))
        (>= (length poly) 3)
        (vl-every (quote (lambda (p) (rb041:inside-window (list nil nil p) window))) poly))
      (setq
        key
        (list (rb041:rbtk:sorted poly) (if (eq (car values) (quote over-limit)) 0 1))
        entries
        (cons (list key poly values) entries))))
  (foreach
    item
    (vl-sort entries (quote (lambda (a b) (rb041:rbtk:less (car a) (car b)))))
    (if
      (not (equal (car item) seen))
      (progn
        (setq
          seen
          (car item)
          poly
          (cadr item)
          values
          (nth 2 item)
          status
          (car values)
          family
          (list (car poly) (nth 3 values))
          local
          (rb041:rbtk:local-points poly (car family) (cadr family))
          bounds
          (rb041:rbtk:bounds local)
          name
          (if (eq status (quote over-limit)) (strcat "LIMIT " (rtos (nth 1 values) 2 2)) "DIR?")
          geometry
          (cons (rb041:frame poly layer) geometry))
        (if (eq status (quote over-limit)) (setq limits (1+ limits)) (setq conflicts (1+ conflicts)))
        (if
          (setq mark (rb041:label (list 0 (list local) bounds) family name layer obstacles))
          (setq geometry (cons mark geometry))))))
  (list (reverse geometry) limits conflicts))
(defun
  rb041:draw
  (geometry / result made data)
  (rb041:rbt:need
    (and
      (rb041:rbtio:ensure-layer "RBRECT-P-RANGE" 4)
      (if
        (vl-some (quote (lambda (item) (= (cdr (assoc 8 item)) "RBRECT-P-REVIEW"))) geometry)
        (rb041:rbtio:ensure-layer "RBRECT-P-REVIEW" 30)
        t)
      (if
        (vl-some (quote (lambda (item) (= (cdr (assoc 8 item)) "RBRECT-P-UNSIZED"))) geometry)
        (rb041:rbtio:ensure-layer "RBRECT-P-UNSIZED" 30)
        t)
      (or (rbwf:tblsearch "APPID" "RBRECT") (regapp "RBRECT")))
    "无法建立04.1预览图层。")
  (setq
    result
    (vl-catch-all-apply
      (quote
        (lambda
          ()
          (foreach
            data
            geometry
            (rb041:rbt:need
              (rbwf:entmake
                (if (assoc -3 data) data (append data (quote ((-3 ("RBRECT" (1000 . "CELL-RECT-1"))))))))
              "无法写入候选框。")
            (setq made (cons (entlast) made)))))
      nil))
  (if (vl-catch-all-error-p result) (progn (foreach data made (entdel data)) (rb041:rbt:need nil "04.1预览未写入。"))))
(defun
  rbwf041:entry
  (/
    *error*
    *rb041-rbtk-last-error*
    a
    b
    box
    handoff
    selected
    rows
    obstacles
    result
    caps
    aligned
    coalesced
    pending
    geometry
    tilted)
  (defun
    *error*
    (message)
    (princ (strcat "\n矩形候选停止：" (if *rb041-rbtk-last-error* *rb041-rbtk-last-error* message)))
    (princ))
  (rb041:rbt:need (> (getvar "CVPORT") 1) "请在模型空间使用。")
  (setq handoff (rb041:handoff-read))
  (if (null handoff) (setq handoff (rb041:handoff-memory *rbmerge-handoff*)))
  (rb041:rbt:need handoff "请加载新版03并运行RBMERGE，看到可以运行RBRECT的提示。")
  (setq a (rbwf:getpoint "\n框选要整理的第3步分区，第一个角点："))
  (rb041:rbt:need a "已取消。")
  (setq b (rbwf:getcorner a "\n对角点（完整框住分区）："))
  (rb041:rbt:need b "已取消。")
  (setq box (rb041:rbtk:bounds (list a b)))
  (rb041:rbt:need (and (> (rb041:span box 0) 0.0) (> (rb041:span box 1) 0.0)) "请框出有面积的范围。")
  (setq caps (rb041:read-caps box) selected (rb041:plan handoff box caps) rows (car selected))
  (if caps (princ (strcat "\n04.1读取承台 " (itoa (length caps)) " 个。")))
  (princ (strcat "\n03最近一次结果 " (itoa (nth 2 (car handoff))) " 块，框内完整选中 " (itoa (length rows)) " 块。"))
  (if (> (cadr selected) 0) (princ (strcat "\n有 " (itoa (cadr selected)) " 块被选框切到，请框住这些块的完整轮廓。")))
  (setq
    obstacles
    (car (rb041:source-check (list (quote (saved . t)) (cons (quote settings) (cadr handoff))) box))
    pending
    (rb041:review-cells box (cadr handoff) obstacles))
  (rb041:rbt:need (or rows (car pending)) "框内没有完整的第3步分区或逐格待核范围。")
  (setq
    aligned
    (rb041:align rows box caps)
    coalesced
    (rb041:coalesce (car aligned) box caps)
    result
    (rb041:geometry (car aligned) obstacles (car coalesced)))
  (setq
    geometry
    (append (car result) (car pending))
    tilted
    (length (vl-remove-if-not (quote (lambda (item) (assoc -3 item))) (car result))))
  (if geometry (rb041:draw geometry))
  (if
    (or (> (cadr pending) 0) (> (nth 2 pending) 0))
    (princ (strcat "\n第1步待核网格片已用橙色原轮廓标出：超限 " (itoa (cadr pending)) "，方向冲突 " (itoa (nth 2 pending)) "。")))
  (if (> tilted 0) (princ (strcat "\n有 " (itoa tilted) " 个小块采用斜向外包框，筋向仍沿用03。")))
  (princ (strcat "\n04.1候选：" (itoa (cadr result)) "个长方形。"))
  (if (> (nth 2 result) 0) (princ (strcat "\n" (itoa (nth 2 result)) "块暂沿用03原范围，请查看03图层。")))
  (if (> (nth 3 result) 0) (princ (strcat "\n其中 " (itoa (nth 3 result)) " 个框外包较宽，已保留作候选。")))
  (if
    (> (nth 4 result) 0)
    (princ
      (strcat
        "\n有 "
        (itoa (nth 4 result))
        " 块先画出可避孔的范围，约 "
        (rtos (/ (nth 5 result) 1000000.0) 2 3)
        " 平方米仍沿用03，请打开03图层对照。")))
  (if (> (nth 6 result) 0) (princ (strcat "\n有 " (itoa (nth 6 result)) " 个橙色补齐框碰到承台或内孔，请在下一步对照原边界整理。")))
  (if (> (cadr coalesced) 0) (princ (strcat "\n相邻同规格候选归成整框，减少 " (itoa (cadr coalesced)) " 个小框。")))
  (if (> (cadr aligned) 0) (princ (strcat "\n有 " (itoa (cadr aligned)) " 个候选框已沿筋向补齐短端。")))
  (princ "\n用RBVIEW输入03+04.1可对照原范围。RBRECTCLEAR清除04.1预览。")
  (princ))
(defun
  c:rbrectclear
  (/ *error* *rb041-rbtk-last-error* ss i en data marked erased result)
  (defun
    *error*
    (message)
    (princ (strcat "\n清除停止：" (if *rb041-rbtk-last-error* *rb041-rbtk-last-error* message)))
    (princ))
  (setq ss (rbwf:ssget "_X" (quote ((8 . "RBRECT-P-*,RBRECT-A-*") (410 . "Model") (-3 ("RBRECT"))))) i 0)
  (repeat
    (if ss (sslength ss) 0)
    (setq en (ssname ss i) i (1+ i) data (rbwf:entget en (quote ("RBRECT"))))
    (if (equal (cdr (assoc 1000 (cdadr (assoc -3 data)))) "CELL-RECT-1") (setq marked (cons en marked))))
  (rb041:rbt:need
    (not (vl-some (quote (lambda (en) (rb041:rbtf:locked (cdr (assoc 8 (rbwf:entget en nil)))))) marked))
    "请先解锁04.1预览图层。")
  (setq
    result
    (vl-catch-all-apply
      (quote (lambda () (foreach en marked (if (entdel en) (setq erased (cons en erased)) (exit)))))
      nil))
  (if (vl-catch-all-error-p result) (progn (foreach en erased (entdel en)) (rb041:rbt:need nil "清除失败，旧预览已恢复。")))
  (princ (strcat "\n已清除04.1预览" (itoa (length erased)) "个。"))
  (princ))
(princ "\n已加载04.1矩形候选（沿用钢筋方向）。命令 RBRECT。")
(princ)
(defun c:rbrect () (rbwf:run "04.1" 'rbwf041:entry))
(princ "\n第04.1步已加载，共用本组条件，已修复中文条件保存。RBVIEW查看，RBSTEPSET重设阈值。")
(princ)