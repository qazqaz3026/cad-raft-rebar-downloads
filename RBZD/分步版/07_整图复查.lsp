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
  rb07:adjacency
  (records / id record zone piece atoms index a b links)
  (setq id 0)
  (foreach
    record
    records
    (setq zone (car record))
    (foreach
      piece
      (cadr zone)
      (setq id (1+ id) atoms (cons (list id piece (rb07:rbtk:bounds piece) (car zone) (cadr record)) atoms))))
  (setq index (rb07:rbtk:index atoms))
  (foreach
    a
    atoms
    (foreach
      b
      (rb07:rb2:query (rb07:near (nth 2 a)) index)
      (if
        (and
          (> (car b) (car a))
          (/= (nth 3 a) (nth 3 b))
          (equal (nth 4 a) (nth 4 b))
          (rb07:edge-touch (cadr a) (cadr b)))
        (setq links (cons (list (nth 3 a) (nth 3 b)) (cons (list (nth 3 b) (nth 3 a)) links))))))
  (rb07:rbtk:relations links))
(defun
  rb07:align
  (rows window caps / row family record leaf poly world entries id protected index updated new-box out count)
  (setq id 0 count 0)
  (foreach
    row
    rows
    (setq family (car row) record (cadr row))
    (foreach
      poly
      (nth 2 record)
      (if (< (rb07:rbtk:area poly) 0.0) (setq caps (cons (rb07:world poly family) caps))))
    (foreach
      leaf
      (caddr row)
      (if
        (null (nth 5 leaf))
        (setq
          world
          (rb07:world (rb07:corners (car leaf)) family)
          id
          (1+ id)
          entries
          (cons (list id world (rb07:rbtk:bounds world) (cadr record) (rb07:rbtk:angle-key (cadr family))) entries)))))
  (setq index (rb07:rbtk:index entries) protected (rb07:polygon-index caps))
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
          (setq new-box (rb07:align-box (car leaf) family (cadr record) window index protected)))
        (setq leaf (cons new-box (cdr leaf)) count (1+ count)))
      (setq updated (cons leaf updated)))
    (setq out (cons (append (list family record (reverse updated)) (cdddr row)) out)))
  (list (reverse out) count))
(defun
  rb07:align-box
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
    (rb07:world (rb07:corners box) family)
    bound
    (rb07:rbtk:bounds world)
    max-extension
    (min 500.0 (* 0.25 (rb07:span box 0))))
  (foreach
    entry
    (rb07:rb2:query (mapcar (quote +) bound (quote (-50.0 -50.0 50.0 50.0))) index)
    (if
      (and
        (equal spec (nth 3 entry))
        (= (rb07:rbtk:angle-key (cadr family)) (nth 4 entry))
        (setq peer (rb07:rbtk:bounds (rb07:rbtk:local-points (cadr entry) (car family) (cadr family))))
        (rb07:alignable box peer))
      (foreach
        end
        (quote (0 2))
        (setq
          opposite
          (- 2 end)
          distance-along
          (* (if (= end 0) -1.0 1.0) (- (nth end peer) (nth end box)))
          close-end
          (max 30.0 (min 75.0 (* 0.08 (min (rb07:span box 0) (rb07:span peer 0))))))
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
              (rb07:clear-extension proposal family window protected)
              (setq best proposal best-distance distance-along)))))))
  best)
(defun
  rb07:alignable
  (box peer / width shared-length side)
  (setq
    width
    (min (rb07:span box 1) (rb07:span peer 1))
    shared-length
    (min (rb07:span box 0) (rb07:span peer 0))
    side
    (min (abs (- (cadr box) (nth 3 peer))) (abs (- (nth 3 box) (cadr peer)))))
  (and (<= side (max 2.0 (min 50.0 (* 0.05 width)))) (>= (rb07:overlap box peer 0) (* 0.7 shared-length))))
(defun
  rb07:area
  (poly / origin)
  (if
    poly
    (progn
      (setq origin (car poly))
      (abs (rb07:rbtk:area (mapcar (quote (lambda (pt) (mapcar (quote -) pt origin))) poly))))
    0.0))
(defun
  rb07:around-holes
  (leaf points holes depth / pair)
  (cond
    ((<= (rb07:hole-area (car leaf) holes) 1.0) (rb07:decompose leaf points nil 3))
    ((and (> depth 0) (setq pair (rb07:hole-split leaf holes)))
      (append
        (rb07:around-holes (car pair) points holes (1- depth))
        (rb07:around-holes (cadr pair) points holes (1- depth))))))
(defun
  rb07:arrow
  (layer color point theta depth / base a b)
  (setq
    base
    (polar point (+ theta pi) depth)
    a
    (polar base (+ theta (/ pi 2.0)) (* 0.2 depth))
    b
    (polar base (- theta (/ pi 2.0)) (* 0.2 depth)))
  (list
    (quote (0 . "SOLID"))
    (quote (100 . "AcDbEntity"))
    (cons 8 layer)
    (cons 62 color)
    (quote (100 . "AcDbTrace"))
    (cons 10 (append point (quote (0.0))))
    (cons 11 (append a (quote (0.0))))
    (cons 12 (append b (quote (0.0))))
    (cons 13 (append b (quote (0.0))))))
(defun
  rb07:audit-input
  (grid rows caps / grid-index entries i row poly zone theta demand item hit pending fallback good source)
  (setq i 0 fallback 0)
  (foreach item grid (setq i (1+ i) entries (cons (cons i (cdr item)) entries)))
  (setq grid-index (rb07:rbtk:index entries))
  (foreach
    item
    entries
    (if (eq (nth 5 item) (quote demand)) (setq good (cons item good)) (setq pending (cons (cadr item) pending))))
  (foreach
    row
    rows
    (setq
      zone
      (car (cadr row))
      theta
      (cadar row)
      demand
      (nth 5 zone)
      source
      (rb07:outside-caps (mapcar (quote (lambda (p) (rb07:world p (car row)))) (cadr zone)) caps))
    (foreach
      poly
      source
      (setq
        hit
        (vl-remove-if-not
          (quote (lambda (p) (rb07:same-axis theta (nth 4 p))))
          (rb07:rb2:query (rb07:rbtk:bounds poly) grid-index)))
      (foreach
        poly
        (rb07:subtract-covers poly hit)
        (if
          (> (rb07:area poly) 0.01)
          (setq
            fallback
            (1+ fallback)
            good
            (cons (list nil poly (rb07:rbtk:bounds poly) demand theta (quote demand)) good))))))
  (list good (reverse pending) fallback))
(defun
  rb07:band-box
  (axis fixed span)
  (if
    (= axis 0)
    (list (car span) (car fixed) (cadr span) (cadr fixed))
    (list (car fixed) (car span) (cadr fixed) (cadr span))))
(defun
  rb07:bar-label
  (layer color anchor height label theta style / record out item)
  (setq record (list "text" layer color anchor height label theta 0))
  (if
    (= *rb07-symbol-mode* "TSSD")
    (list (rb07:text layer color anchor height label theta style t))
    (progn
      (foreach
        item
        (rb07:rb4a:label record style)
        (setq
          out
          (cons
            (cond
              ((= (car item) "text") (rb07:text layer color (nth 3 item) height (nth 5 item) theta style nil))
              ((= (car item) "line") (rb07:line layer color (car (nth 3 item)) (cadr (nth 3 item))))
              (t
                (list
                  (quote (0 . "CIRCLE"))
                  (quote (100 . "AcDbEntity"))
                  (cons 8 layer)
                  (cons 62 color)
                  (quote (100 . "AcDbCircle"))
                  (cons 10 (append (nth 3 item) (quote (0.0))))
                  (cons 40 (nth 4 item)))))
            out)))
      (reverse out))))
(defun
  rb07:best-cut
  (leaf axis points holes / box old-area old-hole cut pair x y saving hole-a hole-b score best best-score)
  (setq box (car leaf) old-area (rb07:box-area box) old-hole (rb07:hole-area box holes))
  (foreach
    cut
    (rb07:cuts box axis points holes)
    (if
      (setq pair (rb07:split leaf axis cut))
      (progn
        (setq
          x
          (car pair)
          y
          (cadr pair)
          saving
          (- old-area (rb07:box-area (car x)) (rb07:box-area (car y)))
          hole-a
          (rb07:hole-area (car x) holes)
          hole-b
          (rb07:hole-area (car y) holes))
        (if
          (and
            (rb07:complete-split leaf pair)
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
(defun rb07:box-area (box) (* (rb07:span box 0) (rb07:span box 1)))
(defun
  rb07:candidate-adjacency
  (records / index record zone a b links along across)
  (setq index (rb07:rbtk:index (mapcar (quote (lambda (r) (list (caar r) (cadr r) (nth 2 (car r))))) records)))
  (foreach
    record
    records
    (setq zone (car record) a (nth 2 zone))
    (foreach
      b
      (rb07:rb2:query (mapcar (quote +) a (quote (-1.01 -1.01 1.01 1.01))) index)
      (if
        (and (> (car b) (car zone)) (equal (cadr b) (cadr record)))
        (progn
          (setq along (rb07:overlap a (nth 2 b) 0) across (rb07:overlap a (nth 2 b) 1))
          (if
            (or (and (> along 1.0) (>= across -1.0)) (and (> across 1.0) (>= along -1.0)))
            (setq links (cons (list (car zone) (car b)) (cons (list (car b) (car zone)) links))))))))
  (rb07:rbtk:relations links))
(defun
  rb07:candidate-groups
  (records / index neighbors limit used seed id front member-id group peer result)
  (if
    records
    (progn
      (setq
        index
        (rb07:rbtk:map (mapcar (quote (lambda (record) (cons (caar record) record))) records))
        neighbors
        (rb07:candidate-adjacency records)
        limit
        (apply (quote max) (mapcar (quote caar) records)))
      (foreach
        seed
        records
        (setq id (caar seed))
        (if
          (not (rb07:visited id 1 limit used))
          (progn
            (setq front (list id) used (rb07:visit id 1 limit used) group nil)
            (while
              front
              (setq member-id (car front) front (cdr front) group (cons (rb07:rbtk:get member-id index) group))
              (foreach
                peer
                (rb07:rbtk:get member-id neighbors)
                (if
                  (not (rb07:visited peer 1 limit used))
                  (setq used (rb07:visit peer 1 limit used) front (cons peer front)))))
            (setq result (cons (reverse group) result)))))
      (reverse result))))
(defun
  rb07:candidates
  (rows changes / id row family leaf choice frame poly out)
  (setq id 0)
  (foreach
    row
    rows
    (setq family (car row))
    (foreach
      leaf
      (caddr row)
      (setq id (1+ id) choice (rb07:rbtk:get id changes))
      (if
        (not (eq choice (quote skip)))
        (progn
          (if choice (setq leaf choice))
          (setq
            frame
            (if (nth 5 leaf) (nth 5 leaf) family)
            poly
            (rb07:world (rb07:corners (car leaf)) frame)
            out
            (cons
              (list
                id
                poly
                (rb07:rbtk:bounds poly)
                (cadr (cadr row))
                (cadr family)
                (if (null (nth 5 leaf)) (car leaf))
                (car family))
              out))))))
  (reverse out))
(defun
  rb07:clear-extension
  (box family window protected / world bounds)
  (setq world (rb07:world (rb07:corners box) family) bounds (rb07:rbtk:bounds world))
  (and
    (vl-every (quote (lambda (point) (rb07:inside-window (list nil nil point) window))) world)
    (not
      (vl-some
        (quote (lambda (hit) (> (rb07:area (rb07:rbt:intersection (cadr hit) world)) 1.0)))
        (rb07:rb2:query bounds protected)))))
(defun
  rb07:coalesce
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
    (setq family (car row) record (cadr row) key (rb07:rbtk:angle-key (cadr family)))
    (foreach
      poly
      (nth 2 record)
      (if (< (rb07:rbtk:area poly) 0.0) (setq caps (cons (rb07:world poly family) caps))))
    (foreach
      leaf
      (caddr row)
      (setq id (1+ id))
      (if
        (and (null (nth 4 leaf)) (null (nth 5 leaf)) (null (nth 6 leaf)))
        (setq
          world
          (rb07:world (rb07:corners (car leaf)) family)
          pairs
          (cons (list key (list id world (cadr record) family)) pairs)))))
  (setq
    index
    (rb07:rbtk:relations pairs)
    keys
    (rb07:rbtk:sorted (mapcar (quote car) pairs))
    caps
    (rb07:polygon-index caps))
  (foreach
    key
    keys
    (setq members nil frame (cadr (nth 3 (car (rb07:rbtk:get key index)))))
    (foreach
      entry
      (rb07:rbtk:get key index)
      (setq
        bounds
        (rb07:rbtk:bounds (rb07:rbtk:local-points (cadr entry) (quote (0.0 0.0)) frame))
        members
        (cons (list (list (car entry) nil bounds) (nth 2 entry) nil (nth 3 entry)) members)))
    (foreach
      group
      (rb07:candidate-groups members)
      (if
        (setq bounds (rb07:compact-box group frame window caps))
        (progn
          (setq joined (+ joined (1- (length group))) changes (cons (cons (caaar group) bounds) changes))
          (foreach entry (cdr group) (setq changes (cons (cons (caar entry) (quote skip)) changes)))))))
  (list (rb07:rbtk:map changes) joined))
(defun
  rb07:compact-box
  (group angle window protected / record bounds boxes occupied family world box)
  (if
    (and (cdr group) (<= (length group) 48))
    (progn
      (foreach
        record
        group
        (setq box (nth 2 (car record)) boxes (cons box boxes) bounds (rb07:rbtk:box-union bounds box)))
      (setq occupied (rb07:union-area boxes))
      (if
        (and (> occupied 0.01) (<= (rb07:box-area bounds) (* 1.28 occupied)))
        (progn
          (setq
            family
            (nth 3 (car group))
            world
            (rb07:world (rb07:corners bounds) (list (quote (0.0 0.0)) angle))
            box
            (rb07:rbtk:bounds (rb07:rbtk:local-points world (car family) (cadr family))))
          (if
            (rb07:clear-extension box family window protected)
            (list box nil occupied (> (rb07:box-area bounds) (* 1.15 occupied)))))))))
(defun
  rb07:complete-split
  (leaf pair)
  (<= (abs (- (+ (nth 2 (car pair)) (nth 2 (cadr pair))) (nth 2 leaf))) (max 1.0 (* 1e-07 (nth 2 leaf)))))
(defun
  rb07:contains-box
  (outer inner)
  (and
    (<= (car outer) (+ (car inner) 0.001))
    (<= (cadr outer) (+ (cadr inner) 0.001))
    (>= (nth 2 outer) (- (nth 2 inner) 0.001))
    (>= (nth 3 outer) (- (nth 3 inner) 0.001))))
(defun
  rb07:corners
  (box)
  (list
    (list (car box) (cadr box))
    (list (nth 2 box) (cadr box))
    (list (nth 2 box) (nth 3 box))
    (list (car box) (nth 3 box))))
(defun
  rb07:cover-remainder
  (source candidates holes / polygon leaf id record group pieces group-leaf covers part out)
  (setq id 0)
  (foreach
    polygon
    (rb07:uncovered source candidates)
    (if
      (setq leaf (rb07:leaf (list polygon)))
      (progn
        (setq
          id
          (1+ id)
          record
          (cons (list (list id (cadr leaf) (car leaf) (nth 2 leaf)) (quote (0 0.0)) nil) record)))))
  (foreach
    group
    (rb07:groups record)
    (setq
      pieces
      (mapcar (quote (lambda (entry) (caadr (car entry)))) group)
      group-leaf
      (rb07:leaf pieces)
      covers
      (if
        (<= (rb07:box-area (car group-leaf)) (* 2.5 (nth 2 group-leaf)))
        (list group-leaf)
        (rb07:decompose group-leaf (apply (quote append) pieces) nil 2)))
    (foreach
      part
      covers
      (setq out (cons (list (car part) (cadr part) (nth 2 part) t (> (rb07:hole-area (car part) holes) 1.0)) out))))
  (setq covers (append candidates (reverse out)))
  (foreach
    polygon
    (rb07:uncovered source covers)
    (if
      (setq leaf (rb07:leaf (list polygon)))
      (setq covers (cons (append leaf (list t (> (rb07:hole-area (car leaf) holes) 1.0))) covers))))
  covers)
(defun
  rb07:cut-intervals
  (left right spans / at end out span)
  (setq at left)
  (foreach
    span
    (vl-sort spans (quote rb07:rbtk:less))
    (setq end (min right (car span)))
    (if (> (- end at) 0.001) (setq out (cons (list at end) out)))
    (setq at (max at (cadr span))))
  (if (> (- right at) 0.001) (setq out (cons (list at right) out)))
  (reverse out))
(defun
  rb07:cuts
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
  rb07:decompose
  (leaf points holes depth / result)
  (if (setq result (rb07:search leaf points holes depth nil)) result (rb07:search leaf points holes depth t)))
(defun
  rb07:descend
  (candidate points holes depth relaxed / a b)
  (if
    (and
      candidate
      (setq a (rb07:search (car candidate) points holes (1- depth) relaxed))
      (setq b (rb07:search (cadr candidate) points holes (1- depth) relaxed)))
    (append a b)))
(defun
  rb07:draw
  (geometry / data made attempt)
  (rb07:rbt:need (or (rbwf:tblsearch "APPID" "RB07") (regapp "RB07")) "无法注册05标记。")
  (setq
    attempt
    (vl-catch-all-apply
      (quote
        (lambda
          ()
          (foreach
            data
            geometry
            (rb07:rbt:need
              (rbwf:entmake (if (assoc -3 data) data (append data (quote ((-3 ("RB07" (1000 . "STEP07-1"))))))))
              "无法写入07结果。")
            (setq made (cons (entlast) made)))))
      nil))
  (if
    (vl-catch-all-error-p attempt)
    (progn (foreach data made (entdel data)) (rb07:rbt:need nil "07结果写入失败，已撤回本次图元。"))))
(defun
  rb07:edge-touch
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
          (<= (abs (rb07:rbtk:cross p q u)) (* tol (distance p q)))
          (<= (abs (rb07:rbtk:cross p q v)) (* tol (distance p q))))
        (setq shared t))))
  shared)
(defun
  rb07:fold-strips
  (strips / groups key previous block bounds out)
  (setq groups (rb07:rbtk:relations (mapcar (quote (lambda (b) (list (list (car b) (nth 2 b)) b))) strips)))
  (foreach
    key
    (rb07:rbtk:sorted (mapcar (quote (lambda (b) (list (car b) (nth 2 b)))) strips))
    (if
      (not (equal key previous))
      (progn
        (setq bounds nil previous key)
        (foreach
          block
          (rb07:rbtk:get key groups)
          (if
            (and bounds (equal (nth 3 bounds) (cadr block) 0.001))
            (setq bounds (list (car bounds) (cadr bounds) (nth 2 bounds) (nth 3 block)))
            (progn (if bounds (setq out (cons bounds out))) (setq bounds block))))
        (if bounds (setq out (cons bounds out))))))
  (reverse out))
(defun
  rb07:font
  (requested / small big font style)
  (setq small (findfile "tssdeng.shx") big (findfile "tssdchn.shx"))
  (if (null big) (setq big (findfile "gbcbig.shx")))
  (if
    (and small big)
    (progn
      (setq *rb07-symbol-mode* "TSSD")
      (rb07:rb4a:style
        "RB07-REBAR-TSSD"
        (strcat (vl-filename-base small) (vl-filename-extension small))
        (strcat (vl-filename-base big) (vl-filename-extension big))
        0.7))
    (progn
      (setq font (findfile (strcat (getenv "WINDIR") "/Fonts/simfang.ttf")))
      (if (null font) (setq font (findfile (strcat (getenv "WINDIR") "/Fonts/simsun.ttc"))))
      (rb07:rbt:need font "未找到可显示中文的系统字体，未生成；请检查Windows仿宋或宋体。")
      (setq *rb07-symbol-mode* "GEOMETRY")
      (princ "\n工程钢筋字体不齐：已采用系统中文字体，三级钢符号使用原生图形备用画法。")
      (rb07:rb4a:style "RB07-REBAR-CN" font "" 0.7))))
(defun
  rb07:frame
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
  rb07:groups
  (records / index neighbors limit used seed id front member-id group peer result)
  (if
    records
    (progn
      (setq
        index
        (rb07:rbtk:map (mapcar (quote (lambda (record) (cons (caar record) record))) records))
        neighbors
        (rb07:adjacency records)
        limit
        (apply (quote max) (mapcar (quote caar) records)))
      (foreach
        seed
        records
        (setq id (caar seed))
        (if
          (not (rb07:visited id 1 limit used))
          (progn
            (setq front (list id) used (rb07:visit id 1 limit used) group nil)
            (while
              front
              (setq member-id (car front) front (cdr front) group (cons (rb07:rbtk:get member-id index) group))
              (foreach
                peer
                (rb07:rbtk:get member-id neighbors)
                (if
                  (not (rb07:visited peer 1 limit used))
                  (setq used (rb07:visit peer 1 limit used) front (cons peer front)))))
            (setq result (cons (reverse group) result)))))
      (reverse result))))
(defun
  rb07:handoff-anchor
  (handle / en data)
  (if
    (and
      (eq (type handle) (quote str))
      (setq en (handent handle))
      (setq data (rbwf:entget en (quote ("RBMERGE")))))
    (and (= (cdr (assoc 0 data)) "LWPOLYLINE") (equal (cdr (assoc 1000 (cdadr (assoc -3 data)))) "CELL-MERGE-1"))))
(defun
  rb07:handoff-memory
  (handoff)
  (if (and (listp handoff) (>= (length handoff) 4) (rb07:handoff-anchor (nth 3 handoff))) handoff))
(defun
  rb07:handoff-read
  (/ data content handle value *rb07-record-tail*)
  (if
    (setq data (rbwf:dictsearch (namedobjdict) "RBMERGE_STEP3_V1"))
    (progn
      (setq content (member (quote (1 . "RBMERGE-STEP3-1")) data) handle (cdr (cadr content)))
      (if
        (and content (rb07:handoff-anchor handle))
        (progn
          (setq *rb07-record-tail* (cddr content) value (vl-catch-all-apply (quote rb07:unpack) nil))
          (if
            (and
              (not (vl-catch-all-error-p value))
              (= (length value) 4)
              (null *rb07-record-tail*)
              (numberp (cadr value))
              (> (cadr value) 0))
            (list
              (car value)
              (list (cons (quote spacing) (cadr value)) (cons (quote text-layer) (nth 2 value)))
              (nth 3 value)
              handle)))))))
(defun
  rb07:higher
  (a b / aa bb)
  (setq aa (apply (quote rb07:rbtk:bar-area) (nth 3 a)) bb (apply (quote rb07:rbtk:bar-area) (nth 3 b)))
  (if (equal aa bb 1e-07) (< (car a) (car b)) (> aa bb)))
(defun
  rb07:hole-area
  (box holes / hole area rectangle)
  (setq area 0.0)
  (foreach
    hole
    holes
    (if
      (rb07:rbt:bounds-overlap box (car hole))
      (progn
        (if (null rectangle) (setq rectangle (rb07:corners box)))
        (setq area (+ area (rb07:area (rb07:rbt:intersection (cadr hole) rectangle)))))))
  area)
(defun
  rb07:hole-split
  (leaf holes / box hole axis cut parts left right safe best best-safe)
  (setq box (car leaf))
  (foreach
    hole
    holes
    (if
      (> (rb07:hole-area box (list hole)) 1.0)
      (foreach
        axis
        (quote (1 0))
        (foreach
          cut
          (list (nth axis (car hole)) (nth (+ axis 2) (car hole)))
          (if
            (and
              (< (+ (nth axis box) 0.01) cut (- (nth (+ axis 2) box) 0.01))
              (setq parts (rb07:split leaf axis cut))
              (rb07:complete-split leaf parts))
            (progn
              (setq
                left
                (car parts)
                right
                (cadr parts)
                safe
                (+
                  (if (<= (rb07:hole-area (car left) holes) 1.0) (nth 2 left) 0.0)
                  (if (<= (rb07:hole-area (car right) holes) 1.0) (nth 2 right) 0.0)))
              (if (or (null best) (> safe best-safe)) (setq best parts best-safe safe))))))))
  best)
(defun
  rb07:in-window
  (zone family box)
  (vl-every
    (quote
      (lambda
        (poly)
        (vl-every
          (quote
            (lambda
              (point)
              (rb07:inside-window (list nil nil (rb07:rbtk:world-point point (car family) (cadr family))) box)))
          poly)))
    (cadr zone)))
(defun rb07:inside-window (number box) (rb07:rbz:within (trans (append (nth 2 number) (quote (0.0))) 0 1) box))
(defun
  rb07:join-bands
  (boxes axis / entries box key groups prior span block out)
  (foreach
    box
    boxes
    (setq
      key
      (list (nth (- 1 axis) box) (nth (- 3 axis) box))
      span
      (list (nth axis box) (nth (+ axis 2) box))
      entries
      (cons (list key span) entries)))
  (setq groups (rb07:rbtk:relations entries))
  (foreach
    key
    (rb07:rbtk:sorted (mapcar (quote car) entries))
    (if
      (not (equal prior key))
      (progn
        (setq prior key block nil)
        (foreach
          span
          (rb07:rbtk:get key groups)
          (if
            (and block (equal (cadr block) (car span) 1e-07))
            (setq block (list (car block) (cadr span)))
            (progn (if block (setq out (cons (rb07:band-box axis key block) out))) (setq block span))))
        (if block (setq out (cons (rb07:band-box axis key block) out))))))
  out)
(defun
  rb07:join-results
  (rectangles / entries rect key prior groups group first theta origin boxes count box poly out id)
  (setq id 0)
  (foreach
    rect
    rectangles
    (setq key (cons (rb07:rbtk:angle-key (nth 4 rect)) (nth 3 rect)) entries (cons (list key rect) entries)))
  (setq groups (rb07:rbtk:relations entries))
  (foreach
    key
    (rb07:rbtk:sorted (mapcar (quote car) entries))
    (if
      (not (equal prior key))
      (progn
        (setq
          prior
          key
          group
          (rb07:rbtk:get key groups)
          first
          (car group)
          theta
          (nth 4 first)
          origin
          (nth 6 first)
          boxes
          (mapcar
            (quote
              (lambda
                (item)
                (if
                  (= theta (nth 4 item))
                  (rb07:shift-box (nth 5 item) (car (rb07:rbtk:local-points (list (nth 6 item)) origin theta)))
                  nil)))
            group))
        (if
          (member nil boxes)
          (foreach rect group (setq id (1+ id) out (cons (cons id (cdr rect)) out)))
          (progn
            (setq count 0)
            (while
              (/= count (length boxes))
              (setq count (length boxes) boxes (rb07:join-bands (rb07:join-bands boxes 0) 1)))
            (foreach
              box
              boxes
              (setq
                id
                (1+ id)
                poly
                (rb07:world (rb07:corners box) (list origin theta))
                out
                (cons (list id poly (rb07:rbtk:bounds poly) (nth 3 first) theta box origin) out))))))))
  (reverse out))
(defun
  rb07:larger-first
  (a b / sa sb aa ab)
  (setq
    sa
    (cadr (cadr a))
    sb
    (cadr (cadr b))
    aa
    (apply (quote rb07:rbtk:bar-area) sa)
    ab
    (apply (quote rb07:rbtk:bar-area) sb))
  (if (= aa ab) (< (car (caadr a)) (car (caadr b))) (> aa ab)))
(defun
  rb07:leaf
  (pieces / poly bounds area)
  (setq area 0.0)
  (foreach
    poly
    pieces
    (setq bounds (rb07:rbtk:box-union bounds (rb07:rbtk:bounds poly)) area (+ area (rb07:area poly))))
  (if (> area 0.01) (list bounds pieces area)))
(defun
  rb07:line
  (layer color a b)
  (list
    (quote (0 . "LINE"))
    (quote (100 . "AcDbEntity"))
    (cons 8 layer)
    (cons 62 color)
    (quote (100 . "AcDbLine"))
    (cons 10 (append a (quote (0.0))))
    (cons 11 (append b (quote (0.0))))))
(defun rb07:local-box (poly origin theta) (rb07:rbtk:bounds (rb07:rbtk:local-points poly origin theta)))
(defun
  rb07:local-caps
  (zone family index / world local poly entry caps)
  (setq world (rb07:rbtk:bounds (rb07:world (rb07:corners (nth 2 zone)) family)))
  (foreach
    entry
    (rb07:rb2:query world index)
    (setq poly (rb07:rbtk:local-points (cadr entry) (car family) (cadr family)) local (rb07:rbtk:bounds poly))
    (if (rb07:rbt:bounds-overlap (nth 2 zone) local) (setq caps (cons (list local poly) caps))))
  caps)
(defun
  rb07:local-patch
  (leaf loops holes / box minimum poly tail a b skew)
  (setq box (car leaf) minimum (min (rb07:span box 0) (rb07:span box 1)))
  (if
    (and
      (<= (length (cadr leaf)) 6)
      (<= (rb07:box-area box) (* 2.5 (nth 2 leaf)))
      (<= (rb07:hole-area box holes) 1.0))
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
  rb07:made
  (/ ss i data entities)
  (setq ss (rbwf:ssget "_X" (quote ((8 . "RB07-*") (410 . "Model") (-3 ("RB07"))))) i 0)
  (repeat
    (if ss (sslength ss) 0)
    (setq data (ssname ss i) i (1+ i))
    (if
      (equal (cdr (assoc 1000 (cdadr (assoc -3 (rbwf:entget data (quote ("RB07"))))))) "STEP07-1")
      (setq entities (cons data entities))))
  entities)
(defun
  rb07:missing
  (requirements
    rectangles
    baseline
    /
    cover
    prior
    item
    theta
    demand
    hit
    poly
    misses
    insufficient
    previous
    extra
    new-area
    old-area)
  (setq cover (rb07:rbtk:index rectangles) prior (rb07:rbtk:index baseline) new-area 0.0 old-area 0.0)
  (foreach
    item
    requirements
    (setq
      theta
      (nth 4 item)
      demand
      (* 100.0 (nth 3 item))
      hit
      (vl-remove-if-not
        (quote
          (lambda
            (p)
            (and
              (rb07:same-axis theta (nth 4 p))
              (>= (+ 1e-07 (apply (quote rb07:rbtk:bar-area) (nth 3 p))) demand))))
        (rb07:rb2:query (nth 2 item) cover)))
    (setq insufficient (rb07:subtract-covers (cadr item) hit))
    (if
      insufficient
      (progn
        (setq
          previous
          (vl-remove-if-not
            (quote
              (lambda
                (p)
                (and
                  (rb07:same-axis theta (nth 4 p))
                  (>= (+ 1e-07 (apply (quote rb07:rbtk:bar-area) (nth 3 p))) demand))))
            (rb07:rb2:query (nth 2 item) prior)))
        (foreach
          poly
          insufficient
          (if
            (> (rb07:area poly) 0.01)
            (progn
              (setq
                extra
                (max
                  0.0
                  (min
                    (rb07:area poly)
                    (-
                      (rb07:area poly)
                      (apply (quote +) (mapcar (quote rb07:area) (rb07:subtract-covers poly previous))))))
                new-area
                (+ new-area extra)
                old-area
                (+ old-area (- (rb07:area poly) extra))
                misses
                (cons poly misses))))))))
  (list (reverse misses) old-area new-area))
(defun rb07:near (box) (list (- (car box) 0.01) (- (cadr box) 0.01) (+ (nth 2 box) 0.01) (+ (nth 3 box) 0.01)))
(defun
  rb07:notch-split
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
        (rb07:box-area (car candidate))
        limit
        (* 0.95 original)
        tail
        (cons (last loop) (append loop (list (car loop)))))
      (while
        (cddr tail)
        (setq vertex (cadr tail))
        (if
          (< (rb07:rbtk:cross (car tail) vertex (caddr tail)) -0.01)
          (foreach
            axis
            (quote (1 0))
            (setq cut (nth axis vertex))
            (if
              (and
                (not (member (list axis cut) tried))
                (setq pair (rb07:split leaf axis cut))
                (rb07:complete-split leaf pair)
                (<= (rb07:hole-area (caar pair) holes) 1.0)
                (<= (rb07:hole-area (caadr pair) holes) 1.0)
                (< (setq area (+ (rb07:box-area (caar pair)) (rb07:box-area (caadr pair)))) limit))
              (if
                (= axis 1)
                (if (or (null parallel-area) (< area parallel-area)) (setq parallel pair parallel-area area))
                (if (or (null across-area) (< area across-area)) (setq across pair across-area area))))
            (setq tried (cons (list axis cut) tried))))
        (setq tail (cdr tail)))))
  (setq best (if (and parallel (or (null across) (<= parallel-area (* 1.01 across-area)))) parallel across))
  (mapcar
    (quote (lambda (part) (append part (list (> (rb07:box-area (car part)) (* 1.15 (nth 2 part))) nil nil t))))
    best))
(defun
  rb07:outside-caps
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
              (rb07:rbt:bounds-overlap (rb07:rbtk:bounds piece) (car cap))
              (> (rb07:area (rb07:rbt:intersection piece (cadr cap))) 0.01))
            (rb07:rbt:subtract piece (cadr cap))
            (list piece))
          parts)))
    (setq pieces (reverse parts)))
  pieces)
(defun rb07:overlap (a b axis) (- (min (nth (+ axis 2) a) (nth (+ axis 2) b)) (max (nth axis a) (nth axis b))))
(defun
  rb07:plan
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
  (setq clipped 0 cap-index (rb07:polygon-index caps))
  (foreach
    family
    (caar handoff)
    (setq local-window (rb07:window-in-family box family) local-bounds (rb07:rbtk:bounds local-window))
    (foreach
      record
      (nth 2 family)
      (setq zone (car record))
      (cond
        ((rb07:in-window zone family box) (setq selected (cons (list family record) selected)))
        ((and
            (rb07:rbt:bounds-overlap (nth 2 zone) local-bounds)
            (vl-some
              (quote (lambda (poly) (> (rb07:area (rb07:rbt:intersection poly local-window)) 1.0)))
              (cadr zone)))
          (setq clipped (1+ clipped))))))
  (setq protected caps)
  (foreach
    entry
    selected
    (foreach
      poly
      (nth 2 (cadr entry))
      (if (< (rb07:rbtk:area poly) 0.0) (setq protected (cons (rb07:world poly (car entry)) protected)))))
  (setq protected (rb07:polygon-index protected))
  (foreach
    entry
    (vl-sort selected (quote rb07:larger-first))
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
        (quote (lambda (poly) (list (rb07:rbtk:bounds poly) poly)))
        (vl-remove-if-not (quote (lambda (p) (< (rb07:rbtk:area p) 0.0))) loops))
      local-caps
      (rb07:local-caps zone family cap-index)
      source
      (rb07:outside-caps (cadr zone) local-caps)
      leaf
      (rb07:leaf source)
      hole
      (append hole local-caps)
      tilted
      (if leaf (rb07:tilted-leaf leaf loops family box protected))
      candidates
      (cond (tilted (list tilted)) (leaf (rb07:local-patch leaf loops hole))))
    (if (and leaf (null candidates)) (setq candidates (rb07:decompose leaf points hole 3)))
    (if (and leaf hole (null candidates)) (setq candidates (rb07:around-holes leaf points hole 5)))
    (if
      (and
        (car candidates)
        (null (cdr candidates))
        (setq split (rb07:notch-split leaf loops (car candidates) hole)))
      (setq candidates split))
    (if (and leaf (null tilted)) (setq candidates (rb07:cover-remainder source candidates hole)))
    (setq rows (cons (list family record candidates (if leaf (nth 2 leaf) 0.0) 0.0) rows)))
  (list (reverse rows) clipped))
(defun
  rb07:polygon-index
  (polygons / id polygon entries)
  (setq id 0)
  (foreach polygon polygons (setq id (1+ id) entries (cons (list id polygon (rb07:rbtk:bounds polygon)) entries)))
  (rb07:rbtk:index entries))
(defun
  rb07:protected
  (rows caps / row family poly holes cells index id hole neighbors)
  (setq id 0)
  (foreach
    row
    rows
    (setq family (car row))
    (foreach
      poly
      (nth 2 (cadr row))
      (if (< (rb07:rbtk:area poly) 0.0) (setq holes (cons (list (rb07:world poly family) (cadr family)) holes))))
    (foreach
      poly
      (cadr (car (cadr row)))
      (setq
        poly
        (rb07:world poly family)
        id
        (1+ id)
        cells
        (cons (list id poly (rb07:rbtk:bounds poly) (cadr family)) cells))))
  (setq index (rb07:rbtk:index cells))
  (foreach
    hole
    holes
    (setq
      poly
      (car hole)
      neighbors
      (vl-remove-if-not
        (quote (lambda (cell) (rb07:same-axis (cadr hole) (nth 3 cell))))
        (rb07:rb2:query (rb07:rbtk:bounds poly) index)))
    (if
      (vl-some (quote (lambda (part) (> (rb07:area part) 0.01))) (rb07:subtract-covers poly neighbors))
      (setq caps (cons poly caps))))
  (rb07:polygon-index caps))
(defun
  rb07:protected-cutters
  (box origin theta obstacles / obstacle local edges ys y0 y1 band hit cuts edge a b drift divisions dy i)
  (foreach
    obstacle
    obstacles
    (setq
      local
      (rb07:rbtk:local-points (cadr obstacle) origin theta)
      edges
      (rb07:rbt:intersection local (rb07:corners box)))
    (if
      (> (rb07:area edges) 0.01)
      (progn
        (setq ys (rb07:rbtk:sorted (mapcar (quote cadr) edges)))
        (while
          (cdr ys)
          (setq y0 (car ys) y1 (cadr ys) ys (cdr ys))
          (if
            (> (- y1 y0) 0.001)
            (progn
              (setq drift 0.0 edge (append edges (list (car edges))))
              (while
                (cdr edge)
                (setq a (car edge) b (cadr edge) edge (cdr edge))
                (if
                  (and
                    (<= (min (cadr a) (cadr b)) y0 y1 (max (cadr a) (cadr b)))
                    (> (abs (- (cadr a) (cadr b))) 0.001))
                  (setq drift (max drift (* (abs (- (car a) (car b))) (/ (- y1 y0) (abs (- (cadr a) (cadr b)))))))))
              (setq divisions (min 8 (1+ (fix (/ drift 160.0)))) dy (/ (- y1 y0) divisions) i 0)
              (repeat
                divisions
                (setq
                  band
                  (list (car box) (+ y0 (* i dy)) (nth 2 box) (if (= (1+ i) divisions) y1 (+ y0 (* (1+ i) dy))))
                  hit
                  (rb07:rbt:intersection edges (rb07:corners band))
                  i
                  (1+ i))
                (if (> (rb07:area hit) 0.01) (setq cuts (cons (rb07:rbtk:bounds hit) cuts))))))))))
  cuts)
(defun rb07:rb2:g (k p) (cdr (assoc k p)))
(defun
  rb07:rb2:query
  (box tree / out cell)
  (if
    (and tree (rb07:rbt:bounds-overlap box (car tree)))
    (if
      (cadr tree)
      (progn
        (foreach cell (cadr tree) (if (rb07:rbt:bounds-overlap box (nth 2 cell)) (setq out (cons cell out))))
        out)
      (append (rb07:rb2:query box (nth 2 tree)) (rb07:rb2:query box (nth 3 tree))))))
(defun
  rb07:rb42:cap-name
  (layer / upper)
  (setq upper (strcase layer))
  (or (wcmatch layer "*承台*,*承臺*") (wcmatch upper "*PILE*CAP*,CAP,CAPS,CT")))
(defun
  rb07:rb4a:label
  (rec
    style
    /
    raw
    pos
    prefix
    suffix
    h
    ang
    anchor
    leftbox
    rightbox
    lw
    rw
    gap
    glyph
    total
    start
    point
    center
    layer
    color
    result
    v)
  (setq raw (nth 5 rec) pos (vl-string-search "%%132" raw))
  (if
    (null pos)
    (list rec)
    (progn
      (setq
        prefix
        (substr raw 1 pos)
        suffix
        (substr raw (+ pos 6))
        h
        (nth 4 rec)
        ang
        (nth 6 rec)
        anchor
        (nth 3 rec)
        leftbox
        (rb07:rb4a:textbox prefix h style)
        rightbox
        (rb07:rb4a:textbox suffix h style)
        lw
        (- (caadr leftbox) (caar leftbox))
        rw
        (- (caadr rightbox) (caar rightbox))
        gap
        (* 0.12 h)
        glyph
        (* 0.95 h)
        total
        (+ lw rw (* 2.0 gap) glyph)
        start
        (polar anchor (+ ang pi) (/ total 2.0))
        layer
        (cadr rec)
        color
        (nth 2 rec)
        point
        (polar start ang (- (caar leftbox))))
      (setq
        result
        (list (list "text" layer color point h prefix ang 0))
        center
        (rb07:rbtk:world-point (list (+ lw gap (/ glyph 2.0)) (* h 0.47)) start ang))
      (setq result (append result (list (list "circle" layer color center (* h 0.28)))))
      (foreach
        v
        (list
          (list (list (- (* h 0.1)) 0.0) (list (- (* h 0.1)) h))
          (list (list (* h 0.1) 0.0) (list (* h 0.1) h))
          (list (list (- (* h 0.38)) (- (* h 0.06))) (list (* h 0.38) (- (* h 0.06)))))
        (setq
          result
          (append
            result
            (list
              (list
                "line"
                layer
                color
                (mapcar
                  (quote
                    (lambda
                      (q)
                      (rb07:rbtk:world-point
                        q
                        (rb07:rbtk:world-point (list (+ lw gap (/ glyph 2.0)) 0.0) start ang)
                        ang)))
                  v))))))
      (setq point (polar start ang (- (+ lw (* 2.0 gap) glyph) (caar rightbox))))
      (append result (list (list "text" layer color point h suffix ang 0))))))
(defun
  rb07:rb4a:style
  (base font big width / candidate n d)
  (setq candidate base n 0)
  (while
    (and
      (setq d (rbwf:tblsearch "STYLE" candidate))
      (not
        (and
          (= (strcase (cdr (assoc 3 d))) (strcase font))
          (= (strcase (if (assoc 4 d) (cdr (assoc 4 d)) "")) (strcase big))
          (< (abs (- (cdr (assoc 41 d)) width)) 1e-08)
          (= (cdr (assoc 70 d)) 0)
          (= (cdr (assoc 71 d)) 0))))
    (setq n (1+ n) candidate (strcat base "-" (itoa n)))
    (rb07:rbt:need (< n 100) "标注字体样式名称冲突过多，未生成。"))
  (if
    (null d)
    (rb07:rbt:need
      (rbwf:entmake
        (list
          (quote (0 . "STYLE"))
          (quote (100 . "AcDbSymbolTableRecord"))
          (quote (100 . "AcDbTextStyleTableRecord"))
          (cons 2 candidate)
          (quote (70 . 0))
          (quote (40 . 0.0))
          (cons 41 width)
          (quote (50 . 0.0))
          (quote (71 . 0))
          (quote (42 . 0.0))
          (cons 3 font)
          (cons 4 big)))
      "无法建立附加筋专用文字样式。"))
  candidate)
(defun
  rb07:rb4a:textbox
  (s height style / box)
  (setq
    box
    (textbox
      (list
        (quote (0 . "TEXT"))
        (cons 1 s)
        (cons 7 style)
        (cons 40 height)
        (cons 41 (rb07:rb4a:width style))
        (quote (50 . 0.0))
        (quote (72 . 0))
        (quote (73 . 0)))))
  (rb07:rbt:need box "无法测量附加筋标注，未生成。")
  box)
(defun
  rb07:rb4a:width
  (style / d)
  (setq d (rbwf:tblsearch "STYLE" style))
  (if (assoc 41 d) (cdr (assoc 41 d)) 0.7))
(defun
  rb07:rbt:bounds-overlap
  (a b)
  (and (< (car a) (nth 2 b)) (< (car b) (nth 2 a)) (< (cadr a) (nth 3 b)) (< (cadr b) (nth 3 a))))
(defun
  rb07:rbt:clean-poly
  (ps / result p)
  (foreach p ps (if (or (null result) (> (distance p (car result)) 1e-05)) (setq result (cons p result))))
  (setq result (reverse result))
  (if
    (and (> (length result) 1) (< (distance (car result) (last result)) 1e-05))
    (setq result (reverse (cdr (reverse result)))))
  (if (and (>= (length result) 3) (> (abs (rb07:rbtk:area result)) 0.0001)) result))
(defun
  rb07:rbt:half
  (ps a b sign / out prev dp dc curr ratio hit)
  (if
    ps
    (progn
      (setq prev (last ps) dp (* sign (rb07:rbtk:cross a b prev)))
      (foreach
        curr
        ps
        (setq dc (* sign (rb07:rbtk:cross a b curr)))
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
      (rb07:rbt:clean-poly (reverse out)))))
(defun
  rb07:rbt:intersection
  (subject clip / tail remaining)
  (if (< (rb07:rbtk:area clip) 0.0) (setq clip (reverse clip)))
  (setq remaining subject tail (append clip (list (car clip))))
  (while
    (and remaining (cdr tail))
    (setq remaining (rb07:rbt:half remaining (car tail) (cadr tail) 1.0) tail (cdr tail)))
  remaining)
(defun rb07:rbt:need (test message) (if (not test) (rb07:rbtk:fail message)))
(defun
  rb07:rbt:subtract
  (subject cutter / remaining out outside tail)
  (if (< (rb07:rbtk:area cutter) 0.0) (setq cutter (reverse cutter)))
  (setq remaining subject tail (append cutter (list (car cutter))))
  (while
    (and remaining (cdr tail))
    (setq outside (rb07:rbt:half remaining (car tail) (cadr tail) -1.0))
    (if outside (setq out (cons outside out)))
    (setq remaining (rb07:rbt:half remaining (car tail) (cadr tail) 1.0) tail (cdr tail)))
  (reverse out))
(defun
  rb07:rbtf:locked
  (layer / data)
  (setq data (rbwf:tblsearch "LAYER" layer))
  (or (null data) (/= 0 (logand 4 (cdr (assoc 70 data))))))
(defun
  rb07:rbtio:ensure-layer
  (name color)
  (if
    (rbwf:tblsearch "LAYER" name)
    (not (rb07:rbtf:locked name))
    (rbwf:entmake
      (list
        (quote (0 . "LAYER"))
        (quote (100 . "AcDbSymbolTableRecord"))
        (quote (100 . "AcDbLayerTableRecord"))
        (cons 2 name)
        (quote (70 . 0))
        (cons 62 color)
        (quote (6 . "Continuous"))))))
(defun rb07:rbtk:angle-key (angle) (rb07:rbtk:round-even (/ (rb07:rbtk:axis-angle angle) 1e-06)))
(defun
  rb07:rbtk:area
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
  rb07:rbtk:axis-angle
  (angle)
  (setq angle (rem angle pi))
  (if (< angle 0.0) (setq angle (+ angle pi)))
  (if (< (min angle (- pi angle)) 1e-10) 0.0 angle))
(defun rb07:rbtk:bar-area (diameter spacing) (/ (* (/ (* pi (* diameter diameter)) 4.0) 1000.0) spacing))
(defun
  rb07:rbtk:bounds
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
  rb07:rbtk:box-union
  (a b)
  (if a (list (min (car a) (car b)) (min (cadr a) (cadr b)) (max (nth 2 a) (nth 2 b)) (max (nth 3 a) (nth 3 b))) b))
(defun
  rb07:rbtk:cross
  (a b c)
  (- (* (- (car b) (car a)) (- (cadr c) (cadr b))) (* (- (cadr b) (cadr a)) (- (car c) (car b)))))
(defun rb07:rbtk:drop (n items) (repeat n (setq items (cdr items))) items)
(defun rb07:rbtk:fail (message) (setq *rbwf-last-error* message) (setq *rb07-rbtk-last-error* message) (exit))
(defun
  rb07:rbtk:get
  (key tree / found result entry)
  (while
    (and tree (not found))
    (setq entry (car tree))
    (cond
      ((equal key (car entry)) (setq result (cdr entry) found t))
      ((rb07:rbtk:less key (car entry)) (setq tree (cadr tree)))
      (t (setq tree (caddr tree)))))
  result)
(defun
  rb07:rbtk:index
  (cells / box cell axis ordered half left right)
  (foreach cell cells (setq box (rb07:rbtk:box-union box (nth 2 cell))))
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
        (rb07:rbtk:index (rb07:rbtk:take half ordered))
        right
        (rb07:rbtk:index (rb07:rbtk:drop half ordered)))
      (list box nil left right))))
(defun
  rb07:rbtk:less
  (a b)
  (cond
    ((equal a b) nil)
    ((and (listp a) (listp b))
      (while (and a b (equal (car a) (car b))) (setq a (cdr a) b (cdr b)))
      (cond ((null a) (not (null b))) ((null b) nil) (t (rb07:rbtk:less (car a) (car b)))))
    (t (< a b))))
(defun
  rb07:rbtk:local-points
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
  rb07:rbtk:map
  (entries / *rb07-rbtk-map-tail*)
  (setq *rb07-rbtk-map-tail* (vl-sort entries (quote (lambda (a b) (rb07:rbtk:less (car a) (car b))))))
  (rb07:rbtk:map-count (length *rb07-rbtk-map-tail*)))
(defun
  rb07:rbtk:map-count
  (n / left entry right half)
  (if
    (> n 0)
    (progn
      (setq
        half
        (fix (/ n 2))
        left
        (rb07:rbtk:map-count half)
        entry
        (car *rb07-rbtk-map-tail*)
        *rb07-rbtk-map-tail*
        (cdr *rb07-rbtk-map-tail*)
        right
        (rb07:rbtk:map-count (- n half 1)))
      (list entry left right))))
(defun
  rb07:rbtk:readable
  (angle)
  (setq angle (rem angle (* 2.0 pi)))
  (if (< angle 0) (setq angle (+ angle (* 2.0 pi))))
  (if (and (> angle (/ pi 2.0)) (<= angle (* pi 1.5))) (rem (+ angle pi) (* 2.0 pi)) angle))
(defun
  rb07:rbtk:relations
  (pairs / ordered key vals entries pair)
  (setq ordered (rb07:rbtk:sorted pairs))
  (while
    ordered
    (setq key (caar ordered) vals nil)
    (while (and ordered (equal key (caar ordered))) (setq vals (cons (cadar ordered) vals) ordered (cdr ordered)))
    (setq entries (cons (cons key (reverse vals)) entries)))
  (rb07:rbtk:map entries))
(defun
  rb07:rbtk:round-even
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
(defun rb07:rbtk:sorted (items) (vl-sort items (quote rb07:rbtk:less)))
(defun rb07:rbtk:take (n items / out) (repeat n (setq out (cons (car items) out) items (cdr items))) (reverse out))
(defun
  rb07:rbtk:vertices
  (data / points pair valid signs n tail value)
  (setq
    valid
    (and
      (= (cdr (assoc 0 data)) "LWPOLYLINE")
      (assoc 70 data)
      (/= 0 (logand 1 (cdr (assoc 70 data))))
      (rb07:rbtk:xy data)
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
          (rb07:rbtk:cross (car tail) (cadr tail) (caddr tail))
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
  rb07:rbtk:world-point
  (p origin angle)
  (list
    (+ (car origin) (* (cos angle) (car p)) (- (* (sin angle) (cadr p))))
    (+ (cadr origin) (* (sin angle) (car p)) (* (cos angle) (cadr p)))))
(defun
  rb07:rbtk:xy
  (data / normal)
  (setq normal (cdr (assoc 210 data)))
  (or (null normal) (equal normal (quote (0.0 0.0 1.0)) 1e-09)))
(defun
  rb07:rbz:within
  (point box)
  (and box (<= (car box) (car point) (nth 2 box)) (<= (cadr box) (cadr point) (nth 3 box))))
(defun
  rb07:read-caps
  (box / world ss i data layer custom polygon caps)
  (setq
    world
    (rb07:rbtk:bounds (mapcar (quote (lambda (pt) (trans pt 1 0))) (rb07:corners box)))
    custom
    (rb07:rb2:g (quote ct-layers) *rbcell-settings*)
    ss
    (rbwf:ssget "_X" (quote ((0 . "LWPOLYLINE") (410 . "Model"))))
    i
    0)
  (repeat
    (if ss (sslength ss) 0)
    (setq data (rbwf:entget (ssname ss i) nil) i (1+ i) layer (cdr (assoc 8 data)))
    (if
      (and
        (rbwf:cap-layer layer (rb07:rb42:cap-name layer) custom)
        (setq polygon (rb07:rbtk:vertices data))
        (rb07:rbt:bounds-overlap world (rb07:rbtk:bounds polygon)))
      (setq caps (cons polygon caps))))
  caps)
(defun
  rb07:read-grid
  (window settings / ss i data values poly bounds rows key previous entry unique)
  (setq
    ss
    (rbwf:ssget
      "_X"
      (quote ((0 . "LWPOLYLINE") (8 . "RBCELL-DEMAND,RBCELL-CHECK") (410 . "Model") (-3 ("RBCELL")))))
    i
    0)
  (repeat
    (if ss (sslength ss) 0)
    (setq data (rbwf:entget (ssname ss i) (quote ("RBCELL"))) i (1+ i))
    (if
      (and
        (setq values (rb07:record data))
        (equal (nth 2 values) (rb07:rb2:g (quote spacing) settings) 1e-08)
        (equal (strcase (nth 4 values)) (strcase (rb07:rb2:g (quote text-layer) settings)))
        (rb07:rbtk:xy data)
        (or (null (assoc 38 data)) (equal (cdr (assoc 38 data)) 0.0 1e-07))
        (= 1 (logand 1 (cdr (assoc 70 data))))
        (not (vl-some (quote (lambda (p) (and (= (car p) 42) (/= (cdr p) 0.0)))) data))
        (setq poly (mapcar (quote cdr) (vl-remove-if-not (quote (lambda (p) (= (car p) 10))) data)))
        (>= (length poly) 3)
        (vl-every (quote (lambda (p) (rb07:inside-window (list nil nil p) window))) poly))
      (setq
        bounds
        (rb07:rbtk:bounds poly)
        key
        (list
          (rb07:rbtk:sorted poly)
          (rb07:rbtk:angle-key (nth 3 values))
          (nth 1 values)
          (vl-symbol-name (car values)))
        rows
        (cons (list key poly bounds (nth 1 values) (nth 3 values) (car values)) rows))))
  (foreach
    entry
    (vl-sort rows (quote (lambda (a b) (rb07:rbtk:less (car a) (car b)))))
    (if (not (equal (car entry) previous)) (setq previous (car entry) unique (cons entry unique))))
  (reverse unique))
(defun
  rb07:record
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
          (rb07:rbtk:axis-angle (atan (cadr axis) (car axis)))
          layer)))))
(defun
  rb07:rect-difference
  (box cutters / ys cutter lo hi span mid spans slices)
  (if
    (null cutters)
    (list box)
    (progn
      (setq ys (list (cadr box) (nth 3 box)))
      (foreach
        cutter
        cutters
        (setq ys (cons (max (cadr box) (cadr cutter)) (cons (min (nth 3 box) (nth 3 cutter)) ys))))
      (setq ys (rb07:rbtk:sorted ys))
      (while
        (cdr ys)
        (setq lo (car ys) hi (cadr ys) mid (/ (+ lo hi) 2.0) spans nil ys (cdr ys))
        (if
          (> (- hi lo) 0.001)
          (progn
            (foreach
              cutter
              cutters
              (if
                (< (cadr cutter) mid (nth 3 cutter))
                (setq spans (cons (list (car cutter) (nth 2 cutter)) spans))))
            (foreach
              span
              (rb07:cut-intervals (car box) (nth 2 box) spans)
              (setq slices (cons (list (car span) lo (cadr span) hi) slices))))))
      (rb07:fold-strips slices))))
(defun
  rb07:rectangle
  (id box spec theta origin / poly)
  (setq poly (rb07:world (rb07:corners box) (list origin theta)))
  (list id poly (rb07:rbtk:bounds poly) spec theta box origin))
(defun
  rb07:resolve
  (candidates
    protected
    /
    index
    candidate
    hit
    checks
    clean
    cutters
    box
    spec
    theta
    origin
    poly
    id
    part
    result
    cut-count
    tilted
    protected-count
    mixed
    reason
    envelope
    fallback)
  (setq index (rb07:rbtk:index candidates) id 0 cut-count 0 tilted 0 protected-count 0 mixed 0 fallback 0)
  (foreach
    candidate
    candidates
    (setq
      poly
      (cadr candidate)
      theta
      (nth 4 candidate)
      box
      (nth 5 candidate)
      origin
      (nth 6 candidate)
      spec
      (nth 3 candidate)
      cutters
      nil)
    (if
      (null box)
      (progn
        (setq envelope (rb07:local-box poly origin theta))
        (if
          (and
            (<= (rb07:box-area envelope) (* 2.5 (rb07:area poly)))
            (rb07:clear-extension envelope (list origin theta) *rb07-recovery-window* protected)
            (setq part (rb07:world (rb07:corners envelope) (list origin theta)))
            (not
              (vl-some
                (quote (lambda (p) (and (not (rb07:same-axis theta (nth 4 p))) (rb07:touches-area part (cadr p)))))
                (rb07:rb2:query (rb07:rbtk:bounds part) index))))
          (setq box envelope fallback (1+ fallback)))))
    (setq
      reason
      (cond
        ((null box) (setq tilted (1+ tilted)))
        ((vl-some
            (quote (lambda (p) (and (not (rb07:same-axis theta (nth 4 p))) (rb07:touches-area poly (cadr p)))))
            (rb07:rb2:query (nth 2 candidate) index))
          (setq mixed (1+ mixed)))))
    (if
      reason
      (setq checks (cons poly checks))
      (progn
        (setq
          cutters
          (rb07:protected-cutters
            box
            origin
            theta
            (rb07:rb2:query (rb07:rbtk:bounds (rb07:world (rb07:corners box) (list origin theta))) protected)))
        (if cutters (setq protected-count (1+ protected-count)))
        (foreach
          part
          (rb07:rect-difference box cutters)
          (setq id (1+ id) clean (cons (rb07:rectangle id part spec theta origin) clean))))))
  (setq clean (reverse clean) index (rb07:rbtk:index clean) id 0)
  (foreach
    candidate
    clean
    (setq
      box
      (nth 5 candidate)
      theta
      (nth 4 candidate)
      origin
      (nth 6 candidate)
      spec
      (nth 3 candidate)
      cutters
      nil)
    (foreach
      hit
      (rb07:rb2:query (nth 2 candidate) index)
      (if
        (and (rb07:same-axis theta (nth 4 hit)) (rb07:higher hit candidate))
        (progn
          (setq part (rb07:local-box (cadr hit) origin theta))
          (if
            (and (> (rb07:overlap box part 0) 0.001) (> (rb07:overlap box part 1) 0.001))
            (setq cutters (cons part cutters))))))
    (if cutters (setq cut-count (1+ cut-count)))
    (foreach
      part
      (rb07:rect-difference box cutters)
      (setq id (1+ id) result (cons (rb07:rectangle id part spec theta origin) result))))
  (setq clean (rb07:join-results (reverse result)))
  (list
    clean
    (reverse checks)
    cut-count
    (list tilted protected-count mixed)
    (- (length result) (length clean))
    fallback))
(defun rb07:same-axis (a b) (equal (rb07:rbtk:angle-key a) (rb07:rbtk:angle-key b)))
(defun
  rb07:search
  (leaf points holes depth relaxed / box hole extra result)
  (setq box (car leaf) hole (rb07:hole-area box holes) extra (- (rb07:box-area box) (nth 2 leaf)))
  (cond
    ((and
        (<= hole 1.0)
        (or
          (<= extra (max 1.0 (* 0.15 (nth 2 leaf))))
          (and (<= extra (* 0.25 (nth 2 leaf))) (rb07:shallow-strip leaf))))
      (list leaf))
    (t
      (if
        (> depth 0)
        (if
          (null (setq result (rb07:descend (rb07:best-cut leaf 1 points holes) points holes depth relaxed)))
          (setq result (rb07:descend (rb07:best-cut leaf 0 points holes) points holes depth relaxed))))
      (cond (result result) ((and relaxed (<= hole 1.0)) (list (append leaf (quote (t)))))))))
(defun
  rb07:shallow-strip
  (leaf / box axis thickness core core-area covered polygon)
  (setq box (car leaf) axis (if (> (rb07:span box 0) (rb07:span box 1)) 1 0) thickness (rb07:span box axis))
  (setq
    core
    (if
      (= axis 0)
      (list (+ (car box) (* 0.2 thickness)) (cadr box) (- (nth 2 box) (* 0.2 thickness)) (nth 3 box))
      (list (car box) (+ (cadr box) (* 0.2 thickness)) (nth 2 box) (- (nth 3 box) (* 0.2 thickness))))
    core-area
    (rb07:box-area core)
    core
    (rb07:corners core)
    covered
    0.0)
  (foreach polygon (cadr leaf) (setq covered (+ covered (rb07:area (rb07:rbt:intersection polygon core)))))
  (>= covered (- core-area (max 1.0 (* 1e-07 core-area)))))
(defun rb07:shift-box (box offset) (mapcar (quote +) box (append offset offset)))
(defun
  rb07:sketch
  (rect
    layer
    range-layer
    color
    face
    style
    /
    theta
    origin
    box
    l
    b
    r
    top
    x
    y
    a
    z
    c
    d
    size
    depth
    width
    label
    layer-data
    readable
    net-length
    length-label
    across
    side
    label-box
    length-box
    offset
    center
    dim-a
    dim-b
    dim-left
    dim-right
    dim-mid
    gap
    label-point
    dim-depth)
  (setq
    theta
    (nth 4 rect)
    origin
    (nth 6 rect)
    box
    (nth 5 rect)
    l
    (car box)
    b
    (cadr box)
    r
    (nth 2 box)
    top
    (nth 3 box)
    x
    (/ (+ l r) 2.0)
    y
    (/ (+ b top) 2.0)
    net-length
    (- r l)
    across
    (- top b)
    center
    (rb07:rbtk:world-point (list x y) origin theta)
    a
    (rb07:rbtk:world-point (list l y) origin theta)
    z
    (rb07:rbtk:world-point (list r y) origin theta)
    depth
    (min 200.0 (* 0.2 across) (* 0.2 net-length))
    width
    (min 50.0 (* 0.14 (min net-length across)))
    readable
    (rb07:rbtk:readable theta)
    side
    (+ readable (/ pi 2.0))
    c
    (rb07:rbtk:world-point (list x b) origin theta)
    d
    (rb07:rbtk:world-point (list x top) origin theta)
    label
    (strcat "附加" face ": %%132" (itoa (car (nth 3 rect))) "@" (rtos (cadr (nth 3 rect)) 2 2))
    length-label
    (rtos net-length 2 0)
    label-box
    (rb07:rb4a:textbox (if (= *rb07-symbol-mode* "TSSD") label (vl-string-subst "OO" "%%132" label)) 1.0 style)
    size
    (min 150.0 (/ (* 0.65 net-length) (- (caadr label-box) (caar label-box))) (* 0.2 across))
    layer-data
    (list
      (rb07:frame (cadr rect) range-layer)
      (list
        (quote (0 . "LWPOLYLINE"))
        (quote (100 . "AcDbEntity"))
        (cons 8 layer)
        (cons 62 color)
        (quote (100 . "AcDbPolyline"))
        (quote (90 . 2))
        (quote (70 . 0))
        (cons 43 width)
        (cons 10 a)
        (cons 10 z))))
  (if
    (>= size 12.0)
    (progn
      (setq
        label-point
        (polar center side (min (* 1.45 size) (* 0.25 across)))
        offset
        (min (* 1.8 size) (* 0.28 across))
        dim-a
        (polar a (+ side pi) offset)
        dim-b
        (polar z (+ side pi) offset)
        dim-mid
        (polar center (+ side pi) offset)
        length-box
        (rb07:rb4a:textbox length-label (* 0.85 size) style)
        gap
        (min
          (* 0.34 net-length)
          (+
            (/
              (+
                (* (abs (cos theta)) (- (caadr length-box) (caar length-box)))
                (* (abs (sin theta)) (- (cadadr length-box) (cadar length-box))))
              2.0)
            (* 0.3 size)))
        dim-depth
        (min depth (* 0.12 net-length))
        dim-left
        (polar dim-mid (+ theta pi) gap)
        dim-right
        (polar dim-mid theta gap))
      (append
        layer-data
        (list
          (rb07:line layer 2 c d)
          (rb07:arrow layer 2 c (- theta (/ pi 2.0)) depth)
          (rb07:arrow layer 2 d (+ theta (/ pi 2.0)) depth)
          (rb07:line layer 3 dim-a dim-left)
          (rb07:line layer 3 dim-right dim-b)
          (rb07:line layer 3 a (polar dim-a (+ side pi) (* 0.3 size)))
          (rb07:line layer 3 z (polar dim-b (+ side pi) (* 0.3 size)))
          (rb07:arrow layer 3 dim-a (+ theta pi) dim-depth)
          (rb07:arrow layer 3 dim-b theta dim-depth)
          (list
            (quote (0 . "CIRCLE"))
            (quote (100 . "AcDbEntity"))
            (cons 8 layer)
            (quote (62 . 2))
            (quote (100 . "AcDbCircle"))
            (cons 10 (append center (quote (0.0))))
            (cons 40 (min (* 0.62 size) (* 0.1 across))))
          (rb07:text layer 7 dim-mid (* 0.85 size) length-label 0.0 style t))
        (rb07:bar-label layer color label-point size label readable style)))
    layer-data))
(defun rb07:span (box axis) (- (nth (+ axis 2) box) (nth axis box)))
(defun
  rb07:split
  (leaf axis cut / a b poly bounds first second p)
  (if (= axis 0) (setq a (list cut 0.0) b (list cut 1.0)) (setq a (list 1.0 cut) b (list 0.0 cut)))
  (foreach
    poly
    (cadr leaf)
    (setq bounds (rb07:rbtk:bounds poly))
    (cond
      ((<= (nth (+ axis 2) bounds) cut) (setq first (cons poly first)))
      ((>= (nth axis bounds) cut) (setq second (cons poly second)))
      (t
        (if (setq p (rb07:rbt:half poly a b 1.0)) (setq first (cons p first)))
        (if (setq p (rb07:rbt:half poly a b -1.0)) (setq second (cons p second))))))
  (if (and (setq first (rb07:leaf first)) (setq second (rb07:leaf second))) (list first second)))
(defun
  rb07:subtract-covers
  (poly hits / pairs)
  (setq pairs (mapcar (quote (lambda (p) (list (nth 2 p) (cadr p)))) hits))
  (rb07:outside-caps (list poly) pairs))
(defun
  rb07:text
  (layer color point height label theta style centered / data)
  (setq
    data
    (list
      (quote (0 . "TEXT"))
      (quote (100 . "AcDbEntity"))
      (cons 8 layer)
      (cons 62 color)
      (quote (100 . "AcDbText"))
      (cons 10 (append point (quote (0.0))))
      (cons 40 height)
      (cons 1 label)
      (cons 7 style)
      (cons 41 (rb07:rb4a:width style))
      (cons 50 theta)))
  (if centered (append data (list (quote (72 . 1)) (cons 11 (append point (quote (0.0)))))) data))
(defun
  rb07:tilted-leaf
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
  (setq area (nth 2 leaf) base (rb07:box-area (car leaf)))
  (if
    (and (car loops) (null (cdr loops)) (<= (length (cadr leaf)) 6) (>= base (* 1.65 area)))
    (progn
      (setq
        shape
        (apply (quote append) (cadr leaf))
        world
        (rb07:world shape family)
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
          (rem (rb07:rbtk:axis-angle (angle (car tail) (cadr tail))) (/ pi 2.0)))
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
              (rb07:rbtk:bounds (rb07:rbtk:local-points world (car trial) (cadr trial)))
              score
              (rb07:box-area bounds))
            (if
              (and
                (<= score (min (* 1.5 area) (* 0.7 base)))
                (or (null best-area) (< score best-area))
                (rb07:clear-extension bounds trial window protected))
              (setq best (list bounds nil area (> score (* 1.15 area)) nil trial) best-area score)))))))
  best)
(defun rb07:touches-area (a b) (> (rb07:area (rb07:rbt:intersection a b)) 0.01))
(defun
  rb07:uncovered
  (source candidates / covers polygon box pieces piece remainder)
  (setq covers (mapcar (quote (lambda (part) (list (car part) (rb07:corners (car part))))) candidates))
  (foreach
    polygon
    source
    (setq box (rb07:rbtk:bounds polygon))
    (if
      (not (vl-some (quote (lambda (cover) (rb07:contains-box (car cover) box))) covers))
      (progn
        (setq pieces (rb07:outside-caps (list polygon) covers))
        (foreach piece pieces (if (> (rb07:area piece) 0.01) (setq remainder (cons piece remainder)))))))
  (reverse remainder))
(defun
  rb07:union-area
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
      (vl-sort bands (quote rb07:rbtk:less))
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
  rb07:unpack
  (/ item values)
  (setq item (car *rb07-record-tail*) *rb07-record-tail* (cdr *rb07-record-tail*))
  (cond
    ((equal item (quote (90 . -1)))
      (while
        (and *rb07-record-tail* (not (equal (car *rb07-record-tail*) (quote (90 . -2)))))
        (setq values (cons (rb07:unpack) values)))
      (if (null *rb07-record-tail*) (exit))
      (setq *rb07-record-tail* (cdr *rb07-record-tail*))
      (reverse values))
    ((member (car item) (quote (1 40 91))) (cdr item))
    (t (exit))))
(defun
  rb07:unplaced-marks
  (window layer / ss i data center out)
  (setq ss (rbwf:ssget "_X" (quote ((0 . "CIRCLE") (8 . "RBCELL-CHECK") (410 . "Model") (-3 ("RBCELL"))))) i 0)
  (repeat
    (if ss (sslength ss) 0)
    (setq data (rbwf:entget (ssname ss i) (quote ("RBCELL"))) i (1+ i) center (cdr (assoc 10 data)))
    (if
      (and
        (equal (cdr (assoc 1000 (cdadr (assoc -3 data)))) "CELL-AUDIT-1")
        (rb07:inside-window (list nil nil (list (car center) (cadr center))) window))
      (setq
        out
        (cons
          (list
            (quote (0 . "CIRCLE"))
            (quote (100 . "AcDbEntity"))
            (cons 8 layer)
            (quote (100 . "AcDbCircle"))
            (assoc 10 data)
            (assoc 40 data))
          out))))
  out)
(defun
  rb07:visit
  (id lo hi node / mid)
  (if
    (= lo hi)
    t
    (progn
      (setq mid (+ lo (fix (/ (- hi lo) 2))))
      (if
        (<= id mid)
        (cons (rb07:visit id lo mid (car node)) (cdr node))
        (cons (car node) (rb07:visit id (1+ mid) hi (cdr node)))))))
(defun
  rb07:visited
  (id lo hi node / mid)
  (if
    node
    (if
      (= lo hi)
      t
      (progn
        (setq mid (+ lo (fix (/ (- hi lo) 2))))
        (if (<= id mid) (rb07:visited id lo mid (car node)) (rb07:visited id (1+ mid) hi (cdr node)))))))
(defun
  rb07:window-in-family
  (box family)
  (rb07:rbtk:local-points
    (mapcar (quote (lambda (pt) (trans pt 1 0))) (rb07:corners box))
    (car family)
    (cadr family)))
(defun
  rb07:world
  (poly family)
  (mapcar (quote (lambda (point) (rb07:rbtk:world-point point (car family) (cadr family)))) poly))
(defun
  c:rbauditclear
  (/ *error* *rb07-rbtk-last-error* entities e erased result)
  (defun
    *error*
    (message)
    (princ (strcat "\n06清除停止：" (if *rb07-rbtk-last-error* *rb07-rbtk-last-error* message)))
    (princ))
  (setq entities (rb07:made))
  (rb07:rbt:need
    (not (vl-some (quote (lambda (en) (rb07:rbtf:locked (cdr (assoc 8 (rbwf:entget en nil)))))) entities))
    "请先解锁07结果图层。")
  (setq
    result
    (vl-catch-all-apply
      (quote (lambda () (foreach e entities (if (entdel e) (setq erased (cons e erased)) (exit)))))
      nil))
  (if (vl-catch-all-error-p result) (progn (foreach e erased (entdel e)) (rb07:rbt:need nil "清除失败，已恢复旧预览。")))
  (princ (strcat "\n已清除07结果 " (itoa (length erased)) " 个图元。"))
  (princ))
(defun
  rb07:trim-end
  (rect
    edge
    peers
    demand
    pending
    /
    theta
    origin
    box
    limit
    direction
    peer
    bound
    position
    setback
    strip
    polygon
    best
    best-setback
    side)
  (setq
    theta
    (nth 4 rect)
    origin
    (nth 6 rect)
    box
    (nth 5 rect)
    direction
    (if (= edge 0) 1.0 -1.0)
    limit
    (min 160.0 (* 0.2 (rb07:span box 0))))
  (foreach
    peer
    peers
    (if
      (and (/= (car rect) (car peer)) (rb07:same-axis theta (nth 4 peer)))
      (progn
        (setq
          bound
          (rb07:local-box (cadr peer) origin theta)
          position
          (nth edge bound)
          setback
          (* direction (- position (nth edge box)))
          side
          (min (abs (- (cadr box) (nth 3 bound))) (abs (- (nth 3 box) (cadr bound)))))
        (if
          (and
            (<= side 0.01)
            (> 0.01 (rb07:overlap box bound 1))
            (> setback 0.01)
            (<= setback limit)
            (>= (rb07:overlap box bound 0) (* 0.5 (rb07:span box 0)))
            (or (null best-setback) (< setback best-setback)))
          (progn
            (setq
              strip
              (if
                (= edge 0)
                (list (car box) (cadr box) position (nth 3 box))
                (list position (cadr box) (nth 2 box) (nth 3 box)))
              polygon
              (rb07:world (rb07:corners strip) (list origin theta)))
            (if
              (and
                (not
                  (vl-some
                    (quote
                      (lambda
                        (item)
                        (and (rb07:same-axis theta (nth 4 item)) (rb07:touches-area polygon (cadr item)))))
                    (rb07:rb2:query (rb07:rbtk:bounds polygon) demand)))
                (not
                  (vl-some
                    (quote (lambda (item) (rb07:touches-area polygon (cadr item))))
                    (rb07:rb2:query (rb07:rbtk:bounds polygon) pending))))
              (setq best position best-setback setback)))))))
  best)
(defun
  rb07:trim
  (rectangles
    requirements
    pending
    /
    neighbors
    demand
    indexed
    i
    rect
    bounds
    reach
    pad
    peers
    start
    end
    out
    count
    area
    updated)
  (setq neighbors (rb07:rbtk:index rectangles) pending (rb07:polygon-index pending) i 0 count 0 area 0.0)
  (foreach rect requirements (setq i (1+ i) indexed (cons (cons i (cdr rect)) indexed)))
  (setq demand (rb07:rbtk:index indexed))
  (foreach
    rect
    rectangles
    (setq
      bounds
      (nth 5 rect)
      pad
      0.02
      reach
      (mapcar (quote +) (nth 2 rect) (list (- pad) (- pad) pad pad))
      peers
      (rb07:rb2:query reach neighbors)
      start
      (rb07:trim-end rect 0 peers demand pending)
      end
      (rb07:trim-end rect 2 peers demand pending))
    (if
      (or start end)
      (progn
        (setq
          updated
          (list (if start start (car bounds)) (cadr bounds) (if end end (nth 2 bounds)) (nth 3 bounds))
          area
          (+ area (- (rb07:box-area bounds) (rb07:box-area updated)))
          count
          (+ count (if start 1 0) (if end 1 0))
          rect
          (rb07:rectangle (car rect) updated (nth 3 rect) (nth 4 rect) (nth 6 rect)))))
    (setq out (cons rect out)))
  (list (reverse out) count area))
(defun
  rb07:calculate
  (handoff
    window
    /
    caps
    selected
    rows
    aligned
    candidates
    result
    grid
    input
    adjusted
    coverage
    protected
    limits
    *rb07-recovery-window*)
  (setq caps (rb07:read-caps window) selected (rb07:plan handoff window caps) rows (car selected))
  (rb07:rbt:need (= (cadr selected) 0) "选框切到了03分区，请完整框住要处理的分区。")
  (setq
    *rb07-recovery-window*
    window
    aligned
    (car (rb07:align rows window caps))
    candidates
    (rb07:candidates aligned (car (rb07:coalesce aligned window caps)))
    protected
    (rb07:protected rows caps)
    result
    (rb07:resolve candidates protected)
    grid
    (rb07:read-grid window (cadr handoff))
    input
    (rb07:audit-input grid rows (mapcar (quote (lambda (p) (list (rb07:rbtk:bounds p) p))) caps))
    adjusted
    (rb07:trim (car result) (car input) (append (cadr input) (cadr result)))
    coverage
    (rb07:missing (car input) (car adjusted) (car result)))
  (if
    (> (nth 2 coverage) 0.01)
    (progn
      (setq adjusted (list (car result) 0 0.0) coverage (rb07:missing (car input) (car result) nil))
      (princ "\n收边复核发现新增缺口，本次采用原范围。")))
  (setq limits (vl-remove-if-not (quote (lambda (item) (eq (nth 5 item) (quote over-limit)))) grid))
  (list
    adjusted
    (append
      (mapcar (quote cadr) (vl-remove-if-not (quote (lambda (item) (eq (nth 5 item) (quote conflict)))) grid))
      (cadr result))
    (car coverage)
    (nth 2 input)
    (cond (rows (cadaar rows)) (grid (nth 4 (car grid))) (t 0.0))
    limits
    input
    grid
    protected))
(defun
  rb07:limit-mark
  (item layer / poly bounds center height)
  (setq
    poly
    (cadr item)
    bounds
    (nth 2 item)
    center
    (mapcar (quote (lambda (a b) (/ (+ a b) 2.0))) (list (car bounds) (cadr bounds)) (cddr bounds))
    height
    (min 150.0 (* 0.14 (min (rb07:span bounds 0) (rb07:span bounds 1)))))
  (list
    (rb07:frame poly layer)
    (rb07:text layer 256 center height (strcat "LIMIT " (rtos (nth 3 item) 2 2)) 0.0 "Standard" t)))
(defun
  rb07:touches-index
  (rect index)
  (vl-some (quote (lambda (item) (rb07:touches-area (cadr rect) (cadr item)))) (rb07:rb2:query (nth 2 rect) index)))
(defun rb07:small (rect) (<= (min (rb07:span (nth 5 rect) 0) (rb07:span (nth 5 rect) 1)) (cadr (nth 3 rect))))
(defun
  rb07:joined
  (small peer / box other)
  (if
    (and
      (/= (car small) (car peer))
      (= (nth 4 small) (nth 4 peer))
      (>= (apply (quote rb07:rbtk:bar-area) (nth 3 peer)) (apply (quote rb07:rbtk:bar-area) (nth 3 small)))
      (<= (rb07:box-area (nth 5 small)) (* 0.15 (rb07:box-area (nth 5 peer)))))
    (progn
      (setq box (nth 5 peer) other (rb07:local-box (cadr small) (nth 6 peer) (nth 4 peer)))
      (if
        (or
          (and
            (equal (cadr box) (cadr other) 1e-07)
            (equal (nth 3 box) (nth 3 other) 1e-07)
            (or (equal (car box) (nth 2 other) 1e-07) (equal (car other) (nth 2 box) 1e-07)))
          (and
            (equal (car box) (car other) 1e-07)
            (equal (nth 2 box) (nth 2 other) 1e-07)
            (or (equal (cadr box) (nth 3 other) 1e-07) (equal (cadr other) (nth 3 box) 1e-07))))
        (rb07:rectangle (car peer) (rb07:rbtk:box-union box other) (nth 3 peer) (nth 4 peer) (nth 6 peer))))))
(defun
  rb07:tidy
  (rectangles
    demand
    pending
    uncertain
    /
    protected
    neighbors
    removed
    active
    used
    updated
    rect
    peer
    proposal
    best
    best-area
    pad
    reach
    out
    merged
    pending-index)
  (setq
    protected
    (rb07:polygon-index (append (mapcar (quote cadr) demand) pending))
    removed
    0
    merged
    0
    pending-index
    (rb07:polygon-index pending))
  (foreach
    rect
    rectangles
    (if
      (or uncertain (rb07:touches-index rect protected))
      (setq active (cons rect active))
      (setq removed (1+ removed))))
  (setq active (reverse active) neighbors (rb07:rbtk:index active) pad (quote (-0.01 -0.01 0.01 0.01)))
  (foreach
    rect
    active
    (if
      (and
        (not uncertain)
        (rb07:small rect)
        (not (member (car rect) used))
        (not (rb07:touches-index rect pending-index)))
      (progn
        (setq reach (mapcar (quote +) (nth 2 rect) pad) best nil best-area nil)
        (foreach
          peer
          (rb07:rb2:query reach neighbors)
          (if
            (and
              (not (member (car peer) used))
              (setq proposal (rb07:joined rect peer))
              (not (rb07:touches-index proposal pending-index))
              (or (null best-area) (< (apply (quote rb07:rbtk:bar-area) (nth 3 peer)) best-area)))
            (setq best proposal best-area (apply (quote rb07:rbtk:bar-area) (nth 3 peer)))))
        (if
          best
          (setq used (cons (car best) (cons (car rect) used)) updated (cons best updated) merged (1+ merged))))))
  (foreach rect active (if (not (member (car rect) used)) (setq out (cons rect out))))
  (list (append (reverse out) (reverse updated)) removed merged))
(defun
  rb07:near-join
  (a b / box other axis edge join)
  (if
    (and (< (car a) (car b)) (equal (nth 3 a) (nth 3 b)) (= (nth 4 a) (nth 4 b)))
    (progn
      (setq box (nth 5 a) other (rb07:local-box (cadr b) (nth 6 a) (nth 4 a)))
      (foreach
        axis
        (quote (1 0))
        (setq edge (- 1 axis))
        (if
          (and
            (null join)
            (or
              (equal (nth axis box) (nth (+ axis 2) other) 1e-07)
              (equal (nth axis other) (nth (+ axis 2) box) 1e-07))
            (> (rb07:overlap box other edge) 0.01)
            (equal (nth edge box) (nth edge other) 2.0)
            (equal (nth (+ edge 2) box) (nth (+ edge 2) other) 2.0))
          (setq join (rb07:rectangle (car a) (rb07:rbtk:box-union box other) (nth 3 a) (nth 4 a) (nth 6 a)))))
      join)))
(defun
  rb07:join-same-spec
  (rectangles protected window boundaries / exact index obstacles used updated rect reach peer proposal out)
  (setq
    exact
    (rb07:join-results rectangles)
    index
    (rb07:rbtk:index exact)
    obstacles
    (rb07:polygon-index protected))
  (foreach
    rect
    exact
    (if
      (not (member (car rect) used))
      (progn
        (setq reach (mapcar (quote +) (nth 2 rect) (quote (-0.01 -0.01 0.01 0.01))))
        (if
          (setq
            peer
            (vl-some
              (quote
                (lambda
                  (p)
                  (if
                    (and
                      (not (member (car p) used))
                      (setq proposal (rb07:near-join rect p))
                      (not (rb07:touches-index proposal obstacles))
                      (rb07:clear-extension
                        (nth 5 proposal)
                        (list (nth 6 proposal) (nth 4 proposal))
                        window
                        boundaries)
                      (not
                        (vl-some
                          (quote
                            (lambda
                              (q)
                              (and
                                (/= (car q) (car rect))
                                (/= (car q) (car p))
                                (rb07:touches-area (cadr q) (cadr proposal)))))
                          (rb07:rb2:query (nth 2 proposal) index)))
                      (not (vl-some (quote (lambda (q) (rb07:touches-area (cadr q) (cadr proposal)))) updated)))
                    p)))
              (rb07:rb2:query reach index)))
          (setq used (cons (car rect) (cons (car peer) used)) updated (cons proposal updated))))))
  (foreach rect exact (if (not (member (car rect) used)) (setq out (cons rect out))))
  (rb07:join-results (append (reverse out) (reverse updated))))
(defun
  rb07:review
  (handoff window / plan base input demand unresolved uncertain protected tidy joined same-count audit rect small)
  (setq
    plan
    (rb07:calculate handoff window)
    base
    (caar plan)
    input
    (nth 6 plan)
    demand
    (car input)
    unresolved
    (rb07:unplaced-marks window "")
    uncertain
    (or unresolved (null (nth 7 plan)))
    protected
    (append (cadr input) (cadr plan))
    tidy
    (rb07:tidy base demand protected uncertain)
    joined
    (if uncertain (car tidy) (rb07:join-same-spec (car tidy) protected window (nth 8 plan)))
    same-count
    (- (length (car tidy)) (length joined))
    tidy
    (cons joined (cdr tidy))
    audit
    (rb07:missing demand (car tidy) base)
    small
    nil)
  (if
    (> (nth 2 audit) 0.01)
    (progn
      (setq tidy (list base 0 0) same-count 0 audit (rb07:missing demand base nil))
      (princ "\n复查发现新增覆盖缺口，保留06排布。")))
  (foreach rect (car tidy) (if (rb07:small rect) (setq small (cons (cadr rect) small))))
  (princ
    (strcat
      "\n07逐格检查 "
      (itoa (length demand))
      " 片需求，取消无需求框 "
      (itoa (cadr tidy))
      " 块，窄框归并 "
      (itoa (nth 2 tidy))
      " 块，同规格合并减少 "
      (itoa same-count)
      " 块，保留窄框 "
      (itoa (length small))
      " 块。"))
  (if unresolved (princ "\n选区有未落格数字，本次保留06排布，橙圈标出。"))
  (list
    (cons (car tidy) (cdar plan))
    (cadr plan)
    (car audit)
    (nth 3 plan)
    (nth 4 plan)
    (nth 5 plan)
    small
    (nth 8 plan)))
(defun
  rb07:output-range
  (item layer settings / frame theta)
  (setq frame (rb07:frame (cadr item) layer) theta (nth 4 item))
  (append
    frame
    (list
      (list
        -3
        (list
          "RB07"
          (quote (1000 . "STEP07-1"))
          (quote (1000 . "RECT-1"))
          (cons 1070 (car (nth 3 item)))
          (cons 1040 (cadr (nth 3 item)))
          (list 1013 (cos theta) (sin theta) 0.0)
          (cons 1000 (rb07:rb2:g (quote text-layer) settings)))))))
(defun
  rb07:output-rect
  (item layer range-layer color face style settings / sketch)
  (setq sketch (rb07:sketch item layer range-layer color face style))
  (cons (rb07:output-range item range-layer settings) (cdr sketch)))
(defun
  rbwf07:entry
  (/
    *error*
    *rb07-rbtk-last-error*
    *rb07-symbol-mode*
    handoff
    a
    b
    window
    plan
    trimmed
    axis
    face
    color
    layer
    range-layer
    check-layer
    gap-layer
    limit-layer
    narrow-layer
    protection-layer
    box
    item
    data
    style
    geometry)
  (defun *error* (msg) (princ (strcat "\n07停止：" (if *rb07-rbtk-last-error* *rb07-rbtk-last-error* msg))) (princ))
  (rb07:rbt:need (> (getvar "CVPORT") 1) "请在模型空间使用。")
  (setq handoff (rb07:handoff-read))
  (if (null handoff) (setq handoff (rb07:handoff-memory *rbmerge-handoff*)))
  (rb07:rbt:need handoff "本图没有可读取的03数据，请先运行新版RBMERGE。")
  (setq a (rbwf:getpoint "\n框选本张计算图的完整范围，第一个角点："))
  (rb07:rbt:need a "已取消。")
  (setq b (rbwf:getcorner a "\n对角点："))
  (rb07:rbt:need b "已取消。")
  (setq window (rb07:rbtk:bounds (list a b)))
  (rb07:rbt:need (> (rb07:box-area window) 0.0) "请框出有面积的范围。")
  (princ "\n正在按原网格复查06范围、方向和规格。")
  (setq
    plan
    (rb07:review handoff window)
    trimmed
    (car plan)
    axis
    (if (>= (abs (cos (nth 4 plan))) (abs (sin (nth 4 plan)))) "X" "Y"))
  (initget "X Y")
  (if (setq a (rbwf:getkword (strcat "\n本次计算书筋向 [X红/Y绿] <" axis ">："))) (setq axis a))
  (initget "B T")
  (setq face (rbwf:getkword "\n标注板面 [B底/T顶] <B>："))
  (if (null face) (setq face "B"))
  (setq
    color
    (if (= axis "X") 1 3)
    layer
    (strcat "RB07-" axis "-" face)
    range-layer
    (strcat layer "-RANGE")
    check-layer
    (strcat layer "-CHECK")
    gap-layer
    (strcat layer "-GAP")
    limit-layer
    (strcat layer "-LIMIT")
    narrow-layer
    (strcat layer "-NARROW")
    protection-layer
    (strcat layer "-PROTECT")
    box
    (rb07:rbtk:bounds (mapcar (quote (lambda (pt) (trans pt 1 0))) (rb07:corners window))))
  (foreach
    item
    (rb07:made)
    (setq data (rbwf:entget item nil))
    (if
      (and
        (member (cdr (assoc 8 data)) (list range-layer check-layer gap-layer limit-layer))
        (= (cdr (assoc 0 data)) "LWPOLYLINE"))
      (rb07:rbt:need
        (not
          (rb07:rbt:bounds-overlap
            box
            (rb07:rbtk:bounds (mapcar (quote cdr) (vl-remove-if-not (quote (lambda (v) (= (car v) 10))) data)))))
        "选区已有同筋向同板面的07结果，请先用RBAUDITCLEAR清除。")))
  (rb07:rbt:need
    (and
      (rb07:rbtio:ensure-layer layer color)
      (rb07:rbtio:ensure-layer range-layer color)
      (rb07:rbtio:ensure-layer check-layer 30)
      (rb07:rbtio:ensure-layer gap-layer 30)
      (rb07:rbtio:ensure-layer limit-layer 6)
      (rb07:rbtio:ensure-layer narrow-layer 4)
      (rb07:rbtio:ensure-layer protection-layer 30))
    "无法建立07图层。")
  (if (car trimmed) (setq style (rb07:font nil)))
  (foreach
    item
    (car trimmed)
    (setq geometry (append (rb07:output-rect item layer range-layer color face style (cadr handoff)) geometry)))
  (foreach item (cadr plan) (setq geometry (cons (rb07:frame item check-layer) geometry)))
  (foreach item (caddr plan) (setq geometry (cons (rb07:frame item gap-layer) geometry)))
  (setq geometry (append (rb07:unplaced-marks window check-layer) geometry))
  (foreach item (nth 5 plan) (setq geometry (append (rb07:limit-mark item limit-layer) geometry)))
  (foreach item (nth 6 plan) (setq geometry (cons (rb07:frame item narrow-layer) geometry)))
  \n
  (rb07:rbt:need geometry "选区没有可绘制的钢筋或待核标记。")
  (foreach
    item
    (rb07:rb2:query box (nth 7 plan))
    (setq geometry (cons (append (rb07:frame (cadr item) protection-layer) (quote ((60 . 1)))) geometry)))
  (rb07:draw geometry)
  (princ
    (strcat
      "\n06收回 "
      (itoa (cadr trimmed))
      " 个末端，减少多包 "
      (rtos (/ (nth 2 trimmed) 1000000.0) 2 4)
      " m2。复查后覆盖缺口 "
      (itoa (length (caddr plan)))
      " 片，紫色超限 "
      (itoa (length (nth 5 plan)))
      " 格。"))
  (if (> (nth 3 plan) 0) (princ (strcat "\n" (itoa (nth 3 plan)) " 片缺少逐格数据，按03分区需求保护。")))
  (princ "\nRBAUDITCLEAR清除07结果。"))
(princ "\n已加载07整图复查。命令 RBAUDIT。")
(princ)
(defun c:rbaudit () (rbwf:run "07" 'rbwf07:entry))
(princ "\n第07步已加载，共用本组条件，已修复中文条件保存。RBVIEW查看，RBSTEPSET重设阈值。")
(princ)