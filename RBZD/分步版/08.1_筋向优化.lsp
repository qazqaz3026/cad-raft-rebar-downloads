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
  rb081:area
  (poly / origin)
  (if
    poly
    (progn
      (setq origin (car poly))
      (abs (rb081:rbtk:area (mapcar (quote (lambda (pt) (mapcar (quote -) pt origin))) poly))))
    0.0))
(defun
  rb081:arrow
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
  rb081:bar-label
  (layer color anchor height label theta style / record out item)
  (setq record (list "text" layer color anchor height label theta 0))
  (if
    (= *rb081-symbol-mode* "TSSD")
    (list (rb081:text layer color anchor height label theta style t))
    (progn
      (foreach
        item
        (rb081:rb4a:label record style)
        (setq
          out
          (cons
            (cond
              ((= (car item) "text") (rb081:text layer color (nth 3 item) height (nth 5 item) theta style nil))
              ((= (car item) "line") (rb081:line layer color (car (nth 3 item)) (cadr (nth 3 item))))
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
(defun rb081:box-area (box) (* (rb081:span box 0) (rb081:span box 1)))
(defun rb081:capacity (rect) (apply (quote rb081:rbtk:bar-area) (nth 3 rect)))
(defun
  rb081:clear-extension
  (box family window protected / world bounds)
  (setq world (rb081:world (rb081:corners box) family) bounds (rb081:rbtk:bounds world))
  (and
    (vl-every (quote (lambda (point) (rb081:inside-window (list nil nil point) window))) world)
    (not
      (vl-some
        (quote (lambda (hit) (> (rb081:area (rb081:rbt:intersection (cadr hit) world)) 1.0)))
        (rb081:rb2:query bounds protected)))))
(defun
  rb081:corners
  (box)
  (list
    (list (car box) (cadr box))
    (list (nth 2 box) (cadr box))
    (list (nth 2 box) (nth 3 box))
    (list (car box) (nth 3 box))))
(defun
  rb081:draw
  (geometry / data made attempt)
  (rb081:rbt:need (or (rbwf:tblsearch "APPID" "RB081") (regapp "RB081")) "无法注册08.1标记。")
  (setq
    attempt
    (vl-catch-all-apply
      (quote
        (lambda
          ()
          (foreach
            data
            geometry
            (rb081:rbt:need
              (rbwf:entmake
                (if
                  (assoc -3 data)
                  data
                  (if (assoc -3 data) data (append data (quote ((-3 ("RB081" (1000 . "STEP081-1")))))))))
              "无法写入08结果。")
            (setq made (cons (entlast) made)))))
      nil))
  (if
    (vl-catch-all-error-p attempt)
    (progn (foreach data made (entdel data)) (rb081:rbt:need nil "08结果写入失败，已撤回本次图元。"))))
(defun
  rb081:font
  (requested / small big font style)
  (setq small (findfile "tssdeng.shx") big (findfile "tssdchn.shx"))
  (if (null big) (setq big (findfile "gbcbig.shx")))
  (if
    (and small big)
    (progn
      (setq *rb081-symbol-mode* "TSSD")
      (rb081:rb4a:style
        "RB081-REBAR-TSSD"
        (strcat (vl-filename-base small) (vl-filename-extension small))
        (strcat (vl-filename-base big) (vl-filename-extension big))
        0.7))
    (progn
      (setq font (findfile (strcat (getenv "WINDIR") "/Fonts/simfang.ttf")))
      (if (null font) (setq font (findfile (strcat (getenv "WINDIR") "/Fonts/simsun.ttc"))))
      (rb081:rbt:need font "未找到可显示中文的系统字体，未生成；请检查Windows仿宋或宋体。")
      (setq *rb081-symbol-mode* "GEOMETRY")
      (princ "\n工程钢筋字体不齐：已采用系统中文字体，三级钢符号使用原生图形备用画法。")
      (rb081:rb4a:style "RB081-REBAR-CN" font "" 0.7))))
(defun
  rb081:frame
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
  rb081:index-layout
  (layout / i)
  (setq i 0)
  (mapcar (quote (lambda (rect) (cons (setq i (1+ i)) (cdr rect)))) layout))
(defun rb081:inside-window (number box) (rb081:rbz:within (trans (append (nth 2 number) (quote (0.0))) 0 1) box))
(defun
  rb081:line
  (layer color a b)
  (list
    (quote (0 . "LINE"))
    (quote (100 . "AcDbEntity"))
    (cons 8 layer)
    (cons 62 color)
    (quote (100 . "AcDbLine"))
    (cons 10 (append a (quote (0.0))))
    (cons 11 (append b (quote (0.0))))))
(defun rb081:local-box (poly origin theta) (rb081:rbtk:bounds (rb081:rbtk:local-points poly origin theta)))
(defun
  rb081:made
  (/ ss i data entities)
  (setq ss (rbwf:ssget "_X" (quote ((8 . "RB081-*") (410 . "Model") (-3 ("RB081"))))) i 0)
  (repeat
    (if ss (sslength ss) 0)
    (setq data (ssname ss i) i (1+ i))
    (if
      (equal (cdr (assoc 1000 (cdadr (assoc -3 (rbwf:entget data (quote ("RB081"))))))) "STEP081-1")
      (setq entities (cons data entities))))
  entities)
(defun
  rb081:missing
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
  (setq cover (rb081:rbtk:index rectangles) prior (rb081:rbtk:index baseline) new-area 0.0 old-area 0.0)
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
              (rb081:same-axis theta (nth 4 p))
              (>= (+ 1e-07 (apply (quote rb081:rbtk:bar-area) (nth 3 p))) demand))))
        (rb081:rb2:query (nth 2 item) cover)))
    (setq insufficient (rb081:subtract-covers (cadr item) hit))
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
                  (rb081:same-axis theta (nth 4 p))
                  (>= (+ 1e-07 (apply (quote rb081:rbtk:bar-area) (nth 3 p))) demand))))
            (rb081:rb2:query (nth 2 item) prior)))
        (foreach
          poly
          insufficient
          (if
            (> (rb081:area poly) 0.01)
            (progn
              (setq
                extra
                (max
                  0.0
                  (min
                    (rb081:area poly)
                    (-
                      (rb081:area poly)
                      (apply (quote +) (mapcar (quote rb081:area) (rb081:subtract-covers poly previous))))))
                new-area
                (+ new-area extra)
                old-area
                (+ old-area (- (rb081:area poly) extra))
                misses
                (cons poly misses))))))))
  (list (reverse misses) old-area new-area))
(defun
  rb081:neighbors
  (rect index)
  (rb081:rb2:query (mapcar (quote +) (nth 2 rect) (quote (-0.01 -0.01 0.01 0.01))) index))
(defun
  rb081:output-range
  (item layer settings / frame theta)
  (setq frame (rb081:frame (cadr item) layer) theta (nth 4 item))
  (append
    frame
    (list
      (list
        -3
        (list
          "RB081"
          (quote (1000 . "STEP081-1"))
          (quote (1000 . "RECT-1"))
          (cons 1070 (car (nth 3 item)))
          (cons 1040 (cadr (nth 3 item)))
          (list 1013 (cos theta) (sin theta) 0.0)
          (cons 1000 (rb081:rb2:g (quote text-layer) settings)))))))
(defun
  rb081:output-rect
  (item layer range-layer color face style settings / sketch)
  (setq sketch (rb081:sketch item layer range-layer color face style))
  (cons (rb081:output-range item range-layer settings) (cdr sketch)))
(defun
  rb081:outside-caps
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
              (rb081:rbt:bounds-overlap (rb081:rbtk:bounds piece) (car cap))
              (> (rb081:area (rb081:rbt:intersection piece (cadr cap))) 0.01))
            (rb081:rbt:subtract piece (cadr cap))
            (list piece))
          parts)))
    (setq pieces (reverse parts)))
  pieces)
(defun rb081:poly (data) (mapcar (quote cdr) (vl-remove-if-not (quote (lambda (pair) (= (car pair) 10))) data)))
(defun
  rb081:polygon-index
  (polygons / id polygon entries)
  (setq id 0)
  (foreach polygon polygons (setq id (1+ id) entries (cons (list id polygon (rb081:rbtk:bounds polygon)) entries)))
  (rb081:rbtk:index entries))
(defun rb081:rb2:g (k p) (cdr (assoc k p)))
(defun
  rb081:rb2:query
  (box tree / out cell)
  (if
    (and tree (rb081:rbt:bounds-overlap box (car tree)))
    (if
      (cadr tree)
      (progn
        (foreach cell (cadr tree) (if (rb081:rbt:bounds-overlap box (nth 2 cell)) (setq out (cons cell out))))
        out)
      (append (rb081:rb2:query box (nth 2 tree)) (rb081:rb2:query box (nth 3 tree))))))
(defun
  rb081:rb4a:label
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
        (rb081:rb4a:textbox prefix h style)
        rightbox
        (rb081:rb4a:textbox suffix h style)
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
        (rb081:rbtk:world-point (list (+ lw gap (/ glyph 2.0)) (* h 0.47)) start ang))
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
                      (rb081:rbtk:world-point
                        q
                        (rb081:rbtk:world-point (list (+ lw gap (/ glyph 2.0)) 0.0) start ang)
                        ang)))
                  v))))))
      (setq point (polar start ang (- (+ lw (* 2.0 gap) glyph) (caar rightbox))))
      (append result (list (list "text" layer color point h suffix ang 0))))))
(defun
  rb081:rb4a:style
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
    (rb081:rbt:need (< n 100) "标注字体样式名称冲突过多，未生成。"))
  (if
    (null d)
    (rb081:rbt:need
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
  rb081:rb4a:textbox
  (s height style / box)
  (setq
    box
    (textbox
      (list
        (quote (0 . "TEXT"))
        (cons 1 s)
        (cons 7 style)
        (cons 40 height)
        (cons 41 (rb081:rb4a:width style))
        (quote (50 . 0.0))
        (quote (72 . 0))
        (quote (73 . 0)))))
  (rb081:rbt:need box "无法测量附加筋标注，未生成。")
  box)
(defun
  rb081:rb4a:width
  (style / d)
  (setq d (rbwf:tblsearch "STYLE" style))
  (if (assoc 41 d) (cdr (assoc 41 d)) 0.7))
(defun
  rb081:rbt:bounds-overlap
  (a b)
  (and (< (car a) (nth 2 b)) (< (car b) (nth 2 a)) (< (cadr a) (nth 3 b)) (< (cadr b) (nth 3 a))))
(defun
  rb081:rbt:clean-poly
  (ps / result p)
  (foreach p ps (if (or (null result) (> (distance p (car result)) 1e-05)) (setq result (cons p result))))
  (setq result (reverse result))
  (if
    (and (> (length result) 1) (< (distance (car result) (last result)) 1e-05))
    (setq result (reverse (cdr (reverse result)))))
  (if (and (>= (length result) 3) (> (abs (rb081:rbtk:area result)) 0.0001)) result))
(defun
  rb081:rbt:half
  (ps a b sign / out prev dp dc curr ratio hit)
  (if
    ps
    (progn
      (setq prev (last ps) dp (* sign (rb081:rbtk:cross a b prev)))
      (foreach
        curr
        ps
        (setq dc (* sign (rb081:rbtk:cross a b curr)))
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
      (rb081:rbt:clean-poly (reverse out)))))
(defun
  rb081:rbt:intersection
  (subject clip / tail remaining)
  (if (< (rb081:rbtk:area clip) 0.0) (setq clip (reverse clip)))
  (setq remaining subject tail (append clip (list (car clip))))
  (while
    (and remaining (cdr tail))
    (setq remaining (rb081:rbt:half remaining (car tail) (cadr tail) 1.0) tail (cdr tail)))
  remaining)
(defun rb081:rbt:need (test message) (if (not test) (rb081:rbtk:fail message)))
(defun
  rb081:rbt:subtract
  (subject cutter / remaining out outside tail)
  (if (< (rb081:rbtk:area cutter) 0.0) (setq cutter (reverse cutter)))
  (setq remaining subject tail (append cutter (list (car cutter))))
  (while
    (and remaining (cdr tail))
    (setq outside (rb081:rbt:half remaining (car tail) (cadr tail) -1.0))
    (if outside (setq out (cons outside out)))
    (setq remaining (rb081:rbt:half remaining (car tail) (cadr tail) 1.0) tail (cdr tail)))
  (reverse out))
(defun
  rb081:rbtf:locked
  (layer / data)
  (setq data (rbwf:tblsearch "LAYER" layer))
  (or (null data) (/= 0 (logand 4 (cdr (assoc 70 data))))))
(defun
  rb081:rbtio:ensure-layer
  (name color)
  (if
    (rbwf:tblsearch "LAYER" name)
    (not (rb081:rbtf:locked name))
    (rbwf:entmake
      (list
        (quote (0 . "LAYER"))
        (quote (100 . "AcDbSymbolTableRecord"))
        (quote (100 . "AcDbLayerTableRecord"))
        (cons 2 name)
        (quote (70 . 0))
        (cons 62 color)
        (quote (6 . "Continuous"))))))
(defun rb081:rbtk:angle-key (angle) (rb081:rbtk:round-even (/ (rb081:rbtk:axis-angle angle) 1e-06)))
(defun
  rb081:rbtk:area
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
  rb081:rbtk:axis-angle
  (angle)
  (setq angle (rem angle pi))
  (if (< angle 0.0) (setq angle (+ angle pi)))
  (if (< (min angle (- pi angle)) 1e-10) 0.0 angle))
(defun rb081:rbtk:bar-area (diameter spacing) (/ (* (/ (* pi (* diameter diameter)) 4.0) 1000.0) spacing))
(defun
  rb081:rbtk:bounds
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
  rb081:rbtk:box-union
  (a b)
  (if a (list (min (car a) (car b)) (min (cadr a) (cadr b)) (max (nth 2 a) (nth 2 b)) (max (nth 3 a) (nth 3 b))) b))
(defun
  rb081:rbtk:cross
  (a b c)
  (- (* (- (car b) (car a)) (- (cadr c) (cadr b))) (* (- (cadr b) (cadr a)) (- (car c) (car b)))))
(defun rb081:rbtk:drop (n items) (repeat n (setq items (cdr items))) items)
(defun rb081:rbtk:fail (message) (setq *rbwf-last-error* message) (setq *rb081-rbtk-last-error* message) (exit))
(defun
  rb081:rbtk:index
  (cells / box cell axis ordered half left right)
  (foreach cell cells (setq box (rb081:rbtk:box-union box (nth 2 cell))))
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
        (rb081:rbtk:index (rb081:rbtk:take half ordered))
        right
        (rb081:rbtk:index (rb081:rbtk:drop half ordered)))
      (list box nil left right))))
(defun
  rb081:rbtk:less
  (a b)
  (cond
    ((equal a b) nil)
    ((and (listp a) (listp b))
      (while (and a b (equal (car a) (car b))) (setq a (cdr a) b (cdr b)))
      (cond ((null a) (not (null b))) ((null b) nil) (t (rb081:rbtk:less (car a) (car b)))))
    (t (< a b))))
(defun
  rb081:rbtk:local-points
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
  rb081:rbtk:readable
  (angle)
  (setq angle (rem angle (* 2.0 pi)))
  (if (< angle 0) (setq angle (+ angle (* 2.0 pi))))
  (if (and (> angle (/ pi 2.0)) (<= angle (* pi 1.5))) (rem (+ angle pi) (* 2.0 pi)) angle))
(defun
  rb081:rbtk:round-even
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
(defun rb081:rbtk:sorted (items) (vl-sort items (quote rb081:rbtk:less)))
(defun
  rb081:rbtk:take
  (n items / out)
  (repeat n (setq out (cons (car items) out) items (cdr items)))
  (reverse out))
(defun
  rb081:rbtk:world-point
  (p origin angle)
  (list
    (+ (car origin) (* (cos angle) (car p)) (- (* (sin angle) (cadr p))))
    (+ (cadr origin) (* (sin angle) (car p)) (* (cos angle) (cadr p)))))
(defun
  rb081:rbtk:xy
  (data / normal)
  (setq normal (cdr (assoc 210 data)))
  (or (null normal) (equal normal (quote (0.0 0.0 1.0)) 1e-09)))
(defun
  rb081:rbz:within
  (point box)
  (and box (<= (car box) (car point) (nth 2 box)) (<= (cadr box) (cadr point) (nth 3 box))))
(defun
  rb081:read-grid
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
        (setq values (rb081:record data))
        (equal (nth 2 values) (rb081:rb2:g (quote spacing) settings) 1e-08)
        (equal (strcase (nth 4 values)) (strcase (rb081:rb2:g (quote text-layer) settings)))
        (rb081:rbtk:xy data)
        (or (null (assoc 38 data)) (equal (cdr (assoc 38 data)) 0.0 1e-07))
        (= 1 (logand 1 (cdr (assoc 70 data))))
        (not (vl-some (quote (lambda (p) (and (= (car p) 42) (/= (cdr p) 0.0)))) data))
        (setq poly (mapcar (quote cdr) (vl-remove-if-not (quote (lambda (p) (= (car p) 10))) data)))
        (>= (length poly) 3)
        (vl-every (quote (lambda (p) (rb081:inside-window (list nil nil p) window))) poly))
      (setq
        bounds
        (rb081:rbtk:bounds poly)
        key
        (list
          (rb081:rbtk:sorted poly)
          (rb081:rbtk:angle-key (nth 3 values))
          (nth 1 values)
          (vl-symbol-name (car values)))
        rows
        (cons (list key poly bounds (nth 1 values) (nth 3 values) (car values)) rows))))
  (foreach
    entry
    (vl-sort rows (quote (lambda (a b) (rb081:rbtk:less (car a) (car b)))))
    (if (not (equal (car entry) previous)) (setq previous (car entry) unique (cons entry unique))))
  (reverse unique))
(defun
  rb081:read-layout
  (window
    stage
    /
    ss
    i
    data
    layer
    polygon
    type
    prefix
    tag
    settings
    source
    base
    notes
    barriers
    protections
    uncertain
    frame
    view
    pattern
    suffix)
  (setq
    view
    (rb081:world-window window)
    suffix
    (substr stage 3)
    pattern
    (strcat stage "-?-?-")
    ss
    (rbwf:ssget
      "_X"
      (list
        (cons 8 (strcat pattern "RANGE," pattern "CHECK," pattern "GAP," pattern "LIMIT," pattern "PROTECT"))
        (quote (410 . "Model"))
        (list -3 (list stage))))
    i
    0)
  (repeat
    (if ss (sslength ss) 0)
    (setq
      data
      (rbwf:entget (ssname ss i) (list stage))
      i
      (1+ i)
      layer
      (cdr (assoc 8 data))
      type
      (cdr (assoc 0 data)))
    (if
      (and
        (= type "LWPOLYLINE")
        (wcmatch layer (strcat pattern "RANGE"))
        (setq polygon (rb081:poly data))
        (rb081:touches-area polygon view))
      (progn
        (rb081:rbt:need
          (vl-every (quote (lambda (p) (rb081:inside-window (list nil nil p) window))) polygon)
          (strcat "选框切到" suffix "矩形，请完整框住要整理的范围。"))
        (rb081:rbt:need
          (setq source (rb081:source-rect data polygon stage))
          (strcat "框内有旧版" suffix "范围框，请用新版" suffix "重新生成一次。"))
        (setq
          tag
          (substr layer 1 (- (strlen layer) 6))
          settings
          (list (cons (quote text-layer) (cadr source)) (cons (quote spacing) (cadr (nth 3 (car source))))))
        (rb081:rbt:need
          (or (null prefix) (and (= prefix tag) (equal settings frame)))
          (strcat "框内有多组" suffix "结果，请按同一筋向、板面和参数分别框选。"))
        (setq prefix tag frame settings base (cons (car source) base)))))
  (rb081:rbt:need base (strcat "框内没有识别到" suffix "范围框，请框选新版" suffix "结果。"))
  (setq i 0)
  (repeat
    (sslength ss)
    (setq
      data
      (rbwf:entget (ssname ss i) (list stage))
      i
      (1+ i)
      layer
      (cdr (assoc 8 data))
      type
      (cdr (assoc 0 data)))
    (if
      (wcmatch layer (strcat prefix "-CHECK," prefix "-GAP," prefix "-LIMIT," prefix "-PROTECT"))
      (cond
        ((and (= type "LWPOLYLINE") (setq polygon (rb081:poly data)) (rb081:touches-area polygon view))
          (setq barriers (cons polygon barriers))
          (if
            (= layer (strcat prefix "-PROTECT"))
            (setq protections (cons polygon protections))
            (setq notes (cons data notes))))
        ((and
            (member type (quote ("TEXT" "CIRCLE")))
            (rb081:inside-window (list nil nil (list (cadr (assoc 10 data)) (caddr (assoc 10 data)))) window))
          (if (= type "CIRCLE") (setq uncertain t))
          (setq notes (cons data notes))))))
  (list base prefix frame notes barriers uncertain protections))
(defun
  rb081:record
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
          (rb081:rbtk:axis-angle (atan (cadr axis) (car axis)))
          layer)))))
(defun
  rb081:rectangle
  (id box spec theta origin / poly)
  (setq poly (rb081:world (rb081:corners box) (list origin theta)))
  (list id poly (rb081:rbtk:bounds poly) spec theta box origin))
(defun rb081:same-axis (a b) (equal (rb081:rbtk:angle-key a) (rb081:rbtk:angle-key b)))
(defun rb081:same-frame (a b) (equal (nth 4 a) (nth 4 b) 1e-09))
(defun
  rb081:sketch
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
    (rb081:rbtk:world-point (list x y) origin theta)
    a
    (rb081:rbtk:world-point (list l y) origin theta)
    z
    (rb081:rbtk:world-point (list r y) origin theta)
    depth
    (min 200.0 (* 0.2 across) (* 0.2 net-length))
    width
    (min 50.0 (* 0.14 (min net-length across)))
    readable
    (rb081:rbtk:readable theta)
    side
    (+ readable (/ pi 2.0))
    c
    (rb081:rbtk:world-point (list x b) origin theta)
    d
    (rb081:rbtk:world-point (list x top) origin theta)
    label
    (strcat "附加" face ": %%132" (itoa (car (nth 3 rect))) "@" (rtos (cadr (nth 3 rect)) 2 2))
    length-label
    (rtos net-length 2 0)
    label-box
    (rb081:rb4a:textbox (if (= *rb081-symbol-mode* "TSSD") label (vl-string-subst "OO" "%%132" label)) 1.0 style)
    size
    (min 150.0 (/ (* 0.65 net-length) (- (caadr label-box) (caar label-box))) (* 0.2 across))
    layer-data
    (list
      (rb081:frame (cadr rect) range-layer)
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
        (rb081:rb4a:textbox length-label (* 0.85 size) style)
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
          (rb081:line layer 2 c d)
          (rb081:arrow layer 2 c (- theta (/ pi 2.0)) depth)
          (rb081:arrow layer 2 d (+ theta (/ pi 2.0)) depth)
          (rb081:line layer 3 dim-a dim-left)
          (rb081:line layer 3 dim-right dim-b)
          (rb081:line layer 3 a (polar dim-a (+ side pi) (* 0.3 size)))
          (rb081:line layer 3 z (polar dim-b (+ side pi) (* 0.3 size)))
          (rb081:arrow layer 3 dim-a (+ theta pi) dim-depth)
          (rb081:arrow layer 3 dim-b theta dim-depth)
          (list
            (quote (0 . "CIRCLE"))
            (quote (100 . "AcDbEntity"))
            (cons 8 layer)
            (quote (62 . 2))
            (quote (100 . "AcDbCircle"))
            (cons 10 (append center (quote (0.0))))
            (cons 40 (min (* 0.62 size) (* 0.1 across))))
          (rb081:text layer 7 dim-mid (* 0.85 size) length-label 0.0 style t))
        (rb081:bar-label layer color label-point size label readable style)))
    layer-data))
(defun
  rb081:source-rect
  (data polygon stage / info axis theta bounds)
  (setq info (cdadr (assoc -3 data)))
  (if
    (and
      (= (length polygon) 4)
      (equal (car info) (cons 1000 (strcat "STEP" (substr stage 3) "-1")))
      (equal (cadr info) (quote (1000 . "RECT-1")))
      (equal (mapcar (quote car) (cddr info)) (quote (1070 1040 1013 1000))))
    (progn
      (setq
        axis
        (cdr (nth 4 info))
        theta
        (rb081:rbtk:axis-angle (atan (cadr axis) (car axis)))
        bounds
        (rb081:local-box polygon (car polygon) theta))
      (if
        (equal (rb081:area polygon) (rb081:box-area bounds) (max 0.01 (* 1e-08 (rb081:area polygon))))
        (list
          (rb081:rectangle 0 bounds (list (cdr (nth 2 info)) (cdr (nth 3 info))) theta (car polygon))
          (cdr (nth 5 info)))))))
(defun rb081:span (box axis) (- (nth (+ axis 2) box) (nth axis box)))
(defun
  rb081:subtract-covers
  (poly hits / pairs)
  (setq pairs (mapcar (quote (lambda (p) (list (nth 2 p) (cadr p)))) hits))
  (rb081:outside-caps (list poly) pairs))
(defun
  rb081:text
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
      (cons 41 (rb081:rb4a:width style))
      (cons 50 theta)))
  (if centered (append data (list (quote (72 . 1)) (cons 11 (append point (quote (0.0)))))) data))
(defun rb081:touches-area (a b) (> (rb081:area (rb081:rbt:intersection a b)) 0.01))
(defun
  rb081:world
  (poly family)
  (mapcar (quote (lambda (point) (rb081:rbtk:world-point point (car family) (cadr family)))) poly))
(defun
  rb081:world-window
  (window)
  (mapcar
    (quote (lambda (p / world) (setq world (trans (append p (quote (0.0))) 1 0)) (list (car world) (cadr world))))
    (rb081:corners window)))
(defun
  rb081:edge-in-direction
  (a b axis / across)
  (setq across (- 1 axis))
  (and
    (equal (nth across a) (nth across b) 1e-06)
    (equal (nth (+ across 2) a) (nth (+ across 2) b) 1e-06)
    (or (equal (nth (+ axis 2) a) (nth axis b) 1e-06) (equal (nth axis a) (nth (+ axis 2) b) 1e-06))))
(defun
  rb081:short-run
  (seed index length-limit / run queue item peer bounds)
  (setq run (list seed) queue run)
  (while
    queue
    (setq item (car queue) queue (cdr queue))
    (foreach
      peer
      (rb081:neighbors item index)
      (if
        (and
          (not (member peer run))
          (rb081:same-frame seed peer)
          (< (rb081:span (nth 5 peer) 0) length-limit)
          (setq bounds (rb081:local-box (cadr peer) (nth 6 item) (nth 4 item)))
          (rb081:edge-in-direction (nth 5 item) bounds 0))
        (setq run (cons peer run) queue (cons peer queue)))))
  run)
(defun
  rb081:checked-union
  (group index window barriers demand-index / seed theta origin member-box item bounds high trial needs)
  (setq seed (car group) theta (nth 4 seed) origin (nth 6 seed) high seed)
  (foreach
    item
    group
    (setq member-box (rb081:local-box (cadr item) origin theta) bounds (rb081:rbtk:box-union bounds member-box))
    (if (> (rb081:capacity item) (rb081:capacity high)) (setq high item)))
  (setq trial (rb081:rectangle 0 bounds (nth 3 high) theta origin))
  (if
    (and
      (rb081:clear-extension bounds (list origin theta) window barriers)
      (not
        (vl-some
          (quote (lambda (other) (and (not (member other group)) (rb081:touches-area (cadr other) (cadr trial)))))
          (rb081:rb2:query (nth 2 trial) index)))
      (setq needs (rb081:rb2:query (nth 2 trial) demand-index))
      (vl-some
        (quote
          (lambda (row) (and (rb081:same-axis theta (nth 4 row)) (rb081:touches-area (cadr row) (cadr trial)))))
        needs)
      (<= (nth 2 (rb081:missing needs (list trial) group)) 0.01))
    trial))
(defun
  rb081:merge-short-runs
  (layout window barriers demand-index length-limit / index seen removed proposed rect run trial)
  (setq index (rb081:rbtk:index layout))
  (foreach
    rect
    layout
    (if
      (and (not (member rect seen)) (< (rb081:span (nth 5 rect) 0) length-limit))
      (progn
        (setq run (rb081:short-run rect index length-limit) seen (append run seen))
        (if
          (and (cdr run) (setq trial (rb081:checked-union run index window barriers demand-index)))
          (setq removed (append run removed) proposed (cons trial proposed))))))
  (list
    (rb081:index-layout
      (append (vl-remove-if (quote (lambda (rect) (member rect removed))) layout) (reverse proposed)))
    (length proposed)))
(defun
  rb081:merge-narrow-bands
  (layout window barriers demand-index width-limit / count changed index host peer transverse trial)
  (setq count 0 changed t)
  (while
    changed
    (setq changed nil index (rb081:rbtk:index layout))
    (foreach
      host
      layout
      (if
        (null changed)
        (foreach
          peer
          (rb081:neighbors host index)
          (if
            (and
              (null changed)
              (/= (car host) (car peer))
              (rb081:same-frame host peer)
              (<= (rb081:span (nth 5 peer) 1) width-limit)
              (< (rb081:span (nth 5 peer) 1) (rb081:span (nth 5 host) 1))
              (setq transverse (rb081:local-box (cadr peer) (nth 6 host) (nth 4 host)))
              (rb081:edge-in-direction (nth 5 host) transverse 1)
              (setq trial (rb081:checked-union (list host peer) index window barriers demand-index)))
            (setq changed (list host peer))))))
    (if
      changed
      (setq
        layout
        (rb081:index-layout (cons trial (vl-remove-if (quote (lambda (rect) (member rect changed))) layout)))
        count
        (1+ count))))
  (list layout count))
(defun rb081:band-spec (a b) (nth 3 (if (> (rb081:capacity a) (rb081:capacity b)) a b)))
(defun
  rb081:band-clear
  (rect group index window barriers demand-index / theta origin area box needs)
  (setq
    theta
    (nth 4 rect)
    origin
    (nth 6 rect)
    box
    (nth 5 rect)
    needs
    (rb081:rb2:query (nth 2 rect) demand-index)
    area
    (rb081:capacity rect))
  (and
    (rb081:clear-extension box (list origin theta) window barriers)
    (not
      (vl-some
        (quote (lambda (other) (and (not (member other group)) (rb081:touches-area (cadr other) (cadr rect)))))
        (rb081:rb2:query (nth 2 rect) index)))
    (not
      (vl-some
        (quote
          (lambda
            (row)
            (and
              (or (not (rb081:same-axis theta (nth 4 row))) (< (+ area 1e-07) (* 100.0 (nth 3 row))))
              (rb081:touches-area (cadr row) (cadr rect)))))
        needs))))
(defun
  rb081:staggered-pair
  (wing
    a
    b
    side
    index
    window
    barriers
    demand-index
    /
    host
    theta
    origin
    low
    high
    split
    edge
    group
    wing-left
    wing-right
    new-low
    new-high
    additions)
  (setq
    host
    (nth 5 wing)
    theta
    (nth 4 wing)
    origin
    (nth 6 wing)
    low
    (rb081:local-box (cadr a) origin theta)
    high
    (rb081:local-box (cadr b) origin theta)
    split
    (nth 3 low)
    edge
    (nth side host))
  (if
    (and
      (equal split (cadr high) 1e-06)
      (< (+ (cadr host) 1e-06) split (- (nth 3 host) 1e-06))
      (<= (cadr low) (+ (cadr host) 1e-06))
      (>= (nth 3 high) (- (nth 3 host) 1e-06))
      (equal edge (nth (- 2 side) low) 1e-06)
      (equal edge (nth (- 2 side) high) 1e-06))
    (progn
      (setq
        group
        (list wing a b)
        wing-left
        (car host)
        wing-right
        (nth 2 host)
        new-low
        (rb081:rectangle
          0
          (list (min wing-left (car low)) (cadr low) (max wing-right (nth 2 low)) split)
          (rb081:band-spec wing a)
          theta
          origin)
        new-high
        (rb081:rectangle
          0
          (list (min wing-left (car high)) split (max wing-right (nth 2 high)) (nth 3 high))
          (rb081:band-spec wing b)
          theta
          origin)
        additions
        (vl-remove-if-not
          (quote (lambda (box) (> (rb081:box-area box) 0.01)))
          (list
            (list wing-left (cadr low) wing-right (cadr host))
            (list wing-left (nth 3 host) wing-right (nth 3 high)))))
      (if
        (and
          (rb081:band-clear new-low group index window barriers demand-index)
          (rb081:band-clear new-high group index window barriers demand-index))
        (list
          group
          (list new-low new-high)
          (mapcar (quote (lambda (box) (rb081:world (rb081:corners box) (list origin theta)))) additions)
          (apply (quote +) (mapcar (quote rb081:box-area) additions)))))))
(defun
  rb081:staggered-bands
  (layout window barriers demand-index length-limit / index count chosen wing neighbors a b side proposal areas)
  (setq count 0)
  (setq chosen t)
  (while
    chosen
    (setq chosen nil index (rb081:rbtk:index layout))
    (foreach
      wing
      layout
      (if
        (and (null chosen) (< (rb081:span (nth 5 wing) 0) length-limit))
        (progn
          (setq
            neighbors
            (vl-remove-if-not
              (quote
                (lambda
                  (peer)
                  (and
                    (/= (car wing) (car peer))
                    (rb081:same-frame wing peer)
                    (< (rb081:span (nth 5 peer) 0) length-limit))))
              (rb081:neighbors wing index)))
          (foreach
            a
            neighbors
            (foreach
              b
              neighbors
              (if
                (/= (car a) (car b))
                (foreach
                  side
                  (quote (0 2))
                  (if
                    (and
                      (setq proposal (rb081:staggered-pair wing a b side index window barriers demand-index))
                      (or (null chosen) (< (nth 3 proposal) (nth 3 chosen))))
                    (setq chosen proposal)))))))))
    (if
      chosen
      (setq
        layout
        (rb081:index-layout
          (append (vl-remove-if (quote (lambda (rect) (member rect (car chosen)))) layout) (cadr chosen)))
        areas
        (append (caddr chosen) areas)
        count
        (1+ count))))
  (list layout count areas))
(defun
  rb081:side-band-pair
  (host
    left
    right
    frame
    window
    barriers
    demand-index
    /
    left-box
    right-box
    center
    theta
    origin
    band-low
    band-high
    rest-low
    rest-high
    group
    band
    rest)
  (setq
    center
    (nth 5 host)
    theta
    (nth 4 host)
    origin
    (nth 6 host)
    left-box
    (rb081:local-box (cadr left) origin theta)
    right-box
    (rb081:local-box (cadr right) origin theta)
    band-low
    (cadr left-box)
    band-high
    (nth 3 left-box))
  (if
    (and
      (equal (nth 2 left-box) (car center) 1e-06)
      (equal (car right-box) (nth 2 center) 1e-06)
      (equal band-low (cadr right-box) 1e-06)
      (equal band-high (nth 3 right-box) 1e-06)
      (cond
        ((and (equal band-low (cadr center) 1e-06) (< band-high (- (nth 3 center) 1e-06)))
          (setq rest-low band-high rest-high (nth 3 center)))
        ((and (equal band-high (nth 3 center) 1e-06) (> band-low (+ (cadr center) 1e-06)))
          (setq rest-low (cadr center) rest-high band-low))))
    (progn
      (setq
        group
        (list host left right)
        band
        (rb081:rectangle
          0
          (list (car left-box) band-low (nth 2 right-box) band-high)
          (rb081:band-spec host (if (> (rb081:capacity left) (rb081:capacity right)) left right))
          theta
          origin)
        rest
        (rb081:rectangle 0 (list (car center) rest-low (nth 2 center) rest-high) (nth 3 host) theta origin))
      (if
        (and
          (rb081:band-clear band group frame window barriers demand-index)
          (rb081:band-clear rest group frame window barriers demand-index))
        (list group (list band rest))))))
(defun
  rb081:merge-side-bands
  (layout window barriers demand-index length-limit / changed count index host peers left right)
  (setq changed t count 0)
  (while
    changed
    (setq changed nil index (rb081:rbtk:index layout))
    (foreach
      host
      layout
      (if
        (and (null changed) (< (rb081:span (nth 5 host) 0) length-limit))
        (progn
          (setq
            peers
            (vl-remove-if-not
              (quote
                (lambda
                  (peer)
                  (and
                    (/= (car host) (car peer))
                    (rb081:same-frame host peer)
                    (< (rb081:span (nth 5 peer) 0) length-limit))))
              (rb081:neighbors host index)))
          (foreach
            left
            peers
            (foreach
              right
              peers
              (if
                (and (null changed) (/= (car left) (car right)))
                (setq changed (rb081:side-band-pair host left right index window barriers demand-index))))))))
    (if
      changed
      (setq
        layout
        (rb081:index-layout
          (append (vl-remove-if (quote (lambda (rect) (member rect (car changed)))) layout) (cadr changed)))
        count
        (1+ count))))
  (list layout count))
(defun
  rb081:directional-plan
  (base
    demand
    window
    barriers
    length-limit
    width-limit
    /
    indexed
    demand-index
    longitudinal
    side-bands
    staggered
    transverse
    result)
  (setq
    indexed
    (rb081:index-layout base)
    demand-index
    (rb081:rbtk:index (rb081:index-layout demand))
    longitudinal
    (rb081:merge-short-runs indexed window barriers demand-index length-limit)
    side-bands
    (rb081:merge-side-bands (car longitudinal) window barriers demand-index length-limit)
    staggered
    (rb081:staggered-bands (car side-bands) window barriers demand-index length-limit)
    transverse
    (rb081:merge-narrow-bands (car staggered) window barriers demand-index width-limit)
    result
    (car transverse))
  (if
    (> (nth 2 (rb081:missing demand result indexed)) 0.01)
    (list base 0 0 t)
    (list result (cadr longitudinal) (cadr transverse) nil (cadr staggered) (caddr staggered) (cadr side-bands))))
(defun
  rb081:positive-setting
  (label default / value)
  (initget 6)
  (setq value (rbwf:getreal (strcat "\n" label "(mm)<" (rtos default 2 3) ">：")))
  (if value value default))
(defun
  rb081:trial-geometry
  (layout
    stored
    prefix
    additions
    /
    layer
    range-layer
    color
    face
    settings
    style
    rect
    note
    geometry
    data
    check-layer
    protect)
  (setq
    layer
    prefix
    range-layer
    (strcat prefix "-RANGE")
    settings
    (nth 2 stored)
    color
    (if (= (substr (cadr stored) 6 1) "X") 1 3)
    face
    (substr (cadr stored) 8 1))
  (rb081:rbt:need
    (and (rb081:rbtio:ensure-layer layer color) (rb081:rbtio:ensure-layer range-layer 4))
    "无法建立08.1试用图层。")
  (setq style (rb081:font nil))
  (foreach
    rect
    layout
    (setq geometry (append (rb081:output-rect rect layer range-layer color face style settings) geometry)))
  (foreach
    note
    (nth 3 stored)
    (setq
      check-layer
      (strcat prefix (substr (cdr (assoc 8 note)) 9))
      data
      (vl-remove-if (quote (lambda (pair) (member (car pair) (quote (-1 5 330 -3 67 410))))) note))
    (rb081:rbt:need
      (rb081:rbtio:ensure-layer check-layer (if (wcmatch check-layer "*-LIMIT") 6 30))
      "无法建立08.1待核图层。")
    (setq geometry (cons (subst (cons 8 check-layer) (assoc 8 data) data) geometry)))
  (if
    (nth 6 stored)
    (progn
      (setq check-layer (strcat prefix "-PROTECT"))
      (rb081:rbt:need (rb081:rbtio:ensure-layer check-layer 30) "无法建立08.1保护图层。")
      (foreach
        protect
        (nth 6 stored)
        (setq geometry (cons (append (rb081:frame protect check-layer) (quote ((60 . 1)))) geometry)))))
  (if
    additions
    (progn
      (setq check-layer (strcat prefix "-EXTENSION"))
      (rb081:rbt:need (rb081:rbtio:ensure-layer check-layer 6) "无法建立08.1补入范围图层。")
      (foreach protect additions (setq geometry (cons (rb081:frame protect check-layer) geometry)))))
  geometry)
(defun
  rbwf081:entry
  (/
    *error*
    *rb081-rbtk-last-error*
    *rb081-symbol-mode*
    a
    b
    window
    world
    stored
    settings
    grid
    demand
    base
    prefix
    old
    length-limit
    width-limit
    result)
  (defun
    *error*
    (message)
    (princ (strcat "\n08.1停止：" (if *rb081-rbtk-last-error* *rb081-rbtk-last-error* message)))
    (princ))
  (rb081:rbt:need (> (getvar "CVPORT") 1) "请在模型空间使用。")
  (rb081:rbt:need (setq a (rbwf:getpoint "\n完整框选08结果及对应01网格，第一个角点：")) "已取消。")
  (rb081:rbt:need (setq b (rbwf:getcorner a "\n对角点：")) "已取消。")
  (setq window (rb081:rbtk:bounds (list a b)))
  (rb081:rbt:need (> (rb081:box-area window) 0.0) "请框出有面积的范围。")
  (setq
    world
    (rb081:world-window window)
    stored
    (rb081:read-layout window "RB08")
    base
    (car stored)
    settings
    (nth 2 stored)
    prefix
    (strcat "RB081" (substr (cadr stored) 5)))
  (foreach
    old
    (rb081:made)
    (if
      (and
        (= (cdr (assoc 8 (rbwf:entget old nil))) (strcat prefix "-RANGE"))
        (rb081:touches-area (rb081:poly (rbwf:entget old nil)) world))
      (rb081:rbt:need nil "框内已有08.1试用结果，请先运行RBDIRTRIALCLEAR。")))
  (setq grid (rb081:read-grid window settings))
  (rb081:rbt:need grid "框内没有08对应的01逐格数据，无法复核。")
  (setq
    length-limit
    (rb081:positive-setting "顺筋向短块长度阈值" 3000.0)
    width-limit
    (rb081:positive-setting "窄带布筋宽度阈值" (* 2.0 (cdr (assoc (quote spacing) settings))))
    demand
    (vl-remove-if-not (quote (lambda (row) (eq (nth 5 row) (quote demand)))) grid)
    result
    (if
      (or (nth 5 stored) (null demand))
      (list base 0 0 t)
      (rb081:directional-plan base demand window (rb081:polygon-index (nth 4 stored)) length-limit width-limit)))
  (if (nth 3 result) (princ "\n有未落格数据、无可核需求或整体验证未通过，沿用08。"))
  (rb081:draw (rb081:trial-geometry (car result) stored prefix (nth 5 result)))
  (princ
    (strcat
      "\n08.1试用 "
      (itoa (length base))
      " -> "
      (itoa (length (car result)))
      " 块。顺筋向试合 "
      (itoa (cadr result))
      " 组，窄带并入 "
      (itoa (caddr result))
      " 处，错边分带 "
      (itoa (if (nth 4 result) (nth 4 result) 0))
      " 组，两侧短块合成整带 "
      (itoa (if (nth 6 result) (nth 6 result) 0))
      " 组。可用RBVIEW输入08.1查看。"))
  (if (nth 5 result) (princ "\n补入角区见08.1的-EXTENSION图层，请对照实际板边。"))
  (princ))
(defun
  c:rbdirtrialclear
  (/ entities item)
  (setq entities (rb081:made))
  (foreach item entities (entdel item))
  (princ "\n已清理08.1试用结果。")
  (princ))
(princ "\n已加载08.1筋向优化试用。RBDIRTRIAL运行，RBDIRTRIALCLEAR清除。")
(princ)
(defun c:rbdirtrial () (rbwf:run "08.1" 'rbwf081:entry))
(princ "\n第08.1步已加载，共用本组条件，已修复中文条件保存。RBVIEW查看，RBSTEPSET重设阈值。")
(princ)