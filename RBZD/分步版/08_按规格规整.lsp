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
  rb08:align-box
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
    (rb08:world (rb08:corners box) family)
    bound
    (rb08:rbtk:bounds world)
    max-extension
    (min 500.0 (* 0.25 (rb08:span box 0))))
  (foreach
    entry
    (rb08:rb2:query (mapcar (quote +) bound (quote (-50.0 -50.0 50.0 50.0))) index)
    (if
      (and
        (equal spec (nth 3 entry))
        (= (rb08:rbtk:angle-key (cadr family)) (nth 4 entry))
        (setq peer (rb08:rbtk:bounds (rb08:rbtk:local-points (cadr entry) (car family) (cadr family))))
        (rb08:alignable box peer))
      (foreach
        end
        (quote (0 2))
        (setq
          opposite
          (- 2 end)
          distance-along
          (* (if (= end 0) -1.0 1.0) (- (nth end peer) (nth end box)))
          close-end
          (max 30.0 (min 75.0 (* 0.08 (min (rb08:span box 0) (rb08:span peer 0))))))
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
              (rb08:clear-extension proposal family window protected)
              (setq best proposal best-distance distance-along)))))))
  best)
(defun
  rb08:alignable
  (box peer / width shared-length side)
  (setq
    width
    (min (rb08:span box 1) (rb08:span peer 1))
    shared-length
    (min (rb08:span box 0) (rb08:span peer 0))
    side
    (min (abs (- (cadr box) (nth 3 peer))) (abs (- (nth 3 box) (cadr peer)))))
  (and (<= side (max 2.0 (min 50.0 (* 0.05 width)))) (>= (rb08:overlap box peer 0) (* 0.7 shared-length))))
(defun
  rb08:area
  (poly / origin)
  (if
    poly
    (progn
      (setq origin (car poly))
      (abs (rb08:rbtk:area (mapcar (quote (lambda (pt) (mapcar (quote -) pt origin))) poly))))
    0.0))
(defun
  rb08:arrow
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
  rb08:band-box
  (axis fixed span)
  (if
    (= axis 0)
    (list (car span) (car fixed) (cadr span) (cadr fixed))
    (list (car fixed) (car span) (cadr fixed) (cadr span))))
(defun
  rb08:bar-label
  (layer color anchor height label theta style / record out item)
  (setq record (list "text" layer color anchor height label theta 0))
  (if
    (= *rb08-symbol-mode* "TSSD")
    (list (rb08:text layer color anchor height label theta style t))
    (progn
      (foreach
        item
        (rb08:rb4a:label record style)
        (setq
          out
          (cons
            (cond
              ((= (car item) "text") (rb08:text layer color (nth 3 item) height (nth 5 item) theta style nil))
              ((= (car item) "line") (rb08:line layer color (car (nth 3 item)) (cadr (nth 3 item))))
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
(defun rb08:box-area (box) (* (rb08:span box 0) (rb08:span box 1)))
(defun
  rb08:clear-extension
  (box family window protected / world bounds)
  (setq world (rb08:world (rb08:corners box) family) bounds (rb08:rbtk:bounds world))
  (and
    (vl-every (quote (lambda (point) (rb08:inside-window (list nil nil point) window))) world)
    (not
      (vl-some
        (quote (lambda (hit) (> (rb08:area (rb08:rbt:intersection (cadr hit) world)) 1.0)))
        (rb08:rb2:query bounds protected)))))
(defun
  rb08:corners
  (box)
  (list
    (list (car box) (cadr box))
    (list (nth 2 box) (cadr box))
    (list (nth 2 box) (nth 3 box))
    (list (car box) (nth 3 box))))
(defun
  rb08:cut-intervals
  (left right spans / at end out span)
  (setq at left)
  (foreach
    span
    (vl-sort spans (quote rb08:rbtk:less))
    (setq end (min right (car span)))
    (if (> (- end at) 0.001) (setq out (cons (list at end) out)))
    (setq at (max at (cadr span))))
  (if (> (- right at) 0.001) (setq out (cons (list at right) out)))
  (reverse out))
(defun
  rb08:draw
  (geometry / data made attempt)
  (rb08:rbt:need (or (rbwf:tblsearch "APPID" "RB08") (regapp "RB08")) "无法注册05标记。")
  (setq
    attempt
    (vl-catch-all-apply
      (quote
        (lambda
          ()
          (foreach
            data
            geometry
            (rb08:rbt:need
              (rbwf:entmake (if (assoc -3 data) data (append data (quote ((-3 ("RB08" (1000 . "STEP08-1"))))))))
              "无法写入08结果。")
            (setq made (cons (entlast) made)))))
      nil))
  (if
    (vl-catch-all-error-p attempt)
    (progn (foreach data made (entdel data)) (rb08:rbt:need nil "08结果写入失败，已撤回本次图元。"))))
(defun
  rb08:edge-touch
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
          (<= (abs (rb08:rbtk:cross p q u)) (* tol (distance p q)))
          (<= (abs (rb08:rbtk:cross p q v)) (* tol (distance p q))))
        (setq shared t))))
  shared)
(defun
  rb08:fold-strips
  (strips / groups key previous block bounds out)
  (setq groups (rb08:rbtk:relations (mapcar (quote (lambda (b) (list (list (car b) (nth 2 b)) b))) strips)))
  (foreach
    key
    (rb08:rbtk:sorted (mapcar (quote (lambda (b) (list (car b) (nth 2 b)))) strips))
    (if
      (not (equal key previous))
      (progn
        (setq bounds nil previous key)
        (foreach
          block
          (rb08:rbtk:get key groups)
          (if
            (and bounds (equal (nth 3 bounds) (cadr block) 0.001))
            (setq bounds (list (car bounds) (cadr bounds) (nth 2 bounds) (nth 3 block)))
            (progn (if bounds (setq out (cons bounds out))) (setq bounds block))))
        (if bounds (setq out (cons bounds out))))))
  (reverse out))
(defun
  rb08:font
  (requested / small big font style)
  (setq small (findfile "tssdeng.shx") big (findfile "tssdchn.shx"))
  (if (null big) (setq big (findfile "gbcbig.shx")))
  (if
    (and small big)
    (progn
      (setq *rb08-symbol-mode* "TSSD")
      (rb08:rb4a:style
        "RB08-REBAR-TSSD"
        (strcat (vl-filename-base small) (vl-filename-extension small))
        (strcat (vl-filename-base big) (vl-filename-extension big))
        0.7))
    (progn
      (setq font (findfile (strcat (getenv "WINDIR") "/Fonts/simfang.ttf")))
      (if (null font) (setq font (findfile (strcat (getenv "WINDIR") "/Fonts/simsun.ttc"))))
      (rb08:rbt:need font "未找到可显示中文的系统字体，未生成；请检查Windows仿宋或宋体。")
      (setq *rb08-symbol-mode* "GEOMETRY")
      (princ "\n工程钢筋字体不齐：已采用系统中文字体，三级钢符号使用原生图形备用画法。")
      (rb08:rb4a:style "RB08-REBAR-CN" font "" 0.7))))
(defun
  rb08:frame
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
  rb08:higher
  (a b / aa bb)
  (setq aa (apply (quote rb08:rbtk:bar-area) (nth 3 a)) bb (apply (quote rb08:rbtk:bar-area) (nth 3 b)))
  (if (equal aa bb 1e-07) (< (car a) (car b)) (> aa bb)))
(defun rb08:inside-window (number box) (rb08:rbz:within (trans (append (nth 2 number) (quote (0.0))) 0 1) box))
(defun
  rb08:join-bands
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
  (setq groups (rb08:rbtk:relations entries))
  (foreach
    key
    (rb08:rbtk:sorted (mapcar (quote car) entries))
    (if
      (not (equal prior key))
      (progn
        (setq prior key block nil)
        (foreach
          span
          (rb08:rbtk:get key groups)
          (if
            (and block (equal (cadr block) (car span) 1e-07))
            (setq block (list (car block) (cadr span)))
            (progn (if block (setq out (cons (rb08:band-box axis key block) out))) (setq block span))))
        (if block (setq out (cons (rb08:band-box axis key block) out))))))
  out)
(defun
  rb08:join-results
  (rectangles / entries rect key prior groups group first theta origin boxes count box poly out id)
  (setq id 0)
  (foreach
    rect
    rectangles
    (setq key (cons (rb08:rbtk:angle-key (nth 4 rect)) (nth 3 rect)) entries (cons (list key rect) entries)))
  (setq groups (rb08:rbtk:relations entries))
  (foreach
    key
    (rb08:rbtk:sorted (mapcar (quote car) entries))
    (if
      (not (equal prior key))
      (progn
        (setq
          prior
          key
          group
          (rb08:rbtk:get key groups)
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
                  (rb08:shift-box (nth 5 item) (car (rb08:rbtk:local-points (list (nth 6 item)) origin theta)))
                  nil)))
            group))
        (if
          (member nil boxes)
          (foreach rect group (setq id (1+ id) out (cons (cons id (cdr rect)) out)))
          (progn
            (setq count 0)
            (while
              (/= count (length boxes))
              (setq count (length boxes) boxes (rb08:join-bands (rb08:join-bands boxes 0) 1)))
            (foreach
              box
              boxes
              (setq
                id
                (1+ id)
                poly
                (rb08:world (rb08:corners box) (list origin theta))
                out
                (cons (list id poly (rb08:rbtk:bounds poly) (nth 3 first) theta box origin) out))))))))
  (reverse out))
(defun
  rb08:line
  (layer color a b)
  (list
    (quote (0 . "LINE"))
    (quote (100 . "AcDbEntity"))
    (cons 8 layer)
    (cons 62 color)
    (quote (100 . "AcDbLine"))
    (cons 10 (append a (quote (0.0))))
    (cons 11 (append b (quote (0.0))))))
(defun rb08:local-box (poly origin theta) (rb08:rbtk:bounds (rb08:rbtk:local-points poly origin theta)))
(defun
  rb08:made
  (/ ss i data entities)
  (setq ss (rbwf:ssget "_X" (quote ((8 . "RB08-*") (410 . "Model") (-3 ("RB08"))))) i 0)
  (repeat
    (if ss (sslength ss) 0)
    (setq data (ssname ss i) i (1+ i))
    (if
      (equal (cdr (assoc 1000 (cdadr (assoc -3 (rbwf:entget data (quote ("RB08"))))))) "STEP08-1")
      (setq entities (cons data entities))))
  entities)
(defun
  rb08:missing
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
  (setq cover (rb08:rbtk:index rectangles) prior (rb08:rbtk:index baseline) new-area 0.0 old-area 0.0)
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
              (rb08:same-axis theta (nth 4 p))
              (>= (+ 1e-07 (apply (quote rb08:rbtk:bar-area) (nth 3 p))) demand))))
        (rb08:rb2:query (nth 2 item) cover)))
    (setq insufficient (rb08:subtract-covers (cadr item) hit))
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
                  (rb08:same-axis theta (nth 4 p))
                  (>= (+ 1e-07 (apply (quote rb08:rbtk:bar-area) (nth 3 p))) demand))))
            (rb08:rb2:query (nth 2 item) prior)))
        (foreach
          poly
          insufficient
          (if
            (> (rb08:area poly) 0.01)
            (progn
              (setq
                extra
                (max
                  0.0
                  (min
                    (rb08:area poly)
                    (-
                      (rb08:area poly)
                      (apply (quote +) (mapcar (quote rb08:area) (rb08:subtract-covers poly previous))))))
                new-area
                (+ new-area extra)
                old-area
                (+ old-area (- (rb08:area poly) extra))
                misses
                (cons poly misses))))))))
  (list (reverse misses) old-area new-area))
(defun
  rb08:output-range
  (item layer settings / frame theta)
  (setq frame (rb08:frame (cadr item) layer) theta (nth 4 item))
  (append
    frame
    (list
      (list
        -3
        (list
          "RB08"
          (quote (1000 . "STEP08-1"))
          (quote (1000 . "RECT-1"))
          (cons 1070 (car (nth 3 item)))
          (cons 1040 (cadr (nth 3 item)))
          (list 1013 (cos theta) (sin theta) 0.0)
          (cons 1000 (rb08:rb2:g (quote text-layer) settings)))))))
(defun
  rb08:output-rect
  (item layer range-layer color face style settings / sketch)
  (setq sketch (rb08:sketch item layer range-layer color face style))
  (cons (rb08:output-range item range-layer settings) (cdr sketch)))
(defun
  rb08:outside-caps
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
              (rb08:rbt:bounds-overlap (rb08:rbtk:bounds piece) (car cap))
              (> (rb08:area (rb08:rbt:intersection piece (cadr cap))) 0.01))
            (rb08:rbt:subtract piece (cadr cap))
            (list piece))
          parts)))
    (setq pieces (reverse parts)))
  pieces)
(defun rb08:overlap (a b axis) (- (min (nth (+ axis 2) a) (nth (+ axis 2) b)) (max (nth axis a) (nth axis b))))
(defun
  rb08:polygon-index
  (polygons / id polygon entries)
  (setq id 0)
  (foreach polygon polygons (setq id (1+ id) entries (cons (list id polygon (rb08:rbtk:bounds polygon)) entries)))
  (rb08:rbtk:index entries))
(defun rb08:rb2:g (k p) (cdr (assoc k p)))
(defun
  rb08:rb2:query
  (box tree / out cell)
  (if
    (and tree (rb08:rbt:bounds-overlap box (car tree)))
    (if
      (cadr tree)
      (progn
        (foreach cell (cadr tree) (if (rb08:rbt:bounds-overlap box (nth 2 cell)) (setq out (cons cell out))))
        out)
      (append (rb08:rb2:query box (nth 2 tree)) (rb08:rb2:query box (nth 3 tree))))))
(defun
  rb08:rb4a:label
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
        (rb08:rb4a:textbox prefix h style)
        rightbox
        (rb08:rb4a:textbox suffix h style)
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
        (rb08:rbtk:world-point (list (+ lw gap (/ glyph 2.0)) (* h 0.47)) start ang))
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
                      (rb08:rbtk:world-point
                        q
                        (rb08:rbtk:world-point (list (+ lw gap (/ glyph 2.0)) 0.0) start ang)
                        ang)))
                  v))))))
      (setq point (polar start ang (- (+ lw (* 2.0 gap) glyph) (caar rightbox))))
      (append result (list (list "text" layer color point h suffix ang 0))))))
(defun
  rb08:rb4a:style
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
    (rb08:rbt:need (< n 100) "标注字体样式名称冲突过多，未生成。"))
  (if
    (null d)
    (rb08:rbt:need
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
  rb08:rb4a:textbox
  (s height style / box)
  (setq
    box
    (textbox
      (list
        (quote (0 . "TEXT"))
        (cons 1 s)
        (cons 7 style)
        (cons 40 height)
        (cons 41 (rb08:rb4a:width style))
        (quote (50 . 0.0))
        (quote (72 . 0))
        (quote (73 . 0)))))
  (rb08:rbt:need box "无法测量附加筋标注，未生成。")
  box)
(defun
  rb08:rb4a:width
  (style / d)
  (setq d (rbwf:tblsearch "STYLE" style))
  (if (assoc 41 d) (cdr (assoc 41 d)) 0.7))
(defun
  rb08:rbt:bounds-overlap
  (a b)
  (and (< (car a) (nth 2 b)) (< (car b) (nth 2 a)) (< (cadr a) (nth 3 b)) (< (cadr b) (nth 3 a))))
(defun
  rb08:rbt:clean-poly
  (ps / result p)
  (foreach p ps (if (or (null result) (> (distance p (car result)) 1e-05)) (setq result (cons p result))))
  (setq result (reverse result))
  (if
    (and (> (length result) 1) (< (distance (car result) (last result)) 1e-05))
    (setq result (reverse (cdr (reverse result)))))
  (if (and (>= (length result) 3) (> (abs (rb08:rbtk:area result)) 0.0001)) result))
(defun
  rb08:rbt:half
  (ps a b sign / out prev dp dc curr ratio hit)
  (if
    ps
    (progn
      (setq prev (last ps) dp (* sign (rb08:rbtk:cross a b prev)))
      (foreach
        curr
        ps
        (setq dc (* sign (rb08:rbtk:cross a b curr)))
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
      (rb08:rbt:clean-poly (reverse out)))))
(defun
  rb08:rbt:intersection
  (subject clip / tail remaining)
  (if (< (rb08:rbtk:area clip) 0.0) (setq clip (reverse clip)))
  (setq remaining subject tail (append clip (list (car clip))))
  (while
    (and remaining (cdr tail))
    (setq remaining (rb08:rbt:half remaining (car tail) (cadr tail) 1.0) tail (cdr tail)))
  remaining)
(defun rb08:rbt:need (test message) (if (not test) (rb08:rbtk:fail message)))
(defun
  rb08:rbt:subtract
  (subject cutter / remaining out outside tail)
  (if (< (rb08:rbtk:area cutter) 0.0) (setq cutter (reverse cutter)))
  (setq remaining subject tail (append cutter (list (car cutter))))
  (while
    (and remaining (cdr tail))
    (setq outside (rb08:rbt:half remaining (car tail) (cadr tail) -1.0))
    (if outside (setq out (cons outside out)))
    (setq remaining (rb08:rbt:half remaining (car tail) (cadr tail) 1.0) tail (cdr tail)))
  (reverse out))
(defun
  rb08:rbtf:locked
  (layer / data)
  (setq data (rbwf:tblsearch "LAYER" layer))
  (or (null data) (/= 0 (logand 4 (cdr (assoc 70 data))))))
(defun
  rb08:rbtio:ensure-layer
  (name color)
  (if
    (rbwf:tblsearch "LAYER" name)
    (not (rb08:rbtf:locked name))
    (rbwf:entmake
      (list
        (quote (0 . "LAYER"))
        (quote (100 . "AcDbSymbolTableRecord"))
        (quote (100 . "AcDbLayerTableRecord"))
        (cons 2 name)
        (quote (70 . 0))
        (cons 62 color)
        (quote (6 . "Continuous"))))))
(defun rb08:rbtk:angle-key (angle) (rb08:rbtk:round-even (/ (rb08:rbtk:axis-angle angle) 1e-06)))
(defun
  rb08:rbtk:area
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
  rb08:rbtk:axis-angle
  (angle)
  (setq angle (rem angle pi))
  (if (< angle 0.0) (setq angle (+ angle pi)))
  (if (< (min angle (- pi angle)) 1e-10) 0.0 angle))
(defun rb08:rbtk:bar-area (diameter spacing) (/ (* (/ (* pi (* diameter diameter)) 4.0) 1000.0) spacing))
(defun
  rb08:rbtk:bounds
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
  rb08:rbtk:box-union
  (a b)
  (if a (list (min (car a) (car b)) (min (cadr a) (cadr b)) (max (nth 2 a) (nth 2 b)) (max (nth 3 a) (nth 3 b))) b))
(defun
  rb08:rbtk:cross
  (a b c)
  (- (* (- (car b) (car a)) (- (cadr c) (cadr b))) (* (- (cadr b) (cadr a)) (- (car c) (car b)))))
(defun rb08:rbtk:drop (n items) (repeat n (setq items (cdr items))) items)
(defun rb08:rbtk:fail (message) (setq *rbwf-last-error* message) (setq *rb08-rbtk-last-error* message) (exit))
(defun
  rb08:rbtk:get
  (key tree / found result entry)
  (while
    (and tree (not found))
    (setq entry (car tree))
    (cond
      ((equal key (car entry)) (setq result (cdr entry) found t))
      ((rb08:rbtk:less key (car entry)) (setq tree (cadr tree)))
      (t (setq tree (caddr tree)))))
  result)
(defun
  rb08:rbtk:index
  (cells / box cell axis ordered half left right)
  (foreach cell cells (setq box (rb08:rbtk:box-union box (nth 2 cell))))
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
        (rb08:rbtk:index (rb08:rbtk:take half ordered))
        right
        (rb08:rbtk:index (rb08:rbtk:drop half ordered)))
      (list box nil left right))))
(defun
  rb08:rbtk:less
  (a b)
  (cond
    ((equal a b) nil)
    ((and (listp a) (listp b))
      (while (and a b (equal (car a) (car b))) (setq a (cdr a) b (cdr b)))
      (cond ((null a) (not (null b))) ((null b) nil) (t (rb08:rbtk:less (car a) (car b)))))
    (t (< a b))))
(defun
  rb08:rbtk:local-points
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
  rb08:rbtk:map
  (entries / *rb08-rbtk-map-tail*)
  (setq *rb08-rbtk-map-tail* (vl-sort entries (quote (lambda (a b) (rb08:rbtk:less (car a) (car b))))))
  (rb08:rbtk:map-count (length *rb08-rbtk-map-tail*)))
(defun
  rb08:rbtk:map-count
  (n / left entry right half)
  (if
    (> n 0)
    (progn
      (setq
        half
        (fix (/ n 2))
        left
        (rb08:rbtk:map-count half)
        entry
        (car *rb08-rbtk-map-tail*)
        *rb08-rbtk-map-tail*
        (cdr *rb08-rbtk-map-tail*)
        right
        (rb08:rbtk:map-count (- n half 1)))
      (list entry left right))))
(defun
  rb08:rbtk:readable
  (angle)
  (setq angle (rem angle (* 2.0 pi)))
  (if (< angle 0) (setq angle (+ angle (* 2.0 pi))))
  (if (and (> angle (/ pi 2.0)) (<= angle (* pi 1.5))) (rem (+ angle pi) (* 2.0 pi)) angle))
(defun
  rb08:rbtk:relations
  (pairs / ordered key vals entries pair)
  (setq ordered (rb08:rbtk:sorted pairs))
  (while
    ordered
    (setq key (caar ordered) vals nil)
    (while (and ordered (equal key (caar ordered))) (setq vals (cons (cadar ordered) vals) ordered (cdr ordered)))
    (setq entries (cons (cons key (reverse vals)) entries)))
  (rb08:rbtk:map entries))
(defun
  rb08:rbtk:round-even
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
(defun rb08:rbtk:sorted (items) (vl-sort items (quote rb08:rbtk:less)))
(defun rb08:rbtk:take (n items / out) (repeat n (setq out (cons (car items) out) items (cdr items))) (reverse out))
(defun
  rb08:rbtk:world-point
  (p origin angle)
  (list
    (+ (car origin) (* (cos angle) (car p)) (- (* (sin angle) (cadr p))))
    (+ (cadr origin) (* (sin angle) (car p)) (* (cos angle) (cadr p)))))
(defun
  rb08:rbtk:xy
  (data / normal)
  (setq normal (cdr (assoc 210 data)))
  (or (null normal) (equal normal (quote (0.0 0.0 1.0)) 1e-09)))
(defun
  rb08:rbz:within
  (point box)
  (and box (<= (car box) (car point) (nth 2 box)) (<= (cadr box) (cadr point) (nth 3 box))))
(defun
  rb08:read-grid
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
        (setq values (rb08:record data))
        (equal (nth 2 values) (rb08:rb2:g (quote spacing) settings) 1e-08)
        (equal (strcase (nth 4 values)) (strcase (rb08:rb2:g (quote text-layer) settings)))
        (rb08:rbtk:xy data)
        (or (null (assoc 38 data)) (equal (cdr (assoc 38 data)) 0.0 1e-07))
        (= 1 (logand 1 (cdr (assoc 70 data))))
        (not (vl-some (quote (lambda (p) (and (= (car p) 42) (/= (cdr p) 0.0)))) data))
        (setq poly (mapcar (quote cdr) (vl-remove-if-not (quote (lambda (p) (= (car p) 10))) data)))
        (>= (length poly) 3)
        (vl-every (quote (lambda (p) (rb08:inside-window (list nil nil p) window))) poly))
      (setq
        bounds
        (rb08:rbtk:bounds poly)
        key
        (list
          (rb08:rbtk:sorted poly)
          (rb08:rbtk:angle-key (nth 3 values))
          (nth 1 values)
          (vl-symbol-name (car values)))
        rows
        (cons (list key poly bounds (nth 1 values) (nth 3 values) (car values)) rows))))
  (foreach
    entry
    (vl-sort rows (quote (lambda (a b) (rb08:rbtk:less (car a) (car b)))))
    (if (not (equal (car entry) previous)) (setq previous (car entry) unique (cons entry unique))))
  (reverse unique))
(defun
  rb08:record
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
          (rb08:rbtk:axis-angle (atan (cadr axis) (car axis)))
          layer)))))
(defun
  rb08:rect-difference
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
      (setq ys (rb08:rbtk:sorted ys))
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
              (rb08:cut-intervals (car box) (nth 2 box) spans)
              (setq slices (cons (list (car span) lo (cadr span) hi) slices))))))
      (rb08:fold-strips slices))))
(defun
  rb08:rectangle
  (id box spec theta origin / poly)
  (setq poly (rb08:world (rb08:corners box) (list origin theta)))
  (list id poly (rb08:rbtk:bounds poly) spec theta box origin))
(defun rb08:same-axis (a b) (equal (rb08:rbtk:angle-key a) (rb08:rbtk:angle-key b)))
(defun rb08:shift-box (box offset) (mapcar (quote +) box (append offset offset)))
(defun
  rb08:sketch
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
    (rb08:rbtk:world-point (list x y) origin theta)
    a
    (rb08:rbtk:world-point (list l y) origin theta)
    z
    (rb08:rbtk:world-point (list r y) origin theta)
    depth
    (min 200.0 (* 0.2 across) (* 0.2 net-length))
    width
    (min 50.0 (* 0.14 (min net-length across)))
    readable
    (rb08:rbtk:readable theta)
    side
    (+ readable (/ pi 2.0))
    c
    (rb08:rbtk:world-point (list x b) origin theta)
    d
    (rb08:rbtk:world-point (list x top) origin theta)
    label
    (strcat "附加" face ": %%132" (itoa (car (nth 3 rect))) "@" (rtos (cadr (nth 3 rect)) 2 2))
    length-label
    (rtos net-length 2 0)
    label-box
    (rb08:rb4a:textbox (if (= *rb08-symbol-mode* "TSSD") label (vl-string-subst "OO" "%%132" label)) 1.0 style)
    size
    (min 150.0 (/ (* 0.65 net-length) (- (caadr label-box) (caar label-box))) (* 0.2 across))
    layer-data
    (list
      (rb08:frame (cadr rect) range-layer)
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
        (rb08:rb4a:textbox length-label (* 0.85 size) style)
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
          (rb08:line layer 2 c d)
          (rb08:arrow layer 2 c (- theta (/ pi 2.0)) depth)
          (rb08:arrow layer 2 d (+ theta (/ pi 2.0)) depth)
          (rb08:line layer 3 dim-a dim-left)
          (rb08:line layer 3 dim-right dim-b)
          (rb08:line layer 3 a (polar dim-a (+ side pi) (* 0.3 size)))
          (rb08:line layer 3 z (polar dim-b (+ side pi) (* 0.3 size)))
          (rb08:arrow layer 3 dim-a (+ theta pi) dim-depth)
          (rb08:arrow layer 3 dim-b theta dim-depth)
          (list
            (quote (0 . "CIRCLE"))
            (quote (100 . "AcDbEntity"))
            (cons 8 layer)
            (quote (62 . 2))
            (quote (100 . "AcDbCircle"))
            (cons 10 (append center (quote (0.0))))
            (cons 40 (min (* 0.62 size) (* 0.1 across))))
          (rb08:text layer 7 dim-mid (* 0.85 size) length-label 0.0 style t))
        (rb08:bar-label layer color label-point size label readable style)))
    layer-data))
(defun rb08:span (box axis) (- (nth (+ axis 2) box) (nth axis box)))
(defun
  rb08:subtract-covers
  (poly hits / pairs)
  (setq pairs (mapcar (quote (lambda (p) (list (nth 2 p) (cadr p)))) hits))
  (rb08:outside-caps (list poly) pairs))
(defun
  rb08:text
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
      (cons 41 (rb08:rb4a:width style))
      (cons 50 theta)))
  (if centered (append data (list (quote (72 . 1)) (cons 11 (append point (quote (0.0)))))) data))
(defun rb08:touches-area (a b) (> (rb08:area (rb08:rbt:intersection a b)) 0.01))
(defun
  rb08:union-area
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
      (vl-sort bands (quote rb08:rbtk:less))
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
  rb08:world
  (poly family)
  (mapcar (quote (lambda (point) (rb08:rbtk:world-point point (car family) (cadr family)))) poly))
(defun
  c:rbregularclear
  (/ *error* *rb08-rbtk-last-error* entities e erased result)
  (defun
    *error*
    (message)
    (princ (strcat "\n06清除停止：" (if *rb08-rbtk-last-error* *rb08-rbtk-last-error* message)))
    (princ))
  (setq entities (rb08:made))
  (rb08:rbt:need
    (not (vl-some (quote (lambda (en) (rb08:rbtf:locked (cdr (assoc 8 (rbwf:entget en nil)))))) entities))
    "请先解锁08结果图层。")
  (setq
    result
    (vl-catch-all-apply
      (quote (lambda () (foreach e entities (if (entdel e) (setq erased (cons e erased)) (exit)))))
      nil))
  (if (vl-catch-all-error-p result) (progn (foreach e erased (entdel e)) (rb08:rbt:need nil "清除失败，已恢复旧预览。")))
  (princ (strcat "\n已清除08结果 " (itoa (length erased)) " 个图元。"))
  (princ))
(defun
  rb08:index-layout
  (layout / i)
  (setq i 0)
  (mapcar (quote (lambda (rect) (cons (setq i (1+ i)) (cdr rect)))) layout))
(defun rb08:capacity (rect) (apply (quote rb08:rbtk:bar-area) (nth 3 rect)))
(defun rb08:same-frame (a b) (equal (nth 4 a) (nth 4 b) 1e-09))
(defun
  rb08:neighbors
  (rect index)
  (rb08:rb2:query (mapcar (quote +) (nth 2 rect) (quote (-0.01 -0.01 0.01 0.01))) index))
(defun
  rb08:group
  (seed index / queue seen item peer)
  (setq queue (list seed) seen queue)
  (while
    queue
    (setq item (car queue) queue (cdr queue))
    (foreach
      peer
      (rb08:neighbors item index)
      (if
        (and
          (not (member peer seen))
          (equal (nth 3 seed) (nth 3 peer))
          (rb08:same-frame seed peer)
          (rb08:edge-touch (cadr item) (cadr peer)))
        (setq queue (cons peer queue) seen (cons peer seen)))))
  seen)
(defun
  rb08:envelope
  (group / seed bounds item)
  (setq seed (car group))
  (foreach
    item
    group
    (setq bounds (rb08:rbtk:box-union bounds (rb08:local-box (cadr item) (nth 6 seed) (nth 4 seed)))))
  (rb08:rectangle (car seed) bounds (nth 3 seed) (nth 4 seed) (nth 6 seed)))
(defun
  rb08:try-box
  (trial
    group
    layout
    index
    window
    barriers
    demand-index
    joint
    /
    hits
    box
    occupied
    area
    filled
    item
    local
    out
    part
    parts
    cutter
    replacement
    affected
    audit
    valid)
  (setq
    box
    (nth 5 trial)
    hits
    (vl-remove-if-not
      (quote (lambda (item) (rb08:touches-area (cadr item) (cadr trial))))
      (rb08:rb2:query (nth 2 trial) index)))
  (if
    (and
      (rb08:clear-extension box (list (nth 6 trial) (nth 4 trial)) window barriers)
      (vl-every
        (quote
          (lambda
            (item)
            (or
              (member item group)
              (and
                (rb08:same-frame item trial)
                (if joint (equal (nth 3 item) (nth 3 trial)) (< (rb08:capacity item) (rb08:capacity trial)))))))
        hits))
    (progn
      (foreach
        item
        hits
        (setq local (rb08:local-box (cadr item) (nth 6 trial) (nth 4 trial)))
        (setq
          occupied
          (cons
            (list
              (max (car box) (car local))
              (max (cadr box) (cadr local))
              (min (nth 2 box) (nth 2 local))
              (min (nth 3 box) (nth 3 local)))
            occupied)))
      (setq area (rb08:box-area box) filled (rb08:union-area occupied))
      (if
        (if joint (<= (- area filled) (max 0.01 (* 1e-08 area))) (>= filled (* 0.7 area)))
        (progn
          (setq replacement (list trial) affected (nth 2 trial) valid t)
          (foreach
            item
            hits
            (setq affected (rb08:rbtk:box-union affected (nth 2 item)))
            (if
              (not (member item group))
              (progn
                (setq cutter (rb08:local-box (cadr trial) (nth 6 item) (nth 4 item)))
                (setq parts (rb08:rect-difference (nth 5 item) (list cutter)))
                (if (and joint (cdr parts)) (setq valid nil))
                (foreach
                  part
                  parts
                  (setq
                    replacement
                    (cons (rb08:rectangle 0 part (nth 3 item) (nth 4 item) (nth 6 item)) replacement))))))
          (if
            (and
              valid
              (or (not joint) (< (length replacement) (length hits)))
              (setq
                audit
                (rb08:missing (rb08:rb2:query affected demand-index) (rb08:index-layout replacement) hits))
              (<= (nth 2 audit) 0.01))
            (progn
              (foreach
                item
                layout
                (if (not (or (member item group) (member item hits))) (setq out (cons item out))))
              (rb08:index-layout (append replacement (reverse out))))))))))
(defun
  rb08:consolidate
  (layout window barriers demand-index / index ordered seen seed group element peer next)
  (setq next t)
  (while
    next
    (setq next nil seen nil index (rb08:rbtk:index layout) ordered (vl-sort layout (quote rb08:higher)))
    (foreach
      seed
      ordered
      (if
        (and (null next) (not (member seed seen)))
        (progn
          (setq group (rb08:group seed index) seen (append group seen))
          (if
            (cdr group)
            (setq next (rb08:try-box (rb08:envelope group) group layout index window barriers demand-index t)))
          (if (and next (>= (length next) (length layout))) (setq next nil))
          (if
            (and (null next) (cddr group))
            (foreach
              element
              group
              (if
                (null next)
                (foreach
                  peer
                  (rb08:neighbors element index)
                  (if
                    (and
                      (null next)
                      (< (car element) (car peer))
                      (member peer group)
                      (rb08:edge-touch (cadr element) (cadr peer)))
                    (progn
                      (setq
                        next
                        (rb08:try-box
                          (rb08:envelope (list element peer))
                          (list element peer)
                          layout
                          index
                          window
                          barriers
                          demand-index
                          t))
                      (if (and next (>= (length next) (length layout))) (setq next nil)))))))))))
    (if (and next (< (length next) (length layout))) (setq layout next) (setq next nil)))
  layout)
(defun
  rb08:sliver-limit
  (host)
  (if
    (and (numberp *rb08-sliver-width*) (> *rb08-sliver-width* 0.0))
    *rb08-sliver-width*
    (* 2.0 (cadr (nth 3 host)))))
(defun
  rb08:sliver-box
  (host strip / box other axis across thickness proposal)
  (if
    (and (/= (car host) (car strip)) (rb08:same-frame host strip) (equal (nth 3 host) (nth 3 strip)))
    (progn
      (setq box (nth 5 host) other (rb08:local-box (cadr strip) (nth 6 host) (nth 4 host)))
      (foreach
        axis
        (quote (1 0))
        (setq across (- 1 axis) thickness (rb08:span other axis))
        (if
          (and
            (null proposal)
            (> thickness 0.01)
            (<=
              thickness
              (if
                (= axis 0)
                (if (numberp *rbwf-direction-limit*) *rbwf-direction-limit* 3000.0)
                (rb08:sliver-limit host)))
            (>= (nth across other) (- (nth across box) 1e-06))
            (<= (nth (+ across 2) other) (+ (nth (+ across 2) box) 1e-06))
            (or
              (equal (nth axis other) (nth (+ axis 2) box) 1e-06)
              (equal (nth (+ axis 2) other) (nth axis box) 1e-06)))
          (setq
            proposal
            (rb08:rectangle (car host) (rb08:rbtk:box-union box other) (nth 3 host) (nth 4 host) (nth 6 host)))))
      proposal)))
(defun
  rb08:absorb-slivers
  (layout window barriers demand-index / next count index host peer trial)
  (setq next t count 0)
  (while
    next
    (setq next nil index (rb08:rbtk:index layout))
    (foreach
      host
      layout
      (if
        (null next)
        (foreach
          peer
          (rb08:neighbors host index)
          (if
            (and (null next) (setq trial (rb08:sliver-box host peer)))
            (setq next (rb08:try-box trial (list host peer) layout index window barriers demand-index t))))))
    (if next (setq layout next count (1+ count))))
  (list layout count))
(defun
  rb08:align-box
  (rect high / box other axis edge low high-edge old val delta out)
  (if
    (and (rb08:same-frame rect high) (> (rb08:capacity high) (rb08:capacity rect)))
    (progn
      (setq box (nth 5 rect) other (rb08:local-box (cadr high) (nth 6 rect) (nth 4 rect)))
      (foreach
        axis
        (quote (1 0))
        (setq edge (- 1 axis) low edge high-edge (+ 2 edge))
        (if
          (and
            (null out)
            (> (rb08:overlap box other edge) 0.01)
            (or
              (equal (nth axis box) (nth (+ axis 2) other) 1e-06)
              (equal (nth axis other) (nth (+ axis 2) box) 1e-06)))
          (foreach
            old
            (list low high-edge)
            (if
              (and
                (null out)
                (equal (nth (if (= old low) high-edge low) box) (nth (if (= old low) high-edge low) other) 1e-06)
                (setq val (nth old other))
                (> (setq delta (* (if (= old low) -1.0 1.0) (- val (nth old box)))) 0.01)
                (<= delta (cadr (nth 3 rect))))
              (setq
                out
                (rb08:rectangle
                  (car rect)
                  (if
                    (= old 0)
                    (cons val (cdr box))
                    (if
                      (= old 1)
                      (list (car box) val (nth 2 box) (nth 3 box))
                      (if
                        (= old 2)
                        (list (car box) (cadr box) val (nth 3 box))
                        (list (car box) (cadr box) (nth 2 box) val))))
                  (nth 3 rect)
                  (nth 4 rect)
                  (nth 6 rect)))))))
      out)))
(defun
  rb08:align-layout
  (layout window barriers demand-index / anchors high peer index trial next count)
  (setq anchors (vl-sort layout (quote rb08:higher)) count 0)
  (foreach
    high
    anchors
    (if
      (member (cdr high) (mapcar (quote cdr) layout))
      (progn
        (setq index (rb08:rbtk:index layout) next nil)
        (foreach
          peer
          (rb08:neighbors (cons -1 (cdr high)) index)
          (if
            (and (null next) (setq trial (rb08:align-box peer high)))
            (setq next (rb08:try-box trial (list peer) layout index window barriers demand-index nil))))
        (if next (setq layout next count (1+ count))))))
  (list layout count))
(defun
  rb08:regularize
  (base demand window barriers / layout joint aligned joined audit demand-index)
  (setq
    demand-index
    (rb08:rbtk:index (rb08:index-layout demand))
    layout
    (rb08:consolidate (rb08:index-layout base) window barriers demand-index)
    joint
    (rb08:absorb-slivers layout window barriers demand-index)
    aligned
    (rb08:align-layout (car joint) window barriers demand-index)
    joined
    (rb08:join-results (car aligned))
    audit
    (rb08:missing demand joined base))
  (setq layout (if (<= (nth 2 audit) 0.01) joined (car aligned)) audit (rb08:missing demand layout base))
  (if
    (> (nth 2 audit) 0.01)
    (progn (princ "\n复核发现新增覆盖缺口，沿用07范围。") (list base 0 0))
    (list layout (cadr aligned) (cadr joint))))
(defun rb08:poly (data) (mapcar (quote cdr) (vl-remove-if-not (quote (lambda (pair) (= (car pair) 10))) data)))
(defun
  rb08:source-rect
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
        (rb08:rbtk:axis-angle (atan (cadr axis) (car axis)))
        bounds
        (rb08:local-box polygon (car polygon) theta))
      (if
        (equal (rb08:area polygon) (rb08:box-area bounds) (max 0.01 (* 1e-08 (rb08:area polygon))))
        (list
          (rb08:rectangle 0 bounds (list (cdr (nth 2 info)) (cdr (nth 3 info))) theta (car polygon))
          (cdr (nth 5 info)))))))
(defun
  rb08:world-window
  (window)
  (mapcar
    (quote (lambda (p / world) (setq world (trans (append p (quote (0.0))) 1 0)) (list (car world) (cadr world))))
    (rb08:corners window)))
(defun
  rb08:read-layout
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
    (rb08:world-window window)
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
        (setq polygon (rb08:poly data))
        (rb08:touches-area polygon view))
      (progn
        (rb08:rbt:need
          (vl-every (quote (lambda (p) (rb08:inside-window (list nil nil p) window))) polygon)
          (strcat "选框切到" suffix "矩形，请完整框住要整理的范围。"))
        (rb08:rbt:need
          (setq source (rb08:source-rect data polygon stage))
          (strcat "框内有旧版" suffix "范围框，请用新版" suffix "重新生成一次。"))
        (setq
          tag
          (substr layer 1 (- (strlen layer) 6))
          settings
          (list (cons (quote text-layer) (cadr source)) (cons (quote spacing) (cadr (nth 3 (car source))))))
        (rb08:rbt:need
          (or (null prefix) (and (= prefix tag) (equal settings frame)))
          (strcat "框内有多组" suffix "结果，请按同一筋向、板面和参数分别框选。"))
        (setq prefix tag frame settings base (cons (car source) base)))))
  (rb08:rbt:need base (strcat "框内没有识别到" suffix "范围框，请框选新版" suffix "结果。"))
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
        ((and (= type "LWPOLYLINE") (setq polygon (rb08:poly data)) (rb08:touches-area polygon view))
          (setq barriers (cons polygon barriers))
          (if
            (= layer (strcat prefix "-PROTECT"))
            (setq protections (cons polygon protections))
            (setq notes (cons data notes))))
        ((and
            (member type (quote ("TEXT" "CIRCLE")))
            (rb08:inside-window (list nil nil (list (cadr (assoc 10 data)) (caddr (assoc 10 data)))) window))
          (if (= type "CIRCLE") (setq uncertain t))
          (setq notes (cons data notes))))))
  (list base prefix frame notes barriers uncertain protections))
(defun
  rbwf08:entry
  (/
    *error*
    *rb08-rbtk-last-error*
    *rb08-symbol-mode*
    *rb08-sliver-width*
    a
    b
    window
    stored
    base
    tag
    grid
    demand
    data
    layout
    layer
    range-layer
    protection-layer
    color
    face
    style
    rect
    note
    geometry
    old)
  (defun
    *error*
    (message)
    (princ (strcat "\n08停止：" (if *rb08-rbtk-last-error* *rb08-rbtk-last-error* message)))
    (princ))
  (rb08:rbt:need (> (getvar "CVPORT") 1) "请在模型空间使用。")
  (rb08:rbt:need (setq a (rbwf:getpoint "\n框选07整图复查结果，第一个角点：")) "已取消。")
  (rb08:rbt:need (setq b (rbwf:getcorner a "\n对角点：")) "已取消。")
  (setq window (rb08:rbtk:bounds (list a b)))
  (rb08:rbt:need (> (rb08:box-area window) 0.0) "请框出有面积的范围。")
  (setq
    stored
    (rb08:read-layout window "RB07")
    base
    (car stored)
    tag
    (cadr stored)
    grid
    (rb08:read-grid window (nth 2 stored)))
  (rb08:rbt:need grid "框内没有识别到01逐格需求，请保留与07对应的01图层供08核对。")
  (setq
    layer
    (strcat "RB08" (substr tag 5))
    range-layer
    (strcat layer "-RANGE")
    protection-layer
    (strcat layer "-PROTECT")
    color
    (if (= (substr tag 6 1) "X") 1 3)
    face
    (substr tag 8 1))
  (foreach
    old
    (rb08:made)
    (setq data (rbwf:entget old nil))
    (if
      (and (= (cdr (assoc 8 data)) range-layer) (rb08:touches-area (rb08:poly data) (rb08:world-window window)))
      (rb08:rbt:need nil "框内已有同组08结果，请先用RBREGULARCLEAR清除旧08结果。")))
  (setq *rb08-sliver-width* (* 2.0 (cdr (assoc (quote spacing) (nth 2 stored)))))
  (initget 6)
  (if
    (setq a (rbwf:getreal (strcat "\n收薄框厚度阈值(mm)<" (rtos *rb08-sliver-width* 2 3) ">：")))
    (setq *rb08-sliver-width* a))
  (setq demand (vl-remove-if-not (quote (lambda (row) (eq (nth 5 row) (quote demand)))) grid))
  (princ (strcat "\n已从07图层读取 " (itoa (length base)) " 块，正在按规格规整。"))
  (setq
    layout
    (if
      (nth 5 stored)
      (progn (princ "\n仍有未落格数字，沿用07范围。") (list base 0 0))
      (rb08:regularize base demand window (rb08:polygon-index (nth 4 stored)))))
  (rb08:rbt:need
    (and (rb08:rbtio:ensure-layer layer color) (rb08:rbtio:ensure-layer range-layer color))
    "无法建立08结果图层。")
  (setq style (rb08:font nil))
  (foreach
    rect
    (car layout)
    (setq geometry (append (rb08:output-rect rect layer range-layer color face style (nth 2 stored)) geometry)))
  (foreach
    note
    (nth 3 stored)
    (setq layer (strcat "RB08" (substr (cdr (assoc 8 note)) 5)))
    (rb08:rbt:need (rb08:rbtio:ensure-layer layer (if (wcmatch layer "*-LIMIT") 6 30)) "无法建立08待核图层。")
    (setq
      data
      (vl-remove-if (quote (lambda (pair) (member (car pair) (quote (-1 5 330 -3 67 410))))) note)
      geometry
      (cons (subst (cons 8 layer) (assoc 8 data) data) geometry)))
  (if
    (nth 6 stored)
    (progn
      (rb08:rbt:need (rb08:rbtio:ensure-layer protection-layer 30) "无法建立08保护图层。")
      (foreach
        rect
        (nth 6 stored)
        (setq geometry (cons (append (rb08:frame rect protection-layer) (quote ((60 . 1)))) geometry)))))
  (rb08:draw geometry)
  (princ
    (strcat
      "\n08结果 "
      (itoa (length (car layout)))
      " 块，原07为 "
      (itoa (length base))
      " 块，钢筋范围长度阈值 "
      (rtos *rb08-sliver-width* 2 3)
      " mm，联动收薄框 "
      (itoa (caddr layout))
      " 处，边线拉齐 "
      (itoa (cadr layout))
      " 处。RBREGULARCLEAR清除08结果。"))
  (princ))
(defun
  rb08:step-patterns
  ()
  (quote
    (("01" . "RBISLAND-*,RBCELL-*")
      ("02" . "RBZONE-*")
      ("03" . "RBMERGE-*")
      ("04" . "RBRECT-*")
      ("05" . "RB05-*")
      ("06" . "RB06-*")
      ("07" . "RB07-*")
      ("08" . "RB08-*"))))
(defun
  rb08:view-steps
  (input / pos part steps item valid)
  (setq valid t)
  (while
    (and input valid)
    (setq
      pos
      (vl-string-search "+" input)
      part
      (vl-string-trim " " (if pos (substr input 1 pos) input))
      input
      (if pos (substr input (+ pos 2))))
    (if (= part "04.1") (setq part "04"))
    (if (and (= (strlen part) 1) (wcmatch part "[1-8]")) (setq part (strcat "0" part)))
    (if (assoc part (rb08:step-patterns)) (setq steps (cons part steps)) (setq valid nil)))
  (if valid (reverse steps)))
(defun
  rb08:existing-steps
  (/ out item)
  (foreach
    item
    (rb08:step-patterns)
    (if (rbwf:ssget "_X" (list (cons 8 (cdr item)) (quote (410 . "Model")))) (setq out (cons (car item) out))))
  out)
(defun
  rb08:show-steps
  (steps / row name item show pattern color flags data oldcolor oldflags)
  (setq row (tblnext "LAYER" t))
  (while
    row
    (setq
      name
      (cdr (assoc 2 row))
      pattern
      (strcase name)
      item
      (vl-some (quote (lambda (entry) (if (wcmatch pattern (cdr entry)) entry))) (rb08:step-patterns)))
    (if
      item
      (progn
        (setq
          show
          (member (car item) steps)
          data
          (rbwf:entget (tblobjname "LAYER" name) nil)
          oldcolor
          (cdr (assoc 62 data))
          oldflags
          (cdr (assoc 70 data))
          color
          (if show (abs oldcolor) (- (abs oldcolor)))
          flags
          (if show (logand oldflags -2) oldflags))
        (if (and (not show) (= (strcase (getvar "CLAYER")) pattern)) (setvar "CLAYER" "0"))
        (if
          (or (/= color oldcolor) (/= flags oldflags))
          (rb08:rbt:need
            (rbwf:entmod (subst (cons 70 flags) (assoc 70 data) (subst (cons 62 color) (assoc 62 data) data)))
            (strcat "无法切换图层 " name "。")))))
    (setq row (tblnext "LAYER"))))
(princ "\n已加载08矩形规整。命令 RBREGULAR，查看步骤 RBVIEW。")
(princ)
(defun c:rbregular () (rbwf:run "08" 'rbwf08:entry))
(princ "\n第08步已加载，共用本组条件，已修复中文条件保存。RBVIEW查看，RBSTEPSET重设阈值。")
(princ)