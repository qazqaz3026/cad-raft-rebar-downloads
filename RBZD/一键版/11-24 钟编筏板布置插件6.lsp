; 11-24 钟编筏板布置插件6 / standalone trial / 2026-11-24
; Input stage SHA256:
; 01: 2e590f588f5c28bc365175e0da04e8818b1a2ac9b051d65869e6a60133a17ca1
; 02: a9a5501c08efed1dcab0f2a139ed866490023bd6df07d2296d5403d90982274e
; 03: 9f4b14c2f91ae2ea51c27753cce9ff4985ada45c49d3acfef97ec68e55b3c320
; 04.1: 66225b5f9550627e9556277d98fc1f4692309325ace45a008617c7c58ca0710a
; 05: cf60889c51f33c10b6fb8cda72d1360ff4208a7cef010f16ce5ea60c9d0cb17f
; 06: 19b7f22b3be2c5d24d2562c4c569a84c321979256658788ef593699c3b177346
; 07: 7c35bb5c4fe1514e1ed6237d121c26a4d58950c1e1f8d30ad51e00efc093a59c
; 08: 0a8a9f1be5b0904112491c6234642ed47d618a7f7b1f485fdc29aa068b70375a
; 08.1: a39e925e3af46bfdb698efb8dc952143e74a98c53d1d04d6ba741e6cce677b74
; 08.2: 56dc24ff546be0887af0bc11db9803b3b3a2cabc190cee3f12759aeae3cec8ed
; 09: 4cee73d986d76bda208a239ed4889d64f697b182d992469f6a5cef567fa49015
(setq *r20-rbcell-rbtk-config* (quote ((diameters . (8 10 12 14 16 18 20 22 25 28 32)))))

(setq *r20-rbzone-rbtk-config* (quote ((diameters . (8 10 12 14 16 18 20 22 25 28 32)))))

(setq *r20-rb03-rbtk-config* (quote ((diameters . (8 10 12 14 16 18 20 22 25 28 32)))))

(defun r20-rbwf:default (value fallback) (if value value fallback))

(defun r20-rbwf:get (key row) (cdr (assoc key row)))

(defun r20-rbwf:put (key value row / pair)
  (setq pair (assoc key row))
  (if pair (subst (cons key value) pair row) (cons (cons key value) row)))

(defun r20-rbwf:set (key value)
  (setq *r20-rbwf-group* (r20-rbwf:put key value *r20-rbwf-group*) *r20-rbwf-saved* nil)
  value)

(defun r20-rbwf:split (text separator / at out)
  (while (setq at (vl-string-search separator text))
    (setq out (cons (substr text 1 at) out) text (substr text (+ at 2))))
  (reverse (cons text out)))

(defun r20-rbwf:starts (value prefix)
  (= (substr value 1 (strlen prefix)) prefix))

(defun r20-rbwf:stage (token)
  (cdr (assoc token '(("RB01" . "01") ("RB02" . "02") ("RB03" . "03")
    ("RB04.1" . "04.1") ("RB05" . "05") ("RB06" . "06") ("RB07" . "07")
    ("RB08" . "08") ("RB08.1" . "08.1") ("RB081" . "08.1")
    ("RB08.2" . "08.2") ("RB082" . "08.2") ("RB09" . "09")))))

(defun r20-rbwf:join (items separator / result item)
  (foreach item items
    (setq result (if result (strcat result separator item) item)))
  result)

(defun r20-rbwf:parse-layer (layer / parts stage role legacy axis face)
  (if layer
    (progn
      (setq layer (strcase layer) parts (r20-rbwf:split layer "-") stage (r20-rbwf:stage (car parts)))
      (cond
        ((and stage (member (cadr parts) '("X" "Y")) (member (caddr parts) '("B" "T")))
          (setq axis (cadr parts) face (caddr parts)
                role (r20-rbwf:default (r20-rbwf:join (cdddr parts) "-") "DRAW")))
        ((r20-rbwf:starts layer "RBCELL-") (setq stage "01" role (substr layer 8)))
        ((r20-rbwf:starts layer "RBISLAND-")
          (setq stage "01" role (if (= layer "RBISLAND-OUTLINE") "ISLAND" "ISLAND-CHECK")))
        ((= layer "RBZONE-PREVIEW") (setq stage "02" role "RANGE"))
        ((= layer "RBZONE-CHECK") (setq stage "02" role "CHECK"))
        ((= layer "RBMERGE-PREVIEW") (setq stage "03" role "RANGE"))
        ((r20-rbwf:starts layer "RBRECT-P-")
          (setq stage "04.1" role (cdr (assoc (substr layer 10)
            '(("RANGE" . "RANGE") ("REVIEW" . "CHECK") ("UNSIZED" . "UNSIZED"))))))
        ((r20-rbwf:starts layer "RBRECT-A-") (setq stage "04.1" role (strcat "A-" (substr layer 10)))))
      (if (and stage role)
        (progn
          (setq legacy
            (cond ((= stage "01") (strcat "RBCELL-" role))
              ((= stage "02") (if (= role "RANGE") "RBZONE-PREVIEW" "RBZONE-CHECK"))
              ((= stage "03") "RBMERGE-PREVIEW")
              ((= stage "04.1")
                (cond ((= role "CHECK") "RBRECT-P-REVIEW")
                  ((r20-rbwf:starts role "A-") (strcat "RBRECT-" role))
                  (T (strcat "RBRECT-P-" role))))
              (T (strcat (cond ((= stage "08.1") "RB081") ((= stage "08.2") "RB082") (T (strcat "RB" stage)))
                     "-" axis "-" face (if (= role "DRAW") "" (strcat "-" role))))))
          (list stage axis face role legacy))))))

(defun r20-rbwf:legacy (layer / info)
  (if (setq info (r20-rbwf:parse-layer layer)) (nth 4 info) layer))

(defun r20-rbwf:canonical (layer / info axis face)
  (if (setq info (r20-rbwf:parse-layer layer))
    (progn
      (setq axis (r20-rbwf:default (cadr info) (r20-rbwf:get 'axis *r20-rbwf-group*))
            face (r20-rbwf:default (caddr info) (r20-rbwf:get 'face *r20-rbwf-group*)))
      (if (and axis face)
        (strcat "RB" (car info) "-" axis "-" face "-"
          (if (and (= (car info) "09") (member (nth 3 info) '("BAR" "ARROW" "TEXT")))
            "DRAW" (nth 3 info))) layer))
    layer))

(defun r20-rbwf:mask (pattern / piece out extra)
  (foreach piece (r20-rbwf:split pattern ",")
    (setq out (cons piece out)
      extra
        (cond
          ((r20-rbwf:starts piece "RBCELL-") (strcat "RB01-?-?-" (substr piece 8)))
          ((r20-rbwf:starts piece "RBISLAND-") "RB01-?-?-ISLAND*")
          ((= piece "RBZONE-PREVIEW") "RB02-?-?-RANGE")
          ((= piece "RBZONE-CHECK") "RB02-?-?-CHECK")
          ((r20-rbwf:starts piece "RBZONE-") "RB02-?-?-*")
          ((r20-rbwf:starts piece "RBMERGE-") "RB03-?-?-*")
          ((r20-rbwf:starts piece "RBRECT-") "RB04.1-?-?-*")
          ((r20-rbwf:starts piece "RB081-") (strcat "RB08.1-" (substr piece 7)))
          ((r20-rbwf:starts piece "RB082-") (strcat "RB08.2-" (substr piece 7)))))
    (if extra (setq out (cons extra out))))
  (r20-rbwf:join (reverse out) ","))

(defun r20-rbwf:app (data name)
  (cdr (assoc name (cdr (assoc -3 data)))))

(defun r20-rbwf:owner (entity / info)
  (setq info (r20-rbwf:app (entget entity '("RBWF")) "RBWF"))
  (if (= (cdr (car info)) "STEP-WORKFLOW-1") (cdr (cadr info))))

(defun r20-rbwf:bounds (points / first bounds point)
  (setq first (car points) bounds (list (car first) (cadr first) (car first) (cadr first)))
  (foreach point (cdr points)
    (setq bounds (list (min (car bounds) (car point)) (min (cadr bounds) (cadr point))
      (max (caddr bounds) (car point)) (max (cadddr bounds) (cadr point)))))
  bounds)

(defun r20-rbwf:entity-box (data / points point pair)
  (if (= (cdr (assoc 0 data)) "LWPOLYLINE")
    (progn
      (foreach pair data (if (= (car pair) 10) (setq points (cons (cdr pair) points))))
      (if points (r20-rbwf:bounds points)))
    (if (setq point (cdr (assoc 10 data))) (r20-rbwf:bounds (list point)))))

(defun r20-rbwf:overlap (a b)
  (and a b
    (< (max (car a) (car b)) (- (min (caddr a) (caddr b)) 1e-6))
    (< (max (cadr a) (cadr b)) (- (min (cadddr a) (cadddr b)) 1e-6))))

(defun r20-rbwf:contains (outer inner)
  (and outer inner (<= (car outer) (+ (car inner) 1e-6))
    (<= (cadr outer) (+ (cadr inner) 1e-6))
    (>= (caddr outer) (- (caddr inner) 1e-6))
    (>= (cadddr outer) (- (cadddr inner) 1e-6))))

(defun r20-rbwf:dictionary (/ entry child)
  (if (setq entry (dictsearch (namedobjdict) "RBWF_SETTINGS_V1"))
    (cdr (assoc -1 entry))
    (if (setq child (entmakex '((0 . "DICTIONARY") (100 . "AcDbDictionary"))))
      (dictadd (namedobjdict) "RBWF_SETTINGS_V1" child))))

(defun r20-rbwf:read-group (id / entry text row result)
  (if (setq entry (dictsearch (r20-rbwf:dictionary) id))
    (progn
      (foreach row entry (if (= (car row) 1) (setq text (strcat (if text text "") (cdr row)))))
      (if text
        (progn
          (setq result (vl-catch-all-apply 'read (list text)))
          (if (and (not (vl-catch-all-error-p result)) (listp result)
                   (= (r20-rbwf:get 'id result) id) (= (r20-rbwf:get 'version result) 1))
            result))))))

(defun r20-rbwf:storage-chunk-length (text limit / engine page cursor width byte cut size)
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

(defun r20-rbwf:save-group (/ text payload entity old dictionary chunk-length)
  (if (and *r20-rbwf-group* (not *r20-rbwf-saved*))
    (progn
      (setq dictionary (r20-rbwf:dictionary) text (vl-prin1-to-string *r20-rbwf-group*))
      (while (> (strlen text) 240)
        (setq chunk-length (r20-rbwf:storage-chunk-length text 240)
          payload (cons (cons 1 (substr text 1 chunk-length)) payload)
          text (substr text (1+ chunk-length))))
      (setq payload (reverse (cons (cons 1 text) payload))
            entity (entmakex (append '((0 . "XRECORD") (100 . "AcDbXrecord") (280 . 1)) payload)))
      (if entity
        (progn
          (setq old (dictremove dictionary (r20-rbwf:get 'id *r20-rbwf-group*)))
          (if (dictadd dictionary (r20-rbwf:get 'id *r20-rbwf-group*) entity)
            (progn (if old (entdel old)) (setq *r20-rbwf-saved* T))
            (progn (if old (dictadd dictionary (r20-rbwf:get 'id *r20-rbwf-group*) old))
              (entdel entity)))))
      (if (not *r20-rbwf-saved*) (progn (princ "\n无法保存本组条件，本次停止。") (exit)))))
  *r20-rbwf-saved*)

(defun r20-rbwf:new-id (/ i dictionary)
  (setq dictionary (r20-rbwf:dictionary) i 1)
  (while (dictsearch dictionary (strcat "GROUP_" (itoa i))) (setq i (1+ i)))
  (strcat "GROUP_" (itoa i)))

(defun r20-rbwf:scan (window stages / ss i entity data info rows patterns step)
  (foreach step stages (setq patterns (cons (cdr (assoc step (r20-rbwf:view-patterns))) patterns)))
  (setq ss (ssget "_X" (list '(0 . "LWPOLYLINE") '(410 . "Model")
    (cons 8 (r20-rbwf:join patterns ",")))) i 0)
  (repeat (if ss (sslength ss) 0)
    (setq entity (ssname ss i) i (1+ i) data (entget entity '("*"))
          info (r20-rbwf:parse-layer (cdr (assoc 8 data))))
    (if (and info (or (null *r20-rbwf-group*) (r20-rbwf:eligible entity))
             (member (car info) stages) (r20-rbwf:overlap window (r20-rbwf:entity-box data))
             (or (member (nth 3 info) '("RANGE" "DEMAND" "CHECK")) (= (car info) "04.1")))
      (setq rows (cons (list entity data info (r20-rbwf:owner entity)) rows))))
  rows)

(defun r20-rbwf:source-stages (step)
  (cdr (assoc step '(("01" "01") ("02" "01") ("03" "02")
    ("04.1" "03") ("05" "04.1" "03") ("06" "05" "04.1" "03")
    ("07" "06" "05" "03") ("08" "07") ("08.1" "08")
    ("08.2" "08.1" "08") ("09" "08.2" "08.1" "08")))))

(defun r20-rbwf:preferred-rows (rows stages / stage selected)
  (foreach stage stages
    (if (null selected)
      (setq selected (vl-remove-if-not '(lambda (row) (= (caaddr row) stage)) rows))))
  selected)

(defun r20-rbwf:legacy-settings (rows / row info app stage result spacing source direction)
  (foreach row rows
    (setq stage (caaddr row)
          app (r20-rbwf:app (cadr row) (cond ((= stage "01") "RBCELL")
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

(defun r20-rbwf:matching-old-group (window known axis face / dictionary row key group found)
  (setq dictionary (r20-rbwf:dictionary) row (dictnext dictionary T))
  (while row
    (setq key (cdr (assoc 3 row)) row (dictnext dictionary))
    (if (and key (setq group (r20-rbwf:read-group key))
             (r20-rbwf:contains (r20-rbwf:get 'window group) window)
             (or (null axis) (= axis (r20-rbwf:get 'axis group)))
             (or (null face) (= face (r20-rbwf:get 'face group)))
             (or (null (r20-rbwf:get 'text-layer known))
               (= (strcase (r20-rbwf:get 'text-layer known)) (strcase (r20-rbwf:default (r20-rbwf:get 'text-layer group) "")))))
      (setq found (cons group found))))
  (if (= (length found) 1) (car found)))

(defun r20-rbwf:prepare (step a b / points stages rows row owner owners axes faces info known group guess)
  (setq points (mapcar '(lambda (point) (trans (append point '(0.0)) 1 0))
    (list (list (car a) (cadr a)) (list (car a) (cadr b))
          (list (car b) (cadr a)) (list (car b) (cadr b))))
    *r20-rbwf-window* (r20-rbwf:bounds points)
    stages (r20-rbwf:source-stages step)
    rows (r20-rbwf:preferred-rows (r20-rbwf:scan *r20-rbwf-window* stages) stages))
  (foreach row rows
    (if (and (setq owner (nth 3 row)) (not (member owner owners))) (setq owners (cons owner owners)))
    (setq info (caddr row))
    (if (and (cadr info) (not (member (cadr info) axes))) (setq axes (cons (cadr info) axes)))
    (if (and (caddr info) (not (member (caddr info) faces))) (setq faces (cons (caddr info) faces))))
  (if (or (> (length owners) 1) (> (length axes) 1) (> (length faces) 1))
    (progn (princ "\n框内包含多组计算图、筋向或板面，请按一组结果分别框选。") (exit)))
  (setq known (r20-rbwf:legacy-settings rows))
  (if (null known)
    (setq known (r20-rbwf:legacy-settings (r20-rbwf:scan *r20-rbwf-window* '("01")))))
  (setq group (if owners (r20-rbwf:read-group (car owners))
                (r20-rbwf:matching-old-group *r20-rbwf-window* known (car axes) (car faces))))
  (if (and owners (null group))
    (progn (princ "\n本组条件记录缺失，请对照原计算图重新建立本组数据。") (exit)))
  (if (and group (/= step "01") (numberp (r20-rbwf:get 'spacing known))
           (numberp (r20-rbwf:get 'spacing group))
           (not (equal (r20-rbwf:get 'spacing known) (r20-rbwf:get 'spacing group) 1e-8)))
    (progn (princ "\n本组间距已重设，上游结果仍是旧间距，请重新生成对应上游步骤。") (exit)))
  (setq *r20-rbwf-group* (r20-rbwf:default group
    (list (cons 'id (r20-rbwf:new-id)) '(version . 1) (cons 'window *r20-rbwf-window*))))
  (foreach info known (r20-rbwf:set (car info) (cdr info)))
  (if (car axes) (r20-rbwf:set 'axis (car axes)))
  (if (car faces) (r20-rbwf:set 'face (car faces)))
  (if (null (r20-rbwf:get 'axis *r20-rbwf-group*))
    (progn
      (setq guess (r20-rbwf:get 'direction known)
            guess (if (and guess (< (abs (car guess)) (abs (cadr guess)))) "Y" "X"))
      (initget "X Y")
      (r20-rbwf:set 'axis (r20-rbwf:default (getkword (strcat "\n本组计算图筋向 [X红/Y绿]<" guess ">：")) guess))))
  (if (null (r20-rbwf:get 'face *r20-rbwf-group*))
    (progn (initget "B T") (r20-rbwf:set 'face (r20-rbwf:default (getkword "\n本组板面 [B底/T顶]<B>：") "B"))))
  (princ (strcat "\n本组 " (r20-rbwf:get 'axis *r20-rbwf-group*) "-" (r20-rbwf:get 'face *r20-rbwf-group*)
    "，后续分步沿用本组条件。"))
  *r20-rbwf-group*)

(defun r20-rbwf:eligible (entity / owner info)
  (setq owner (r20-rbwf:owner entity)
        info (r20-rbwf:parse-layer (cdr (assoc 8 (entget entity)))))
  (or (null *r20-rbwf-group*) (null info)
    (if owner (= owner (r20-rbwf:get 'id *r20-rbwf-group*))
      (and (or (null (cadr info)) (= (cadr info) (r20-rbwf:get 'axis *r20-rbwf-group*)))
           (or (null (caddr info)) (= (caddr info) (r20-rbwf:get 'face *r20-rbwf-group*)))))))

(defun r20-rbwf:ssget (mode filters / native pair output i entity result)
  (foreach pair filters
    (setq native (cons (if (= (car pair) 8) (cons 8 (r20-rbwf:mask (cdr pair))) pair) native)))
  (setq native (ssget mode (reverse native)) i 0)
  (repeat (if native (sslength native) 0)
    (setq entity (ssname native i) i (1+ i))
    (if (r20-rbwf:eligible entity)
      (progn (if (null result) (setq result (ssadd))) (ssadd entity result))))
  result)

(defun r20-rbwf:entget (entity apps / data layer)
  (setq data (if apps (entget entity apps) (entget entity)) layer (assoc 8 data))
  (if (and layer *r20-rbwf-group*) (subst (cons 8 (r20-rbwf:legacy (cdr layer))) layer data) data))

(defun r20-rbwf:table-name (type name)
  (if (= (strcase type) "LAYER") (r20-rbwf:canonical name) name))

(defun r20-rbwf:tblsearch (type name / data row fallback)
  (setq data (tblsearch type (r20-rbwf:table-name type name)))
  (if (and (null data)
           (or (/= (strcase type) "LAYER") (null *r20-rbwf-group*)
               (= name (r20-rbwf:table-name type name))))
    (setq data (tblsearch type name)))
  (if (and (null data) (= (strcase type) "LAYER") (null *r20-rbwf-group*))
    (progn
      (setq row (tblnext "LAYER" T))
      (while row
        (if (= (strcase name) (r20-rbwf:legacy (cdr (assoc 2 row))))
          (if (/= 0 (logand 4 (cdr (assoc 70 row)))) (setq data row) (setq fallback row)))
        (setq row (tblnext "LAYER")))
      (if (null data) (setq data fallback))))
  data)

(defun r20-rbwf:rewrite-dxf (data / pair name)
  (if (= (cdr (assoc 0 data)) "LAYER")
    (progn (setq pair (assoc 2 data)) (subst (cons 2 (r20-rbwf:canonical (cdr pair))) pair data))
    (if (setq pair (assoc 8 data))
      (subst (cons 8 (r20-rbwf:canonical (cdr pair))) pair data) data)))

(defun r20-rbwf:entmake (data / layer info stamp existing made)
  (setq data (r20-rbwf:rewrite-dxf data) layer (cdr (assoc 8 data)) info (r20-rbwf:parse-layer layer))
  (if (and info *r20-rbwf-group*)
    (progn
      (r20-rbwf:save-group)
      (if (not (tblsearch "APPID" "RBWF")) (regapp "RBWF"))
      (setq stamp (list "RBWF" '(1000 . "STEP-WORKFLOW-1")
        (cons 1000 (r20-rbwf:get 'id *r20-rbwf-group*)) (cons 1000 *r20-rbwf-step*))
        existing (assoc -3 data))
      (setq data (if existing
        (subst (append existing (list stamp)) existing data)
        (append data (list (list -3 stamp)))))))
  (setq made (entmake data))
  (if (and made info) (setq *r20-rbwf-created* (cons (entlast) *r20-rbwf-created*)))
  made)

(defun r20-rbwf:entmod (data)
  (entmod (r20-rbwf:rewrite-dxf data)))

(defun r20-rbwf:handoff-key (name)
  (if (and *r20-rbwf-group* (member name '("RBZONE_STEP2_V1" "RBMERGE_STEP3_V1")))
    (strcat name "_" (r20-rbwf:get 'id *r20-rbwf-group*)) name))

(defun r20-rbwf:dictsearch (dict name / data anchor handle values)
  (setq data (dictsearch dict (r20-rbwf:handoff-key name)))
  (if (and (null data) (/= name (r20-rbwf:handoff-key name)) (setq data (dictsearch dict name)))
    (progn
      (setq values (vl-remove-if-not '(lambda (pair) (= (car pair) 1)) data)
            handle (cdr (cadr values)) anchor (if (= (type handle) 'STR) (handent handle)))
      (if (or (null anchor) (not (r20-rbwf:eligible anchor))
              (not (r20-rbwf:overlap (r20-rbwf:entity-box (entget anchor)) *r20-rbwf-window*)))
        (setq data nil))))
  data)

(defun r20-rbwf:dictremove (dict name) (dictremove dict (r20-rbwf:handoff-key name)))

(defun r20-rbwf:dictadd (dict name entity) (dictadd dict (r20-rbwf:handoff-key name) entity))

(defun r20-rbwf:getpoint (prompt)
  (if *r20-rbwf-first-point*
    (progn (setq *r20-rbwf-first-point* nil) *r20-rbwf-a*) (getpoint prompt)))

(defun r20-rbwf:getcorner (a prompt)
  (if *r20-rbwf-second-point*
    (progn (setq *r20-rbwf-second-point* nil) *r20-rbwf-b*) (getcorner a prompt)))

(defun r20-rbwf:getkword (prompt / answer)
  (setq answer
    (cond ((vl-string-search "本次计算书筋向" prompt) (r20-rbwf:get 'axis *r20-rbwf-group*))
      ((vl-string-search "标注板面" prompt) (r20-rbwf:get 'face *r20-rbwf-group*))))
  (if answer (progn (initget 0) answer) (getkword prompt)))

(defun r20-rbwf:threshold (key label default force / value)
  (setq value (r20-rbwf:get key *r20-rbwf-group*))
  (if (or force (null value))
    (progn
      (initget 6)
      (setq value (r20-rbwf:default (getreal (strcat "\n" label "(mm)<"
            (rtos (if value value default) 2 3) ">：")) (r20-rbwf:default value default)))
      (r20-rbwf:set key value)))
  value)

(defun r20-rbwf:thresholds (force / spacing)
  (setq spacing (r20-rbwf:get 'spacing *r20-rbwf-group*))
  (if (not (and (numberp spacing) (> spacing 0)))
    (progn (princ "\n没有读取到本组间距，无法确定钢筋范围长度阈值。") (exit)))
  (setq *r20-rbwf-direction-limit*
    (r20-rbwf:threshold 'direction-limit "钢筋方向长度阈值" 3000.0 force))
  (r20-rbwf:threshold 'range-limit "钢筋范围长度阈值" (* 2.0 spacing) force)
  (princ (strcat "\n沿用钢筋方向长度阈值 "
    (rtos (r20-rbwf:get 'direction-limit *r20-rbwf-group*) 2 3)
    " mm，钢筋范围长度阈值 " (rtos (r20-rbwf:get 'range-limit *r20-rbwf-group*) 2 3) " mm。")))

(defun r20-rbwf:getreal (prompt / key value)
  (setq key (cond
    ((or (vl-string-search "收薄框厚度阈值" prompt) (vl-string-search "窄带布筋宽度阈值" prompt))
      'range-limit)
    ((vl-string-search "顺筋向短块长度阈值" prompt) 'direction-limit)
    ((vl-string-search "每块允许的最大需求差" prompt) 'spread)))
  (if (and key (setq value (r20-rbwf:get key *r20-rbwf-group*)))
    (progn (initget 0) value)
    (progn
      (setq value (getreal prompt))
      (if key (r20-rbwf:set key (r20-rbwf:default value (if (= key 'spread) 5.0 3000.0))))
      value)))

(defun r20-rbwf:cap-layer (layer automatic custom / mode)
  (setq mode (r20-rbwf:get 'ct-mode *r20-rbwf-group*))
  (cond ((= mode "N") nil) ((= mode "P") (member layer custom))
    ((= mode "A") automatic) (T (or (member layer custom) automatic))))

(defun r20-rbwf:basic-settings (settings / pair)
  (if (and (numberp (r20-rbwf:get 'spacing *r20-rbwf-group*))
           (not (equal (r20-rbwf:get 'spacing settings) (r20-rbwf:get 'spacing *r20-rbwf-group*) 1e-8)))
    (r20-rbwf:set 'range-limit nil))
  (r20-rbwf:set 'basic settings)
  (foreach pair settings (r20-rbwf:set (car pair) (cdr pair)))
  settings)

(defun r20-rbwf:run (step entry / *r20-rbwf-group* *r20-rbwf-step* *r20-rbwf-window* *r20-rbwf-a* *r20-rbwf-b*
    *r20-rbwf-first-point* *r20-rbwf-second-point* *r20-rbwf-created* *r20-rbwf-saved* *r20-rbwf-direction-limit* *r20-rbwf-last-error*
    *r20-rbcell-settings* *r20-rbcell-last* *r20-rbmerge-handoff* *r20-rbzone-handoff* result)
  (if (<= (getvar "CVPORT") 1) (progn (princ "\n请在模型空间运行。") (exit)))
  (setq *r20-rbwf-step* step *r20-rbwf-a* (getpoint (strcat "\n框选第" step "步要处理的范围，第一个角点：")))
  (if (null *r20-rbwf-a*) (exit))
  (setq *r20-rbwf-b* (getcorner *r20-rbwf-a* "\n对角点："))
  (if (null *r20-rbwf-b*) (exit))
  (r20-rbwf:prepare step *r20-rbwf-a* *r20-rbwf-b*)
  (setq *r20-rbcell-settings* (r20-rbwf:get 'basic *r20-rbwf-group*)
        *r20-rbwf-first-point* T *r20-rbwf-second-point* T)
  (if (member step '("08" "08.1")) (r20-rbwf:thresholds nil))
  (setq result (vl-catch-all-apply entry nil))
  (if (vl-catch-all-error-p result)
    (princ (strcat "\n分步停止：" (r20-rbwf:default *r20-rbwf-last-error* (vl-catch-all-error-message result))))
    (if *r20-rbwf-created* (r20-rbwf:save-group)))
  (princ))

(defun r20-rbwf:view-patterns ()
  '(("01" . "RB01-*,RBCELL-*,RBISLAND-*") ("02" . "RB02-*,RBZONE-*")
    ("03" . "RB03-*,RBMERGE-*") ("04.1" . "RB04.1-*,RBRECT-*")
    ("05" . "RB05-*") ("06" . "RB06-*") ("07" . "RB07-*") ("08" . "RB08-*")
    ("08.1" . "RB08.1-*,RB081-*") ("08.2" . "RB08.2-*,RB082-*") ("09" . "RB09-*")))

(defun r20-rbwf:set-layer-visible (name show / data color flags)
  (setq data (entget (tblobjname "LAYER" name))
    color (abs (cdr (assoc 62 data))) flags (cdr (assoc 70 data)))
  (if show (setq flags (logand flags -2))
    (progn
      (setq color (- color))
      (if (= (strcase name) (strcase (getvar "CLAYER"))) (setvar "CLAYER" "0"))))
  (if (not (entmod (subst (cons 62 color) (assoc 62 data) (subst (cons 70 flags) (assoc 70 data) data))))
    (princ (strcat "\n无法切换图层 " name "，请检查图层状态。"))))

(defun r20-rbwf:show-stages (selected review-frames / patterns row name entry info show)
  (setq patterns (r20-rbwf:view-patterns) row (tblnext "LAYER" T))
  (while row
    (setq name (cdr (assoc 2 row)) entry (vl-some '(lambda (entry)
      (if (wcmatch (strcase name) (cdr entry)) entry)) patterns))
    (if entry
      (progn
        (setq show (member (car entry) selected) info (r20-rbwf:parse-layer name))
        (if (and (= (car entry) "09") (= (nth 3 info) "RANGE") (not review-frames)) (setq show nil))
        (r20-rbwf:set-layer-visible name show)))
    (setq row (tblnext "LAYER")))
  (princ))

(defun r20-rbwf:local-box (polygon origin angle / c s point x y points)
  (setq c (cos angle) s (sin angle))
  (foreach point polygon
    (setq x (- (car point) (car origin)) y (- (cadr point) (cadr origin))
          points (cons (list (+ (* x c) (* y s)) (- (* y c) (* x s))) points)))
  (r20-rbwf:bounds points))

(defun r20-rbwf:box-area (box)
  (* (max 0.0 (- (caddr box) (car box))) (max 0.0 (- (cadddr box) (cadr box)))))

(defun r20-rbwf:cut-box (box cutter / left bottom right top result part)
  (setq left (max (car box) (car cutter)) bottom (max (cadr box) (cadr cutter))
        right (min (caddr box) (caddr cutter)) top (min (cadddr box) (cadddr cutter)))
  (if (or (>= left right) (>= bottom top)) (list box)
    (progn
      (foreach part (list
        (list (car box) (cadr box) (caddr box) bottom)
        (list (car box) top (caddr box) (cadddr box))
        (list (car box) bottom left top)
        (list right bottom (caddr box) top))
        (if (> (r20-rbwf:box-area part) 0.01) (setq result (cons part result))))
      result)))

(defun r20-rbwf:covers-base (base latest / rect cover pieces next piece cutter good)
  (setq good T)
  (foreach rect base
    (setq pieces (list (nth 5 rect)))
    (foreach cover latest
      (if (and (< (abs (sin (- (nth 4 rect) (nth 4 cover)))) 1e-8)
               (>= (+ 1e-7 (/ (* (car (nth 3 cover)) (car (nth 3 cover))) (cadr (nth 3 cover))))
                   (/ (* (car (nth 3 rect)) (car (nth 3 rect))) (cadr (nth 3 rect)))))
        (progn
          (setq cutter (r20-rbwf:local-box (cadr cover) (nth 6 rect) (nth 4 rect)) next nil)
          (foreach piece pieces (setq next (append (r20-rbwf:cut-box piece cutter) next)))
          (setq pieces next))))
    (if (> (apply '+ (mapcar 'r20-rbwf:box-area pieces)) 0.01) (setq good nil)))
  good)

(defun r20-rbwf:extension-notes (/ ss i entity data notes)
  (setq ss (ssget "_X" '((0 . "LWPOLYLINE")
    (8 . "RB08.1-?-?-EXTENSION,RB081-?-?-EXTENSION,RB08.2-?-?-EXTENSION,RB082-?-?-EXTENSION") (410 . "Model"))) i 0)
  (repeat (if ss (sslength ss) 0)
    (setq entity (ssname ss i) i (1+ i) data (r20-rbwf:entget entity nil))
    (if (and (r20-rbwf:eligible entity) (r20-rbwf:overlap (r20-rbwf:entity-box data) *r20-rbwf-window*))
      (setq notes (cons data notes))))
  notes)

(defun r20-rbwf:capacity (rect)
  (/ (* (car (nth 3 rect)) (car (nth 3 rect))) (cadr (nth 3 rect))))

(defun r20-rbwf:residual-boxes (rect latest / pieces cover cutter next piece)
  (setq pieces (list (nth 5 rect)))
  (foreach cover latest
    (if (and (< (abs (sin (- (nth 4 rect) (nth 4 cover)))) 1e-8)
             (>= (+ 1e-7 (r20-rbwf:capacity cover)) (r20-rbwf:capacity rect)))
      (progn
        (setq cutter (r20-rbwf:local-box (cadr cover) (nth 6 rect) (nth 4 rect)) next nil)
        (foreach piece pieces (setq next (append (r20-rbwf:cut-box piece cutter) next)))
        (setq pieces next))))
  pieces)

(defun r20-rbwf:rectangle (source box / c s origin polygon point world)
  (setq c (cos (nth 4 source)) s (sin (nth 4 source)) origin (nth 6 source))
  (foreach point (list (list (car box) (cadr box)) (list (caddr box) (cadr box))
    (list (caddr box) (cadddr box)) (list (car box) (cadddr box)))
    (setq world (list (+ (car origin) (* (car point) c) (- (* (cadr point) s)))
      (+ (cadr origin) (* (car point) s) (* (cadr point) c)))
      polygon (cons world polygon)))
  (setq polygon (reverse polygon))
  (list 0 polygon (r20-rbwf:bounds polygon) (nth 3 source) (nth 4 source) box origin))

(defun r20-rbwf:complete-layout (base latest / rect cover clipped bad remainder box)
  (foreach rect base
    (foreach cover latest
      (setq clipped (r20-rbwf:local-box (cadr cover) (nth 6 rect) (nth 4 rect)))
      (if (and (r20-rbwf:overlap (nth 5 rect) clipped)
          (or (>= (abs (sin (- (nth 4 rect) (nth 4 cover)))) 1e-8)
              (< (+ 1e-7 (r20-rbwf:capacity cover)) (r20-rbwf:capacity rect))))
        (if (not (member cover bad)) (setq bad (cons cover bad)))))
    (foreach box (r20-rbwf:residual-boxes rect latest)
      (setq remainder (cons (r20-rbwf:rectangle rect box) remainder))))
  (if bad (list base 0 bad)
    (if (r20-rbwf:covers-base base (append latest (reverse remainder)))
      (list (append latest (reverse remainder)) (length remainder) nil)
      (list base 0 latest))))

(defun r20-rbwf:note-frame (polygon layer / data point)
  (setq data (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 layer)
    '(100 . "AcDbPolyline") (cons 90 (length polygon)) '(70 . 1)))
  (foreach point polygon (setq data (append data (list (cons 10 point)))))
  data)

(defun r20-rbwf:clean-notes (notes / note layer output clean)
  (foreach note notes
    (setq layer (cdr (assoc 8 note)))
    (if (r20-rbwf:starts layer "RB081-") (setq layer (strcat "RB08" (substr layer 6))))
    (if (r20-rbwf:starts layer "RB082-") (setq layer (strcat "RB08" (substr layer 6))))
    (setq clean (vl-remove-if '(lambda (pair) (member (car pair) '(-1 5 330 -3 67 410))) note)
          clean (subst (cons 8 layer) (assoc 8 clean) clean))
    (if (not (vl-some '(lambda (old) (equal old clean 1e-8)) output))
      (setq output (cons clean output))))
  (reverse output))

(defun r20-rbwf:band-source (window reader / refined base latest prefix notes combined rect)
  (setq refined (r20-rbwf:scan *r20-rbwf-window* '("08.1")))
  (if refined
    (progn
      (setq latest (apply reader (list window "RB081"))
            prefix (strcat "RB08" (substr (cadr latest) 6))
            notes (append (nth 3 latest) (r20-rbwf:extension-notes)))
      (if (r20-rbwf:scan *r20-rbwf-window* '("08"))
        (progn
          (setq base (apply reader (list window "RB08"))
                combined (r20-rbwf:complete-layout (car base) (car latest))
                notes (append notes (nth 3 base)))
          (cond
            ((nth 2 combined)
              (princ "\n08.1与当前08方向或规格不一致，本次按08完整出图，冲突位置画橙框。")
              (foreach rect (nth 2 combined)
                (setq notes (cons (r20-rbwf:note-frame (cadr rect) (strcat prefix "-CHECK")) notes))))
            ((> (cadr combined) 0)
              (princ (strcat "\n09读取08.1，并沿用08补齐 " (itoa (cadr combined)) " 块尚未优化的范围。")))
            (T (princ "\n09读取本组08.1结果出图。"))))
        (progn (setq combined (list (car latest) 0 nil))
          (princ "\n09读取本组08.1结果出图。")))
      (list (car combined) prefix (nth 2 latest) (r20-rbwf:clean-notes notes)
        (nth 4 latest) (nth 5 latest) (nth 6 latest)))
    (progn
      (princ "\n选区没有本组08.1，09读取本组08结果出图。")
      (apply reader (list window "RB08")))))

(defun r20-rbwf:output-source (window reader / base latest combined prefix notes rect)
  (if (r20-rbwf:scan *r20-rbwf-window* '("08.2"))
    (progn
      (setq latest (apply reader (list window "RB082"))
            prefix (strcat "RB08" (substr (cadr latest) 6))
            notes (append (nth 3 latest) (r20-rbwf:extension-notes)))
      (if (r20-rbwf:scan *r20-rbwf-window* '("08.1" "08"))
        (progn
          (setq base (r20-rbwf:band-source window reader)
                combined (r20-rbwf:complete-layout (car base) (car latest))
                notes (append notes (nth 3 base)))
          (cond
            ((nth 2 combined)
              (princ "\n08.2与前一步方向或规格不一致，保留前一步完整出图，冲突位置画橙框。")
              (foreach rect (nth 2 combined)
                (setq notes (cons (r20-rbwf:note-frame (cadr rect) (strcat prefix "-CHECK")) notes))))
            ((> (cadr combined) 0)
              (princ (strcat "\n09读取08.2，并补齐未做08.2的 " (itoa (cadr combined)) " 块范围。")))
            (T (princ "\n09优先读取本组08.2贯通分带结果。"))))
        (setq combined (list (car latest) 0 nil)))
      (list (car combined) prefix (nth 2 latest) (r20-rbwf:clean-notes notes)
        (nth 4 latest) (nth 5 latest) (nth 6 latest)))
    (r20-rbwf:band-source window reader)))

(defun r20-rbcell:rb2:g (k p) (cdr (assoc k p)))

(defun r20-rbcell:rb2:polys (box tree) (mapcar (quote cadr) (r20-rbcell:rb2:query box tree)))

(defun r20-rbcell:rb2:put (k v p) (if (assoc k p) (subst (cons k v) (assoc k p) p) (cons (cons k v) p)))

(defun
  r20-rbcell:rb2:query
  (box tree / out cell)
  (if
    (and tree (r20-rbcell:rbt:bounds-overlap box (car tree)))
    (if
      (cadr tree)
      (progn
        (foreach cell (cadr tree) (if (r20-rbcell:rbt:bounds-overlap box (nth 2 cell)) (setq out (cons cell out))))
        out)
      (append (r20-rbcell:rb2:query box (nth 2 tree)) (r20-rbcell:rb2:query box (nth 3 tree))))))

(defun
  r20-rbcell:rb2:read
  (box p / ss i en d ps pt v angle nums meshes cts snapshots skipped factor caplayers)
  (setq caplayers (r20-rbcell:rb42:cap-layers box p) *r20-rbcell-rb42-last-cap-layers* caplayers)
  (setq
    *r20-rbcell-rbt-mesh-layer*
    (r20-rbcell:rb2:g (quote mesh-layer) p)
    ss
    (r20-rbwf:ssget "_X" (list (quote (0 . "TEXT,LWPOLYLINE")) (quote (410 . "Model"))))
    i
    0
    skipped
    0
    factor
    (if (= (r20-rbcell:rb2:g (quote unit) p) "MM2") 0.01 1.0))
  (repeat
    (if ss (sslength ss) 0)
    (setq en (ssname ss i) d (r20-rbwf:entget en nil) i (1+ i))
    (cond
      ((and
          (= (cdr (assoc 0 d)) "TEXT")
          (= (cdr (assoc 8 d)) (r20-rbcell:rb2:g (quote text-layer) p))
          (setq pt (r20-rbcell:rbtk:anchor d))
          (r20-rbcell:rbz:within pt box))
        (if
          (and (setq v (r20-rbcell:rbtf:number (r20-rbcell:rbtf:text d))) (>= v 0.0))
          (setq
            nums
            (cons (list (cdr (assoc 5 d)) (* v factor) pt (r20-rbcell:rb4:angle d)) nums)
            snapshots
            (cons (cons en d) snapshots))
          (setq skipped (1+ skipped))))
      ((and
          (= (cdr (assoc 0 d)) "LWPOLYLINE")
          (or
            (= (cdr (assoc 8 d)) (r20-rbcell:rb2:g (quote mesh-layer) p))
            (and
              (member (cdr (assoc 8 d)) caplayers)
              (or (/= (r20-rbcell:rb2:g (quote ct-mode) p) "P") (/= 0 (logand 1 (cdr (assoc 70 d)))))))
          (r20-rbcell:rbtio:mesh-near d box))
        (r20-rbcell:rbt:need (setq ps (r20-rbcell:rbtk:vertices d)) "计算网格/承台含不支持的形状，未生成；接受闭合凸三角形或四边形。")
        (if
          (= (cdr (assoc 8 d)) (r20-rbcell:rb2:g (quote mesh-layer) p))
          (setq meshes (cons (list (cdr (assoc 5 d)) ps (r20-rbcell:rbtk:bounds ps)) meshes))
          (setq cts (cons ps cts)))
        (setq snapshots (cons (cons en d) snapshots)))))
  (princ
    (strcat "\n承台边界：" (if caplayers (vl-princ-to-string caplayers) "未指定/未匹配图层") "，读取" (itoa (length cts)) "个。"))
  (if (= (r20-rbcell:rb2:g (quote ct-mode) p) "P") (r20-rbcell:rbt:need cts "指定图层在框内没有可读取的承台闭合边界。"))
  (if (and (/= (r20-rbcell:rb2:g (quote ct-mode) p) "N") (null cts)) (princ "\n未读到承台；若图中有承台，请用C重设并用P点选边界图层。"))
  (r20-rbcell:rbt:need nums "框内没有读到计算数字，请检查选区或数字图层。")
  (r20-rbcell:rbt:need (<= (length nums) 15000) "单张超过15000个数字，请分区试用。")
  (list nums meshes cts snapshots skipped))

(defun
  r20-rbcell:rb2:tree
  (polys / i out p)
  (setq i 0)
  (foreach p polys (setq i (1+ i) out (cons (list i p (r20-rbcell:rbtk:bounds p)) out)))
  (r20-rbcell:rbtk:index out))

(defun
  r20-rbcell:rb42:auto-caps
  (box mesh / ss i d layer layers)
  (setq ss (r20-rbwf:ssget "_X" (quote ((0 . "LWPOLYLINE") (410 . "Model")))) i 0)
  (repeat
    (if ss (sslength ss) 0)
    (setq d (r20-rbwf:entget (ssname ss i) nil) layer (cdr (assoc 8 d)) i (1+ i))
    (if
      (and (/= layer mesh) (r20-rbcell:rb42:cap-name layer) (r20-rbcell:rbtio:mesh-near d box) (not (member layer layers)))
      (setq layers (cons layer layers))))
  (reverse layers))

(defun
  r20-rbcell:rb42:cap-layers
  (box p / mode layers)
  (setq mode (r20-rbcell:rb2:g (quote ct-mode) p))
  (cond
    ((= mode "N") nil)
    ((= mode "A") (r20-rbcell:rb42:auto-caps box (r20-rbcell:rb2:g (quote mesh-layer) p)))
    ((r20-rbcell:rb2:g (quote ct-layers) p) (r20-rbcell:rb2:g (quote ct-layers) p))
    ((r20-rbcell:rb2:g (quote ct-layer) p) (list (r20-rbcell:rb2:g (quote ct-layer) p)))))

(defun
  r20-rbcell:rb42:cap-name
  (layer / upper)
  (setq upper (strcase layer))
  (or (wcmatch layer "*承台*,*承臺*") (wcmatch upper "*PILE*CAP*,CAP,CAPS,CT")))

(defun r20-rbcell:rb4:angle (data) (r20-rbcell:rbtk:axis-angle (if (assoc 50 data) (cdr (assoc 50 data)) 0.0)))

(defun
  r20-rbcell:rbt:bounds-overlap
  (a b)
  (and (< (car a) (nth 2 b)) (< (car b) (nth 2 a)) (< (cadr a) (nth 3 b)) (< (cadr b) (nth 3 a))))

(defun
  r20-rbcell:rbt:clean-poly
  (ps / result p)
  (foreach p ps (if (or (null result) (> (distance p (car result)) 1e-05)) (setq result (cons p result))))
  (setq result (reverse result))
  (if
    (and (> (length result) 1) (< (distance (car result) (last result)) 1e-05))
    (setq result (reverse (cdr (reverse result)))))
  (if (and (>= (length result) 3) (> (abs (r20-rbcell:rbtk:area result)) 0.0001)) result))

(defun
  r20-rbcell:rbt:clip-cts
  (ps cts / parts nextpart ct piece)
  (setq parts (list ps))
  (foreach
    ct
    cts
    (setq nextpart nil)
    (foreach piece parts (setq nextpart (append nextpart (r20-rbcell:rbt:subtract piece ct))))
    (setq parts nextpart))
  parts)

(defun
  r20-rbcell:rbt:conform
  (polys / allpoints points item p tail a b len2 ratio candidates q vertices)
  (foreach item polys (foreach p (cadr item) (setq allpoints (cons p allpoints))))
  (setq allpoints (r20-rbcell:rbtk:sorted allpoints))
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
                (<= (abs (r20-rbcell:rbtk:cross a b p)) (* 0.001 (sqrt len2))))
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
      (cons (list (car item) vertices (r20-rbcell:rbtk:bounds vertices)) points)))
  (reverse points))

(defun
  r20-rbcell:rbt:half
  (ps a b sign / out prev dp dc curr ratio hit)
  (if
    ps
    (progn
      (setq prev (last ps) dp (* sign (r20-rbcell:rbtk:cross a b prev)))
      (foreach
        curr
        ps
        (setq dc (* sign (r20-rbcell:rbtk:cross a b curr)))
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
      (r20-rbcell:rbt:clean-poly (reverse out)))))

(defun
  r20-rbcell:rbt:intersection
  (subject clip / tail remaining)
  (if (< (r20-rbcell:rbtk:area clip) 0.0) (setq clip (reverse clip)))
  (setq remaining subject tail (append clip (list (car clip))))
  (while
    (and remaining (cdr tail))
    (setq remaining (r20-rbcell:rbt:half remaining (car tail) (cadr tail) 1.0) tail (cdr tail)))
  remaining)

(defun r20-rbcell:rbt:need (test message) (if (not test) (r20-rbcell:rbtk:fail message)))

(defun
  r20-rbcell:rbt:project-residual
  (value base mode ignored)
  (cond
    ((and ignored (= mode "Total") (equal value ignored 1e-08)) 0.0)
    ((= mode "Total") (max 0.0 (- value base)))
    (t value)))

(defun
  r20-rbcell:rbt:subtract
  (subject cutter / remaining out outside tail)
  (if (< (r20-rbcell:rbtk:area cutter) 0.0) (setq cutter (reverse cutter)))
  (setq remaining subject tail (append cutter (list (car cutter))))
  (while
    (and remaining (cdr tail))
    (setq outside (r20-rbcell:rbt:half remaining (car tail) (cadr tail) -1.0))
    (if outside (setq out (cons outside out)))
    (setq remaining (r20-rbcell:rbt:half remaining (car tail) (cadr tail) 1.0) tail (cdr tail)))
  (reverse out))

(defun
  r20-rbcell:rbtf:locked
  (layer / data)
  (setq data (r20-rbwf:tblsearch "LAYER" layer))
  (or (null data) (/= 0 (logand 4 (cdr (assoc 70 data))))))

(defun
  r20-rbcell:rbtf:number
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
  r20-rbcell:rbtf:text
  (data / result pair)
  (setq result "")
  (foreach pair data (if (member (car pair) (quote (1 3))) (setq result (strcat result (cdr pair)))))
  result)

(defun
  r20-rbcell:rbtio:ensure-layer
  (name color)
  (if
    (r20-rbwf:tblsearch "LAYER" name)
    (not (r20-rbcell:rbtf:locked name))
    (r20-rbwf:entmake
      (list
        (quote (0 . "LAYER"))
        (quote (100 . "AcDbSymbolTableRecord"))
        (quote (100 . "AcDbLayerTableRecord"))
        (cons 2 name)
        (quote (70 . 0))
        (cons 62 color)
        (quote (6 . "Continuous"))))))

(defun
  r20-rbcell:rbtio:mesh-near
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
  r20-rbcell:rbtk:allowed
  (/ dia spacing result)
  (foreach
    dia
    (r20-rbcell:rbtk:cfg (quote diameters))
    (foreach
      spacing
      (r20-rbcell:rbtk:cfg (quote spacings))
      (setq result (cons (list (r20-rbcell:rbtk:bar-area dia spacing) dia spacing) result))))
  (vl-sort
    result
    (quote
      (lambda (a b) (r20-rbcell:rbtk:less (list (car a) (cadr a) (- (caddr a))) (list (car b) (cadr b) (- (caddr b))))))))

(defun
  r20-rbcell:rbtk:anchor
  (data / h v p)
  (setq h (if (assoc 72 data) (cdr (assoc 72 data)) 0) v (if (assoc 73 data) (cdr (assoc 73 data)) 0))
  (if
    (and (= (cdr (assoc 0 data)) "TEXT") (r20-rbcell:rbtk:xy data) (not (member h (quote (3 5)))))
    (progn
      (setq p (cdr (assoc (if (or (/= h 0) (/= v 0)) 11 10) data)))
      (if (and p (or (< (length p) 3) (< (abs (caddr p)) 1e-06))) (list (car p) (cadr p))))))

(defun
  r20-rbcell:rbtk:area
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
  r20-rbcell:rbtk:associate
  (p index tol / inside edges cell status)
  (foreach
    cell
    (r20-rbcell:rbtk:query p index tol)
    (setq status (r20-rbcell:rbtk:inside p (cadr cell) tol))
    (cond
      ((eq status (quote inside)) (setq inside (cons (car cell) inside)))
      ((eq status (quote boundary)) (setq edges (cons (car cell) edges)))))
  (if (and (null edges) (= (length inside) 1)) (car inside)))

(defun
  r20-rbcell:rbtk:axis-angle
  (angle)
  (setq angle (rem angle pi))
  (if (< angle 0.0) (setq angle (+ angle pi)))
  (if (< (min angle (- pi angle)) 1e-10) 0.0 angle))

(defun
  r20-rbcell:rbtk:axis-delta
  (a b / d)
  (setq d (abs (- (r20-rbcell:rbtk:axis-angle a) (r20-rbcell:rbtk:axis-angle b))))
  (min d (- pi d)))

(defun r20-rbcell:rbtk:bar-area (diameter spacing) (/ (* (/ (* pi (* diameter diameter)) 4.0) 1000.0) spacing))

(defun
  r20-rbcell:rbtk:boundary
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
    (r20-rbcell:rbtk:sorted handles)
    (setq vertices (r20-rbcell:rbtk:get handle polygons))
    (if (< (r20-rbcell:rbtk:area vertices) 0) (setq vertices (reverse vertices)))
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
        (r20-rbcell:rbtk:pkey a tol)
        kb
        (r20-rbcell:rbtk:pkey b tol)
        coordinates
        (cons (list ka counter a) (cons (list kb (1+ counter) b) coordinates))
        counter
        (+ counter 2)
        edges
        (cons (list (if (r20-rbcell:rbtk:less ka kb) (list ka kb) (list kb ka)) handle ka kb) edges))))
  (setq ordered (r20-rbcell:rbtk:sorted coordinates))
  (while
    ordered
    (setq key (caar ordered) coords (cons (cons key (caddar ordered)) coords))
    (while (and ordered (equal key (caar ordered))) (setq ordered (cdr ordered))))
  (setq coords (r20-rbcell:rbtk:map coords) ordered (r20-rbcell:rbtk:sorted edges))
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
      (t (r20-rbcell:rbtk:fail "网格边重复或重叠，无法生成可靠边界。"))))
  (setq pending (r20-rbcell:rbtk:sorted pending))
  (foreach edge pending (setq outpairs (cons edge outpairs) inpairs (cons (reverse edge) inpairs)))
  (setq outgoing (r20-rbcell:rbtk:relations outpairs) incoming (r20-rbcell:rbtk:relations inpairs))
  (foreach
    edge
    pending
    (setq ka (car edge) kb (cadr edge))
    (if
      (/= (length (r20-rbcell:rbtk:get ka outgoing)) (length (r20-rbcell:rbtk:get ka incoming)))
      (r20-rbcell:rbtk:fail "网格边界不平衡，请检查网格是否连续。"))
    (setq
      a
      (r20-rbcell:rbtk:get ka coords)
      b
      (r20-rbcell:rbtk:get kb coords)
      reverse-angle
      (atan (- (cadr a) (cadr b)) (- (car a) (car b)))
      best
      nil
      best-delta
      nil)
    (foreach
      candidate
      (r20-rbcell:rbtk:get kb outgoing)
      (setq
        a
        (r20-rbcell:rbtk:get candidate coords)
        delta
        (rem (- reverse-angle (atan (- (cadr a) (cadr b)) (- (car a) (car b)))) (* 2.0 pi)))
      (if (< delta 0) (setq delta (+ delta (* 2.0 pi))))
      (if
        (or (null best) (< delta best-delta) (and (= delta best-delta) (r20-rbcell:rbtk:less candidate best)))
        (setq best candidate best-delta delta)))
    (setq successor (list kb best) successors (cons (cons edge successor) successors) used (cons successor used)))
  (if (/= (length (r20-rbcell:rbtk:sorted used)) (length pending)) (r20-rbcell:rbtk:fail "网格边界存在交叉或不连续，未绘图。"))
  (setq tree (r20-rbcell:rbtk:map successors))
  (while
    pending
    (setq start (car pending) current start walk nil count 0)
    (while
      (or (= count 0) (not (equal current start)))
      (if (not (member current pending)) (r20-rbcell:rbtk:fail "网格边界未闭合，未绘图。"))
      (setq
        walk
        (cons (car current) walk)
        pending
        (vl-remove current pending)
        current
        (r20-rbcell:rbtk:get current tree)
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
            (mapcar (quote (lambda (k) (r20-rbcell:rbtk:get k coords))) part)
            stack
            hit)
          (if
            (or (< (length points) 3) (< (abs (r20-rbcell:rbtk:area points)) (* tol tol)))
            (r20-rbcell:rbtk:fail "网格边界退化，未绘图。"))
          (setq loops (cons points loops)))
        (setq stack (cons key stack)))))
  (reverse loops))

(defun
  r20-rbcell:rbtk:bounds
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
  r20-rbcell:rbtk:box-point
  (box p tol)
  (and (<= (- (car box) tol) (car p) (+ (nth 2 box) tol)) (<= (- (cadr box) tol) (cadr p) (+ (nth 3 box) tol))))

(defun
  r20-rbcell:rbtk:box-union
  (a b)
  (if a (list (min (car a) (car b)) (min (cadr a) (cadr b)) (max (nth 2 a) (nth 2 b)) (max (nth 3 a) (nth 3 b))) b))

(defun r20-rbcell:rbtk:cfg (key) (cdr (assoc key *r20-rbcell-rbtk-config*)))

(defun
  r20-rbcell:rbtk:choose
  (deficit epsilon allowed / found)
  (while
    (and allowed (null found))
    (if (>= (+ (caar allowed) epsilon) deficit) (setq found (cdar allowed)))
    (setq allowed (cdr allowed)))
  found)

(defun
  r20-rbcell:rbtk:cross
  (a b c)
  (- (* (- (car b) (car a)) (- (cadr c) (cadr b))) (* (- (cadr b) (cadr a)) (- (car c) (car b)))))

(defun r20-rbcell:rbtk:drop (n items) (repeat n (setq items (cdr items))) items)

(defun r20-rbcell:rbtk:fail (message) (setq *r20-rbwf-last-error* message) (setq *r20-rbcell-rbtk-last-error* message) (exit))

(defun
  r20-rbcell:rbtk:get
  (key tree / found result entry)
  (while
    (and tree (not found))
    (setq entry (car tree))
    (cond
      ((equal key (car entry)) (setq result (cdr entry) found t))
      ((r20-rbcell:rbtk:less key (car entry)) (setq tree (cadr tree)))
      (t (setq tree (caddr tree)))))
  result)

(defun
  r20-rbcell:rbtk:index
  (cells / box cell axis ordered half left right)
  (foreach cell cells (setq box (r20-rbcell:rbtk:box-union box (nth 2 cell))))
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
        (r20-rbcell:rbtk:index (r20-rbcell:rbtk:take half ordered))
        right
        (r20-rbcell:rbtk:index (r20-rbcell:rbtk:drop half ordered)))
      (list box nil left right))))

(defun
  r20-rbcell:rbtk:inside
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
  r20-rbcell:rbtk:less
  (a b)
  (cond
    ((equal a b) nil)
    ((and (listp a) (listp b))
      (while (and a b (equal (car a) (car b))) (setq a (cdr a) b (cdr b)))
      (cond ((null a) (not (null b))) ((null b) nil) (t (r20-rbcell:rbtk:less (car a) (car b)))))
    (t (< a b))))

(defun
  r20-rbcell:rbtk:map
  (entries / *r20-rbcell-rbtk-map-tail*)
  (setq *r20-rbcell-rbtk-map-tail* (vl-sort entries (quote (lambda (a b) (r20-rbcell:rbtk:less (car a) (car b))))))
  (r20-rbcell:rbtk:map-count (length *r20-rbcell-rbtk-map-tail*)))

(defun
  r20-rbcell:rbtk:map-count
  (n / left entry right half)
  (if
    (> n 0)
    (progn
      (setq
        half
        (fix (/ n 2))
        left
        (r20-rbcell:rbtk:map-count half)
        entry
        (car *r20-rbcell-rbtk-map-tail*)
        *r20-rbcell-rbtk-map-tail*
        (cdr *r20-rbcell-rbtk-map-tail*)
        right
        (r20-rbcell:rbtk:map-count (- n half 1)))
      (list entry left right))))

(defun
  r20-rbcell:rbtk:pkey
  (p tol)
  (list (r20-rbcell:rbtk:round-even (/ (car p) tol)) (r20-rbcell:rbtk:round-even (/ (cadr p) tol))))

(defun
  r20-rbcell:rbtk:query
  (p tree tol / result cell)
  (if
    (and tree (r20-rbcell:rbtk:box-point (car tree) p tol))
    (if
      (cadr tree)
      (progn
        (foreach cell (cadr tree) (if (r20-rbcell:rbtk:box-point (nth 2 cell) p tol) (setq result (cons cell result))))
        result)
      (append (r20-rbcell:rbtk:query p (nth 2 tree) tol) (r20-rbcell:rbtk:query p (nth 3 tree) tol)))))

(defun
  r20-rbcell:rbtk:readable
  (angle)
  (setq angle (rem angle (* 2.0 pi)))
  (if (< angle 0) (setq angle (+ angle (* 2.0 pi))))
  (if (and (> angle (/ pi 2.0)) (<= angle (* pi 1.5))) (rem (+ angle pi) (* 2.0 pi)) angle))

(defun
  r20-rbcell:rbtk:relations
  (pairs / ordered key vals entries pair)
  (setq ordered (r20-rbcell:rbtk:sorted pairs))
  (while
    ordered
    (setq key (caar ordered) vals nil)
    (while (and ordered (equal key (caar ordered))) (setq vals (cons (cadar ordered) vals) ordered (cdr ordered)))
    (setq entries (cons (cons key (reverse vals)) entries)))
  (r20-rbcell:rbtk:map entries))

(defun
  r20-rbcell:rbtk:round-even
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

(defun r20-rbcell:rbtk:sorted (items) (vl-sort items (quote r20-rbcell:rbtk:less)))

(defun
  r20-rbcell:rbtk:take
  (n items / out)
  (repeat n (setq out (cons (car items) out) items (cdr items)))
  (reverse out))

(defun
  r20-rbcell:rbtk:vertices
  (data / points pair valid signs n tail value)
  (setq
    valid
    (and
      (= (cdr (assoc 0 data)) "LWPOLYLINE")
      (assoc 70 data)
      (/= 0 (logand 1 (cdr (assoc 70 data))))
      (r20-rbcell:rbtk:xy data)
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
          (r20-rbcell:rbtk:cross (car tail) (cadr tail) (caddr tail))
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
  r20-rbcell:rbtk:xy
  (data / normal)
  (setq normal (cdr (assoc 210 data)))
  (or (null normal) (equal normal (quote (0.0 0.0 1.0)) 1e-09)))

(defun
  r20-rbcell:rbz:within
  (point box)
  (and box (<= (car box) (car point) (nth 2 box)) (<= (cadr box) (cadr point) (nth 3 box))))

(defun
  r20-rbcell:island-near
  (box)
  (list (- (car box) 0.01) (- (cadr box) 0.01) (+ (nth 2 box) 0.01) (+ (nth 3 box) 0.01)))

(defun
  r20-rbcell:island-overlap
  (a b axis)
  (- (min (nth (+ axis 2) a) (nth (+ axis 2) b)) (max (nth axis a) (nth axis b))))

(defun
  r20-rbcell:island-edge-touch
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
          (<= (abs (r20-rbcell:rbtk:cross p q u)) (* tol (distance p q)))
          (<= (abs (r20-rbcell:rbtk:cross p q v)) (* tol (distance p q))))
        (setq shared t))))
  shared)

(defun
  r20-rbcell:island-overlaps
  (atoms / tree a b origin pa pb hits)
  (setq tree (r20-rbcell:rbtk:index atoms))
  (foreach
    a
    atoms
    (foreach
      b
      (r20-rbcell:rb2:query (nth 2 a) tree)
      (if
        (and
          (> (car b) (car a))
          (> (r20-rbcell:island-overlap (nth 2 a) (nth 2 b) 0) 0.0)
          (> (r20-rbcell:island-overlap (nth 2 a) (nth 2 b) 1) 0.0))
        (progn
          (setq
            origin
            (caadr a)
            pa
            (mapcar (quote (lambda (p) (mapcar (quote -) p origin))) (cadr a))
            pb
            (mapcar (quote (lambda (p) (mapcar (quote -) p origin))) (cadr b)))
          (if
            (> (abs (r20-rbcell:rbtk:area (r20-rbcell:rbt:intersection pa pb))) 0.01)
            (setq hits (cons (car a) (cons (car b) hits))))))))
  hits)

(defun
  r20-rbcell:island-trace
  (zone conform / members id poly indexed loops area outer)
  (setq members (cadr zone) id 0 area 0.0 outer 0)
  (foreach poly members (setq id (1+ id) indexed (cons (list id poly (r20-rbcell:rbtk:bounds poly)) indexed)))
  (if conform (setq indexed (r20-rbcell:rbt:conform indexed)))
  (setq
    loops
    (r20-rbcell:rbtk:boundary
      (mapcar (quote car) indexed)
      (r20-rbcell:rbtk:map (mapcar (quote (lambda (item) (cons (car item) (cadr item)))) indexed))
      0.001))
  (foreach
    poly
    loops
    (setq area (+ area (r20-rbcell:rbtk:area poly)))
    (if (> (r20-rbcell:rbtk:area poly) 0.0) (setq outer (1+ outer))))
  (if (and (= outer 1) (<= (abs (- area (nth 3 zone))) (max 1.0 (* 1e-07 (nth 3 zone))))) loops))

(defun
  r20-rbcell:island-outline
  (zone / loops *r20-rbcell-rbtk-last-error*)
  (if
    (= (length (cadr zone)) 1)
    (cadr zone)
    (progn
      (setq loops (vl-catch-all-apply (quote r20-rbcell:island-trace) (list zone nil)))
      (if (vl-catch-all-error-p loops) (setq loops nil))
      (if
        (and (null loops) (<= (length (cadr zone)) 200))
        (progn
          (setq loops (vl-catch-all-apply (quote r20-rbcell:island-trace) (list zone t)))
          (if (vl-catch-all-error-p loops) (setq loops nil))))
      loops)))

(defun r20-rbcell:island-in-window (point box) (r20-rbcell:rbz:within (trans (append point (quote (0.0))) 0 1) box))

(defun
  r20-rbcell:island-read
  (settings / ss i data layer pt poly points texts meshes unsupported id)
  (setq ss (r20-rbwf:ssget "_X" (quote ((0 . "TEXT,LWPOLYLINE") (410 . "Model")))) i 0 id 0)
  (repeat
    (if ss (sslength ss) 0)
    (setq data (r20-rbwf:entget (ssname ss i) nil) i (1+ i) layer (cdr (assoc 8 data)))
    (cond
      ((and
          (= layer (car settings))
          (setq pt (r20-rbcell:rbtk:anchor data))
          (r20-rbcell:rbtf:number (r20-rbcell:rbtf:text data)))
        (setq texts (cons pt texts)))
      ((and (= layer (cadr settings)) (= (cdr (assoc 0 data)) "LWPOLYLINE"))
        (setq id (1+ id))
        (if
          (setq poly (r20-rbcell:rbtk:vertices data))
          (setq meshes (cons (list id poly (r20-rbcell:rbtk:bounds poly)) meshes))
          (progn
            (setq points (mapcar (quote cdr) (vl-remove-if-not (quote (lambda (pair) (= (car pair) 10))) data)))
            (if points (setq unsupported (cons (list id nil (r20-rbcell:rbtk:bounds points)) unsupported))))))))
  (list texts meshes unsupported))

(defun
  r20-rbcell:island-collect
  (input box / tree unsupported point inside cell candidate occupied seeds unresolved uncertain)
  (setq tree (r20-rbcell:rbtk:index (cadr input)) unsupported (r20-rbcell:rbtk:index (nth 2 input)))
  (foreach
    point
    (car input)
    (setq
      inside
      (r20-rbcell:island-in-window point box)
      cell
      (if (not (r20-rbcell:rbtk:query point unsupported 0.001)) (r20-rbcell:rbtk:associate point tree 0.001)))
    (cond
      (cell (setq occupied (cons cell occupied)) (if inside (setq seeds (cons cell seeds))))
      (t
        (if inside (setq unresolved (cons point unresolved)))
        (foreach
          candidate
          (r20-rbcell:rbtk:query point tree 0.001)
          (if
            (not (eq (quote outside) (r20-rbcell:rbtk:inside point (cadr candidate) 0.001)))
            (setq uncertain (cons (car candidate) uncertain)))))))
  (list (r20-rbcell:rbtk:sorted occupied) (r20-rbcell:rbtk:sorted seeds) unresolved (r20-rbcell:rbtk:sorted uncertain)))

(defun
  r20-rbcell:island-groups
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
    (r20-rbcell:rbtk:map (mapcar (quote (lambda (id) (cons id t))) occupied))
    selected
    (r20-rbcell:rbtk:map (mapcar (quote (lambda (id) (cons id t))) seeds))
    doubts
    (r20-rbcell:rbtk:map (mapcar (quote (lambda (id) (cons id t))) uncertain))
    meshes
    (vl-remove-if-not
      (quote (lambda (item) (or (r20-rbcell:rbtk:get (car item) filled) (r20-rbcell:rbtk:get (car item) doubts))))
      meshes)
    tree
    (r20-rbcell:rbtk:index meshes)
    overlaps
    (r20-rbcell:rbtk:map
      (mapcar
        (quote (lambda (id) (cons id t)))
        (r20-rbcell:rbtk:sorted
          (r20-rbcell:island-overlaps
            (vl-remove-if-not (quote (lambda (item) (r20-rbcell:rbtk:get (car item) selected))) meshes))))))
  (foreach
    mesh
    (vl-sort meshes (quote (lambda (a b) (< (car a) (car b)))))
    (setq seed (car mesh))
    (if
      (and (r20-rbcell:rbtk:get seed selected) (not (member seed used)))
      (progn
        (setq front (list mesh) group nil open nil suspect nil unknown nil used (cons seed used))
        (while
          front
          (setq here (car front) front (cdr front) group (cons (cadr here) group))
          (if (r20-rbcell:rbtk:get (car here) overlaps) (setq suspect t))
          (if (r20-rbcell:rbtk:get (car here) doubts) (setq unknown t))
          (foreach
            peer
            (r20-rbcell:rb2:query (r20-rbcell:island-near (nth 2 here)) tree)
            (if
              (and (not (member (car peer) used)) (r20-rbcell:island-edge-touch (cadr here) (cadr peer)))
              (cond
                ((r20-rbcell:rbtk:get (car peer) selected) (setq used (cons (car peer) used) front (cons peer front)))
                ((r20-rbcell:rbtk:get (car peer) filled) (setq open t))
                (t (setq unknown t))))))
        (setq out (cons (list (reverse group) open suspect unknown) out)))))
  (reverse out))

(defun
  r20-rbcell:island-preview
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
      (apply (quote +) (mapcar (quote (lambda (poly) (abs (r20-rbcell:rbtk:area poly)))) local))
      loops
      (if (not (nth 2 group)) (r20-rbcell:island-outline (list 0 local nil area))))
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
        (cons (r20-rbcell:frame (mapcar (quote (lambda (pt) (mapcar (quote +) pt origin))) poly) layer) geometry))))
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

(defun
  r20-rbcell:cap-edge-residue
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
              (and (<= (- pad) projection (+ (* len len) pad)) (<= (abs (r20-rbcell:rbtk:cross a b point)) pad))))
          piece))
      (setq found t)))
  found)

(defun
  r20-rbcell:outside-caps
  (poly bounds cap-tree / origin local caps pieces)
  (setq caps (r20-rbcell:rb2:polys bounds cap-tree))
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
          (quote (lambda (cap) (> (abs (r20-rbcell:rbtk:area (r20-rbcell:rbt:intersection local cap))) 1e-06)))
          caps)
        pieces
        (r20-rbcell:rbt:clip-cts local caps))
      (mapcar
        (quote (lambda (piece) (mapcar (quote (lambda (pt) (mapcar (quote +) pt origin))) piece)))
        (vl-remove-if
          (quote (lambda (piece) (vl-some (quote (lambda (cap) (r20-rbcell:cap-edge-residue piece cap))) caps)))
          pieces)))))

(defun
  r20-rbcell:analyze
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
    *r20-rbcell-rbtk-config*)
  (setq
    spacing
    (r20-rbcell:rb2:g (quote spacing) p)
    *r20-rbcell-rbtk-config*
    (r20-rbcell:rb2:put (quote spacings) (list spacing) config)
    allowed
    (r20-rbcell:rbtk:allowed)
    mesh-tree
    (r20-rbcell:rbtk:index (cadr input))
    cap-tree
    (r20-rbcell:rb2:tree (nth 2 input)))
  (foreach
    number
    (car input)
    (if
      (setq handle (r20-rbcell:rbtk:associate (nth 2 number) mesh-tree 0.001))
      (setq assigned (cons (list handle number) assigned))
      (setq unresolved (cons number unresolved))))
  (setq number-map (r20-rbcell:rbtk:relations assigned))
  (foreach
    cell
    (cadr input)
    (if
      (setq numbers (r20-rbcell:rbtk:get (car cell) number-map))
      (progn
        (setq peak (car numbers) spec nil)
        (foreach number (cdr numbers) (if (> (cadr number) (cadr peak)) (setq peak number)))
        (setq
          need
          (r20-rbcell:rbt:project-residual (cadr peak) (r20-rbcell:rb2:g (quote base) p) (r20-rbcell:rb2:g (quote mode) p) nil)
          pieces
          (r20-rbcell:outside-caps (cadr cell) (nth 2 cell) cap-tree))
        (cond
          ((null pieces) (setq status (quote cap)))
          ((vl-some (quote (lambda (n) (> (r20-rbcell:rbtk:axis-delta (nth 3 n) (nth 3 peak)) 1e-06))) numbers)
            (setq status (quote conflict)))
          ((<= need 1e-08) (setq status (quote zero)))
          ((setq spec (r20-rbcell:rbtk:choose (* 100.0 need) 1e-07 allowed)) (setq status (quote demand)))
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
  r20-rbcell:frame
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
  r20-rbcell:mark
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
  r20-rbcell:label-point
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
  r20-rbcell:piece-xdata
  (row settings / direction)
  (setq direction (r20-rbcell:rb2:g (quote direction) row))
  (list
    (list
      -3
      (list
        "RBCELL"
        (quote (1000 . "CELL-AUDIT-1"))
        (quote (1000 . "GRID-DATA-1"))
        (cons 1000 (vl-symbol-name (r20-rbcell:rb2:g (quote status) row)))
        (cons 1040 (r20-rbcell:rb2:g (quote demand) row))
        (cons 1040 (r20-rbcell:rb2:g (quote spacing) settings))
        (list 1013 (cos direction) (sin direction) 0.0)
        (cons 1000 (r20-rbcell:rb2:g (quote text-layer) settings))))))

(defun
  r20-rbcell:geometry
  (audit / rows row status spec layer label pieces poly primary box size item pt dxf)
  (setq rows (r20-rbcell:rb2:g (quote cells) audit))
  (foreach
    row
    rows
    (setq status (r20-rbcell:rb2:g (quote status) row))
    (if
      (member status (quote (demand conflict over-limit)))
      (progn
        (setq
          spec
          (r20-rbcell:rb2:g (quote spec) row)
          pieces
          (r20-rbcell:rb2:g (quote pieces) row)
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
              (append (r20-rbcell:frame poly layer) (r20-rbcell:piece-xdata row (r20-rbcell:rb2:g (quote settings) audit)))
              dxf))
          (if
            (>
              (abs (r20-rbcell:rbtk:area (mapcar (quote (lambda (pt) (mapcar (quote -) pt (car poly)))) poly)))
              (abs (r20-rbcell:rbtk:area (mapcar (quote (lambda (pt) (mapcar (quote -) pt (car primary)))) primary))))
            (setq primary poly)))
        (setq
          box
          (r20-rbcell:rbtk:bounds primary)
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
              (r20-rbcell:mark
                (r20-rbcell:label-point primary)
                size
                label
                (r20-rbcell:rbtk:readable (r20-rbcell:rb2:g (quote direction) row))
                layer)
              dxf))))))
  (foreach
    item
    (r20-rbcell:rb2:g (quote unplaced) audit)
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
  r20-rbcell:draw
  (geometry / item made attempt)
  (if
    geometry
    (progn
      (r20-rbcell:rbt:need
        (and
          (r20-rbcell:rbtio:ensure-layer "RBCELL-DEMAND" 4)
          (r20-rbcell:rbtio:ensure-layer "RBCELL-CHECK" 30)
          (r20-rbcell:rbtio:ensure-layer "RBCELL-ISLAND" 151)
          (r20-rbcell:rbtio:ensure-layer "RBCELL-ISLAND-CHECK" 30)
          (or (r20-rbwf:tblsearch "APPID" "RBCELL") (regapp "RBCELL")))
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
                (r20-rbcell:rbt:need
                  (r20-rbwf:entmake
                    (if (assoc -3 item) item (append item (quote ((-3 ("RBCELL" (1000 . "CELL-AUDIT-1"))))))))
                  "核对图元写入失败。")
                (setq made (cons (entlast) made)))))
          nil))
      (if
        (vl-catch-all-error-p attempt)
        (progn (foreach item made (entdel item)) (r20-rbcell:rbt:need nil "绘制核对标记失败，本次标记已清除。")))))
  made)

(defun
  r20-rbcell:report
  (audit / rows row item counts status prior count)
  (setq rows (r20-rbcell:rb2:g (quote cells) audit))
  (foreach
    row
    rows
    (setq status (r20-rbcell:rb2:g (quote status) row) prior (assoc status counts))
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
  (princ (strcat "\n未能唯一落格：" (itoa (length (r20-rbcell:rb2:g (quote unplaced) audit))) "个数字，位置用橙圈标记。"))
  (if
    (> (r20-rbcell:rb2:g (quote skipped) audit) 0)
    (princ (strcat " 已跳过非数字或负值文字" (itoa (r20-rbcell:rb2:g (quote skipped) audit)) "个。")))
  (princ))

(defun
  r20-rbcell:literal-layer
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
  r20-rbcell:pick-cap-layers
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
        (mapcar (quote (lambda (layer) (cons 8 (r20-rbcell:literal-layer layer)))) excluded)
        (quote ((-4 . "OR>") (-4 . "NOT>")))))
    index
    0)
  (repeat
    (if picked (sslength picked) 0)
    (setq data (r20-rbwf:entget (ssname picked index) nil) index (1+ index) layer (cdr (assoc 8 data)))
    (cond
      ((member (strcase layer) excluded))
      ((not (r20-rbcell:rbtk:vertices data)) (princ (strcat "\n已略过图层「" layer "」上不支持的轮廓。")))
      ((not (member layer layers)) (setq layers (cons layer layers)))))
  (reverse layers))

(defun
  r20-rbcell:enter-cap-layers
  (excluded / input record layer layers)
  (while
    (and (setq input (getstring t "\n输入承台图层名，直接回车确认：")) (/= input ""))
    (cond
      ((not (setq record (r20-rbwf:tblsearch "LAYER" input))) (princ "\n未找到这个图层。"))
      ((member (strcase (setq layer (cdr (assoc 2 record)))) excluded) (princ "\n计算网格和数字图层不能选为承台图层。"))
      ((not (member layer layers)) (setq layers (cons layer layers)) (princ (strcat "\n已添加承台图层：" layer)))))
  (reverse layers))

(defun
  r20-rbcell:cap-layer-selection
  (mode mesh-layer text-layer / excluded layers layer)
  (setq
    excluded
    (mapcar (quote strcase) (list mesh-layer text-layer))
    layers
    (if (= mode "P") (r20-rbcell:pick-cap-layers excluded) (r20-rbcell:enter-cap-layers excluded)))
  (r20-rbcell:rbt:need layers "未选承台图层。需要跳过承台时，请在承台边界选择 N。")
  (princ (strcat "\n已确认 " (itoa (length layers)) " 个承台图层："))
  (foreach layer layers (princ (strcat "\n  " layer)))
  layers)

(defun
  r20-rbwf01:settings
  (box / en data text-layer mesh-layer mode unit base diameter interval spacing cap-mode cap-layers)
  (setq en (car (entsel "\n点框内一个计算数字：")) data (if en (r20-rbwf:entget en nil)))
  (r20-rbcell:rbt:need
    (and
      data
      (= (cdr (assoc 0 data)) "TEXT")
      (r20-rbcell:rbtf:number (r20-rbcell:rbtf:text data))
      (r20-rbcell:rbz:within (r20-rbcell:rbtk:anchor data) box))
    "请选择框内纯数字TEXT。")
  (setq text-layer (cdr (assoc 8 data)) en (car (entsel "\n点框内一个计算网格的边：")) data (if en (r20-rbwf:entget en nil)))
  (r20-rbcell:rbt:need (and data (r20-rbcell:rbtk:vertices data) (r20-rbcell:rbtio:mesh-near data box)) "请选择框内闭合三角形或四边形网格。")
  (setq mesh-layer (cdr (assoc 8 data)) base 0.0)
  (initget "T R")
  (setq mode (if (= (r20-rbwf:getkword "\n数字含义 [总需求T/附加差值R]<R>：") "T") "Total" "Residual"))
  (initget "C M")
  (setq unit (if (= (r20-rbwf:getkword "\n面积单位 [平方厘米每米C/平方毫米每米M]<C>：") "M") "MM2" "CM2"))
  (if
    (= mode "Total")
    (progn
      (initget 7)
      (setq diameter (r20-rbwf:getreal "\n通长筋直径(mm)："))
      (initget 7)
      (setq interval (r20-rbwf:getreal "\n通长筋间距(mm)："))
      (setq base (/ (r20-rbcell:rbtk:bar-area diameter interval) 100.0))))
  (initget 6)
  (setq spacing (r20-rbwf:getreal (strcat "\n附加筋间距(mm)<" (rtos (if interval interval 160.0) 2 3) ">：")))
  (initget "A P L N")
  (setq cap-mode (r20-rbwf:getkword "\n承台边界 [自动识别A/选图层P/输层名L/不设N]<A>："))
  (if
    (member cap-mode (quote ("P" "L")))
    (setq cap-layers (r20-rbcell:cap-layer-selection cap-mode mesh-layer text-layer) cap-mode "P"))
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
  r20-rbcell:islands
  (settings window audit / input selection groups placed-diagnostics)
  (setq
    input
    (r20-rbcell:island-read
      (list (r20-rbcell:rb2:g (quote text-layer) settings) (r20-rbcell:rb2:g (quote mesh-layer) settings)))
    selection
    (r20-rbcell:island-collect input window)
    groups
    (r20-rbcell:island-groups (cadr input) (car selection) (cadr selection) (nth 3 selection))
    placed-diagnostics
    (mapcar (quote (lambda (number) (nth 2 number))) (r20-rbcell:rb2:g (quote unplaced) audit)))
  (r20-rbcell:island-preview
    groups
    (vl-remove-if (quote (lambda (point) (member point placed-diagnostics))) (nth 2 selection))))

(defun
  r20-rbwf01:entry
  (/ *error* a b window box p choice input audit geometry islands *r20-rbcell-rbtk-last-error* *r20-rbcell-rbt-mesh-layer*)
  (defun
    *error*
    (msg) (setq *r20-rbwf-last-error* msg)
    (princ (strcat "\n逐格核对停止：" (if *r20-rbcell-rbtk-last-error* *r20-rbcell-rbtk-last-error* msg)))
    (princ))
  (r20-rbcell:rbt:need (> (getvar "CVPORT") 1) "请在模型空间使用。")
  (setq a (r20-rbwf:getpoint "\n框选计算图，第一个角点："))
  (r20-rbcell:rbt:need a "已取消。")
  (setq b (r20-rbwf:getcorner a "\n对角点："))
  (r20-rbcell:rbt:need b "已取消。")
  (setq
    window
    (r20-rbcell:rbtk:bounds (list a b))
    box
    (r20-rbcell:rbtk:bounds
      (mapcar
        (quote (lambda (point) (trans point 1 0)))
        (list a b (list (car a) (cadr b)) (list (car b) (cadr a)))))
    p
    *r20-rbcell-settings*)
  (r20-rbcell:rbt:need (and (> (nth 2 window) (car window)) (> (nth 3 window) (cadr window))) "请框出有面积的范围。")
  (if
    p
    (progn
      (princ
        (strcat
          "\n已存条件："
          (if (= (r20-rbcell:rb2:g (quote mode) p) "Total") "总需求扣通长" "附加差值")
          "，单位 "
          (r20-rbcell:rb2:g (quote unit) p)
          "，附加筋间距 "
          (rtos (r20-rbcell:rb2:g (quote spacing) p) 2 2)
          " mm。"))
      (initget "K C")
      (setq choice (r20-rbwf:getkword "\n沿用K/重设C [K/C]<K>："))))
  (if (or (null p) (= choice "C")) (setq p (r20-rbcell:settings box)))
  (setq
    input
    (r20-rbcell:rb2:read box p)
    input
    (cons
      (vl-remove-if-not (quote (lambda (number) (r20-rbcell:island-in-window (nth 2 number) window))) (car input))
      (cdr input)))
  (r20-rbcell:rbt:need (car input) "框内没有可核对的计算数字。")
  (setq
    audit
    (r20-rbcell:analyze input p *r20-rbcell-rbtk-config*)
    islands
    (r20-rbcell:islands p window audit)
    geometry
    (r20-rbcell:geometry audit))
  (r20-rbcell:draw (append (car islands) geometry))
  (princ
    (strcat
      "\n完整孤岛 "
      (itoa (cadr islands))
      " 片，连到框外 "
      (itoa (nth 2 islands))
      " 片，轮廓待核 "
      (itoa (nth 3 islands))
      " 片。"))
  (setq *r20-rbcell-settings* p *r20-rbcell-last* audit)
  (r20-rbcell:report audit)
  (if geometry (princ "\n蓝色为孤岛，青色为逐格建议，橙色为待核。下一步运行RBZONE。RBCELLCLEAR可清除本步预览。"))
  (princ))

(defun r20-rbcell:settings (box / settings)
  (setq settings (r20-rbwf01:settings box))
  (r20-rbwf:basic-settings settings))

(defun r20-rbzone:rb2:g (k p) (cdr (assoc k p)))

(defun r20-rbzone:rb2:put (k v p) (if (assoc k p) (subst (cons k v) (assoc k p) p) (cons (cons k v) p)))

(defun
  r20-rbzone:rb2:query
  (box tree / out cell)
  (if
    (and tree (r20-rbzone:rbt:bounds-overlap box (car tree)))
    (if
      (cadr tree)
      (progn
        (foreach cell (cadr tree) (if (r20-rbzone:rbt:bounds-overlap box (nth 2 cell)) (setq out (cons cell out))))
        out)
      (append (r20-rbzone:rb2:query box (nth 2 tree)) (r20-rbzone:rb2:query box (nth 3 tree))))))

(defun
  r20-rbzone:rbt:bounds-overlap
  (a b)
  (and (< (car a) (nth 2 b)) (< (car b) (nth 2 a)) (< (cadr a) (nth 3 b)) (< (cadr b) (nth 3 a))))

(defun
  r20-rbzone:rbt:clean-poly
  (ps / result p)
  (foreach p ps (if (or (null result) (> (distance p (car result)) 1e-05)) (setq result (cons p result))))
  (setq result (reverse result))
  (if
    (and (> (length result) 1) (< (distance (car result) (last result)) 1e-05))
    (setq result (reverse (cdr (reverse result)))))
  (if (and (>= (length result) 3) (> (abs (r20-rbzone:rbtk:area result)) 0.0001)) result))

(defun
  r20-rbzone:rbt:conform
  (polys / allpoints points item p tail a b len2 ratio candidates q vertices)
  (foreach item polys (foreach p (cadr item) (setq allpoints (cons p allpoints))))
  (setq allpoints (r20-rbzone:rbtk:sorted allpoints))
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
                (<= (abs (r20-rbzone:rbtk:cross a b p)) (* 0.001 (sqrt len2))))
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
      (cons (list (car item) vertices (r20-rbzone:rbtk:bounds vertices)) points)))
  (reverse points))

(defun
  r20-rbzone:rbt:half
  (ps a b sign / out prev dp dc curr ratio hit)
  (if
    ps
    (progn
      (setq prev (last ps) dp (* sign (r20-rbzone:rbtk:cross a b prev)))
      (foreach
        curr
        ps
        (setq dc (* sign (r20-rbzone:rbtk:cross a b curr)))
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
      (r20-rbzone:rbt:clean-poly (reverse out)))))

(defun
  r20-rbzone:rbt:intersection
  (subject clip / tail remaining)
  (if (< (r20-rbzone:rbtk:area clip) 0.0) (setq clip (reverse clip)))
  (setq remaining subject tail (append clip (list (car clip))))
  (while
    (and remaining (cdr tail))
    (setq remaining (r20-rbzone:rbt:half remaining (car tail) (cadr tail) 1.0) tail (cdr tail)))
  remaining)

(defun r20-rbzone:rbt:need (test message) (if (not test) (r20-rbzone:rbtk:fail message)))

(defun
  r20-rbzone:rbtf:locked
  (layer / data)
  (setq data (r20-rbwf:tblsearch "LAYER" layer))
  (or (null data) (/= 0 (logand 4 (cdr (assoc 70 data))))))

(defun
  r20-rbzone:rbtf:number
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
  r20-rbzone:rbtf:text
  (data / result pair)
  (setq result "")
  (foreach pair data (if (member (car pair) (quote (1 3))) (setq result (strcat result (cdr pair)))))
  result)

(defun
  r20-rbzone:rbtio:ensure-layer
  (name color)
  (if
    (r20-rbwf:tblsearch "LAYER" name)
    (not (r20-rbzone:rbtf:locked name))
    (r20-rbwf:entmake
      (list
        (quote (0 . "LAYER"))
        (quote (100 . "AcDbSymbolTableRecord"))
        (quote (100 . "AcDbLayerTableRecord"))
        (cons 2 name)
        (quote (70 . 0))
        (cons 62 color)
        (quote (6 . "Continuous"))))))

(defun
  r20-rbzone:rbtk:allowed
  (/ dia spacing result)
  (foreach
    dia
    (r20-rbzone:rbtk:cfg (quote diameters))
    (foreach
      spacing
      (r20-rbzone:rbtk:cfg (quote spacings))
      (setq result (cons (list (r20-rbzone:rbtk:bar-area dia spacing) dia spacing) result))))
  (vl-sort
    result
    (quote
      (lambda (a b) (r20-rbzone:rbtk:less (list (car a) (cadr a) (- (caddr a))) (list (car b) (cadr b) (- (caddr b))))))))

(defun
  r20-rbzone:rbtk:anchor
  (data / h v p)
  (setq h (if (assoc 72 data) (cdr (assoc 72 data)) 0) v (if (assoc 73 data) (cdr (assoc 73 data)) 0))
  (if
    (and (= (cdr (assoc 0 data)) "TEXT") (r20-rbzone:rbtk:xy data) (not (member h (quote (3 5)))))
    (progn
      (setq p (cdr (assoc (if (or (/= h 0) (/= v 0)) 11 10) data)))
      (if (and p (or (< (length p) 3) (< (abs (caddr p)) 1e-06))) (list (car p) (cadr p))))))

(defun r20-rbzone:rbtk:angle-key (angle) (r20-rbzone:rbtk:round-even (/ (r20-rbzone:rbtk:axis-angle angle) 1e-06)))

(defun
  r20-rbzone:rbtk:area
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
  r20-rbzone:rbtk:axis-angle
  (angle)
  (setq angle (rem angle pi))
  (if (< angle 0.0) (setq angle (+ angle pi)))
  (if (< (min angle (- pi angle)) 1e-10) 0.0 angle))

(defun r20-rbzone:rbtk:bar-area (diameter spacing) (/ (* (/ (* pi (* diameter diameter)) 4.0) 1000.0) spacing))

(defun
  r20-rbzone:rbtk:boundary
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
    (r20-rbzone:rbtk:sorted handles)
    (setq vertices (r20-rbzone:rbtk:get handle polygons))
    (if (< (r20-rbzone:rbtk:area vertices) 0) (setq vertices (reverse vertices)))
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
        (r20-rbzone:rbtk:pkey a tol)
        kb
        (r20-rbzone:rbtk:pkey b tol)
        coordinates
        (cons (list ka counter a) (cons (list kb (1+ counter) b) coordinates))
        counter
        (+ counter 2)
        edges
        (cons (list (if (r20-rbzone:rbtk:less ka kb) (list ka kb) (list kb ka)) handle ka kb) edges))))
  (setq ordered (r20-rbzone:rbtk:sorted coordinates))
  (while
    ordered
    (setq key (caar ordered) coords (cons (cons key (caddar ordered)) coords))
    (while (and ordered (equal key (caar ordered))) (setq ordered (cdr ordered))))
  (setq coords (r20-rbzone:rbtk:map coords) ordered (r20-rbzone:rbtk:sorted edges))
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
      (t (r20-rbzone:rbtk:fail "网格边重复或重叠，无法生成可靠边界。"))))
  (setq pending (r20-rbzone:rbtk:sorted pending))
  (foreach edge pending (setq outpairs (cons edge outpairs) inpairs (cons (reverse edge) inpairs)))
  (setq outgoing (r20-rbzone:rbtk:relations outpairs) incoming (r20-rbzone:rbtk:relations inpairs))
  (foreach
    edge
    pending
    (setq ka (car edge) kb (cadr edge))
    (if
      (/= (length (r20-rbzone:rbtk:get ka outgoing)) (length (r20-rbzone:rbtk:get ka incoming)))
      (r20-rbzone:rbtk:fail "网格边界不平衡，请检查网格是否连续。"))
    (setq
      a
      (r20-rbzone:rbtk:get ka coords)
      b
      (r20-rbzone:rbtk:get kb coords)
      reverse-angle
      (atan (- (cadr a) (cadr b)) (- (car a) (car b)))
      best
      nil
      best-delta
      nil)
    (foreach
      candidate
      (r20-rbzone:rbtk:get kb outgoing)
      (setq
        a
        (r20-rbzone:rbtk:get candidate coords)
        delta
        (rem (- reverse-angle (atan (- (cadr a) (cadr b)) (- (car a) (car b)))) (* 2.0 pi)))
      (if (< delta 0) (setq delta (+ delta (* 2.0 pi))))
      (if
        (or (null best) (< delta best-delta) (and (= delta best-delta) (r20-rbzone:rbtk:less candidate best)))
        (setq best candidate best-delta delta)))
    (setq successor (list kb best) successors (cons (cons edge successor) successors) used (cons successor used)))
  (if (/= (length (r20-rbzone:rbtk:sorted used)) (length pending)) (r20-rbzone:rbtk:fail "网格边界存在交叉或不连续，未绘图。"))
  (setq tree (r20-rbzone:rbtk:map successors))
  (while
    pending
    (setq start (car pending) current start walk nil count 0)
    (while
      (or (= count 0) (not (equal current start)))
      (if (not (member current pending)) (r20-rbzone:rbtk:fail "网格边界未闭合，未绘图。"))
      (setq
        walk
        (cons (car current) walk)
        pending
        (vl-remove current pending)
        current
        (r20-rbzone:rbtk:get current tree)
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
            (mapcar (quote (lambda (k) (r20-rbzone:rbtk:get k coords))) part)
            stack
            hit)
          (if
            (or (< (length points) 3) (< (abs (r20-rbzone:rbtk:area points)) (* tol tol)))
            (r20-rbzone:rbtk:fail "网格边界退化，未绘图。"))
          (setq loops (cons points loops)))
        (setq stack (cons key stack)))))
  (reverse loops))

(defun
  r20-rbzone:rbtk:bounds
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
  r20-rbzone:rbtk:box-union
  (a b)
  (if a (list (min (car a) (car b)) (min (cadr a) (cadr b)) (max (nth 2 a) (nth 2 b)) (max (nth 3 a) (nth 3 b))) b))

(defun r20-rbzone:rbtk:cfg (key) (cdr (assoc key *r20-rbzone-rbtk-config*)))

(defun
  r20-rbzone:rbtk:choose
  (deficit epsilon allowed / found)
  (while
    (and allowed (null found))
    (if (>= (+ (caar allowed) epsilon) deficit) (setq found (cdar allowed)))
    (setq allowed (cdr allowed)))
  found)

(defun
  r20-rbzone:rbtk:cross
  (a b c)
  (- (* (- (car b) (car a)) (- (cadr c) (cadr b))) (* (- (cadr b) (cadr a)) (- (car c) (car b)))))

(defun r20-rbzone:rbtk:drop (n items) (repeat n (setq items (cdr items))) items)

(defun r20-rbzone:rbtk:fail (message) (setq *r20-rbwf-last-error* message) (setq *r20-rbzone-rbtk-last-error* message) (exit))

(defun
  r20-rbzone:rbtk:get
  (key tree / found result entry)
  (while
    (and tree (not found))
    (setq entry (car tree))
    (cond
      ((equal key (car entry)) (setq result (cdr entry) found t))
      ((r20-rbzone:rbtk:less key (car entry)) (setq tree (cadr tree)))
      (t (setq tree (caddr tree)))))
  result)

(defun
  r20-rbzone:rbtk:index
  (cells / box cell axis ordered half left right)
  (foreach cell cells (setq box (r20-rbzone:rbtk:box-union box (nth 2 cell))))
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
        (r20-rbzone:rbtk:index (r20-rbzone:rbtk:take half ordered))
        right
        (r20-rbzone:rbtk:index (r20-rbzone:rbtk:drop half ordered)))
      (list box nil left right))))

(defun
  r20-rbzone:rbtk:inside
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
  r20-rbzone:rbtk:less
  (a b)
  (cond
    ((equal a b) nil)
    ((and (listp a) (listp b))
      (while (and a b (equal (car a) (car b))) (setq a (cdr a) b (cdr b)))
      (cond ((null a) (not (null b))) ((null b) nil) (t (r20-rbzone:rbtk:less (car a) (car b)))))
    (t (< a b))))

(defun
  r20-rbzone:rbtk:local-points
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
  r20-rbzone:rbtk:map
  (entries / *r20-rbzone-rbtk-map-tail*)
  (setq *r20-rbzone-rbtk-map-tail* (vl-sort entries (quote (lambda (a b) (r20-rbzone:rbtk:less (car a) (car b))))))
  (r20-rbzone:rbtk:map-count (length *r20-rbzone-rbtk-map-tail*)))

(defun
  r20-rbzone:rbtk:map-count
  (n / left entry right half)
  (if
    (> n 0)
    (progn
      (setq
        half
        (fix (/ n 2))
        left
        (r20-rbzone:rbtk:map-count half)
        entry
        (car *r20-rbzone-rbtk-map-tail*)
        *r20-rbzone-rbtk-map-tail*
        (cdr *r20-rbzone-rbtk-map-tail*)
        right
        (r20-rbzone:rbtk:map-count (- n half 1)))
      (list entry left right))))

(defun
  r20-rbzone:rbtk:pkey
  (p tol)
  (list (r20-rbzone:rbtk:round-even (/ (car p) tol)) (r20-rbzone:rbtk:round-even (/ (cadr p) tol))))

(defun
  r20-rbzone:rbtk:readable
  (angle)
  (setq angle (rem angle (* 2.0 pi)))
  (if (< angle 0) (setq angle (+ angle (* 2.0 pi))))
  (if (and (> angle (/ pi 2.0)) (<= angle (* pi 1.5))) (rem (+ angle pi) (* 2.0 pi)) angle))

(defun
  r20-rbzone:rbtk:relations
  (pairs / ordered key vals entries pair)
  (setq ordered (r20-rbzone:rbtk:sorted pairs))
  (while
    ordered
    (setq key (caar ordered) vals nil)
    (while (and ordered (equal key (caar ordered))) (setq vals (cons (cadar ordered) vals) ordered (cdr ordered)))
    (setq entries (cons (cons key (reverse vals)) entries)))
  (r20-rbzone:rbtk:map entries))

(defun
  r20-rbzone:rbtk:round-even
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

(defun r20-rbzone:rbtk:sorted (items) (vl-sort items (quote r20-rbzone:rbtk:less)))

(defun
  r20-rbzone:rbtk:take
  (n items / out)
  (repeat n (setq out (cons (car items) out) items (cdr items)))
  (reverse out))

(defun
  r20-rbzone:rbtk:world-point
  (p origin angle)
  (list
    (+ (car origin) (* (cos angle) (car p)) (- (* (sin angle) (cadr p))))
    (+ (cadr origin) (* (sin angle) (car p)) (* (cos angle) (cadr p)))))

(defun
  r20-rbzone:rbtk:xy
  (data / normal)
  (setq normal (cdr (assoc 210 data)))
  (or (null normal) (equal normal (quote (0.0 0.0 1.0)) 1e-09)))

(defun
  r20-rbzone:rbz:within
  (point box)
  (and box (<= (car box) (car point) (nth 2 box)) (<= (cadr box) (cadr point) (nth 3 box))))

(defun
  r20-rbzone:frame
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
  r20-rbzone:mark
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
  r20-rbzone:label-point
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

(defun r20-rbzone:near (box) (list (- (car box) 0.01) (- (cadr box) 0.01) (+ (nth 2 box) 0.01) (+ (nth 3 box) 0.01)))

(defun r20-rbzone:span (box axis) (- (nth (+ axis 2) box) (nth axis box)))

(defun r20-rbzone:overlap (a b axis) (- (min (nth (+ axis 2) a) (nth (+ axis 2) b)) (max (nth axis a) (nth axis b))))

(defun
  r20-rbzone:edge-touch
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
          (<= (abs (r20-rbzone:rbtk:cross p q u)) (* tol (distance p q)))
          (<= (abs (r20-rbzone:rbtk:cross p q v)) (* tol (distance p q))))
        (setq shared t))))
  shared)

(defun
  r20-rbzone:spec-options
  (spacing config / *r20-rbzone-rbtk-config*)
  (setq *r20-rbzone-rbtk-config* (r20-rbzone:rb2:put (quote spacings) (list spacing) config))
  (r20-rbzone:rbtk:allowed))

(defun
  r20-rbzone:lower-first
  (a b)
  (if
    (= (nth 5 a) (nth 5 b))
    (r20-rbzone:rbtk:less (list (nth 2 a) (car a)) (list (nth 2 b) (car b)))
    (< (nth 5 a) (nth 5 b))))

(defun
  r20-rbzone:visited
  (id lo hi node / mid)
  (if
    node
    (if
      (= lo hi)
      t
      (progn
        (setq mid (+ lo (fix (/ (- hi lo) 2))))
        (if (<= id mid) (r20-rbzone:visited id lo mid (car node)) (r20-rbzone:visited id (1+ mid) hi (cdr node)))))))

(defun
  r20-rbzone:visit
  (id lo hi node / mid)
  (if
    (= lo hi)
    t
    (progn
      (setq mid (+ lo (fix (/ (- hi lo) 2))))
      (if
        (<= id mid)
        (cons (r20-rbzone:visit id lo mid (car node)) (cdr node))
        (cons (car node) (r20-rbzone:visit id (1+ mid) hi (cdr node)))))))

(defun
  r20-rbzone:components
  (zones last-id spread / tree used out seed front current peer pieces bounds area low high)
  (setq tree (r20-rbzone:rbtk:index zones))
  (foreach
    seed
    (vl-sort zones (quote r20-rbzone:lower-first))
    (if
      (not (r20-rbzone:visited (car seed) 1 last-id used))
      (progn
        (setq
          used
          (r20-rbzone:visit (car seed) 1 last-id used)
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
            (r20-rbzone:rbtk:box-union bounds (nth 2 current))
            area
            (+ area (nth 3 current))
            low
            (min low (nth 4 current))
            high
            (max high (nth 5 current)))
          (foreach
            peer
            (r20-rbzone:rb2:query (r20-rbzone:near (nth 2 current)) tree)
            (if
              (and
                (<= (- (nth 5 peer) (nth 5 seed)) (+ spread 1e-08))
                (not (r20-rbzone:visited (car peer) 1 last-id used))
                (r20-rbzone:edge-touch (caadr current) (caadr peer)))
              (setq used (r20-rbzone:visit (car peer) 1 last-id used) front (cons peer front)))))
        (setq out (cons (list (car seed) (reverse pieces) bounds area low high) out)))))
  (reverse out))

(defun
  r20-rbzone:overlaps
  (atoms / tree a b origin pa pb hits)
  (setq tree (r20-rbzone:rbtk:index atoms))
  (foreach
    a
    atoms
    (foreach
      b
      (r20-rbzone:rb2:query (nth 2 a) tree)
      (if
        (and
          (> (car b) (car a))
          (> (r20-rbzone:overlap (nth 2 a) (nth 2 b) 0) 0.0)
          (> (r20-rbzone:overlap (nth 2 a) (nth 2 b) 1) 0.0))
        (progn
          (setq
            origin
            (caadr a)
            pa
            (mapcar (quote (lambda (p) (mapcar (quote -) p origin))) (cadr a))
            pb
            (mapcar (quote (lambda (p) (mapcar (quote -) p origin))) (cadr b)))
          (if
            (> (abs (r20-rbzone:rbtk:area (r20-rbzone:rbt:intersection pa pb))) 0.01)
            (setq hits (cons (car a) (cons (car b) hits))))))))
  hits)

(defun
  r20-rbzone:ordered-keys
  (tree tail)
  (if tree (r20-rbzone:ordered-keys (cadr tree) (cons (caar tree) (r20-rbzone:ordered-keys (caddr tree) tail))) tail))

(defun
  r20-rbzone:plan
  (audit spread / row id atoms atom poly demand angle bad excluded entries item tree part origin zones out blocked)
  (setq id 0 blocked 0)
  (foreach
    row
    (r20-rbzone:rb2:g (quote cells) audit)
    (cond
      ((eq (r20-rbzone:rb2:g (quote status) row) (quote demand))
        (setq demand (r20-rbzone:rb2:g (quote demand) row) angle (r20-rbzone:rb2:g (quote direction) row))
        (foreach
          poly
          (r20-rbzone:rb2:g (quote pieces) row)
          (setq
            id
            (1+ id)
            atoms
            (cons (list id poly (r20-rbzone:rbtk:bounds poly) demand angle (r20-rbzone:rb2:g (quote island) row)) atoms))))
      ((member (r20-rbzone:rb2:g (quote status) row) (quote (over-limit conflict))) (setq blocked (1+ blocked)))))
  (setq bad (r20-rbzone:overlaps atoms))
  (foreach
    atom
    atoms
    (if
      (member (car atom) bad)
      (setq excluded (cons (cadr atom) excluded))
      (setq
        entries
        (cons (list (list (if (nth 5 atom) (nth 5 atom) 0) (r20-rbzone:rbtk:angle-key (nth 4 atom))) atom) entries))))
  (setq tree (r20-rbzone:rbtk:relations entries))
  (foreach
    item
    (r20-rbzone:ordered-keys tree nil)
    (setq part (r20-rbzone:rbtk:get item tree) origin (caadar part) angle (nth 4 (car part)) zones nil)
    (foreach
      atom
      part
      (setq
        poly
        (r20-rbzone:rbtk:local-points (cadr atom) origin angle)
        demand
        (nth 3 atom)
        zones
        (cons
          (list (car atom) (list poly) (r20-rbzone:rbtk:bounds poly) (abs (r20-rbzone:rbtk:area poly)) demand demand)
          zones)))
    (setq out (cons (list origin angle (r20-rbzone:components zones id spread)) out)))
  (list (reverse out) excluded (+ blocked (length (r20-rbzone:rb2:g (quote unplaced) audit)))))

(defun
  r20-rbzone:trace
  (zone conform / members id poly indexed loops area outer)
  (setq members (cadr zone) id 0 area 0.0 outer 0)
  (foreach poly members (setq id (1+ id) indexed (cons (list id poly (r20-rbzone:rbtk:bounds poly)) indexed)))
  (if conform (setq indexed (r20-rbzone:rbt:conform indexed)))
  (setq
    loops
    (r20-rbzone:rbtk:boundary
      (mapcar (quote car) indexed)
      (r20-rbzone:rbtk:map (mapcar (quote (lambda (item) (cons (car item) (cadr item)))) indexed))
      0.001))
  (foreach
    poly
    loops
    (setq area (+ area (r20-rbzone:rbtk:area poly)))
    (if (> (r20-rbzone:rbtk:area poly) 0.0) (setq outer (1+ outer))))
  (if (and (= outer 1) (<= (abs (- area (nth 3 zone))) (max 1.0 (* 1e-07 (nth 3 zone))))) loops))

(defun
  r20-rbzone:outline
  (zone / loops *r20-rbzone-rbtk-last-error*)
  (if
    (= (length (cadr zone)) 1)
    (cadr zone)
    (progn
      (setq loops (vl-catch-all-apply (quote r20-rbzone:trace) (list zone nil)))
      (if (vl-catch-all-error-p loops) (setq loops nil))
      (if
        (and (null loops) (<= (length (cadr zone)) 200))
        (progn
          (setq loops (vl-catch-all-apply (quote r20-rbzone:trace) (list zone t)))
          (if (vl-catch-all-error-p loops) (setq loops nil))))
      loops)))

(defun
  r20-rbzone:split-edges
  (members / id nodes poly point tree out split tail a b edge len t0 pts entry)
  (setq id 0)
  (foreach
    poly
    members
    (foreach point poly (setq id (1+ id) nodes (cons (list id point (r20-rbzone:rbtk:bounds (list point))) nodes))))
  (setq tree (r20-rbzone:rbtk:index nodes))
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
          (r20-rbzone:rb2:query (r20-rbzone:near (r20-rbzone:rbtk:bounds (list a b))) tree)
          (setq
            point
            (cadr entry)
            t0
            (/ (+ (* (car edge) (- (car point) (car a))) (* (cadr edge) (- (cadr point) (cadr a)))) len))
          (if
            (and (> t0 0.001) (< t0 (- len 0.001)) (<= (abs (r20-rbzone:rbtk:cross a b point)) (* 0.001 len)))
            (setq pts (cons (list t0 point) pts)))))
      (setq split (cons a split))
      (foreach
        entry
        (r20-rbzone:rbtk:sorted pts)
        (if (> (distance (cadr entry) (car split)) 0.001) (setq split (cons (cadr entry) split)))))
    (setq out (cons (reverse split) out)))
  (reverse out))

(defun
  r20-rbzone:no-folds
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
        (cons (list id segment (r20-rbzone:rbtk:bounds segment)) edges))))
  (setq tree (r20-rbzone:rbtk:index edges))
  (while
    (and edges (not fold))
    (setq edge (car edges) edges (cdr edges))
    (foreach
      peer
      (r20-rbzone:rb2:query (r20-rbzone:near (nth 2 edge)) tree)
      (if (and (> (car peer) (car edge)) (r20-rbzone:edge-touch (cadr edge) (cadr peer))) (setq fold t))))
  (not fold))

(defun
  r20-rbzone:snap-piece
  (poly tol offset / result point key)
  (foreach
    point
    poly
    (setq key (mapcar (quote (lambda (n) (* n tol))) (r20-rbzone:rbtk:pkey (mapcar (quote -) point offset) tol)))
    (if (not (equal key (car result))) (setq result (cons key result))))
  (if (equal (car result) (last result)) (setq result (cdr result)))
  (reverse result))

(defun
  r20-rbzone:snapped-zone
  (zone tol offset / result poly snapped bounds width height invalid)
  (foreach
    poly
    (cadr zone)
    (setq snapped (r20-rbzone:snap-piece poly tol offset))
    (if
      (and (>= (length snapped) 3) (> (abs (r20-rbzone:rbtk:area snapped)) (* tol tol)))
      (setq result (cons snapped result))
      (progn
        (setq bounds (r20-rbzone:rbtk:bounds poly) width (r20-rbzone:span bounds 0) height (r20-rbzone:span bounds 1))
        (if (> (abs (r20-rbzone:rbtk:area poly)) (* tol (+ width height tol))) (setq invalid t)))))
  (if (and result (not invalid)) (cons (car zone) (cons (reverse result) (cddr zone)))))

(defun
  r20-rbzone:remove-retraces
  (poly tol / count scan remaining changed)
  (setq changed t)
  (while
    (and changed (> (setq count (length poly)) 4))
    (setq scan (append poly poly) remaining count changed nil)
    (while
      (and (> remaining 0) (not changed))
      (if
        (and (<= (distance (car scan) (caddr scan)) tol) (> (distance (car scan) (cadr scan)) (* 10.0 tol)))
        (setq poly (cons (car scan) (r20-rbzone:rbtk:take (- count 3) (cdddr scan))) changed t)
        (setq scan (cdr scan) remaining (1- remaining)))))
  poly)

(defun
  r20-rbzone:try-split
  (zone tol / result cleaned *r20-rbzone-rbtk-last-error*)
  (setq
    result
    (vl-catch-all-apply
      (quote (lambda () (r20-rbzone:trace (cons (car zone) (cons (r20-rbzone:split-edges (cadr zone)) (cddr zone))) nil)))
      nil))
  (if
    (and (not (vl-catch-all-error-p result)) result)
    (progn
      (setq
        cleaned
        (if tol (mapcar (quote (lambda (poly) (r20-rbzone:remove-retraces poly (* 1.5 tol)))) result) result))
      (if
        (and
          (vl-every
            (quote (lambda (pair) (> (* (r20-rbzone:rbtk:area (car pair)) (r20-rbzone:rbtk:area (cadr pair))) 0.0)))
            (mapcar (quote list) result cleaned))
          (<=
            (abs (- (apply (quote +) (mapcar (quote r20-rbzone:rbtk:area) cleaned)) (nth 3 zone)))
            (max 1.0 (* 1e-07 (nth 3 zone))))
          (r20-rbzone:no-folds cleaned))
        cleaned))))

(defun
  r20-rbzone:zone-outline
  (zone / result tol phase offset snapped previous-error)
  (if
    (= (length (cadr zone)) 1)
    (cadr zone)
    (progn
      (setq previous-error *r20-rbwf-last-error* result (r20-rbzone:try-split zone nil))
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
              (setq snapped (r20-rbzone:snapped-zone zone tol offset)))
            (if
              (setq result (r20-rbzone:try-split snapped tol))
              (setq
                result
                (mapcar
                  (quote (lambda (poly) (mapcar (quote (lambda (pt) (mapcar (quote +) pt offset))) poly)))
                  result))))))
      (if
        (null result)
        (progn
          (setq result (r20-rbzone:outline zone))
          (if (and result (not (r20-rbzone:no-folds result))) (setq result nil))))
      (if result (setq *r20-rbwf-last-error* previous-error))
      result)))

(defun
  r20-rbzone:corners
  (box)
  (list
    (list (car box) (cadr box))
    (list (nth 2 box) (cadr box))
    (list (nth 2 box) (nth 3 box))
    (list (car box) (nth 3 box))))

(defun
  r20-rbzone:source-box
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
    (r20-rbzone:rbtk:bounds
      (mapcar
        (quote (lambda (p) (r20-rbzone:rbtk:world-point p start angle)))
        (r20-rbzone:corners
          (list
            (- (caar measured) (* 0.15 h))
            (- (cadar measured) (* 0.15 h))
            (+ (caadr measured) (* 0.15 h))
            (+ (cadadr measured) (* 0.15 h))))))))

(defun
  r20-rbzone:center
  (poly / n)
  (setq n (float (length poly)))
  (list (/ (apply (quote +) (mapcar (quote car) poly)) n) (/ (apply (quote +) (mapcar (quote cadr) poly)) n)))

(defun
  r20-rbzone:sites
  (piece / center out p q tail)
  (setq center (r20-rbzone:center piece) out (list center) tail (append piece (list (car piece))))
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
  r20-rbzone:label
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
    (min 180.0 (/ (min (r20-rbzone:span (nth 2 zone) 0) (r20-rbzone:span (nth 2 zone) 1)) 5.0))
    center
    (r20-rbzone:center (r20-rbzone:corners (nth 2 zone)))
    metrics
    (textbox (list (quote (0 . "TEXT")) (quote (7 . "Standard")) (cons 1 label) (quote (40 . 1.0))))
    w
    (if metrics (+ (- (caadr metrics) (caar metrics)) 0.3) (strlen label))
    h
    (if metrics (+ (- (cadadr metrics) (cadar metrics)) 0.35) 1.5))
  (foreach piece (cadr zone) (foreach p (r20-rbzone:sites piece) (setq options (cons (cons p piece) options))))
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
              (setq corner (r20-rbzone:corners (append (mapcar (quote -) p dims) (mapcar (quote +) p dims))))
              (vl-every
                (quote (lambda (pt) (eq (quote inside) (r20-rbzone:rbtk:inside pt (cdr candidate) 0.001))))
                corner)
              (not
                (r20-rbzone:rb2:query
                  (r20-rbzone:rbtk:bounds
                    (mapcar (quote (lambda (pt) (r20-rbzone:rbtk:world-point pt (car item) (cadr item)))) corner))
                  obstacles)))
            (setq
              best
              score
              result
              (r20-rbzone:mark
                (r20-rbzone:rbtk:world-point p (car item) (cadr item))
                size
                label
                (r20-rbzone:rbtk:readable (cadr item))
                layer)))))))
  result)

(defun
  r20-rbzone:preview-with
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
  (setq allowed (r20-rbzone:spec-options spacing config) fallbacks 0 count 0 crowded 0)
  (foreach poly (cadr plan) (setq geometry (cons (r20-rbzone:frame poly "RBZONE-CHECK") geometry)))
  (foreach
    item
    (car plan)
    (foreach
      zone
      (nth 2 item)
      (setq count (1+ count) loops (r20-rbzone:zone-outline zone) layer (if loops "RBZONE-PREVIEW" "RBZONE-CHECK"))
      (if loops (setq verified (cons (cons (car zone) loops) verified)) (setq fallbacks (1+ fallbacks)))
      (foreach
        poly
        (if loops loops (cadr zone))
        (setq
          geometry
          (cons
            (r20-rbzone:frame
              (mapcar (quote (lambda (pt) (r20-rbzone:rbtk:world-point pt (car item) (cadr item)))) poly)
              layer)
            geometry)))
      (setq
        spec
        (r20-rbzone:rbtk:choose (* 100.0 (nth 5 zone)) 1e-07 allowed)
        label
        (strcat "D" (itoa (car spec)) "@" (rtos (cadr spec) 2 2))
        label-dxf
        (r20-rbzone:label zone item label layer obstacles))
      (if label-dxf (setq geometry (cons label-dxf geometry)) (setq crowded (1+ crowded)))))
  (list (reverse geometry) count fallbacks crowded verified))

(defun r20-rbzone:preview (plan spacing config) (r20-rbzone:preview-with plan spacing config nil))

(defun
  r20-rbzone:source-check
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
  (setq source-layer (r20-rbzone:rb2:g (quote text-layer) (r20-rbzone:rb2:g (quote settings) audit)) id 0 i 0)
  (foreach
    row
    (r20-rbzone:rb2:g (quote cells) audit)
    (foreach number (r20-rbzone:rb2:g (quote numbers) row) (setq handles (cons (cons (car number) t) handles))))
  (foreach
    number
    (r20-rbzone:rb2:g (quote unplaced) audit)
    (setq handles (cons (cons (car number) t) handles) unresolved (cons (list (nth 2 number) nil) unresolved)))
  (setq known (r20-rbzone:rbtk:map handles) ss (r20-rbwf:ssget "_X" (quote ((0 . "TEXT") (410 . "Model")))))
  (repeat
    (if ss (sslength ss) 0)
    (setq data (r20-rbwf:entget (ssname ss i) nil) i (1+ i))
    (if
      (and
        (= (cdr (assoc 8 data)) source-layer)
        (setq value (r20-rbzone:rbtf:number (r20-rbzone:rbtf:text data)))
        (setq anchor (r20-rbzone:rbtk:anchor data))
        (r20-rbzone:inside-window (list nil nil anchor) box))
      (progn
        (if
          (and
            (not (r20-rbzone:rb2:g (quote saved) audit))
            (> value 0.0)
            (not (r20-rbzone:rbtk:get (cdr (assoc 5 data)) known)))
          (setq missing (cons (list anchor (cdr (assoc 40 data))) missing)))
        (if
          (setq text-box (r20-rbzone:source-box data))
          (setq id (1+ id) obstacles (cons (list id nil text-box) obstacles))))))
  (list (r20-rbzone:rbtk:index obstacles) missing unresolved))

(defun
  r20-rbzone:diagnostic
  (item)
  (list
    (quote (0 . "CIRCLE"))
    (quote (100 . "AcDbEntity"))
    (quote (8 . "RBZONE-CHECK"))
    (quote (100 . "AcDbCircle"))
    (cons 10 (append (car item) (quote (0.0))))
    (cons 40 (max 40.0 (* 0.9 (if (cadr item) (cadr item) 130.0))))))

(defun
  r20-rbzone:draw
  (geometry / data made result)
  (if
    geometry
    (progn
      (r20-rbzone:rbt:need
        (and
          (r20-rbzone:rbtio:ensure-layer "RBZONE-PREVIEW" 6)
          (r20-rbzone:rbtio:ensure-layer "RBZONE-CHECK" 30)
          (or (r20-rbwf:tblsearch "APPID" "RBZONE") (regapp "RBZONE")))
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
                (r20-rbzone:rbt:need
                  (r20-rbwf:entmake (append data (quote ((-3 ("RBZONE" (1000 . "CELL-ZONE-1")))))))
                  "无法写入预览。")
                (setq made (cons (entlast) made)))))
          nil))
      (if
        (vl-catch-all-error-p result)
        (progn (foreach data made (entdel data)) (r20-rbzone:rbt:need nil "本次分区预览未写入。")))
      made)))

(defun
  r20-rbzone:handoff-anchor
  (handle / en data)
  (if
    (and (eq (type handle) (quote str)) (setq en (handent handle)) (setq data (r20-rbwf:entget en (quote ("RBZONE")))))
    (and (= (cdr (assoc 0 data)) "LWPOLYLINE") (equal (cdr (assoc 1000 (cdadr (assoc -3 data)))) "CELL-ZONE-1"))))

(defun
  r20-rbzone:pack
  (value tail / item)
  (cond
    ((listp value)
      (setq tail (cons (quote (90 . -2)) tail))
      (foreach item (reverse value) (setq tail (r20-rbzone:pack item tail)))
      (cons (quote (90 . -1)) tail))
    ((eq (type value) (quote int)) (cons (cons 91 value) tail))
    ((numberp value) (cons (cons 40 value) tail))
    (t (cons (cons 1 value) tail))))

(defun
  r20-rbzone:unpack
  (/ item values)
  (setq item (car *r20-rbzone-record-tail*) *r20-rbzone-record-tail* (cdr *r20-rbzone-record-tail*))
  (cond
    ((equal item (quote (90 . -1)))
      (while
        (and *r20-rbzone-record-tail* (not (equal (car *r20-rbzone-record-tail*) (quote (90 . -2)))))
        (setq values (cons (r20-rbzone:unpack) values)))
      (if (null *r20-rbzone-record-tail*) (exit))
      (setq *r20-rbzone-record-tail* (cdr *r20-rbzone-record-tail*))
      (reverse values))
    ((member (car item) (quote (1 40 91))) (cdr item))
    (t (exit))))

(defun
  r20-rbzone:handoff-write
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
          (r20-rbzone:pack
            (list
              (car handoff)
              (r20-rbzone:rb2:g (quote spacing) fields)
              (r20-rbzone:rb2:g (quote text-layer) fields)
              (nth 2 handoff))
            nil)))
      (if
        (setq entity (entmakex (append (quote ((0 . "XRECORD") (100 . "AcDbXrecord") (280 . 1))) payload)))
        (progn
          (setq old (r20-rbwf:dictremove dict name))
          (if
            (r20-rbwf:dictadd dict name entity)
            (progn (if old (vl-catch-all-apply (quote entdel) (list old))) t)
            (progn (if old (r20-rbwf:dictadd dict name old)) (vl-catch-all-apply (quote entdel) (list entity)) nil)))))
    (progn (if (setq old (r20-rbwf:dictremove dict name)) (vl-catch-all-apply (quote entdel) (list old))) t)))

(defun
  r20-rbzone:handoff-read
  (/ data content handle value *r20-rbzone-record-tail*)
  (if
    (setq data (r20-rbwf:dictsearch (namedobjdict) "RBZONE_STEP2_V1"))
    (progn
      (setq content (member (quote (1 . "RBZONE-STEP2-1")) data) handle (cdr (cadr content)))
      (if
        (and content (r20-rbzone:handoff-anchor handle))
        (progn
          (setq *r20-rbzone-record-tail* (cddr content) value (vl-catch-all-apply (quote r20-rbzone:unpack) nil))
          (if
            (and
              (not (vl-catch-all-error-p value))
              (= (length value) 4)
              (null *r20-rbzone-record-tail*)
              (numberp (cadr value))
              (> (cadr value) 0))
            (list
              (car value)
              (list (cons (quote spacing) (cadr value)) (cons (quote text-layer) (nth 2 value)))
              (nth 3 value)
              handle)))))))

(defun r20-rbzone:inside-window (number box) (r20-rbzone:rbz:within (trans (append (nth 2 number) (quote (0.0))) 0 1) box))

(defun
  r20-rbzone:window
  (audit box / cells unplaced)
  (setq
    cells
    (vl-remove-if-not
      (quote
        (lambda
          (row)
          (vl-some (quote (lambda (number) (r20-rbzone:inside-window number box))) (r20-rbzone:rb2:g (quote numbers) row))))
      (r20-rbzone:rb2:g (quote cells) audit))
    unplaced
    (vl-remove-if-not
      (quote (lambda (number) (r20-rbzone:inside-window number box)))
      (r20-rbzone:rb2:g (quote unplaced) audit)))
  (r20-rbzone:rb2:put (quote unplaced) unplaced (r20-rbzone:rb2:put (quote cells) cells audit)))

(defun
  r20-rbzone:record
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
          (r20-rbzone:rbtk:axis-angle (atan (cadr axis) (car axis)))
          layer)))))

(defun
  r20-rbzone:saved
  (box / ss i data poly pos values key previous records rows item spacings layer legacy)
  (setq
    ss
    (r20-rbwf:ssget
      "_X"
      (quote ((0 . "LWPOLYLINE") (8 . "RBCELL-DEMAND,RBCELL-CHECK") (410 . "Model") (-3 ("RBCELL")))))
    i
    0
    legacy
    0)
  (repeat
    (if ss (sslength ss) 0)
    (setq data (r20-rbwf:entget (ssname ss i) (quote ("RBCELL"))) i (1+ i))
    (setq poly (mapcar (quote cdr) (vl-remove-if-not (quote (lambda (p) (= (car p) 10))) data)))
    (if
      (and (>= (length poly) 3) (setq pos (r20-rbzone:center poly)) (r20-rbzone:inside-window (list nil nil pos) box))
      (if
        (and
          (setq values (r20-rbzone:record data))
          (r20-rbzone:rbtk:xy data)
          (= 1 (logand 1 (cdr (assoc 70 data))))
          (not (vl-some (quote (lambda (p) (and (= (car p) 42) (/= (cdr p) 0.0)))) data)))
        (progn
          (setq
            key
            (append
              (list (r20-rbzone:rbtk:sorted poly) (r20-rbzone:rbtk:angle-key (nth 3 values)) (nth 1 values) (nth 2 values))
              (list (vl-symbol-name (car values)))))
          (setq records (cons (list key poly values) records)))
        (setq legacy (1+ legacy)))))
  (foreach
    item
    (vl-sort records (quote (lambda (a b) (r20-rbzone:rbtk:less (car a) (car b)))))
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
  r20-rbzone:prefer-saved
  (saved live / rows row poly keys index)
  (if
    saved
    (progn
      (foreach
        row
        (r20-rbzone:rb2:g (quote cells) live)
        (if
          (member (r20-rbzone:rb2:g (quote status) row) (quote (demand conflict over-limit)))
          (foreach
            poly
            (r20-rbzone:rb2:g (quote pieces) row)
            (setq keys (cons (cons (r20-rbzone:rbtk:sorted poly) t) keys)))))
      (setq index (r20-rbzone:rbtk:map keys))
      (vl-some
        (quote
          (lambda (row) (not (r20-rbzone:rbtk:get (r20-rbzone:rbtk:sorted (car (r20-rbzone:rb2:g (quote pieces) row))) index))))
        (r20-rbzone:rb2:g (quote cells) saved)))))

(defun
  r20-rbwf02:entry
  (/ *error* *r20-rbzone-rbtk-last-error* a b box audit spread plan preview scan stored live entities anchor saved)
  (defun
    *error*
    (msg) (setq *r20-rbwf-last-error* msg)
    (princ (strcat "\n分区预览停止：" (if *r20-rbzone-rbtk-last-error* *r20-rbzone-rbtk-last-error* msg)))
    (princ))
  (r20-rbzone:rbt:need (> (getvar "CVPORT") 1) "请在模型空间使用。")
  (setq a (r20-rbwf:getpoint "\n框选已逐格核对的孤岛范围，第一个角点："))
  (r20-rbzone:rbt:need a "已取消。")
  (setq b (r20-rbwf:getcorner a "\n对角点："))
  (r20-rbzone:rbt:need b "已取消。")
  (setq box (r20-rbzone:rbtk:bounds (list a b)))
  (r20-rbzone:rbt:need (and (> (r20-rbzone:span box 0) 0.0) (> (r20-rbzone:span box 1) 0.0)) "请框出有面积的范围。")
  (setq
    stored
    (r20-rbzone:saved box)
    live
    (if *r20-rbcell-last* (r20-rbzone:window *r20-rbcell-last* box))
    audit
    (if (r20-rbzone:prefer-saved (car stored) live) (car stored) live))
  (r20-rbzone:rbt:need (<= (length (nth 2 stored)) 1) "框内的第1步结果使用了不同的钢筋间距，请分别框选。")
  (r20-rbzone:rbt:need audit "框内没有可读取的第1步数据。旧版核对框请用新版RBCELL重生成一次。")
  (setq scan (r20-rbzone:source-check audit box))
  (if
    (r20-rbzone:rb2:g (quote saved) audit)
    (princ (strcat "\n从框内读取到" (itoa (length (r20-rbzone:rb2:g (quote cells) audit))) "片第1步结果。")))
  (if
    (and (> (cadr stored) 0) (or (r20-rbzone:rb2:g (quote saved) audit) (not (r20-rbzone:rb2:g (quote cells) audit))))
    (princ (strcat "\n有" (itoa (cadr stored)) "个旧框或已改形的框未读入，请在对应原计算图重新运行RBCELL。")))
  (r20-rbzone:rbt:need
    (or (r20-rbzone:rb2:g (quote cells) audit) (r20-rbzone:rb2:g (quote unplaced) audit) (cadr scan))
    "框内没有可分区的逐格结果。请重选新版核对框，或先用RBCELL核对这块。")
  (initget 6)
  (setq spread (r20-rbwf:getreal "\n每块允许的最大需求差(cm2/m，从本块最低值起算)<5>："))
  (if (null spread) (setq spread 5.0))
  (princ (strcat "\n正在按框内" (itoa (length (r20-rbzone:rb2:g (quote cells) audit))) "个已核对网格划区。"))
  (setq
    plan
    (r20-rbzone:plan audit spread)
    preview
    (r20-rbzone:preview-with
      plan
      (r20-rbzone:rb2:g (quote spacing) (r20-rbzone:rb2:g (quote settings) audit))
      *r20-rbzone-rbtk-config*
      (car scan)))
  (setq
    entities
    (r20-rbzone:draw (append (car preview) (mapcar (quote r20-rbzone:diagnostic) (append (cadr scan) (nth 2 scan)))))
    anchor
    (vl-some
      (quote
        (lambda
          (en / data)
          (setq data (r20-rbwf:entget en nil))
          (if
            (and (= (cdr (assoc 0 data)) "LWPOLYLINE") (= (cdr (assoc 8 data)) "RBZONE-PREVIEW"))
            (cdr (assoc 5 data)))))
      entities)
    *r20-rbzone-last*
    plan
    *r20-rbzone-handoff*
    (if anchor (list plan (r20-rbzone:rb2:g (quote settings) audit) (nth 4 preview) anchor))
    saved
    (vl-catch-all-apply (quote r20-rbzone:handoff-write) (list *r20-rbzone-handoff*)))
  (if
    *r20-rbzone-handoff*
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
  r20-rb03:center
  (poly / n)
  (setq n (float (length poly)))
  (list (/ (apply (quote +) (mapcar (quote car) poly)) n) (/ (apply (quote +) (mapcar (quote cadr) poly)) n)))

(defun
  r20-rb03:components
  (zones last-id spread / tree used out seed front current peer pieces bounds area low high)
  (setq tree (r20-rb03:rbtk:index zones))
  (foreach
    seed
    (vl-sort zones (quote r20-rb03:lower-first))
    (if
      (not (r20-rb03:visited (car seed) 1 last-id used))
      (progn
        (setq
          used
          (r20-rb03:visit (car seed) 1 last-id used)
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
            (r20-rb03:rbtk:box-union bounds (nth 2 current))
            area
            (+ area (nth 3 current))
            low
            (min low (nth 4 current))
            high
            (max high (nth 5 current)))
          (foreach
            peer
            (r20-rb03:rb2:query (r20-rb03:near (nth 2 current)) tree)
            (if
              (and
                (<= (- (nth 5 peer) (nth 5 seed)) (+ spread 1e-08))
                (not (r20-rb03:visited (car peer) 1 last-id used))
                (r20-rb03:edge-touch (caadr current) (caadr peer)))
              (setq used (r20-rb03:visit (car peer) 1 last-id used) front (cons peer front)))))
        (setq out (cons (list (car seed) (reverse pieces) bounds area low high) out)))))
  (reverse out))

(defun
  r20-rb03:corners
  (box)
  (list
    (list (car box) (cadr box))
    (list (nth 2 box) (cadr box))
    (list (nth 2 box) (nth 3 box))
    (list (car box) (nth 3 box))))

(defun
  r20-rb03:draw
  (geometry / result made data)
  (r20-rb03:rbt:need
    (and (r20-rb03:rbtio:ensure-layer "RBMERGE-PREVIEW" 4) (or (r20-rbwf:tblsearch "APPID" "RBMERGE") (regapp "RBMERGE")))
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
            (r20-rb03:rbt:need
              (r20-rbwf:entmake (append data (quote ((-3 ("RBMERGE" (1000 . "CELL-MERGE-1")))))))
              "无法写入第3步图元。")
            (setq made (cons (entlast) made)))))
      nil))
  (if (vl-catch-all-error-p result) (progn (foreach data made (entdel data)) (r20-rb03:rbt:need nil "第3步预览未写入。")))
  made)

(defun
  r20-rb03:edge-touch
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
          (<= (abs (r20-rb03:rbtk:cross p q u)) (* tol (distance p q)))
          (<= (abs (r20-rb03:rbtk:cross p q v)) (* tol (distance p q))))
        (setq shared t))))
  shared)

(defun
  r20-rb03:frame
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
  r20-rb03:handoff-anchor
  (handle / en data)
  (if
    (and (eq (type handle) (quote str)) (setq en (handent handle)) (setq data (r20-rbwf:entget en (quote ("RBZONE")))))
    (and (= (cdr (assoc 0 data)) "LWPOLYLINE") (equal (cdr (assoc 1000 (cdadr (assoc -3 data)))) "CELL-ZONE-1"))))

(defun
  r20-rb03:handoff-read
  (/ data content handle value *r20-rb03-record-tail*)
  (if
    (setq data (r20-rbwf:dictsearch (namedobjdict) "RBZONE_STEP2_V1"))
    (progn
      (setq content (member (quote (1 . "RBZONE-STEP2-1")) data) handle (cdr (cadr content)))
      (if
        (and content (r20-rb03:handoff-anchor handle))
        (progn
          (setq *r20-rb03-record-tail* (cddr content) value (vl-catch-all-apply (quote r20-rb03:unpack) nil))
          (if
            (and
              (not (vl-catch-all-error-p value))
              (= (length value) 4)
              (null *r20-rb03-record-tail*)
              (numberp (cadr value))
              (> (cadr value) 0))
            (list
              (car value)
              (list (cons (quote spacing) (cadr value)) (cons (quote text-layer) (nth 2 value)))
              (nth 3 value)
              handle)))))))

(defun r20-rb03:inside-window (number box) (r20-rb03:rbz:within (trans (append (nth 2 number) (quote (0.0))) 0 1) box))

(defun
  r20-rb03:label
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
    (min 180.0 (/ (min (r20-rb03:span (nth 2 zone) 0) (r20-rb03:span (nth 2 zone) 1)) 5.0))
    center
    (r20-rb03:center (r20-rb03:corners (nth 2 zone)))
    metrics
    (textbox (list (quote (0 . "TEXT")) (quote (7 . "Standard")) (cons 1 label) (quote (40 . 1.0))))
    w
    (if metrics (+ (- (caadr metrics) (caar metrics)) 0.3) (strlen label))
    h
    (if metrics (+ (- (cadadr metrics) (cadar metrics)) 0.35) 1.5))
  (foreach piece (cadr zone) (foreach p (r20-rb03:sites piece) (setq options (cons (cons p piece) options))))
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
              (setq corner (r20-rb03:corners (append (mapcar (quote -) p dims) (mapcar (quote +) p dims))))
              (vl-every
                (quote (lambda (pt) (eq (quote inside) (r20-rb03:rbtk:inside pt (cdr candidate) 0.001))))
                corner)
              (not
                (r20-rb03:rb2:query
                  (r20-rb03:rbtk:bounds
                    (mapcar (quote (lambda (pt) (r20-rb03:rbtk:world-point pt (car item) (cadr item)))) corner))
                  obstacles)))
            (setq
              best
              score
              result
              (r20-rb03:mark
                (r20-rb03:rbtk:world-point p (car item) (cadr item))
                size
                label
                (r20-rb03:rbtk:readable (cadr item))
                layer)))))))
  result)

(defun
  r20-rb03:lower-first
  (a b)
  (if
    (= (nth 5 a) (nth 5 b))
    (r20-rb03:rbtk:less (list (nth 2 a) (car a)) (list (nth 2 b) (car b)))
    (< (nth 5 a) (nth 5 b))))

(defun
  r20-rb03:mark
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

(defun r20-rb03:near (box) (list (- (car box) 0.01) (- (cadr box) 0.01) (+ (nth 2 box) 0.01) (+ (nth 3 box) 0.01)))

(defun
  r20-rb03:no-folds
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
        (cons (list id segment (r20-rb03:rbtk:bounds segment)) edges))))
  (setq tree (r20-rb03:rbtk:index edges))
  (while
    (and edges (not fold))
    (setq edge (car edges) edges (cdr edges))
    (foreach
      peer
      (r20-rb03:rb2:query (r20-rb03:near (nth 2 edge)) tree)
      (if (and (> (car peer) (car edge)) (r20-rb03:edge-touch (cadr edge) (cadr peer))) (setq fold t))))
  (not fold))

(defun
  r20-rb03:ordered-keys
  (tree tail)
  (if tree (r20-rb03:ordered-keys (cadr tree) (cons (caar tree) (r20-rb03:ordered-keys (caddr tree) tail))) tail))

(defun
  r20-rb03:outline
  (zone / loops *r20-rb03-rbtk-last-error*)
  (if
    (= (length (cadr zone)) 1)
    (cadr zone)
    (progn
      (setq loops (vl-catch-all-apply (quote r20-rb03:trace) (list zone nil)))
      (if (vl-catch-all-error-p loops) (setq loops nil))
      (if
        (and (null loops) (<= (length (cadr zone)) 200))
        (progn
          (setq loops (vl-catch-all-apply (quote r20-rb03:trace) (list zone t)))
          (if (vl-catch-all-error-p loops) (setq loops nil))))
      loops)))

(defun r20-rb03:overlap (a b axis) (- (min (nth (+ axis 2) a) (nth (+ axis 2) b)) (max (nth axis a) (nth axis b))))

(defun
  r20-rb03:overlaps
  (atoms / tree a b origin pa pb hits)
  (setq tree (r20-rb03:rbtk:index atoms))
  (foreach
    a
    atoms
    (foreach
      b
      (r20-rb03:rb2:query (nth 2 a) tree)
      (if
        (and
          (> (car b) (car a))
          (> (r20-rb03:overlap (nth 2 a) (nth 2 b) 0) 0.0)
          (> (r20-rb03:overlap (nth 2 a) (nth 2 b) 1) 0.0))
        (progn
          (setq
            origin
            (caadr a)
            pa
            (mapcar (quote (lambda (p) (mapcar (quote -) p origin))) (cadr a))
            pb
            (mapcar (quote (lambda (p) (mapcar (quote -) p origin))) (cadr b)))
          (if
            (> (abs (r20-rb03:rbtk:area (r20-rb03:rbt:intersection pa pb))) 0.01)
            (setq hits (cons (car a) (cons (car b) hits))))))))
  hits)

(defun
  r20-rb03:pack
  (value tail / item)
  (cond
    ((listp value)
      (setq tail (cons (quote (90 . -2)) tail))
      (foreach item (reverse value) (setq tail (r20-rb03:pack item tail)))
      (cons (quote (90 . -1)) tail))
    ((eq (type value) (quote int)) (cons (cons 91 value) tail))
    ((numberp value) (cons (cons 40 value) tail))
    (t (cons (cons 1 value) tail))))

(defun
  r20-rb03:plan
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
    (r20-rb03:rbtk:map (nth 2 handoff))
    allowed
    (r20-rb03:spec-options (r20-rb03:rb2:g (quote spacing) (cadr handoff)) *r20-rb03-rbtk-config*)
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
        (r20-rb03:in-window zone family box)
        (if
          (and
            (setq loops (r20-rb03:rbtk:get (car zone) map-verified))
            (setq spec (r20-rb03:rbtk:choose (* 100.0 (nth 5 zone)) 1e-07 allowed)))
          (setq records (cons (list zone spec loops) records) count-in (1+ count-in))
          (setq skipped (1+ skipped)))))
    (foreach
      group
      (r20-rb03:groups (reverse records))
      (cond
        ((null (cdr group)) (setq selected (cons (car group) selected)))
        ((setq combined (r20-rb03:combine group allowed)) (setq selected (cons combined selected)))
        (t (setq failed (1+ failed)) (foreach record group (setq selected (cons record selected))))))
    (if
      selected
      (setq
        rows
        (cons (list (car family) (cadr family) (reverse selected)) rows)
        count-out
        (+ count-out (length selected)))))
  (list (reverse rows) count-in count-out skipped failed))

(defun r20-rb03:rb2:g (k p) (cdr (assoc k p)))

(defun r20-rb03:rb2:put (k v p) (if (assoc k p) (subst (cons k v) (assoc k p) p) (cons (cons k v) p)))

(defun
  r20-rb03:rb2:query
  (box tree / out cell)
  (if
    (and tree (r20-rb03:rbt:bounds-overlap box (car tree)))
    (if
      (cadr tree)
      (progn
        (foreach cell (cadr tree) (if (r20-rb03:rbt:bounds-overlap box (nth 2 cell)) (setq out (cons cell out))))
        out)
      (append (r20-rb03:rb2:query box (nth 2 tree)) (r20-rb03:rb2:query box (nth 3 tree))))))

(defun
  r20-rb03:rbt:bounds-overlap
  (a b)
  (and (< (car a) (nth 2 b)) (< (car b) (nth 2 a)) (< (cadr a) (nth 3 b)) (< (cadr b) (nth 3 a))))

(defun
  r20-rb03:rbt:clean-poly
  (ps / result p)
  (foreach p ps (if (or (null result) (> (distance p (car result)) 1e-05)) (setq result (cons p result))))
  (setq result (reverse result))
  (if
    (and (> (length result) 1) (< (distance (car result) (last result)) 1e-05))
    (setq result (reverse (cdr (reverse result)))))
  (if (and (>= (length result) 3) (> (abs (r20-rb03:rbtk:area result)) 0.0001)) result))

(defun
  r20-rb03:rbt:conform
  (polys / allpoints points item p tail a b len2 ratio candidates q vertices)
  (foreach item polys (foreach p (cadr item) (setq allpoints (cons p allpoints))))
  (setq allpoints (r20-rb03:rbtk:sorted allpoints))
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
              (and (>= ratio 0.0) (< ratio (- 1.0 1e-10)) (<= (abs (r20-rb03:rbtk:cross a b p)) (* 0.001 (sqrt len2))))
              (setq candidates (cons (list ratio p) candidates))))))
      (setq candidates (vl-sort candidates (quote (lambda (x y) (< (car x) (car y))))))
      (foreach
        q
        candidates
        (if
          (or (null vertices) (> (distance (car vertices) (cadr q)) 0.001))
          (setq vertices (cons (cadr q) vertices)))))
    (setq vertices (reverse vertices) points (cons (list (car item) vertices (r20-rb03:rbtk:bounds vertices)) points)))
  (reverse points))

(defun
  r20-rb03:rbt:half
  (ps a b sign / out prev dp dc curr ratio hit)
  (if
    ps
    (progn
      (setq prev (last ps) dp (* sign (r20-rb03:rbtk:cross a b prev)))
      (foreach
        curr
        ps
        (setq dc (* sign (r20-rb03:rbtk:cross a b curr)))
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
      (r20-rb03:rbt:clean-poly (reverse out)))))

(defun
  r20-rb03:rbt:intersection
  (subject clip / tail remaining)
  (if (< (r20-rb03:rbtk:area clip) 0.0) (setq clip (reverse clip)))
  (setq remaining subject tail (append clip (list (car clip))))
  (while
    (and remaining (cdr tail))
    (setq remaining (r20-rb03:rbt:half remaining (car tail) (cadr tail) 1.0) tail (cdr tail)))
  remaining)

(defun r20-rb03:rbt:need (test message) (if (not test) (r20-rb03:rbtk:fail message)))

(defun
  r20-rb03:rbtf:locked
  (layer / data)
  (setq data (r20-rbwf:tblsearch "LAYER" layer))
  (or (null data) (/= 0 (logand 4 (cdr (assoc 70 data))))))

(defun
  r20-rb03:rbtf:number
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
  r20-rb03:rbtf:text
  (data / result pair)
  (setq result "")
  (foreach pair data (if (member (car pair) (quote (1 3))) (setq result (strcat result (cdr pair)))))
  result)

(defun
  r20-rb03:rbtio:ensure-layer
  (name color)
  (if
    (r20-rbwf:tblsearch "LAYER" name)
    (not (r20-rb03:rbtf:locked name))
    (r20-rbwf:entmake
      (list
        (quote (0 . "LAYER"))
        (quote (100 . "AcDbSymbolTableRecord"))
        (quote (100 . "AcDbLayerTableRecord"))
        (cons 2 name)
        (quote (70 . 0))
        (cons 62 color)
        (quote (6 . "Continuous"))))))

(defun
  r20-rb03:rbtk:allowed
  (/ dia spacing result)
  (foreach
    dia
    (r20-rb03:rbtk:cfg (quote diameters))
    (foreach
      spacing
      (r20-rb03:rbtk:cfg (quote spacings))
      (setq result (cons (list (r20-rb03:rbtk:bar-area dia spacing) dia spacing) result))))
  (vl-sort
    result
    (quote
      (lambda (a b) (r20-rb03:rbtk:less (list (car a) (cadr a) (- (caddr a))) (list (car b) (cadr b) (- (caddr b))))))))

(defun
  r20-rb03:rbtk:anchor
  (data / h v p)
  (setq h (if (assoc 72 data) (cdr (assoc 72 data)) 0) v (if (assoc 73 data) (cdr (assoc 73 data)) 0))
  (if
    (and (= (cdr (assoc 0 data)) "TEXT") (r20-rb03:rbtk:xy data) (not (member h (quote (3 5)))))
    (progn
      (setq p (cdr (assoc (if (or (/= h 0) (/= v 0)) 11 10) data)))
      (if (and p (or (< (length p) 3) (< (abs (caddr p)) 1e-06))) (list (car p) (cadr p))))))

(defun r20-rb03:rbtk:angle-key (angle) (r20-rb03:rbtk:round-even (/ (r20-rb03:rbtk:axis-angle angle) 1e-06)))

(defun
  r20-rb03:rbtk:area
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
  r20-rb03:rbtk:axis-angle
  (angle)
  (setq angle (rem angle pi))
  (if (< angle 0.0) (setq angle (+ angle pi)))
  (if (< (min angle (- pi angle)) 1e-10) 0.0 angle))

(defun r20-rb03:rbtk:bar-area (diameter spacing) (/ (* (/ (* pi (* diameter diameter)) 4.0) 1000.0) spacing))

(defun
  r20-rb03:rbtk:boundary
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
    (r20-rb03:rbtk:sorted handles)
    (setq vertices (r20-rb03:rbtk:get handle polygons))
    (if (< (r20-rb03:rbtk:area vertices) 0) (setq vertices (reverse vertices)))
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
        (r20-rb03:rbtk:pkey a tol)
        kb
        (r20-rb03:rbtk:pkey b tol)
        coordinates
        (cons (list ka counter a) (cons (list kb (1+ counter) b) coordinates))
        counter
        (+ counter 2)
        edges
        (cons (list (if (r20-rb03:rbtk:less ka kb) (list ka kb) (list kb ka)) handle ka kb) edges))))
  (setq ordered (r20-rb03:rbtk:sorted coordinates))
  (while
    ordered
    (setq key (caar ordered) coords (cons (cons key (caddar ordered)) coords))
    (while (and ordered (equal key (caar ordered))) (setq ordered (cdr ordered))))
  (setq coords (r20-rb03:rbtk:map coords) ordered (r20-rb03:rbtk:sorted edges))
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
      (t (r20-rb03:rbtk:fail "网格边重复或重叠，无法生成可靠边界。"))))
  (setq pending (r20-rb03:rbtk:sorted pending))
  (foreach edge pending (setq outpairs (cons edge outpairs) inpairs (cons (reverse edge) inpairs)))
  (setq outgoing (r20-rb03:rbtk:relations outpairs) incoming (r20-rb03:rbtk:relations inpairs))
  (foreach
    edge
    pending
    (setq ka (car edge) kb (cadr edge))
    (if
      (/= (length (r20-rb03:rbtk:get ka outgoing)) (length (r20-rb03:rbtk:get ka incoming)))
      (r20-rb03:rbtk:fail "网格边界不平衡，请检查网格是否连续。"))
    (setq
      a
      (r20-rb03:rbtk:get ka coords)
      b
      (r20-rb03:rbtk:get kb coords)
      reverse-angle
      (atan (- (cadr a) (cadr b)) (- (car a) (car b)))
      best
      nil
      best-delta
      nil)
    (foreach
      candidate
      (r20-rb03:rbtk:get kb outgoing)
      (setq
        a
        (r20-rb03:rbtk:get candidate coords)
        delta
        (rem (- reverse-angle (atan (- (cadr a) (cadr b)) (- (car a) (car b)))) (* 2.0 pi)))
      (if (< delta 0) (setq delta (+ delta (* 2.0 pi))))
      (if
        (or (null best) (< delta best-delta) (and (= delta best-delta) (r20-rb03:rbtk:less candidate best)))
        (setq best candidate best-delta delta)))
    (setq successor (list kb best) successors (cons (cons edge successor) successors) used (cons successor used)))
  (if (/= (length (r20-rb03:rbtk:sorted used)) (length pending)) (r20-rb03:rbtk:fail "网格边界存在交叉或不连续，未绘图。"))
  (setq tree (r20-rb03:rbtk:map successors))
  (while
    pending
    (setq start (car pending) current start walk nil count 0)
    (while
      (or (= count 0) (not (equal current start)))
      (if (not (member current pending)) (r20-rb03:rbtk:fail "网格边界未闭合，未绘图。"))
      (setq
        walk
        (cons (car current) walk)
        pending
        (vl-remove current pending)
        current
        (r20-rb03:rbtk:get current tree)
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
          (setq part (cons key part) points (mapcar (quote (lambda (k) (r20-rb03:rbtk:get k coords))) part) stack hit)
          (if
            (or (< (length points) 3) (< (abs (r20-rb03:rbtk:area points)) (* tol tol)))
            (r20-rb03:rbtk:fail "网格边界退化，未绘图。"))
          (setq loops (cons points loops)))
        (setq stack (cons key stack)))))
  (reverse loops))

(defun
  r20-rb03:rbtk:bounds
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
  r20-rb03:rbtk:box-union
  (a b)
  (if a (list (min (car a) (car b)) (min (cadr a) (cadr b)) (max (nth 2 a) (nth 2 b)) (max (nth 3 a) (nth 3 b))) b))

(defun r20-rb03:rbtk:cfg (key) (cdr (assoc key *r20-rb03-rbtk-config*)))

(defun
  r20-rb03:rbtk:choose
  (deficit epsilon allowed / found)
  (while
    (and allowed (null found))
    (if (>= (+ (caar allowed) epsilon) deficit) (setq found (cdar allowed)))
    (setq allowed (cdr allowed)))
  found)

(defun
  r20-rb03:rbtk:cross
  (a b c)
  (- (* (- (car b) (car a)) (- (cadr c) (cadr b))) (* (- (cadr b) (cadr a)) (- (car c) (car b)))))

(defun r20-rb03:rbtk:drop (n items) (repeat n (setq items (cdr items))) items)

(defun r20-rb03:rbtk:fail (message) (setq *r20-rbwf-last-error* message) (setq *r20-rb03-rbtk-last-error* message) (exit))

(defun
  r20-rb03:rbtk:get
  (key tree / found result entry)
  (while
    (and tree (not found))
    (setq entry (car tree))
    (cond
      ((equal key (car entry)) (setq result (cdr entry) found t))
      ((r20-rb03:rbtk:less key (car entry)) (setq tree (cadr tree)))
      (t (setq tree (caddr tree)))))
  result)

(defun
  r20-rb03:rbtk:index
  (cells / box cell axis ordered half left right)
  (foreach cell cells (setq box (r20-rb03:rbtk:box-union box (nth 2 cell))))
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
        (r20-rb03:rbtk:index (r20-rb03:rbtk:take half ordered))
        right
        (r20-rb03:rbtk:index (r20-rb03:rbtk:drop half ordered)))
      (list box nil left right))))

(defun
  r20-rb03:rbtk:inside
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
  r20-rb03:rbtk:less
  (a b)
  (cond
    ((equal a b) nil)
    ((and (listp a) (listp b))
      (while (and a b (equal (car a) (car b))) (setq a (cdr a) b (cdr b)))
      (cond ((null a) (not (null b))) ((null b) nil) (t (r20-rb03:rbtk:less (car a) (car b)))))
    (t (< a b))))

(defun
  r20-rb03:rbtk:local-points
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
  r20-rb03:rbtk:map
  (entries / *r20-rb03-rbtk-map-tail*)
  (setq *r20-rb03-rbtk-map-tail* (vl-sort entries (quote (lambda (a b) (r20-rb03:rbtk:less (car a) (car b))))))
  (r20-rb03:rbtk:map-count (length *r20-rb03-rbtk-map-tail*)))

(defun
  r20-rb03:rbtk:map-count
  (n / left entry right half)
  (if
    (> n 0)
    (progn
      (setq
        half
        (fix (/ n 2))
        left
        (r20-rb03:rbtk:map-count half)
        entry
        (car *r20-rb03-rbtk-map-tail*)
        *r20-rb03-rbtk-map-tail*
        (cdr *r20-rb03-rbtk-map-tail*)
        right
        (r20-rb03:rbtk:map-count (- n half 1)))
      (list entry left right))))

(defun
  r20-rb03:rbtk:pkey
  (p tol)
  (list (r20-rb03:rbtk:round-even (/ (car p) tol)) (r20-rb03:rbtk:round-even (/ (cadr p) tol))))

(defun
  r20-rb03:rbtk:readable
  (angle)
  (setq angle (rem angle (* 2.0 pi)))
  (if (< angle 0) (setq angle (+ angle (* 2.0 pi))))
  (if (and (> angle (/ pi 2.0)) (<= angle (* pi 1.5))) (rem (+ angle pi) (* 2.0 pi)) angle))

(defun
  r20-rb03:rbtk:relations
  (pairs / ordered key vals entries pair)
  (setq ordered (r20-rb03:rbtk:sorted pairs))
  (while
    ordered
    (setq key (caar ordered) vals nil)
    (while (and ordered (equal key (caar ordered))) (setq vals (cons (cadar ordered) vals) ordered (cdr ordered)))
    (setq entries (cons (cons key (reverse vals)) entries)))
  (r20-rb03:rbtk:map entries))

(defun
  r20-rb03:rbtk:round-even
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

(defun r20-rb03:rbtk:sorted (items) (vl-sort items (quote r20-rb03:rbtk:less)))

(defun r20-rb03:rbtk:take (n items / out) (repeat n (setq out (cons (car items) out) items (cdr items))) (reverse out))

(defun
  r20-rb03:rbtk:world-point
  (p origin angle)
  (list
    (+ (car origin) (* (cos angle) (car p)) (- (* (sin angle) (cadr p))))
    (+ (cadr origin) (* (sin angle) (car p)) (* (cos angle) (cadr p)))))

(defun
  r20-rb03:rbtk:xy
  (data / normal)
  (setq normal (cdr (assoc 210 data)))
  (or (null normal) (equal normal (quote (0.0 0.0 1.0)) 1e-09)))

(defun
  r20-rb03:rbz:within
  (point box)
  (and box (<= (car box) (car point) (nth 2 box)) (<= (cadr box) (cadr point) (nth 3 box))))

(defun
  r20-rb03:remove-retraces
  (poly tol / count scan remaining changed)
  (setq changed t)
  (while
    (and changed (> (setq count (length poly)) 4))
    (setq scan (append poly poly) remaining count changed nil)
    (while
      (and (> remaining 0) (not changed))
      (if
        (and (<= (distance (car scan) (caddr scan)) tol) (> (distance (car scan) (cadr scan)) (* 10.0 tol)))
        (setq poly (cons (car scan) (r20-rb03:rbtk:take (- count 3) (cdddr scan))) changed t)
        (setq scan (cdr scan) remaining (1- remaining)))))
  poly)

(defun
  r20-rb03:save-rect-handoff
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
          (r20-rb03:pack
            (list
              (car handoff)
              (r20-rb03:rb2:g (quote spacing) fields)
              (r20-rb03:rb2:g (quote text-layer) fields)
              (nth 2 handoff))
            nil)))
      (if
        (setq entity (entmakex (append (quote ((0 . "XRECORD") (100 . "AcDbXrecord") (280 . 1))) payload)))
        (progn
          (setq old (r20-rbwf:dictremove dict name))
          (if
            (r20-rbwf:dictadd dict name entity)
            (progn (if old (vl-catch-all-apply (quote entdel) (list old))) t)
            (progn (if old (r20-rbwf:dictadd dict name old)) (vl-catch-all-apply (quote entdel) (list entity)) nil)))))
    (progn (if (setq old (r20-rbwf:dictremove dict name)) (vl-catch-all-apply (quote entdel) (list old))) t)))

(defun
  r20-rb03:sites
  (piece / center out p q tail)
  (setq center (r20-rb03:center piece) out (list center) tail (append piece (list (car piece))))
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
  r20-rb03:snap-piece
  (poly tol offset / result point key)
  (foreach
    point
    poly
    (setq key (mapcar (quote (lambda (n) (* n tol))) (r20-rb03:rbtk:pkey (mapcar (quote -) point offset) tol)))
    (if (not (equal key (car result))) (setq result (cons key result))))
  (if (equal (car result) (last result)) (setq result (cdr result)))
  (reverse result))

(defun
  r20-rb03:snapped-zone
  (zone tol offset / result poly snapped bounds width height invalid)
  (foreach
    poly
    (cadr zone)
    (setq snapped (r20-rb03:snap-piece poly tol offset))
    (if
      (and (>= (length snapped) 3) (> (abs (r20-rb03:rbtk:area snapped)) (* tol tol)))
      (setq result (cons snapped result))
      (progn
        (setq bounds (r20-rb03:rbtk:bounds poly) width (r20-rb03:span bounds 0) height (r20-rb03:span bounds 1))
        (if (> (abs (r20-rb03:rbtk:area poly)) (* tol (+ width height tol))) (setq invalid t)))))
  (if (and result (not invalid)) (cons (car zone) (cons (reverse result) (cddr zone)))))

(defun
  r20-rb03:source-box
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
    (r20-rb03:rbtk:bounds
      (mapcar
        (quote (lambda (p) (r20-rb03:rbtk:world-point p start angle)))
        (r20-rb03:corners
          (list
            (- (caar measured) (* 0.15 h))
            (- (cadar measured) (* 0.15 h))
            (+ (caadr measured) (* 0.15 h))
            (+ (cadadr measured) (* 0.15 h))))))))

(defun
  r20-rb03:source-check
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
  (setq source-layer (r20-rb03:rb2:g (quote text-layer) (r20-rb03:rb2:g (quote settings) audit)) id 0 i 0)
  (foreach
    row
    (r20-rb03:rb2:g (quote cells) audit)
    (foreach number (r20-rb03:rb2:g (quote numbers) row) (setq handles (cons (cons (car number) t) handles))))
  (foreach
    number
    (r20-rb03:rb2:g (quote unplaced) audit)
    (setq handles (cons (cons (car number) t) handles) unresolved (cons (list (nth 2 number) nil) unresolved)))
  (setq known (r20-rb03:rbtk:map handles) ss (r20-rbwf:ssget "_X" (quote ((0 . "TEXT") (410 . "Model")))))
  (repeat
    (if ss (sslength ss) 0)
    (setq data (r20-rbwf:entget (ssname ss i) nil) i (1+ i))
    (if
      (and
        (= (cdr (assoc 8 data)) source-layer)
        (setq value (r20-rb03:rbtf:number (r20-rb03:rbtf:text data)))
        (setq anchor (r20-rb03:rbtk:anchor data))
        (r20-rb03:inside-window (list nil nil anchor) box))
      (progn
        (if
          (and
            (not (r20-rb03:rb2:g (quote saved) audit))
            (> value 0.0)
            (not (r20-rb03:rbtk:get (cdr (assoc 5 data)) known)))
          (setq missing (cons (list anchor (cdr (assoc 40 data))) missing)))
        (if
          (setq text-box (r20-rb03:source-box data))
          (setq id (1+ id) obstacles (cons (list id nil text-box) obstacles))))))
  (list (r20-rb03:rbtk:index obstacles) missing unresolved))

(defun r20-rb03:span (box axis) (- (nth (+ axis 2) box) (nth axis box)))

(defun
  r20-rb03:spec-options
  (spacing config / *r20-rb03-rbtk-config*)
  (setq *r20-rb03-rbtk-config* (r20-rb03:rb2:put (quote spacings) (list spacing) config))
  (r20-rb03:rbtk:allowed))

(defun
  r20-rb03:split-edges
  (members / id nodes poly point tree out split tail a b edge len t0 pts entry)
  (setq id 0)
  (foreach
    poly
    members
    (foreach point poly (setq id (1+ id) nodes (cons (list id point (r20-rb03:rbtk:bounds (list point))) nodes))))
  (setq tree (r20-rb03:rbtk:index nodes))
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
          (r20-rb03:rb2:query (r20-rb03:near (r20-rb03:rbtk:bounds (list a b))) tree)
          (setq
            point
            (cadr entry)
            t0
            (/ (+ (* (car edge) (- (car point) (car a))) (* (cadr edge) (- (cadr point) (cadr a)))) len))
          (if
            (and (> t0 0.001) (< t0 (- len 0.001)) (<= (abs (r20-rb03:rbtk:cross a b point)) (* 0.001 len)))
            (setq pts (cons (list t0 point) pts)))))
      (setq split (cons a split))
      (foreach
        entry
        (r20-rb03:rbtk:sorted pts)
        (if (> (distance (cadr entry) (car split)) 0.001) (setq split (cons (cadr entry) split)))))
    (setq out (cons (reverse split) out)))
  (reverse out))

(defun
  r20-rb03:trace
  (zone conform / members id poly indexed loops area outer)
  (setq members (cadr zone) id 0 area 0.0 outer 0)
  (foreach poly members (setq id (1+ id) indexed (cons (list id poly (r20-rb03:rbtk:bounds poly)) indexed)))
  (if conform (setq indexed (r20-rb03:rbt:conform indexed)))
  (setq
    loops
    (r20-rb03:rbtk:boundary
      (mapcar (quote car) indexed)
      (r20-rb03:rbtk:map (mapcar (quote (lambda (item) (cons (car item) (cadr item)))) indexed))
      0.001))
  (foreach
    poly
    loops
    (setq area (+ area (r20-rb03:rbtk:area poly)))
    (if (> (r20-rb03:rbtk:area poly) 0.0) (setq outer (1+ outer))))
  (if (and (= outer 1) (<= (abs (- area (nth 3 zone))) (max 1.0 (* 1e-07 (nth 3 zone))))) loops))

(defun
  r20-rb03:try-split
  (zone tol / result cleaned *r20-rb03-rbtk-last-error*)
  (setq
    result
    (vl-catch-all-apply
      (quote (lambda () (r20-rb03:trace (cons (car zone) (cons (r20-rb03:split-edges (cadr zone)) (cddr zone))) nil)))
      nil))
  (if
    (and (not (vl-catch-all-error-p result)) result)
    (progn
      (setq
        cleaned
        (if tol (mapcar (quote (lambda (poly) (r20-rb03:remove-retraces poly (* 1.5 tol)))) result) result))
      (if
        (and
          (vl-every
            (quote (lambda (pair) (> (* (r20-rb03:rbtk:area (car pair)) (r20-rb03:rbtk:area (cadr pair))) 0.0)))
            (mapcar (quote list) result cleaned))
          (<=
            (abs (- (apply (quote +) (mapcar (quote r20-rb03:rbtk:area) cleaned)) (nth 3 zone)))
            (max 1.0 (* 1e-07 (nth 3 zone))))
          (r20-rb03:no-folds cleaned))
        cleaned))))

(defun
  r20-rb03:unpack
  (/ item values)
  (setq item (car *r20-rb03-record-tail*) *r20-rb03-record-tail* (cdr *r20-rb03-record-tail*))
  (cond
    ((equal item (quote (90 . -1)))
      (while
        (and *r20-rb03-record-tail* (not (equal (car *r20-rb03-record-tail*) (quote (90 . -2)))))
        (setq values (cons (r20-rb03:unpack) values)))
      (if (null *r20-rb03-record-tail*) (exit))
      (setq *r20-rb03-record-tail* (cdr *r20-rb03-record-tail*))
      (reverse values))
    ((member (car item) (quote (1 40 91))) (cdr item))
    (t (exit))))

(defun
  r20-rb03:visit
  (id lo hi node / mid)
  (if
    (= lo hi)
    t
    (progn
      (setq mid (+ lo (fix (/ (- hi lo) 2))))
      (if
        (<= id mid)
        (cons (r20-rb03:visit id lo mid (car node)) (cdr node))
        (cons (car node) (r20-rb03:visit id (1+ mid) hi (cdr node)))))))

(defun
  r20-rb03:visited
  (id lo hi node / mid)
  (if
    node
    (if
      (= lo hi)
      t
      (progn
        (setq mid (+ lo (fix (/ (- hi lo) 2))))
        (if (<= id mid) (r20-rb03:visited id lo mid (car node)) (r20-rb03:visited id (1+ mid) hi (cdr node)))))))

(defun
  r20-rb03:zone-outline
  (zone / result tol phase offset snapped)
  (if
    (= (length (cadr zone)) 1)
    (cadr zone)
    (progn
      (setq result (r20-rb03:try-split zone nil))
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
              (setq snapped (r20-rb03:snapped-zone zone tol offset)))
            (if
              (setq result (r20-rb03:try-split snapped tol))
              (setq
                result
                (mapcar
                  (quote (lambda (poly) (mapcar (quote (lambda (pt) (mapcar (quote +) pt offset))) poly)))
                  result))))))
      (if
        (null result)
        (progn (setq result (r20-rb03:outline zone)) (if (and result (not (r20-rb03:no-folds result))) (setq result nil))))
      result)))

(defun
  r20-rb03:in-window
  (zone family box)
  (vl-every
    (quote
      (lambda
        (poly)
        (vl-every
          (quote
            (lambda
              (point)
              (r20-rb03:inside-window (list nil nil (r20-rb03:rbtk:world-point point (car family) (cadr family))) box)))
          poly)))
    (cadr zone)))

(defun
  r20-rb03:adjacency
  (records / id record zone piece atoms index a b links)
  (setq id 0)
  (foreach
    record
    records
    (setq zone (car record))
    (foreach
      piece
      (cadr zone)
      (setq id (1+ id) atoms (cons (list id piece (r20-rb03:rbtk:bounds piece) (car zone) (cadr record)) atoms))))
  (setq index (r20-rb03:rbtk:index atoms))
  (foreach
    a
    atoms
    (foreach
      b
      (r20-rb03:rb2:query (r20-rb03:near (nth 2 a)) index)
      (if
        (and
          (> (car b) (car a))
          (/= (nth 3 a) (nth 3 b))
          (equal (nth 4 a) (nth 4 b))
          (r20-rb03:edge-touch (cadr a) (cadr b)))
        (setq links (cons (list (nth 3 a) (nth 3 b)) (cons (list (nth 3 b) (nth 3 a)) links))))))
  (r20-rb03:rbtk:relations links))

(defun
  r20-rb03:groups
  (records / index neighbors limit used seed id front member-id group peer result)
  (if
    records
    (progn
      (setq
        index
        (r20-rb03:rbtk:map (mapcar (quote (lambda (record) (cons (caar record) record))) records))
        neighbors
        (r20-rb03:adjacency records)
        limit
        (apply (quote max) (mapcar (quote caar) records)))
      (foreach
        seed
        records
        (setq id (caar seed))
        (if
          (not (r20-rb03:visited id 1 limit used))
          (progn
            (setq front (list id) used (r20-rb03:visit id 1 limit used) group nil)
            (while
              front
              (setq member-id (car front) front (cdr front) group (cons (r20-rb03:rbtk:get member-id index) group))
              (foreach
                peer
                (r20-rb03:rbtk:get member-id neighbors)
                (if
                  (not (r20-rb03:visited peer 1 limit used))
                  (setq used (r20-rb03:visit peer 1 limit used) front (cons peer front)))))
            (setq result (cons (reverse group) result)))))
      (reverse result))))

(defun
  r20-rb03:combine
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
      (r20-rb03:rbtk:box-union bounds (nth 2 zone))
      area
      (+ area (nth 3 zone)))
    (foreach piece (cadr zone) (setq members (cons piece members))))
  (setq
    combined
    (list (caaar group) (reverse members) bounds area low high)
    spec
    (r20-rb03:rbtk:choose (* 100.0 high) 1e-07 allowed))
  (if (and (equal spec (cadar group)) (setq loops (r20-rb03:zone-outline combined))) (list combined spec loops)))

(defun
  r20-rb03:geometry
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
            (r20-rb03:frame
              (mapcar (quote (lambda (pt) (r20-rb03:rbtk:world-point pt (car family) (cadr family)))) poly)
              "RBMERGE-PREVIEW")
            out)))
      (setq spec (cadr record) label (strcat "D" (itoa (car spec)) "@" (rtos (cadr spec) 2 2)))
      (if (setq dxf (r20-rb03:label (car record) family label "RBMERGE-PREVIEW" obstacles)) (setq out (cons dxf out)))))
  (reverse out))

(defun
  r20-rb03:handoff-memory
  (handoff)
  (if (and (listp handoff) (>= (length handoff) 4) (r20-rb03:handoff-anchor (nth 3 handoff))) handoff))

(defun
  r20-rbwf03:entry
  (/ *error* *r20-rb03-rbtk-last-error* a b box result obstacles handoff entities anchor stored)
  (defun
    *error*
    (message) (setq *r20-rbwf-last-error* message)
    (princ (strcat "\n同规格归并停止：" (if *r20-rb03-rbtk-last-error* *r20-rb03-rbtk-last-error* message)))
    (princ))
  (r20-rb03:rbt:need (> (getvar "CVPORT") 1) "请在模型空间使用。")
  (setq handoff (r20-rb03:handoff-read))
  (if (null handoff) (setq handoff (r20-rb03:handoff-memory *r20-rbzone-handoff*)))
  (r20-rb03:rbt:need handoff "本图没有可用的第2步分区数据。请APPLOAD新版02，运行RBZONE，看到可以运行RBMERGE后再试。")
  (setq a (r20-rbwf:getpoint "\n框选要归并的第2步结果，第一个角点："))
  (r20-rb03:rbt:need a "已取消。")
  (setq b (r20-rbwf:getcorner a "\n对角点（请完整框住要归并的块）："))
  (r20-rb03:rbt:need b "已取消。")
  (setq box (r20-rb03:rbtk:bounds (list a b)))
  (r20-rb03:rbt:need (and (> (r20-rb03:span box 0) 0.0) (> (r20-rb03:span box 1) 0.0)) "请框出有面积的范围。")
  (setq result (r20-rb03:plan handoff box))
  (r20-rb03:rbt:need (> (cadr result) 0) "框内没有完整且已通过轮廓检查的第2步分区。")
  (setq obstacles (car (r20-rb03:source-check (list (quote (saved . t)) (cons (quote settings) (cadr handoff))) box)))
  (setq
    entities
    (r20-rb03:draw (r20-rb03:geometry result obstacles))
    anchor
    (vl-some
      (quote
        (lambda
          (en / data)
          (setq data (r20-rbwf:entget en nil))
          (if (= (cdr (assoc 0 data)) "LWPOLYLINE") (cdr (assoc 5 data)))))
      entities)
    *r20-rbmerge-handoff*
    (list result (cadr handoff) nil anchor)
    stored
    (vl-catch-all-apply (quote r20-rb03:save-rect-handoff) (list *r20-rbmerge-handoff*)))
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
  r20-rb041:adjacency
  (records / id record zone piece atoms index a b links)
  (setq id 0)
  (foreach
    record
    records
    (setq zone (car record))
    (foreach
      piece
      (cadr zone)
      (setq id (1+ id) atoms (cons (list id piece (r20-rb041:rbtk:bounds piece) (car zone) (cadr record)) atoms))))
  (setq index (r20-rb041:rbtk:index atoms))
  (foreach
    a
    atoms
    (foreach
      b
      (r20-rb041:rb2:query (r20-rb041:near (nth 2 a)) index)
      (if
        (and
          (> (car b) (car a))
          (/= (nth 3 a) (nth 3 b))
          (equal (nth 4 a) (nth 4 b))
          (r20-rb041:edge-touch (cadr a) (cadr b)))
        (setq links (cons (list (nth 3 a) (nth 3 b)) (cons (list (nth 3 b) (nth 3 a)) links))))))
  (r20-rb041:rbtk:relations links))

(defun
  r20-rb041:candidate-groups
  (records / index neighbors limit used seed id front member-id group peer result)
  (if
    records
    (progn
      (setq
        index
        (r20-rb041:rbtk:map (mapcar (quote (lambda (record) (cons (caar record) record))) records))
        neighbors
        (r20-rb041:candidate-adjacency records)
        limit
        (apply (quote max) (mapcar (quote caar) records)))
      (foreach
        seed
        records
        (setq id (caar seed))
        (if
          (not (r20-rb041:visited id 1 limit used))
          (progn
            (setq front (list id) used (r20-rb041:visit id 1 limit used) group nil)
            (while
              front
              (setq member-id (car front) front (cdr front) group (cons (r20-rb041:rbtk:get member-id index) group))
              (foreach
                peer
                (r20-rb041:rbtk:get member-id neighbors)
                (if
                  (not (r20-rb041:visited peer 1 limit used))
                  (setq used (r20-rb041:visit peer 1 limit used) front (cons peer front)))))
            (setq result (cons (reverse group) result)))))
      (reverse result))))

(defun
  r20-rb041:center
  (poly / n)
  (setq n (float (length poly)))
  (list (/ (apply (quote +) (mapcar (quote car) poly)) n) (/ (apply (quote +) (mapcar (quote cadr) poly)) n)))

(defun
  r20-rb041:combine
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
      (r20-rb041:rbtk:box-union bounds (nth 2 zone))
      area
      (+ area (nth 3 zone)))
    (foreach piece (cadr zone) (setq members (cons piece members))))
  (setq
    combined
    (list (caaar group) (reverse members) bounds area low high)
    spec
    (r20-rb041:rbtk:choose (* 100.0 high) 1e-07 allowed))
  (if (and (equal spec (cadar group)) (setq loops (r20-rb041:zone-outline combined))) (list combined spec loops)))

(defun
  r20-rb041:corners
  (box)
  (list
    (list (car box) (cadr box))
    (list (nth 2 box) (cadr box))
    (list (nth 2 box) (nth 3 box))
    (list (car box) (nth 3 box))))

(defun
  r20-rb041:draw
  (geometry / result made data)
  (r20-rb041:rbt:need
    (and
      (r20-rb041:rbtio:ensure-layer "RBRECT-P-RANGE" 4)
      (if
        (vl-some (quote (lambda (item) (= (cdr (assoc 8 item)) "RBRECT-P-REVIEW"))) geometry)
        (r20-rb041:rbtio:ensure-layer "RBRECT-P-REVIEW" 30)
        t)
      (if
        (vl-some (quote (lambda (item) (= (cdr (assoc 8 item)) "RBRECT-P-UNSIZED"))) geometry)
        (r20-rb041:rbtio:ensure-layer "RBRECT-P-UNSIZED" 30)
        t)
      (or (r20-rbwf:tblsearch "APPID" "RBRECT") (regapp "RBRECT")))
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
            (r20-rb041:rbt:need
              (r20-rbwf:entmake
                (if (assoc -3 data) data (append data (quote ((-3 ("RBRECT" (1000 . "CELL-RECT-1"))))))))
              "无法写入候选框。")
            (setq made (cons (entlast) made)))))
      nil))
  (if (vl-catch-all-error-p result) (progn (foreach data made (entdel data)) (r20-rb041:rbt:need nil "04.1预览未写入。"))))

(defun
  r20-rb041:edge-touch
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
          (<= (abs (r20-rb041:rbtk:cross p q u)) (* tol (distance p q)))
          (<= (abs (r20-rb041:rbtk:cross p q v)) (* tol (distance p q))))
        (setq shared t))))
  shared)

(defun
  r20-rb041:frame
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
  r20-rb041:geometry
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
          (setq id (1+ id) replacement (r20-rb041:rbtk:get id changes))
          (if
            (not (eq replacement (quote skip)))
            (progn
              (if replacement (setq leaf replacement))
              (setq
                box
                (car leaf)
                corners
                (r20-rb041:corners box)
                frame-family
                (if (nth 5 leaf) (nth 5 leaf) family)
                needs-review
                (nth 4 leaf)
                layer
                (if needs-review "RBRECT-P-REVIEW" "RBRECT-P-RANGE")
                frame-data
                (r20-rb041:frame (r20-rb041:world corners frame-family) layer)
                count
                (1+ count))
              (if
                (nth 5 leaf)
                (setq
                  frame-data
                  (append frame-data (r20-rb041:axis-data (cadr family) (cadr frame-family)))
                  corners
                  (r20-rb041:rbtk:local-points (r20-rb041:world corners frame-family) (car family) (cadr family))
                  box
                  (r20-rb041:rbtk:bounds corners)))
              (setq geometry (cons frame-data geometry))
              (if (and (cdddr leaf) (nth 3 leaf)) (setq wide (1+ wide)))
              (if needs-review (setq blocked (1+ blocked)))
              (if
                (setq
                  marker
                  (r20-rb041:label (list 0 (list corners) box (r20-rb041:box-area box)) family label layer obstacles))
                (setq geometry (cons marker geometry)))))))
      (if (> source 0.01) (setq review (1+ review)))))
  (list (reverse geometry) count review wide partial remaining blocked))

(defun
  r20-rb041:groups
  (records / index neighbors limit used seed id front member-id group peer result)
  (if
    records
    (progn
      (setq
        index
        (r20-rb041:rbtk:map (mapcar (quote (lambda (record) (cons (caar record) record))) records))
        neighbors
        (r20-rb041:adjacency records)
        limit
        (apply (quote max) (mapcar (quote caar) records)))
      (foreach
        seed
        records
        (setq id (caar seed))
        (if
          (not (r20-rb041:visited id 1 limit used))
          (progn
            (setq front (list id) used (r20-rb041:visit id 1 limit used) group nil)
            (while
              front
              (setq member-id (car front) front (cdr front) group (cons (r20-rb041:rbtk:get member-id index) group))
              (foreach
                peer
                (r20-rb041:rbtk:get member-id neighbors)
                (if
                  (not (r20-rb041:visited peer 1 limit used))
                  (setq used (r20-rb041:visit peer 1 limit used) front (cons peer front)))))
            (setq result (cons (reverse group) result)))))
      (reverse result))))

(defun
  r20-rb041:handoff-anchor
  (handle / en data)
  (if
    (and
      (eq (type handle) (quote str))
      (setq en (handent handle))
      (setq data (r20-rbwf:entget en (quote ("RBMERGE")))))
    (and (= (cdr (assoc 0 data)) "LWPOLYLINE") (equal (cdr (assoc 1000 (cdadr (assoc -3 data)))) "CELL-MERGE-1"))))

(defun
  r20-rb041:handoff-memory
  (handoff)
  (if (and (listp handoff) (>= (length handoff) 4) (r20-rb041:handoff-anchor (nth 3 handoff))) handoff))

(defun
  r20-rb041:handoff-read
  (/ data content handle value *r20-rb041-record-tail*)
  (if
    (setq data (r20-rbwf:dictsearch (namedobjdict) "RBMERGE_STEP3_V1"))
    (progn
      (setq content (member (quote (1 . "RBMERGE-STEP3-1")) data) handle (cdr (cadr content)))
      (if
        (and content (r20-rb041:handoff-anchor handle))
        (progn
          (setq *r20-rb041-record-tail* (cddr content) value (vl-catch-all-apply (quote r20-rb041:unpack) nil))
          (if
            (and
              (not (vl-catch-all-error-p value))
              (= (length value) 4)
              (null *r20-rb041-record-tail*)
              (numberp (cadr value))
              (> (cadr value) 0))
            (list
              (car value)
              (list (cons (quote spacing) (cadr value)) (cons (quote text-layer) (nth 2 value)))
              (nth 3 value)
              handle)))))))

(defun
  r20-rb041:in-window
  (zone family box)
  (vl-every
    (quote
      (lambda
        (poly)
        (vl-every
          (quote
            (lambda
              (point)
              (r20-rb041:inside-window (list nil nil (r20-rb041:rbtk:world-point point (car family) (cadr family))) box)))
          poly)))
    (cadr zone)))

(defun r20-rb041:inside-window (number box) (r20-rb041:rbz:within (trans (append (nth 2 number) (quote (0.0))) 0 1) box))

(defun
  r20-rb041:label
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
    (min 180.0 (/ (min (r20-rb041:span (nth 2 zone) 0) (r20-rb041:span (nth 2 zone) 1)) 5.0))
    center
    (r20-rb041:center (r20-rb041:corners (nth 2 zone)))
    metrics
    (textbox (list (quote (0 . "TEXT")) (quote (7 . "Standard")) (cons 1 label) (quote (40 . 1.0))))
    w
    (if metrics (+ (- (caadr metrics) (caar metrics)) 0.3) (strlen label))
    h
    (if metrics (+ (- (cadadr metrics) (cadar metrics)) 0.35) 1.5))
  (foreach piece (cadr zone) (foreach p (r20-rb041:sites piece) (setq options (cons (cons p piece) options))))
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
              (setq corner (r20-rb041:corners (append (mapcar (quote -) p dims) (mapcar (quote +) p dims))))
              (vl-every
                (quote (lambda (pt) (eq (quote inside) (r20-rb041:rbtk:inside pt (cdr candidate) 0.001))))
                corner)
              (not
                (r20-rb041:rb2:query
                  (r20-rb041:rbtk:bounds
                    (mapcar (quote (lambda (pt) (r20-rb041:rbtk:world-point pt (car item) (cadr item)))) corner))
                  obstacles)))
            (setq
              best
              score
              result
              (r20-rb041:mark
                (r20-rb041:rbtk:world-point p (car item) (cadr item))
                size
                label
                (r20-rb041:rbtk:readable (cadr item))
                layer)))))))
  result)

(defun
  r20-rb041:mark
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

(defun r20-rb041:near (box) (list (- (car box) 0.01) (- (cadr box) 0.01) (+ (nth 2 box) 0.01) (+ (nth 3 box) 0.01)))

(defun
  r20-rb041:no-folds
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
        (cons (list id segment (r20-rb041:rbtk:bounds segment)) edges))))
  (setq tree (r20-rb041:rbtk:index edges))
  (while
    (and edges (not fold))
    (setq edge (car edges) edges (cdr edges))
    (foreach
      peer
      (r20-rb041:rb2:query (r20-rb041:near (nth 2 edge)) tree)
      (if (and (> (car peer) (car edge)) (r20-rb041:edge-touch (cadr edge) (cadr peer))) (setq fold t))))
  (not fold))

(defun
  r20-rb041:outline
  (zone / loops *r20-rb041-rbtk-last-error*)
  (if
    (= (length (cadr zone)) 1)
    (cadr zone)
    (progn
      (setq loops (vl-catch-all-apply (quote r20-rb041:trace) (list zone nil)))
      (if (vl-catch-all-error-p loops) (setq loops nil))
      (if
        (and (null loops) (<= (length (cadr zone)) 200))
        (progn
          (setq loops (vl-catch-all-apply (quote r20-rb041:trace) (list zone t)))
          (if (vl-catch-all-error-p loops) (setq loops nil))))
      loops)))

(defun
  r20-rb041:outside-caps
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
              (r20-rb041:rbt:bounds-overlap (r20-rb041:rbtk:bounds piece) (car cap))
              (> (r20-rb041:area (r20-rb041:rbt:intersection piece (cadr cap))) 0.01))
            (r20-rb041:rbt:subtract piece (cadr cap))
            (list piece))
          parts)))
    (setq pieces (reverse parts)))
  pieces)

(defun r20-rb041:overlap (a b axis) (- (min (nth (+ axis 2) a) (nth (+ axis 2) b)) (max (nth axis a) (nth axis b))))

(defun
  r20-rb041:plan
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
  (setq clipped 0 cap-index (r20-rb041:polygon-index caps))
  (foreach
    family
    (caar handoff)
    (setq local-window (r20-rb041:window-in-family box family) local-bounds (r20-rb041:rbtk:bounds local-window))
    (foreach
      record
      (nth 2 family)
      (setq zone (car record))
      (cond
        ((r20-rb041:in-window zone family box) (setq selected (cons (list family record) selected)))
        ((and
            (r20-rb041:rbt:bounds-overlap (nth 2 zone) local-bounds)
            (vl-some
              (quote (lambda (poly) (> (r20-rb041:area (r20-rb041:rbt:intersection poly local-window)) 1.0)))
              (cadr zone)))
          (setq clipped (1+ clipped))))))
  (setq protected caps)
  (foreach
    entry
    selected
    (foreach
      poly
      (nth 2 (cadr entry))
      (if (< (r20-rb041:rbtk:area poly) 0.0) (setq protected (cons (r20-rb041:world poly (car entry)) protected)))))
  (setq protected (r20-rb041:polygon-index protected))
  (foreach
    entry
    (vl-sort selected (quote r20-rb041:larger-first))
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
        (quote (lambda (poly) (list (r20-rb041:rbtk:bounds poly) poly)))
        (vl-remove-if-not (quote (lambda (p) (< (r20-rb041:rbtk:area p) 0.0))) loops))
      local-caps
      (r20-rb041:local-caps zone family cap-index)
      source
      (r20-rb041:outside-caps (cadr zone) local-caps)
      leaf
      (r20-rb041:leaf source)
      hole
      (append hole local-caps)
      tilted
      (if leaf (r20-rb041:tilted-leaf leaf loops family box protected))
      candidates
      (cond (tilted (list tilted)) (leaf (r20-rb041:local-patch leaf loops hole))))
    (if (and leaf (null candidates)) (setq candidates (r20-rb041:decompose leaf points hole 3)))
    (if (and leaf hole (null candidates)) (setq candidates (r20-rb041:around-holes leaf points hole 5)))
    (if
      (and
        (car candidates)
        (null (cdr candidates))
        (setq split (r20-rb041:notch-split leaf loops (car candidates) hole)))
      (setq candidates split))
    (if (and leaf (null tilted)) (setq candidates (r20-rb041:cover-remainder source candidates hole)))
    (setq rows (cons (list family record candidates (if leaf (nth 2 leaf) 0.0) 0.0) rows)))
  (list (reverse rows) clipped))

(defun r20-rb041:rb2:g (k p) (cdr (assoc k p)))

(defun r20-rb041:rb2:polys (box tree) (mapcar (quote cadr) (r20-rb041:rb2:query box tree)))

(defun r20-rb041:rb2:put (k v p) (if (assoc k p) (subst (cons k v) (assoc k p) p) (cons (cons k v) p)))

(defun
  r20-rb041:rb2:query
  (box tree / out cell)
  (if
    (and tree (r20-rb041:rbt:bounds-overlap box (car tree)))
    (if
      (cadr tree)
      (progn
        (foreach cell (cadr tree) (if (r20-rb041:rbt:bounds-overlap box (nth 2 cell)) (setq out (cons cell out))))
        out)
      (append (r20-rb041:rb2:query box (nth 2 tree)) (r20-rb041:rb2:query box (nth 3 tree))))))

(defun
  r20-rb041:rb42:cap-name
  (layer / upper)
  (setq upper (strcase layer))
  (or (wcmatch layer "*承台*,*承臺*") (wcmatch upper "*PILE*CAP*,CAP,CAPS,CT")))

(defun
  r20-rb041:rbt:bounds-overlap
  (a b)
  (and (< (car a) (nth 2 b)) (< (car b) (nth 2 a)) (< (cadr a) (nth 3 b)) (< (cadr b) (nth 3 a))))

(defun
  r20-rb041:rbt:clean-poly
  (ps / result p)
  (foreach p ps (if (or (null result) (> (distance p (car result)) 1e-05)) (setq result (cons p result))))
  (setq result (reverse result))
  (if
    (and (> (length result) 1) (< (distance (car result) (last result)) 1e-05))
    (setq result (reverse (cdr (reverse result)))))
  (if (and (>= (length result) 3) (> (abs (r20-rb041:rbtk:area result)) 0.0001)) result))

(defun
  r20-rb041:rbt:clip-cts
  (ps cts / parts nextpart ct piece)
  (setq parts (list ps))
  (foreach
    ct
    cts
    (setq nextpart nil)
    (foreach piece parts (setq nextpart (append nextpart (r20-rb041:rbt:subtract piece ct))))
    (setq parts nextpart))
  parts)

(defun
  r20-rb041:rbt:conform
  (polys / allpoints points item p tail a b len2 ratio candidates q vertices)
  (foreach item polys (foreach p (cadr item) (setq allpoints (cons p allpoints))))
  (setq allpoints (r20-rb041:rbtk:sorted allpoints))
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
                (<= (abs (r20-rb041:rbtk:cross a b p)) (* 0.001 (sqrt len2))))
              (setq candidates (cons (list ratio p) candidates))))))
      (setq candidates (vl-sort candidates (quote (lambda (x y) (< (car x) (car y))))))
      (foreach
        q
        candidates
        (if
          (or (null vertices) (> (distance (car vertices) (cadr q)) 0.001))
          (setq vertices (cons (cadr q) vertices)))))
    (setq vertices (reverse vertices) points (cons (list (car item) vertices (r20-rb041:rbtk:bounds vertices)) points)))
  (reverse points))

(defun
  r20-rb041:rbt:half
  (ps a b sign / out prev dp dc curr ratio hit)
  (if
    ps
    (progn
      (setq prev (last ps) dp (* sign (r20-rb041:rbtk:cross a b prev)))
      (foreach
        curr
        ps
        (setq dc (* sign (r20-rb041:rbtk:cross a b curr)))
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
      (r20-rb041:rbt:clean-poly (reverse out)))))

(defun
  r20-rb041:rbt:intersection
  (subject clip / tail remaining)
  (if (< (r20-rb041:rbtk:area clip) 0.0) (setq clip (reverse clip)))
  (setq remaining subject tail (append clip (list (car clip))))
  (while
    (and remaining (cdr tail))
    (setq remaining (r20-rb041:rbt:half remaining (car tail) (cadr tail) 1.0) tail (cdr tail)))
  remaining)

(defun r20-rb041:rbt:need (test message) (if (not test) (r20-rb041:rbtk:fail message)))

(defun
  r20-rb041:rbt:subtract
  (subject cutter / remaining out outside tail)
  (if (< (r20-rb041:rbtk:area cutter) 0.0) (setq cutter (reverse cutter)))
  (setq remaining subject tail (append cutter (list (car cutter))))
  (while
    (and remaining (cdr tail))
    (setq outside (r20-rb041:rbt:half remaining (car tail) (cadr tail) -1.0))
    (if outside (setq out (cons outside out)))
    (setq remaining (r20-rb041:rbt:half remaining (car tail) (cadr tail) 1.0) tail (cdr tail)))
  (reverse out))

(defun
  r20-rb041:rbtf:locked
  (layer / data)
  (setq data (r20-rbwf:tblsearch "LAYER" layer))
  (or (null data) (/= 0 (logand 4 (cdr (assoc 70 data))))))

(defun
  r20-rb041:rbtf:number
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
  r20-rb041:rbtf:text
  (data / result pair)
  (setq result "")
  (foreach pair data (if (member (car pair) (quote (1 3))) (setq result (strcat result (cdr pair)))))
  result)

(defun
  r20-rb041:rbtio:ensure-layer
  (name color)
  (if
    (r20-rbwf:tblsearch "LAYER" name)
    (not (r20-rb041:rbtf:locked name))
    (r20-rbwf:entmake
      (list
        (quote (0 . "LAYER"))
        (quote (100 . "AcDbSymbolTableRecord"))
        (quote (100 . "AcDbLayerTableRecord"))
        (cons 2 name)
        (quote (70 . 0))
        (cons 62 color)
        (quote (6 . "Continuous"))))))

(defun
  r20-rb041:rbtk:allowed
  (/ dia spacing result)
  (foreach
    dia
    (r20-rb041:rbtk:cfg (quote diameters))
    (foreach
      spacing
      (r20-rb041:rbtk:cfg (quote spacings))
      (setq result (cons (list (r20-rb041:rbtk:bar-area dia spacing) dia spacing) result))))
  (vl-sort
    result
    (quote
      (lambda (a b) (r20-rb041:rbtk:less (list (car a) (cadr a) (- (caddr a))) (list (car b) (cadr b) (- (caddr b))))))))

(defun
  r20-rb041:rbtk:anchor
  (data / h v p)
  (setq h (if (assoc 72 data) (cdr (assoc 72 data)) 0) v (if (assoc 73 data) (cdr (assoc 73 data)) 0))
  (if
    (and (= (cdr (assoc 0 data)) "TEXT") (r20-rb041:rbtk:xy data) (not (member h (quote (3 5)))))
    (progn
      (setq p (cdr (assoc (if (or (/= h 0) (/= v 0)) 11 10) data)))
      (if (and p (or (< (length p) 3) (< (abs (caddr p)) 1e-06))) (list (car p) (cadr p))))))

(defun r20-rb041:rbtk:angle-key (angle) (r20-rb041:rbtk:round-even (/ (r20-rb041:rbtk:axis-angle angle) 1e-06)))

(defun
  r20-rb041:rbtk:area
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
  r20-rb041:rbtk:axis-angle
  (angle)
  (setq angle (rem angle pi))
  (if (< angle 0.0) (setq angle (+ angle pi)))
  (if (< (min angle (- pi angle)) 1e-10) 0.0 angle))

(defun r20-rb041:rbtk:bar-area (diameter spacing) (/ (* (/ (* pi (* diameter diameter)) 4.0) 1000.0) spacing))

(defun
  r20-rb041:rbtk:boundary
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
    (r20-rb041:rbtk:sorted handles)
    (setq vertices (r20-rb041:rbtk:get handle polygons))
    (if (< (r20-rb041:rbtk:area vertices) 0) (setq vertices (reverse vertices)))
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
        (r20-rb041:rbtk:pkey a tol)
        kb
        (r20-rb041:rbtk:pkey b tol)
        coordinates
        (cons (list ka counter a) (cons (list kb (1+ counter) b) coordinates))
        counter
        (+ counter 2)
        edges
        (cons (list (if (r20-rb041:rbtk:less ka kb) (list ka kb) (list kb ka)) handle ka kb) edges))))
  (setq ordered (r20-rb041:rbtk:sorted coordinates))
  (while
    ordered
    (setq key (caar ordered) coords (cons (cons key (caddar ordered)) coords))
    (while (and ordered (equal key (caar ordered))) (setq ordered (cdr ordered))))
  (setq coords (r20-rb041:rbtk:map coords) ordered (r20-rb041:rbtk:sorted edges))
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
      (t (r20-rb041:rbtk:fail "网格边重复或重叠，无法生成可靠边界。"))))
  (setq pending (r20-rb041:rbtk:sorted pending))
  (foreach edge pending (setq outpairs (cons edge outpairs) inpairs (cons (reverse edge) inpairs)))
  (setq outgoing (r20-rb041:rbtk:relations outpairs) incoming (r20-rb041:rbtk:relations inpairs))
  (foreach
    edge
    pending
    (setq ka (car edge) kb (cadr edge))
    (if
      (/= (length (r20-rb041:rbtk:get ka outgoing)) (length (r20-rb041:rbtk:get ka incoming)))
      (r20-rb041:rbtk:fail "网格边界不平衡，请检查网格是否连续。"))
    (setq
      a
      (r20-rb041:rbtk:get ka coords)
      b
      (r20-rb041:rbtk:get kb coords)
      reverse-angle
      (atan (- (cadr a) (cadr b)) (- (car a) (car b)))
      best
      nil
      best-delta
      nil)
    (foreach
      candidate
      (r20-rb041:rbtk:get kb outgoing)
      (setq
        a
        (r20-rb041:rbtk:get candidate coords)
        delta
        (rem (- reverse-angle (atan (- (cadr a) (cadr b)) (- (car a) (car b)))) (* 2.0 pi)))
      (if (< delta 0) (setq delta (+ delta (* 2.0 pi))))
      (if
        (or (null best) (< delta best-delta) (and (= delta best-delta) (r20-rb041:rbtk:less candidate best)))
        (setq best candidate best-delta delta)))
    (setq successor (list kb best) successors (cons (cons edge successor) successors) used (cons successor used)))
  (if (/= (length (r20-rb041:rbtk:sorted used)) (length pending)) (r20-rb041:rbtk:fail "网格边界存在交叉或不连续，未绘图。"))
  (setq tree (r20-rb041:rbtk:map successors))
  (while
    pending
    (setq start (car pending) current start walk nil count 0)
    (while
      (or (= count 0) (not (equal current start)))
      (if (not (member current pending)) (r20-rb041:rbtk:fail "网格边界未闭合，未绘图。"))
      (setq
        walk
        (cons (car current) walk)
        pending
        (vl-remove current pending)
        current
        (r20-rb041:rbtk:get current tree)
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
          (setq part (cons key part) points (mapcar (quote (lambda (k) (r20-rb041:rbtk:get k coords))) part) stack hit)
          (if
            (or (< (length points) 3) (< (abs (r20-rb041:rbtk:area points)) (* tol tol)))
            (r20-rb041:rbtk:fail "网格边界退化，未绘图。"))
          (setq loops (cons points loops)))
        (setq stack (cons key stack)))))
  (reverse loops))

(defun
  r20-rb041:rbtk:bounds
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
  r20-rb041:rbtk:box-union
  (a b)
  (if a (list (min (car a) (car b)) (min (cadr a) (cadr b)) (max (nth 2 a) (nth 2 b)) (max (nth 3 a) (nth 3 b))) b))

(defun r20-rb041:rbtk:cfg (key) (cdr (assoc key *r20-rb041-rbtk-config*)))

(defun
  r20-rb041:rbtk:choose
  (deficit epsilon allowed / found)
  (while
    (and allowed (null found))
    (if (>= (+ (caar allowed) epsilon) deficit) (setq found (cdar allowed)))
    (setq allowed (cdr allowed)))
  found)

(defun
  r20-rb041:rbtk:cross
  (a b c)
  (- (* (- (car b) (car a)) (- (cadr c) (cadr b))) (* (- (cadr b) (cadr a)) (- (car c) (car b)))))

(defun r20-rb041:rbtk:drop (n items) (repeat n (setq items (cdr items))) items)

(defun r20-rb041:rbtk:fail (message) (setq *r20-rbwf-last-error* message) (setq *r20-rb041-rbtk-last-error* message) (exit))

(defun
  r20-rb041:rbtk:get
  (key tree / found result entry)
  (while
    (and tree (not found))
    (setq entry (car tree))
    (cond
      ((equal key (car entry)) (setq result (cdr entry) found t))
      ((r20-rb041:rbtk:less key (car entry)) (setq tree (cadr tree)))
      (t (setq tree (caddr tree)))))
  result)

(defun
  r20-rb041:rbtk:index
  (cells / box cell axis ordered half left right)
  (foreach cell cells (setq box (r20-rb041:rbtk:box-union box (nth 2 cell))))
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
        (r20-rb041:rbtk:index (r20-rb041:rbtk:take half ordered))
        right
        (r20-rb041:rbtk:index (r20-rb041:rbtk:drop half ordered)))
      (list box nil left right))))

(defun
  r20-rb041:rbtk:inside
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
  r20-rb041:rbtk:less
  (a b)
  (cond
    ((equal a b) nil)
    ((and (listp a) (listp b))
      (while (and a b (equal (car a) (car b))) (setq a (cdr a) b (cdr b)))
      (cond ((null a) (not (null b))) ((null b) nil) (t (r20-rb041:rbtk:less (car a) (car b)))))
    (t (< a b))))

(defun
  r20-rb041:rbtk:local-points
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
  r20-rb041:rbtk:map
  (entries / *r20-rb041-rbtk-map-tail*)
  (setq *r20-rb041-rbtk-map-tail* (vl-sort entries (quote (lambda (a b) (r20-rb041:rbtk:less (car a) (car b))))))
  (r20-rb041:rbtk:map-count (length *r20-rb041-rbtk-map-tail*)))

(defun
  r20-rb041:rbtk:map-count
  (n / left entry right half)
  (if
    (> n 0)
    (progn
      (setq
        half
        (fix (/ n 2))
        left
        (r20-rb041:rbtk:map-count half)
        entry
        (car *r20-rb041-rbtk-map-tail*)
        *r20-rb041-rbtk-map-tail*
        (cdr *r20-rb041-rbtk-map-tail*)
        right
        (r20-rb041:rbtk:map-count (- n half 1)))
      (list entry left right))))

(defun
  r20-rb041:rbtk:pkey
  (p tol)
  (list (r20-rb041:rbtk:round-even (/ (car p) tol)) (r20-rb041:rbtk:round-even (/ (cadr p) tol))))

(defun
  r20-rb041:rbtk:readable
  (angle)
  (setq angle (rem angle (* 2.0 pi)))
  (if (< angle 0) (setq angle (+ angle (* 2.0 pi))))
  (if (and (> angle (/ pi 2.0)) (<= angle (* pi 1.5))) (rem (+ angle pi) (* 2.0 pi)) angle))

(defun
  r20-rb041:rbtk:relations
  (pairs / ordered key vals entries pair)
  (setq ordered (r20-rb041:rbtk:sorted pairs))
  (while
    ordered
    (setq key (caar ordered) vals nil)
    (while (and ordered (equal key (caar ordered))) (setq vals (cons (cadar ordered) vals) ordered (cdr ordered)))
    (setq entries (cons (cons key (reverse vals)) entries)))
  (r20-rb041:rbtk:map entries))

(defun
  r20-rb041:rbtk:round-even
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

(defun r20-rb041:rbtk:sorted (items) (vl-sort items (quote r20-rb041:rbtk:less)))

(defun
  r20-rb041:rbtk:take
  (n items / out)
  (repeat n (setq out (cons (car items) out) items (cdr items)))
  (reverse out))

(defun
  r20-rb041:rbtk:vertices
  (data / points pair valid signs n tail value)
  (setq
    valid
    (and
      (= (cdr (assoc 0 data)) "LWPOLYLINE")
      (assoc 70 data)
      (/= 0 (logand 1 (cdr (assoc 70 data))))
      (r20-rb041:rbtk:xy data)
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
          (r20-rb041:rbtk:cross (car tail) (cadr tail) (caddr tail))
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
  r20-rb041:rbtk:world-point
  (p origin angle)
  (list
    (+ (car origin) (* (cos angle) (car p)) (- (* (sin angle) (cadr p))))
    (+ (cadr origin) (* (sin angle) (car p)) (* (cos angle) (cadr p)))))

(defun
  r20-rb041:rbtk:xy
  (data / normal)
  (setq normal (cdr (assoc 210 data)))
  (or (null normal) (equal normal (quote (0.0 0.0 1.0)) 1e-09)))

(defun
  r20-rb041:rbz:within
  (point box)
  (and box (<= (car box) (car point) (nth 2 box)) (<= (cadr box) (cadr point) (nth 3 box))))

(defun
  r20-rb041:record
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
          (r20-rb041:rbtk:axis-angle (atan (cadr axis) (car axis)))
          layer)))))

(defun
  r20-rb041:remove-retraces
  (poly tol / count scan remaining changed)
  (setq changed t)
  (while
    (and changed (> (setq count (length poly)) 4))
    (setq scan (append poly poly) remaining count changed nil)
    (while
      (and (> remaining 0) (not changed))
      (if
        (and (<= (distance (car scan) (caddr scan)) tol) (> (distance (car scan) (cadr scan)) (* 10.0 tol)))
        (setq poly (cons (car scan) (r20-rb041:rbtk:take (- count 3) (cdddr scan))) changed t)
        (setq scan (cdr scan) remaining (1- remaining)))))
  poly)

(defun
  r20-rb041:sites
  (piece / center out p q tail)
  (setq center (r20-rb041:center piece) out (list center) tail (append piece (list (car piece))))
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
  r20-rb041:snap-piece
  (poly tol offset / result point key)
  (foreach
    point
    poly
    (setq key (mapcar (quote (lambda (n) (* n tol))) (r20-rb041:rbtk:pkey (mapcar (quote -) point offset) tol)))
    (if (not (equal key (car result))) (setq result (cons key result))))
  (if (equal (car result) (last result)) (setq result (cdr result)))
  (reverse result))

(defun
  r20-rb041:snapped-zone
  (zone tol offset / result poly snapped bounds width height invalid)
  (foreach
    poly
    (cadr zone)
    (setq snapped (r20-rb041:snap-piece poly tol offset))
    (if
      (and (>= (length snapped) 3) (> (abs (r20-rb041:rbtk:area snapped)) (* tol tol)))
      (setq result (cons snapped result))
      (progn
        (setq bounds (r20-rb041:rbtk:bounds poly) width (r20-rb041:span bounds 0) height (r20-rb041:span bounds 1))
        (if (> (abs (r20-rb041:rbtk:area poly)) (* tol (+ width height tol))) (setq invalid t)))))
  (if (and result (not invalid)) (cons (car zone) (cons (reverse result) (cddr zone)))))

(defun
  r20-rb041:source-box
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
    (r20-rb041:rbtk:bounds
      (mapcar
        (quote (lambda (p) (r20-rb041:rbtk:world-point p start angle)))
        (r20-rb041:corners
          (list
            (- (caar measured) (* 0.15 h))
            (- (cadar measured) (* 0.15 h))
            (+ (caadr measured) (* 0.15 h))
            (+ (cadadr measured) (* 0.15 h))))))))

(defun
  r20-rb041:source-check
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
  (setq source-layer (r20-rb041:rb2:g (quote text-layer) (r20-rb041:rb2:g (quote settings) audit)) id 0 i 0)
  (foreach
    row
    (r20-rb041:rb2:g (quote cells) audit)
    (foreach number (r20-rb041:rb2:g (quote numbers) row) (setq handles (cons (cons (car number) t) handles))))
  (foreach
    number
    (r20-rb041:rb2:g (quote unplaced) audit)
    (setq handles (cons (cons (car number) t) handles) unresolved (cons (list (nth 2 number) nil) unresolved)))
  (setq known (r20-rb041:rbtk:map handles) ss (r20-rbwf:ssget "_X" (quote ((0 . "TEXT") (410 . "Model")))))
  (repeat
    (if ss (sslength ss) 0)
    (setq data (r20-rbwf:entget (ssname ss i) nil) i (1+ i))
    (if
      (and
        (= (cdr (assoc 8 data)) source-layer)
        (setq value (r20-rb041:rbtf:number (r20-rb041:rbtf:text data)))
        (setq anchor (r20-rb041:rbtk:anchor data))
        (r20-rb041:inside-window (list nil nil anchor) box))
      (progn
        (if
          (and
            (not (r20-rb041:rb2:g (quote saved) audit))
            (> value 0.0)
            (not (r20-rb041:rbtk:get (cdr (assoc 5 data)) known)))
          (setq missing (cons (list anchor (cdr (assoc 40 data))) missing)))
        (if
          (setq text-box (r20-rb041:source-box data))
          (setq id (1+ id) obstacles (cons (list id nil text-box) obstacles))))))
  (list (r20-rb041:rbtk:index obstacles) missing unresolved))

(defun r20-rb041:span (box axis) (- (nth (+ axis 2) box) (nth axis box)))

(defun
  r20-rb041:spec-options
  (spacing config / *r20-rb041-rbtk-config*)
  (setq *r20-rb041-rbtk-config* (r20-rb041:rb2:put (quote spacings) (list spacing) config))
  (r20-rb041:rbtk:allowed))

(defun
  r20-rb041:split-edges
  (members / id nodes poly point tree out split tail a b edge len t0 pts entry)
  (setq id 0)
  (foreach
    poly
    members
    (foreach point poly (setq id (1+ id) nodes (cons (list id point (r20-rb041:rbtk:bounds (list point))) nodes))))
  (setq tree (r20-rb041:rbtk:index nodes))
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
          (r20-rb041:rb2:query (r20-rb041:near (r20-rb041:rbtk:bounds (list a b))) tree)
          (setq
            point
            (cadr entry)
            t0
            (/ (+ (* (car edge) (- (car point) (car a))) (* (cadr edge) (- (cadr point) (cadr a)))) len))
          (if
            (and (> t0 0.001) (< t0 (- len 0.001)) (<= (abs (r20-rb041:rbtk:cross a b point)) (* 0.001 len)))
            (setq pts (cons (list t0 point) pts)))))
      (setq split (cons a split))
      (foreach
        entry
        (r20-rb041:rbtk:sorted pts)
        (if (> (distance (cadr entry) (car split)) 0.001) (setq split (cons (cadr entry) split)))))
    (setq out (cons (reverse split) out)))
  (reverse out))

(defun
  r20-rb041:trace
  (zone conform / members id poly indexed loops area outer)
  (setq members (cadr zone) id 0 area 0.0 outer 0)
  (foreach poly members (setq id (1+ id) indexed (cons (list id poly (r20-rb041:rbtk:bounds poly)) indexed)))
  (if conform (setq indexed (r20-rb041:rbt:conform indexed)))
  (setq
    loops
    (r20-rb041:rbtk:boundary
      (mapcar (quote car) indexed)
      (r20-rb041:rbtk:map (mapcar (quote (lambda (item) (cons (car item) (cadr item)))) indexed))
      0.001))
  (foreach
    poly
    loops
    (setq area (+ area (r20-rb041:rbtk:area poly)))
    (if (> (r20-rb041:rbtk:area poly) 0.0) (setq outer (1+ outer))))
  (if (and (= outer 1) (<= (abs (- area (nth 3 zone))) (max 1.0 (* 1e-07 (nth 3 zone))))) loops))

(defun
  r20-rb041:try-split
  (zone tol / result cleaned *r20-rb041-rbtk-last-error*)
  (setq
    result
    (vl-catch-all-apply
      (quote (lambda () (r20-rb041:trace (cons (car zone) (cons (r20-rb041:split-edges (cadr zone)) (cddr zone))) nil)))
      nil))
  (if
    (and (not (vl-catch-all-error-p result)) result)
    (progn
      (setq
        cleaned
        (if tol (mapcar (quote (lambda (poly) (r20-rb041:remove-retraces poly (* 1.5 tol)))) result) result))
      (if
        (and
          (vl-every
            (quote (lambda (pair) (> (* (r20-rb041:rbtk:area (car pair)) (r20-rb041:rbtk:area (cadr pair))) 0.0)))
            (mapcar (quote list) result cleaned))
          (<=
            (abs (- (apply (quote +) (mapcar (quote r20-rb041:rbtk:area) cleaned)) (nth 3 zone)))
            (max 1.0 (* 1e-07 (nth 3 zone))))
          (r20-rb041:no-folds cleaned))
        cleaned))))

(defun
  r20-rb041:unpack
  (/ item values)
  (setq item (car *r20-rb041-record-tail*) *r20-rb041-record-tail* (cdr *r20-rb041-record-tail*))
  (cond
    ((equal item (quote (90 . -1)))
      (while
        (and *r20-rb041-record-tail* (not (equal (car *r20-rb041-record-tail*) (quote (90 . -2)))))
        (setq values (cons (r20-rb041:unpack) values)))
      (if (null *r20-rb041-record-tail*) (exit))
      (setq *r20-rb041-record-tail* (cdr *r20-rb041-record-tail*))
      (reverse values))
    ((member (car item) (quote (1 40 91))) (cdr item))
    (t (exit))))

(defun
  r20-rb041:visit
  (id lo hi node / mid)
  (if
    (= lo hi)
    t
    (progn
      (setq mid (+ lo (fix (/ (- hi lo) 2))))
      (if
        (<= id mid)
        (cons (r20-rb041:visit id lo mid (car node)) (cdr node))
        (cons (car node) (r20-rb041:visit id (1+ mid) hi (cdr node)))))))

(defun
  r20-rb041:visited
  (id lo hi node / mid)
  (if
    node
    (if
      (= lo hi)
      t
      (progn
        (setq mid (+ lo (fix (/ (- hi lo) 2))))
        (if (<= id mid) (r20-rb041:visited id lo mid (car node)) (r20-rb041:visited id (1+ mid) hi (cdr node)))))))

(defun
  r20-rb041:zone-outline
  (zone / result tol phase offset snapped)
  (if
    (= (length (cadr zone)) 1)
    (cadr zone)
    (progn
      (setq result (r20-rb041:try-split zone nil))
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
              (setq snapped (r20-rb041:snapped-zone zone tol offset)))
            (if
              (setq result (r20-rb041:try-split snapped tol))
              (setq
                result
                (mapcar
                  (quote (lambda (poly) (mapcar (quote (lambda (pt) (mapcar (quote +) pt offset))) poly)))
                  result))))))
      (if
        (null result)
        (progn
          (setq result (r20-rb041:outline zone))
          (if (and result (not (r20-rb041:no-folds result))) (setq result nil))))
      result)))

(defun
  r20-rb041:area
  (poly / origin)
  (if
    poly
    (progn
      (setq origin (car poly))
      (abs (r20-rb041:rbtk:area (mapcar (quote (lambda (pt) (mapcar (quote -) pt origin))) poly))))
    0.0))

(defun r20-rb041:box-area (box) (* (r20-rb041:span box 0) (r20-rb041:span box 1)))

(defun
  r20-rb041:leaf
  (pieces / poly bounds area)
  (setq area 0.0)
  (foreach
    poly
    pieces
    (setq bounds (r20-rb041:rbtk:box-union bounds (r20-rb041:rbtk:bounds poly)) area (+ area (r20-rb041:area poly))))
  (if (> area 0.01) (list bounds pieces area)))

(defun
  r20-rb041:split
  (leaf axis cut / a b poly bounds first second p)
  (if (= axis 0) (setq a (list cut 0.0) b (list cut 1.0)) (setq a (list 1.0 cut) b (list 0.0 cut)))
  (foreach
    poly
    (cadr leaf)
    (setq bounds (r20-rb041:rbtk:bounds poly))
    (cond
      ((<= (nth (+ axis 2) bounds) cut) (setq first (cons poly first)))
      ((>= (nth axis bounds) cut) (setq second (cons poly second)))
      (t
        (if (setq p (r20-rb041:rbt:half poly a b 1.0)) (setq first (cons p first)))
        (if (setq p (r20-rb041:rbt:half poly a b -1.0)) (setq second (cons p second))))))
  (if (and (setq first (r20-rb041:leaf first)) (setq second (r20-rb041:leaf second))) (list first second)))

(defun
  r20-rb041:hole-area
  (box holes / hole area rectangle)
  (setq area 0.0)
  (foreach
    hole
    holes
    (if
      (r20-rb041:rbt:bounds-overlap box (car hole))
      (progn
        (if (null rectangle) (setq rectangle (r20-rb041:corners box)))
        (setq area (+ area (r20-rb041:area (r20-rb041:rbt:intersection (cadr hole) rectangle)))))))
  area)

(defun
  r20-rb041:complete-split
  (leaf pair)
  (<= (abs (- (+ (nth 2 (car pair)) (nth 2 (cadr pair))) (nth 2 leaf))) (max 1.0 (* 1e-07 (nth 2 leaf)))))

(defun
  r20-rb041:cuts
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
  r20-rb041:best-cut
  (leaf axis points holes / box old-area old-hole cut pair x y saving hole-a hole-b score best best-score)
  (setq box (car leaf) old-area (r20-rb041:box-area box) old-hole (r20-rb041:hole-area box holes))
  (foreach
    cut
    (r20-rb041:cuts box axis points holes)
    (if
      (setq pair (r20-rb041:split leaf axis cut))
      (progn
        (setq
          x
          (car pair)
          y
          (cadr pair)
          saving
          (- old-area (r20-rb041:box-area (car x)) (r20-rb041:box-area (car y)))
          hole-a
          (r20-rb041:hole-area (car x) holes)
          hole-b
          (r20-rb041:hole-area (car y) holes))
        (if
          (and
            (r20-rb041:complete-split leaf pair)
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
  r20-rb041:descend
  (candidate points holes depth relaxed / a b)
  (if
    (and
      candidate
      (setq a (r20-rb041:search (car candidate) points holes (1- depth) relaxed))
      (setq b (r20-rb041:search (cadr candidate) points holes (1- depth) relaxed)))
    (append a b)))

(defun
  r20-rb041:shallow-strip
  (leaf / box axis thickness core core-area covered polygon)
  (setq box (car leaf) axis (if (> (r20-rb041:span box 0) (r20-rb041:span box 1)) 1 0) thickness (r20-rb041:span box axis))
  (setq
    core
    (if
      (= axis 0)
      (list (+ (car box) (* 0.2 thickness)) (cadr box) (- (nth 2 box) (* 0.2 thickness)) (nth 3 box))
      (list (car box) (+ (cadr box) (* 0.2 thickness)) (nth 2 box) (- (nth 3 box) (* 0.2 thickness))))
    core-area
    (r20-rb041:box-area core)
    core
    (r20-rb041:corners core)
    covered
    0.0)
  (foreach polygon (cadr leaf) (setq covered (+ covered (r20-rb041:area (r20-rb041:rbt:intersection polygon core)))))
  (>= covered (- core-area (max 1.0 (* 1e-07 core-area)))))

(defun
  r20-rb041:search
  (leaf points holes depth relaxed / box hole extra result)
  (setq box (car leaf) hole (r20-rb041:hole-area box holes) extra (- (r20-rb041:box-area box) (nth 2 leaf)))
  (cond
    ((and
        (<= hole 1.0)
        (or
          (<= extra (max 1.0 (* 0.15 (nth 2 leaf))))
          (and (<= extra (* 0.25 (nth 2 leaf))) (r20-rb041:shallow-strip leaf))))
      (list leaf))
    (t
      (if
        (> depth 0)
        (if
          (null (setq result (r20-rb041:descend (r20-rb041:best-cut leaf 1 points holes) points holes depth relaxed)))
          (setq result (r20-rb041:descend (r20-rb041:best-cut leaf 0 points holes) points holes depth relaxed))))
      (cond (result result) ((and relaxed (<= hole 1.0)) (list (append leaf (quote (t)))))))))

(defun
  r20-rb041:decompose
  (leaf points holes depth / result)
  (if (setq result (r20-rb041:search leaf points holes depth nil)) result (r20-rb041:search leaf points holes depth t)))

(defun
  r20-rb041:hole-split
  (leaf holes / box hole axis cut parts left right safe best best-safe)
  (setq box (car leaf))
  (foreach
    hole
    holes
    (if
      (> (r20-rb041:hole-area box (list hole)) 1.0)
      (foreach
        axis
        (quote (1 0))
        (foreach
          cut
          (list (nth axis (car hole)) (nth (+ axis 2) (car hole)))
          (if
            (and
              (< (+ (nth axis box) 0.01) cut (- (nth (+ axis 2) box) 0.01))
              (setq parts (r20-rb041:split leaf axis cut))
              (r20-rb041:complete-split leaf parts))
            (progn
              (setq
                left
                (car parts)
                right
                (cadr parts)
                safe
                (+
                  (if (<= (r20-rb041:hole-area (car left) holes) 1.0) (nth 2 left) 0.0)
                  (if (<= (r20-rb041:hole-area (car right) holes) 1.0) (nth 2 right) 0.0)))
              (if (or (null best) (> safe best-safe)) (setq best parts best-safe safe))))))))
  best)

(defun
  r20-rb041:around-holes
  (leaf points holes depth / pair)
  (cond
    ((<= (r20-rb041:hole-area (car leaf) holes) 1.0) (r20-rb041:decompose leaf points nil 3))
    ((and (> depth 0) (setq pair (r20-rb041:hole-split leaf holes)))
      (append
        (r20-rb041:around-holes (car pair) points holes (1- depth))
        (r20-rb041:around-holes (cadr pair) points holes (1- depth))))))

(defun
  r20-rb041:larger-first
  (a b / sa sb aa ab)
  (setq
    sa
    (cadr (cadr a))
    sb
    (cadr (cadr b))
    aa
    (apply (quote r20-rb041:rbtk:bar-area) sa)
    ab
    (apply (quote r20-rb041:rbtk:bar-area) sb))
  (if (= aa ab) (< (car (caadr a)) (car (caadr b))) (> aa ab)))

(defun
  r20-rb041:window-in-family
  (box family)
  (r20-rb041:rbtk:local-points
    (mapcar (quote (lambda (pt) (trans pt 1 0))) (r20-rb041:corners box))
    (car family)
    (cadr family)))

(defun
  r20-rb041:read-caps
  (box / world ss i data layer custom polygon caps)
  (setq
    world
    (r20-rb041:rbtk:bounds (mapcar (quote (lambda (pt) (trans pt 1 0))) (r20-rb041:corners box)))
    custom
    (r20-rb041:rb2:g (quote ct-layers) *r20-rbcell-settings*)
    ss
    (r20-rbwf:ssget "_X" (quote ((0 . "LWPOLYLINE") (410 . "Model"))))
    i
    0)
  (repeat
    (if ss (sslength ss) 0)
    (setq data (r20-rbwf:entget (ssname ss i) nil) i (1+ i) layer (cdr (assoc 8 data)))
    (if
      (and
        (r20-rbwf:cap-layer layer (r20-rb041:rb42:cap-name layer) custom)
        (setq polygon (r20-rb041:rbtk:vertices data))
        (r20-rb041:rbt:bounds-overlap world (r20-rb041:rbtk:bounds polygon)))
      (setq caps (cons polygon caps))))
  caps)

(defun
  r20-rb041:polygon-index
  (polygons / id polygon entries)
  (setq id 0)
  (foreach polygon polygons (setq id (1+ id) entries (cons (list id polygon (r20-rb041:rbtk:bounds polygon)) entries)))
  (r20-rb041:rbtk:index entries))

(defun
  r20-rb041:local-caps
  (zone family index / world local poly entry caps)
  (setq world (r20-rb041:rbtk:bounds (r20-rb041:world (r20-rb041:corners (nth 2 zone)) family)))
  (foreach
    entry
    (r20-rb041:rb2:query world index)
    (setq poly (r20-rb041:rbtk:local-points (cadr entry) (car family) (cadr family)) local (r20-rb041:rbtk:bounds poly))
    (if (r20-rb041:rbt:bounds-overlap (nth 2 zone) local) (setq caps (cons (list local poly) caps))))
  caps)

(defun
  r20-rb041:local-patch
  (leaf loops holes / box minimum poly tail a b skew)
  (setq box (car leaf) minimum (min (r20-rb041:span box 0) (r20-rb041:span box 1)))
  (if
    (and
      (<= (length (cadr leaf)) 6)
      (<= (r20-rb041:box-area box) (* 2.5 (nth 2 leaf)))
      (<= (r20-rb041:hole-area box holes) 1.0))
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
  r20-rb041:contains-box
  (outer inner)
  (and
    (<= (car outer) (+ (car inner) 0.001))
    (<= (cadr outer) (+ (cadr inner) 0.001))
    (>= (nth 2 outer) (- (nth 2 inner) 0.001))
    (>= (nth 3 outer) (- (nth 3 inner) 0.001))))

(defun
  r20-rb041:uncovered
  (source candidates / covers polygon box pieces piece remainder)
  (setq covers (mapcar (quote (lambda (part) (list (car part) (r20-rb041:corners (car part))))) candidates))
  (foreach
    polygon
    source
    (setq box (r20-rb041:rbtk:bounds polygon))
    (if
      (not (vl-some (quote (lambda (cover) (r20-rb041:contains-box (car cover) box))) covers))
      (progn
        (setq pieces (r20-rb041:outside-caps (list polygon) covers))
        (foreach piece pieces (if (> (r20-rb041:area piece) 0.01) (setq remainder (cons piece remainder)))))))
  (reverse remainder))

(defun
  r20-rb041:cover-remainder
  (source candidates holes / polygon leaf id record group pieces group-leaf covers part out)
  (setq id 0)
  (foreach
    polygon
    (r20-rb041:uncovered source candidates)
    (if
      (setq leaf (r20-rb041:leaf (list polygon)))
      (progn
        (setq
          id
          (1+ id)
          record
          (cons (list (list id (cadr leaf) (car leaf) (nth 2 leaf)) (quote (0 0.0)) nil) record)))))
  (foreach
    group
    (r20-rb041:groups record)
    (setq
      pieces
      (mapcar (quote (lambda (entry) (caadr (car entry)))) group)
      group-leaf
      (r20-rb041:leaf pieces)
      covers
      (if
        (<= (r20-rb041:box-area (car group-leaf)) (* 2.5 (nth 2 group-leaf)))
        (list group-leaf)
        (r20-rb041:decompose group-leaf (apply (quote append) pieces) nil 2)))
    (foreach
      part
      covers
      (setq out (cons (list (car part) (cadr part) (nth 2 part) t (> (r20-rb041:hole-area (car part) holes) 1.0)) out))))
  (setq covers (append candidates (reverse out)))
  (foreach
    polygon
    (r20-rb041:uncovered source covers)
    (if
      (setq leaf (r20-rb041:leaf (list polygon)))
      (setq covers (cons (append leaf (list t (> (r20-rb041:hole-area (car leaf) holes) 1.0))) covers))))
  covers)

(defun
  r20-rb041:tilted-leaf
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
  (setq area (nth 2 leaf) base (r20-rb041:box-area (car leaf)))
  (if
    (and (car loops) (null (cdr loops)) (<= (length (cadr leaf)) 6) (>= base (* 1.65 area)))
    (progn
      (setq
        shape
        (apply (quote append) (cadr leaf))
        world
        (r20-rb041:world shape family)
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
          (rem (r20-rb041:rbtk:axis-angle (angle (car tail) (cadr tail))) (/ pi 2.0)))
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
              (r20-rb041:rbtk:bounds (r20-rb041:rbtk:local-points world (car trial) (cadr trial)))
              score
              (r20-rb041:box-area bounds))
            (if
              (and
                (<= score (min (* 1.5 area) (* 0.7 base)))
                (or (null best-area) (< score best-area))
                (r20-rb041:clear-extension bounds trial window protected))
              (setq best (list bounds nil area (> score (* 1.15 area)) nil trial) best-area score)))))))
  best)

(defun
  r20-rb041:notch-split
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
        (r20-rb041:box-area (car candidate))
        limit
        (* 0.95 original)
        tail
        (cons (last loop) (append loop (list (car loop)))))
      (while
        (cddr tail)
        (setq vertex (cadr tail))
        (if
          (< (r20-rb041:rbtk:cross (car tail) vertex (caddr tail)) -0.01)
          (foreach
            axis
            (quote (1 0))
            (setq cut (nth axis vertex))
            (if
              (and
                (not (member (list axis cut) tried))
                (setq pair (r20-rb041:split leaf axis cut))
                (r20-rb041:complete-split leaf pair)
                (<= (r20-rb041:hole-area (caar pair) holes) 1.0)
                (<= (r20-rb041:hole-area (caadr pair) holes) 1.0)
                (< (setq area (+ (r20-rb041:box-area (caar pair)) (r20-rb041:box-area (caadr pair)))) limit))
              (if
                (= axis 1)
                (if (or (null parallel-area) (< area parallel-area)) (setq parallel pair parallel-area area))
                (if (or (null across-area) (< area across-area)) (setq across pair across-area area))))
            (setq tried (cons (list axis cut) tried))))
        (setq tail (cdr tail)))))
  (setq best (if (and parallel (or (null across) (<= parallel-area (* 1.01 across-area)))) parallel across))
  (mapcar
    (quote (lambda (part) (append part (list (> (r20-rb041:box-area (car part)) (* 1.15 (nth 2 part))) nil nil t))))
    best))

(defun
  r20-rb041:world
  (poly family)
  (mapcar (quote (lambda (point) (r20-rb041:rbtk:world-point point (car family) (cadr family)))) poly))

(defun
  r20-rb041:alignable
  (box peer / width shared-length side)
  (setq
    width
    (min (r20-rb041:span box 1) (r20-rb041:span peer 1))
    shared-length
    (min (r20-rb041:span box 0) (r20-rb041:span peer 0))
    side
    (min (abs (- (cadr box) (nth 3 peer))) (abs (- (nth 3 box) (cadr peer)))))
  (and (<= side (max 2.0 (min 50.0 (* 0.05 width)))) (>= (r20-rb041:overlap box peer 0) (* 0.7 shared-length))))

(defun
  r20-rb041:clear-extension
  (box family window protected / world bounds)
  (setq world (r20-rb041:world (r20-rb041:corners box) family) bounds (r20-rb041:rbtk:bounds world))
  (and
    (vl-every (quote (lambda (point) (r20-rb041:inside-window (list nil nil point) window))) world)
    (not
      (vl-some
        (quote (lambda (hit) (> (r20-rb041:area (r20-rb041:rbt:intersection (cadr hit) world)) 1.0)))
        (r20-rb041:rb2:query bounds protected)))))

(defun
  r20-rb041:align-box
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
    (r20-rb041:world (r20-rb041:corners box) family)
    bound
    (r20-rb041:rbtk:bounds world)
    max-extension
    (min 500.0 (* 0.25 (r20-rb041:span box 0))))
  (foreach
    entry
    (r20-rb041:rb2:query (mapcar (quote +) bound (quote (-50.0 -50.0 50.0 50.0))) index)
    (if
      (and
        (equal spec (nth 3 entry))
        (= (r20-rb041:rbtk:angle-key (cadr family)) (nth 4 entry))
        (setq peer (r20-rb041:rbtk:bounds (r20-rb041:rbtk:local-points (cadr entry) (car family) (cadr family))))
        (r20-rb041:alignable box peer))
      (foreach
        end
        (quote (0 2))
        (setq
          opposite
          (- 2 end)
          distance-along
          (* (if (= end 0) -1.0 1.0) (- (nth end peer) (nth end box)))
          close-end
          (max 30.0 (min 75.0 (* 0.08 (min (r20-rb041:span box 0) (r20-rb041:span peer 0))))))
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
              (r20-rb041:clear-extension proposal family window protected)
              (setq best proposal best-distance distance-along)))))))
  best)

(defun
  r20-rb041:align
  (rows window caps / row family record leaf poly world entries id protected index updated new-box out count)
  (setq id 0 count 0)
  (foreach
    row
    rows
    (setq family (car row) record (cadr row))
    (foreach
      poly
      (nth 2 record)
      (if (< (r20-rb041:rbtk:area poly) 0.0) (setq caps (cons (r20-rb041:world poly family) caps))))
    (foreach
      leaf
      (caddr row)
      (if
        (null (nth 5 leaf))
        (setq
          world
          (r20-rb041:world (r20-rb041:corners (car leaf)) family)
          id
          (1+ id)
          entries
          (cons
            (list id world (r20-rb041:rbtk:bounds world) (cadr record) (r20-rb041:rbtk:angle-key (cadr family)))
            entries)))))
  (setq index (r20-rb041:rbtk:index entries) protected (r20-rb041:polygon-index caps))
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
          (setq new-box (r20-rb041:align-box (car leaf) family (cadr record) window index protected)))
        (setq leaf (cons new-box (cdr leaf)) count (1+ count)))
      (setq updated (cons leaf updated)))
    (setq out (cons (append (list family record (reverse updated)) (cdddr row)) out)))
  (list (reverse out) count))

(defun
  r20-rb041:candidate-adjacency
  (records / index record zone a b links along across)
  (setq index (r20-rb041:rbtk:index (mapcar (quote (lambda (r) (list (caar r) (cadr r) (nth 2 (car r))))) records)))
  (foreach
    record
    records
    (setq zone (car record) a (nth 2 zone))
    (foreach
      b
      (r20-rb041:rb2:query (mapcar (quote +) a (quote (-1.01 -1.01 1.01 1.01))) index)
      (if
        (and (> (car b) (car zone)) (equal (cadr b) (cadr record)))
        (progn
          (setq along (r20-rb041:overlap a (nth 2 b) 0) across (r20-rb041:overlap a (nth 2 b) 1))
          (if
            (or (and (> along 1.0) (>= across -1.0)) (and (> across 1.0) (>= along -1.0)))
            (setq links (cons (list (car zone) (car b)) (cons (list (car b) (car zone)) links))))))))
  (r20-rb041:rbtk:relations links))

(defun
  r20-rb041:union-area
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
      (vl-sort bands (quote r20-rb041:rbtk:less))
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
  r20-rb041:compact-box
  (group angle window protected / record bounds boxes occupied family world box)
  (if
    (and (cdr group) (<= (length group) 48))
    (progn
      (foreach
        record
        group
        (setq box (nth 2 (car record)) boxes (cons box boxes) bounds (r20-rb041:rbtk:box-union bounds box)))
      (setq occupied (r20-rb041:union-area boxes))
      (if
        (and (> occupied 0.01) (<= (r20-rb041:box-area bounds) (* 1.28 occupied)))
        (progn
          (setq
            family
            (nth 3 (car group))
            world
            (r20-rb041:world (r20-rb041:corners bounds) (list (quote (0.0 0.0)) angle))
            box
            (r20-rb041:rbtk:bounds (r20-rb041:rbtk:local-points world (car family) (cadr family))))
          (if
            (r20-rb041:clear-extension box family window protected)
            (list box nil occupied (> (r20-rb041:box-area bounds) (* 1.15 occupied)))))))))

(defun
  r20-rb041:coalesce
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
    (setq family (car row) record (cadr row) key (r20-rb041:rbtk:angle-key (cadr family)))
    (foreach
      poly
      (nth 2 record)
      (if (< (r20-rb041:rbtk:area poly) 0.0) (setq caps (cons (r20-rb041:world poly family) caps))))
    (foreach
      leaf
      (caddr row)
      (setq id (1+ id))
      (if
        (and (null (nth 4 leaf)) (null (nth 5 leaf)) (null (nth 6 leaf)))
        (setq
          world
          (r20-rb041:world (r20-rb041:corners (car leaf)) family)
          pairs
          (cons (list key (list id world (cadr record) family)) pairs)))))
  (setq
    index
    (r20-rb041:rbtk:relations pairs)
    keys
    (r20-rb041:rbtk:sorted (mapcar (quote car) pairs))
    caps
    (r20-rb041:polygon-index caps))
  (foreach
    key
    keys
    (setq members nil frame (cadr (nth 3 (car (r20-rb041:rbtk:get key index)))))
    (foreach
      entry
      (r20-rb041:rbtk:get key index)
      (setq
        bounds
        (r20-rb041:rbtk:bounds (r20-rb041:rbtk:local-points (cadr entry) (quote (0.0 0.0)) frame))
        members
        (cons (list (list (car entry) nil bounds) (nth 2 entry) nil (nth 3 entry)) members)))
    (foreach
      group
      (r20-rb041:candidate-groups members)
      (if
        (setq bounds (r20-rb041:compact-box group frame window caps))
        (progn
          (setq joined (+ joined (1- (length group))) changes (cons (cons (caaar group) bounds) changes))
          (foreach entry (cdr group) (setq changes (cons (cons (caar entry) (quote skip)) changes)))))))
  (list (r20-rb041:rbtk:map changes) joined))

(defun
  r20-rb041:axis-data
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
  r20-rb041:review-cells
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
    (r20-rbwf:ssget "_X" (quote ((0 . "LWPOLYLINE") (8 . "RBCELL-CHECK") (410 . "Model") (-3 ("RBCELL")))))
    i
    0)
  (repeat
    (if ss (sslength ss) 0)
    (setq data (r20-rbwf:entget (ssname ss i) (quote ("RBCELL"))) i (1+ i))
    (if
      (and
        (setq values (r20-rb041:record data))
        (member (car values) (quote (over-limit conflict)))
        (equal (nth 2 values) (r20-rb041:rb2:g (quote spacing) settings) 1e-08)
        (equal (strcase (nth 4 values)) (strcase (r20-rb041:rb2:g (quote text-layer) settings)))
        (r20-rb041:rbtk:xy data)
        (= 1 (logand 1 (cdr (assoc 70 data))))
        (not (vl-some (quote (lambda (p) (and (= (car p) 42) (/= (cdr p) 0.0)))) data))
        (setq poly (mapcar (quote cdr) (vl-remove-if-not (quote (lambda (p) (= (car p) 10))) data)))
        (>= (length poly) 3)
        (vl-every (quote (lambda (p) (r20-rb041:inside-window (list nil nil p) window))) poly))
      (setq
        key
        (list (r20-rb041:rbtk:sorted poly) (if (eq (car values) (quote over-limit)) 0 1))
        entries
        (cons (list key poly values) entries))))
  (foreach
    item
    (vl-sort entries (quote (lambda (a b) (r20-rb041:rbtk:less (car a) (car b)))))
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
          (r20-rb041:rbtk:local-points poly (car family) (cadr family))
          bounds
          (r20-rb041:rbtk:bounds local)
          name
          (if (eq status (quote over-limit)) (strcat "LIMIT " (rtos (nth 1 values) 2 2)) "DIR?")
          geometry
          (cons (r20-rb041:frame poly layer) geometry))
        (if (eq status (quote over-limit)) (setq limits (1+ limits)) (setq conflicts (1+ conflicts)))
        (if
          (setq mark (r20-rb041:label (list 0 (list local) bounds) family name layer obstacles))
          (setq geometry (cons mark geometry))))))
  (list (reverse geometry) limits conflicts))

(defun
  r20-rbwf041:entry
  (/
    *error*
    *r20-rb041-rbtk-last-error*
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
    (message) (setq *r20-rbwf-last-error* message)
    (princ (strcat "\n矩形候选停止：" (if *r20-rb041-rbtk-last-error* *r20-rb041-rbtk-last-error* message)))
    (princ))
  (r20-rb041:rbt:need (> (getvar "CVPORT") 1) "请在模型空间使用。")
  (setq handoff (r20-rb041:handoff-read))
  (if (null handoff) (setq handoff (r20-rb041:handoff-memory *r20-rbmerge-handoff*)))
  (r20-rb041:rbt:need handoff "请加载新版03并运行RBMERGE，看到可以运行RBRECT的提示。")
  (setq a (r20-rbwf:getpoint "\n框选要整理的第3步分区，第一个角点："))
  (r20-rb041:rbt:need a "已取消。")
  (setq b (r20-rbwf:getcorner a "\n对角点（完整框住分区）："))
  (r20-rb041:rbt:need b "已取消。")
  (setq box (r20-rb041:rbtk:bounds (list a b)))
  (r20-rb041:rbt:need (and (> (r20-rb041:span box 0) 0.0) (> (r20-rb041:span box 1) 0.0)) "请框出有面积的范围。")
  (setq caps (r20-rb041:read-caps box) selected (r20-rb041:plan handoff box caps) rows (car selected))
  (if caps (princ (strcat "\n04.1读取承台 " (itoa (length caps)) " 个。")))
  (princ (strcat "\n03最近一次结果 " (itoa (nth 2 (car handoff))) " 块，框内完整选中 " (itoa (length rows)) " 块。"))
  (if (> (cadr selected) 0) (princ (strcat "\n有 " (itoa (cadr selected)) " 块被选框切到，请框住这些块的完整轮廓。")))
  (setq
    obstacles
    (car (r20-rb041:source-check (list (quote (saved . t)) (cons (quote settings) (cadr handoff))) box))
    pending
    (r20-rb041:review-cells box (cadr handoff) obstacles))
  (r20-rb041:rbt:need (or rows (car pending)) "框内没有完整的第3步分区或逐格待核范围。")
  (setq
    aligned
    (r20-rb041:align rows box caps)
    coalesced
    (r20-rb041:coalesce (car aligned) box caps)
    result
    (r20-rb041:geometry (car aligned) obstacles (car coalesced)))
  (setq
    geometry
    (append (car result) (car pending))
    tilted
    (length (vl-remove-if-not (quote (lambda (item) (assoc -3 item))) (car result))))
  (if geometry (r20-rb041:draw geometry))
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
  r20-rb05:adjacency
  (records / id record zone piece atoms index a b links)
  (setq id 0)
  (foreach
    record
    records
    (setq zone (car record))
    (foreach
      piece
      (cadr zone)
      (setq id (1+ id) atoms (cons (list id piece (r20-rb05:rbtk:bounds piece) (car zone) (cadr record)) atoms))))
  (setq index (r20-rb05:rbtk:index atoms))
  (foreach
    a
    atoms
    (foreach
      b
      (r20-rb05:rb2:query (r20-rb05:near (nth 2 a)) index)
      (if
        (and
          (> (car b) (car a))
          (/= (nth 3 a) (nth 3 b))
          (equal (nth 4 a) (nth 4 b))
          (r20-rb05:edge-touch (cadr a) (cadr b)))
        (setq links (cons (list (nth 3 a) (nth 3 b)) (cons (list (nth 3 b) (nth 3 a)) links))))))
  (r20-rb05:rbtk:relations links))

(defun
  r20-rb05:align
  (rows window caps / row family record leaf poly world entries id protected index updated new-box out count)
  (setq id 0 count 0)
  (foreach
    row
    rows
    (setq family (car row) record (cadr row))
    (foreach
      poly
      (nth 2 record)
      (if (< (r20-rb05:rbtk:area poly) 0.0) (setq caps (cons (r20-rb05:world poly family) caps))))
    (foreach
      leaf
      (caddr row)
      (if
        (null (nth 5 leaf))
        (setq
          world
          (r20-rb05:world (r20-rb05:corners (car leaf)) family)
          id
          (1+ id)
          entries
          (cons (list id world (r20-rb05:rbtk:bounds world) (cadr record) (r20-rb05:rbtk:angle-key (cadr family))) entries)))))
  (setq index (r20-rb05:rbtk:index entries) protected (r20-rb05:polygon-index caps))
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
          (setq new-box (r20-rb05:align-box (car leaf) family (cadr record) window index protected)))
        (setq leaf (cons new-box (cdr leaf)) count (1+ count)))
      (setq updated (cons leaf updated)))
    (setq out (cons (append (list family record (reverse updated)) (cdddr row)) out)))
  (list (reverse out) count))

(defun
  r20-rb05:align-box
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
    (r20-rb05:world (r20-rb05:corners box) family)
    bound
    (r20-rb05:rbtk:bounds world)
    max-extension
    (min 500.0 (* 0.25 (r20-rb05:span box 0))))
  (foreach
    entry
    (r20-rb05:rb2:query (mapcar (quote +) bound (quote (-50.0 -50.0 50.0 50.0))) index)
    (if
      (and
        (equal spec (nth 3 entry))
        (= (r20-rb05:rbtk:angle-key (cadr family)) (nth 4 entry))
        (setq peer (r20-rb05:rbtk:bounds (r20-rb05:rbtk:local-points (cadr entry) (car family) (cadr family))))
        (r20-rb05:alignable box peer))
      (foreach
        end
        (quote (0 2))
        (setq
          opposite
          (- 2 end)
          distance-along
          (* (if (= end 0) -1.0 1.0) (- (nth end peer) (nth end box)))
          close-end
          (max 30.0 (min 75.0 (* 0.08 (min (r20-rb05:span box 0) (r20-rb05:span peer 0))))))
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
              (r20-rb05:clear-extension proposal family window protected)
              (setq best proposal best-distance distance-along)))))))
  best)

(defun
  r20-rb05:alignable
  (box peer / width shared-length side)
  (setq
    width
    (min (r20-rb05:span box 1) (r20-rb05:span peer 1))
    shared-length
    (min (r20-rb05:span box 0) (r20-rb05:span peer 0))
    side
    (min (abs (- (cadr box) (nth 3 peer))) (abs (- (nth 3 box) (cadr peer)))))
  (and (<= side (max 2.0 (min 50.0 (* 0.05 width)))) (>= (r20-rb05:overlap box peer 0) (* 0.7 shared-length))))

(defun
  r20-rb05:area
  (poly / origin)
  (if
    poly
    (progn
      (setq origin (car poly))
      (abs (r20-rb05:rbtk:area (mapcar (quote (lambda (pt) (mapcar (quote -) pt origin))) poly))))
    0.0))

(defun
  r20-rb05:around-holes
  (leaf points holes depth / pair)
  (cond
    ((<= (r20-rb05:hole-area (car leaf) holes) 1.0) (r20-rb05:decompose leaf points nil 3))
    ((and (> depth 0) (setq pair (r20-rb05:hole-split leaf holes)))
      (append
        (r20-rb05:around-holes (car pair) points holes (1- depth))
        (r20-rb05:around-holes (cadr pair) points holes (1- depth))))))

(defun
  r20-rb05:best-cut
  (leaf axis points holes / box old-area old-hole cut pair x y saving hole-a hole-b score best best-score)
  (setq box (car leaf) old-area (r20-rb05:box-area box) old-hole (r20-rb05:hole-area box holes))
  (foreach
    cut
    (r20-rb05:cuts box axis points holes)
    (if
      (setq pair (r20-rb05:split leaf axis cut))
      (progn
        (setq
          x
          (car pair)
          y
          (cadr pair)
          saving
          (- old-area (r20-rb05:box-area (car x)) (r20-rb05:box-area (car y)))
          hole-a
          (r20-rb05:hole-area (car x) holes)
          hole-b
          (r20-rb05:hole-area (car y) holes))
        (if
          (and
            (r20-rb05:complete-split leaf pair)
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

(defun r20-rb05:box-area (box) (* (r20-rb05:span box 0) (r20-rb05:span box 1)))

(defun
  r20-rb05:candidate-adjacency
  (records / index record zone a b links along across)
  (setq index (r20-rb05:rbtk:index (mapcar (quote (lambda (r) (list (caar r) (cadr r) (nth 2 (car r))))) records)))
  (foreach
    record
    records
    (setq zone (car record) a (nth 2 zone))
    (foreach
      b
      (r20-rb05:rb2:query (mapcar (quote +) a (quote (-1.01 -1.01 1.01 1.01))) index)
      (if
        (and (> (car b) (car zone)) (equal (cadr b) (cadr record)))
        (progn
          (setq along (r20-rb05:overlap a (nth 2 b) 0) across (r20-rb05:overlap a (nth 2 b) 1))
          (if
            (or (and (> along 1.0) (>= across -1.0)) (and (> across 1.0) (>= along -1.0)))
            (setq links (cons (list (car zone) (car b)) (cons (list (car b) (car zone)) links))))))))
  (r20-rb05:rbtk:relations links))

(defun
  r20-rb05:candidate-groups
  (records / index neighbors limit used seed id front member-id group peer result)
  (if
    records
    (progn
      (setq
        index
        (r20-rb05:rbtk:map (mapcar (quote (lambda (record) (cons (caar record) record))) records))
        neighbors
        (r20-rb05:candidate-adjacency records)
        limit
        (apply (quote max) (mapcar (quote caar) records)))
      (foreach
        seed
        records
        (setq id (caar seed))
        (if
          (not (r20-rb05:visited id 1 limit used))
          (progn
            (setq front (list id) used (r20-rb05:visit id 1 limit used) group nil)
            (while
              front
              (setq member-id (car front) front (cdr front) group (cons (r20-rb05:rbtk:get member-id index) group))
              (foreach
                peer
                (r20-rb05:rbtk:get member-id neighbors)
                (if
                  (not (r20-rb05:visited peer 1 limit used))
                  (setq used (r20-rb05:visit peer 1 limit used) front (cons peer front)))))
            (setq result (cons (reverse group) result)))))
      (reverse result))))

(defun
  r20-rb05:clear-extension
  (box family window protected / world bounds)
  (setq world (r20-rb05:world (r20-rb05:corners box) family) bounds (r20-rb05:rbtk:bounds world))
  (and
    (vl-every (quote (lambda (point) (r20-rb05:inside-window (list nil nil point) window))) world)
    (not
      (vl-some
        (quote (lambda (hit) (> (r20-rb05:area (r20-rb05:rbt:intersection (cadr hit) world)) 1.0)))
        (r20-rb05:rb2:query bounds protected)))))

(defun
  r20-rb05:coalesce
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
    (setq family (car row) record (cadr row) key (r20-rb05:rbtk:angle-key (cadr family)))
    (foreach
      poly
      (nth 2 record)
      (if (< (r20-rb05:rbtk:area poly) 0.0) (setq caps (cons (r20-rb05:world poly family) caps))))
    (foreach
      leaf
      (caddr row)
      (setq id (1+ id))
      (if
        (and (null (nth 4 leaf)) (null (nth 5 leaf)) (null (nth 6 leaf)))
        (setq
          world
          (r20-rb05:world (r20-rb05:corners (car leaf)) family)
          pairs
          (cons (list key (list id world (cadr record) family)) pairs)))))
  (setq
    index
    (r20-rb05:rbtk:relations pairs)
    keys
    (r20-rb05:rbtk:sorted (mapcar (quote car) pairs))
    caps
    (r20-rb05:polygon-index caps))
  (foreach
    key
    keys
    (setq members nil frame (cadr (nth 3 (car (r20-rb05:rbtk:get key index)))))
    (foreach
      entry
      (r20-rb05:rbtk:get key index)
      (setq
        bounds
        (r20-rb05:rbtk:bounds (r20-rb05:rbtk:local-points (cadr entry) (quote (0.0 0.0)) frame))
        members
        (cons (list (list (car entry) nil bounds) (nth 2 entry) nil (nth 3 entry)) members)))
    (foreach
      group
      (r20-rb05:candidate-groups members)
      (if
        (setq bounds (r20-rb05:compact-box group frame window caps))
        (progn
          (setq joined (+ joined (1- (length group))) changes (cons (cons (caaar group) bounds) changes))
          (foreach entry (cdr group) (setq changes (cons (cons (caar entry) (quote skip)) changes)))))))
  (list (r20-rb05:rbtk:map changes) joined))

(defun
  r20-rb05:compact-box
  (group angle window protected / record bounds boxes occupied family world box)
  (if
    (and (cdr group) (<= (length group) 48))
    (progn
      (foreach
        record
        group
        (setq box (nth 2 (car record)) boxes (cons box boxes) bounds (r20-rb05:rbtk:box-union bounds box)))
      (setq occupied (r20-rb05:union-area boxes))
      (if
        (and (> occupied 0.01) (<= (r20-rb05:box-area bounds) (* 1.28 occupied)))
        (progn
          (setq
            family
            (nth 3 (car group))
            world
            (r20-rb05:world (r20-rb05:corners bounds) (list (quote (0.0 0.0)) angle))
            box
            (r20-rb05:rbtk:bounds (r20-rb05:rbtk:local-points world (car family) (cadr family))))
          (if
            (r20-rb05:clear-extension box family window protected)
            (list box nil occupied (> (r20-rb05:box-area bounds) (* 1.15 occupied)))))))))

(defun
  r20-rb05:complete-split
  (leaf pair)
  (<= (abs (- (+ (nth 2 (car pair)) (nth 2 (cadr pair))) (nth 2 leaf))) (max 1.0 (* 1e-07 (nth 2 leaf)))))

(defun
  r20-rb05:contains-box
  (outer inner)
  (and
    (<= (car outer) (+ (car inner) 0.001))
    (<= (cadr outer) (+ (cadr inner) 0.001))
    (>= (nth 2 outer) (- (nth 2 inner) 0.001))
    (>= (nth 3 outer) (- (nth 3 inner) 0.001))))

(defun
  r20-rb05:corners
  (box)
  (list
    (list (car box) (cadr box))
    (list (nth 2 box) (cadr box))
    (list (nth 2 box) (nth 3 box))
    (list (car box) (nth 3 box))))

(defun
  r20-rb05:cover-remainder
  (source candidates holes / polygon leaf id record group pieces group-leaf covers part out)
  (setq id 0)
  (foreach
    polygon
    (r20-rb05:uncovered source candidates)
    (if
      (setq leaf (r20-rb05:leaf (list polygon)))
      (progn
        (setq
          id
          (1+ id)
          record
          (cons (list (list id (cadr leaf) (car leaf) (nth 2 leaf)) (quote (0 0.0)) nil) record)))))
  (foreach
    group
    (r20-rb05:groups record)
    (setq
      pieces
      (mapcar (quote (lambda (entry) (caadr (car entry)))) group)
      group-leaf
      (r20-rb05:leaf pieces)
      covers
      (if
        (<= (r20-rb05:box-area (car group-leaf)) (* 2.5 (nth 2 group-leaf)))
        (list group-leaf)
        (r20-rb05:decompose group-leaf (apply (quote append) pieces) nil 2)))
    (foreach
      part
      covers
      (setq out (cons (list (car part) (cadr part) (nth 2 part) t (> (r20-rb05:hole-area (car part) holes) 1.0)) out))))
  (setq covers (append candidates (reverse out)))
  (foreach
    polygon
    (r20-rb05:uncovered source covers)
    (if
      (setq leaf (r20-rb05:leaf (list polygon)))
      (setq covers (cons (append leaf (list t (> (r20-rb05:hole-area (car leaf) holes) 1.0))) covers))))
  covers)

(defun
  r20-rb05:cuts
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
  r20-rb05:decompose
  (leaf points holes depth / result)
  (if (setq result (r20-rb05:search leaf points holes depth nil)) result (r20-rb05:search leaf points holes depth t)))

(defun
  r20-rb05:descend
  (candidate points holes depth relaxed / a b)
  (if
    (and
      candidate
      (setq a (r20-rb05:search (car candidate) points holes (1- depth) relaxed))
      (setq b (r20-rb05:search (cadr candidate) points holes (1- depth) relaxed)))
    (append a b)))

(defun
  r20-rb05:draw
  (geometry / data made attempt)
  (r20-rb05:rbt:need (or (r20-rbwf:tblsearch "APPID" "RB05") (regapp "RB05")) "无法注册05标记。")
  (setq
    attempt
    (vl-catch-all-apply
      (quote
        (lambda
          ()
          (foreach
            data
            geometry
            (r20-rb05:rbt:need (r20-rbwf:entmake (append data (quote ((-3 ("RB05" (1000 . "STEP05-1"))))))) "无法写入05预览。")
            (setq made (cons (entlast) made)))))
      nil))
  (if
    (vl-catch-all-error-p attempt)
    (progn (foreach data made (entdel data)) (r20-rb05:rbt:need nil "05预览写入失败，已撤回本次图元。"))))

(defun
  r20-rb05:edge-touch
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
          (<= (abs (r20-rb05:rbtk:cross p q u)) (* tol (distance p q)))
          (<= (abs (r20-rb05:rbtk:cross p q v)) (* tol (distance p q))))
        (setq shared t))))
  shared)

(defun
  r20-rb05:font
  (requested / small big font style)
  (setq small (findfile "tssdeng.shx") big (findfile "tssdchn.shx"))
  (if (null big) (setq big (findfile "gbcbig.shx")))
  (if
    (and small big)
    (progn
      (setq *r20-rb05-symbol-mode* "TSSD")
      (r20-rb05:rb4a:style
        "RB05-REBAR-TSSD"
        (strcat (vl-filename-base small) (vl-filename-extension small))
        (strcat (vl-filename-base big) (vl-filename-extension big))
        0.7))
    (progn
      (setq font (findfile (strcat (getenv "WINDIR") "/Fonts/simfang.ttf")))
      (if (null font) (setq font (findfile (strcat (getenv "WINDIR") "/Fonts/simsun.ttc"))))
      (r20-rb05:rbt:need font "未找到可显示中文的系统字体，未生成；请检查Windows仿宋或宋体。")
      (setq *r20-rb05-symbol-mode* "GEOMETRY")
      (princ "\n工程钢筋字体不齐：已采用系统中文字体，三级钢符号使用原生图形备用画法。")
      (r20-rb05:rb4a:style "RB05-REBAR-CN" font "" 0.7))))

(defun
  r20-rb05:frame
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
  r20-rb05:groups
  (records / index neighbors limit used seed id front member-id group peer result)
  (if
    records
    (progn
      (setq
        index
        (r20-rb05:rbtk:map (mapcar (quote (lambda (record) (cons (caar record) record))) records))
        neighbors
        (r20-rb05:adjacency records)
        limit
        (apply (quote max) (mapcar (quote caar) records)))
      (foreach
        seed
        records
        (setq id (caar seed))
        (if
          (not (r20-rb05:visited id 1 limit used))
          (progn
            (setq front (list id) used (r20-rb05:visit id 1 limit used) group nil)
            (while
              front
              (setq member-id (car front) front (cdr front) group (cons (r20-rb05:rbtk:get member-id index) group))
              (foreach
                peer
                (r20-rb05:rbtk:get member-id neighbors)
                (if
                  (not (r20-rb05:visited peer 1 limit used))
                  (setq used (r20-rb05:visit peer 1 limit used) front (cons peer front)))))
            (setq result (cons (reverse group) result)))))
      (reverse result))))

(defun
  r20-rb05:handoff-anchor
  (handle / en data)
  (if
    (and
      (eq (type handle) (quote str))
      (setq en (handent handle))
      (setq data (r20-rbwf:entget en (quote ("RBMERGE")))))
    (and (= (cdr (assoc 0 data)) "LWPOLYLINE") (equal (cdr (assoc 1000 (cdadr (assoc -3 data)))) "CELL-MERGE-1"))))

(defun
  r20-rb05:handoff-memory
  (handoff)
  (if (and (listp handoff) (>= (length handoff) 4) (r20-rb05:handoff-anchor (nth 3 handoff))) handoff))

(defun
  r20-rb05:handoff-read
  (/ data content handle value *r20-rb05-record-tail*)
  (if
    (setq data (r20-rbwf:dictsearch (namedobjdict) "RBMERGE_STEP3_V1"))
    (progn
      (setq content (member (quote (1 . "RBMERGE-STEP3-1")) data) handle (cdr (cadr content)))
      (if
        (and content (r20-rb05:handoff-anchor handle))
        (progn
          (setq *r20-rb05-record-tail* (cddr content) value (vl-catch-all-apply (quote r20-rb05:unpack) nil))
          (if
            (and
              (not (vl-catch-all-error-p value))
              (= (length value) 4)
              (null *r20-rb05-record-tail*)
              (numberp (cadr value))
              (> (cadr value) 0))
            (list
              (car value)
              (list (cons (quote spacing) (cadr value)) (cons (quote text-layer) (nth 2 value)))
              (nth 3 value)
              handle)))))))

(defun
  r20-rb05:hole-area
  (box holes / hole area rectangle)
  (setq area 0.0)
  (foreach
    hole
    holes
    (if
      (r20-rb05:rbt:bounds-overlap box (car hole))
      (progn
        (if (null rectangle) (setq rectangle (r20-rb05:corners box)))
        (setq area (+ area (r20-rb05:area (r20-rb05:rbt:intersection (cadr hole) rectangle)))))))
  area)

(defun
  r20-rb05:hole-split
  (leaf holes / box hole axis cut parts left right safe best best-safe)
  (setq box (car leaf))
  (foreach
    hole
    holes
    (if
      (> (r20-rb05:hole-area box (list hole)) 1.0)
      (foreach
        axis
        (quote (1 0))
        (foreach
          cut
          (list (nth axis (car hole)) (nth (+ axis 2) (car hole)))
          (if
            (and
              (< (+ (nth axis box) 0.01) cut (- (nth (+ axis 2) box) 0.01))
              (setq parts (r20-rb05:split leaf axis cut))
              (r20-rb05:complete-split leaf parts))
            (progn
              (setq
                left
                (car parts)
                right
                (cadr parts)
                safe
                (+
                  (if (<= (r20-rb05:hole-area (car left) holes) 1.0) (nth 2 left) 0.0)
                  (if (<= (r20-rb05:hole-area (car right) holes) 1.0) (nth 2 right) 0.0)))
              (if (or (null best) (> safe best-safe)) (setq best parts best-safe safe))))))))
  best)

(defun
  r20-rb05:in-window
  (zone family box)
  (vl-every
    (quote
      (lambda
        (poly)
        (vl-every
          (quote
            (lambda
              (point)
              (r20-rb05:inside-window (list nil nil (r20-rb05:rbtk:world-point point (car family) (cadr family))) box)))
          poly)))
    (cadr zone)))

(defun r20-rb05:inside-window (number box) (r20-rb05:rbz:within (trans (append (nth 2 number) (quote (0.0))) 0 1) box))

(defun
  r20-rb05:larger-first
  (a b / sa sb aa ab)
  (setq
    sa
    (cadr (cadr a))
    sb
    (cadr (cadr b))
    aa
    (apply (quote r20-rb05:rbtk:bar-area) sa)
    ab
    (apply (quote r20-rb05:rbtk:bar-area) sb))
  (if (= aa ab) (< (car (caadr a)) (car (caadr b))) (> aa ab)))

(defun
  r20-rb05:leaf
  (pieces / poly bounds area)
  (setq area 0.0)
  (foreach
    poly
    pieces
    (setq bounds (r20-rb05:rbtk:box-union bounds (r20-rb05:rbtk:bounds poly)) area (+ area (r20-rb05:area poly))))
  (if (> area 0.01) (list bounds pieces area)))

(defun
  r20-rb05:local-caps
  (zone family index / world local poly entry caps)
  (setq world (r20-rb05:rbtk:bounds (r20-rb05:world (r20-rb05:corners (nth 2 zone)) family)))
  (foreach
    entry
    (r20-rb05:rb2:query world index)
    (setq poly (r20-rb05:rbtk:local-points (cadr entry) (car family) (cadr family)) local (r20-rb05:rbtk:bounds poly))
    (if (r20-rb05:rbt:bounds-overlap (nth 2 zone) local) (setq caps (cons (list local poly) caps))))
  caps)

(defun
  r20-rb05:local-patch
  (leaf loops holes / box minimum poly tail a b skew)
  (setq box (car leaf) minimum (min (r20-rb05:span box 0) (r20-rb05:span box 1)))
  (if
    (and
      (<= (length (cadr leaf)) 6)
      (<= (r20-rb05:box-area box) (* 2.5 (nth 2 leaf)))
      (<= (r20-rb05:hole-area box holes) 1.0))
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

(defun r20-rb05:near (box) (list (- (car box) 0.01) (- (cadr box) 0.01) (+ (nth 2 box) 0.01) (+ (nth 3 box) 0.01)))

(defun
  r20-rb05:notch-split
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
        (r20-rb05:box-area (car candidate))
        limit
        (* 0.95 original)
        tail
        (cons (last loop) (append loop (list (car loop)))))
      (while
        (cddr tail)
        (setq vertex (cadr tail))
        (if
          (< (r20-rb05:rbtk:cross (car tail) vertex (caddr tail)) -0.01)
          (foreach
            axis
            (quote (1 0))
            (setq cut (nth axis vertex))
            (if
              (and
                (not (member (list axis cut) tried))
                (setq pair (r20-rb05:split leaf axis cut))
                (r20-rb05:complete-split leaf pair)
                (<= (r20-rb05:hole-area (caar pair) holes) 1.0)
                (<= (r20-rb05:hole-area (caadr pair) holes) 1.0)
                (< (setq area (+ (r20-rb05:box-area (caar pair)) (r20-rb05:box-area (caadr pair)))) limit))
              (if
                (= axis 1)
                (if (or (null parallel-area) (< area parallel-area)) (setq parallel pair parallel-area area))
                (if (or (null across-area) (< area across-area)) (setq across pair across-area area))))
            (setq tried (cons (list axis cut) tried))))
        (setq tail (cdr tail)))))
  (setq best (if (and parallel (or (null across) (<= parallel-area (* 1.01 across-area)))) parallel across))
  (mapcar
    (quote (lambda (part) (append part (list (> (r20-rb05:box-area (car part)) (* 1.15 (nth 2 part))) nil nil t))))
    best))

(defun
  r20-rb05:outside-caps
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
              (r20-rb05:rbt:bounds-overlap (r20-rb05:rbtk:bounds piece) (car cap))
              (> (r20-rb05:area (r20-rb05:rbt:intersection piece (cadr cap))) 0.01))
            (r20-rb05:rbt:subtract piece (cadr cap))
            (list piece))
          parts)))
    (setq pieces (reverse parts)))
  pieces)

(defun r20-rb05:overlap (a b axis) (- (min (nth (+ axis 2) a) (nth (+ axis 2) b)) (max (nth axis a) (nth axis b))))

(defun
  r20-rb05:plan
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
  (setq clipped 0 cap-index (r20-rb05:polygon-index caps))
  (foreach
    family
    (caar handoff)
    (setq local-window (r20-rb05:window-in-family box family) local-bounds (r20-rb05:rbtk:bounds local-window))
    (foreach
      record
      (nth 2 family)
      (setq zone (car record))
      (cond
        ((r20-rb05:in-window zone family box) (setq selected (cons (list family record) selected)))
        ((and
            (r20-rb05:rbt:bounds-overlap (nth 2 zone) local-bounds)
            (vl-some
              (quote (lambda (poly) (> (r20-rb05:area (r20-rb05:rbt:intersection poly local-window)) 1.0)))
              (cadr zone)))
          (setq clipped (1+ clipped))))))
  (setq protected caps)
  (foreach
    entry
    selected
    (foreach
      poly
      (nth 2 (cadr entry))
      (if (< (r20-rb05:rbtk:area poly) 0.0) (setq protected (cons (r20-rb05:world poly (car entry)) protected)))))
  (setq protected (r20-rb05:polygon-index protected))
  (foreach
    entry
    (vl-sort selected (quote r20-rb05:larger-first))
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
        (quote (lambda (poly) (list (r20-rb05:rbtk:bounds poly) poly)))
        (vl-remove-if-not (quote (lambda (p) (< (r20-rb05:rbtk:area p) 0.0))) loops))
      local-caps
      (r20-rb05:local-caps zone family cap-index)
      source
      (r20-rb05:outside-caps (cadr zone) local-caps)
      leaf
      (r20-rb05:leaf source)
      hole
      (append hole local-caps)
      tilted
      (if leaf (r20-rb05:tilted-leaf leaf loops family box protected))
      candidates
      (cond (tilted (list tilted)) (leaf (r20-rb05:local-patch leaf loops hole))))
    (if (and leaf (null candidates)) (setq candidates (r20-rb05:decompose leaf points hole 3)))
    (if (and leaf hole (null candidates)) (setq candidates (r20-rb05:around-holes leaf points hole 5)))
    (if
      (and
        (car candidates)
        (null (cdr candidates))
        (setq split (r20-rb05:notch-split leaf loops (car candidates) hole)))
      (setq candidates split))
    (if (and leaf (null tilted)) (setq candidates (r20-rb05:cover-remainder source candidates hole)))
    (setq rows (cons (list family record candidates (if leaf (nth 2 leaf) 0.0) 0.0) rows)))
  (list (reverse rows) clipped))

(defun
  r20-rb05:polygon-index
  (polygons / id polygon entries)
  (setq id 0)
  (foreach polygon polygons (setq id (1+ id) entries (cons (list id polygon (r20-rb05:rbtk:bounds polygon)) entries)))
  (r20-rb05:rbtk:index entries))

(defun r20-rb05:rb2:g (k p) (cdr (assoc k p)))

(defun
  r20-rb05:rb2:query
  (box tree / out cell)
  (if
    (and tree (r20-rb05:rbt:bounds-overlap box (car tree)))
    (if
      (cadr tree)
      (progn
        (foreach cell (cadr tree) (if (r20-rb05:rbt:bounds-overlap box (nth 2 cell)) (setq out (cons cell out))))
        out)
      (append (r20-rb05:rb2:query box (nth 2 tree)) (r20-rb05:rb2:query box (nth 3 tree))))))

(defun
  r20-rb05:rb42:cap-name
  (layer / upper)
  (setq upper (strcase layer))
  (or (wcmatch layer "*承台*,*承臺*") (wcmatch upper "*PILE*CAP*,CAP,CAPS,CT")))

(defun
  r20-rb05:rb4a:label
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
        (r20-rb05:rb4a:textbox prefix h style)
        rightbox
        (r20-rb05:rb4a:textbox suffix h style)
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
        (r20-rb05:rbtk:world-point (list (+ lw gap (/ glyph 2.0)) (* h 0.47)) start ang))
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
                      (r20-rb05:rbtk:world-point
                        q
                        (r20-rb05:rbtk:world-point (list (+ lw gap (/ glyph 2.0)) 0.0) start ang)
                        ang)))
                  v))))))
      (setq point (polar start ang (- (+ lw (* 2.0 gap) glyph) (caar rightbox))))
      (append result (list (list "text" layer color point h suffix ang 0))))))

(defun
  r20-rb05:rb4a:style
  (base font big width / candidate n d)
  (setq candidate base n 0)
  (while
    (and
      (setq d (r20-rbwf:tblsearch "STYLE" candidate))
      (not
        (and
          (= (strcase (cdr (assoc 3 d))) (strcase font))
          (= (strcase (if (assoc 4 d) (cdr (assoc 4 d)) "")) (strcase big))
          (< (abs (- (cdr (assoc 41 d)) width)) 1e-08)
          (= (cdr (assoc 70 d)) 0)
          (= (cdr (assoc 71 d)) 0))))
    (setq n (1+ n) candidate (strcat base "-" (itoa n)))
    (r20-rb05:rbt:need (< n 100) "标注字体样式名称冲突过多，未生成。"))
  (if
    (null d)
    (r20-rb05:rbt:need
      (r20-rbwf:entmake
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
  r20-rb05:rb4a:textbox
  (s height style / box)
  (setq
    box
    (textbox
      (list
        (quote (0 . "TEXT"))
        (cons 1 s)
        (cons 7 style)
        (cons 40 height)
        (cons 41 (r20-rb05:rb4a:width style))
        (quote (50 . 0.0))
        (quote (72 . 0))
        (quote (73 . 0)))))
  (r20-rb05:rbt:need box "无法测量附加筋标注，未生成。")
  box)

(defun
  r20-rb05:rb4a:width
  (style / d)
  (setq d (r20-rbwf:tblsearch "STYLE" style))
  (if (assoc 41 d) (cdr (assoc 41 d)) 0.7))

(defun
  r20-rb05:rbt:bounds-overlap
  (a b)
  (and (< (car a) (nth 2 b)) (< (car b) (nth 2 a)) (< (cadr a) (nth 3 b)) (< (cadr b) (nth 3 a))))

(defun
  r20-rb05:rbt:clean-poly
  (ps / result p)
  (foreach p ps (if (or (null result) (> (distance p (car result)) 1e-05)) (setq result (cons p result))))
  (setq result (reverse result))
  (if
    (and (> (length result) 1) (< (distance (car result) (last result)) 1e-05))
    (setq result (reverse (cdr (reverse result)))))
  (if (and (>= (length result) 3) (> (abs (r20-rb05:rbtk:area result)) 0.0001)) result))

(defun
  r20-rb05:rbt:half
  (ps a b sign / out prev dp dc curr ratio hit)
  (if
    ps
    (progn
      (setq prev (last ps) dp (* sign (r20-rb05:rbtk:cross a b prev)))
      (foreach
        curr
        ps
        (setq dc (* sign (r20-rb05:rbtk:cross a b curr)))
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
      (r20-rb05:rbt:clean-poly (reverse out)))))

(defun
  r20-rb05:rbt:intersection
  (subject clip / tail remaining)
  (if (< (r20-rb05:rbtk:area clip) 0.0) (setq clip (reverse clip)))
  (setq remaining subject tail (append clip (list (car clip))))
  (while
    (and remaining (cdr tail))
    (setq remaining (r20-rb05:rbt:half remaining (car tail) (cadr tail) 1.0) tail (cdr tail)))
  remaining)

(defun r20-rb05:rbt:need (test message) (if (not test) (r20-rb05:rbtk:fail message)))

(defun
  r20-rb05:rbt:subtract
  (subject cutter / remaining out outside tail)
  (if (< (r20-rb05:rbtk:area cutter) 0.0) (setq cutter (reverse cutter)))
  (setq remaining subject tail (append cutter (list (car cutter))))
  (while
    (and remaining (cdr tail))
    (setq outside (r20-rb05:rbt:half remaining (car tail) (cadr tail) -1.0))
    (if outside (setq out (cons outside out)))
    (setq remaining (r20-rb05:rbt:half remaining (car tail) (cadr tail) 1.0) tail (cdr tail)))
  (reverse out))

(defun
  r20-rb05:rbtf:locked
  (layer / data)
  (setq data (r20-rbwf:tblsearch "LAYER" layer))
  (or (null data) (/= 0 (logand 4 (cdr (assoc 70 data))))))

(defun
  r20-rb05:rbtio:ensure-layer
  (name color)
  (if
    (r20-rbwf:tblsearch "LAYER" name)
    (not (r20-rb05:rbtf:locked name))
    (r20-rbwf:entmake
      (list
        (quote (0 . "LAYER"))
        (quote (100 . "AcDbSymbolTableRecord"))
        (quote (100 . "AcDbLayerTableRecord"))
        (cons 2 name)
        (quote (70 . 0))
        (cons 62 color)
        (quote (6 . "Continuous"))))))

(defun r20-rb05:rbtk:angle-key (angle) (r20-rb05:rbtk:round-even (/ (r20-rb05:rbtk:axis-angle angle) 1e-06)))

(defun
  r20-rb05:rbtk:area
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
  r20-rb05:rbtk:axis-angle
  (angle)
  (setq angle (rem angle pi))
  (if (< angle 0.0) (setq angle (+ angle pi)))
  (if (< (min angle (- pi angle)) 1e-10) 0.0 angle))

(defun r20-rb05:rbtk:bar-area (diameter spacing) (/ (* (/ (* pi (* diameter diameter)) 4.0) 1000.0) spacing))

(defun
  r20-rb05:rbtk:bounds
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
  r20-rb05:rbtk:box-union
  (a b)
  (if a (list (min (car a) (car b)) (min (cadr a) (cadr b)) (max (nth 2 a) (nth 2 b)) (max (nth 3 a) (nth 3 b))) b))

(defun
  r20-rb05:rbtk:cross
  (a b c)
  (- (* (- (car b) (car a)) (- (cadr c) (cadr b))) (* (- (cadr b) (cadr a)) (- (car c) (car b)))))

(defun r20-rb05:rbtk:drop (n items) (repeat n (setq items (cdr items))) items)

(defun r20-rb05:rbtk:fail (message) (setq *r20-rbwf-last-error* message) (setq *r20-rb05-rbtk-last-error* message) (exit))

(defun
  r20-rb05:rbtk:get
  (key tree / found result entry)
  (while
    (and tree (not found))
    (setq entry (car tree))
    (cond
      ((equal key (car entry)) (setq result (cdr entry) found t))
      ((r20-rb05:rbtk:less key (car entry)) (setq tree (cadr tree)))
      (t (setq tree (caddr tree)))))
  result)

(defun
  r20-rb05:rbtk:index
  (cells / box cell axis ordered half left right)
  (foreach cell cells (setq box (r20-rb05:rbtk:box-union box (nth 2 cell))))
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
        (r20-rb05:rbtk:index (r20-rb05:rbtk:take half ordered))
        right
        (r20-rb05:rbtk:index (r20-rb05:rbtk:drop half ordered)))
      (list box nil left right))))

(defun
  r20-rb05:rbtk:less
  (a b)
  (cond
    ((equal a b) nil)
    ((and (listp a) (listp b))
      (while (and a b (equal (car a) (car b))) (setq a (cdr a) b (cdr b)))
      (cond ((null a) (not (null b))) ((null b) nil) (t (r20-rb05:rbtk:less (car a) (car b)))))
    (t (< a b))))

(defun
  r20-rb05:rbtk:local-points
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
  r20-rb05:rbtk:map
  (entries / *r20-rb05-rbtk-map-tail*)
  (setq *r20-rb05-rbtk-map-tail* (vl-sort entries (quote (lambda (a b) (r20-rb05:rbtk:less (car a) (car b))))))
  (r20-rb05:rbtk:map-count (length *r20-rb05-rbtk-map-tail*)))

(defun
  r20-rb05:rbtk:map-count
  (n / left entry right half)
  (if
    (> n 0)
    (progn
      (setq
        half
        (fix (/ n 2))
        left
        (r20-rb05:rbtk:map-count half)
        entry
        (car *r20-rb05-rbtk-map-tail*)
        *r20-rb05-rbtk-map-tail*
        (cdr *r20-rb05-rbtk-map-tail*)
        right
        (r20-rb05:rbtk:map-count (- n half 1)))
      (list entry left right))))

(defun
  r20-rb05:rbtk:readable
  (angle)
  (setq angle (rem angle (* 2.0 pi)))
  (if (< angle 0) (setq angle (+ angle (* 2.0 pi))))
  (if (and (> angle (/ pi 2.0)) (<= angle (* pi 1.5))) (rem (+ angle pi) (* 2.0 pi)) angle))

(defun
  r20-rb05:rbtk:relations
  (pairs / ordered key vals entries pair)
  (setq ordered (r20-rb05:rbtk:sorted pairs))
  (while
    ordered
    (setq key (caar ordered) vals nil)
    (while (and ordered (equal key (caar ordered))) (setq vals (cons (cadar ordered) vals) ordered (cdr ordered)))
    (setq entries (cons (cons key (reverse vals)) entries)))
  (r20-rb05:rbtk:map entries))

(defun
  r20-rb05:rbtk:round-even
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

(defun r20-rb05:rbtk:sorted (items) (vl-sort items (quote r20-rb05:rbtk:less)))

(defun r20-rb05:rbtk:take (n items / out) (repeat n (setq out (cons (car items) out) items (cdr items))) (reverse out))

(defun
  r20-rb05:rbtk:vertices
  (data / points pair valid signs n tail value)
  (setq
    valid
    (and
      (= (cdr (assoc 0 data)) "LWPOLYLINE")
      (assoc 70 data)
      (/= 0 (logand 1 (cdr (assoc 70 data))))
      (r20-rb05:rbtk:xy data)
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
          (r20-rb05:rbtk:cross (car tail) (cadr tail) (caddr tail))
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
  r20-rb05:rbtk:world-point
  (p origin angle)
  (list
    (+ (car origin) (* (cos angle) (car p)) (- (* (sin angle) (cadr p))))
    (+ (cadr origin) (* (sin angle) (car p)) (* (cos angle) (cadr p)))))

(defun
  r20-rb05:rbtk:xy
  (data / normal)
  (setq normal (cdr (assoc 210 data)))
  (or (null normal) (equal normal (quote (0.0 0.0 1.0)) 1e-09)))

(defun
  r20-rb05:rbz:within
  (point box)
  (and box (<= (car box) (car point) (nth 2 box)) (<= (cadr box) (cadr point) (nth 3 box))))

(defun
  r20-rb05:read-caps
  (box / world ss i data layer custom polygon caps)
  (setq
    world
    (r20-rb05:rbtk:bounds (mapcar (quote (lambda (pt) (trans pt 1 0))) (r20-rb05:corners box)))
    custom
    (r20-rb05:rb2:g (quote ct-layers) *r20-rbcell-settings*)
    ss
    (r20-rbwf:ssget "_X" (quote ((0 . "LWPOLYLINE") (410 . "Model"))))
    i
    0)
  (repeat
    (if ss (sslength ss) 0)
    (setq data (r20-rbwf:entget (ssname ss i) nil) i (1+ i) layer (cdr (assoc 8 data)))
    (if
      (and
        (r20-rbwf:cap-layer layer (r20-rb05:rb42:cap-name layer) custom)
        (setq polygon (r20-rb05:rbtk:vertices data))
        (r20-rb05:rbt:bounds-overlap world (r20-rb05:rbtk:bounds polygon)))
      (setq caps (cons polygon caps))))
  caps)

(defun
  r20-rb05:record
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
          (r20-rb05:rbtk:axis-angle (atan (cadr axis) (car axis)))
          layer)))))

(defun
  r20-rb05:search
  (leaf points holes depth relaxed / box hole extra result)
  (setq box (car leaf) hole (r20-rb05:hole-area box holes) extra (- (r20-rb05:box-area box) (nth 2 leaf)))
  (cond
    ((and
        (<= hole 1.0)
        (or
          (<= extra (max 1.0 (* 0.15 (nth 2 leaf))))
          (and (<= extra (* 0.25 (nth 2 leaf))) (r20-rb05:shallow-strip leaf))))
      (list leaf))
    (t
      (if
        (> depth 0)
        (if
          (null (setq result (r20-rb05:descend (r20-rb05:best-cut leaf 1 points holes) points holes depth relaxed)))
          (setq result (r20-rb05:descend (r20-rb05:best-cut leaf 0 points holes) points holes depth relaxed))))
      (cond (result result) ((and relaxed (<= hole 1.0)) (list (append leaf (quote (t)))))))))

(defun
  r20-rb05:shallow-strip
  (leaf / box axis thickness core core-area covered polygon)
  (setq box (car leaf) axis (if (> (r20-rb05:span box 0) (r20-rb05:span box 1)) 1 0) thickness (r20-rb05:span box axis))
  (setq
    core
    (if
      (= axis 0)
      (list (+ (car box) (* 0.2 thickness)) (cadr box) (- (nth 2 box) (* 0.2 thickness)) (nth 3 box))
      (list (car box) (+ (cadr box) (* 0.2 thickness)) (nth 2 box) (- (nth 3 box) (* 0.2 thickness))))
    core-area
    (r20-rb05:box-area core)
    core
    (r20-rb05:corners core)
    covered
    0.0)
  (foreach polygon (cadr leaf) (setq covered (+ covered (r20-rb05:area (r20-rb05:rbt:intersection polygon core)))))
  (>= covered (- core-area (max 1.0 (* 1e-07 core-area)))))

(defun r20-rb05:span (box axis) (- (nth (+ axis 2) box) (nth axis box)))

(defun
  r20-rb05:split
  (leaf axis cut / a b poly bounds first second p)
  (if (= axis 0) (setq a (list cut 0.0) b (list cut 1.0)) (setq a (list 1.0 cut) b (list 0.0 cut)))
  (foreach
    poly
    (cadr leaf)
    (setq bounds (r20-rb05:rbtk:bounds poly))
    (cond
      ((<= (nth (+ axis 2) bounds) cut) (setq first (cons poly first)))
      ((>= (nth axis bounds) cut) (setq second (cons poly second)))
      (t
        (if (setq p (r20-rb05:rbt:half poly a b 1.0)) (setq first (cons p first)))
        (if (setq p (r20-rb05:rbt:half poly a b -1.0)) (setq second (cons p second))))))
  (if (and (setq first (r20-rb05:leaf first)) (setq second (r20-rb05:leaf second))) (list first second)))

(defun
  r20-rb05:tilted-leaf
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
  (setq area (nth 2 leaf) base (r20-rb05:box-area (car leaf)))
  (if
    (and (car loops) (null (cdr loops)) (<= (length (cadr leaf)) 6) (>= base (* 1.65 area)))
    (progn
      (setq
        shape
        (apply (quote append) (cadr leaf))
        world
        (r20-rb05:world shape family)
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
          (rem (r20-rb05:rbtk:axis-angle (angle (car tail) (cadr tail))) (/ pi 2.0)))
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
              (r20-rb05:rbtk:bounds (r20-rb05:rbtk:local-points world (car trial) (cadr trial)))
              score
              (r20-rb05:box-area bounds))
            (if
              (and
                (<= score (min (* 1.5 area) (* 0.7 base)))
                (or (null best-area) (< score best-area))
                (r20-rb05:clear-extension bounds trial window protected))
              (setq best (list bounds nil area (> score (* 1.15 area)) nil trial) best-area score)))))))
  best)

(defun
  r20-rb05:uncovered
  (source candidates / covers polygon box pieces piece remainder)
  (setq covers (mapcar (quote (lambda (part) (list (car part) (r20-rb05:corners (car part))))) candidates))
  (foreach
    polygon
    source
    (setq box (r20-rb05:rbtk:bounds polygon))
    (if
      (not (vl-some (quote (lambda (cover) (r20-rb05:contains-box (car cover) box))) covers))
      (progn
        (setq pieces (r20-rb05:outside-caps (list polygon) covers))
        (foreach piece pieces (if (> (r20-rb05:area piece) 0.01) (setq remainder (cons piece remainder)))))))
  (reverse remainder))

(defun
  r20-rb05:union-area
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
      (vl-sort bands (quote r20-rb05:rbtk:less))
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
  r20-rb05:unpack
  (/ item values)
  (setq item (car *r20-rb05-record-tail*) *r20-rb05-record-tail* (cdr *r20-rb05-record-tail*))
  (cond
    ((equal item (quote (90 . -1)))
      (while
        (and *r20-rb05-record-tail* (not (equal (car *r20-rb05-record-tail*) (quote (90 . -2)))))
        (setq values (cons (r20-rb05:unpack) values)))
      (if (null *r20-rb05-record-tail*) (exit))
      (setq *r20-rb05-record-tail* (cdr *r20-rb05-record-tail*))
      (reverse values))
    ((member (car item) (quote (1 40 91))) (cdr item))
    (t (exit))))

(defun
  r20-rb05:visit
  (id lo hi node / mid)
  (if
    (= lo hi)
    t
    (progn
      (setq mid (+ lo (fix (/ (- hi lo) 2))))
      (if
        (<= id mid)
        (cons (r20-rb05:visit id lo mid (car node)) (cdr node))
        (cons (car node) (r20-rb05:visit id (1+ mid) hi (cdr node)))))))

(defun
  r20-rb05:visited
  (id lo hi node / mid)
  (if
    node
    (if
      (= lo hi)
      t
      (progn
        (setq mid (+ lo (fix (/ (- hi lo) 2))))
        (if (<= id mid) (r20-rb05:visited id lo mid (car node)) (r20-rb05:visited id (1+ mid) hi (cdr node)))))))

(defun
  r20-rb05:window-in-family
  (box family)
  (r20-rb05:rbtk:local-points
    (mapcar (quote (lambda (pt) (trans pt 1 0))) (r20-rb05:corners box))
    (car family)
    (cadr family)))

(defun
  r20-rb05:world
  (poly family)
  (mapcar (quote (lambda (point) (r20-rb05:rbtk:world-point point (car family) (cadr family)))) poly))

(defun
  r20-rb05:candidates
  (rows changes / id row family leaf choice frame poly out)
  (setq id 0)
  (foreach
    row
    rows
    (setq family (car row))
    (foreach
      leaf
      (caddr row)
      (setq id (1+ id) choice (r20-rb05:rbtk:get id changes))
      (if
        (not (eq choice (quote skip)))
        (progn
          (if choice (setq leaf choice))
          (setq
            frame
            (if (nth 5 leaf) (nth 5 leaf) family)
            poly
            (r20-rb05:world (r20-rb05:corners (car leaf)) frame)
            out
            (cons
              (list
                id
                poly
                (r20-rb05:rbtk:bounds poly)
                (cadr (cadr row))
                (cadr family)
                (if (null (nth 5 leaf)) (car leaf))
                (car family))
              out))))))
  (reverse out))

(defun
  r20-rb05:higher
  (a b / aa bb)
  (setq aa (apply (quote r20-rb05:rbtk:bar-area) (nth 3 a)) bb (apply (quote r20-rb05:rbtk:bar-area) (nth 3 b)))
  (if (equal aa bb 1e-07) (< (car a) (car b)) (> aa bb)))

(defun r20-rb05:local-box (poly origin theta) (r20-rb05:rbtk:bounds (r20-rb05:rbtk:local-points poly origin theta)))

(defun
  r20-rb05:cut-intervals
  (left right spans / at end out span)
  (setq at left)
  (foreach
    span
    (vl-sort spans (quote r20-rb05:rbtk:less))
    (setq end (min right (car span)))
    (if (> (- end at) 0.001) (setq out (cons (list at end) out)))
    (setq at (max at (cadr span))))
  (if (> (- right at) 0.001) (setq out (cons (list at right) out)))
  (reverse out))

(defun
  r20-rb05:fold-strips
  (strips / groups key previous block bounds out)
  (setq groups (r20-rb05:rbtk:relations (mapcar (quote (lambda (b) (list (list (car b) (nth 2 b)) b))) strips)))
  (foreach
    key
    (r20-rb05:rbtk:sorted (mapcar (quote (lambda (b) (list (car b) (nth 2 b)))) strips))
    (if
      (not (equal key previous))
      (progn
        (setq bounds nil previous key)
        (foreach
          block
          (r20-rb05:rbtk:get key groups)
          (if
            (and bounds (equal (nth 3 bounds) (cadr block) 0.001))
            (setq bounds (list (car bounds) (cadr bounds) (nth 2 bounds) (nth 3 block)))
            (progn (if bounds (setq out (cons bounds out))) (setq bounds block))))
        (if bounds (setq out (cons bounds out))))))
  (reverse out))

(defun
  r20-rb05:rect-difference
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
      (setq ys (r20-rb05:rbtk:sorted ys))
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
              (r20-rb05:cut-intervals (car box) (nth 2 box) spans)
              (setq slices (cons (list (car span) lo (cadr span) hi) slices))))))
      (r20-rb05:fold-strips slices))))

(defun r20-rb05:same-axis (a b) (equal (r20-rb05:rbtk:angle-key a) (r20-rb05:rbtk:angle-key b)))

(defun r20-rb05:touches-area (a b) (> (r20-rb05:area (r20-rb05:rbt:intersection a b)) 0.01))

(defun
  r20-rb05:protected
  (rows caps / row family poly holes cells index id hole neighbors)
  (setq id 0)
  (foreach
    row
    rows
    (setq family (car row))
    (foreach
      poly
      (nth 2 (cadr row))
      (if (< (r20-rb05:rbtk:area poly) 0.0) (setq holes (cons (list (r20-rb05:world poly family) (cadr family)) holes))))
    (foreach
      poly
      (cadr (car (cadr row)))
      (setq
        poly
        (r20-rb05:world poly family)
        id
        (1+ id)
        cells
        (cons (list id poly (r20-rb05:rbtk:bounds poly) (cadr family)) cells))))
  (setq index (r20-rb05:rbtk:index cells))
  (foreach
    hole
    holes
    (setq
      poly
      (car hole)
      neighbors
      (vl-remove-if-not
        (quote (lambda (cell) (r20-rb05:same-axis (cadr hole) (nth 3 cell))))
        (r20-rb05:rb2:query (r20-rb05:rbtk:bounds poly) index)))
    (if
      (vl-some (quote (lambda (part) (> (r20-rb05:area part) 0.01))) (r20-rb05:subtract-covers poly neighbors))
      (setq caps (cons poly caps))))
  (r20-rb05:polygon-index caps))

(defun
  r20-rb05:join-bands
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
  (setq groups (r20-rb05:rbtk:relations entries))
  (foreach
    key
    (r20-rb05:rbtk:sorted (mapcar (quote car) entries))
    (if
      (not (equal prior key))
      (progn
        (setq prior key block nil)
        (foreach
          span
          (r20-rb05:rbtk:get key groups)
          (if
            (and block (equal (cadr block) (car span) 1e-07))
            (setq block (list (car block) (cadr span)))
            (progn (if block (setq out (cons (r20-rb05:band-box axis key block) out))) (setq block span))))
        (if block (setq out (cons (r20-rb05:band-box axis key block) out))))))
  out)

(defun
  r20-rb05:band-box
  (axis fixed span)
  (if
    (= axis 0)
    (list (car span) (car fixed) (cadr span) (cadr fixed))
    (list (car fixed) (car span) (cadr fixed) (cadr span))))

(defun r20-rb05:shift-box (box offset) (mapcar (quote +) box (append offset offset)))

(defun
  r20-rb05:join-results
  (rectangles / entries rect key prior groups group first theta origin boxes count box poly out id)
  (setq id 0)
  (foreach
    rect
    rectangles
    (setq key (cons (r20-rb05:rbtk:angle-key (nth 4 rect)) (nth 3 rect)) entries (cons (list key rect) entries)))
  (setq groups (r20-rb05:rbtk:relations entries))
  (foreach
    key
    (r20-rb05:rbtk:sorted (mapcar (quote car) entries))
    (if
      (not (equal prior key))
      (progn
        (setq
          prior
          key
          group
          (r20-rb05:rbtk:get key groups)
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
                  (r20-rb05:shift-box (nth 5 item) (car (r20-rb05:rbtk:local-points (list (nth 6 item)) origin theta)))
                  nil)))
            group))
        (if
          (member nil boxes)
          (foreach rect group (setq id (1+ id) out (cons (cons id (cdr rect)) out)))
          (progn
            (setq count 0)
            (while
              (/= count (length boxes))
              (setq count (length boxes) boxes (r20-rb05:join-bands (r20-rb05:join-bands boxes 0) 1)))
            (foreach
              box
              boxes
              (setq
                id
                (1+ id)
                poly
                (r20-rb05:world (r20-rb05:corners box) (list origin theta))
                out
                (cons (list id poly (r20-rb05:rbtk:bounds poly) (nth 3 first) theta box origin) out))))))))
  (reverse out))

(defun
  r20-rb05:protected-cutters
  (box origin theta obstacles / obstacle local edges ys y0 y1 band hit cuts edge a b drift divisions dy i)
  (foreach
    obstacle
    obstacles
    (setq
      local
      (r20-rb05:rbtk:local-points (cadr obstacle) origin theta)
      edges
      (r20-rb05:rbt:intersection local (r20-rb05:corners box)))
    (if
      (> (r20-rb05:area edges) 0.01)
      (progn
        (setq ys (r20-rb05:rbtk:sorted (mapcar (quote cadr) edges)))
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
                  (r20-rb05:rbt:intersection edges (r20-rb05:corners band))
                  i
                  (1+ i))
                (if (> (r20-rb05:area hit) 0.01) (setq cuts (cons (r20-rb05:rbtk:bounds hit) cuts))))))))))
  cuts)

(defun
  r20-rb05:rectangle
  (id box spec theta origin / poly)
  (setq poly (r20-rb05:world (r20-rb05:corners box) (list origin theta)))
  (list id poly (r20-rb05:rbtk:bounds poly) spec theta box origin))

(defun
  r20-rb05:resolve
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
  (setq index (r20-rb05:rbtk:index candidates) id 0 cut-count 0 tilted 0 protected-count 0 mixed 0 fallback 0)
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
        (setq envelope (r20-rb05:local-box poly origin theta))
        (if
          (and
            (<= (r20-rb05:box-area envelope) (* 2.5 (r20-rb05:area poly)))
            (r20-rb05:clear-extension envelope (list origin theta) *r20-rb05-recovery-window* protected)
            (setq part (r20-rb05:world (r20-rb05:corners envelope) (list origin theta)))
            (not
              (vl-some
                (quote (lambda (p) (and (not (r20-rb05:same-axis theta (nth 4 p))) (r20-rb05:touches-area part (cadr p)))))
                (r20-rb05:rb2:query (r20-rb05:rbtk:bounds part) index))))
          (setq box envelope fallback (1+ fallback)))))
    (setq
      reason
      (cond
        ((null box) (setq tilted (1+ tilted)))
        ((vl-some
            (quote (lambda (p) (and (not (r20-rb05:same-axis theta (nth 4 p))) (r20-rb05:touches-area poly (cadr p)))))
            (r20-rb05:rb2:query (nth 2 candidate) index))
          (setq mixed (1+ mixed)))))
    (if
      reason
      (setq checks (cons poly checks))
      (progn
        (setq
          cutters
          (r20-rb05:protected-cutters
            box
            origin
            theta
            (r20-rb05:rb2:query (r20-rb05:rbtk:bounds (r20-rb05:world (r20-rb05:corners box) (list origin theta))) protected)))
        (if cutters (setq protected-count (1+ protected-count)))
        (foreach
          part
          (r20-rb05:rect-difference box cutters)
          (setq id (1+ id) clean (cons (r20-rb05:rectangle id part spec theta origin) clean))))))
  (setq clean (reverse clean) index (r20-rb05:rbtk:index clean) id 0)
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
      (r20-rb05:rb2:query (nth 2 candidate) index)
      (if
        (and (r20-rb05:same-axis theta (nth 4 hit)) (r20-rb05:higher hit candidate))
        (progn
          (setq part (r20-rb05:local-box (cadr hit) origin theta))
          (if
            (and (> (r20-rb05:overlap box part 0) 0.001) (> (r20-rb05:overlap box part 1) 0.001))
            (setq cutters (cons part cutters))))))
    (if cutters (setq cut-count (1+ cut-count)))
    (foreach
      part
      (r20-rb05:rect-difference box cutters)
      (setq id (1+ id) result (cons (r20-rb05:rectangle id part spec theta origin) result))))
  (setq clean (r20-rb05:join-results (reverse result)))
  (list
    clean
    (reverse checks)
    cut-count
    (list tilted protected-count mixed)
    (- (length result) (length clean))
    fallback))

(defun
  r20-rb05:read-grid
  (window settings / ss i data values poly bounds rows key previous entry unique)
  (setq
    ss
    (r20-rbwf:ssget
      "_X"
      (quote ((0 . "LWPOLYLINE") (8 . "RBCELL-DEMAND,RBCELL-CHECK") (410 . "Model") (-3 ("RBCELL")))))
    i
    0)
  (repeat
    (if ss (sslength ss) 0)
    (setq data (r20-rbwf:entget (ssname ss i) (quote ("RBCELL"))) i (1+ i))
    (if
      (and
        (setq values (r20-rb05:record data))
        (equal (nth 2 values) (r20-rb05:rb2:g (quote spacing) settings) 1e-08)
        (equal (strcase (nth 4 values)) (strcase (r20-rb05:rb2:g (quote text-layer) settings)))
        (r20-rb05:rbtk:xy data)
        (or (null (assoc 38 data)) (equal (cdr (assoc 38 data)) 0.0 1e-07))
        (= 1 (logand 1 (cdr (assoc 70 data))))
        (not (vl-some (quote (lambda (p) (and (= (car p) 42) (/= (cdr p) 0.0)))) data))
        (setq poly (mapcar (quote cdr) (vl-remove-if-not (quote (lambda (p) (= (car p) 10))) data)))
        (>= (length poly) 3)
        (vl-every (quote (lambda (p) (r20-rb05:inside-window (list nil nil p) window))) poly))
      (setq
        bounds
        (r20-rb05:rbtk:bounds poly)
        key
        (list
          (r20-rb05:rbtk:sorted poly)
          (r20-rb05:rbtk:angle-key (nth 3 values))
          (nth 1 values)
          (vl-symbol-name (car values)))
        rows
        (cons (list key poly bounds (nth 1 values) (nth 3 values) (car values)) rows))))
  (foreach
    entry
    (vl-sort rows (quote (lambda (a b) (r20-rb05:rbtk:less (car a) (car b)))))
    (if (not (equal (car entry) previous)) (setq previous (car entry) unique (cons entry unique))))
  (reverse unique))

(defun
  r20-rb05:subtract-covers
  (poly hits / pairs)
  (setq pairs (mapcar (quote (lambda (p) (list (nth 2 p) (cadr p)))) hits))
  (r20-rb05:outside-caps (list poly) pairs))

(defun
  r20-rb05:audit-input
  (grid rows caps / grid-index entries i row poly zone theta demand item hit pending fallback good source)
  (setq i 0 fallback 0)
  (foreach item grid (setq i (1+ i) entries (cons (cons i (cdr item)) entries)))
  (setq grid-index (r20-rb05:rbtk:index entries))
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
      (r20-rb05:outside-caps (mapcar (quote (lambda (p) (r20-rb05:world p (car row)))) (cadr zone)) caps))
    (foreach
      poly
      source
      (setq
        hit
        (vl-remove-if-not
          (quote (lambda (p) (r20-rb05:same-axis theta (nth 4 p))))
          (r20-rb05:rb2:query (r20-rb05:rbtk:bounds poly) grid-index)))
      (foreach
        poly
        (r20-rb05:subtract-covers poly hit)
        (if
          (> (r20-rb05:area poly) 0.01)
          (setq
            fallback
            (1+ fallback)
            good
            (cons (list nil poly (r20-rb05:rbtk:bounds poly) demand theta (quote demand)) good))))))
  (list good (reverse pending) fallback))

(defun
  r20-rb05:missing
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
  (setq cover (r20-rb05:rbtk:index rectangles) prior (r20-rb05:rbtk:index baseline) new-area 0.0 old-area 0.0)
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
              (r20-rb05:same-axis theta (nth 4 p))
              (>= (+ 1e-07 (apply (quote r20-rb05:rbtk:bar-area) (nth 3 p))) demand))))
        (r20-rb05:rb2:query (nth 2 item) cover)))
    (setq insufficient (r20-rb05:subtract-covers (cadr item) hit))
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
                  (r20-rb05:same-axis theta (nth 4 p))
                  (>= (+ 1e-07 (apply (quote r20-rb05:rbtk:bar-area) (nth 3 p))) demand))))
            (r20-rb05:rb2:query (nth 2 item) prior)))
        (foreach
          poly
          insufficient
          (if
            (> (r20-rb05:area poly) 0.01)
            (progn
              (setq
                extra
                (max
                  0.0
                  (min
                    (r20-rb05:area poly)
                    (-
                      (r20-rb05:area poly)
                      (apply (quote +) (mapcar (quote r20-rb05:area) (r20-rb05:subtract-covers poly previous))))))
                new-area
                (+ new-area extra)
                old-area
                (+ old-area (- (r20-rb05:area poly) extra))
                misses
                (cons poly misses))))))))
  (list (reverse misses) old-area new-area))

(defun
  r20-rb05:unplaced-marks
  (window layer / ss i data center out)
  (setq ss (r20-rbwf:ssget "_X" (quote ((0 . "CIRCLE") (8 . "RBCELL-CHECK") (410 . "Model") (-3 ("RBCELL"))))) i 0)
  (repeat
    (if ss (sslength ss) 0)
    (setq data (r20-rbwf:entget (ssname ss i) (quote ("RBCELL"))) i (1+ i) center (cdr (assoc 10 data)))
    (if
      (and
        (equal (cdr (assoc 1000 (cdadr (assoc -3 data)))) "CELL-AUDIT-1")
        (r20-rb05:inside-window (list nil nil (list (car center) (cadr center))) window))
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
  r20-rb05:verify
  (grid rows rectangles caps baseline / input coverage)
  (setq input (r20-rb05:audit-input grid rows caps) coverage (r20-rb05:missing (car input) rectangles baseline))
  (append (cons (car coverage) (cdr input)) (cdr coverage)))

(defun
  r20-rb05:line
  (layer color a b)
  (list
    (quote (0 . "LINE"))
    (quote (100 . "AcDbEntity"))
    (cons 8 layer)
    (cons 62 color)
    (quote (100 . "AcDbLine"))
    (cons 10 (append a (quote (0.0))))
    (cons 11 (append b (quote (0.0))))))

(defun
  r20-rb05:arrow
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
  r20-rb05:text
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
      (cons 41 (r20-rb05:rb4a:width style))
      (cons 50 theta)))
  (if centered (append data (list (quote (72 . 1)) (cons 11 (append point (quote (0.0)))))) data))

(defun
  r20-rb05:bar-label
  (layer color anchor height label theta style / record out item)
  (setq record (list "text" layer color anchor height label theta 0))
  (if
    (= *r20-rb05-symbol-mode* "TSSD")
    (list (r20-rb05:text layer color anchor height label theta style t))
    (progn
      (foreach
        item
        (r20-rb05:rb4a:label record style)
        (setq
          out
          (cons
            (cond
              ((= (car item) "text") (r20-rb05:text layer color (nth 3 item) height (nth 5 item) theta style nil))
              ((= (car item) "line") (r20-rb05:line layer color (car (nth 3 item)) (cadr (nth 3 item))))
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
  r20-rb05:sketch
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
    (r20-rb05:rbtk:world-point (list x y) origin theta)
    a
    (r20-rb05:rbtk:world-point (list l y) origin theta)
    z
    (r20-rb05:rbtk:world-point (list r y) origin theta)
    depth
    (min 200.0 (* 0.2 across) (* 0.2 net-length))
    width
    (min 50.0 (* 0.14 (min net-length across)))
    readable
    (r20-rb05:rbtk:readable theta)
    side
    (+ readable (/ pi 2.0))
    c
    (r20-rb05:rbtk:world-point (list x b) origin theta)
    d
    (r20-rb05:rbtk:world-point (list x top) origin theta)
    label
    (strcat "附加" face ": %%132" (itoa (car (nth 3 rect))) "@" (rtos (cadr (nth 3 rect)) 2 2))
    length-label
    (rtos net-length 2 0)
    label-box
    (r20-rb05:rb4a:textbox (if (= *r20-rb05-symbol-mode* "TSSD") label (vl-string-subst "OO" "%%132" label)) 1.0 style)
    size
    (min 150.0 (/ (* 0.65 net-length) (- (caadr label-box) (caar label-box))) (* 0.2 across))
    layer-data
    (list
      (r20-rb05:frame (cadr rect) range-layer)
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
        (r20-rb05:rb4a:textbox length-label (* 0.85 size) style)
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
          (r20-rb05:line layer 2 c d)
          (r20-rb05:arrow layer 2 c (- theta (/ pi 2.0)) depth)
          (r20-rb05:arrow layer 2 d (+ theta (/ pi 2.0)) depth)
          (r20-rb05:line layer 3 dim-a dim-left)
          (r20-rb05:line layer 3 dim-right dim-b)
          (r20-rb05:line layer 3 a (polar dim-a (+ side pi) (* 0.3 size)))
          (r20-rb05:line layer 3 z (polar dim-b (+ side pi) (* 0.3 size)))
          (r20-rb05:arrow layer 3 dim-a (+ theta pi) dim-depth)
          (r20-rb05:arrow layer 3 dim-b theta dim-depth)
          (list
            (quote (0 . "CIRCLE"))
            (quote (100 . "AcDbEntity"))
            (cons 8 layer)
            (quote (62 . 2))
            (quote (100 . "AcDbCircle"))
            (cons 10 (append center (quote (0.0))))
            (cons 40 (min (* 0.62 size) (* 0.1 across))))
          (r20-rb05:text layer 7 dim-mid (* 0.85 size) length-label 0.0 style t))
        (r20-rb05:bar-label layer color label-point size label readable style)))
    layer-data))

(defun
  r20-rb05:made
  (/ ss i data entities)
  (setq ss (r20-rbwf:ssget "_X" (quote ((8 . "RB05-*") (410 . "Model") (-3 ("RB05"))))) i 0)
  (repeat
    (if ss (sslength ss) 0)
    (setq data (ssname ss i) i (1+ i))
    (if
      (equal (cdr (assoc 1000 (cdadr (assoc -3 (r20-rbwf:entget data (quote ("RB05"))))))) "STEP05-1")
      (setq entities (cons data entities))))
  entities)

(defun
  r20-rbwf05:entry
  (/
    *error*
    *r20-rb05-rbtk-last-error*
    *r20-rb05-symbol-mode*
    *r20-rb05-recovery-window*
    handoff
    a
    b
    window
    caps
    selected
    rows
    aligned
    combined
    result
    rectangles
    grid
    audit
    direction
    axis
    face
    color
    layer
    range-layer
    check-layer
    gap-layer
    style
    geometry
    p
    box
    old
    sketch
    thin
    reasons
    candidates
    protected
    input
    coverage
    unplaced)
  (defun
    *error*
    (message) (setq *r20-rbwf-last-error* message)
    (princ (strcat "\n05停止：" (if *r20-rb05-rbtk-last-error* *r20-rb05-rbtk-last-error* message)))
    (princ))
  (r20-rb05:rbt:need (> (getvar "CVPORT") 1) "请在模型空间使用。")
  (setq handoff (r20-rb05:handoff-read))
  (if (null handoff) (setq handoff (r20-rb05:handoff-memory *r20-rbmerge-handoff*)))
  (r20-rb05:rbt:need handoff "本图没有可读取的03数据，请先运行新版RBMERGE。")
  (setq a (r20-rbwf:getpoint "\n框选与04.1相同的范围，第一个角点："))
  (r20-rb05:rbt:need a "已取消。")
  (setq b (r20-rbwf:getcorner a "\n对角点："))
  (r20-rb05:rbt:need b "已取消。")
  (setq window (r20-rb05:rbtk:bounds (list a b)))
  (r20-rb05:rbt:need (> (r20-rb05:box-area window) 0.0) "请框出有面积的范围。")
  (setq caps (r20-rb05:read-caps window) selected (r20-rb05:plan handoff window caps) rows (car selected))
  (r20-rb05:rbt:need (= (cadr selected) 0) "选框切到了03分区，请完整框住要处理的分区。")
  (r20-rb05:rbt:need rows "框内没有完整的03分区。")
  (setq direction (cadaar rows) axis (if (>= (abs (cos direction)) (abs (sin direction))) "X" "Y"))
  (initget "X Y")
  (if (setq a (r20-rbwf:getkword (strcat "\n本次计算书筋向 [X红/Y绿] <" axis ">："))) (setq axis a))
  (initget "B T")
  (setq face (r20-rbwf:getkword "\n标注板面 [B底/T顶] <B>："))
  (if (null face) (setq face "B"))
  (setq
    color
    (if (= axis "X") 1 3)
    layer
    (strcat "RB05-" axis "-" face)
    range-layer
    (strcat layer "-RANGE")
    check-layer
    (strcat layer "-CHECK")
    gap-layer
    (strcat layer "-GAP")
    box
    (r20-rb05:rbtk:bounds (mapcar (quote (lambda (point) (trans point 1 0))) (r20-rb05:corners window))))
  (foreach
    p
    (r20-rb05:made)
    (setq p (r20-rbwf:entget p nil))
    (if
      (and
        (member (cdr (assoc 8 p)) (list range-layer check-layer gap-layer))
        (= (cdr (assoc 0 p)) "LWPOLYLINE")
        (r20-rb05:rbt:bounds-overlap
          box
          (r20-rb05:rbtk:bounds (mapcar (quote cdr) (vl-remove-if-not (quote (lambda (v) (= (car v) 10))) p)))))
      (setq old t)))
  (r20-rb05:rbt:need (not old) "选区已有同筋向同板面的05结果，请先用RBOVERLAPCLEAR清除。")
  (princ "\n正在整理同向交叠并复查原网格。")
  (setq
    *r20-rb05-recovery-window*
    window
    aligned
    (r20-rb05:align rows window caps)
    combined
    (r20-rb05:coalesce (car aligned) window caps)
    candidates
    (r20-rb05:candidates (car aligned) (car combined))
    protected
    (r20-rb05:protected rows caps)
    result
    (r20-rb05:resolve candidates protected)
    grid
    (r20-rb05:read-grid window (cadr handoff))
    input
    (r20-rb05:audit-input grid rows (mapcar (quote (lambda (p) (list (r20-rb05:rbtk:bounds p) p))) caps))
    rectangles
    (car result)
    coverage
    (r20-rb05:missing (car input) rectangles candidates)
    audit
    (append (cons (car coverage) (cdr input)) (cdr coverage))
    style
    (if rectangles (r20-rb05:font nil)))
  (r20-rb05:rbt:need
    (and
      (r20-rb05:rbtio:ensure-layer layer color)
      (r20-rb05:rbtio:ensure-layer range-layer color)
      (r20-rb05:rbtio:ensure-layer check-layer 30)
      (r20-rb05:rbtio:ensure-layer gap-layer 30))
    "无法建立05图层。")
  (setq thin 0)
  (foreach
    p
    rectangles
    (setq sketch (r20-rb05:sketch p layer range-layer color face style) geometry (append sketch geometry))
    (if (= (length sketch) 2) (setq thin (1+ thin))))
  (foreach p (append (cadr result) (cadr audit)) (setq geometry (cons (r20-rb05:frame p check-layer) geometry)))
  (foreach p (car audit) (setq geometry (cons (r20-rb05:frame p gap-layer) geometry)))
  (setq unplaced (r20-rb05:unplaced-marks window check-layer) geometry (append unplaced geometry))
  (if geometry (r20-rb05:draw geometry))
  (setq reasons (nth 3 result))
  (princ
    (strcat
      "\n05生成 "
      (itoa (length rectangles))
      " 块，裁切 "
      (itoa (nth 2 result))
      " 块，同规格共边合并减少 "
      (itoa (nth 4 result))
      " 块。"))
  (princ (strcat "\n承台或内孔局部裁切 " (itoa (cadr reasons)) " 个候选框。"))
  (princ
    (strcat
      "\n橙框待核：斜框 "
      (itoa (car reasons))
      "，异向交叠 "
      (itoa (nth 2 reasons))
      "，覆盖不足 "
      (itoa (length (car audit)))
      " 片，逐格超限或方向冲突 "
      (itoa (length (cadr audit)))
      " 片。"))
  (if (> (nth 5 result) 0) (princ (strcat "\n斜框已按原筋向重整为候选 " (itoa (nth 5 result)) " 个。")))
  (if unplaced (princ (strcat "\n01未能落格 " (itoa (length unplaced)) " 处，已保留橙圈。")))
  (if
    (or unplaced (car audit) (cadr audit) (cadr result) (> (nth 2 audit) 0))
    (princ "\n05结果仍有待核项，请按橙框和命令栏核对。")
    (princ "\n05覆盖复核通过。"))
  (if
    (car audit)
    (princ
      (strcat
        "\n覆盖不足面积（m2）：04.1候选未覆盖 "
        (rtos (/ (nth 3 audit) 1000000.0) 2 4)
        "，05转为待核或裁后减少 "
        (rtos (/ (nth 4 audit) 1000000.0) 2 4)
        "。")))
  (if (> thin 0) (princ (strcat "\n" (itoa thin) " 个过窄余块仅显示范围和筋线，请放大查看。")))
  (if (null rectangles) (princ "\n本次没有可自动绘筋的矩形。可关掉04.1青框图层，查看05橙框。"))
  (if (> (nth 2 audit) 0) (princ (strcat "\n" (itoa (nth 2 audit)) " 片缺少逐格数据，按03分区最高需求复核。")))
  (princ "\n白字为矩形内筋向净长（mm）。RBOVERLAPCLEAR清除05预览。")
  (princ))

(defun
  r20-rb06:adjacency
  (records / id record zone piece atoms index a b links)
  (setq id 0)
  (foreach
    record
    records
    (setq zone (car record))
    (foreach
      piece
      (cadr zone)
      (setq id (1+ id) atoms (cons (list id piece (r20-rb06:rbtk:bounds piece) (car zone) (cadr record)) atoms))))
  (setq index (r20-rb06:rbtk:index atoms))
  (foreach
    a
    atoms
    (foreach
      b
      (r20-rb06:rb2:query (r20-rb06:near (nth 2 a)) index)
      (if
        (and
          (> (car b) (car a))
          (/= (nth 3 a) (nth 3 b))
          (equal (nth 4 a) (nth 4 b))
          (r20-rb06:edge-touch (cadr a) (cadr b)))
        (setq links (cons (list (nth 3 a) (nth 3 b)) (cons (list (nth 3 b) (nth 3 a)) links))))))
  (r20-rb06:rbtk:relations links))

(defun
  r20-rb06:align
  (rows window caps / row family record leaf poly world entries id protected index updated new-box out count)
  (setq id 0 count 0)
  (foreach
    row
    rows
    (setq family (car row) record (cadr row))
    (foreach
      poly
      (nth 2 record)
      (if (< (r20-rb06:rbtk:area poly) 0.0) (setq caps (cons (r20-rb06:world poly family) caps))))
    (foreach
      leaf
      (caddr row)
      (if
        (null (nth 5 leaf))
        (setq
          world
          (r20-rb06:world (r20-rb06:corners (car leaf)) family)
          id
          (1+ id)
          entries
          (cons (list id world (r20-rb06:rbtk:bounds world) (cadr record) (r20-rb06:rbtk:angle-key (cadr family))) entries)))))
  (setq index (r20-rb06:rbtk:index entries) protected (r20-rb06:polygon-index caps))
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
          (setq new-box (r20-rb06:align-box (car leaf) family (cadr record) window index protected)))
        (setq leaf (cons new-box (cdr leaf)) count (1+ count)))
      (setq updated (cons leaf updated)))
    (setq out (cons (append (list family record (reverse updated)) (cdddr row)) out)))
  (list (reverse out) count))

(defun
  r20-rb06:align-box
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
    (r20-rb06:world (r20-rb06:corners box) family)
    bound
    (r20-rb06:rbtk:bounds world)
    max-extension
    (min 500.0 (* 0.25 (r20-rb06:span box 0))))
  (foreach
    entry
    (r20-rb06:rb2:query (mapcar (quote +) bound (quote (-50.0 -50.0 50.0 50.0))) index)
    (if
      (and
        (equal spec (nth 3 entry))
        (= (r20-rb06:rbtk:angle-key (cadr family)) (nth 4 entry))
        (setq peer (r20-rb06:rbtk:bounds (r20-rb06:rbtk:local-points (cadr entry) (car family) (cadr family))))
        (r20-rb06:alignable box peer))
      (foreach
        end
        (quote (0 2))
        (setq
          opposite
          (- 2 end)
          distance-along
          (* (if (= end 0) -1.0 1.0) (- (nth end peer) (nth end box)))
          close-end
          (max 30.0 (min 75.0 (* 0.08 (min (r20-rb06:span box 0) (r20-rb06:span peer 0))))))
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
              (r20-rb06:clear-extension proposal family window protected)
              (setq best proposal best-distance distance-along)))))))
  best)

(defun
  r20-rb06:alignable
  (box peer / width shared-length side)
  (setq
    width
    (min (r20-rb06:span box 1) (r20-rb06:span peer 1))
    shared-length
    (min (r20-rb06:span box 0) (r20-rb06:span peer 0))
    side
    (min (abs (- (cadr box) (nth 3 peer))) (abs (- (nth 3 box) (cadr peer)))))
  (and (<= side (max 2.0 (min 50.0 (* 0.05 width)))) (>= (r20-rb06:overlap box peer 0) (* 0.7 shared-length))))

(defun
  r20-rb06:area
  (poly / origin)
  (if
    poly
    (progn
      (setq origin (car poly))
      (abs (r20-rb06:rbtk:area (mapcar (quote (lambda (pt) (mapcar (quote -) pt origin))) poly))))
    0.0))

(defun
  r20-rb06:around-holes
  (leaf points holes depth / pair)
  (cond
    ((<= (r20-rb06:hole-area (car leaf) holes) 1.0) (r20-rb06:decompose leaf points nil 3))
    ((and (> depth 0) (setq pair (r20-rb06:hole-split leaf holes)))
      (append
        (r20-rb06:around-holes (car pair) points holes (1- depth))
        (r20-rb06:around-holes (cadr pair) points holes (1- depth))))))

(defun
  r20-rb06:arrow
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
  r20-rb06:audit-input
  (grid rows caps / grid-index entries i row poly zone theta demand item hit pending fallback good source)
  (setq i 0 fallback 0)
  (foreach item grid (setq i (1+ i) entries (cons (cons i (cdr item)) entries)))
  (setq grid-index (r20-rb06:rbtk:index entries))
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
      (r20-rb06:outside-caps (mapcar (quote (lambda (p) (r20-rb06:world p (car row)))) (cadr zone)) caps))
    (foreach
      poly
      source
      (setq
        hit
        (vl-remove-if-not
          (quote (lambda (p) (r20-rb06:same-axis theta (nth 4 p))))
          (r20-rb06:rb2:query (r20-rb06:rbtk:bounds poly) grid-index)))
      (foreach
        poly
        (r20-rb06:subtract-covers poly hit)
        (if
          (> (r20-rb06:area poly) 0.01)
          (setq
            fallback
            (1+ fallback)
            good
            (cons (list nil poly (r20-rb06:rbtk:bounds poly) demand theta (quote demand)) good))))))
  (list good (reverse pending) fallback))

(defun
  r20-rb06:band-box
  (axis fixed span)
  (if
    (= axis 0)
    (list (car span) (car fixed) (cadr span) (cadr fixed))
    (list (car fixed) (car span) (cadr fixed) (cadr span))))

(defun
  r20-rb06:bar-label
  (layer color anchor height label theta style / record out item)
  (setq record (list "text" layer color anchor height label theta 0))
  (if
    (= *r20-rb06-symbol-mode* "TSSD")
    (list (r20-rb06:text layer color anchor height label theta style t))
    (progn
      (foreach
        item
        (r20-rb06:rb4a:label record style)
        (setq
          out
          (cons
            (cond
              ((= (car item) "text") (r20-rb06:text layer color (nth 3 item) height (nth 5 item) theta style nil))
              ((= (car item) "line") (r20-rb06:line layer color (car (nth 3 item)) (cadr (nth 3 item))))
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
  r20-rb06:best-cut
  (leaf axis points holes / box old-area old-hole cut pair x y saving hole-a hole-b score best best-score)
  (setq box (car leaf) old-area (r20-rb06:box-area box) old-hole (r20-rb06:hole-area box holes))
  (foreach
    cut
    (r20-rb06:cuts box axis points holes)
    (if
      (setq pair (r20-rb06:split leaf axis cut))
      (progn
        (setq
          x
          (car pair)
          y
          (cadr pair)
          saving
          (- old-area (r20-rb06:box-area (car x)) (r20-rb06:box-area (car y)))
          hole-a
          (r20-rb06:hole-area (car x) holes)
          hole-b
          (r20-rb06:hole-area (car y) holes))
        (if
          (and
            (r20-rb06:complete-split leaf pair)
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

(defun r20-rb06:box-area (box) (* (r20-rb06:span box 0) (r20-rb06:span box 1)))

(defun
  r20-rb06:candidate-adjacency
  (records / index record zone a b links along across)
  (setq index (r20-rb06:rbtk:index (mapcar (quote (lambda (r) (list (caar r) (cadr r) (nth 2 (car r))))) records)))
  (foreach
    record
    records
    (setq zone (car record) a (nth 2 zone))
    (foreach
      b
      (r20-rb06:rb2:query (mapcar (quote +) a (quote (-1.01 -1.01 1.01 1.01))) index)
      (if
        (and (> (car b) (car zone)) (equal (cadr b) (cadr record)))
        (progn
          (setq along (r20-rb06:overlap a (nth 2 b) 0) across (r20-rb06:overlap a (nth 2 b) 1))
          (if
            (or (and (> along 1.0) (>= across -1.0)) (and (> across 1.0) (>= along -1.0)))
            (setq links (cons (list (car zone) (car b)) (cons (list (car b) (car zone)) links))))))))
  (r20-rb06:rbtk:relations links))

(defun
  r20-rb06:candidate-groups
  (records / index neighbors limit used seed id front member-id group peer result)
  (if
    records
    (progn
      (setq
        index
        (r20-rb06:rbtk:map (mapcar (quote (lambda (record) (cons (caar record) record))) records))
        neighbors
        (r20-rb06:candidate-adjacency records)
        limit
        (apply (quote max) (mapcar (quote caar) records)))
      (foreach
        seed
        records
        (setq id (caar seed))
        (if
          (not (r20-rb06:visited id 1 limit used))
          (progn
            (setq front (list id) used (r20-rb06:visit id 1 limit used) group nil)
            (while
              front
              (setq member-id (car front) front (cdr front) group (cons (r20-rb06:rbtk:get member-id index) group))
              (foreach
                peer
                (r20-rb06:rbtk:get member-id neighbors)
                (if
                  (not (r20-rb06:visited peer 1 limit used))
                  (setq used (r20-rb06:visit peer 1 limit used) front (cons peer front)))))
            (setq result (cons (reverse group) result)))))
      (reverse result))))

(defun
  r20-rb06:candidates
  (rows changes / id row family leaf choice frame poly out)
  (setq id 0)
  (foreach
    row
    rows
    (setq family (car row))
    (foreach
      leaf
      (caddr row)
      (setq id (1+ id) choice (r20-rb06:rbtk:get id changes))
      (if
        (not (eq choice (quote skip)))
        (progn
          (if choice (setq leaf choice))
          (setq
            frame
            (if (nth 5 leaf) (nth 5 leaf) family)
            poly
            (r20-rb06:world (r20-rb06:corners (car leaf)) frame)
            out
            (cons
              (list
                id
                poly
                (r20-rb06:rbtk:bounds poly)
                (cadr (cadr row))
                (cadr family)
                (if (null (nth 5 leaf)) (car leaf))
                (car family))
              out))))))
  (reverse out))

(defun
  r20-rb06:clear-extension
  (box family window protected / world bounds)
  (setq world (r20-rb06:world (r20-rb06:corners box) family) bounds (r20-rb06:rbtk:bounds world))
  (and
    (vl-every (quote (lambda (point) (r20-rb06:inside-window (list nil nil point) window))) world)
    (not
      (vl-some
        (quote (lambda (hit) (> (r20-rb06:area (r20-rb06:rbt:intersection (cadr hit) world)) 1.0)))
        (r20-rb06:rb2:query bounds protected)))))

(defun
  r20-rb06:coalesce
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
    (setq family (car row) record (cadr row) key (r20-rb06:rbtk:angle-key (cadr family)))
    (foreach
      poly
      (nth 2 record)
      (if (< (r20-rb06:rbtk:area poly) 0.0) (setq caps (cons (r20-rb06:world poly family) caps))))
    (foreach
      leaf
      (caddr row)
      (setq id (1+ id))
      (if
        (and (null (nth 4 leaf)) (null (nth 5 leaf)) (null (nth 6 leaf)))
        (setq
          world
          (r20-rb06:world (r20-rb06:corners (car leaf)) family)
          pairs
          (cons (list key (list id world (cadr record) family)) pairs)))))
  (setq
    index
    (r20-rb06:rbtk:relations pairs)
    keys
    (r20-rb06:rbtk:sorted (mapcar (quote car) pairs))
    caps
    (r20-rb06:polygon-index caps))
  (foreach
    key
    keys
    (setq members nil frame (cadr (nth 3 (car (r20-rb06:rbtk:get key index)))))
    (foreach
      entry
      (r20-rb06:rbtk:get key index)
      (setq
        bounds
        (r20-rb06:rbtk:bounds (r20-rb06:rbtk:local-points (cadr entry) (quote (0.0 0.0)) frame))
        members
        (cons (list (list (car entry) nil bounds) (nth 2 entry) nil (nth 3 entry)) members)))
    (foreach
      group
      (r20-rb06:candidate-groups members)
      (if
        (setq bounds (r20-rb06:compact-box group frame window caps))
        (progn
          (setq joined (+ joined (1- (length group))) changes (cons (cons (caaar group) bounds) changes))
          (foreach entry (cdr group) (setq changes (cons (cons (caar entry) (quote skip)) changes)))))))
  (list (r20-rb06:rbtk:map changes) joined))

(defun
  r20-rb06:compact-box
  (group angle window protected / record bounds boxes occupied family world box)
  (if
    (and (cdr group) (<= (length group) 48))
    (progn
      (foreach
        record
        group
        (setq box (nth 2 (car record)) boxes (cons box boxes) bounds (r20-rb06:rbtk:box-union bounds box)))
      (setq occupied (r20-rb06:union-area boxes))
      (if
        (and (> occupied 0.01) (<= (r20-rb06:box-area bounds) (* 1.28 occupied)))
        (progn
          (setq
            family
            (nth 3 (car group))
            world
            (r20-rb06:world (r20-rb06:corners bounds) (list (quote (0.0 0.0)) angle))
            box
            (r20-rb06:rbtk:bounds (r20-rb06:rbtk:local-points world (car family) (cadr family))))
          (if
            (r20-rb06:clear-extension box family window protected)
            (list box nil occupied (> (r20-rb06:box-area bounds) (* 1.15 occupied)))))))))

(defun
  r20-rb06:complete-split
  (leaf pair)
  (<= (abs (- (+ (nth 2 (car pair)) (nth 2 (cadr pair))) (nth 2 leaf))) (max 1.0 (* 1e-07 (nth 2 leaf)))))

(defun
  r20-rb06:contains-box
  (outer inner)
  (and
    (<= (car outer) (+ (car inner) 0.001))
    (<= (cadr outer) (+ (cadr inner) 0.001))
    (>= (nth 2 outer) (- (nth 2 inner) 0.001))
    (>= (nth 3 outer) (- (nth 3 inner) 0.001))))

(defun
  r20-rb06:corners
  (box)
  (list
    (list (car box) (cadr box))
    (list (nth 2 box) (cadr box))
    (list (nth 2 box) (nth 3 box))
    (list (car box) (nth 3 box))))

(defun
  r20-rb06:cover-remainder
  (source candidates holes / polygon leaf id record group pieces group-leaf covers part out)
  (setq id 0)
  (foreach
    polygon
    (r20-rb06:uncovered source candidates)
    (if
      (setq leaf (r20-rb06:leaf (list polygon)))
      (progn
        (setq
          id
          (1+ id)
          record
          (cons (list (list id (cadr leaf) (car leaf) (nth 2 leaf)) (quote (0 0.0)) nil) record)))))
  (foreach
    group
    (r20-rb06:groups record)
    (setq
      pieces
      (mapcar (quote (lambda (entry) (caadr (car entry)))) group)
      group-leaf
      (r20-rb06:leaf pieces)
      covers
      (if
        (<= (r20-rb06:box-area (car group-leaf)) (* 2.5 (nth 2 group-leaf)))
        (list group-leaf)
        (r20-rb06:decompose group-leaf (apply (quote append) pieces) nil 2)))
    (foreach
      part
      covers
      (setq out (cons (list (car part) (cadr part) (nth 2 part) t (> (r20-rb06:hole-area (car part) holes) 1.0)) out))))
  (setq covers (append candidates (reverse out)))
  (foreach
    polygon
    (r20-rb06:uncovered source covers)
    (if
      (setq leaf (r20-rb06:leaf (list polygon)))
      (setq covers (cons (append leaf (list t (> (r20-rb06:hole-area (car leaf) holes) 1.0))) covers))))
  covers)

(defun
  r20-rb06:cut-intervals
  (left right spans / at end out span)
  (setq at left)
  (foreach
    span
    (vl-sort spans (quote r20-rb06:rbtk:less))
    (setq end (min right (car span)))
    (if (> (- end at) 0.001) (setq out (cons (list at end) out)))
    (setq at (max at (cadr span))))
  (if (> (- right at) 0.001) (setq out (cons (list at right) out)))
  (reverse out))

(defun
  r20-rb06:cuts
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
  r20-rb06:decompose
  (leaf points holes depth / result)
  (if (setq result (r20-rb06:search leaf points holes depth nil)) result (r20-rb06:search leaf points holes depth t)))

(defun
  r20-rb06:descend
  (candidate points holes depth relaxed / a b)
  (if
    (and
      candidate
      (setq a (r20-rb06:search (car candidate) points holes (1- depth) relaxed))
      (setq b (r20-rb06:search (cadr candidate) points holes (1- depth) relaxed)))
    (append a b)))

(defun
  r20-rb06:draw
  (geometry / data made attempt)
  (r20-rb06:rbt:need (or (r20-rbwf:tblsearch "APPID" "RB06") (regapp "RB06")) "无法注册05标记。")
  (setq
    attempt
    (vl-catch-all-apply
      (quote
        (lambda
          ()
          (foreach
            data
            geometry
            (r20-rb06:rbt:need (r20-rbwf:entmake (append data (quote ((-3 ("RB06" (1000 . "STEP06-1"))))))) "无法写入06预览。")
            (setq made (cons (entlast) made)))))
      nil))
  (if
    (vl-catch-all-error-p attempt)
    (progn (foreach data made (entdel data)) (r20-rb06:rbt:need nil "06预览写入失败，已撤回本次图元。"))))

(defun
  r20-rb06:edge-touch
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
          (<= (abs (r20-rb06:rbtk:cross p q u)) (* tol (distance p q)))
          (<= (abs (r20-rb06:rbtk:cross p q v)) (* tol (distance p q))))
        (setq shared t))))
  shared)

(defun
  r20-rb06:fold-strips
  (strips / groups key previous block bounds out)
  (setq groups (r20-rb06:rbtk:relations (mapcar (quote (lambda (b) (list (list (car b) (nth 2 b)) b))) strips)))
  (foreach
    key
    (r20-rb06:rbtk:sorted (mapcar (quote (lambda (b) (list (car b) (nth 2 b)))) strips))
    (if
      (not (equal key previous))
      (progn
        (setq bounds nil previous key)
        (foreach
          block
          (r20-rb06:rbtk:get key groups)
          (if
            (and bounds (equal (nth 3 bounds) (cadr block) 0.001))
            (setq bounds (list (car bounds) (cadr bounds) (nth 2 bounds) (nth 3 block)))
            (progn (if bounds (setq out (cons bounds out))) (setq bounds block))))
        (if bounds (setq out (cons bounds out))))))
  (reverse out))

(defun
  r20-rb06:font
  (requested / small big font style)
  (setq small (findfile "tssdeng.shx") big (findfile "tssdchn.shx"))
  (if (null big) (setq big (findfile "gbcbig.shx")))
  (if
    (and small big)
    (progn
      (setq *r20-rb06-symbol-mode* "TSSD")
      (r20-rb06:rb4a:style
        "RB06-REBAR-TSSD"
        (strcat (vl-filename-base small) (vl-filename-extension small))
        (strcat (vl-filename-base big) (vl-filename-extension big))
        0.7))
    (progn
      (setq font (findfile (strcat (getenv "WINDIR") "/Fonts/simfang.ttf")))
      (if (null font) (setq font (findfile (strcat (getenv "WINDIR") "/Fonts/simsun.ttc"))))
      (r20-rb06:rbt:need font "未找到可显示中文的系统字体，未生成；请检查Windows仿宋或宋体。")
      (setq *r20-rb06-symbol-mode* "GEOMETRY")
      (princ "\n工程钢筋字体不齐：已采用系统中文字体，三级钢符号使用原生图形备用画法。")
      (r20-rb06:rb4a:style "RB06-REBAR-CN" font "" 0.7))))

(defun
  r20-rb06:frame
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
  r20-rb06:groups
  (records / index neighbors limit used seed id front member-id group peer result)
  (if
    records
    (progn
      (setq
        index
        (r20-rb06:rbtk:map (mapcar (quote (lambda (record) (cons (caar record) record))) records))
        neighbors
        (r20-rb06:adjacency records)
        limit
        (apply (quote max) (mapcar (quote caar) records)))
      (foreach
        seed
        records
        (setq id (caar seed))
        (if
          (not (r20-rb06:visited id 1 limit used))
          (progn
            (setq front (list id) used (r20-rb06:visit id 1 limit used) group nil)
            (while
              front
              (setq member-id (car front) front (cdr front) group (cons (r20-rb06:rbtk:get member-id index) group))
              (foreach
                peer
                (r20-rb06:rbtk:get member-id neighbors)
                (if
                  (not (r20-rb06:visited peer 1 limit used))
                  (setq used (r20-rb06:visit peer 1 limit used) front (cons peer front)))))
            (setq result (cons (reverse group) result)))))
      (reverse result))))

(defun
  r20-rb06:handoff-anchor
  (handle / en data)
  (if
    (and
      (eq (type handle) (quote str))
      (setq en (handent handle))
      (setq data (r20-rbwf:entget en (quote ("RBMERGE")))))
    (and (= (cdr (assoc 0 data)) "LWPOLYLINE") (equal (cdr (assoc 1000 (cdadr (assoc -3 data)))) "CELL-MERGE-1"))))

(defun
  r20-rb06:handoff-memory
  (handoff)
  (if (and (listp handoff) (>= (length handoff) 4) (r20-rb06:handoff-anchor (nth 3 handoff))) handoff))

(defun
  r20-rb06:handoff-read
  (/ data content handle value *r20-rb06-record-tail*)
  (if
    (setq data (r20-rbwf:dictsearch (namedobjdict) "RBMERGE_STEP3_V1"))
    (progn
      (setq content (member (quote (1 . "RBMERGE-STEP3-1")) data) handle (cdr (cadr content)))
      (if
        (and content (r20-rb06:handoff-anchor handle))
        (progn
          (setq *r20-rb06-record-tail* (cddr content) value (vl-catch-all-apply (quote r20-rb06:unpack) nil))
          (if
            (and
              (not (vl-catch-all-error-p value))
              (= (length value) 4)
              (null *r20-rb06-record-tail*)
              (numberp (cadr value))
              (> (cadr value) 0))
            (list
              (car value)
              (list (cons (quote spacing) (cadr value)) (cons (quote text-layer) (nth 2 value)))
              (nth 3 value)
              handle)))))))

(defun
  r20-rb06:higher
  (a b / aa bb)
  (setq aa (apply (quote r20-rb06:rbtk:bar-area) (nth 3 a)) bb (apply (quote r20-rb06:rbtk:bar-area) (nth 3 b)))
  (if (equal aa bb 1e-07) (< (car a) (car b)) (> aa bb)))

(defun
  r20-rb06:hole-area
  (box holes / hole area rectangle)
  (setq area 0.0)
  (foreach
    hole
    holes
    (if
      (r20-rb06:rbt:bounds-overlap box (car hole))
      (progn
        (if (null rectangle) (setq rectangle (r20-rb06:corners box)))
        (setq area (+ area (r20-rb06:area (r20-rb06:rbt:intersection (cadr hole) rectangle)))))))
  area)

(defun
  r20-rb06:hole-split
  (leaf holes / box hole axis cut parts left right safe best best-safe)
  (setq box (car leaf))
  (foreach
    hole
    holes
    (if
      (> (r20-rb06:hole-area box (list hole)) 1.0)
      (foreach
        axis
        (quote (1 0))
        (foreach
          cut
          (list (nth axis (car hole)) (nth (+ axis 2) (car hole)))
          (if
            (and
              (< (+ (nth axis box) 0.01) cut (- (nth (+ axis 2) box) 0.01))
              (setq parts (r20-rb06:split leaf axis cut))
              (r20-rb06:complete-split leaf parts))
            (progn
              (setq
                left
                (car parts)
                right
                (cadr parts)
                safe
                (+
                  (if (<= (r20-rb06:hole-area (car left) holes) 1.0) (nth 2 left) 0.0)
                  (if (<= (r20-rb06:hole-area (car right) holes) 1.0) (nth 2 right) 0.0)))
              (if (or (null best) (> safe best-safe)) (setq best parts best-safe safe))))))))
  best)

(defun
  r20-rb06:in-window
  (zone family box)
  (vl-every
    (quote
      (lambda
        (poly)
        (vl-every
          (quote
            (lambda
              (point)
              (r20-rb06:inside-window (list nil nil (r20-rb06:rbtk:world-point point (car family) (cadr family))) box)))
          poly)))
    (cadr zone)))

(defun r20-rb06:inside-window (number box) (r20-rb06:rbz:within (trans (append (nth 2 number) (quote (0.0))) 0 1) box))

(defun
  r20-rb06:join-bands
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
  (setq groups (r20-rb06:rbtk:relations entries))
  (foreach
    key
    (r20-rb06:rbtk:sorted (mapcar (quote car) entries))
    (if
      (not (equal prior key))
      (progn
        (setq prior key block nil)
        (foreach
          span
          (r20-rb06:rbtk:get key groups)
          (if
            (and block (equal (cadr block) (car span) 1e-07))
            (setq block (list (car block) (cadr span)))
            (progn (if block (setq out (cons (r20-rb06:band-box axis key block) out))) (setq block span))))
        (if block (setq out (cons (r20-rb06:band-box axis key block) out))))))
  out)

(defun
  r20-rb06:join-results
  (rectangles / entries rect key prior groups group first theta origin boxes count box poly out id)
  (setq id 0)
  (foreach
    rect
    rectangles
    (setq key (cons (r20-rb06:rbtk:angle-key (nth 4 rect)) (nth 3 rect)) entries (cons (list key rect) entries)))
  (setq groups (r20-rb06:rbtk:relations entries))
  (foreach
    key
    (r20-rb06:rbtk:sorted (mapcar (quote car) entries))
    (if
      (not (equal prior key))
      (progn
        (setq
          prior
          key
          group
          (r20-rb06:rbtk:get key groups)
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
                  (r20-rb06:shift-box (nth 5 item) (car (r20-rb06:rbtk:local-points (list (nth 6 item)) origin theta)))
                  nil)))
            group))
        (if
          (member nil boxes)
          (foreach rect group (setq id (1+ id) out (cons (cons id (cdr rect)) out)))
          (progn
            (setq count 0)
            (while
              (/= count (length boxes))
              (setq count (length boxes) boxes (r20-rb06:join-bands (r20-rb06:join-bands boxes 0) 1)))
            (foreach
              box
              boxes
              (setq
                id
                (1+ id)
                poly
                (r20-rb06:world (r20-rb06:corners box) (list origin theta))
                out
                (cons (list id poly (r20-rb06:rbtk:bounds poly) (nth 3 first) theta box origin) out))))))))
  (reverse out))

(defun
  r20-rb06:larger-first
  (a b / sa sb aa ab)
  (setq
    sa
    (cadr (cadr a))
    sb
    (cadr (cadr b))
    aa
    (apply (quote r20-rb06:rbtk:bar-area) sa)
    ab
    (apply (quote r20-rb06:rbtk:bar-area) sb))
  (if (= aa ab) (< (car (caadr a)) (car (caadr b))) (> aa ab)))

(defun
  r20-rb06:leaf
  (pieces / poly bounds area)
  (setq area 0.0)
  (foreach
    poly
    pieces
    (setq bounds (r20-rb06:rbtk:box-union bounds (r20-rb06:rbtk:bounds poly)) area (+ area (r20-rb06:area poly))))
  (if (> area 0.01) (list bounds pieces area)))

(defun
  r20-rb06:line
  (layer color a b)
  (list
    (quote (0 . "LINE"))
    (quote (100 . "AcDbEntity"))
    (cons 8 layer)
    (cons 62 color)
    (quote (100 . "AcDbLine"))
    (cons 10 (append a (quote (0.0))))
    (cons 11 (append b (quote (0.0))))))

(defun r20-rb06:local-box (poly origin theta) (r20-rb06:rbtk:bounds (r20-rb06:rbtk:local-points poly origin theta)))

(defun
  r20-rb06:local-caps
  (zone family index / world local poly entry caps)
  (setq world (r20-rb06:rbtk:bounds (r20-rb06:world (r20-rb06:corners (nth 2 zone)) family)))
  (foreach
    entry
    (r20-rb06:rb2:query world index)
    (setq poly (r20-rb06:rbtk:local-points (cadr entry) (car family) (cadr family)) local (r20-rb06:rbtk:bounds poly))
    (if (r20-rb06:rbt:bounds-overlap (nth 2 zone) local) (setq caps (cons (list local poly) caps))))
  caps)

(defun
  r20-rb06:local-patch
  (leaf loops holes / box minimum poly tail a b skew)
  (setq box (car leaf) minimum (min (r20-rb06:span box 0) (r20-rb06:span box 1)))
  (if
    (and
      (<= (length (cadr leaf)) 6)
      (<= (r20-rb06:box-area box) (* 2.5 (nth 2 leaf)))
      (<= (r20-rb06:hole-area box holes) 1.0))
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
  r20-rb06:made
  (/ ss i data entities)
  (setq ss (r20-rbwf:ssget "_X" (quote ((8 . "RB06-*") (410 . "Model") (-3 ("RB06"))))) i 0)
  (repeat
    (if ss (sslength ss) 0)
    (setq data (ssname ss i) i (1+ i))
    (if
      (equal (cdr (assoc 1000 (cdadr (assoc -3 (r20-rbwf:entget data (quote ("RB06"))))))) "STEP06-1")
      (setq entities (cons data entities))))
  entities)

(defun
  r20-rb06:missing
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
  (setq cover (r20-rb06:rbtk:index rectangles) prior (r20-rb06:rbtk:index baseline) new-area 0.0 old-area 0.0)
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
              (r20-rb06:same-axis theta (nth 4 p))
              (>= (+ 1e-07 (apply (quote r20-rb06:rbtk:bar-area) (nth 3 p))) demand))))
        (r20-rb06:rb2:query (nth 2 item) cover)))
    (setq insufficient (r20-rb06:subtract-covers (cadr item) hit))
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
                  (r20-rb06:same-axis theta (nth 4 p))
                  (>= (+ 1e-07 (apply (quote r20-rb06:rbtk:bar-area) (nth 3 p))) demand))))
            (r20-rb06:rb2:query (nth 2 item) prior)))
        (foreach
          poly
          insufficient
          (if
            (> (r20-rb06:area poly) 0.01)
            (progn
              (setq
                extra
                (max
                  0.0
                  (min
                    (r20-rb06:area poly)
                    (-
                      (r20-rb06:area poly)
                      (apply (quote +) (mapcar (quote r20-rb06:area) (r20-rb06:subtract-covers poly previous))))))
                new-area
                (+ new-area extra)
                old-area
                (+ old-area (- (r20-rb06:area poly) extra))
                misses
                (cons poly misses))))))))
  (list (reverse misses) old-area new-area))

(defun r20-rb06:near (box) (list (- (car box) 0.01) (- (cadr box) 0.01) (+ (nth 2 box) 0.01) (+ (nth 3 box) 0.01)))

(defun
  r20-rb06:notch-split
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
        (r20-rb06:box-area (car candidate))
        limit
        (* 0.95 original)
        tail
        (cons (last loop) (append loop (list (car loop)))))
      (while
        (cddr tail)
        (setq vertex (cadr tail))
        (if
          (< (r20-rb06:rbtk:cross (car tail) vertex (caddr tail)) -0.01)
          (foreach
            axis
            (quote (1 0))
            (setq cut (nth axis vertex))
            (if
              (and
                (not (member (list axis cut) tried))
                (setq pair (r20-rb06:split leaf axis cut))
                (r20-rb06:complete-split leaf pair)
                (<= (r20-rb06:hole-area (caar pair) holes) 1.0)
                (<= (r20-rb06:hole-area (caadr pair) holes) 1.0)
                (< (setq area (+ (r20-rb06:box-area (caar pair)) (r20-rb06:box-area (caadr pair)))) limit))
              (if
                (= axis 1)
                (if (or (null parallel-area) (< area parallel-area)) (setq parallel pair parallel-area area))
                (if (or (null across-area) (< area across-area)) (setq across pair across-area area))))
            (setq tried (cons (list axis cut) tried))))
        (setq tail (cdr tail)))))
  (setq best (if (and parallel (or (null across) (<= parallel-area (* 1.01 across-area)))) parallel across))
  (mapcar
    (quote (lambda (part) (append part (list (> (r20-rb06:box-area (car part)) (* 1.15 (nth 2 part))) nil nil t))))
    best))

(defun
  r20-rb06:outside-caps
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
              (r20-rb06:rbt:bounds-overlap (r20-rb06:rbtk:bounds piece) (car cap))
              (> (r20-rb06:area (r20-rb06:rbt:intersection piece (cadr cap))) 0.01))
            (r20-rb06:rbt:subtract piece (cadr cap))
            (list piece))
          parts)))
    (setq pieces (reverse parts)))
  pieces)

(defun r20-rb06:overlap (a b axis) (- (min (nth (+ axis 2) a) (nth (+ axis 2) b)) (max (nth axis a) (nth axis b))))

(defun
  r20-rb06:plan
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
  (setq clipped 0 cap-index (r20-rb06:polygon-index caps))
  (foreach
    family
    (caar handoff)
    (setq local-window (r20-rb06:window-in-family box family) local-bounds (r20-rb06:rbtk:bounds local-window))
    (foreach
      record
      (nth 2 family)
      (setq zone (car record))
      (cond
        ((r20-rb06:in-window zone family box) (setq selected (cons (list family record) selected)))
        ((and
            (r20-rb06:rbt:bounds-overlap (nth 2 zone) local-bounds)
            (vl-some
              (quote (lambda (poly) (> (r20-rb06:area (r20-rb06:rbt:intersection poly local-window)) 1.0)))
              (cadr zone)))
          (setq clipped (1+ clipped))))))
  (setq protected caps)
  (foreach
    entry
    selected
    (foreach
      poly
      (nth 2 (cadr entry))
      (if (< (r20-rb06:rbtk:area poly) 0.0) (setq protected (cons (r20-rb06:world poly (car entry)) protected)))))
  (setq protected (r20-rb06:polygon-index protected))
  (foreach
    entry
    (vl-sort selected (quote r20-rb06:larger-first))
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
        (quote (lambda (poly) (list (r20-rb06:rbtk:bounds poly) poly)))
        (vl-remove-if-not (quote (lambda (p) (< (r20-rb06:rbtk:area p) 0.0))) loops))
      local-caps
      (r20-rb06:local-caps zone family cap-index)
      source
      (r20-rb06:outside-caps (cadr zone) local-caps)
      leaf
      (r20-rb06:leaf source)
      hole
      (append hole local-caps)
      tilted
      (if leaf (r20-rb06:tilted-leaf leaf loops family box protected))
      candidates
      (cond (tilted (list tilted)) (leaf (r20-rb06:local-patch leaf loops hole))))
    (if (and leaf (null candidates)) (setq candidates (r20-rb06:decompose leaf points hole 3)))
    (if (and leaf hole (null candidates)) (setq candidates (r20-rb06:around-holes leaf points hole 5)))
    (if
      (and
        (car candidates)
        (null (cdr candidates))
        (setq split (r20-rb06:notch-split leaf loops (car candidates) hole)))
      (setq candidates split))
    (if (and leaf (null tilted)) (setq candidates (r20-rb06:cover-remainder source candidates hole)))
    (setq rows (cons (list family record candidates (if leaf (nth 2 leaf) 0.0) 0.0) rows)))
  (list (reverse rows) clipped))

(defun
  r20-rb06:polygon-index
  (polygons / id polygon entries)
  (setq id 0)
  (foreach polygon polygons (setq id (1+ id) entries (cons (list id polygon (r20-rb06:rbtk:bounds polygon)) entries)))
  (r20-rb06:rbtk:index entries))

(defun
  r20-rb06:protected
  (rows caps / row family poly holes cells index id hole neighbors)
  (setq id 0)
  (foreach
    row
    rows
    (setq family (car row))
    (foreach
      poly
      (nth 2 (cadr row))
      (if (< (r20-rb06:rbtk:area poly) 0.0) (setq holes (cons (list (r20-rb06:world poly family) (cadr family)) holes))))
    (foreach
      poly
      (cadr (car (cadr row)))
      (setq
        poly
        (r20-rb06:world poly family)
        id
        (1+ id)
        cells
        (cons (list id poly (r20-rb06:rbtk:bounds poly) (cadr family)) cells))))
  (setq index (r20-rb06:rbtk:index cells))
  (foreach
    hole
    holes
    (setq
      poly
      (car hole)
      neighbors
      (vl-remove-if-not
        (quote (lambda (cell) (r20-rb06:same-axis (cadr hole) (nth 3 cell))))
        (r20-rb06:rb2:query (r20-rb06:rbtk:bounds poly) index)))
    (if
      (vl-some (quote (lambda (part) (> (r20-rb06:area part) 0.01))) (r20-rb06:subtract-covers poly neighbors))
      (setq caps (cons poly caps))))
  (r20-rb06:polygon-index caps))

(defun
  r20-rb06:protected-cutters
  (box origin theta obstacles / obstacle local edges ys y0 y1 band hit cuts edge a b drift divisions dy i)
  (foreach
    obstacle
    obstacles
    (setq
      local
      (r20-rb06:rbtk:local-points (cadr obstacle) origin theta)
      edges
      (r20-rb06:rbt:intersection local (r20-rb06:corners box)))
    (if
      (> (r20-rb06:area edges) 0.01)
      (progn
        (setq ys (r20-rb06:rbtk:sorted (mapcar (quote cadr) edges)))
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
                  (r20-rb06:rbt:intersection edges (r20-rb06:corners band))
                  i
                  (1+ i))
                (if (> (r20-rb06:area hit) 0.01) (setq cuts (cons (r20-rb06:rbtk:bounds hit) cuts))))))))))
  cuts)

(defun r20-rb06:rb2:g (k p) (cdr (assoc k p)))

(defun
  r20-rb06:rb2:query
  (box tree / out cell)
  (if
    (and tree (r20-rb06:rbt:bounds-overlap box (car tree)))
    (if
      (cadr tree)
      (progn
        (foreach cell (cadr tree) (if (r20-rb06:rbt:bounds-overlap box (nth 2 cell)) (setq out (cons cell out))))
        out)
      (append (r20-rb06:rb2:query box (nth 2 tree)) (r20-rb06:rb2:query box (nth 3 tree))))))

(defun
  r20-rb06:rb42:cap-name
  (layer / upper)
  (setq upper (strcase layer))
  (or (wcmatch layer "*承台*,*承臺*") (wcmatch upper "*PILE*CAP*,CAP,CAPS,CT")))

(defun
  r20-rb06:rb4a:label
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
        (r20-rb06:rb4a:textbox prefix h style)
        rightbox
        (r20-rb06:rb4a:textbox suffix h style)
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
        (r20-rb06:rbtk:world-point (list (+ lw gap (/ glyph 2.0)) (* h 0.47)) start ang))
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
                      (r20-rb06:rbtk:world-point
                        q
                        (r20-rb06:rbtk:world-point (list (+ lw gap (/ glyph 2.0)) 0.0) start ang)
                        ang)))
                  v))))))
      (setq point (polar start ang (- (+ lw (* 2.0 gap) glyph) (caar rightbox))))
      (append result (list (list "text" layer color point h suffix ang 0))))))

(defun
  r20-rb06:rb4a:style
  (base font big width / candidate n d)
  (setq candidate base n 0)
  (while
    (and
      (setq d (r20-rbwf:tblsearch "STYLE" candidate))
      (not
        (and
          (= (strcase (cdr (assoc 3 d))) (strcase font))
          (= (strcase (if (assoc 4 d) (cdr (assoc 4 d)) "")) (strcase big))
          (< (abs (- (cdr (assoc 41 d)) width)) 1e-08)
          (= (cdr (assoc 70 d)) 0)
          (= (cdr (assoc 71 d)) 0))))
    (setq n (1+ n) candidate (strcat base "-" (itoa n)))
    (r20-rb06:rbt:need (< n 100) "标注字体样式名称冲突过多，未生成。"))
  (if
    (null d)
    (r20-rb06:rbt:need
      (r20-rbwf:entmake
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
  r20-rb06:rb4a:textbox
  (s height style / box)
  (setq
    box
    (textbox
      (list
        (quote (0 . "TEXT"))
        (cons 1 s)
        (cons 7 style)
        (cons 40 height)
        (cons 41 (r20-rb06:rb4a:width style))
        (quote (50 . 0.0))
        (quote (72 . 0))
        (quote (73 . 0)))))
  (r20-rb06:rbt:need box "无法测量附加筋标注，未生成。")
  box)

(defun
  r20-rb06:rb4a:width
  (style / d)
  (setq d (r20-rbwf:tblsearch "STYLE" style))
  (if (assoc 41 d) (cdr (assoc 41 d)) 0.7))

(defun
  r20-rb06:rbt:bounds-overlap
  (a b)
  (and (< (car a) (nth 2 b)) (< (car b) (nth 2 a)) (< (cadr a) (nth 3 b)) (< (cadr b) (nth 3 a))))

(defun
  r20-rb06:rbt:clean-poly
  (ps / result p)
  (foreach p ps (if (or (null result) (> (distance p (car result)) 1e-05)) (setq result (cons p result))))
  (setq result (reverse result))
  (if
    (and (> (length result) 1) (< (distance (car result) (last result)) 1e-05))
    (setq result (reverse (cdr (reverse result)))))
  (if (and (>= (length result) 3) (> (abs (r20-rb06:rbtk:area result)) 0.0001)) result))

(defun
  r20-rb06:rbt:half
  (ps a b sign / out prev dp dc curr ratio hit)
  (if
    ps
    (progn
      (setq prev (last ps) dp (* sign (r20-rb06:rbtk:cross a b prev)))
      (foreach
        curr
        ps
        (setq dc (* sign (r20-rb06:rbtk:cross a b curr)))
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
      (r20-rb06:rbt:clean-poly (reverse out)))))

(defun
  r20-rb06:rbt:intersection
  (subject clip / tail remaining)
  (if (< (r20-rb06:rbtk:area clip) 0.0) (setq clip (reverse clip)))
  (setq remaining subject tail (append clip (list (car clip))))
  (while
    (and remaining (cdr tail))
    (setq remaining (r20-rb06:rbt:half remaining (car tail) (cadr tail) 1.0) tail (cdr tail)))
  remaining)

(defun r20-rb06:rbt:need (test message) (if (not test) (r20-rb06:rbtk:fail message)))

(defun
  r20-rb06:rbt:subtract
  (subject cutter / remaining out outside tail)
  (if (< (r20-rb06:rbtk:area cutter) 0.0) (setq cutter (reverse cutter)))
  (setq remaining subject tail (append cutter (list (car cutter))))
  (while
    (and remaining (cdr tail))
    (setq outside (r20-rb06:rbt:half remaining (car tail) (cadr tail) -1.0))
    (if outside (setq out (cons outside out)))
    (setq remaining (r20-rb06:rbt:half remaining (car tail) (cadr tail) 1.0) tail (cdr tail)))
  (reverse out))

(defun
  r20-rb06:rbtf:locked
  (layer / data)
  (setq data (r20-rbwf:tblsearch "LAYER" layer))
  (or (null data) (/= 0 (logand 4 (cdr (assoc 70 data))))))

(defun
  r20-rb06:rbtio:ensure-layer
  (name color)
  (if
    (r20-rbwf:tblsearch "LAYER" name)
    (not (r20-rb06:rbtf:locked name))
    (r20-rbwf:entmake
      (list
        (quote (0 . "LAYER"))
        (quote (100 . "AcDbSymbolTableRecord"))
        (quote (100 . "AcDbLayerTableRecord"))
        (cons 2 name)
        (quote (70 . 0))
        (cons 62 color)
        (quote (6 . "Continuous"))))))

(defun r20-rb06:rbtk:angle-key (angle) (r20-rb06:rbtk:round-even (/ (r20-rb06:rbtk:axis-angle angle) 1e-06)))

(defun
  r20-rb06:rbtk:area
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
  r20-rb06:rbtk:axis-angle
  (angle)
  (setq angle (rem angle pi))
  (if (< angle 0.0) (setq angle (+ angle pi)))
  (if (< (min angle (- pi angle)) 1e-10) 0.0 angle))

(defun r20-rb06:rbtk:bar-area (diameter spacing) (/ (* (/ (* pi (* diameter diameter)) 4.0) 1000.0) spacing))

(defun
  r20-rb06:rbtk:bounds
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
  r20-rb06:rbtk:box-union
  (a b)
  (if a (list (min (car a) (car b)) (min (cadr a) (cadr b)) (max (nth 2 a) (nth 2 b)) (max (nth 3 a) (nth 3 b))) b))

(defun
  r20-rb06:rbtk:cross
  (a b c)
  (- (* (- (car b) (car a)) (- (cadr c) (cadr b))) (* (- (cadr b) (cadr a)) (- (car c) (car b)))))

(defun r20-rb06:rbtk:drop (n items) (repeat n (setq items (cdr items))) items)

(defun r20-rb06:rbtk:fail (message) (setq *r20-rbwf-last-error* message) (setq *r20-rb06-rbtk-last-error* message) (exit))

(defun
  r20-rb06:rbtk:get
  (key tree / found result entry)
  (while
    (and tree (not found))
    (setq entry (car tree))
    (cond
      ((equal key (car entry)) (setq result (cdr entry) found t))
      ((r20-rb06:rbtk:less key (car entry)) (setq tree (cadr tree)))
      (t (setq tree (caddr tree)))))
  result)

(defun
  r20-rb06:rbtk:index
  (cells / box cell axis ordered half left right)
  (foreach cell cells (setq box (r20-rb06:rbtk:box-union box (nth 2 cell))))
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
        (r20-rb06:rbtk:index (r20-rb06:rbtk:take half ordered))
        right
        (r20-rb06:rbtk:index (r20-rb06:rbtk:drop half ordered)))
      (list box nil left right))))

(defun
  r20-rb06:rbtk:less
  (a b)
  (cond
    ((equal a b) nil)
    ((and (listp a) (listp b))
      (while (and a b (equal (car a) (car b))) (setq a (cdr a) b (cdr b)))
      (cond ((null a) (not (null b))) ((null b) nil) (t (r20-rb06:rbtk:less (car a) (car b)))))
    (t (< a b))))

(defun
  r20-rb06:rbtk:local-points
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
  r20-rb06:rbtk:map
  (entries / *r20-rb06-rbtk-map-tail*)
  (setq *r20-rb06-rbtk-map-tail* (vl-sort entries (quote (lambda (a b) (r20-rb06:rbtk:less (car a) (car b))))))
  (r20-rb06:rbtk:map-count (length *r20-rb06-rbtk-map-tail*)))

(defun
  r20-rb06:rbtk:map-count
  (n / left entry right half)
  (if
    (> n 0)
    (progn
      (setq
        half
        (fix (/ n 2))
        left
        (r20-rb06:rbtk:map-count half)
        entry
        (car *r20-rb06-rbtk-map-tail*)
        *r20-rb06-rbtk-map-tail*
        (cdr *r20-rb06-rbtk-map-tail*)
        right
        (r20-rb06:rbtk:map-count (- n half 1)))
      (list entry left right))))

(defun
  r20-rb06:rbtk:readable
  (angle)
  (setq angle (rem angle (* 2.0 pi)))
  (if (< angle 0) (setq angle (+ angle (* 2.0 pi))))
  (if (and (> angle (/ pi 2.0)) (<= angle (* pi 1.5))) (rem (+ angle pi) (* 2.0 pi)) angle))

(defun
  r20-rb06:rbtk:relations
  (pairs / ordered key vals entries pair)
  (setq ordered (r20-rb06:rbtk:sorted pairs))
  (while
    ordered
    (setq key (caar ordered) vals nil)
    (while (and ordered (equal key (caar ordered))) (setq vals (cons (cadar ordered) vals) ordered (cdr ordered)))
    (setq entries (cons (cons key (reverse vals)) entries)))
  (r20-rb06:rbtk:map entries))

(defun
  r20-rb06:rbtk:round-even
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

(defun r20-rb06:rbtk:sorted (items) (vl-sort items (quote r20-rb06:rbtk:less)))

(defun r20-rb06:rbtk:take (n items / out) (repeat n (setq out (cons (car items) out) items (cdr items))) (reverse out))

(defun
  r20-rb06:rbtk:vertices
  (data / points pair valid signs n tail value)
  (setq
    valid
    (and
      (= (cdr (assoc 0 data)) "LWPOLYLINE")
      (assoc 70 data)
      (/= 0 (logand 1 (cdr (assoc 70 data))))
      (r20-rb06:rbtk:xy data)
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
          (r20-rb06:rbtk:cross (car tail) (cadr tail) (caddr tail))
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
  r20-rb06:rbtk:world-point
  (p origin angle)
  (list
    (+ (car origin) (* (cos angle) (car p)) (- (* (sin angle) (cadr p))))
    (+ (cadr origin) (* (sin angle) (car p)) (* (cos angle) (cadr p)))))

(defun
  r20-rb06:rbtk:xy
  (data / normal)
  (setq normal (cdr (assoc 210 data)))
  (or (null normal) (equal normal (quote (0.0 0.0 1.0)) 1e-09)))

(defun
  r20-rb06:rbz:within
  (point box)
  (and box (<= (car box) (car point) (nth 2 box)) (<= (cadr box) (cadr point) (nth 3 box))))

(defun
  r20-rb06:read-caps
  (box / world ss i data layer custom polygon caps)
  (setq
    world
    (r20-rb06:rbtk:bounds (mapcar (quote (lambda (pt) (trans pt 1 0))) (r20-rb06:corners box)))
    custom
    (r20-rb06:rb2:g (quote ct-layers) *r20-rbcell-settings*)
    ss
    (r20-rbwf:ssget "_X" (quote ((0 . "LWPOLYLINE") (410 . "Model"))))
    i
    0)
  (repeat
    (if ss (sslength ss) 0)
    (setq data (r20-rbwf:entget (ssname ss i) nil) i (1+ i) layer (cdr (assoc 8 data)))
    (if
      (and
        (r20-rbwf:cap-layer layer (r20-rb06:rb42:cap-name layer) custom)
        (setq polygon (r20-rb06:rbtk:vertices data))
        (r20-rb06:rbt:bounds-overlap world (r20-rb06:rbtk:bounds polygon)))
      (setq caps (cons polygon caps))))
  caps)

(defun
  r20-rb06:read-grid
  (window settings / ss i data values poly bounds rows key previous entry unique)
  (setq
    ss
    (r20-rbwf:ssget
      "_X"
      (quote ((0 . "LWPOLYLINE") (8 . "RBCELL-DEMAND,RBCELL-CHECK") (410 . "Model") (-3 ("RBCELL")))))
    i
    0)
  (repeat
    (if ss (sslength ss) 0)
    (setq data (r20-rbwf:entget (ssname ss i) (quote ("RBCELL"))) i (1+ i))
    (if
      (and
        (setq values (r20-rb06:record data))
        (equal (nth 2 values) (r20-rb06:rb2:g (quote spacing) settings) 1e-08)
        (equal (strcase (nth 4 values)) (strcase (r20-rb06:rb2:g (quote text-layer) settings)))
        (r20-rb06:rbtk:xy data)
        (or (null (assoc 38 data)) (equal (cdr (assoc 38 data)) 0.0 1e-07))
        (= 1 (logand 1 (cdr (assoc 70 data))))
        (not (vl-some (quote (lambda (p) (and (= (car p) 42) (/= (cdr p) 0.0)))) data))
        (setq poly (mapcar (quote cdr) (vl-remove-if-not (quote (lambda (p) (= (car p) 10))) data)))
        (>= (length poly) 3)
        (vl-every (quote (lambda (p) (r20-rb06:inside-window (list nil nil p) window))) poly))
      (setq
        bounds
        (r20-rb06:rbtk:bounds poly)
        key
        (list
          (r20-rb06:rbtk:sorted poly)
          (r20-rb06:rbtk:angle-key (nth 3 values))
          (nth 1 values)
          (vl-symbol-name (car values)))
        rows
        (cons (list key poly bounds (nth 1 values) (nth 3 values) (car values)) rows))))
  (foreach
    entry
    (vl-sort rows (quote (lambda (a b) (r20-rb06:rbtk:less (car a) (car b)))))
    (if (not (equal (car entry) previous)) (setq previous (car entry) unique (cons entry unique))))
  (reverse unique))

(defun
  r20-rb06:record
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
          (r20-rb06:rbtk:axis-angle (atan (cadr axis) (car axis)))
          layer)))))

(defun
  r20-rb06:rect-difference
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
      (setq ys (r20-rb06:rbtk:sorted ys))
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
              (r20-rb06:cut-intervals (car box) (nth 2 box) spans)
              (setq slices (cons (list (car span) lo (cadr span) hi) slices))))))
      (r20-rb06:fold-strips slices))))

(defun
  r20-rb06:rectangle
  (id box spec theta origin / poly)
  (setq poly (r20-rb06:world (r20-rb06:corners box) (list origin theta)))
  (list id poly (r20-rb06:rbtk:bounds poly) spec theta box origin))

(defun
  r20-rb06:resolve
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
  (setq index (r20-rb06:rbtk:index candidates) id 0 cut-count 0 tilted 0 protected-count 0 mixed 0 fallback 0)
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
        (setq envelope (r20-rb06:local-box poly origin theta))
        (if
          (and
            (<= (r20-rb06:box-area envelope) (* 2.5 (r20-rb06:area poly)))
            (r20-rb06:clear-extension envelope (list origin theta) *r20-rb06-recovery-window* protected)
            (setq part (r20-rb06:world (r20-rb06:corners envelope) (list origin theta)))
            (not
              (vl-some
                (quote (lambda (p) (and (not (r20-rb06:same-axis theta (nth 4 p))) (r20-rb06:touches-area part (cadr p)))))
                (r20-rb06:rb2:query (r20-rb06:rbtk:bounds part) index))))
          (setq box envelope fallback (1+ fallback)))))
    (setq
      reason
      (cond
        ((null box) (setq tilted (1+ tilted)))
        ((vl-some
            (quote (lambda (p) (and (not (r20-rb06:same-axis theta (nth 4 p))) (r20-rb06:touches-area poly (cadr p)))))
            (r20-rb06:rb2:query (nth 2 candidate) index))
          (setq mixed (1+ mixed)))))
    (if
      reason
      (setq checks (cons poly checks))
      (progn
        (setq
          cutters
          (r20-rb06:protected-cutters
            box
            origin
            theta
            (r20-rb06:rb2:query (r20-rb06:rbtk:bounds (r20-rb06:world (r20-rb06:corners box) (list origin theta))) protected)))
        (if cutters (setq protected-count (1+ protected-count)))
        (foreach
          part
          (r20-rb06:rect-difference box cutters)
          (setq id (1+ id) clean (cons (r20-rb06:rectangle id part spec theta origin) clean))))))
  (setq clean (reverse clean) index (r20-rb06:rbtk:index clean) id 0)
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
      (r20-rb06:rb2:query (nth 2 candidate) index)
      (if
        (and (r20-rb06:same-axis theta (nth 4 hit)) (r20-rb06:higher hit candidate))
        (progn
          (setq part (r20-rb06:local-box (cadr hit) origin theta))
          (if
            (and (> (r20-rb06:overlap box part 0) 0.001) (> (r20-rb06:overlap box part 1) 0.001))
            (setq cutters (cons part cutters))))))
    (if cutters (setq cut-count (1+ cut-count)))
    (foreach
      part
      (r20-rb06:rect-difference box cutters)
      (setq id (1+ id) result (cons (r20-rb06:rectangle id part spec theta origin) result))))
  (setq clean (r20-rb06:join-results (reverse result)))
  (list
    clean
    (reverse checks)
    cut-count
    (list tilted protected-count mixed)
    (- (length result) (length clean))
    fallback))

(defun r20-rb06:same-axis (a b) (equal (r20-rb06:rbtk:angle-key a) (r20-rb06:rbtk:angle-key b)))

(defun
  r20-rb06:search
  (leaf points holes depth relaxed / box hole extra result)
  (setq box (car leaf) hole (r20-rb06:hole-area box holes) extra (- (r20-rb06:box-area box) (nth 2 leaf)))
  (cond
    ((and
        (<= hole 1.0)
        (or
          (<= extra (max 1.0 (* 0.15 (nth 2 leaf))))
          (and (<= extra (* 0.25 (nth 2 leaf))) (r20-rb06:shallow-strip leaf))))
      (list leaf))
    (t
      (if
        (> depth 0)
        (if
          (null (setq result (r20-rb06:descend (r20-rb06:best-cut leaf 1 points holes) points holes depth relaxed)))
          (setq result (r20-rb06:descend (r20-rb06:best-cut leaf 0 points holes) points holes depth relaxed))))
      (cond (result result) ((and relaxed (<= hole 1.0)) (list (append leaf (quote (t)))))))))

(defun
  r20-rb06:shallow-strip
  (leaf / box axis thickness core core-area covered polygon)
  (setq box (car leaf) axis (if (> (r20-rb06:span box 0) (r20-rb06:span box 1)) 1 0) thickness (r20-rb06:span box axis))
  (setq
    core
    (if
      (= axis 0)
      (list (+ (car box) (* 0.2 thickness)) (cadr box) (- (nth 2 box) (* 0.2 thickness)) (nth 3 box))
      (list (car box) (+ (cadr box) (* 0.2 thickness)) (nth 2 box) (- (nth 3 box) (* 0.2 thickness))))
    core-area
    (r20-rb06:box-area core)
    core
    (r20-rb06:corners core)
    covered
    0.0)
  (foreach polygon (cadr leaf) (setq covered (+ covered (r20-rb06:area (r20-rb06:rbt:intersection polygon core)))))
  (>= covered (- core-area (max 1.0 (* 1e-07 core-area)))))

(defun r20-rb06:shift-box (box offset) (mapcar (quote +) box (append offset offset)))

(defun
  r20-rb06:sketch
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
    (r20-rb06:rbtk:world-point (list x y) origin theta)
    a
    (r20-rb06:rbtk:world-point (list l y) origin theta)
    z
    (r20-rb06:rbtk:world-point (list r y) origin theta)
    depth
    (min 200.0 (* 0.2 across) (* 0.2 net-length))
    width
    (min 50.0 (* 0.14 (min net-length across)))
    readable
    (r20-rb06:rbtk:readable theta)
    side
    (+ readable (/ pi 2.0))
    c
    (r20-rb06:rbtk:world-point (list x b) origin theta)
    d
    (r20-rb06:rbtk:world-point (list x top) origin theta)
    label
    (strcat "附加" face ": %%132" (itoa (car (nth 3 rect))) "@" (rtos (cadr (nth 3 rect)) 2 2))
    length-label
    (rtos net-length 2 0)
    label-box
    (r20-rb06:rb4a:textbox (if (= *r20-rb06-symbol-mode* "TSSD") label (vl-string-subst "OO" "%%132" label)) 1.0 style)
    size
    (min 150.0 (/ (* 0.65 net-length) (- (caadr label-box) (caar label-box))) (* 0.2 across))
    layer-data
    (list
      (r20-rb06:frame (cadr rect) range-layer)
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
        (r20-rb06:rb4a:textbox length-label (* 0.85 size) style)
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
          (r20-rb06:line layer 2 c d)
          (r20-rb06:arrow layer 2 c (- theta (/ pi 2.0)) depth)
          (r20-rb06:arrow layer 2 d (+ theta (/ pi 2.0)) depth)
          (r20-rb06:line layer 3 dim-a dim-left)
          (r20-rb06:line layer 3 dim-right dim-b)
          (r20-rb06:line layer 3 a (polar dim-a (+ side pi) (* 0.3 size)))
          (r20-rb06:line layer 3 z (polar dim-b (+ side pi) (* 0.3 size)))
          (r20-rb06:arrow layer 3 dim-a (+ theta pi) dim-depth)
          (r20-rb06:arrow layer 3 dim-b theta dim-depth)
          (list
            (quote (0 . "CIRCLE"))
            (quote (100 . "AcDbEntity"))
            (cons 8 layer)
            (quote (62 . 2))
            (quote (100 . "AcDbCircle"))
            (cons 10 (append center (quote (0.0))))
            (cons 40 (min (* 0.62 size) (* 0.1 across))))
          (r20-rb06:text layer 7 dim-mid (* 0.85 size) length-label 0.0 style t))
        (r20-rb06:bar-label layer color label-point size label readable style)))
    layer-data))

(defun r20-rb06:span (box axis) (- (nth (+ axis 2) box) (nth axis box)))

(defun
  r20-rb06:split
  (leaf axis cut / a b poly bounds first second p)
  (if (= axis 0) (setq a (list cut 0.0) b (list cut 1.0)) (setq a (list 1.0 cut) b (list 0.0 cut)))
  (foreach
    poly
    (cadr leaf)
    (setq bounds (r20-rb06:rbtk:bounds poly))
    (cond
      ((<= (nth (+ axis 2) bounds) cut) (setq first (cons poly first)))
      ((>= (nth axis bounds) cut) (setq second (cons poly second)))
      (t
        (if (setq p (r20-rb06:rbt:half poly a b 1.0)) (setq first (cons p first)))
        (if (setq p (r20-rb06:rbt:half poly a b -1.0)) (setq second (cons p second))))))
  (if (and (setq first (r20-rb06:leaf first)) (setq second (r20-rb06:leaf second))) (list first second)))

(defun
  r20-rb06:subtract-covers
  (poly hits / pairs)
  (setq pairs (mapcar (quote (lambda (p) (list (nth 2 p) (cadr p)))) hits))
  (r20-rb06:outside-caps (list poly) pairs))

(defun
  r20-rb06:text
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
      (cons 41 (r20-rb06:rb4a:width style))
      (cons 50 theta)))
  (if centered (append data (list (quote (72 . 1)) (cons 11 (append point (quote (0.0)))))) data))

(defun
  r20-rb06:tilted-leaf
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
  (setq area (nth 2 leaf) base (r20-rb06:box-area (car leaf)))
  (if
    (and (car loops) (null (cdr loops)) (<= (length (cadr leaf)) 6) (>= base (* 1.65 area)))
    (progn
      (setq
        shape
        (apply (quote append) (cadr leaf))
        world
        (r20-rb06:world shape family)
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
          (rem (r20-rb06:rbtk:axis-angle (angle (car tail) (cadr tail))) (/ pi 2.0)))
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
              (r20-rb06:rbtk:bounds (r20-rb06:rbtk:local-points world (car trial) (cadr trial)))
              score
              (r20-rb06:box-area bounds))
            (if
              (and
                (<= score (min (* 1.5 area) (* 0.7 base)))
                (or (null best-area) (< score best-area))
                (r20-rb06:clear-extension bounds trial window protected))
              (setq best (list bounds nil area (> score (* 1.15 area)) nil trial) best-area score)))))))
  best)

(defun r20-rb06:touches-area (a b) (> (r20-rb06:area (r20-rb06:rbt:intersection a b)) 0.01))

(defun
  r20-rb06:uncovered
  (source candidates / covers polygon box pieces piece remainder)
  (setq covers (mapcar (quote (lambda (part) (list (car part) (r20-rb06:corners (car part))))) candidates))
  (foreach
    polygon
    source
    (setq box (r20-rb06:rbtk:bounds polygon))
    (if
      (not (vl-some (quote (lambda (cover) (r20-rb06:contains-box (car cover) box))) covers))
      (progn
        (setq pieces (r20-rb06:outside-caps (list polygon) covers))
        (foreach piece pieces (if (> (r20-rb06:area piece) 0.01) (setq remainder (cons piece remainder)))))))
  (reverse remainder))

(defun
  r20-rb06:union-area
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
      (vl-sort bands (quote r20-rb06:rbtk:less))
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
  r20-rb06:unpack
  (/ item values)
  (setq item (car *r20-rb06-record-tail*) *r20-rb06-record-tail* (cdr *r20-rb06-record-tail*))
  (cond
    ((equal item (quote (90 . -1)))
      (while
        (and *r20-rb06-record-tail* (not (equal (car *r20-rb06-record-tail*) (quote (90 . -2)))))
        (setq values (cons (r20-rb06:unpack) values)))
      (if (null *r20-rb06-record-tail*) (exit))
      (setq *r20-rb06-record-tail* (cdr *r20-rb06-record-tail*))
      (reverse values))
    ((member (car item) (quote (1 40 91))) (cdr item))
    (t (exit))))

(defun
  r20-rb06:unplaced-marks
  (window layer / ss i data center out)
  (setq ss (r20-rbwf:ssget "_X" (quote ((0 . "CIRCLE") (8 . "RBCELL-CHECK") (410 . "Model") (-3 ("RBCELL"))))) i 0)
  (repeat
    (if ss (sslength ss) 0)
    (setq data (r20-rbwf:entget (ssname ss i) (quote ("RBCELL"))) i (1+ i) center (cdr (assoc 10 data)))
    (if
      (and
        (equal (cdr (assoc 1000 (cdadr (assoc -3 data)))) "CELL-AUDIT-1")
        (r20-rb06:inside-window (list nil nil (list (car center) (cadr center))) window))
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
  r20-rb06:visit
  (id lo hi node / mid)
  (if
    (= lo hi)
    t
    (progn
      (setq mid (+ lo (fix (/ (- hi lo) 2))))
      (if
        (<= id mid)
        (cons (r20-rb06:visit id lo mid (car node)) (cdr node))
        (cons (car node) (r20-rb06:visit id (1+ mid) hi (cdr node)))))))

(defun
  r20-rb06:visited
  (id lo hi node / mid)
  (if
    node
    (if
      (= lo hi)
      t
      (progn
        (setq mid (+ lo (fix (/ (- hi lo) 2))))
        (if (<= id mid) (r20-rb06:visited id lo mid (car node)) (r20-rb06:visited id (1+ mid) hi (cdr node)))))))

(defun
  r20-rb06:window-in-family
  (box family)
  (r20-rb06:rbtk:local-points
    (mapcar (quote (lambda (pt) (trans pt 1 0))) (r20-rb06:corners box))
    (car family)
    (cadr family)))

(defun
  r20-rb06:world
  (poly family)
  (mapcar (quote (lambda (point) (r20-rb06:rbtk:world-point point (car family) (cadr family)))) poly))

(defun
  r20-rb06:trim-end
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
    (min 160.0 (* 0.2 (r20-rb06:span box 0))))
  (foreach
    peer
    peers
    (if
      (and (/= (car rect) (car peer)) (r20-rb06:same-axis theta (nth 4 peer)))
      (progn
        (setq
          bound
          (r20-rb06:local-box (cadr peer) origin theta)
          position
          (nth edge bound)
          setback
          (* direction (- position (nth edge box)))
          side
          (min (abs (- (cadr box) (nth 3 bound))) (abs (- (nth 3 box) (cadr bound)))))
        (if
          (and
            (<= side 0.01)
            (> 0.01 (r20-rb06:overlap box bound 1))
            (> setback 0.01)
            (<= setback limit)
            (>= (r20-rb06:overlap box bound 0) (* 0.5 (r20-rb06:span box 0)))
            (or (null best-setback) (< setback best-setback)))
          (progn
            (setq
              strip
              (if
                (= edge 0)
                (list (car box) (cadr box) position (nth 3 box))
                (list position (cadr box) (nth 2 box) (nth 3 box)))
              polygon
              (r20-rb06:world (r20-rb06:corners strip) (list origin theta)))
            (if
              (and
                (not
                  (vl-some
                    (quote
                      (lambda
                        (item)
                        (and (r20-rb06:same-axis theta (nth 4 item)) (r20-rb06:touches-area polygon (cadr item)))))
                    (r20-rb06:rb2:query (r20-rb06:rbtk:bounds polygon) demand)))
                (not
                  (vl-some
                    (quote (lambda (item) (r20-rb06:touches-area polygon (cadr item))))
                    (r20-rb06:rb2:query (r20-rb06:rbtk:bounds polygon) pending))))
              (setq best position best-setback setback)))))))
  best)

(defun
  r20-rb06:trim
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
  (setq neighbors (r20-rb06:rbtk:index rectangles) pending (r20-rb06:polygon-index pending) i 0 count 0 area 0.0)
  (foreach rect requirements (setq i (1+ i) indexed (cons (cons i (cdr rect)) indexed)))
  (setq demand (r20-rb06:rbtk:index indexed))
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
      (r20-rb06:rb2:query reach neighbors)
      start
      (r20-rb06:trim-end rect 0 peers demand pending)
      end
      (r20-rb06:trim-end rect 2 peers demand pending))
    (if
      (or start end)
      (progn
        (setq
          updated
          (list (if start start (car bounds)) (cadr bounds) (if end end (nth 2 bounds)) (nth 3 bounds))
          area
          (+ area (- (r20-rb06:box-area bounds) (r20-rb06:box-area updated)))
          count
          (+ count (if start 1 0) (if end 1 0))
          rect
          (r20-rb06:rectangle (car rect) updated (nth 3 rect) (nth 4 rect) (nth 6 rect)))))
    (setq out (cons rect out)))
  (list (reverse out) count area))

(defun
  r20-rb06:calculate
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
    *r20-rb06-recovery-window*)
  (setq caps (r20-rb06:read-caps window) selected (r20-rb06:plan handoff window caps) rows (car selected))
  (r20-rb06:rbt:need (= (cadr selected) 0) "选框切到了03分区，请完整框住要处理的分区。")
  (setq
    *r20-rb06-recovery-window*
    window
    aligned
    (car (r20-rb06:align rows window caps))
    candidates
    (r20-rb06:candidates aligned (car (r20-rb06:coalesce aligned window caps)))
    protected
    (r20-rb06:protected rows caps)
    result
    (r20-rb06:resolve candidates protected)
    grid
    (r20-rb06:read-grid window (cadr handoff))
    input
    (r20-rb06:audit-input grid rows (mapcar (quote (lambda (p) (list (r20-rb06:rbtk:bounds p) p))) caps))
    adjusted
    (r20-rb06:trim (car result) (car input) (append (cadr input) (cadr result)))
    coverage
    (r20-rb06:missing (car input) (car adjusted) (car result)))
  (if
    (> (nth 2 coverage) 0.01)
    (progn
      (setq adjusted (list (car result) 0 0.0) coverage (r20-rb06:missing (car input) (car result) nil))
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
    limits))

(defun
  r20-rb06:limit-mark
  (item layer / poly bounds center height)
  (setq
    poly
    (cadr item)
    bounds
    (nth 2 item)
    center
    (mapcar (quote (lambda (a b) (/ (+ a b) 2.0))) (list (car bounds) (cadr bounds)) (cddr bounds))
    height
    (min 150.0 (* 0.14 (min (r20-rb06:span bounds 0) (r20-rb06:span bounds 1)))))
  (list
    (r20-rb06:frame poly layer)
    (r20-rb06:text layer 256 center height (strcat "LIMIT " (rtos (nth 3 item) 2 2)) 0.0 "Standard" t)))

(defun
  r20-rbwf06:entry
  (/
    *error*
    *r20-rb06-rbtk-last-error*
    *r20-rb06-symbol-mode*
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
    box
    item
    data
    style
    geometry)
  (defun *error* (msg) (setq *r20-rbwf-last-error* msg) (princ (strcat "\n06停止：" (if *r20-rb06-rbtk-last-error* *r20-rb06-rbtk-last-error* msg))) (princ))
  (r20-rb06:rbt:need (> (getvar "CVPORT") 1) "请在模型空间使用。")
  (setq handoff (r20-rb06:handoff-read))
  (if (null handoff) (setq handoff (r20-rb06:handoff-memory *r20-rbmerge-handoff*)))
  (r20-rb06:rbt:need handoff "本图没有可读取的03数据，请先运行新版RBMERGE。")
  (setq a (r20-rbwf:getpoint "\n框选与05相同的范围，第一个角点："))
  (r20-rb06:rbt:need a "已取消。")
  (setq b (r20-rbwf:getcorner a "\n对角点："))
  (r20-rb06:rbt:need b "已取消。")
  (setq window (r20-rb06:rbtk:bounds (list a b)))
  (r20-rb06:rbt:need (> (r20-rb06:box-area window) 0.0) "请框出有面积的范围。")
  (princ "\n正在计算05范围并核对末端收边。")
  (setq
    plan
    (r20-rb06:calculate handoff window)
    trimmed
    (car plan)
    axis
    (if (>= (abs (cos (nth 4 plan))) (abs (sin (nth 4 plan)))) "X" "Y"))
  (initget "X Y")
  (if (setq a (r20-rbwf:getkword (strcat "\n本次计算书筋向 [X红/Y绿] <" axis ">："))) (setq axis a))
  (initget "B T")
  (setq face (r20-rbwf:getkword "\n标注板面 [B底/T顶] <B>："))
  (if (null face) (setq face "B"))
  (setq
    color
    (if (= axis "X") 1 3)
    layer
    (strcat "RB06-" axis "-" face)
    range-layer
    (strcat layer "-RANGE")
    check-layer
    (strcat layer "-CHECK")
    gap-layer
    (strcat layer "-GAP")
    limit-layer
    (strcat layer "-LIMIT")
    box
    (r20-rb06:rbtk:bounds (mapcar (quote (lambda (pt) (trans pt 1 0))) (r20-rb06:corners window))))
  (foreach
    item
    (r20-rb06:made)
    (setq data (r20-rbwf:entget item nil))
    (if
      (and
        (member (cdr (assoc 8 data)) (list range-layer check-layer gap-layer limit-layer))
        (= (cdr (assoc 0 data)) "LWPOLYLINE"))
      (r20-rb06:rbt:need
        (not
          (r20-rb06:rbt:bounds-overlap
            box
            (r20-rb06:rbtk:bounds (mapcar (quote cdr) (vl-remove-if-not (quote (lambda (v) (= (car v) 10))) data)))))
        "选区已有同筋向同板面的06结果，请先用RBTRIMCLEAR清除。")))
  (r20-rb06:rbt:need
    (and
      (r20-rb06:rbtio:ensure-layer layer color)
      (r20-rb06:rbtio:ensure-layer range-layer color)
      (r20-rb06:rbtio:ensure-layer check-layer 30)
      (r20-rb06:rbtio:ensure-layer gap-layer 30)
      (r20-rb06:rbtio:ensure-layer limit-layer 6))
    "无法建立06图层。")
  (if (car trimmed) (setq style (r20-rb06:font nil)))
  (foreach
    item
    (car trimmed)
    (setq geometry (append (r20-rb06:sketch item layer range-layer color face style) geometry)))
  (foreach item (cadr plan) (setq geometry (cons (r20-rb06:frame item check-layer) geometry)))
  (foreach item (caddr plan) (setq geometry (cons (r20-rb06:frame item gap-layer) geometry)))
  (setq geometry (append (r20-rb06:unplaced-marks window check-layer) geometry))
  (foreach item (nth 5 plan) (setq geometry (append (r20-rb06:limit-mark item limit-layer) geometry)))
  (r20-rb06:rbt:need geometry "选区没有可绘制的钢筋或待核标记。")
  (r20-rb06:draw geometry)
  (princ
    (strcat
      "\n06收回 "
      (itoa (cadr trimmed))
      " 个末端，减少多包 "
      (rtos (/ (nth 2 trimmed) 1000000.0) 2 4)
      " m2。已有覆盖缺口 "
      (itoa (length (caddr plan)))
      " 片，紫色超限 "
      (itoa (length (nth 5 plan)))
      " 格。"))
  (if (> (nth 3 plan) 0) (princ (strcat "\n" (itoa (nth 3 plan)) " 片缺少逐格数据，按03分区需求保护。")))
  (princ "\nRBTRIMCLEAR清除06预览。"))

(defun
  r20-rb07:adjacency
  (records / id record zone piece atoms index a b links)
  (setq id 0)
  (foreach
    record
    records
    (setq zone (car record))
    (foreach
      piece
      (cadr zone)
      (setq id (1+ id) atoms (cons (list id piece (r20-rb07:rbtk:bounds piece) (car zone) (cadr record)) atoms))))
  (setq index (r20-rb07:rbtk:index atoms))
  (foreach
    a
    atoms
    (foreach
      b
      (r20-rb07:rb2:query (r20-rb07:near (nth 2 a)) index)
      (if
        (and
          (> (car b) (car a))
          (/= (nth 3 a) (nth 3 b))
          (equal (nth 4 a) (nth 4 b))
          (r20-rb07:edge-touch (cadr a) (cadr b)))
        (setq links (cons (list (nth 3 a) (nth 3 b)) (cons (list (nth 3 b) (nth 3 a)) links))))))
  (r20-rb07:rbtk:relations links))

(defun
  r20-rb07:align
  (rows window caps / row family record leaf poly world entries id protected index updated new-box out count)
  (setq id 0 count 0)
  (foreach
    row
    rows
    (setq family (car row) record (cadr row))
    (foreach
      poly
      (nth 2 record)
      (if (< (r20-rb07:rbtk:area poly) 0.0) (setq caps (cons (r20-rb07:world poly family) caps))))
    (foreach
      leaf
      (caddr row)
      (if
        (null (nth 5 leaf))
        (setq
          world
          (r20-rb07:world (r20-rb07:corners (car leaf)) family)
          id
          (1+ id)
          entries
          (cons (list id world (r20-rb07:rbtk:bounds world) (cadr record) (r20-rb07:rbtk:angle-key (cadr family))) entries)))))
  (setq index (r20-rb07:rbtk:index entries) protected (r20-rb07:polygon-index caps))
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
          (setq new-box (r20-rb07:align-box (car leaf) family (cadr record) window index protected)))
        (setq leaf (cons new-box (cdr leaf)) count (1+ count)))
      (setq updated (cons leaf updated)))
    (setq out (cons (append (list family record (reverse updated)) (cdddr row)) out)))
  (list (reverse out) count))

(defun
  r20-rb07:align-box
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
    (r20-rb07:world (r20-rb07:corners box) family)
    bound
    (r20-rb07:rbtk:bounds world)
    max-extension
    (min 500.0 (* 0.25 (r20-rb07:span box 0))))
  (foreach
    entry
    (r20-rb07:rb2:query (mapcar (quote +) bound (quote (-50.0 -50.0 50.0 50.0))) index)
    (if
      (and
        (equal spec (nth 3 entry))
        (= (r20-rb07:rbtk:angle-key (cadr family)) (nth 4 entry))
        (setq peer (r20-rb07:rbtk:bounds (r20-rb07:rbtk:local-points (cadr entry) (car family) (cadr family))))
        (r20-rb07:alignable box peer))
      (foreach
        end
        (quote (0 2))
        (setq
          opposite
          (- 2 end)
          distance-along
          (* (if (= end 0) -1.0 1.0) (- (nth end peer) (nth end box)))
          close-end
          (max 30.0 (min 75.0 (* 0.08 (min (r20-rb07:span box 0) (r20-rb07:span peer 0))))))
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
              (r20-rb07:clear-extension proposal family window protected)
              (setq best proposal best-distance distance-along)))))))
  best)

(defun
  r20-rb07:alignable
  (box peer / width shared-length side)
  (setq
    width
    (min (r20-rb07:span box 1) (r20-rb07:span peer 1))
    shared-length
    (min (r20-rb07:span box 0) (r20-rb07:span peer 0))
    side
    (min (abs (- (cadr box) (nth 3 peer))) (abs (- (nth 3 box) (cadr peer)))))
  (and (<= side (max 2.0 (min 50.0 (* 0.05 width)))) (>= (r20-rb07:overlap box peer 0) (* 0.7 shared-length))))

(defun
  r20-rb07:area
  (poly / origin)
  (if
    poly
    (progn
      (setq origin (car poly))
      (abs (r20-rb07:rbtk:area (mapcar (quote (lambda (pt) (mapcar (quote -) pt origin))) poly))))
    0.0))

(defun
  r20-rb07:around-holes
  (leaf points holes depth / pair)
  (cond
    ((<= (r20-rb07:hole-area (car leaf) holes) 1.0) (r20-rb07:decompose leaf points nil 3))
    ((and (> depth 0) (setq pair (r20-rb07:hole-split leaf holes)))
      (append
        (r20-rb07:around-holes (car pair) points holes (1- depth))
        (r20-rb07:around-holes (cadr pair) points holes (1- depth))))))

(defun
  r20-rb07:arrow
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
  r20-rb07:audit-input
  (grid rows caps / grid-index entries i row poly zone theta demand item hit pending fallback good source)
  (setq i 0 fallback 0)
  (foreach item grid (setq i (1+ i) entries (cons (cons i (cdr item)) entries)))
  (setq grid-index (r20-rb07:rbtk:index entries))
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
      (r20-rb07:outside-caps (mapcar (quote (lambda (p) (r20-rb07:world p (car row)))) (cadr zone)) caps))
    (foreach
      poly
      source
      (setq
        hit
        (vl-remove-if-not
          (quote (lambda (p) (r20-rb07:same-axis theta (nth 4 p))))
          (r20-rb07:rb2:query (r20-rb07:rbtk:bounds poly) grid-index)))
      (foreach
        poly
        (r20-rb07:subtract-covers poly hit)
        (if
          (> (r20-rb07:area poly) 0.01)
          (setq
            fallback
            (1+ fallback)
            good
            (cons (list nil poly (r20-rb07:rbtk:bounds poly) demand theta (quote demand)) good))))))
  (list good (reverse pending) fallback))

(defun
  r20-rb07:band-box
  (axis fixed span)
  (if
    (= axis 0)
    (list (car span) (car fixed) (cadr span) (cadr fixed))
    (list (car fixed) (car span) (cadr fixed) (cadr span))))

(defun
  r20-rb07:bar-label
  (layer color anchor height label theta style / record out item)
  (setq record (list "text" layer color anchor height label theta 0))
  (if
    (= *r20-rb07-symbol-mode* "TSSD")
    (list (r20-rb07:text layer color anchor height label theta style t))
    (progn
      (foreach
        item
        (r20-rb07:rb4a:label record style)
        (setq
          out
          (cons
            (cond
              ((= (car item) "text") (r20-rb07:text layer color (nth 3 item) height (nth 5 item) theta style nil))
              ((= (car item) "line") (r20-rb07:line layer color (car (nth 3 item)) (cadr (nth 3 item))))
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
  r20-rb07:best-cut
  (leaf axis points holes / box old-area old-hole cut pair x y saving hole-a hole-b score best best-score)
  (setq box (car leaf) old-area (r20-rb07:box-area box) old-hole (r20-rb07:hole-area box holes))
  (foreach
    cut
    (r20-rb07:cuts box axis points holes)
    (if
      (setq pair (r20-rb07:split leaf axis cut))
      (progn
        (setq
          x
          (car pair)
          y
          (cadr pair)
          saving
          (- old-area (r20-rb07:box-area (car x)) (r20-rb07:box-area (car y)))
          hole-a
          (r20-rb07:hole-area (car x) holes)
          hole-b
          (r20-rb07:hole-area (car y) holes))
        (if
          (and
            (r20-rb07:complete-split leaf pair)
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

(defun r20-rb07:box-area (box) (* (r20-rb07:span box 0) (r20-rb07:span box 1)))

(defun
  r20-rb07:candidate-adjacency
  (records / index record zone a b links along across)
  (setq index (r20-rb07:rbtk:index (mapcar (quote (lambda (r) (list (caar r) (cadr r) (nth 2 (car r))))) records)))
  (foreach
    record
    records
    (setq zone (car record) a (nth 2 zone))
    (foreach
      b
      (r20-rb07:rb2:query (mapcar (quote +) a (quote (-1.01 -1.01 1.01 1.01))) index)
      (if
        (and (> (car b) (car zone)) (equal (cadr b) (cadr record)))
        (progn
          (setq along (r20-rb07:overlap a (nth 2 b) 0) across (r20-rb07:overlap a (nth 2 b) 1))
          (if
            (or (and (> along 1.0) (>= across -1.0)) (and (> across 1.0) (>= along -1.0)))
            (setq links (cons (list (car zone) (car b)) (cons (list (car b) (car zone)) links))))))))
  (r20-rb07:rbtk:relations links))

(defun
  r20-rb07:candidate-groups
  (records / index neighbors limit used seed id front member-id group peer result)
  (if
    records
    (progn
      (setq
        index
        (r20-rb07:rbtk:map (mapcar (quote (lambda (record) (cons (caar record) record))) records))
        neighbors
        (r20-rb07:candidate-adjacency records)
        limit
        (apply (quote max) (mapcar (quote caar) records)))
      (foreach
        seed
        records
        (setq id (caar seed))
        (if
          (not (r20-rb07:visited id 1 limit used))
          (progn
            (setq front (list id) used (r20-rb07:visit id 1 limit used) group nil)
            (while
              front
              (setq member-id (car front) front (cdr front) group (cons (r20-rb07:rbtk:get member-id index) group))
              (foreach
                peer
                (r20-rb07:rbtk:get member-id neighbors)
                (if
                  (not (r20-rb07:visited peer 1 limit used))
                  (setq used (r20-rb07:visit peer 1 limit used) front (cons peer front)))))
            (setq result (cons (reverse group) result)))))
      (reverse result))))

(defun
  r20-rb07:candidates
  (rows changes / id row family leaf choice frame poly out)
  (setq id 0)
  (foreach
    row
    rows
    (setq family (car row))
    (foreach
      leaf
      (caddr row)
      (setq id (1+ id) choice (r20-rb07:rbtk:get id changes))
      (if
        (not (eq choice (quote skip)))
        (progn
          (if choice (setq leaf choice))
          (setq
            frame
            (if (nth 5 leaf) (nth 5 leaf) family)
            poly
            (r20-rb07:world (r20-rb07:corners (car leaf)) frame)
            out
            (cons
              (list
                id
                poly
                (r20-rb07:rbtk:bounds poly)
                (cadr (cadr row))
                (cadr family)
                (if (null (nth 5 leaf)) (car leaf))
                (car family))
              out))))))
  (reverse out))

(defun
  r20-rb07:clear-extension
  (box family window protected / world bounds)
  (setq world (r20-rb07:world (r20-rb07:corners box) family) bounds (r20-rb07:rbtk:bounds world))
  (and
    (vl-every (quote (lambda (point) (r20-rb07:inside-window (list nil nil point) window))) world)
    (not
      (vl-some
        (quote (lambda (hit) (> (r20-rb07:area (r20-rb07:rbt:intersection (cadr hit) world)) 1.0)))
        (r20-rb07:rb2:query bounds protected)))))

(defun
  r20-rb07:coalesce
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
    (setq family (car row) record (cadr row) key (r20-rb07:rbtk:angle-key (cadr family)))
    (foreach
      poly
      (nth 2 record)
      (if (< (r20-rb07:rbtk:area poly) 0.0) (setq caps (cons (r20-rb07:world poly family) caps))))
    (foreach
      leaf
      (caddr row)
      (setq id (1+ id))
      (if
        (and (null (nth 4 leaf)) (null (nth 5 leaf)) (null (nth 6 leaf)))
        (setq
          world
          (r20-rb07:world (r20-rb07:corners (car leaf)) family)
          pairs
          (cons (list key (list id world (cadr record) family)) pairs)))))
  (setq
    index
    (r20-rb07:rbtk:relations pairs)
    keys
    (r20-rb07:rbtk:sorted (mapcar (quote car) pairs))
    caps
    (r20-rb07:polygon-index caps))
  (foreach
    key
    keys
    (setq members nil frame (cadr (nth 3 (car (r20-rb07:rbtk:get key index)))))
    (foreach
      entry
      (r20-rb07:rbtk:get key index)
      (setq
        bounds
        (r20-rb07:rbtk:bounds (r20-rb07:rbtk:local-points (cadr entry) (quote (0.0 0.0)) frame))
        members
        (cons (list (list (car entry) nil bounds) (nth 2 entry) nil (nth 3 entry)) members)))
    (foreach
      group
      (r20-rb07:candidate-groups members)
      (if
        (setq bounds (r20-rb07:compact-box group frame window caps))
        (progn
          (setq joined (+ joined (1- (length group))) changes (cons (cons (caaar group) bounds) changes))
          (foreach entry (cdr group) (setq changes (cons (cons (caar entry) (quote skip)) changes)))))))
  (list (r20-rb07:rbtk:map changes) joined))

(defun
  r20-rb07:compact-box
  (group angle window protected / record bounds boxes occupied family world box)
  (if
    (and (cdr group) (<= (length group) 48))
    (progn
      (foreach
        record
        group
        (setq box (nth 2 (car record)) boxes (cons box boxes) bounds (r20-rb07:rbtk:box-union bounds box)))
      (setq occupied (r20-rb07:union-area boxes))
      (if
        (and (> occupied 0.01) (<= (r20-rb07:box-area bounds) (* 1.28 occupied)))
        (progn
          (setq
            family
            (nth 3 (car group))
            world
            (r20-rb07:world (r20-rb07:corners bounds) (list (quote (0.0 0.0)) angle))
            box
            (r20-rb07:rbtk:bounds (r20-rb07:rbtk:local-points world (car family) (cadr family))))
          (if
            (r20-rb07:clear-extension box family window protected)
            (list box nil occupied (> (r20-rb07:box-area bounds) (* 1.15 occupied)))))))))

(defun
  r20-rb07:complete-split
  (leaf pair)
  (<= (abs (- (+ (nth 2 (car pair)) (nth 2 (cadr pair))) (nth 2 leaf))) (max 1.0 (* 1e-07 (nth 2 leaf)))))

(defun
  r20-rb07:contains-box
  (outer inner)
  (and
    (<= (car outer) (+ (car inner) 0.001))
    (<= (cadr outer) (+ (cadr inner) 0.001))
    (>= (nth 2 outer) (- (nth 2 inner) 0.001))
    (>= (nth 3 outer) (- (nth 3 inner) 0.001))))

(defun
  r20-rb07:corners
  (box)
  (list
    (list (car box) (cadr box))
    (list (nth 2 box) (cadr box))
    (list (nth 2 box) (nth 3 box))
    (list (car box) (nth 3 box))))

(defun
  r20-rb07:cover-remainder
  (source candidates holes / polygon leaf id record group pieces group-leaf covers part out)
  (setq id 0)
  (foreach
    polygon
    (r20-rb07:uncovered source candidates)
    (if
      (setq leaf (r20-rb07:leaf (list polygon)))
      (progn
        (setq
          id
          (1+ id)
          record
          (cons (list (list id (cadr leaf) (car leaf) (nth 2 leaf)) (quote (0 0.0)) nil) record)))))
  (foreach
    group
    (r20-rb07:groups record)
    (setq
      pieces
      (mapcar (quote (lambda (entry) (caadr (car entry)))) group)
      group-leaf
      (r20-rb07:leaf pieces)
      covers
      (if
        (<= (r20-rb07:box-area (car group-leaf)) (* 2.5 (nth 2 group-leaf)))
        (list group-leaf)
        (r20-rb07:decompose group-leaf (apply (quote append) pieces) nil 2)))
    (foreach
      part
      covers
      (setq out (cons (list (car part) (cadr part) (nth 2 part) t (> (r20-rb07:hole-area (car part) holes) 1.0)) out))))
  (setq covers (append candidates (reverse out)))
  (foreach
    polygon
    (r20-rb07:uncovered source covers)
    (if
      (setq leaf (r20-rb07:leaf (list polygon)))
      (setq covers (cons (append leaf (list t (> (r20-rb07:hole-area (car leaf) holes) 1.0))) covers))))
  covers)

(defun
  r20-rb07:cut-intervals
  (left right spans / at end out span)
  (setq at left)
  (foreach
    span
    (vl-sort spans (quote r20-rb07:rbtk:less))
    (setq end (min right (car span)))
    (if (> (- end at) 0.001) (setq out (cons (list at end) out)))
    (setq at (max at (cadr span))))
  (if (> (- right at) 0.001) (setq out (cons (list at right) out)))
  (reverse out))

(defun
  r20-rb07:cuts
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
  r20-rb07:decompose
  (leaf points holes depth / result)
  (if (setq result (r20-rb07:search leaf points holes depth nil)) result (r20-rb07:search leaf points holes depth t)))

(defun
  r20-rb07:descend
  (candidate points holes depth relaxed / a b)
  (if
    (and
      candidate
      (setq a (r20-rb07:search (car candidate) points holes (1- depth) relaxed))
      (setq b (r20-rb07:search (cadr candidate) points holes (1- depth) relaxed)))
    (append a b)))

(defun
  r20-rb07:draw
  (geometry / data made attempt)
  (r20-rb07:rbt:need (or (r20-rbwf:tblsearch "APPID" "RB07") (regapp "RB07")) "无法注册05标记。")
  (setq
    attempt
    (vl-catch-all-apply
      (quote
        (lambda
          ()
          (foreach
            data
            geometry
            (r20-rb07:rbt:need
              (r20-rbwf:entmake (if (assoc -3 data) data (append data (quote ((-3 ("RB07" (1000 . "STEP07-1"))))))))
              "无法写入07结果。")
            (setq made (cons (entlast) made)))))
      nil))
  (if
    (vl-catch-all-error-p attempt)
    (progn (foreach data made (entdel data)) (r20-rb07:rbt:need nil "07结果写入失败，已撤回本次图元。"))))

(defun
  r20-rb07:edge-touch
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
          (<= (abs (r20-rb07:rbtk:cross p q u)) (* tol (distance p q)))
          (<= (abs (r20-rb07:rbtk:cross p q v)) (* tol (distance p q))))
        (setq shared t))))
  shared)

(defun
  r20-rb07:fold-strips
  (strips / groups key previous block bounds out)
  (setq groups (r20-rb07:rbtk:relations (mapcar (quote (lambda (b) (list (list (car b) (nth 2 b)) b))) strips)))
  (foreach
    key
    (r20-rb07:rbtk:sorted (mapcar (quote (lambda (b) (list (car b) (nth 2 b)))) strips))
    (if
      (not (equal key previous))
      (progn
        (setq bounds nil previous key)
        (foreach
          block
          (r20-rb07:rbtk:get key groups)
          (if
            (and bounds (equal (nth 3 bounds) (cadr block) 0.001))
            (setq bounds (list (car bounds) (cadr bounds) (nth 2 bounds) (nth 3 block)))
            (progn (if bounds (setq out (cons bounds out))) (setq bounds block))))
        (if bounds (setq out (cons bounds out))))))
  (reverse out))

(defun
  r20-rb07:font
  (requested / small big font style)
  (setq small (findfile "tssdeng.shx") big (findfile "tssdchn.shx"))
  (if (null big) (setq big (findfile "gbcbig.shx")))
  (if
    (and small big)
    (progn
      (setq *r20-rb07-symbol-mode* "TSSD")
      (r20-rb07:rb4a:style
        "RB07-REBAR-TSSD"
        (strcat (vl-filename-base small) (vl-filename-extension small))
        (strcat (vl-filename-base big) (vl-filename-extension big))
        0.7))
    (progn
      (setq font (findfile (strcat (getenv "WINDIR") "/Fonts/simfang.ttf")))
      (if (null font) (setq font (findfile (strcat (getenv "WINDIR") "/Fonts/simsun.ttc"))))
      (r20-rb07:rbt:need font "未找到可显示中文的系统字体，未生成；请检查Windows仿宋或宋体。")
      (setq *r20-rb07-symbol-mode* "GEOMETRY")
      (princ "\n工程钢筋字体不齐：已采用系统中文字体，三级钢符号使用原生图形备用画法。")
      (r20-rb07:rb4a:style "RB07-REBAR-CN" font "" 0.7))))

(defun
  r20-rb07:frame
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
  r20-rb07:groups
  (records / index neighbors limit used seed id front member-id group peer result)
  (if
    records
    (progn
      (setq
        index
        (r20-rb07:rbtk:map (mapcar (quote (lambda (record) (cons (caar record) record))) records))
        neighbors
        (r20-rb07:adjacency records)
        limit
        (apply (quote max) (mapcar (quote caar) records)))
      (foreach
        seed
        records
        (setq id (caar seed))
        (if
          (not (r20-rb07:visited id 1 limit used))
          (progn
            (setq front (list id) used (r20-rb07:visit id 1 limit used) group nil)
            (while
              front
              (setq member-id (car front) front (cdr front) group (cons (r20-rb07:rbtk:get member-id index) group))
              (foreach
                peer
                (r20-rb07:rbtk:get member-id neighbors)
                (if
                  (not (r20-rb07:visited peer 1 limit used))
                  (setq used (r20-rb07:visit peer 1 limit used) front (cons peer front)))))
            (setq result (cons (reverse group) result)))))
      (reverse result))))

(defun
  r20-rb07:handoff-anchor
  (handle / en data)
  (if
    (and
      (eq (type handle) (quote str))
      (setq en (handent handle))
      (setq data (r20-rbwf:entget en (quote ("RBMERGE")))))
    (and (= (cdr (assoc 0 data)) "LWPOLYLINE") (equal (cdr (assoc 1000 (cdadr (assoc -3 data)))) "CELL-MERGE-1"))))

(defun
  r20-rb07:handoff-memory
  (handoff)
  (if (and (listp handoff) (>= (length handoff) 4) (r20-rb07:handoff-anchor (nth 3 handoff))) handoff))

(defun
  r20-rb07:handoff-read
  (/ data content handle value *r20-rb07-record-tail*)
  (if
    (setq data (r20-rbwf:dictsearch (namedobjdict) "RBMERGE_STEP3_V1"))
    (progn
      (setq content (member (quote (1 . "RBMERGE-STEP3-1")) data) handle (cdr (cadr content)))
      (if
        (and content (r20-rb07:handoff-anchor handle))
        (progn
          (setq *r20-rb07-record-tail* (cddr content) value (vl-catch-all-apply (quote r20-rb07:unpack) nil))
          (if
            (and
              (not (vl-catch-all-error-p value))
              (= (length value) 4)
              (null *r20-rb07-record-tail*)
              (numberp (cadr value))
              (> (cadr value) 0))
            (list
              (car value)
              (list (cons (quote spacing) (cadr value)) (cons (quote text-layer) (nth 2 value)))
              (nth 3 value)
              handle)))))))

(defun
  r20-rb07:higher
  (a b / aa bb)
  (setq aa (apply (quote r20-rb07:rbtk:bar-area) (nth 3 a)) bb (apply (quote r20-rb07:rbtk:bar-area) (nth 3 b)))
  (if (equal aa bb 1e-07) (< (car a) (car b)) (> aa bb)))

(defun
  r20-rb07:hole-area
  (box holes / hole area rectangle)
  (setq area 0.0)
  (foreach
    hole
    holes
    (if
      (r20-rb07:rbt:bounds-overlap box (car hole))
      (progn
        (if (null rectangle) (setq rectangle (r20-rb07:corners box)))
        (setq area (+ area (r20-rb07:area (r20-rb07:rbt:intersection (cadr hole) rectangle)))))))
  area)

(defun
  r20-rb07:hole-split
  (leaf holes / box hole axis cut parts left right safe best best-safe)
  (setq box (car leaf))
  (foreach
    hole
    holes
    (if
      (> (r20-rb07:hole-area box (list hole)) 1.0)
      (foreach
        axis
        (quote (1 0))
        (foreach
          cut
          (list (nth axis (car hole)) (nth (+ axis 2) (car hole)))
          (if
            (and
              (< (+ (nth axis box) 0.01) cut (- (nth (+ axis 2) box) 0.01))
              (setq parts (r20-rb07:split leaf axis cut))
              (r20-rb07:complete-split leaf parts))
            (progn
              (setq
                left
                (car parts)
                right
                (cadr parts)
                safe
                (+
                  (if (<= (r20-rb07:hole-area (car left) holes) 1.0) (nth 2 left) 0.0)
                  (if (<= (r20-rb07:hole-area (car right) holes) 1.0) (nth 2 right) 0.0)))
              (if (or (null best) (> safe best-safe)) (setq best parts best-safe safe))))))))
  best)

(defun
  r20-rb07:in-window
  (zone family box)
  (vl-every
    (quote
      (lambda
        (poly)
        (vl-every
          (quote
            (lambda
              (point)
              (r20-rb07:inside-window (list nil nil (r20-rb07:rbtk:world-point point (car family) (cadr family))) box)))
          poly)))
    (cadr zone)))

(defun r20-rb07:inside-window (number box) (r20-rb07:rbz:within (trans (append (nth 2 number) (quote (0.0))) 0 1) box))

(defun
  r20-rb07:join-bands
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
  (setq groups (r20-rb07:rbtk:relations entries))
  (foreach
    key
    (r20-rb07:rbtk:sorted (mapcar (quote car) entries))
    (if
      (not (equal prior key))
      (progn
        (setq prior key block nil)
        (foreach
          span
          (r20-rb07:rbtk:get key groups)
          (if
            (and block (equal (cadr block) (car span) 1e-07))
            (setq block (list (car block) (cadr span)))
            (progn (if block (setq out (cons (r20-rb07:band-box axis key block) out))) (setq block span))))
        (if block (setq out (cons (r20-rb07:band-box axis key block) out))))))
  out)

(defun
  r20-rb07:join-results
  (rectangles / entries rect key prior groups group first theta origin boxes count box poly out id)
  (setq id 0)
  (foreach
    rect
    rectangles
    (setq key (cons (r20-rb07:rbtk:angle-key (nth 4 rect)) (nth 3 rect)) entries (cons (list key rect) entries)))
  (setq groups (r20-rb07:rbtk:relations entries))
  (foreach
    key
    (r20-rb07:rbtk:sorted (mapcar (quote car) entries))
    (if
      (not (equal prior key))
      (progn
        (setq
          prior
          key
          group
          (r20-rb07:rbtk:get key groups)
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
                  (r20-rb07:shift-box (nth 5 item) (car (r20-rb07:rbtk:local-points (list (nth 6 item)) origin theta)))
                  nil)))
            group))
        (if
          (member nil boxes)
          (foreach rect group (setq id (1+ id) out (cons (cons id (cdr rect)) out)))
          (progn
            (setq count 0)
            (while
              (/= count (length boxes))
              (setq count (length boxes) boxes (r20-rb07:join-bands (r20-rb07:join-bands boxes 0) 1)))
            (foreach
              box
              boxes
              (setq
                id
                (1+ id)
                poly
                (r20-rb07:world (r20-rb07:corners box) (list origin theta))
                out
                (cons (list id poly (r20-rb07:rbtk:bounds poly) (nth 3 first) theta box origin) out))))))))
  (reverse out))

(defun
  r20-rb07:larger-first
  (a b / sa sb aa ab)
  (setq
    sa
    (cadr (cadr a))
    sb
    (cadr (cadr b))
    aa
    (apply (quote r20-rb07:rbtk:bar-area) sa)
    ab
    (apply (quote r20-rb07:rbtk:bar-area) sb))
  (if (= aa ab) (< (car (caadr a)) (car (caadr b))) (> aa ab)))

(defun
  r20-rb07:leaf
  (pieces / poly bounds area)
  (setq area 0.0)
  (foreach
    poly
    pieces
    (setq bounds (r20-rb07:rbtk:box-union bounds (r20-rb07:rbtk:bounds poly)) area (+ area (r20-rb07:area poly))))
  (if (> area 0.01) (list bounds pieces area)))

(defun
  r20-rb07:line
  (layer color a b)
  (list
    (quote (0 . "LINE"))
    (quote (100 . "AcDbEntity"))
    (cons 8 layer)
    (cons 62 color)
    (quote (100 . "AcDbLine"))
    (cons 10 (append a (quote (0.0))))
    (cons 11 (append b (quote (0.0))))))

(defun r20-rb07:local-box (poly origin theta) (r20-rb07:rbtk:bounds (r20-rb07:rbtk:local-points poly origin theta)))

(defun
  r20-rb07:local-caps
  (zone family index / world local poly entry caps)
  (setq world (r20-rb07:rbtk:bounds (r20-rb07:world (r20-rb07:corners (nth 2 zone)) family)))
  (foreach
    entry
    (r20-rb07:rb2:query world index)
    (setq poly (r20-rb07:rbtk:local-points (cadr entry) (car family) (cadr family)) local (r20-rb07:rbtk:bounds poly))
    (if (r20-rb07:rbt:bounds-overlap (nth 2 zone) local) (setq caps (cons (list local poly) caps))))
  caps)

(defun
  r20-rb07:local-patch
  (leaf loops holes / box minimum poly tail a b skew)
  (setq box (car leaf) minimum (min (r20-rb07:span box 0) (r20-rb07:span box 1)))
  (if
    (and
      (<= (length (cadr leaf)) 6)
      (<= (r20-rb07:box-area box) (* 2.5 (nth 2 leaf)))
      (<= (r20-rb07:hole-area box holes) 1.0))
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
  r20-rb07:made
  (/ ss i data entities)
  (setq ss (r20-rbwf:ssget "_X" (quote ((8 . "RB07-*") (410 . "Model") (-3 ("RB07"))))) i 0)
  (repeat
    (if ss (sslength ss) 0)
    (setq data (ssname ss i) i (1+ i))
    (if
      (equal (cdr (assoc 1000 (cdadr (assoc -3 (r20-rbwf:entget data (quote ("RB07"))))))) "STEP07-1")
      (setq entities (cons data entities))))
  entities)

(defun
  r20-rb07:missing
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
  (setq cover (r20-rb07:rbtk:index rectangles) prior (r20-rb07:rbtk:index baseline) new-area 0.0 old-area 0.0)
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
              (r20-rb07:same-axis theta (nth 4 p))
              (>= (+ 1e-07 (apply (quote r20-rb07:rbtk:bar-area) (nth 3 p))) demand))))
        (r20-rb07:rb2:query (nth 2 item) cover)))
    (setq insufficient (r20-rb07:subtract-covers (cadr item) hit))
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
                  (r20-rb07:same-axis theta (nth 4 p))
                  (>= (+ 1e-07 (apply (quote r20-rb07:rbtk:bar-area) (nth 3 p))) demand))))
            (r20-rb07:rb2:query (nth 2 item) prior)))
        (foreach
          poly
          insufficient
          (if
            (> (r20-rb07:area poly) 0.01)
            (progn
              (setq
                extra
                (max
                  0.0
                  (min
                    (r20-rb07:area poly)
                    (-
                      (r20-rb07:area poly)
                      (apply (quote +) (mapcar (quote r20-rb07:area) (r20-rb07:subtract-covers poly previous))))))
                new-area
                (+ new-area extra)
                old-area
                (+ old-area (- (r20-rb07:area poly) extra))
                misses
                (cons poly misses))))))))
  (list (reverse misses) old-area new-area))

(defun r20-rb07:near (box) (list (- (car box) 0.01) (- (cadr box) 0.01) (+ (nth 2 box) 0.01) (+ (nth 3 box) 0.01)))

(defun
  r20-rb07:notch-split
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
        (r20-rb07:box-area (car candidate))
        limit
        (* 0.95 original)
        tail
        (cons (last loop) (append loop (list (car loop)))))
      (while
        (cddr tail)
        (setq vertex (cadr tail))
        (if
          (< (r20-rb07:rbtk:cross (car tail) vertex (caddr tail)) -0.01)
          (foreach
            axis
            (quote (1 0))
            (setq cut (nth axis vertex))
            (if
              (and
                (not (member (list axis cut) tried))
                (setq pair (r20-rb07:split leaf axis cut))
                (r20-rb07:complete-split leaf pair)
                (<= (r20-rb07:hole-area (caar pair) holes) 1.0)
                (<= (r20-rb07:hole-area (caadr pair) holes) 1.0)
                (< (setq area (+ (r20-rb07:box-area (caar pair)) (r20-rb07:box-area (caadr pair)))) limit))
              (if
                (= axis 1)
                (if (or (null parallel-area) (< area parallel-area)) (setq parallel pair parallel-area area))
                (if (or (null across-area) (< area across-area)) (setq across pair across-area area))))
            (setq tried (cons (list axis cut) tried))))
        (setq tail (cdr tail)))))
  (setq best (if (and parallel (or (null across) (<= parallel-area (* 1.01 across-area)))) parallel across))
  (mapcar
    (quote (lambda (part) (append part (list (> (r20-rb07:box-area (car part)) (* 1.15 (nth 2 part))) nil nil t))))
    best))

(defun
  r20-rb07:outside-caps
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
              (r20-rb07:rbt:bounds-overlap (r20-rb07:rbtk:bounds piece) (car cap))
              (> (r20-rb07:area (r20-rb07:rbt:intersection piece (cadr cap))) 0.01))
            (r20-rb07:rbt:subtract piece (cadr cap))
            (list piece))
          parts)))
    (setq pieces (reverse parts)))
  pieces)

(defun r20-rb07:overlap (a b axis) (- (min (nth (+ axis 2) a) (nth (+ axis 2) b)) (max (nth axis a) (nth axis b))))

(defun
  r20-rb07:plan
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
  (setq clipped 0 cap-index (r20-rb07:polygon-index caps))
  (foreach
    family
    (caar handoff)
    (setq local-window (r20-rb07:window-in-family box family) local-bounds (r20-rb07:rbtk:bounds local-window))
    (foreach
      record
      (nth 2 family)
      (setq zone (car record))
      (cond
        ((r20-rb07:in-window zone family box) (setq selected (cons (list family record) selected)))
        ((and
            (r20-rb07:rbt:bounds-overlap (nth 2 zone) local-bounds)
            (vl-some
              (quote (lambda (poly) (> (r20-rb07:area (r20-rb07:rbt:intersection poly local-window)) 1.0)))
              (cadr zone)))
          (setq clipped (1+ clipped))))))
  (setq protected caps)
  (foreach
    entry
    selected
    (foreach
      poly
      (nth 2 (cadr entry))
      (if (< (r20-rb07:rbtk:area poly) 0.0) (setq protected (cons (r20-rb07:world poly (car entry)) protected)))))
  (setq protected (r20-rb07:polygon-index protected))
  (foreach
    entry
    (vl-sort selected (quote r20-rb07:larger-first))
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
        (quote (lambda (poly) (list (r20-rb07:rbtk:bounds poly) poly)))
        (vl-remove-if-not (quote (lambda (p) (< (r20-rb07:rbtk:area p) 0.0))) loops))
      local-caps
      (r20-rb07:local-caps zone family cap-index)
      source
      (r20-rb07:outside-caps (cadr zone) local-caps)
      leaf
      (r20-rb07:leaf source)
      hole
      (append hole local-caps)
      tilted
      (if leaf (r20-rb07:tilted-leaf leaf loops family box protected))
      candidates
      (cond (tilted (list tilted)) (leaf (r20-rb07:local-patch leaf loops hole))))
    (if (and leaf (null candidates)) (setq candidates (r20-rb07:decompose leaf points hole 3)))
    (if (and leaf hole (null candidates)) (setq candidates (r20-rb07:around-holes leaf points hole 5)))
    (if
      (and
        (car candidates)
        (null (cdr candidates))
        (setq split (r20-rb07:notch-split leaf loops (car candidates) hole)))
      (setq candidates split))
    (if (and leaf (null tilted)) (setq candidates (r20-rb07:cover-remainder source candidates hole)))
    (setq rows (cons (list family record candidates (if leaf (nth 2 leaf) 0.0) 0.0) rows)))
  (list (reverse rows) clipped))

(defun
  r20-rb07:polygon-index
  (polygons / id polygon entries)
  (setq id 0)
  (foreach polygon polygons (setq id (1+ id) entries (cons (list id polygon (r20-rb07:rbtk:bounds polygon)) entries)))
  (r20-rb07:rbtk:index entries))

(defun
  r20-rb07:protected
  (rows caps / row family poly holes cells index id hole neighbors)
  (setq id 0)
  (foreach
    row
    rows
    (setq family (car row))
    (foreach
      poly
      (nth 2 (cadr row))
      (if (< (r20-rb07:rbtk:area poly) 0.0) (setq holes (cons (list (r20-rb07:world poly family) (cadr family)) holes))))
    (foreach
      poly
      (cadr (car (cadr row)))
      (setq
        poly
        (r20-rb07:world poly family)
        id
        (1+ id)
        cells
        (cons (list id poly (r20-rb07:rbtk:bounds poly) (cadr family)) cells))))
  (setq index (r20-rb07:rbtk:index cells))
  (foreach
    hole
    holes
    (setq
      poly
      (car hole)
      neighbors
      (vl-remove-if-not
        (quote (lambda (cell) (r20-rb07:same-axis (cadr hole) (nth 3 cell))))
        (r20-rb07:rb2:query (r20-rb07:rbtk:bounds poly) index)))
    (if
      (vl-some (quote (lambda (part) (> (r20-rb07:area part) 0.01))) (r20-rb07:subtract-covers poly neighbors))
      (setq caps (cons poly caps))))
  (r20-rb07:polygon-index caps))

(defun
  r20-rb07:protected-cutters
  (box origin theta obstacles / obstacle local edges ys y0 y1 band hit cuts edge a b drift divisions dy i)
  (foreach
    obstacle
    obstacles
    (setq
      local
      (r20-rb07:rbtk:local-points (cadr obstacle) origin theta)
      edges
      (r20-rb07:rbt:intersection local (r20-rb07:corners box)))
    (if
      (> (r20-rb07:area edges) 0.01)
      (progn
        (setq ys (r20-rb07:rbtk:sorted (mapcar (quote cadr) edges)))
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
                  (r20-rb07:rbt:intersection edges (r20-rb07:corners band))
                  i
                  (1+ i))
                (if (> (r20-rb07:area hit) 0.01) (setq cuts (cons (r20-rb07:rbtk:bounds hit) cuts))))))))))
  cuts)

(defun r20-rb07:rb2:g (k p) (cdr (assoc k p)))

(defun
  r20-rb07:rb2:query
  (box tree / out cell)
  (if
    (and tree (r20-rb07:rbt:bounds-overlap box (car tree)))
    (if
      (cadr tree)
      (progn
        (foreach cell (cadr tree) (if (r20-rb07:rbt:bounds-overlap box (nth 2 cell)) (setq out (cons cell out))))
        out)
      (append (r20-rb07:rb2:query box (nth 2 tree)) (r20-rb07:rb2:query box (nth 3 tree))))))

(defun
  r20-rb07:rb42:cap-name
  (layer / upper)
  (setq upper (strcase layer))
  (or (wcmatch layer "*承台*,*承臺*") (wcmatch upper "*PILE*CAP*,CAP,CAPS,CT")))

(defun
  r20-rb07:rb4a:label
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
        (r20-rb07:rb4a:textbox prefix h style)
        rightbox
        (r20-rb07:rb4a:textbox suffix h style)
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
        (r20-rb07:rbtk:world-point (list (+ lw gap (/ glyph 2.0)) (* h 0.47)) start ang))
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
                      (r20-rb07:rbtk:world-point
                        q
                        (r20-rb07:rbtk:world-point (list (+ lw gap (/ glyph 2.0)) 0.0) start ang)
                        ang)))
                  v))))))
      (setq point (polar start ang (- (+ lw (* 2.0 gap) glyph) (caar rightbox))))
      (append result (list (list "text" layer color point h suffix ang 0))))))

(defun
  r20-rb07:rb4a:style
  (base font big width / candidate n d)
  (setq candidate base n 0)
  (while
    (and
      (setq d (r20-rbwf:tblsearch "STYLE" candidate))
      (not
        (and
          (= (strcase (cdr (assoc 3 d))) (strcase font))
          (= (strcase (if (assoc 4 d) (cdr (assoc 4 d)) "")) (strcase big))
          (< (abs (- (cdr (assoc 41 d)) width)) 1e-08)
          (= (cdr (assoc 70 d)) 0)
          (= (cdr (assoc 71 d)) 0))))
    (setq n (1+ n) candidate (strcat base "-" (itoa n)))
    (r20-rb07:rbt:need (< n 100) "标注字体样式名称冲突过多，未生成。"))
  (if
    (null d)
    (r20-rb07:rbt:need
      (r20-rbwf:entmake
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
  r20-rb07:rb4a:textbox
  (s height style / box)
  (setq
    box
    (textbox
      (list
        (quote (0 . "TEXT"))
        (cons 1 s)
        (cons 7 style)
        (cons 40 height)
        (cons 41 (r20-rb07:rb4a:width style))
        (quote (50 . 0.0))
        (quote (72 . 0))
        (quote (73 . 0)))))
  (r20-rb07:rbt:need box "无法测量附加筋标注，未生成。")
  box)

(defun
  r20-rb07:rb4a:width
  (style / d)
  (setq d (r20-rbwf:tblsearch "STYLE" style))
  (if (assoc 41 d) (cdr (assoc 41 d)) 0.7))

(defun
  r20-rb07:rbt:bounds-overlap
  (a b)
  (and (< (car a) (nth 2 b)) (< (car b) (nth 2 a)) (< (cadr a) (nth 3 b)) (< (cadr b) (nth 3 a))))

(defun
  r20-rb07:rbt:clean-poly
  (ps / result p)
  (foreach p ps (if (or (null result) (> (distance p (car result)) 1e-05)) (setq result (cons p result))))
  (setq result (reverse result))
  (if
    (and (> (length result) 1) (< (distance (car result) (last result)) 1e-05))
    (setq result (reverse (cdr (reverse result)))))
  (if (and (>= (length result) 3) (> (abs (r20-rb07:rbtk:area result)) 0.0001)) result))

(defun
  r20-rb07:rbt:half
  (ps a b sign / out prev dp dc curr ratio hit)
  (if
    ps
    (progn
      (setq prev (last ps) dp (* sign (r20-rb07:rbtk:cross a b prev)))
      (foreach
        curr
        ps
        (setq dc (* sign (r20-rb07:rbtk:cross a b curr)))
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
      (r20-rb07:rbt:clean-poly (reverse out)))))

(defun
  r20-rb07:rbt:intersection
  (subject clip / tail remaining)
  (if (< (r20-rb07:rbtk:area clip) 0.0) (setq clip (reverse clip)))
  (setq remaining subject tail (append clip (list (car clip))))
  (while
    (and remaining (cdr tail))
    (setq remaining (r20-rb07:rbt:half remaining (car tail) (cadr tail) 1.0) tail (cdr tail)))
  remaining)

(defun r20-rb07:rbt:need (test message) (if (not test) (r20-rb07:rbtk:fail message)))

(defun
  r20-rb07:rbt:subtract
  (subject cutter / remaining out outside tail)
  (if (< (r20-rb07:rbtk:area cutter) 0.0) (setq cutter (reverse cutter)))
  (setq remaining subject tail (append cutter (list (car cutter))))
  (while
    (and remaining (cdr tail))
    (setq outside (r20-rb07:rbt:half remaining (car tail) (cadr tail) -1.0))
    (if outside (setq out (cons outside out)))
    (setq remaining (r20-rb07:rbt:half remaining (car tail) (cadr tail) 1.0) tail (cdr tail)))
  (reverse out))

(defun
  r20-rb07:rbtf:locked
  (layer / data)
  (setq data (r20-rbwf:tblsearch "LAYER" layer))
  (or (null data) (/= 0 (logand 4 (cdr (assoc 70 data))))))

(defun
  r20-rb07:rbtio:ensure-layer
  (name color)
  (if
    (r20-rbwf:tblsearch "LAYER" name)
    (not (r20-rb07:rbtf:locked name))
    (r20-rbwf:entmake
      (list
        (quote (0 . "LAYER"))
        (quote (100 . "AcDbSymbolTableRecord"))
        (quote (100 . "AcDbLayerTableRecord"))
        (cons 2 name)
        (quote (70 . 0))
        (cons 62 color)
        (quote (6 . "Continuous"))))))

(defun r20-rb07:rbtk:angle-key (angle) (r20-rb07:rbtk:round-even (/ (r20-rb07:rbtk:axis-angle angle) 1e-06)))

(defun
  r20-rb07:rbtk:area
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
  r20-rb07:rbtk:axis-angle
  (angle)
  (setq angle (rem angle pi))
  (if (< angle 0.0) (setq angle (+ angle pi)))
  (if (< (min angle (- pi angle)) 1e-10) 0.0 angle))

(defun r20-rb07:rbtk:bar-area (diameter spacing) (/ (* (/ (* pi (* diameter diameter)) 4.0) 1000.0) spacing))

(defun
  r20-rb07:rbtk:bounds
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
  r20-rb07:rbtk:box-union
  (a b)
  (if a (list (min (car a) (car b)) (min (cadr a) (cadr b)) (max (nth 2 a) (nth 2 b)) (max (nth 3 a) (nth 3 b))) b))

(defun
  r20-rb07:rbtk:cross
  (a b c)
  (- (* (- (car b) (car a)) (- (cadr c) (cadr b))) (* (- (cadr b) (cadr a)) (- (car c) (car b)))))

(defun r20-rb07:rbtk:drop (n items) (repeat n (setq items (cdr items))) items)

(defun r20-rb07:rbtk:fail (message) (setq *r20-rbwf-last-error* message) (setq *r20-rb07-rbtk-last-error* message) (exit))

(defun
  r20-rb07:rbtk:get
  (key tree / found result entry)
  (while
    (and tree (not found))
    (setq entry (car tree))
    (cond
      ((equal key (car entry)) (setq result (cdr entry) found t))
      ((r20-rb07:rbtk:less key (car entry)) (setq tree (cadr tree)))
      (t (setq tree (caddr tree)))))
  result)

(defun
  r20-rb07:rbtk:index
  (cells / box cell axis ordered half left right)
  (foreach cell cells (setq box (r20-rb07:rbtk:box-union box (nth 2 cell))))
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
        (r20-rb07:rbtk:index (r20-rb07:rbtk:take half ordered))
        right
        (r20-rb07:rbtk:index (r20-rb07:rbtk:drop half ordered)))
      (list box nil left right))))

(defun
  r20-rb07:rbtk:less
  (a b)
  (cond
    ((equal a b) nil)
    ((and (listp a) (listp b))
      (while (and a b (equal (car a) (car b))) (setq a (cdr a) b (cdr b)))
      (cond ((null a) (not (null b))) ((null b) nil) (t (r20-rb07:rbtk:less (car a) (car b)))))
    (t (< a b))))

(defun
  r20-rb07:rbtk:local-points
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
  r20-rb07:rbtk:map
  (entries / *r20-rb07-rbtk-map-tail*)
  (setq *r20-rb07-rbtk-map-tail* (vl-sort entries (quote (lambda (a b) (r20-rb07:rbtk:less (car a) (car b))))))
  (r20-rb07:rbtk:map-count (length *r20-rb07-rbtk-map-tail*)))

(defun
  r20-rb07:rbtk:map-count
  (n / left entry right half)
  (if
    (> n 0)
    (progn
      (setq
        half
        (fix (/ n 2))
        left
        (r20-rb07:rbtk:map-count half)
        entry
        (car *r20-rb07-rbtk-map-tail*)
        *r20-rb07-rbtk-map-tail*
        (cdr *r20-rb07-rbtk-map-tail*)
        right
        (r20-rb07:rbtk:map-count (- n half 1)))
      (list entry left right))))

(defun
  r20-rb07:rbtk:readable
  (angle)
  (setq angle (rem angle (* 2.0 pi)))
  (if (< angle 0) (setq angle (+ angle (* 2.0 pi))))
  (if (and (> angle (/ pi 2.0)) (<= angle (* pi 1.5))) (rem (+ angle pi) (* 2.0 pi)) angle))

(defun
  r20-rb07:rbtk:relations
  (pairs / ordered key vals entries pair)
  (setq ordered (r20-rb07:rbtk:sorted pairs))
  (while
    ordered
    (setq key (caar ordered) vals nil)
    (while (and ordered (equal key (caar ordered))) (setq vals (cons (cadar ordered) vals) ordered (cdr ordered)))
    (setq entries (cons (cons key (reverse vals)) entries)))
  (r20-rb07:rbtk:map entries))

(defun
  r20-rb07:rbtk:round-even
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

(defun r20-rb07:rbtk:sorted (items) (vl-sort items (quote r20-rb07:rbtk:less)))

(defun r20-rb07:rbtk:take (n items / out) (repeat n (setq out (cons (car items) out) items (cdr items))) (reverse out))

(defun
  r20-rb07:rbtk:vertices
  (data / points pair valid signs n tail value)
  (setq
    valid
    (and
      (= (cdr (assoc 0 data)) "LWPOLYLINE")
      (assoc 70 data)
      (/= 0 (logand 1 (cdr (assoc 70 data))))
      (r20-rb07:rbtk:xy data)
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
          (r20-rb07:rbtk:cross (car tail) (cadr tail) (caddr tail))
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
  r20-rb07:rbtk:world-point
  (p origin angle)
  (list
    (+ (car origin) (* (cos angle) (car p)) (- (* (sin angle) (cadr p))))
    (+ (cadr origin) (* (sin angle) (car p)) (* (cos angle) (cadr p)))))

(defun
  r20-rb07:rbtk:xy
  (data / normal)
  (setq normal (cdr (assoc 210 data)))
  (or (null normal) (equal normal (quote (0.0 0.0 1.0)) 1e-09)))

(defun
  r20-rb07:rbz:within
  (point box)
  (and box (<= (car box) (car point) (nth 2 box)) (<= (cadr box) (cadr point) (nth 3 box))))

(defun
  r20-rb07:read-caps
  (box / world ss i data layer custom polygon caps)
  (setq
    world
    (r20-rb07:rbtk:bounds (mapcar (quote (lambda (pt) (trans pt 1 0))) (r20-rb07:corners box)))
    custom
    (r20-rb07:rb2:g (quote ct-layers) *r20-rbcell-settings*)
    ss
    (r20-rbwf:ssget "_X" (quote ((0 . "LWPOLYLINE") (410 . "Model"))))
    i
    0)
  (repeat
    (if ss (sslength ss) 0)
    (setq data (r20-rbwf:entget (ssname ss i) nil) i (1+ i) layer (cdr (assoc 8 data)))
    (if
      (and
        (r20-rbwf:cap-layer layer (r20-rb07:rb42:cap-name layer) custom)
        (setq polygon (r20-rb07:rbtk:vertices data))
        (r20-rb07:rbt:bounds-overlap world (r20-rb07:rbtk:bounds polygon)))
      (setq caps (cons polygon caps))))
  caps)

(defun
  r20-rb07:read-grid
  (window settings / ss i data values poly bounds rows key previous entry unique)
  (setq
    ss
    (r20-rbwf:ssget
      "_X"
      (quote ((0 . "LWPOLYLINE") (8 . "RBCELL-DEMAND,RBCELL-CHECK") (410 . "Model") (-3 ("RBCELL")))))
    i
    0)
  (repeat
    (if ss (sslength ss) 0)
    (setq data (r20-rbwf:entget (ssname ss i) (quote ("RBCELL"))) i (1+ i))
    (if
      (and
        (setq values (r20-rb07:record data))
        (equal (nth 2 values) (r20-rb07:rb2:g (quote spacing) settings) 1e-08)
        (equal (strcase (nth 4 values)) (strcase (r20-rb07:rb2:g (quote text-layer) settings)))
        (r20-rb07:rbtk:xy data)
        (or (null (assoc 38 data)) (equal (cdr (assoc 38 data)) 0.0 1e-07))
        (= 1 (logand 1 (cdr (assoc 70 data))))
        (not (vl-some (quote (lambda (p) (and (= (car p) 42) (/= (cdr p) 0.0)))) data))
        (setq poly (mapcar (quote cdr) (vl-remove-if-not (quote (lambda (p) (= (car p) 10))) data)))
        (>= (length poly) 3)
        (vl-every (quote (lambda (p) (r20-rb07:inside-window (list nil nil p) window))) poly))
      (setq
        bounds
        (r20-rb07:rbtk:bounds poly)
        key
        (list
          (r20-rb07:rbtk:sorted poly)
          (r20-rb07:rbtk:angle-key (nth 3 values))
          (nth 1 values)
          (vl-symbol-name (car values)))
        rows
        (cons (list key poly bounds (nth 1 values) (nth 3 values) (car values)) rows))))
  (foreach
    entry
    (vl-sort rows (quote (lambda (a b) (r20-rb07:rbtk:less (car a) (car b)))))
    (if (not (equal (car entry) previous)) (setq previous (car entry) unique (cons entry unique))))
  (reverse unique))

(defun
  r20-rb07:record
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
          (r20-rb07:rbtk:axis-angle (atan (cadr axis) (car axis)))
          layer)))))

(defun
  r20-rb07:rect-difference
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
      (setq ys (r20-rb07:rbtk:sorted ys))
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
              (r20-rb07:cut-intervals (car box) (nth 2 box) spans)
              (setq slices (cons (list (car span) lo (cadr span) hi) slices))))))
      (r20-rb07:fold-strips slices))))

(defun
  r20-rb07:rectangle
  (id box spec theta origin / poly)
  (setq poly (r20-rb07:world (r20-rb07:corners box) (list origin theta)))
  (list id poly (r20-rb07:rbtk:bounds poly) spec theta box origin))

(defun
  r20-rb07:resolve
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
  (setq index (r20-rb07:rbtk:index candidates) id 0 cut-count 0 tilted 0 protected-count 0 mixed 0 fallback 0)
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
        (setq envelope (r20-rb07:local-box poly origin theta))
        (if
          (and
            (<= (r20-rb07:box-area envelope) (* 2.5 (r20-rb07:area poly)))
            (r20-rb07:clear-extension envelope (list origin theta) *r20-rb07-recovery-window* protected)
            (setq part (r20-rb07:world (r20-rb07:corners envelope) (list origin theta)))
            (not
              (vl-some
                (quote (lambda (p) (and (not (r20-rb07:same-axis theta (nth 4 p))) (r20-rb07:touches-area part (cadr p)))))
                (r20-rb07:rb2:query (r20-rb07:rbtk:bounds part) index))))
          (setq box envelope fallback (1+ fallback)))))
    (setq
      reason
      (cond
        ((null box) (setq tilted (1+ tilted)))
        ((vl-some
            (quote (lambda (p) (and (not (r20-rb07:same-axis theta (nth 4 p))) (r20-rb07:touches-area poly (cadr p)))))
            (r20-rb07:rb2:query (nth 2 candidate) index))
          (setq mixed (1+ mixed)))))
    (if
      reason
      (setq checks (cons poly checks))
      (progn
        (setq
          cutters
          (r20-rb07:protected-cutters
            box
            origin
            theta
            (r20-rb07:rb2:query (r20-rb07:rbtk:bounds (r20-rb07:world (r20-rb07:corners box) (list origin theta))) protected)))
        (if cutters (setq protected-count (1+ protected-count)))
        (foreach
          part
          (r20-rb07:rect-difference box cutters)
          (setq id (1+ id) clean (cons (r20-rb07:rectangle id part spec theta origin) clean))))))
  (setq clean (reverse clean) index (r20-rb07:rbtk:index clean) id 0)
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
      (r20-rb07:rb2:query (nth 2 candidate) index)
      (if
        (and (r20-rb07:same-axis theta (nth 4 hit)) (r20-rb07:higher hit candidate))
        (progn
          (setq part (r20-rb07:local-box (cadr hit) origin theta))
          (if
            (and (> (r20-rb07:overlap box part 0) 0.001) (> (r20-rb07:overlap box part 1) 0.001))
            (setq cutters (cons part cutters))))))
    (if cutters (setq cut-count (1+ cut-count)))
    (foreach
      part
      (r20-rb07:rect-difference box cutters)
      (setq id (1+ id) result (cons (r20-rb07:rectangle id part spec theta origin) result))))
  (setq clean (r20-rb07:join-results (reverse result)))
  (list
    clean
    (reverse checks)
    cut-count
    (list tilted protected-count mixed)
    (- (length result) (length clean))
    fallback))

(defun r20-rb07:same-axis (a b) (equal (r20-rb07:rbtk:angle-key a) (r20-rb07:rbtk:angle-key b)))

(defun
  r20-rb07:search
  (leaf points holes depth relaxed / box hole extra result)
  (setq box (car leaf) hole (r20-rb07:hole-area box holes) extra (- (r20-rb07:box-area box) (nth 2 leaf)))
  (cond
    ((and
        (<= hole 1.0)
        (or
          (<= extra (max 1.0 (* 0.15 (nth 2 leaf))))
          (and (<= extra (* 0.25 (nth 2 leaf))) (r20-rb07:shallow-strip leaf))))
      (list leaf))
    (t
      (if
        (> depth 0)
        (if
          (null (setq result (r20-rb07:descend (r20-rb07:best-cut leaf 1 points holes) points holes depth relaxed)))
          (setq result (r20-rb07:descend (r20-rb07:best-cut leaf 0 points holes) points holes depth relaxed))))
      (cond (result result) ((and relaxed (<= hole 1.0)) (list (append leaf (quote (t)))))))))

(defun
  r20-rb07:shallow-strip
  (leaf / box axis thickness core core-area covered polygon)
  (setq box (car leaf) axis (if (> (r20-rb07:span box 0) (r20-rb07:span box 1)) 1 0) thickness (r20-rb07:span box axis))
  (setq
    core
    (if
      (= axis 0)
      (list (+ (car box) (* 0.2 thickness)) (cadr box) (- (nth 2 box) (* 0.2 thickness)) (nth 3 box))
      (list (car box) (+ (cadr box) (* 0.2 thickness)) (nth 2 box) (- (nth 3 box) (* 0.2 thickness))))
    core-area
    (r20-rb07:box-area core)
    core
    (r20-rb07:corners core)
    covered
    0.0)
  (foreach polygon (cadr leaf) (setq covered (+ covered (r20-rb07:area (r20-rb07:rbt:intersection polygon core)))))
  (>= covered (- core-area (max 1.0 (* 1e-07 core-area)))))

(defun r20-rb07:shift-box (box offset) (mapcar (quote +) box (append offset offset)))

(defun
  r20-rb07:sketch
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
    (r20-rb07:rbtk:world-point (list x y) origin theta)
    a
    (r20-rb07:rbtk:world-point (list l y) origin theta)
    z
    (r20-rb07:rbtk:world-point (list r y) origin theta)
    depth
    (min 200.0 (* 0.2 across) (* 0.2 net-length))
    width
    (min 50.0 (* 0.14 (min net-length across)))
    readable
    (r20-rb07:rbtk:readable theta)
    side
    (+ readable (/ pi 2.0))
    c
    (r20-rb07:rbtk:world-point (list x b) origin theta)
    d
    (r20-rb07:rbtk:world-point (list x top) origin theta)
    label
    (strcat "附加" face ": %%132" (itoa (car (nth 3 rect))) "@" (rtos (cadr (nth 3 rect)) 2 2))
    length-label
    (rtos net-length 2 0)
    label-box
    (r20-rb07:rb4a:textbox (if (= *r20-rb07-symbol-mode* "TSSD") label (vl-string-subst "OO" "%%132" label)) 1.0 style)
    size
    (min 150.0 (/ (* 0.65 net-length) (- (caadr label-box) (caar label-box))) (* 0.2 across))
    layer-data
    (list
      (r20-rb07:frame (cadr rect) range-layer)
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
        (r20-rb07:rb4a:textbox length-label (* 0.85 size) style)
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
          (r20-rb07:line layer 2 c d)
          (r20-rb07:arrow layer 2 c (- theta (/ pi 2.0)) depth)
          (r20-rb07:arrow layer 2 d (+ theta (/ pi 2.0)) depth)
          (r20-rb07:line layer 3 dim-a dim-left)
          (r20-rb07:line layer 3 dim-right dim-b)
          (r20-rb07:line layer 3 a (polar dim-a (+ side pi) (* 0.3 size)))
          (r20-rb07:line layer 3 z (polar dim-b (+ side pi) (* 0.3 size)))
          (r20-rb07:arrow layer 3 dim-a (+ theta pi) dim-depth)
          (r20-rb07:arrow layer 3 dim-b theta dim-depth)
          (list
            (quote (0 . "CIRCLE"))
            (quote (100 . "AcDbEntity"))
            (cons 8 layer)
            (quote (62 . 2))
            (quote (100 . "AcDbCircle"))
            (cons 10 (append center (quote (0.0))))
            (cons 40 (min (* 0.62 size) (* 0.1 across))))
          (r20-rb07:text layer 7 dim-mid (* 0.85 size) length-label 0.0 style t))
        (r20-rb07:bar-label layer color label-point size label readable style)))
    layer-data))

(defun r20-rb07:span (box axis) (- (nth (+ axis 2) box) (nth axis box)))

(defun
  r20-rb07:split
  (leaf axis cut / a b poly bounds first second p)
  (if (= axis 0) (setq a (list cut 0.0) b (list cut 1.0)) (setq a (list 1.0 cut) b (list 0.0 cut)))
  (foreach
    poly
    (cadr leaf)
    (setq bounds (r20-rb07:rbtk:bounds poly))
    (cond
      ((<= (nth (+ axis 2) bounds) cut) (setq first (cons poly first)))
      ((>= (nth axis bounds) cut) (setq second (cons poly second)))
      (t
        (if (setq p (r20-rb07:rbt:half poly a b 1.0)) (setq first (cons p first)))
        (if (setq p (r20-rb07:rbt:half poly a b -1.0)) (setq second (cons p second))))))
  (if (and (setq first (r20-rb07:leaf first)) (setq second (r20-rb07:leaf second))) (list first second)))

(defun
  r20-rb07:subtract-covers
  (poly hits / pairs)
  (setq pairs (mapcar (quote (lambda (p) (list (nth 2 p) (cadr p)))) hits))
  (r20-rb07:outside-caps (list poly) pairs))

(defun
  r20-rb07:text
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
      (cons 41 (r20-rb07:rb4a:width style))
      (cons 50 theta)))
  (if centered (append data (list (quote (72 . 1)) (cons 11 (append point (quote (0.0)))))) data))

(defun
  r20-rb07:tilted-leaf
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
  (setq area (nth 2 leaf) base (r20-rb07:box-area (car leaf)))
  (if
    (and (car loops) (null (cdr loops)) (<= (length (cadr leaf)) 6) (>= base (* 1.65 area)))
    (progn
      (setq
        shape
        (apply (quote append) (cadr leaf))
        world
        (r20-rb07:world shape family)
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
          (rem (r20-rb07:rbtk:axis-angle (angle (car tail) (cadr tail))) (/ pi 2.0)))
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
              (r20-rb07:rbtk:bounds (r20-rb07:rbtk:local-points world (car trial) (cadr trial)))
              score
              (r20-rb07:box-area bounds))
            (if
              (and
                (<= score (min (* 1.5 area) (* 0.7 base)))
                (or (null best-area) (< score best-area))
                (r20-rb07:clear-extension bounds trial window protected))
              (setq best (list bounds nil area (> score (* 1.15 area)) nil trial) best-area score)))))))
  best)

(defun r20-rb07:touches-area (a b) (> (r20-rb07:area (r20-rb07:rbt:intersection a b)) 0.01))

(defun
  r20-rb07:uncovered
  (source candidates / covers polygon box pieces piece remainder)
  (setq covers (mapcar (quote (lambda (part) (list (car part) (r20-rb07:corners (car part))))) candidates))
  (foreach
    polygon
    source
    (setq box (r20-rb07:rbtk:bounds polygon))
    (if
      (not (vl-some (quote (lambda (cover) (r20-rb07:contains-box (car cover) box))) covers))
      (progn
        (setq pieces (r20-rb07:outside-caps (list polygon) covers))
        (foreach piece pieces (if (> (r20-rb07:area piece) 0.01) (setq remainder (cons piece remainder)))))))
  (reverse remainder))

(defun
  r20-rb07:union-area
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
      (vl-sort bands (quote r20-rb07:rbtk:less))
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
  r20-rb07:unpack
  (/ item values)
  (setq item (car *r20-rb07-record-tail*) *r20-rb07-record-tail* (cdr *r20-rb07-record-tail*))
  (cond
    ((equal item (quote (90 . -1)))
      (while
        (and *r20-rb07-record-tail* (not (equal (car *r20-rb07-record-tail*) (quote (90 . -2)))))
        (setq values (cons (r20-rb07:unpack) values)))
      (if (null *r20-rb07-record-tail*) (exit))
      (setq *r20-rb07-record-tail* (cdr *r20-rb07-record-tail*))
      (reverse values))
    ((member (car item) (quote (1 40 91))) (cdr item))
    (t (exit))))

(defun
  r20-rb07:unplaced-marks
  (window layer / ss i data center out)
  (setq ss (r20-rbwf:ssget "_X" (quote ((0 . "CIRCLE") (8 . "RBCELL-CHECK") (410 . "Model") (-3 ("RBCELL"))))) i 0)
  (repeat
    (if ss (sslength ss) 0)
    (setq data (r20-rbwf:entget (ssname ss i) (quote ("RBCELL"))) i (1+ i) center (cdr (assoc 10 data)))
    (if
      (and
        (equal (cdr (assoc 1000 (cdadr (assoc -3 data)))) "CELL-AUDIT-1")
        (r20-rb07:inside-window (list nil nil (list (car center) (cadr center))) window))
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
  r20-rb07:visit
  (id lo hi node / mid)
  (if
    (= lo hi)
    t
    (progn
      (setq mid (+ lo (fix (/ (- hi lo) 2))))
      (if
        (<= id mid)
        (cons (r20-rb07:visit id lo mid (car node)) (cdr node))
        (cons (car node) (r20-rb07:visit id (1+ mid) hi (cdr node)))))))

(defun
  r20-rb07:visited
  (id lo hi node / mid)
  (if
    node
    (if
      (= lo hi)
      t
      (progn
        (setq mid (+ lo (fix (/ (- hi lo) 2))))
        (if (<= id mid) (r20-rb07:visited id lo mid (car node)) (r20-rb07:visited id (1+ mid) hi (cdr node)))))))

(defun
  r20-rb07:window-in-family
  (box family)
  (r20-rb07:rbtk:local-points
    (mapcar (quote (lambda (pt) (trans pt 1 0))) (r20-rb07:corners box))
    (car family)
    (cadr family)))

(defun
  r20-rb07:world
  (poly family)
  (mapcar (quote (lambda (point) (r20-rb07:rbtk:world-point point (car family) (cadr family)))) poly))

(defun
  r20-rb07:trim-end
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
    (min 160.0 (* 0.2 (r20-rb07:span box 0))))
  (foreach
    peer
    peers
    (if
      (and (/= (car rect) (car peer)) (r20-rb07:same-axis theta (nth 4 peer)))
      (progn
        (setq
          bound
          (r20-rb07:local-box (cadr peer) origin theta)
          position
          (nth edge bound)
          setback
          (* direction (- position (nth edge box)))
          side
          (min (abs (- (cadr box) (nth 3 bound))) (abs (- (nth 3 box) (cadr bound)))))
        (if
          (and
            (<= side 0.01)
            (> 0.01 (r20-rb07:overlap box bound 1))
            (> setback 0.01)
            (<= setback limit)
            (>= (r20-rb07:overlap box bound 0) (* 0.5 (r20-rb07:span box 0)))
            (or (null best-setback) (< setback best-setback)))
          (progn
            (setq
              strip
              (if
                (= edge 0)
                (list (car box) (cadr box) position (nth 3 box))
                (list position (cadr box) (nth 2 box) (nth 3 box)))
              polygon
              (r20-rb07:world (r20-rb07:corners strip) (list origin theta)))
            (if
              (and
                (not
                  (vl-some
                    (quote
                      (lambda
                        (item)
                        (and (r20-rb07:same-axis theta (nth 4 item)) (r20-rb07:touches-area polygon (cadr item)))))
                    (r20-rb07:rb2:query (r20-rb07:rbtk:bounds polygon) demand)))
                (not
                  (vl-some
                    (quote (lambda (item) (r20-rb07:touches-area polygon (cadr item))))
                    (r20-rb07:rb2:query (r20-rb07:rbtk:bounds polygon) pending))))
              (setq best position best-setback setback)))))))
  best)

(defun
  r20-rb07:trim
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
  (setq neighbors (r20-rb07:rbtk:index rectangles) pending (r20-rb07:polygon-index pending) i 0 count 0 area 0.0)
  (foreach rect requirements (setq i (1+ i) indexed (cons (cons i (cdr rect)) indexed)))
  (setq demand (r20-rb07:rbtk:index indexed))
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
      (r20-rb07:rb2:query reach neighbors)
      start
      (r20-rb07:trim-end rect 0 peers demand pending)
      end
      (r20-rb07:trim-end rect 2 peers demand pending))
    (if
      (or start end)
      (progn
        (setq
          updated
          (list (if start start (car bounds)) (cadr bounds) (if end end (nth 2 bounds)) (nth 3 bounds))
          area
          (+ area (- (r20-rb07:box-area bounds) (r20-rb07:box-area updated)))
          count
          (+ count (if start 1 0) (if end 1 0))
          rect
          (r20-rb07:rectangle (car rect) updated (nth 3 rect) (nth 4 rect) (nth 6 rect)))))
    (setq out (cons rect out)))
  (list (reverse out) count area))

(defun
  r20-rb07:calculate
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
    *r20-rb07-recovery-window*)
  (setq caps (r20-rb07:read-caps window) selected (r20-rb07:plan handoff window caps) rows (car selected))
  (r20-rb07:rbt:need (= (cadr selected) 0) "选框切到了03分区，请完整框住要处理的分区。")
  (setq
    *r20-rb07-recovery-window*
    window
    aligned
    (car (r20-rb07:align rows window caps))
    candidates
    (r20-rb07:candidates aligned (car (r20-rb07:coalesce aligned window caps)))
    protected
    (r20-rb07:protected rows caps)
    result
    (r20-rb07:resolve candidates protected)
    grid
    (r20-rb07:read-grid window (cadr handoff))
    input
    (r20-rb07:audit-input grid rows (mapcar (quote (lambda (p) (list (r20-rb07:rbtk:bounds p) p))) caps))
    adjusted
    (r20-rb07:trim (car result) (car input) (append (cadr input) (cadr result)))
    coverage
    (r20-rb07:missing (car input) (car adjusted) (car result)))
  (if
    (> (nth 2 coverage) 0.01)
    (progn
      (setq adjusted (list (car result) 0 0.0) coverage (r20-rb07:missing (car input) (car result) nil))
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
  r20-rb07:limit-mark
  (item layer / poly bounds center height)
  (setq
    poly
    (cadr item)
    bounds
    (nth 2 item)
    center
    (mapcar (quote (lambda (a b) (/ (+ a b) 2.0))) (list (car bounds) (cadr bounds)) (cddr bounds))
    height
    (min 150.0 (* 0.14 (min (r20-rb07:span bounds 0) (r20-rb07:span bounds 1)))))
  (list
    (r20-rb07:frame poly layer)
    (r20-rb07:text layer 256 center height (strcat "LIMIT " (rtos (nth 3 item) 2 2)) 0.0 "Standard" t)))

(defun
  r20-rb07:touches-index
  (rect index)
  (vl-some (quote (lambda (item) (r20-rb07:touches-area (cadr rect) (cadr item)))) (r20-rb07:rb2:query (nth 2 rect) index)))

(defun r20-rb07:small (rect) (<= (min (r20-rb07:span (nth 5 rect) 0) (r20-rb07:span (nth 5 rect) 1)) (cadr (nth 3 rect))))

(defun
  r20-rb07:joined
  (small peer / box other)
  (if
    (and
      (/= (car small) (car peer))
      (= (nth 4 small) (nth 4 peer))
      (>= (apply (quote r20-rb07:rbtk:bar-area) (nth 3 peer)) (apply (quote r20-rb07:rbtk:bar-area) (nth 3 small)))
      (<= (r20-rb07:box-area (nth 5 small)) (* 0.15 (r20-rb07:box-area (nth 5 peer)))))
    (progn
      (setq box (nth 5 peer) other (r20-rb07:local-box (cadr small) (nth 6 peer) (nth 4 peer)))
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
        (r20-rb07:rectangle (car peer) (r20-rb07:rbtk:box-union box other) (nth 3 peer) (nth 4 peer) (nth 6 peer))))))

(defun
  r20-rb07:tidy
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
    (r20-rb07:polygon-index (append (mapcar (quote cadr) demand) pending))
    removed
    0
    merged
    0
    pending-index
    (r20-rb07:polygon-index pending))
  (foreach
    rect
    rectangles
    (if
      (or uncertain (r20-rb07:touches-index rect protected))
      (setq active (cons rect active))
      (setq removed (1+ removed))))
  (setq active (reverse active) neighbors (r20-rb07:rbtk:index active) pad (quote (-0.01 -0.01 0.01 0.01)))
  (foreach
    rect
    active
    (if
      (and
        (not uncertain)
        (r20-rb07:small rect)
        (not (member (car rect) used))
        (not (r20-rb07:touches-index rect pending-index)))
      (progn
        (setq reach (mapcar (quote +) (nth 2 rect) pad) best nil best-area nil)
        (foreach
          peer
          (r20-rb07:rb2:query reach neighbors)
          (if
            (and
              (not (member (car peer) used))
              (setq proposal (r20-rb07:joined rect peer))
              (not (r20-rb07:touches-index proposal pending-index))
              (or (null best-area) (< (apply (quote r20-rb07:rbtk:bar-area) (nth 3 peer)) best-area)))
            (setq best proposal best-area (apply (quote r20-rb07:rbtk:bar-area) (nth 3 peer)))))
        (if
          best
          (setq used (cons (car best) (cons (car rect) used)) updated (cons best updated) merged (1+ merged))))))
  (foreach rect active (if (not (member (car rect) used)) (setq out (cons rect out))))
  (list (append (reverse out) (reverse updated)) removed merged))

(defun
  r20-rb07:near-join
  (a b / box other axis edge join)
  (if
    (and (< (car a) (car b)) (equal (nth 3 a) (nth 3 b)) (= (nth 4 a) (nth 4 b)))
    (progn
      (setq box (nth 5 a) other (r20-rb07:local-box (cadr b) (nth 6 a) (nth 4 a)))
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
            (> (r20-rb07:overlap box other edge) 0.01)
            (equal (nth edge box) (nth edge other) 2.0)
            (equal (nth (+ edge 2) box) (nth (+ edge 2) other) 2.0))
          (setq join (r20-rb07:rectangle (car a) (r20-rb07:rbtk:box-union box other) (nth 3 a) (nth 4 a) (nth 6 a)))))
      join)))

(defun
  r20-rb07:join-same-spec
  (rectangles protected window boundaries / exact index obstacles used updated rect reach peer proposal out)
  (setq
    exact
    (r20-rb07:join-results rectangles)
    index
    (r20-rb07:rbtk:index exact)
    obstacles
    (r20-rb07:polygon-index protected))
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
                      (setq proposal (r20-rb07:near-join rect p))
                      (not (r20-rb07:touches-index proposal obstacles))
                      (r20-rb07:clear-extension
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
                                (r20-rb07:touches-area (cadr q) (cadr proposal)))))
                          (r20-rb07:rb2:query (nth 2 proposal) index)))
                      (not (vl-some (quote (lambda (q) (r20-rb07:touches-area (cadr q) (cadr proposal)))) updated)))
                    p)))
              (r20-rb07:rb2:query reach index)))
          (setq used (cons (car rect) (cons (car peer) used)) updated (cons proposal updated))))))
  (foreach rect exact (if (not (member (car rect) used)) (setq out (cons rect out))))
  (r20-rb07:join-results (append (reverse out) (reverse updated))))

(defun
  r20-rb07:review
  (handoff window / plan base input demand unresolved uncertain protected tidy joined same-count audit rect small)
  (setq
    plan
    (r20-rb07:calculate handoff window)
    base
    (caar plan)
    input
    (nth 6 plan)
    demand
    (car input)
    unresolved
    (r20-rb07:unplaced-marks window "")
    uncertain
    (or unresolved (null (nth 7 plan)))
    protected
    (append (cadr input) (cadr plan))
    tidy
    (r20-rb07:tidy base demand protected uncertain)
    joined
    (if uncertain (car tidy) (r20-rb07:join-same-spec (car tidy) protected window (nth 8 plan)))
    same-count
    (- (length (car tidy)) (length joined))
    tidy
    (cons joined (cdr tidy))
    audit
    (r20-rb07:missing demand (car tidy) base)
    small
    nil)
  (if
    (> (nth 2 audit) 0.01)
    (progn
      (setq tidy (list base 0 0) same-count 0 audit (r20-rb07:missing demand base nil))
      (princ "\n复查发现新增覆盖缺口，保留06排布。")))
  (foreach rect (car tidy) (if (r20-rb07:small rect) (setq small (cons (cadr rect) small))))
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
  r20-rb07:output-range
  (item layer settings / frame theta)
  (setq frame (r20-rb07:frame (cadr item) layer) theta (nth 4 item))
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
          (cons 1000 (r20-rb07:rb2:g (quote text-layer) settings)))))))

(defun
  r20-rb07:output-rect
  (item layer range-layer color face style settings / sketch)
  (setq sketch (r20-rb07:sketch item layer range-layer color face style))
  (cons (r20-rb07:output-range item range-layer settings) (cdr sketch)))

(defun
  r20-rbwf07:entry
  (/
    *error*
    *r20-rb07-rbtk-last-error*
    *r20-rb07-symbol-mode*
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
  (defun *error* (msg) (setq *r20-rbwf-last-error* msg) (princ (strcat "\n07停止：" (if *r20-rb07-rbtk-last-error* *r20-rb07-rbtk-last-error* msg))) (princ))
  (r20-rb07:rbt:need (> (getvar "CVPORT") 1) "请在模型空间使用。")
  (setq handoff (r20-rb07:handoff-read))
  (if (null handoff) (setq handoff (r20-rb07:handoff-memory *r20-rbmerge-handoff*)))
  (r20-rb07:rbt:need handoff "本图没有可读取的03数据，请先运行新版RBMERGE。")
  (setq a (r20-rbwf:getpoint "\n框选本张计算图的完整范围，第一个角点："))
  (r20-rb07:rbt:need a "已取消。")
  (setq b (r20-rbwf:getcorner a "\n对角点："))
  (r20-rb07:rbt:need b "已取消。")
  (setq window (r20-rb07:rbtk:bounds (list a b)))
  (r20-rb07:rbt:need (> (r20-rb07:box-area window) 0.0) "请框出有面积的范围。")
  (princ "\n正在按原网格复查06范围、方向和规格。")
  (setq
    plan
    (r20-rb07:review handoff window)
    trimmed
    (car plan)
    axis
    (if (>= (abs (cos (nth 4 plan))) (abs (sin (nth 4 plan)))) "X" "Y"))
  (initget "X Y")
  (if (setq a (r20-rbwf:getkword (strcat "\n本次计算书筋向 [X红/Y绿] <" axis ">："))) (setq axis a))
  (initget "B T")
  (setq face (r20-rbwf:getkword "\n标注板面 [B底/T顶] <B>："))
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
    (r20-rb07:rbtk:bounds (mapcar (quote (lambda (pt) (trans pt 1 0))) (r20-rb07:corners window))))
  (foreach
    item
    (r20-rb07:made)
    (setq data (r20-rbwf:entget item nil))
    (if
      (and
        (member (cdr (assoc 8 data)) (list range-layer check-layer gap-layer limit-layer))
        (= (cdr (assoc 0 data)) "LWPOLYLINE"))
      (r20-rb07:rbt:need
        (not
          (r20-rb07:rbt:bounds-overlap
            box
            (r20-rb07:rbtk:bounds (mapcar (quote cdr) (vl-remove-if-not (quote (lambda (v) (= (car v) 10))) data)))))
        "选区已有同筋向同板面的07结果，请先用RBAUDITCLEAR清除。")))
  (r20-rb07:rbt:need
    (and
      (r20-rb07:rbtio:ensure-layer layer color)
      (r20-rb07:rbtio:ensure-layer range-layer color)
      (r20-rb07:rbtio:ensure-layer check-layer 30)
      (r20-rb07:rbtio:ensure-layer gap-layer 30)
      (r20-rb07:rbtio:ensure-layer limit-layer 6)
      (r20-rb07:rbtio:ensure-layer narrow-layer 4)
      (r20-rb07:rbtio:ensure-layer protection-layer 30))
    "无法建立07图层。")
  (if (car trimmed) (setq style (r20-rb07:font nil)))
  (foreach
    item
    (car trimmed)
    (setq geometry (append (r20-rb07:output-rect item layer range-layer color face style (cadr handoff)) geometry)))
  (foreach item (cadr plan) (setq geometry (cons (r20-rb07:frame item check-layer) geometry)))
  (foreach item (caddr plan) (setq geometry (cons (r20-rb07:frame item gap-layer) geometry)))
  (setq geometry (append (r20-rb07:unplaced-marks window check-layer) geometry))
  (foreach item (nth 5 plan) (setq geometry (append (r20-rb07:limit-mark item limit-layer) geometry)))
  (foreach item (nth 6 plan) (setq geometry (cons (r20-rb07:frame item narrow-layer) geometry)))
  \n
  (r20-rb07:rbt:need geometry "选区没有可绘制的钢筋或待核标记。")
  (foreach
    item
    (r20-rb07:rb2:query box (nth 7 plan))
    (setq geometry (cons (append (r20-rb07:frame (cadr item) protection-layer) (quote ((60 . 1)))) geometry)))
  (r20-rb07:draw geometry)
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

(defun
  r20-rb08:align-box
  (rect high / box other axis edge low high-edge old val delta out)
  (if
    (and (r20-rb08:same-frame rect high) (> (r20-rb08:capacity high) (r20-rb08:capacity rect)))
    (progn
      (setq box (nth 5 rect) other (r20-rb08:local-box (cadr high) (nth 6 rect) (nth 4 rect)))
      (foreach
        axis
        (quote (1 0))
        (setq edge (- 1 axis) low edge high-edge (+ 2 edge))
        (if
          (and
            (null out)
            (> (r20-rb08:overlap box other edge) 0.01)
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
                (r20-rb08:rectangle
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
  r20-rb08:alignable
  (box peer / width shared-length side)
  (setq
    width
    (min (r20-rb08:span box 1) (r20-rb08:span peer 1))
    shared-length
    (min (r20-rb08:span box 0) (r20-rb08:span peer 0))
    side
    (min (abs (- (cadr box) (nth 3 peer))) (abs (- (nth 3 box) (cadr peer)))))
  (and (<= side (max 2.0 (min 50.0 (* 0.05 width)))) (>= (r20-rb08:overlap box peer 0) (* 0.7 shared-length))))

(defun
  r20-rb08:area
  (poly / origin)
  (if
    poly
    (progn
      (setq origin (car poly))
      (abs (r20-rb08:rbtk:area (mapcar (quote (lambda (pt) (mapcar (quote -) pt origin))) poly))))
    0.0))

(defun
  r20-rb08:arrow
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
  r20-rb08:band-box
  (axis fixed span)
  (if
    (= axis 0)
    (list (car span) (car fixed) (cadr span) (cadr fixed))
    (list (car fixed) (car span) (cadr fixed) (cadr span))))

(defun
  r20-rb08:bar-label
  (layer color anchor height label theta style / record out item)
  (setq record (list "text" layer color anchor height label theta 0))
  (if
    (= *r20-rb08-symbol-mode* "TSSD")
    (list (r20-rb08:text layer color anchor height label theta style t))
    (progn
      (foreach
        item
        (r20-rb08:rb4a:label record style)
        (setq
          out
          (cons
            (cond
              ((= (car item) "text") (r20-rb08:text layer color (nth 3 item) height (nth 5 item) theta style nil))
              ((= (car item) "line") (r20-rb08:line layer color (car (nth 3 item)) (cadr (nth 3 item))))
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

(defun r20-rb08:box-area (box) (* (r20-rb08:span box 0) (r20-rb08:span box 1)))

(defun
  r20-rb08:clear-extension
  (box family window protected / world bounds)
  (setq world (r20-rb08:world (r20-rb08:corners box) family) bounds (r20-rb08:rbtk:bounds world))
  (and
    (vl-every (quote (lambda (point) (r20-rb08:inside-window (list nil nil point) window))) world)
    (not
      (vl-some
        (quote (lambda (hit) (> (r20-rb08:area (r20-rb08:rbt:intersection (cadr hit) world)) 1.0)))
        (r20-rb08:rb2:query bounds protected)))))

(defun
  r20-rb08:corners
  (box)
  (list
    (list (car box) (cadr box))
    (list (nth 2 box) (cadr box))
    (list (nth 2 box) (nth 3 box))
    (list (car box) (nth 3 box))))

(defun
  r20-rb08:cut-intervals
  (left right spans / at end out span)
  (setq at left)
  (foreach
    span
    (vl-sort spans (quote r20-rb08:rbtk:less))
    (setq end (min right (car span)))
    (if (> (- end at) 0.001) (setq out (cons (list at end) out)))
    (setq at (max at (cadr span))))
  (if (> (- right at) 0.001) (setq out (cons (list at right) out)))
  (reverse out))

(defun
  r20-rb08:draw
  (geometry / data made attempt)
  (r20-rb08:rbt:need (or (r20-rbwf:tblsearch "APPID" "RB08") (regapp "RB08")) "无法注册05标记。")
  (setq
    attempt
    (vl-catch-all-apply
      (quote
        (lambda
          ()
          (foreach
            data
            geometry
            (r20-rb08:rbt:need
              (r20-rbwf:entmake (if (assoc -3 data) data (append data (quote ((-3 ("RB08" (1000 . "STEP08-1"))))))))
              "无法写入08结果。")
            (setq made (cons (entlast) made)))))
      nil))
  (if
    (vl-catch-all-error-p attempt)
    (progn (foreach data made (entdel data)) (r20-rb08:rbt:need nil "08结果写入失败，已撤回本次图元。"))))

(defun
  r20-rb08:edge-touch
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
          (<= (abs (r20-rb08:rbtk:cross p q u)) (* tol (distance p q)))
          (<= (abs (r20-rb08:rbtk:cross p q v)) (* tol (distance p q))))
        (setq shared t))))
  shared)

(defun
  r20-rb08:fold-strips
  (strips / groups key previous block bounds out)
  (setq groups (r20-rb08:rbtk:relations (mapcar (quote (lambda (b) (list (list (car b) (nth 2 b)) b))) strips)))
  (foreach
    key
    (r20-rb08:rbtk:sorted (mapcar (quote (lambda (b) (list (car b) (nth 2 b)))) strips))
    (if
      (not (equal key previous))
      (progn
        (setq bounds nil previous key)
        (foreach
          block
          (r20-rb08:rbtk:get key groups)
          (if
            (and bounds (equal (nth 3 bounds) (cadr block) 0.001))
            (setq bounds (list (car bounds) (cadr bounds) (nth 2 bounds) (nth 3 block)))
            (progn (if bounds (setq out (cons bounds out))) (setq bounds block))))
        (if bounds (setq out (cons bounds out))))))
  (reverse out))

(defun
  r20-rb08:font
  (requested / small big font style)
  (setq small (findfile "tssdeng.shx") big (findfile "tssdchn.shx"))
  (if (null big) (setq big (findfile "gbcbig.shx")))
  (if
    (and small big)
    (progn
      (setq *r20-rb08-symbol-mode* "TSSD")
      (r20-rb08:rb4a:style
        "RB08-REBAR-TSSD"
        (strcat (vl-filename-base small) (vl-filename-extension small))
        (strcat (vl-filename-base big) (vl-filename-extension big))
        0.7))
    (progn
      (setq font (findfile (strcat (getenv "WINDIR") "/Fonts/simfang.ttf")))
      (if (null font) (setq font (findfile (strcat (getenv "WINDIR") "/Fonts/simsun.ttc"))))
      (r20-rb08:rbt:need font "未找到可显示中文的系统字体，未生成；请检查Windows仿宋或宋体。")
      (setq *r20-rb08-symbol-mode* "GEOMETRY")
      (princ "\n工程钢筋字体不齐：已采用系统中文字体，三级钢符号使用原生图形备用画法。")
      (r20-rb08:rb4a:style "RB08-REBAR-CN" font "" 0.7))))

(defun
  r20-rb08:frame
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
  r20-rb08:higher
  (a b / aa bb)
  (setq aa (apply (quote r20-rb08:rbtk:bar-area) (nth 3 a)) bb (apply (quote r20-rb08:rbtk:bar-area) (nth 3 b)))
  (if (equal aa bb 1e-07) (< (car a) (car b)) (> aa bb)))

(defun r20-rb08:inside-window (number box) (r20-rb08:rbz:within (trans (append (nth 2 number) (quote (0.0))) 0 1) box))

(defun
  r20-rb08:join-bands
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
  (setq groups (r20-rb08:rbtk:relations entries))
  (foreach
    key
    (r20-rb08:rbtk:sorted (mapcar (quote car) entries))
    (if
      (not (equal prior key))
      (progn
        (setq prior key block nil)
        (foreach
          span
          (r20-rb08:rbtk:get key groups)
          (if
            (and block (equal (cadr block) (car span) 1e-07))
            (setq block (list (car block) (cadr span)))
            (progn (if block (setq out (cons (r20-rb08:band-box axis key block) out))) (setq block span))))
        (if block (setq out (cons (r20-rb08:band-box axis key block) out))))))
  out)

(defun
  r20-rb08:join-results
  (rectangles / entries rect key prior groups group first theta origin boxes count box poly out id)
  (setq id 0)
  (foreach
    rect
    rectangles
    (setq key (cons (r20-rb08:rbtk:angle-key (nth 4 rect)) (nth 3 rect)) entries (cons (list key rect) entries)))
  (setq groups (r20-rb08:rbtk:relations entries))
  (foreach
    key
    (r20-rb08:rbtk:sorted (mapcar (quote car) entries))
    (if
      (not (equal prior key))
      (progn
        (setq
          prior
          key
          group
          (r20-rb08:rbtk:get key groups)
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
                  (r20-rb08:shift-box (nth 5 item) (car (r20-rb08:rbtk:local-points (list (nth 6 item)) origin theta)))
                  nil)))
            group))
        (if
          (member nil boxes)
          (foreach rect group (setq id (1+ id) out (cons (cons id (cdr rect)) out)))
          (progn
            (setq count 0)
            (while
              (/= count (length boxes))
              (setq count (length boxes) boxes (r20-rb08:join-bands (r20-rb08:join-bands boxes 0) 1)))
            (foreach
              box
              boxes
              (setq
                id
                (1+ id)
                poly
                (r20-rb08:world (r20-rb08:corners box) (list origin theta))
                out
                (cons (list id poly (r20-rb08:rbtk:bounds poly) (nth 3 first) theta box origin) out))))))))
  (reverse out))

(defun
  r20-rb08:line
  (layer color a b)
  (list
    (quote (0 . "LINE"))
    (quote (100 . "AcDbEntity"))
    (cons 8 layer)
    (cons 62 color)
    (quote (100 . "AcDbLine"))
    (cons 10 (append a (quote (0.0))))
    (cons 11 (append b (quote (0.0))))))

(defun r20-rb08:local-box (poly origin theta) (r20-rb08:rbtk:bounds (r20-rb08:rbtk:local-points poly origin theta)))

(defun
  r20-rb08:made
  (/ ss i data entities)
  (setq ss (r20-rbwf:ssget "_X" (quote ((8 . "RB08-*") (410 . "Model") (-3 ("RB08"))))) i 0)
  (repeat
    (if ss (sslength ss) 0)
    (setq data (ssname ss i) i (1+ i))
    (if
      (equal (cdr (assoc 1000 (cdadr (assoc -3 (r20-rbwf:entget data (quote ("RB08"))))))) "STEP08-1")
      (setq entities (cons data entities))))
  entities)

(defun
  r20-rb08:missing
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
  (setq cover (r20-rb08:rbtk:index rectangles) prior (r20-rb08:rbtk:index baseline) new-area 0.0 old-area 0.0)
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
              (r20-rb08:same-axis theta (nth 4 p))
              (>= (+ 1e-07 (apply (quote r20-rb08:rbtk:bar-area) (nth 3 p))) demand))))
        (r20-rb08:rb2:query (nth 2 item) cover)))
    (setq insufficient (r20-rb08:subtract-covers (cadr item) hit))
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
                  (r20-rb08:same-axis theta (nth 4 p))
                  (>= (+ 1e-07 (apply (quote r20-rb08:rbtk:bar-area) (nth 3 p))) demand))))
            (r20-rb08:rb2:query (nth 2 item) prior)))
        (foreach
          poly
          insufficient
          (if
            (> (r20-rb08:area poly) 0.01)
            (progn
              (setq
                extra
                (max
                  0.0
                  (min
                    (r20-rb08:area poly)
                    (-
                      (r20-rb08:area poly)
                      (apply (quote +) (mapcar (quote r20-rb08:area) (r20-rb08:subtract-covers poly previous))))))
                new-area
                (+ new-area extra)
                old-area
                (+ old-area (- (r20-rb08:area poly) extra))
                misses
                (cons poly misses))))))))
  (list (reverse misses) old-area new-area))

(defun
  r20-rb08:output-range
  (item layer settings / frame theta)
  (setq frame (r20-rb08:frame (cadr item) layer) theta (nth 4 item))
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
          (cons 1000 (r20-rb08:rb2:g (quote text-layer) settings)))))))

(defun
  r20-rb08:output-rect
  (item layer range-layer color face style settings / sketch)
  (setq sketch (r20-rb08:sketch item layer range-layer color face style))
  (cons (r20-rb08:output-range item range-layer settings) (cdr sketch)))

(defun
  r20-rb08:outside-caps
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
              (r20-rb08:rbt:bounds-overlap (r20-rb08:rbtk:bounds piece) (car cap))
              (> (r20-rb08:area (r20-rb08:rbt:intersection piece (cadr cap))) 0.01))
            (r20-rb08:rbt:subtract piece (cadr cap))
            (list piece))
          parts)))
    (setq pieces (reverse parts)))
  pieces)

(defun r20-rb08:overlap (a b axis) (- (min (nth (+ axis 2) a) (nth (+ axis 2) b)) (max (nth axis a) (nth axis b))))

(defun
  r20-rb08:polygon-index
  (polygons / id polygon entries)
  (setq id 0)
  (foreach polygon polygons (setq id (1+ id) entries (cons (list id polygon (r20-rb08:rbtk:bounds polygon)) entries)))
  (r20-rb08:rbtk:index entries))

(defun r20-rb08:rb2:g (k p) (cdr (assoc k p)))

(defun
  r20-rb08:rb2:query
  (box tree / out cell)
  (if
    (and tree (r20-rb08:rbt:bounds-overlap box (car tree)))
    (if
      (cadr tree)
      (progn
        (foreach cell (cadr tree) (if (r20-rb08:rbt:bounds-overlap box (nth 2 cell)) (setq out (cons cell out))))
        out)
      (append (r20-rb08:rb2:query box (nth 2 tree)) (r20-rb08:rb2:query box (nth 3 tree))))))

(defun
  r20-rb08:rb4a:label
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
        (r20-rb08:rb4a:textbox prefix h style)
        rightbox
        (r20-rb08:rb4a:textbox suffix h style)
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
        (r20-rb08:rbtk:world-point (list (+ lw gap (/ glyph 2.0)) (* h 0.47)) start ang))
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
                      (r20-rb08:rbtk:world-point
                        q
                        (r20-rb08:rbtk:world-point (list (+ lw gap (/ glyph 2.0)) 0.0) start ang)
                        ang)))
                  v))))))
      (setq point (polar start ang (- (+ lw (* 2.0 gap) glyph) (caar rightbox))))
      (append result (list (list "text" layer color point h suffix ang 0))))))

(defun
  r20-rb08:rb4a:style
  (base font big width / candidate n d)
  (setq candidate base n 0)
  (while
    (and
      (setq d (r20-rbwf:tblsearch "STYLE" candidate))
      (not
        (and
          (= (strcase (cdr (assoc 3 d))) (strcase font))
          (= (strcase (if (assoc 4 d) (cdr (assoc 4 d)) "")) (strcase big))
          (< (abs (- (cdr (assoc 41 d)) width)) 1e-08)
          (= (cdr (assoc 70 d)) 0)
          (= (cdr (assoc 71 d)) 0))))
    (setq n (1+ n) candidate (strcat base "-" (itoa n)))
    (r20-rb08:rbt:need (< n 100) "标注字体样式名称冲突过多，未生成。"))
  (if
    (null d)
    (r20-rb08:rbt:need
      (r20-rbwf:entmake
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
  r20-rb08:rb4a:textbox
  (s height style / box)
  (setq
    box
    (textbox
      (list
        (quote (0 . "TEXT"))
        (cons 1 s)
        (cons 7 style)
        (cons 40 height)
        (cons 41 (r20-rb08:rb4a:width style))
        (quote (50 . 0.0))
        (quote (72 . 0))
        (quote (73 . 0)))))
  (r20-rb08:rbt:need box "无法测量附加筋标注，未生成。")
  box)

(defun
  r20-rb08:rb4a:width
  (style / d)
  (setq d (r20-rbwf:tblsearch "STYLE" style))
  (if (assoc 41 d) (cdr (assoc 41 d)) 0.7))

(defun
  r20-rb08:rbt:bounds-overlap
  (a b)
  (and (< (car a) (nth 2 b)) (< (car b) (nth 2 a)) (< (cadr a) (nth 3 b)) (< (cadr b) (nth 3 a))))

(defun
  r20-rb08:rbt:clean-poly
  (ps / result p)
  (foreach p ps (if (or (null result) (> (distance p (car result)) 1e-05)) (setq result (cons p result))))
  (setq result (reverse result))
  (if
    (and (> (length result) 1) (< (distance (car result) (last result)) 1e-05))
    (setq result (reverse (cdr (reverse result)))))
  (if (and (>= (length result) 3) (> (abs (r20-rb08:rbtk:area result)) 0.0001)) result))

(defun
  r20-rb08:rbt:half
  (ps a b sign / out prev dp dc curr ratio hit)
  (if
    ps
    (progn
      (setq prev (last ps) dp (* sign (r20-rb08:rbtk:cross a b prev)))
      (foreach
        curr
        ps
        (setq dc (* sign (r20-rb08:rbtk:cross a b curr)))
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
      (r20-rb08:rbt:clean-poly (reverse out)))))

(defun
  r20-rb08:rbt:intersection
  (subject clip / tail remaining)
  (if (< (r20-rb08:rbtk:area clip) 0.0) (setq clip (reverse clip)))
  (setq remaining subject tail (append clip (list (car clip))))
  (while
    (and remaining (cdr tail))
    (setq remaining (r20-rb08:rbt:half remaining (car tail) (cadr tail) 1.0) tail (cdr tail)))
  remaining)

(defun r20-rb08:rbt:need (test message) (if (not test) (r20-rb08:rbtk:fail message)))

(defun
  r20-rb08:rbt:subtract
  (subject cutter / remaining out outside tail)
  (if (< (r20-rb08:rbtk:area cutter) 0.0) (setq cutter (reverse cutter)))
  (setq remaining subject tail (append cutter (list (car cutter))))
  (while
    (and remaining (cdr tail))
    (setq outside (r20-rb08:rbt:half remaining (car tail) (cadr tail) -1.0))
    (if outside (setq out (cons outside out)))
    (setq remaining (r20-rb08:rbt:half remaining (car tail) (cadr tail) 1.0) tail (cdr tail)))
  (reverse out))

(defun
  r20-rb08:rbtf:locked
  (layer / data)
  (setq data (r20-rbwf:tblsearch "LAYER" layer))
  (or (null data) (/= 0 (logand 4 (cdr (assoc 70 data))))))

(defun
  r20-rb08:rbtio:ensure-layer
  (name color)
  (if
    (r20-rbwf:tblsearch "LAYER" name)
    (not (r20-rb08:rbtf:locked name))
    (r20-rbwf:entmake
      (list
        (quote (0 . "LAYER"))
        (quote (100 . "AcDbSymbolTableRecord"))
        (quote (100 . "AcDbLayerTableRecord"))
        (cons 2 name)
        (quote (70 . 0))
        (cons 62 color)
        (quote (6 . "Continuous"))))))

(defun r20-rb08:rbtk:angle-key (angle) (r20-rb08:rbtk:round-even (/ (r20-rb08:rbtk:axis-angle angle) 1e-06)))

(defun
  r20-rb08:rbtk:area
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
  r20-rb08:rbtk:axis-angle
  (angle)
  (setq angle (rem angle pi))
  (if (< angle 0.0) (setq angle (+ angle pi)))
  (if (< (min angle (- pi angle)) 1e-10) 0.0 angle))

(defun r20-rb08:rbtk:bar-area (diameter spacing) (/ (* (/ (* pi (* diameter diameter)) 4.0) 1000.0) spacing))

(defun
  r20-rb08:rbtk:bounds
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
  r20-rb08:rbtk:box-union
  (a b)
  (if a (list (min (car a) (car b)) (min (cadr a) (cadr b)) (max (nth 2 a) (nth 2 b)) (max (nth 3 a) (nth 3 b))) b))

(defun
  r20-rb08:rbtk:cross
  (a b c)
  (- (* (- (car b) (car a)) (- (cadr c) (cadr b))) (* (- (cadr b) (cadr a)) (- (car c) (car b)))))

(defun r20-rb08:rbtk:drop (n items) (repeat n (setq items (cdr items))) items)

(defun r20-rb08:rbtk:fail (message) (setq *r20-rbwf-last-error* message) (setq *r20-rb08-rbtk-last-error* message) (exit))

(defun
  r20-rb08:rbtk:get
  (key tree / found result entry)
  (while
    (and tree (not found))
    (setq entry (car tree))
    (cond
      ((equal key (car entry)) (setq result (cdr entry) found t))
      ((r20-rb08:rbtk:less key (car entry)) (setq tree (cadr tree)))
      (t (setq tree (caddr tree)))))
  result)

(defun
  r20-rb08:rbtk:index
  (cells / box cell axis ordered half left right)
  (foreach cell cells (setq box (r20-rb08:rbtk:box-union box (nth 2 cell))))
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
        (r20-rb08:rbtk:index (r20-rb08:rbtk:take half ordered))
        right
        (r20-rb08:rbtk:index (r20-rb08:rbtk:drop half ordered)))
      (list box nil left right))))

(defun
  r20-rb08:rbtk:less
  (a b)
  (cond
    ((equal a b) nil)
    ((and (listp a) (listp b))
      (while (and a b (equal (car a) (car b))) (setq a (cdr a) b (cdr b)))
      (cond ((null a) (not (null b))) ((null b) nil) (t (r20-rb08:rbtk:less (car a) (car b)))))
    (t (< a b))))

(defun
  r20-rb08:rbtk:local-points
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
  r20-rb08:rbtk:map
  (entries / *r20-rb08-rbtk-map-tail*)
  (setq *r20-rb08-rbtk-map-tail* (vl-sort entries (quote (lambda (a b) (r20-rb08:rbtk:less (car a) (car b))))))
  (r20-rb08:rbtk:map-count (length *r20-rb08-rbtk-map-tail*)))

(defun
  r20-rb08:rbtk:map-count
  (n / left entry right half)
  (if
    (> n 0)
    (progn
      (setq
        half
        (fix (/ n 2))
        left
        (r20-rb08:rbtk:map-count half)
        entry
        (car *r20-rb08-rbtk-map-tail*)
        *r20-rb08-rbtk-map-tail*
        (cdr *r20-rb08-rbtk-map-tail*)
        right
        (r20-rb08:rbtk:map-count (- n half 1)))
      (list entry left right))))

(defun
  r20-rb08:rbtk:readable
  (angle)
  (setq angle (rem angle (* 2.0 pi)))
  (if (< angle 0) (setq angle (+ angle (* 2.0 pi))))
  (if (and (> angle (/ pi 2.0)) (<= angle (* pi 1.5))) (rem (+ angle pi) (* 2.0 pi)) angle))

(defun
  r20-rb08:rbtk:relations
  (pairs / ordered key vals entries pair)
  (setq ordered (r20-rb08:rbtk:sorted pairs))
  (while
    ordered
    (setq key (caar ordered) vals nil)
    (while (and ordered (equal key (caar ordered))) (setq vals (cons (cadar ordered) vals) ordered (cdr ordered)))
    (setq entries (cons (cons key (reverse vals)) entries)))
  (r20-rb08:rbtk:map entries))

(defun
  r20-rb08:rbtk:round-even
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

(defun r20-rb08:rbtk:sorted (items) (vl-sort items (quote r20-rb08:rbtk:less)))

(defun r20-rb08:rbtk:take (n items / out) (repeat n (setq out (cons (car items) out) items (cdr items))) (reverse out))

(defun
  r20-rb08:rbtk:world-point
  (p origin angle)
  (list
    (+ (car origin) (* (cos angle) (car p)) (- (* (sin angle) (cadr p))))
    (+ (cadr origin) (* (sin angle) (car p)) (* (cos angle) (cadr p)))))

(defun
  r20-rb08:rbtk:xy
  (data / normal)
  (setq normal (cdr (assoc 210 data)))
  (or (null normal) (equal normal (quote (0.0 0.0 1.0)) 1e-09)))

(defun
  r20-rb08:rbz:within
  (point box)
  (and box (<= (car box) (car point) (nth 2 box)) (<= (cadr box) (cadr point) (nth 3 box))))

(defun
  r20-rb08:read-grid
  (window settings / ss i data values poly bounds rows key previous entry unique)
  (setq
    ss
    (r20-rbwf:ssget
      "_X"
      (quote ((0 . "LWPOLYLINE") (8 . "RBCELL-DEMAND,RBCELL-CHECK") (410 . "Model") (-3 ("RBCELL")))))
    i
    0)
  (repeat
    (if ss (sslength ss) 0)
    (setq data (r20-rbwf:entget (ssname ss i) (quote ("RBCELL"))) i (1+ i))
    (if
      (and
        (setq values (r20-rb08:record data))
        (equal (nth 2 values) (r20-rb08:rb2:g (quote spacing) settings) 1e-08)
        (equal (strcase (nth 4 values)) (strcase (r20-rb08:rb2:g (quote text-layer) settings)))
        (r20-rb08:rbtk:xy data)
        (or (null (assoc 38 data)) (equal (cdr (assoc 38 data)) 0.0 1e-07))
        (= 1 (logand 1 (cdr (assoc 70 data))))
        (not (vl-some (quote (lambda (p) (and (= (car p) 42) (/= (cdr p) 0.0)))) data))
        (setq poly (mapcar (quote cdr) (vl-remove-if-not (quote (lambda (p) (= (car p) 10))) data)))
        (>= (length poly) 3)
        (vl-every (quote (lambda (p) (r20-rb08:inside-window (list nil nil p) window))) poly))
      (setq
        bounds
        (r20-rb08:rbtk:bounds poly)
        key
        (list
          (r20-rb08:rbtk:sorted poly)
          (r20-rb08:rbtk:angle-key (nth 3 values))
          (nth 1 values)
          (vl-symbol-name (car values)))
        rows
        (cons (list key poly bounds (nth 1 values) (nth 3 values) (car values)) rows))))
  (foreach
    entry
    (vl-sort rows (quote (lambda (a b) (r20-rb08:rbtk:less (car a) (car b)))))
    (if (not (equal (car entry) previous)) (setq previous (car entry) unique (cons entry unique))))
  (reverse unique))

(defun
  r20-rb08:record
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
          (r20-rb08:rbtk:axis-angle (atan (cadr axis) (car axis)))
          layer)))))

(defun
  r20-rb08:rect-difference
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
      (setq ys (r20-rb08:rbtk:sorted ys))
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
              (r20-rb08:cut-intervals (car box) (nth 2 box) spans)
              (setq slices (cons (list (car span) lo (cadr span) hi) slices))))))
      (r20-rb08:fold-strips slices))))

(defun
  r20-rb08:rectangle
  (id box spec theta origin / poly)
  (setq poly (r20-rb08:world (r20-rb08:corners box) (list origin theta)))
  (list id poly (r20-rb08:rbtk:bounds poly) spec theta box origin))

(defun r20-rb08:same-axis (a b) (equal (r20-rb08:rbtk:angle-key a) (r20-rb08:rbtk:angle-key b)))

(defun r20-rb08:shift-box (box offset) (mapcar (quote +) box (append offset offset)))

(defun
  r20-rb08:sketch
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
    (r20-rb08:rbtk:world-point (list x y) origin theta)
    a
    (r20-rb08:rbtk:world-point (list l y) origin theta)
    z
    (r20-rb08:rbtk:world-point (list r y) origin theta)
    depth
    (min 200.0 (* 0.2 across) (* 0.2 net-length))
    width
    (min 50.0 (* 0.14 (min net-length across)))
    readable
    (r20-rb08:rbtk:readable theta)
    side
    (+ readable (/ pi 2.0))
    c
    (r20-rb08:rbtk:world-point (list x b) origin theta)
    d
    (r20-rb08:rbtk:world-point (list x top) origin theta)
    label
    (strcat "附加" face ": %%132" (itoa (car (nth 3 rect))) "@" (rtos (cadr (nth 3 rect)) 2 2))
    length-label
    (rtos net-length 2 0)
    label-box
    (r20-rb08:rb4a:textbox (if (= *r20-rb08-symbol-mode* "TSSD") label (vl-string-subst "OO" "%%132" label)) 1.0 style)
    size
    (min 150.0 (/ (* 0.65 net-length) (- (caadr label-box) (caar label-box))) (* 0.2 across))
    layer-data
    (list
      (r20-rb08:frame (cadr rect) range-layer)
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
        (r20-rb08:rb4a:textbox length-label (* 0.85 size) style)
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
          (r20-rb08:line layer 2 c d)
          (r20-rb08:arrow layer 2 c (- theta (/ pi 2.0)) depth)
          (r20-rb08:arrow layer 2 d (+ theta (/ pi 2.0)) depth)
          (r20-rb08:line layer 3 dim-a dim-left)
          (r20-rb08:line layer 3 dim-right dim-b)
          (r20-rb08:line layer 3 a (polar dim-a (+ side pi) (* 0.3 size)))
          (r20-rb08:line layer 3 z (polar dim-b (+ side pi) (* 0.3 size)))
          (r20-rb08:arrow layer 3 dim-a (+ theta pi) dim-depth)
          (r20-rb08:arrow layer 3 dim-b theta dim-depth)
          (list
            (quote (0 . "CIRCLE"))
            (quote (100 . "AcDbEntity"))
            (cons 8 layer)
            (quote (62 . 2))
            (quote (100 . "AcDbCircle"))
            (cons 10 (append center (quote (0.0))))
            (cons 40 (min (* 0.62 size) (* 0.1 across))))
          (r20-rb08:text layer 7 dim-mid (* 0.85 size) length-label 0.0 style t))
        (r20-rb08:bar-label layer color label-point size label readable style)))
    layer-data))

(defun r20-rb08:span (box axis) (- (nth (+ axis 2) box) (nth axis box)))

(defun
  r20-rb08:subtract-covers
  (poly hits / pairs)
  (setq pairs (mapcar (quote (lambda (p) (list (nth 2 p) (cadr p)))) hits))
  (r20-rb08:outside-caps (list poly) pairs))

(defun
  r20-rb08:text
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
      (cons 41 (r20-rb08:rb4a:width style))
      (cons 50 theta)))
  (if centered (append data (list (quote (72 . 1)) (cons 11 (append point (quote (0.0)))))) data))

(defun r20-rb08:touches-area (a b) (> (r20-rb08:area (r20-rb08:rbt:intersection a b)) 0.01))

(defun
  r20-rb08:union-area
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
      (vl-sort bands (quote r20-rb08:rbtk:less))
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
  r20-rb08:world
  (poly family)
  (mapcar (quote (lambda (point) (r20-rb08:rbtk:world-point point (car family) (cadr family)))) poly))

(defun
  r20-rb08:index-layout
  (layout / i)
  (setq i 0)
  (mapcar (quote (lambda (rect) (cons (setq i (1+ i)) (cdr rect)))) layout))

(defun r20-rb08:capacity (rect) (apply (quote r20-rb08:rbtk:bar-area) (nth 3 rect)))

(defun r20-rb08:same-frame (a b) (equal (nth 4 a) (nth 4 b) 1e-09))

(defun
  r20-rb08:neighbors
  (rect index)
  (r20-rb08:rb2:query (mapcar (quote +) (nth 2 rect) (quote (-0.01 -0.01 0.01 0.01))) index))

(defun
  r20-rb08:group
  (seed index / queue seen item peer)
  (setq queue (list seed) seen queue)
  (while
    queue
    (setq item (car queue) queue (cdr queue))
    (foreach
      peer
      (r20-rb08:neighbors item index)
      (if
        (and
          (not (member peer seen))
          (equal (nth 3 seed) (nth 3 peer))
          (r20-rb08:same-frame seed peer)
          (r20-rb08:edge-touch (cadr item) (cadr peer)))
        (setq queue (cons peer queue) seen (cons peer seen)))))
  seen)

(defun
  r20-rb08:envelope
  (group / seed bounds item)
  (setq seed (car group))
  (foreach
    item
    group
    (setq bounds (r20-rb08:rbtk:box-union bounds (r20-rb08:local-box (cadr item) (nth 6 seed) (nth 4 seed)))))
  (r20-rb08:rectangle (car seed) bounds (nth 3 seed) (nth 4 seed) (nth 6 seed)))

(defun
  r20-rb08:try-box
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
      (quote (lambda (item) (r20-rb08:touches-area (cadr item) (cadr trial))))
      (r20-rb08:rb2:query (nth 2 trial) index)))
  (if
    (and
      (r20-rb08:clear-extension box (list (nth 6 trial) (nth 4 trial)) window barriers)
      (vl-every
        (quote
          (lambda
            (item)
            (or
              (member item group)
              (and
                (r20-rb08:same-frame item trial)
                (if joint (equal (nth 3 item) (nth 3 trial)) (< (r20-rb08:capacity item) (r20-rb08:capacity trial)))))))
        hits))
    (progn
      (foreach
        item
        hits
        (setq local (r20-rb08:local-box (cadr item) (nth 6 trial) (nth 4 trial)))
        (setq
          occupied
          (cons
            (list
              (max (car box) (car local))
              (max (cadr box) (cadr local))
              (min (nth 2 box) (nth 2 local))
              (min (nth 3 box) (nth 3 local)))
            occupied)))
      (setq area (r20-rb08:box-area box) filled (r20-rb08:union-area occupied))
      (if
        (if joint (<= (- area filled) (max 0.01 (* 1e-08 area))) (>= filled (* 0.7 area)))
        (progn
          (setq replacement (list trial) affected (nth 2 trial) valid t)
          (foreach
            item
            hits
            (setq affected (r20-rb08:rbtk:box-union affected (nth 2 item)))
            (if
              (not (member item group))
              (progn
                (setq cutter (r20-rb08:local-box (cadr trial) (nth 6 item) (nth 4 item)))
                (setq parts (r20-rb08:rect-difference (nth 5 item) (list cutter)))
                (if (and joint (cdr parts)) (setq valid nil))
                (foreach
                  part
                  parts
                  (setq
                    replacement
                    (cons (r20-rb08:rectangle 0 part (nth 3 item) (nth 4 item) (nth 6 item)) replacement))))))
          (if
            (and
              valid
              (or (not joint) (< (length replacement) (length hits)))
              (setq
                audit
                (r20-rb08:missing (r20-rb08:rb2:query affected demand-index) (r20-rb08:index-layout replacement) hits))
              (<= (nth 2 audit) 0.01))
            (progn
              (foreach
                item
                layout
                (if (not (or (member item group) (member item hits))) (setq out (cons item out))))
              (r20-rb08:index-layout (append replacement (reverse out))))))))))

(defun
  r20-rb08:consolidate
  (layout window barriers demand-index / index ordered seen seed group element peer next)
  (setq next t)
  (while
    next
    (setq next nil seen nil index (r20-rb08:rbtk:index layout) ordered (vl-sort layout (quote r20-rb08:higher)))
    (foreach
      seed
      ordered
      (if
        (and (null next) (not (member seed seen)))
        (progn
          (setq group (r20-rb08:group seed index) seen (append group seen))
          (if
            (cdr group)
            (setq next (r20-rb08:try-box (r20-rb08:envelope group) group layout index window barriers demand-index t)))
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
                  (r20-rb08:neighbors element index)
                  (if
                    (and
                      (null next)
                      (< (car element) (car peer))
                      (member peer group)
                      (r20-rb08:edge-touch (cadr element) (cadr peer)))
                    (progn
                      (setq
                        next
                        (r20-rb08:try-box
                          (r20-rb08:envelope (list element peer))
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
  r20-rb08:sliver-limit
  (host)
  (if
    (and (numberp *r20-rb08-sliver-width*) (> *r20-rb08-sliver-width* 0.0))
    *r20-rb08-sliver-width*
    (* 2.0 (cadr (nth 3 host)))))

(defun
  r20-rb08:sliver-box
  (host strip / box other axis across thickness proposal)
  (if
    (and (/= (car host) (car strip)) (r20-rb08:same-frame host strip) (equal (nth 3 host) (nth 3 strip)))
    (progn
      (setq box (nth 5 host) other (r20-rb08:local-box (cadr strip) (nth 6 host) (nth 4 host)))
      (foreach
        axis
        (quote (1 0))
        (setq across (- 1 axis) thickness (r20-rb08:span other axis))
        (if
          (and
            (null proposal)
            (> thickness 0.01)
            (<=
              thickness
              (if
                (= axis 0)
                (if (numberp *r20-rbwf-direction-limit*) *r20-rbwf-direction-limit* 3000.0)
                (r20-rb08:sliver-limit host)))
            (>= (nth across other) (- (nth across box) 1e-06))
            (<= (nth (+ across 2) other) (+ (nth (+ across 2) box) 1e-06))
            (or
              (equal (nth axis other) (nth (+ axis 2) box) 1e-06)
              (equal (nth (+ axis 2) other) (nth axis box) 1e-06)))
          (setq
            proposal
            (r20-rb08:rectangle (car host) (r20-rb08:rbtk:box-union box other) (nth 3 host) (nth 4 host) (nth 6 host)))))
      proposal)))

(defun
  r20-rb08:absorb-slivers
  (layout window barriers demand-index / next count index host peer trial)
  (setq next t count 0)
  (while
    next
    (setq next nil index (r20-rb08:rbtk:index layout))
    (foreach
      host
      layout
      (if
        (null next)
        (foreach
          peer
          (r20-rb08:neighbors host index)
          (if
            (and (null next) (setq trial (r20-rb08:sliver-box host peer)))
            (setq next (r20-rb08:try-box trial (list host peer) layout index window barriers demand-index t))))))
    (if next (setq layout next count (1+ count))))
  (list layout count))

(defun
  r20-rb08:align-layout
  (layout window barriers demand-index / anchors high peer index trial next count)
  (setq anchors (vl-sort layout (quote r20-rb08:higher)) count 0)
  (foreach
    high
    anchors
    (if
      (member (cdr high) (mapcar (quote cdr) layout))
      (progn
        (setq index (r20-rb08:rbtk:index layout) next nil)
        (foreach
          peer
          (r20-rb08:neighbors (cons -1 (cdr high)) index)
          (if
            (and (null next) (setq trial (r20-rb08:align-box peer high)))
            (setq next (r20-rb08:try-box trial (list peer) layout index window barriers demand-index nil))))
        (if next (setq layout next count (1+ count))))))
  (list layout count))

(defun
  r20-rb08:regularize
  (base demand window barriers / layout joint aligned joined audit demand-index)
  (setq
    demand-index
    (r20-rb08:rbtk:index (r20-rb08:index-layout demand))
    layout
    (r20-rb08:consolidate (r20-rb08:index-layout base) window barriers demand-index)
    joint
    (r20-rb08:absorb-slivers layout window barriers demand-index)
    aligned
    (r20-rb08:align-layout (car joint) window barriers demand-index)
    joined
    (r20-rb08:join-results (car aligned))
    audit
    (r20-rb08:missing demand joined base))
  (setq layout (if (<= (nth 2 audit) 0.01) joined (car aligned)) audit (r20-rb08:missing demand layout base))
  (if
    (> (nth 2 audit) 0.01)
    (progn (princ "\n复核发现新增覆盖缺口，沿用07范围。") (list base 0 0))
    (list layout (cadr aligned) (cadr joint))))

(defun r20-rb08:poly (data) (mapcar (quote cdr) (vl-remove-if-not (quote (lambda (pair) (= (car pair) 10))) data)))

(defun
  r20-rb08:source-rect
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
        (r20-rb08:rbtk:axis-angle (atan (cadr axis) (car axis)))
        bounds
        (r20-rb08:local-box polygon (car polygon) theta))
      (if
        (equal (r20-rb08:area polygon) (r20-rb08:box-area bounds) (max 0.01 (* 1e-08 (r20-rb08:area polygon))))
        (list
          (r20-rb08:rectangle 0 bounds (list (cdr (nth 2 info)) (cdr (nth 3 info))) theta (car polygon))
          (cdr (nth 5 info)))))))

(defun
  r20-rb08:world-window
  (window)
  (mapcar
    (quote (lambda (p / world) (setq world (trans (append p (quote (0.0))) 1 0)) (list (car world) (cadr world))))
    (r20-rb08:corners window)))

(defun
  r20-rb08:read-layout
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
    (r20-rb08:world-window window)
    suffix
    (substr stage 3)
    pattern
    (strcat stage "-?-?-")
    ss
    (r20-rbwf:ssget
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
      (r20-rbwf:entget (ssname ss i) (list stage))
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
        (setq polygon (r20-rb08:poly data))
        (r20-rb08:touches-area polygon view))
      (progn
        (r20-rb08:rbt:need
          (vl-every (quote (lambda (p) (r20-rb08:inside-window (list nil nil p) window))) polygon)
          (strcat "选框切到" suffix "矩形，请完整框住要整理的范围。"))
        (r20-rb08:rbt:need
          (setq source (r20-rb08:source-rect data polygon stage))
          (strcat "框内有旧版" suffix "范围框，请用新版" suffix "重新生成一次。"))
        (setq
          tag
          (substr layer 1 (- (strlen layer) 6))
          settings
          (list (cons (quote text-layer) (cadr source)) (cons (quote spacing) (cadr (nth 3 (car source))))))
        (r20-rb08:rbt:need
          (or (null prefix) (and (= prefix tag) (equal settings frame)))
          (strcat "框内有多组" suffix "结果，请按同一筋向、板面和参数分别框选。"))
        (setq prefix tag frame settings base (cons (car source) base)))))
  (r20-rb08:rbt:need base (strcat "框内没有识别到" suffix "范围框，请框选新版" suffix "结果。"))
  (setq i 0)
  (repeat
    (sslength ss)
    (setq
      data
      (r20-rbwf:entget (ssname ss i) (list stage))
      i
      (1+ i)
      layer
      (cdr (assoc 8 data))
      type
      (cdr (assoc 0 data)))
    (if
      (wcmatch layer (strcat prefix "-CHECK," prefix "-GAP," prefix "-LIMIT," prefix "-PROTECT"))
      (cond
        ((and (= type "LWPOLYLINE") (setq polygon (r20-rb08:poly data)) (r20-rb08:touches-area polygon view))
          (setq barriers (cons polygon barriers))
          (if
            (= layer (strcat prefix "-PROTECT"))
            (setq protections (cons polygon protections))
            (setq notes (cons data notes))))
        ((and
            (member type (quote ("TEXT" "CIRCLE")))
            (r20-rb08:inside-window (list nil nil (list (cadr (assoc 10 data)) (caddr (assoc 10 data)))) window))
          (if (= type "CIRCLE") (setq uncertain t))
          (setq notes (cons data notes))))))
  (list base prefix frame notes barriers uncertain protections))

(defun
  r20-rbwf08:entry
  (/
    *error*
    *r20-rb08-rbtk-last-error*
    *r20-rb08-symbol-mode*
    *r20-rb08-sliver-width*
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
    (message) (setq *r20-rbwf-last-error* message)
    (princ (strcat "\n08停止：" (if *r20-rb08-rbtk-last-error* *r20-rb08-rbtk-last-error* message)))
    (princ))
  (r20-rb08:rbt:need (> (getvar "CVPORT") 1) "请在模型空间使用。")
  (r20-rb08:rbt:need (setq a (r20-rbwf:getpoint "\n框选07整图复查结果，第一个角点：")) "已取消。")
  (r20-rb08:rbt:need (setq b (r20-rbwf:getcorner a "\n对角点：")) "已取消。")
  (setq window (r20-rb08:rbtk:bounds (list a b)))
  (r20-rb08:rbt:need (> (r20-rb08:box-area window) 0.0) "请框出有面积的范围。")
  (setq
    stored
    (r20-rb08:read-layout window "RB07")
    base
    (car stored)
    tag
    (cadr stored)
    grid
    (r20-rb08:read-grid window (nth 2 stored)))
  (r20-rb08:rbt:need grid "框内没有识别到01逐格需求，请保留与07对应的01图层供08核对。")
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
    (r20-rb08:made)
    (setq data (r20-rbwf:entget old nil))
    (if
      (and (= (cdr (assoc 8 data)) range-layer) (r20-rb08:touches-area (r20-rb08:poly data) (r20-rb08:world-window window)))
      (r20-rb08:rbt:need nil "框内已有同组08结果，请先用RBREGULARCLEAR清除旧08结果。")))
  (setq *r20-rb08-sliver-width* (* 2.0 (cdr (assoc (quote spacing) (nth 2 stored)))))
  (initget 6)
  (if
    (setq a (r20-rbwf:getreal (strcat "\n收薄框厚度阈值(mm)<" (rtos *r20-rb08-sliver-width* 2 3) ">：")))
    (setq *r20-rb08-sliver-width* a))
  (setq demand (vl-remove-if-not (quote (lambda (row) (eq (nth 5 row) (quote demand)))) grid))
  (princ (strcat "\n已从07图层读取 " (itoa (length base)) " 块，正在按规格规整。"))
  (setq
    layout
    (if
      (nth 5 stored)
      (progn (princ "\n仍有未落格数字，沿用07范围。") (list base 0 0))
      (r20-rb08:regularize base demand window (r20-rb08:polygon-index (nth 4 stored)))))
  (r20-rb08:rbt:need
    (and (r20-rb08:rbtio:ensure-layer layer color) (r20-rb08:rbtio:ensure-layer range-layer color))
    "无法建立08结果图层。")
  (setq style (r20-rb08:font nil))
  (foreach
    rect
    (car layout)
    (setq geometry (append (r20-rb08:output-rect rect layer range-layer color face style (nth 2 stored)) geometry)))
  (foreach
    note
    (nth 3 stored)
    (setq layer (strcat "RB08" (substr (cdr (assoc 8 note)) 5)))
    (r20-rb08:rbt:need (r20-rb08:rbtio:ensure-layer layer (if (wcmatch layer "*-LIMIT") 6 30)) "无法建立08待核图层。")
    (setq
      data
      (vl-remove-if (quote (lambda (pair) (member (car pair) (quote (-1 5 330 -3 67 410))))) note)
      geometry
      (cons (subst (cons 8 layer) (assoc 8 data) data) geometry)))
  (if
    (nth 6 stored)
    (progn
      (r20-rb08:rbt:need (r20-rb08:rbtio:ensure-layer protection-layer 30) "无法建立08保护图层。")
      (foreach
        rect
        (nth 6 stored)
        (setq geometry (cons (append (r20-rb08:frame rect protection-layer) (quote ((60 . 1)))) geometry)))))
  (r20-rb08:draw geometry)
  (princ
    (strcat
      "\n08结果 "
      (itoa (length (car layout)))
      " 块，原07为 "
      (itoa (length base))
      " 块，钢筋范围长度阈值 "
      (rtos *r20-rb08-sliver-width* 2 3)
      " mm，联动收薄框 "
      (itoa (caddr layout))
      " 处，边线拉齐 "
      (itoa (cadr layout))
      " 处。RBREGULARCLEAR清除08结果。"))
  (princ))

(defun
  r20-rb08:step-patterns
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
  r20-rb08:view-steps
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
    (if (assoc part (r20-rb08:step-patterns)) (setq steps (cons part steps)) (setq valid nil)))
  (if valid (reverse steps)))

(defun
  r20-rb08:existing-steps
  (/ out item)
  (foreach
    item
    (r20-rb08:step-patterns)
    (if (r20-rbwf:ssget "_X" (list (cons 8 (cdr item)) (quote (410 . "Model")))) (setq out (cons (car item) out))))
  out)

(defun
  r20-rb08:show-steps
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
      (vl-some (quote (lambda (entry) (if (wcmatch pattern (cdr entry)) entry))) (r20-rb08:step-patterns)))
    (if
      item
      (progn
        (setq
          show
          (member (car item) steps)
          data
          (r20-rbwf:entget (tblobjname "LAYER" name) nil)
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
          (r20-rb08:rbt:need
            (r20-rbwf:entmod (subst (cons 70 flags) (assoc 70 data) (subst (cons 62 color) (assoc 62 data) data)))
            (strcat "无法切换图层 " name "。")))))
    (setq row (tblnext "LAYER"))))

(defun
  r20-rb081:area
  (poly / origin)
  (if
    poly
    (progn
      (setq origin (car poly))
      (abs (r20-rb081:rbtk:area (mapcar (quote (lambda (pt) (mapcar (quote -) pt origin))) poly))))
    0.0))

(defun
  r20-rb081:arrow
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
  r20-rb081:bar-label
  (layer color anchor height label theta style / record out item)
  (setq record (list "text" layer color anchor height label theta 0))
  (if
    (= *r20-rb081-symbol-mode* "TSSD")
    (list (r20-rb081:text layer color anchor height label theta style t))
    (progn
      (foreach
        item
        (r20-rb081:rb4a:label record style)
        (setq
          out
          (cons
            (cond
              ((= (car item) "text") (r20-rb081:text layer color (nth 3 item) height (nth 5 item) theta style nil))
              ((= (car item) "line") (r20-rb081:line layer color (car (nth 3 item)) (cadr (nth 3 item))))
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

(defun r20-rb081:box-area (box) (* (r20-rb081:span box 0) (r20-rb081:span box 1)))

(defun r20-rb081:capacity (rect) (apply (quote r20-rb081:rbtk:bar-area) (nth 3 rect)))

(defun
  r20-rb081:clear-extension
  (box family window protected / world bounds)
  (setq world (r20-rb081:world (r20-rb081:corners box) family) bounds (r20-rb081:rbtk:bounds world))
  (and
    (vl-every (quote (lambda (point) (r20-rb081:inside-window (list nil nil point) window))) world)
    (not
      (vl-some
        (quote (lambda (hit) (> (r20-rb081:area (r20-rb081:rbt:intersection (cadr hit) world)) 1.0)))
        (r20-rb081:rb2:query bounds protected)))))

(defun
  r20-rb081:corners
  (box)
  (list
    (list (car box) (cadr box))
    (list (nth 2 box) (cadr box))
    (list (nth 2 box) (nth 3 box))
    (list (car box) (nth 3 box))))

(defun
  r20-rb081:draw
  (geometry / data made attempt)
  (r20-rb081:rbt:need (or (r20-rbwf:tblsearch "APPID" "RB081") (regapp "RB081")) "无法注册08.1标记。")
  (setq
    attempt
    (vl-catch-all-apply
      (quote
        (lambda
          ()
          (foreach
            data
            geometry
            (r20-rb081:rbt:need
              (r20-rbwf:entmake
                (if
                  (assoc -3 data)
                  data
                  (if (assoc -3 data) data (append data (quote ((-3 ("RB081" (1000 . "STEP081-1")))))))))
              "无法写入08结果。")
            (setq made (cons (entlast) made)))))
      nil))
  (if
    (vl-catch-all-error-p attempt)
    (progn (foreach data made (entdel data)) (r20-rb081:rbt:need nil "08结果写入失败，已撤回本次图元。"))))

(defun
  r20-rb081:font
  (requested / small big font style)
  (setq small (findfile "tssdeng.shx") big (findfile "tssdchn.shx"))
  (if (null big) (setq big (findfile "gbcbig.shx")))
  (if
    (and small big)
    (progn
      (setq *r20-rb081-symbol-mode* "TSSD")
      (r20-rb081:rb4a:style
        "RB081-REBAR-TSSD"
        (strcat (vl-filename-base small) (vl-filename-extension small))
        (strcat (vl-filename-base big) (vl-filename-extension big))
        0.7))
    (progn
      (setq font (findfile (strcat (getenv "WINDIR") "/Fonts/simfang.ttf")))
      (if (null font) (setq font (findfile (strcat (getenv "WINDIR") "/Fonts/simsun.ttc"))))
      (r20-rb081:rbt:need font "未找到可显示中文的系统字体，未生成；请检查Windows仿宋或宋体。")
      (setq *r20-rb081-symbol-mode* "GEOMETRY")
      (princ "\n工程钢筋字体不齐：已采用系统中文字体，三级钢符号使用原生图形备用画法。")
      (r20-rb081:rb4a:style "RB081-REBAR-CN" font "" 0.7))))

(defun
  r20-rb081:frame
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
  r20-rb081:index-layout
  (layout / i)
  (setq i 0)
  (mapcar (quote (lambda (rect) (cons (setq i (1+ i)) (cdr rect)))) layout))

(defun r20-rb081:inside-window (number box) (r20-rb081:rbz:within (trans (append (nth 2 number) (quote (0.0))) 0 1) box))

(defun
  r20-rb081:line
  (layer color a b)
  (list
    (quote (0 . "LINE"))
    (quote (100 . "AcDbEntity"))
    (cons 8 layer)
    (cons 62 color)
    (quote (100 . "AcDbLine"))
    (cons 10 (append a (quote (0.0))))
    (cons 11 (append b (quote (0.0))))))

(defun r20-rb081:local-box (poly origin theta) (r20-rb081:rbtk:bounds (r20-rb081:rbtk:local-points poly origin theta)))

(defun
  r20-rb081:made
  (/ ss i data entities)
  (setq ss (r20-rbwf:ssget "_X" (quote ((8 . "RB081-*") (410 . "Model") (-3 ("RB081"))))) i 0)
  (repeat
    (if ss (sslength ss) 0)
    (setq data (ssname ss i) i (1+ i))
    (if
      (equal (cdr (assoc 1000 (cdadr (assoc -3 (r20-rbwf:entget data (quote ("RB081"))))))) "STEP081-1")
      (setq entities (cons data entities))))
  entities)

(defun
  r20-rb081:missing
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
  (setq cover (r20-rb081:rbtk:index rectangles) prior (r20-rb081:rbtk:index baseline) new-area 0.0 old-area 0.0)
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
              (r20-rb081:same-axis theta (nth 4 p))
              (>= (+ 1e-07 (apply (quote r20-rb081:rbtk:bar-area) (nth 3 p))) demand))))
        (r20-rb081:rb2:query (nth 2 item) cover)))
    (setq insufficient (r20-rb081:subtract-covers (cadr item) hit))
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
                  (r20-rb081:same-axis theta (nth 4 p))
                  (>= (+ 1e-07 (apply (quote r20-rb081:rbtk:bar-area) (nth 3 p))) demand))))
            (r20-rb081:rb2:query (nth 2 item) prior)))
        (foreach
          poly
          insufficient
          (if
            (> (r20-rb081:area poly) 0.01)
            (progn
              (setq
                extra
                (max
                  0.0
                  (min
                    (r20-rb081:area poly)
                    (-
                      (r20-rb081:area poly)
                      (apply (quote +) (mapcar (quote r20-rb081:area) (r20-rb081:subtract-covers poly previous))))))
                new-area
                (+ new-area extra)
                old-area
                (+ old-area (- (r20-rb081:area poly) extra))
                misses
                (cons poly misses))))))))
  (list (reverse misses) old-area new-area))

(defun
  r20-rb081:neighbors
  (rect index)
  (r20-rb081:rb2:query (mapcar (quote +) (nth 2 rect) (quote (-0.01 -0.01 0.01 0.01))) index))

(defun
  r20-rb081:output-range
  (item layer settings / frame theta)
  (setq frame (r20-rb081:frame (cadr item) layer) theta (nth 4 item))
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
          (cons 1000 (r20-rb081:rb2:g (quote text-layer) settings)))))))

(defun
  r20-rb081:output-rect
  (item layer range-layer color face style settings / sketch)
  (setq sketch (r20-rb081:sketch item layer range-layer color face style))
  (cons (r20-rb081:output-range item range-layer settings) (cdr sketch)))

(defun
  r20-rb081:outside-caps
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
              (r20-rb081:rbt:bounds-overlap (r20-rb081:rbtk:bounds piece) (car cap))
              (> (r20-rb081:area (r20-rb081:rbt:intersection piece (cadr cap))) 0.01))
            (r20-rb081:rbt:subtract piece (cadr cap))
            (list piece))
          parts)))
    (setq pieces (reverse parts)))
  pieces)

(defun r20-rb081:poly (data) (mapcar (quote cdr) (vl-remove-if-not (quote (lambda (pair) (= (car pair) 10))) data)))

(defun
  r20-rb081:polygon-index
  (polygons / id polygon entries)
  (setq id 0)
  (foreach polygon polygons (setq id (1+ id) entries (cons (list id polygon (r20-rb081:rbtk:bounds polygon)) entries)))
  (r20-rb081:rbtk:index entries))

(defun r20-rb081:rb2:g (k p) (cdr (assoc k p)))

(defun
  r20-rb081:rb2:query
  (box tree / out cell)
  (if
    (and tree (r20-rb081:rbt:bounds-overlap box (car tree)))
    (if
      (cadr tree)
      (progn
        (foreach cell (cadr tree) (if (r20-rb081:rbt:bounds-overlap box (nth 2 cell)) (setq out (cons cell out))))
        out)
      (append (r20-rb081:rb2:query box (nth 2 tree)) (r20-rb081:rb2:query box (nth 3 tree))))))

(defun
  r20-rb081:rb4a:label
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
        (r20-rb081:rb4a:textbox prefix h style)
        rightbox
        (r20-rb081:rb4a:textbox suffix h style)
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
        (r20-rb081:rbtk:world-point (list (+ lw gap (/ glyph 2.0)) (* h 0.47)) start ang))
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
                      (r20-rb081:rbtk:world-point
                        q
                        (r20-rb081:rbtk:world-point (list (+ lw gap (/ glyph 2.0)) 0.0) start ang)
                        ang)))
                  v))))))
      (setq point (polar start ang (- (+ lw (* 2.0 gap) glyph) (caar rightbox))))
      (append result (list (list "text" layer color point h suffix ang 0))))))

(defun
  r20-rb081:rb4a:style
  (base font big width / candidate n d)
  (setq candidate base n 0)
  (while
    (and
      (setq d (r20-rbwf:tblsearch "STYLE" candidate))
      (not
        (and
          (= (strcase (cdr (assoc 3 d))) (strcase font))
          (= (strcase (if (assoc 4 d) (cdr (assoc 4 d)) "")) (strcase big))
          (< (abs (- (cdr (assoc 41 d)) width)) 1e-08)
          (= (cdr (assoc 70 d)) 0)
          (= (cdr (assoc 71 d)) 0))))
    (setq n (1+ n) candidate (strcat base "-" (itoa n)))
    (r20-rb081:rbt:need (< n 100) "标注字体样式名称冲突过多，未生成。"))
  (if
    (null d)
    (r20-rb081:rbt:need
      (r20-rbwf:entmake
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
  r20-rb081:rb4a:textbox
  (s height style / box)
  (setq
    box
    (textbox
      (list
        (quote (0 . "TEXT"))
        (cons 1 s)
        (cons 7 style)
        (cons 40 height)
        (cons 41 (r20-rb081:rb4a:width style))
        (quote (50 . 0.0))
        (quote (72 . 0))
        (quote (73 . 0)))))
  (r20-rb081:rbt:need box "无法测量附加筋标注，未生成。")
  box)

(defun
  r20-rb081:rb4a:width
  (style / d)
  (setq d (r20-rbwf:tblsearch "STYLE" style))
  (if (assoc 41 d) (cdr (assoc 41 d)) 0.7))

(defun
  r20-rb081:rbt:bounds-overlap
  (a b)
  (and (< (car a) (nth 2 b)) (< (car b) (nth 2 a)) (< (cadr a) (nth 3 b)) (< (cadr b) (nth 3 a))))

(defun
  r20-rb081:rbt:clean-poly
  (ps / result p)
  (foreach p ps (if (or (null result) (> (distance p (car result)) 1e-05)) (setq result (cons p result))))
  (setq result (reverse result))
  (if
    (and (> (length result) 1) (< (distance (car result) (last result)) 1e-05))
    (setq result (reverse (cdr (reverse result)))))
  (if (and (>= (length result) 3) (> (abs (r20-rb081:rbtk:area result)) 0.0001)) result))

(defun
  r20-rb081:rbt:half
  (ps a b sign / out prev dp dc curr ratio hit)
  (if
    ps
    (progn
      (setq prev (last ps) dp (* sign (r20-rb081:rbtk:cross a b prev)))
      (foreach
        curr
        ps
        (setq dc (* sign (r20-rb081:rbtk:cross a b curr)))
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
      (r20-rb081:rbt:clean-poly (reverse out)))))

(defun
  r20-rb081:rbt:intersection
  (subject clip / tail remaining)
  (if (< (r20-rb081:rbtk:area clip) 0.0) (setq clip (reverse clip)))
  (setq remaining subject tail (append clip (list (car clip))))
  (while
    (and remaining (cdr tail))
    (setq remaining (r20-rb081:rbt:half remaining (car tail) (cadr tail) 1.0) tail (cdr tail)))
  remaining)

(defun r20-rb081:rbt:need (test message) (if (not test) (r20-rb081:rbtk:fail message)))

(defun
  r20-rb081:rbt:subtract
  (subject cutter / remaining out outside tail)
  (if (< (r20-rb081:rbtk:area cutter) 0.0) (setq cutter (reverse cutter)))
  (setq remaining subject tail (append cutter (list (car cutter))))
  (while
    (and remaining (cdr tail))
    (setq outside (r20-rb081:rbt:half remaining (car tail) (cadr tail) -1.0))
    (if outside (setq out (cons outside out)))
    (setq remaining (r20-rb081:rbt:half remaining (car tail) (cadr tail) 1.0) tail (cdr tail)))
  (reverse out))

(defun
  r20-rb081:rbtf:locked
  (layer / data)
  (setq data (r20-rbwf:tblsearch "LAYER" layer))
  (or (null data) (/= 0 (logand 4 (cdr (assoc 70 data))))))

(defun
  r20-rb081:rbtio:ensure-layer
  (name color)
  (if
    (r20-rbwf:tblsearch "LAYER" name)
    (not (r20-rb081:rbtf:locked name))
    (r20-rbwf:entmake
      (list
        (quote (0 . "LAYER"))
        (quote (100 . "AcDbSymbolTableRecord"))
        (quote (100 . "AcDbLayerTableRecord"))
        (cons 2 name)
        (quote (70 . 0))
        (cons 62 color)
        (quote (6 . "Continuous"))))))

(defun r20-rb081:rbtk:angle-key (angle) (r20-rb081:rbtk:round-even (/ (r20-rb081:rbtk:axis-angle angle) 1e-06)))

(defun
  r20-rb081:rbtk:area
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
  r20-rb081:rbtk:axis-angle
  (angle)
  (setq angle (rem angle pi))
  (if (< angle 0.0) (setq angle (+ angle pi)))
  (if (< (min angle (- pi angle)) 1e-10) 0.0 angle))

(defun r20-rb081:rbtk:bar-area (diameter spacing) (/ (* (/ (* pi (* diameter diameter)) 4.0) 1000.0) spacing))

(defun
  r20-rb081:rbtk:bounds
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
  r20-rb081:rbtk:box-union
  (a b)
  (if a (list (min (car a) (car b)) (min (cadr a) (cadr b)) (max (nth 2 a) (nth 2 b)) (max (nth 3 a) (nth 3 b))) b))

(defun
  r20-rb081:rbtk:cross
  (a b c)
  (- (* (- (car b) (car a)) (- (cadr c) (cadr b))) (* (- (cadr b) (cadr a)) (- (car c) (car b)))))

(defun r20-rb081:rbtk:drop (n items) (repeat n (setq items (cdr items))) items)

(defun r20-rb081:rbtk:fail (message) (setq *r20-rbwf-last-error* message) (setq *r20-rb081-rbtk-last-error* message) (exit))

(defun
  r20-rb081:rbtk:index
  (cells / box cell axis ordered half left right)
  (foreach cell cells (setq box (r20-rb081:rbtk:box-union box (nth 2 cell))))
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
        (r20-rb081:rbtk:index (r20-rb081:rbtk:take half ordered))
        right
        (r20-rb081:rbtk:index (r20-rb081:rbtk:drop half ordered)))
      (list box nil left right))))

(defun
  r20-rb081:rbtk:less
  (a b)
  (cond
    ((equal a b) nil)
    ((and (listp a) (listp b))
      (while (and a b (equal (car a) (car b))) (setq a (cdr a) b (cdr b)))
      (cond ((null a) (not (null b))) ((null b) nil) (t (r20-rb081:rbtk:less (car a) (car b)))))
    (t (< a b))))

(defun
  r20-rb081:rbtk:local-points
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
  r20-rb081:rbtk:readable
  (angle)
  (setq angle (rem angle (* 2.0 pi)))
  (if (< angle 0) (setq angle (+ angle (* 2.0 pi))))
  (if (and (> angle (/ pi 2.0)) (<= angle (* pi 1.5))) (rem (+ angle pi) (* 2.0 pi)) angle))

(defun
  r20-rb081:rbtk:round-even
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

(defun r20-rb081:rbtk:sorted (items) (vl-sort items (quote r20-rb081:rbtk:less)))

(defun
  r20-rb081:rbtk:take
  (n items / out)
  (repeat n (setq out (cons (car items) out) items (cdr items)))
  (reverse out))

(defun
  r20-rb081:rbtk:world-point
  (p origin angle)
  (list
    (+ (car origin) (* (cos angle) (car p)) (- (* (sin angle) (cadr p))))
    (+ (cadr origin) (* (sin angle) (car p)) (* (cos angle) (cadr p)))))

(defun
  r20-rb081:rbtk:xy
  (data / normal)
  (setq normal (cdr (assoc 210 data)))
  (or (null normal) (equal normal (quote (0.0 0.0 1.0)) 1e-09)))

(defun
  r20-rb081:rbz:within
  (point box)
  (and box (<= (car box) (car point) (nth 2 box)) (<= (cadr box) (cadr point) (nth 3 box))))

(defun
  r20-rb081:read-grid
  (window settings / ss i data values poly bounds rows key previous entry unique)
  (setq
    ss
    (r20-rbwf:ssget
      "_X"
      (quote ((0 . "LWPOLYLINE") (8 . "RBCELL-DEMAND,RBCELL-CHECK") (410 . "Model") (-3 ("RBCELL")))))
    i
    0)
  (repeat
    (if ss (sslength ss) 0)
    (setq data (r20-rbwf:entget (ssname ss i) (quote ("RBCELL"))) i (1+ i))
    (if
      (and
        (setq values (r20-rb081:record data))
        (equal (nth 2 values) (r20-rb081:rb2:g (quote spacing) settings) 1e-08)
        (equal (strcase (nth 4 values)) (strcase (r20-rb081:rb2:g (quote text-layer) settings)))
        (r20-rb081:rbtk:xy data)
        (or (null (assoc 38 data)) (equal (cdr (assoc 38 data)) 0.0 1e-07))
        (= 1 (logand 1 (cdr (assoc 70 data))))
        (not (vl-some (quote (lambda (p) (and (= (car p) 42) (/= (cdr p) 0.0)))) data))
        (setq poly (mapcar (quote cdr) (vl-remove-if-not (quote (lambda (p) (= (car p) 10))) data)))
        (>= (length poly) 3)
        (vl-every (quote (lambda (p) (r20-rb081:inside-window (list nil nil p) window))) poly))
      (setq
        bounds
        (r20-rb081:rbtk:bounds poly)
        key
        (list
          (r20-rb081:rbtk:sorted poly)
          (r20-rb081:rbtk:angle-key (nth 3 values))
          (nth 1 values)
          (vl-symbol-name (car values)))
        rows
        (cons (list key poly bounds (nth 1 values) (nth 3 values) (car values)) rows))))
  (foreach
    entry
    (vl-sort rows (quote (lambda (a b) (r20-rb081:rbtk:less (car a) (car b)))))
    (if (not (equal (car entry) previous)) (setq previous (car entry) unique (cons entry unique))))
  (reverse unique))

(defun
  r20-rb081:read-layout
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
    (r20-rb081:world-window window)
    suffix
    (substr stage 3)
    pattern
    (strcat stage "-?-?-")
    ss
    (r20-rbwf:ssget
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
      (r20-rbwf:entget (ssname ss i) (list stage))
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
        (setq polygon (r20-rb081:poly data))
        (r20-rb081:touches-area polygon view))
      (progn
        (r20-rb081:rbt:need
          (vl-every (quote (lambda (p) (r20-rb081:inside-window (list nil nil p) window))) polygon)
          (strcat "选框切到" suffix "矩形，请完整框住要整理的范围。"))
        (r20-rb081:rbt:need
          (setq source (r20-rb081:source-rect data polygon stage))
          (strcat "框内有旧版" suffix "范围框，请用新版" suffix "重新生成一次。"))
        (setq
          tag
          (substr layer 1 (- (strlen layer) 6))
          settings
          (list (cons (quote text-layer) (cadr source)) (cons (quote spacing) (cadr (nth 3 (car source))))))
        (r20-rb081:rbt:need
          (or (null prefix) (and (= prefix tag) (equal settings frame)))
          (strcat "框内有多组" suffix "结果，请按同一筋向、板面和参数分别框选。"))
        (setq prefix tag frame settings base (cons (car source) base)))))
  (r20-rb081:rbt:need base (strcat "框内没有识别到" suffix "范围框，请框选新版" suffix "结果。"))
  (setq i 0)
  (repeat
    (sslength ss)
    (setq
      data
      (r20-rbwf:entget (ssname ss i) (list stage))
      i
      (1+ i)
      layer
      (cdr (assoc 8 data))
      type
      (cdr (assoc 0 data)))
    (if
      (wcmatch layer (strcat prefix "-CHECK," prefix "-GAP," prefix "-LIMIT," prefix "-PROTECT"))
      (cond
        ((and (= type "LWPOLYLINE") (setq polygon (r20-rb081:poly data)) (r20-rb081:touches-area polygon view))
          (setq barriers (cons polygon barriers))
          (if
            (= layer (strcat prefix "-PROTECT"))
            (setq protections (cons polygon protections))
            (setq notes (cons data notes))))
        ((and
            (member type (quote ("TEXT" "CIRCLE")))
            (r20-rb081:inside-window (list nil nil (list (cadr (assoc 10 data)) (caddr (assoc 10 data)))) window))
          (if (= type "CIRCLE") (setq uncertain t))
          (setq notes (cons data notes))))))
  (list base prefix frame notes barriers uncertain protections))

(defun
  r20-rb081:record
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
          (r20-rb081:rbtk:axis-angle (atan (cadr axis) (car axis)))
          layer)))))

(defun
  r20-rb081:rectangle
  (id box spec theta origin / poly)
  (setq poly (r20-rb081:world (r20-rb081:corners box) (list origin theta)))
  (list id poly (r20-rb081:rbtk:bounds poly) spec theta box origin))

(defun r20-rb081:same-axis (a b) (equal (r20-rb081:rbtk:angle-key a) (r20-rb081:rbtk:angle-key b)))

(defun r20-rb081:same-frame (a b) (equal (nth 4 a) (nth 4 b) 1e-09))

(defun
  r20-rb081:sketch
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
    (r20-rb081:rbtk:world-point (list x y) origin theta)
    a
    (r20-rb081:rbtk:world-point (list l y) origin theta)
    z
    (r20-rb081:rbtk:world-point (list r y) origin theta)
    depth
    (min 200.0 (* 0.2 across) (* 0.2 net-length))
    width
    (min 50.0 (* 0.14 (min net-length across)))
    readable
    (r20-rb081:rbtk:readable theta)
    side
    (+ readable (/ pi 2.0))
    c
    (r20-rb081:rbtk:world-point (list x b) origin theta)
    d
    (r20-rb081:rbtk:world-point (list x top) origin theta)
    label
    (strcat "附加" face ": %%132" (itoa (car (nth 3 rect))) "@" (rtos (cadr (nth 3 rect)) 2 2))
    length-label
    (rtos net-length 2 0)
    label-box
    (r20-rb081:rb4a:textbox (if (= *r20-rb081-symbol-mode* "TSSD") label (vl-string-subst "OO" "%%132" label)) 1.0 style)
    size
    (min 150.0 (/ (* 0.65 net-length) (- (caadr label-box) (caar label-box))) (* 0.2 across))
    layer-data
    (list
      (r20-rb081:frame (cadr rect) range-layer)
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
        (r20-rb081:rb4a:textbox length-label (* 0.85 size) style)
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
          (r20-rb081:line layer 2 c d)
          (r20-rb081:arrow layer 2 c (- theta (/ pi 2.0)) depth)
          (r20-rb081:arrow layer 2 d (+ theta (/ pi 2.0)) depth)
          (r20-rb081:line layer 3 dim-a dim-left)
          (r20-rb081:line layer 3 dim-right dim-b)
          (r20-rb081:line layer 3 a (polar dim-a (+ side pi) (* 0.3 size)))
          (r20-rb081:line layer 3 z (polar dim-b (+ side pi) (* 0.3 size)))
          (r20-rb081:arrow layer 3 dim-a (+ theta pi) dim-depth)
          (r20-rb081:arrow layer 3 dim-b theta dim-depth)
          (list
            (quote (0 . "CIRCLE"))
            (quote (100 . "AcDbEntity"))
            (cons 8 layer)
            (quote (62 . 2))
            (quote (100 . "AcDbCircle"))
            (cons 10 (append center (quote (0.0))))
            (cons 40 (min (* 0.62 size) (* 0.1 across))))
          (r20-rb081:text layer 7 dim-mid (* 0.85 size) length-label 0.0 style t))
        (r20-rb081:bar-label layer color label-point size label readable style)))
    layer-data))

(defun
  r20-rb081:source-rect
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
        (r20-rb081:rbtk:axis-angle (atan (cadr axis) (car axis)))
        bounds
        (r20-rb081:local-box polygon (car polygon) theta))
      (if
        (equal (r20-rb081:area polygon) (r20-rb081:box-area bounds) (max 0.01 (* 1e-08 (r20-rb081:area polygon))))
        (list
          (r20-rb081:rectangle 0 bounds (list (cdr (nth 2 info)) (cdr (nth 3 info))) theta (car polygon))
          (cdr (nth 5 info)))))))

(defun r20-rb081:span (box axis) (- (nth (+ axis 2) box) (nth axis box)))

(defun
  r20-rb081:subtract-covers
  (poly hits / pairs)
  (setq pairs (mapcar (quote (lambda (p) (list (nth 2 p) (cadr p)))) hits))
  (r20-rb081:outside-caps (list poly) pairs))

(defun
  r20-rb081:text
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
      (cons 41 (r20-rb081:rb4a:width style))
      (cons 50 theta)))
  (if centered (append data (list (quote (72 . 1)) (cons 11 (append point (quote (0.0)))))) data))

(defun r20-rb081:touches-area (a b) (> (r20-rb081:area (r20-rb081:rbt:intersection a b)) 0.01))

(defun
  r20-rb081:world
  (poly family)
  (mapcar (quote (lambda (point) (r20-rb081:rbtk:world-point point (car family) (cadr family)))) poly))

(defun
  r20-rb081:world-window
  (window)
  (mapcar
    (quote (lambda (p / world) (setq world (trans (append p (quote (0.0))) 1 0)) (list (car world) (cadr world))))
    (r20-rb081:corners window)))

(defun
  r20-rb081:edge-in-direction
  (a b axis / across)
  (setq across (- 1 axis))
  (and
    (equal (nth across a) (nth across b) 1e-06)
    (equal (nth (+ across 2) a) (nth (+ across 2) b) 1e-06)
    (or (equal (nth (+ axis 2) a) (nth axis b) 1e-06) (equal (nth axis a) (nth (+ axis 2) b) 1e-06))))

(defun
  r20-rb081:short-run
  (seed index length-limit / run queue item peer bounds)
  (setq run (list seed) queue run)
  (while
    queue
    (setq item (car queue) queue (cdr queue))
    (foreach
      peer
      (r20-rb081:neighbors item index)
      (if
        (and
          (not (member peer run))
          (r20-rb081:same-frame seed peer)
          (< (r20-rb081:span (nth 5 peer) 0) length-limit)
          (setq bounds (r20-rb081:local-box (cadr peer) (nth 6 item) (nth 4 item)))
          (r20-rb081:edge-in-direction (nth 5 item) bounds 0))
        (setq run (cons peer run) queue (cons peer queue)))))
  run)

(defun
  r20-rb081:checked-union
  (group index window barriers demand-index / seed theta origin member-box item bounds high trial needs)
  (setq seed (car group) theta (nth 4 seed) origin (nth 6 seed) high seed)
  (foreach
    item
    group
    (setq member-box (r20-rb081:local-box (cadr item) origin theta) bounds (r20-rb081:rbtk:box-union bounds member-box))
    (if (> (r20-rb081:capacity item) (r20-rb081:capacity high)) (setq high item)))
  (setq trial (r20-rb081:rectangle 0 bounds (nth 3 high) theta origin))
  (if
    (and
      (r20-rb081:clear-extension bounds (list origin theta) window barriers)
      (not
        (vl-some
          (quote (lambda (other) (and (not (member other group)) (r20-rb081:touches-area (cadr other) (cadr trial)))))
          (r20-rb081:rb2:query (nth 2 trial) index)))
      (setq needs (r20-rb081:rb2:query (nth 2 trial) demand-index))
      (vl-some
        (quote
          (lambda (row) (and (r20-rb081:same-axis theta (nth 4 row)) (r20-rb081:touches-area (cadr row) (cadr trial)))))
        needs)
      (<= (nth 2 (r20-rb081:missing needs (list trial) group)) 0.01))
    trial))

(defun
  r20-rb081:merge-short-runs
  (layout window barriers demand-index length-limit / index seen removed proposed rect run trial)
  (setq index (r20-rb081:rbtk:index layout))
  (foreach
    rect
    layout
    (if
      (and (not (member rect seen)) (< (r20-rb081:span (nth 5 rect) 0) length-limit))
      (progn
        (setq run (r20-rb081:short-run rect index length-limit) seen (append run seen))
        (if
          (and (cdr run) (setq trial (r20-rb081:checked-union run index window barriers demand-index)))
          (setq removed (append run removed) proposed (cons trial proposed))))))
  (list
    (r20-rb081:index-layout
      (append (vl-remove-if (quote (lambda (rect) (member rect removed))) layout) (reverse proposed)))
    (length proposed)))

(defun
  r20-rb081:merge-narrow-bands
  (layout window barriers demand-index width-limit / count changed index host peer transverse trial)
  (setq count 0 changed t)
  (while
    changed
    (setq changed nil index (r20-rb081:rbtk:index layout))
    (foreach
      host
      layout
      (if
        (null changed)
        (foreach
          peer
          (r20-rb081:neighbors host index)
          (if
            (and
              (null changed)
              (/= (car host) (car peer))
              (r20-rb081:same-frame host peer)
              (<= (r20-rb081:span (nth 5 peer) 1) width-limit)
              (< (r20-rb081:span (nth 5 peer) 1) (r20-rb081:span (nth 5 host) 1))
              (setq transverse (r20-rb081:local-box (cadr peer) (nth 6 host) (nth 4 host)))
              (r20-rb081:edge-in-direction (nth 5 host) transverse 1)
              (setq trial (r20-rb081:checked-union (list host peer) index window barriers demand-index)))
            (setq changed (list host peer))))))
    (if
      changed
      (setq
        layout
        (r20-rb081:index-layout (cons trial (vl-remove-if (quote (lambda (rect) (member rect changed))) layout)))
        count
        (1+ count))))
  (list layout count))

(defun r20-rb081:band-spec (a b) (nth 3 (if (> (r20-rb081:capacity a) (r20-rb081:capacity b)) a b)))

(defun
  r20-rb081:band-clear
  (rect group index window barriers demand-index / theta origin area box needs)
  (setq
    theta
    (nth 4 rect)
    origin
    (nth 6 rect)
    box
    (nth 5 rect)
    needs
    (r20-rb081:rb2:query (nth 2 rect) demand-index)
    area
    (r20-rb081:capacity rect))
  (and
    (r20-rb081:clear-extension box (list origin theta) window barriers)
    (not
      (vl-some
        (quote (lambda (other) (and (not (member other group)) (r20-rb081:touches-area (cadr other) (cadr rect)))))
        (r20-rb081:rb2:query (nth 2 rect) index)))
    (not
      (vl-some
        (quote
          (lambda
            (row)
            (and
              (or (not (r20-rb081:same-axis theta (nth 4 row))) (< (+ area 1e-07) (* 100.0 (nth 3 row))))
              (r20-rb081:touches-area (cadr row) (cadr rect)))))
        needs))))

(defun
  r20-rb081:staggered-pair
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
    (r20-rb081:local-box (cadr a) origin theta)
    high
    (r20-rb081:local-box (cadr b) origin theta)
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
        (r20-rb081:rectangle
          0
          (list (min wing-left (car low)) (cadr low) (max wing-right (nth 2 low)) split)
          (r20-rb081:band-spec wing a)
          theta
          origin)
        new-high
        (r20-rb081:rectangle
          0
          (list (min wing-left (car high)) split (max wing-right (nth 2 high)) (nth 3 high))
          (r20-rb081:band-spec wing b)
          theta
          origin)
        additions
        (vl-remove-if-not
          (quote (lambda (box) (> (r20-rb081:box-area box) 0.01)))
          (list
            (list wing-left (cadr low) wing-right (cadr host))
            (list wing-left (nth 3 host) wing-right (nth 3 high)))))
      (if
        (and
          (r20-rb081:band-clear new-low group index window barriers demand-index)
          (r20-rb081:band-clear new-high group index window barriers demand-index))
        (list
          group
          (list new-low new-high)
          (mapcar (quote (lambda (box) (r20-rb081:world (r20-rb081:corners box) (list origin theta)))) additions)
          (apply (quote +) (mapcar (quote r20-rb081:box-area) additions)))))))

(defun
  r20-rb081:staggered-bands
  (layout window barriers demand-index length-limit / index count chosen wing neighbors a b side proposal areas)
  (setq count 0)
  (setq chosen t)
  (while
    chosen
    (setq chosen nil index (r20-rb081:rbtk:index layout))
    (foreach
      wing
      layout
      (if
        (and (null chosen) (< (r20-rb081:span (nth 5 wing) 0) length-limit))
        (progn
          (setq
            neighbors
            (vl-remove-if-not
              (quote
                (lambda
                  (peer)
                  (and
                    (/= (car wing) (car peer))
                    (r20-rb081:same-frame wing peer)
                    (< (r20-rb081:span (nth 5 peer) 0) length-limit))))
              (r20-rb081:neighbors wing index)))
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
                      (setq proposal (r20-rb081:staggered-pair wing a b side index window barriers demand-index))
                      (or (null chosen) (< (nth 3 proposal) (nth 3 chosen))))
                    (setq chosen proposal)))))))))
    (if
      chosen
      (setq
        layout
        (r20-rb081:index-layout
          (append (vl-remove-if (quote (lambda (rect) (member rect (car chosen)))) layout) (cadr chosen)))
        areas
        (append (caddr chosen) areas)
        count
        (1+ count))))
  (list layout count areas))

(defun
  r20-rb081:side-band-pair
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
    (r20-rb081:local-box (cadr left) origin theta)
    right-box
    (r20-rb081:local-box (cadr right) origin theta)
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
        (r20-rb081:rectangle
          0
          (list (car left-box) band-low (nth 2 right-box) band-high)
          (r20-rb081:band-spec host (if (> (r20-rb081:capacity left) (r20-rb081:capacity right)) left right))
          theta
          origin)
        rest
        (r20-rb081:rectangle 0 (list (car center) rest-low (nth 2 center) rest-high) (nth 3 host) theta origin))
      (if
        (and
          (r20-rb081:band-clear band group frame window barriers demand-index)
          (r20-rb081:band-clear rest group frame window barriers demand-index))
        (list group (list band rest))))))

(defun
  r20-rb081:merge-side-bands
  (layout window barriers demand-index length-limit / changed count index host peers left right)
  (setq changed t count 0)
  (while
    changed
    (setq changed nil index (r20-rb081:rbtk:index layout))
    (foreach
      host
      layout
      (if
        (and (null changed) (< (r20-rb081:span (nth 5 host) 0) length-limit))
        (progn
          (setq
            peers
            (vl-remove-if-not
              (quote
                (lambda
                  (peer)
                  (and
                    (/= (car host) (car peer))
                    (r20-rb081:same-frame host peer)
                    (< (r20-rb081:span (nth 5 peer) 0) length-limit))))
              (r20-rb081:neighbors host index)))
          (foreach
            left
            peers
            (foreach
              right
              peers
              (if
                (and (null changed) (/= (car left) (car right)))
                (setq changed (r20-rb081:side-band-pair host left right index window barriers demand-index))))))))
    (if
      changed
      (setq
        layout
        (r20-rb081:index-layout
          (append (vl-remove-if (quote (lambda (rect) (member rect (car changed)))) layout) (cadr changed)))
        count
        (1+ count))))
  (list layout count))

(defun
  r20-rb081:directional-plan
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
    (r20-rb081:index-layout base)
    demand-index
    (r20-rb081:rbtk:index (r20-rb081:index-layout demand))
    longitudinal
    (r20-rb081:merge-short-runs indexed window barriers demand-index length-limit)
    side-bands
    (r20-rb081:merge-side-bands (car longitudinal) window barriers demand-index length-limit)
    staggered
    (r20-rb081:staggered-bands (car side-bands) window barriers demand-index length-limit)
    transverse
    (r20-rb081:merge-narrow-bands (car staggered) window barriers demand-index width-limit)
    result
    (car transverse))
  (if
    (> (nth 2 (r20-rb081:missing demand result indexed)) 0.01)
    (list base 0 0 t)
    (list result (cadr longitudinal) (cadr transverse) nil (cadr staggered) (caddr staggered) (cadr side-bands))))

(defun
  r20-rb081:positive-setting
  (label default / value)
  (initget 6)
  (setq value (r20-rbwf:getreal (strcat "\n" label "(mm)<" (rtos default 2 3) ">：")))
  (if value value default))

(defun
  r20-rb081:trial-geometry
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
  (r20-rb081:rbt:need
    (and (r20-rb081:rbtio:ensure-layer layer color) (r20-rb081:rbtio:ensure-layer range-layer 4))
    "无法建立08.1试用图层。")
  (setq style (r20-rb081:font nil))
  (foreach
    rect
    layout
    (setq geometry (append (r20-rb081:output-rect rect layer range-layer color face style settings) geometry)))
  (foreach
    note
    (nth 3 stored)
    (setq
      check-layer
      (strcat prefix (substr (cdr (assoc 8 note)) 9))
      data
      (vl-remove-if (quote (lambda (pair) (member (car pair) (quote (-1 5 330 -3 67 410))))) note))
    (r20-rb081:rbt:need
      (r20-rb081:rbtio:ensure-layer check-layer (if (wcmatch check-layer "*-LIMIT") 6 30))
      "无法建立08.1待核图层。")
    (setq geometry (cons (subst (cons 8 check-layer) (assoc 8 data) data) geometry)))
  (if
    (nth 6 stored)
    (progn
      (setq check-layer (strcat prefix "-PROTECT"))
      (r20-rb081:rbt:need (r20-rb081:rbtio:ensure-layer check-layer 30) "无法建立08.1保护图层。")
      (foreach
        protect
        (nth 6 stored)
        (setq geometry (cons (append (r20-rb081:frame protect check-layer) (quote ((60 . 1)))) geometry)))))
  (if
    additions
    (progn
      (setq check-layer (strcat prefix "-EXTENSION"))
      (r20-rb081:rbt:need (r20-rb081:rbtio:ensure-layer check-layer 6) "无法建立08.1补入范围图层。")
      (foreach protect additions (setq geometry (cons (r20-rb081:frame protect check-layer) geometry)))))
  geometry)

(defun
  r20-rbwf081:entry
  (/
    *error*
    *r20-rb081-rbtk-last-error*
    *r20-rb081-symbol-mode*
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
    (message) (setq *r20-rbwf-last-error* message)
    (princ (strcat "\n08.1停止：" (if *r20-rb081-rbtk-last-error* *r20-rb081-rbtk-last-error* message)))
    (princ))
  (r20-rb081:rbt:need (> (getvar "CVPORT") 1) "请在模型空间使用。")
  (r20-rb081:rbt:need (setq a (r20-rbwf:getpoint "\n完整框选08结果及对应01网格，第一个角点：")) "已取消。")
  (r20-rb081:rbt:need (setq b (r20-rbwf:getcorner a "\n对角点：")) "已取消。")
  (setq window (r20-rb081:rbtk:bounds (list a b)))
  (r20-rb081:rbt:need (> (r20-rb081:box-area window) 0.0) "请框出有面积的范围。")
  (setq
    world
    (r20-rb081:world-window window)
    stored
    (r20-rb081:read-layout window "RB08")
    base
    (car stored)
    settings
    (nth 2 stored)
    prefix
    (strcat "RB081" (substr (cadr stored) 5)))
  (foreach
    old
    (r20-rb081:made)
    (if
      (and
        (= (cdr (assoc 8 (r20-rbwf:entget old nil))) (strcat prefix "-RANGE"))
        (r20-rb081:touches-area (r20-rb081:poly (r20-rbwf:entget old nil)) world))
      (r20-rb081:rbt:need nil "框内已有08.1试用结果，请先运行RBDIRTRIALCLEAR。")))
  (setq grid (r20-rb081:read-grid window settings))
  (r20-rb081:rbt:need grid "框内没有08对应的01逐格数据，无法复核。")
  (setq
    length-limit
    (r20-rb081:positive-setting "顺筋向短块长度阈值" 3000.0)
    width-limit
    (r20-rb081:positive-setting "窄带布筋宽度阈值" (* 2.0 (cdr (assoc (quote spacing) settings))))
    demand
    (vl-remove-if-not (quote (lambda (row) (eq (nth 5 row) (quote demand)))) grid)
    result
    (if
      (or (nth 5 stored) (null demand))
      (list base 0 0 t)
      (r20-rb081:directional-plan base demand window (r20-rb081:polygon-index (nth 4 stored)) length-limit width-limit)))
  (if (nth 3 result) (princ "\n有未落格数据、无可核需求或整体验证未通过，沿用08。"))
  (r20-rb081:draw (r20-rb081:trial-geometry (car result) stored prefix (nth 5 result)))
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
  r20-rb082:area
  (poly / origin)
  (if
    poly
    (progn
      (setq origin (car poly))
      (abs (r20-rb082:rbtk:area (mapcar (quote (lambda (pt) (mapcar (quote -) pt origin))) poly))))
    0.0))

(defun
  r20-rb082:arrow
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
  r20-rb082:bar-label
  (layer color anchor height label theta style / record out item)
  (setq record (list "text" layer color anchor height label theta 0))
  (if
    (= *r20-rb082-symbol-mode* "TSSD")
    (list (r20-rb082:text layer color anchor height label theta style t))
    (progn
      (foreach
        item
        (r20-rb082:rb4a:label record style)
        (setq
          out
          (cons
            (cond
              ((= (car item) "text") (r20-rb082:text layer color (nth 3 item) height (nth 5 item) theta style nil))
              ((= (car item) "line") (r20-rb082:line layer color (car (nth 3 item)) (cadr (nth 3 item))))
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

(defun r20-rb082:box-area (box) (* (r20-rb082:span box 0) (r20-rb082:span box 1)))

(defun r20-rb082:capacity (rect) (apply (quote r20-rb082:rbtk:bar-area) (nth 3 rect)))

(defun
  r20-rb082:clear-extension
  (box family window protected / world bounds)
  (setq world (r20-rb082:world (r20-rb082:corners box) family) bounds (r20-rb082:rbtk:bounds world))
  (and
    (vl-every (quote (lambda (point) (r20-rb082:inside-window (list nil nil point) window))) world)
    (not
      (vl-some
        (quote (lambda (hit) (> (r20-rb082:area (r20-rb082:rbt:intersection (cadr hit) world)) 1.0)))
        (r20-rb082:rb2:query bounds protected)))))

(defun
  r20-rb082:corners
  (box)
  (list
    (list (car box) (cadr box))
    (list (nth 2 box) (cadr box))
    (list (nth 2 box) (nth 3 box))
    (list (car box) (nth 3 box))))

(defun
  r20-rb082:cut-intervals
  (left right spans / at end out span)
  (setq at left)
  (foreach
    span
    (vl-sort spans (quote r20-rb082:rbtk:less))
    (setq end (min right (car span)))
    (if (> (- end at) 0.001) (setq out (cons (list at end) out)))
    (setq at (max at (cadr span))))
  (if (> (- right at) 0.001) (setq out (cons (list at right) out)))
  (reverse out))

(defun
  r20-rb082:draw
  (geometry / data made attempt)
  (r20-rb082:rbt:need (or (r20-rbwf:tblsearch "APPID" "RB082") (regapp "RB082")) "无法注册08.1标记。")
  (setq
    attempt
    (vl-catch-all-apply
      (quote
        (lambda
          ()
          (foreach
            data
            geometry
            (r20-rb082:rbt:need
              (r20-rbwf:entmake
                (if
                  (assoc -3 data)
                  data
                  (if (assoc -3 data) data (append data (quote ((-3 ("RB082" (1000 . "STEP082-1")))))))))
              "无法写入08结果。")
            (setq made (cons (entlast) made)))))
      nil))
  (if
    (vl-catch-all-error-p attempt)
    (progn (foreach data made (entdel data)) (r20-rb082:rbt:need nil "08结果写入失败，已撤回本次图元。"))))

(defun
  r20-rb082:edge-touch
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
          (<= (abs (r20-rb082:rbtk:cross p q u)) (* tol (distance p q)))
          (<= (abs (r20-rb082:rbtk:cross p q v)) (* tol (distance p q))))
        (setq shared t))))
  shared)

(defun
  r20-rb082:fold-strips
  (strips / groups key previous block bounds out)
  (setq groups (r20-rb082:rbtk:relations (mapcar (quote (lambda (b) (list (list (car b) (nth 2 b)) b))) strips)))
  (foreach
    key
    (r20-rb082:rbtk:sorted (mapcar (quote (lambda (b) (list (car b) (nth 2 b)))) strips))
    (if
      (not (equal key previous))
      (progn
        (setq bounds nil previous key)
        (foreach
          block
          (r20-rb082:rbtk:get key groups)
          (if
            (and bounds (equal (nth 3 bounds) (cadr block) 0.001))
            (setq bounds (list (car bounds) (cadr bounds) (nth 2 bounds) (nth 3 block)))
            (progn (if bounds (setq out (cons bounds out))) (setq bounds block))))
        (if bounds (setq out (cons bounds out))))))
  (reverse out))

(defun
  r20-rb082:font
  (requested / small big font style)
  (setq small (findfile "tssdeng.shx") big (findfile "tssdchn.shx"))
  (if (null big) (setq big (findfile "gbcbig.shx")))
  (if
    (and small big)
    (progn
      (setq *r20-rb082-symbol-mode* "TSSD")
      (r20-rb082:rb4a:style
        "RB082-REBAR-TSSD"
        (strcat (vl-filename-base small) (vl-filename-extension small))
        (strcat (vl-filename-base big) (vl-filename-extension big))
        0.7))
    (progn
      (setq font (findfile (strcat (getenv "WINDIR") "/Fonts/simfang.ttf")))
      (if (null font) (setq font (findfile (strcat (getenv "WINDIR") "/Fonts/simsun.ttc"))))
      (r20-rb082:rbt:need font "未找到可显示中文的系统字体，未生成；请检查Windows仿宋或宋体。")
      (setq *r20-rb082-symbol-mode* "GEOMETRY")
      (princ "\n工程钢筋字体不齐：已采用系统中文字体，三级钢符号使用原生图形备用画法。")
      (r20-rb082:rb4a:style "RB082-REBAR-CN" font "" 0.7))))

(defun
  r20-rb082:frame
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
  r20-rb082:index-layout
  (layout / i)
  (setq i 0)
  (mapcar (quote (lambda (rect) (cons (setq i (1+ i)) (cdr rect)))) layout))

(defun r20-rb082:inside-window (number box) (r20-rb082:rbz:within (trans (append (nth 2 number) (quote (0.0))) 0 1) box))

(defun
  r20-rb082:line
  (layer color a b)
  (list
    (quote (0 . "LINE"))
    (quote (100 . "AcDbEntity"))
    (cons 8 layer)
    (cons 62 color)
    (quote (100 . "AcDbLine"))
    (cons 10 (append a (quote (0.0))))
    (cons 11 (append b (quote (0.0))))))

(defun r20-rb082:local-box (poly origin theta) (r20-rb082:rbtk:bounds (r20-rb082:rbtk:local-points poly origin theta)))

(defun
  r20-rb082:made
  (/ ss i data entities)
  (setq ss (r20-rbwf:ssget "_X" (quote ((8 . "RB082-*") (410 . "Model") (-3 ("RB082"))))) i 0)
  (repeat
    (if ss (sslength ss) 0)
    (setq data (ssname ss i) i (1+ i))
    (if
      (equal (cdr (assoc 1000 (cdadr (assoc -3 (r20-rbwf:entget data (quote ("RB082"))))))) "STEP082-1")
      (setq entities (cons data entities))))
  entities)

(defun
  r20-rb082:missing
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
  (setq cover (r20-rb082:rbtk:index rectangles) prior (r20-rb082:rbtk:index baseline) new-area 0.0 old-area 0.0)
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
              (r20-rb082:same-axis theta (nth 4 p))
              (>= (+ 1e-07 (apply (quote r20-rb082:rbtk:bar-area) (nth 3 p))) demand))))
        (r20-rb082:rb2:query (nth 2 item) cover)))
    (setq insufficient (r20-rb082:subtract-covers (cadr item) hit))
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
                  (r20-rb082:same-axis theta (nth 4 p))
                  (>= (+ 1e-07 (apply (quote r20-rb082:rbtk:bar-area) (nth 3 p))) demand))))
            (r20-rb082:rb2:query (nth 2 item) prior)))
        (foreach
          poly
          insufficient
          (if
            (> (r20-rb082:area poly) 0.01)
            (progn
              (setq
                extra
                (max
                  0.0
                  (min
                    (r20-rb082:area poly)
                    (-
                      (r20-rb082:area poly)
                      (apply (quote +) (mapcar (quote r20-rb082:area) (r20-rb082:subtract-covers poly previous))))))
                new-area
                (+ new-area extra)
                old-area
                (+ old-area (- (r20-rb082:area poly) extra))
                misses
                (cons poly misses))))))))
  (list (reverse misses) old-area new-area))

(defun
  r20-rb082:neighbors
  (rect index)
  (r20-rb082:rb2:query (mapcar (quote +) (nth 2 rect) (quote (-0.01 -0.01 0.01 0.01))) index))

(defun
  r20-rb082:output-range
  (item layer settings / frame theta)
  (setq frame (r20-rb082:frame (cadr item) layer) theta (nth 4 item))
  (append
    frame
    (list
      (list
        -3
        (list
          "RB082"
          (quote (1000 . "STEP082-1"))
          (quote (1000 . "RECT-1"))
          (cons 1070 (car (nth 3 item)))
          (cons 1040 (cadr (nth 3 item)))
          (list 1013 (cos theta) (sin theta) 0.0)
          (cons 1000 (r20-rb082:rb2:g (quote text-layer) settings)))))))

(defun
  r20-rb082:output-rect
  (item layer range-layer color face style settings / sketch)
  (setq sketch (r20-rb082:sketch item layer range-layer color face style))
  (cons (r20-rb082:output-range item range-layer settings) (cdr sketch)))

(defun
  r20-rb082:outside-caps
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
              (r20-rb082:rbt:bounds-overlap (r20-rb082:rbtk:bounds piece) (car cap))
              (> (r20-rb082:area (r20-rb082:rbt:intersection piece (cadr cap))) 0.01))
            (r20-rb082:rbt:subtract piece (cadr cap))
            (list piece))
          parts)))
    (setq pieces (reverse parts)))
  pieces)

(defun r20-rb082:overlap (a b axis) (- (min (nth (+ axis 2) a) (nth (+ axis 2) b)) (max (nth axis a) (nth axis b))))

(defun r20-rb082:poly (data) (mapcar (quote cdr) (vl-remove-if-not (quote (lambda (pair) (= (car pair) 10))) data)))

(defun
  r20-rb082:polygon-index
  (polygons / id polygon entries)
  (setq id 0)
  (foreach polygon polygons (setq id (1+ id) entries (cons (list id polygon (r20-rb082:rbtk:bounds polygon)) entries)))
  (r20-rb082:rbtk:index entries))

(defun r20-rb082:rb2:g (k p) (cdr (assoc k p)))

(defun
  r20-rb082:rb2:query
  (box tree / out cell)
  (if
    (and tree (r20-rb082:rbt:bounds-overlap box (car tree)))
    (if
      (cadr tree)
      (progn
        (foreach cell (cadr tree) (if (r20-rb082:rbt:bounds-overlap box (nth 2 cell)) (setq out (cons cell out))))
        out)
      (append (r20-rb082:rb2:query box (nth 2 tree)) (r20-rb082:rb2:query box (nth 3 tree))))))

(defun
  r20-rb082:rb4a:label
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
        (r20-rb082:rb4a:textbox prefix h style)
        rightbox
        (r20-rb082:rb4a:textbox suffix h style)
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
        (r20-rb082:rbtk:world-point (list (+ lw gap (/ glyph 2.0)) (* h 0.47)) start ang))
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
                      (r20-rb082:rbtk:world-point
                        q
                        (r20-rb082:rbtk:world-point (list (+ lw gap (/ glyph 2.0)) 0.0) start ang)
                        ang)))
                  v))))))
      (setq point (polar start ang (- (+ lw (* 2.0 gap) glyph) (caar rightbox))))
      (append result (list (list "text" layer color point h suffix ang 0))))))

(defun
  r20-rb082:rb4a:style
  (base font big width / candidate n d)
  (setq candidate base n 0)
  (while
    (and
      (setq d (r20-rbwf:tblsearch "STYLE" candidate))
      (not
        (and
          (= (strcase (cdr (assoc 3 d))) (strcase font))
          (= (strcase (if (assoc 4 d) (cdr (assoc 4 d)) "")) (strcase big))
          (< (abs (- (cdr (assoc 41 d)) width)) 1e-08)
          (= (cdr (assoc 70 d)) 0)
          (= (cdr (assoc 71 d)) 0))))
    (setq n (1+ n) candidate (strcat base "-" (itoa n)))
    (r20-rb082:rbt:need (< n 100) "标注字体样式名称冲突过多，未生成。"))
  (if
    (null d)
    (r20-rb082:rbt:need
      (r20-rbwf:entmake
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
  r20-rb082:rb4a:textbox
  (s height style / box)
  (setq
    box
    (textbox
      (list
        (quote (0 . "TEXT"))
        (cons 1 s)
        (cons 7 style)
        (cons 40 height)
        (cons 41 (r20-rb082:rb4a:width style))
        (quote (50 . 0.0))
        (quote (72 . 0))
        (quote (73 . 0)))))
  (r20-rb082:rbt:need box "无法测量附加筋标注，未生成。")
  box)

(defun
  r20-rb082:rb4a:width
  (style / d)
  (setq d (r20-rbwf:tblsearch "STYLE" style))
  (if (assoc 41 d) (cdr (assoc 41 d)) 0.7))

(defun
  r20-rb082:rbt:bounds-overlap
  (a b)
  (and (< (car a) (nth 2 b)) (< (car b) (nth 2 a)) (< (cadr a) (nth 3 b)) (< (cadr b) (nth 3 a))))

(defun
  r20-rb082:rbt:clean-poly
  (ps / result p)
  (foreach p ps (if (or (null result) (> (distance p (car result)) 1e-05)) (setq result (cons p result))))
  (setq result (reverse result))
  (if
    (and (> (length result) 1) (< (distance (car result) (last result)) 1e-05))
    (setq result (reverse (cdr (reverse result)))))
  (if (and (>= (length result) 3) (> (abs (r20-rb082:rbtk:area result)) 0.0001)) result))

(defun
  r20-rb082:rbt:half
  (ps a b sign / out prev dp dc curr ratio hit)
  (if
    ps
    (progn
      (setq prev (last ps) dp (* sign (r20-rb082:rbtk:cross a b prev)))
      (foreach
        curr
        ps
        (setq dc (* sign (r20-rb082:rbtk:cross a b curr)))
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
      (r20-rb082:rbt:clean-poly (reverse out)))))

(defun
  r20-rb082:rbt:intersection
  (subject clip / tail remaining)
  (if (< (r20-rb082:rbtk:area clip) 0.0) (setq clip (reverse clip)))
  (setq remaining subject tail (append clip (list (car clip))))
  (while
    (and remaining (cdr tail))
    (setq remaining (r20-rb082:rbt:half remaining (car tail) (cadr tail) 1.0) tail (cdr tail)))
  remaining)

(defun r20-rb082:rbt:need (test message) (if (not test) (r20-rb082:rbtk:fail message)))

(defun
  r20-rb082:rbt:subtract
  (subject cutter / remaining out outside tail)
  (if (< (r20-rb082:rbtk:area cutter) 0.0) (setq cutter (reverse cutter)))
  (setq remaining subject tail (append cutter (list (car cutter))))
  (while
    (and remaining (cdr tail))
    (setq outside (r20-rb082:rbt:half remaining (car tail) (cadr tail) -1.0))
    (if outside (setq out (cons outside out)))
    (setq remaining (r20-rb082:rbt:half remaining (car tail) (cadr tail) 1.0) tail (cdr tail)))
  (reverse out))

(defun
  r20-rb082:rbtf:locked
  (layer / data)
  (setq data (r20-rbwf:tblsearch "LAYER" layer))
  (or (null data) (/= 0 (logand 4 (cdr (assoc 70 data))))))

(defun
  r20-rb082:rbtio:ensure-layer
  (name color)
  (if
    (r20-rbwf:tblsearch "LAYER" name)
    (not (r20-rb082:rbtf:locked name))
    (r20-rbwf:entmake
      (list
        (quote (0 . "LAYER"))
        (quote (100 . "AcDbSymbolTableRecord"))
        (quote (100 . "AcDbLayerTableRecord"))
        (cons 2 name)
        (quote (70 . 0))
        (cons 62 color)
        (quote (6 . "Continuous"))))))

(defun r20-rb082:rbtk:angle-key (angle) (r20-rb082:rbtk:round-even (/ (r20-rb082:rbtk:axis-angle angle) 1e-06)))

(defun
  r20-rb082:rbtk:area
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
  r20-rb082:rbtk:axis-angle
  (angle)
  (setq angle (rem angle pi))
  (if (< angle 0.0) (setq angle (+ angle pi)))
  (if (< (min angle (- pi angle)) 1e-10) 0.0 angle))

(defun r20-rb082:rbtk:bar-area (diameter spacing) (/ (* (/ (* pi (* diameter diameter)) 4.0) 1000.0) spacing))

(defun
  r20-rb082:rbtk:bounds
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
  r20-rb082:rbtk:box-union
  (a b)
  (if a (list (min (car a) (car b)) (min (cadr a) (cadr b)) (max (nth 2 a) (nth 2 b)) (max (nth 3 a) (nth 3 b))) b))

(defun
  r20-rb082:rbtk:cross
  (a b c)
  (- (* (- (car b) (car a)) (- (cadr c) (cadr b))) (* (- (cadr b) (cadr a)) (- (car c) (car b)))))

(defun r20-rb082:rbtk:drop (n items) (repeat n (setq items (cdr items))) items)

(defun r20-rb082:rbtk:fail (message) (setq *r20-rbwf-last-error* message) (setq *r20-rb082-rbtk-last-error* message) (exit))

(defun
  r20-rb082:rbtk:get
  (key tree / found result entry)
  (while
    (and tree (not found))
    (setq entry (car tree))
    (cond
      ((equal key (car entry)) (setq result (cdr entry) found t))
      ((r20-rb082:rbtk:less key (car entry)) (setq tree (cadr tree)))
      (t (setq tree (caddr tree)))))
  result)

(defun
  r20-rb082:rbtk:index
  (cells / box cell axis ordered half left right)
  (foreach cell cells (setq box (r20-rb082:rbtk:box-union box (nth 2 cell))))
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
        (r20-rb082:rbtk:index (r20-rb082:rbtk:take half ordered))
        right
        (r20-rb082:rbtk:index (r20-rb082:rbtk:drop half ordered)))
      (list box nil left right))))

(defun
  r20-rb082:rbtk:less
  (a b)
  (cond
    ((equal a b) nil)
    ((and (listp a) (listp b))
      (while (and a b (equal (car a) (car b))) (setq a (cdr a) b (cdr b)))
      (cond ((null a) (not (null b))) ((null b) nil) (t (r20-rb082:rbtk:less (car a) (car b)))))
    (t (< a b))))

(defun
  r20-rb082:rbtk:local-points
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
  r20-rb082:rbtk:map
  (entries / *r20-rb082-rbtk-map-tail*)
  (setq *r20-rb082-rbtk-map-tail* (vl-sort entries (quote (lambda (a b) (r20-rb082:rbtk:less (car a) (car b))))))
  (r20-rb082:rbtk:map-count (length *r20-rb082-rbtk-map-tail*)))

(defun
  r20-rb082:rbtk:map-count
  (n / left entry right half)
  (if
    (> n 0)
    (progn
      (setq
        half
        (fix (/ n 2))
        left
        (r20-rb082:rbtk:map-count half)
        entry
        (car *r20-rb082-rbtk-map-tail*)
        *r20-rb082-rbtk-map-tail*
        (cdr *r20-rb082-rbtk-map-tail*)
        right
        (r20-rb082:rbtk:map-count (- n half 1)))
      (list entry left right))))

(defun
  r20-rb082:rbtk:readable
  (angle)
  (setq angle (rem angle (* 2.0 pi)))
  (if (< angle 0) (setq angle (+ angle (* 2.0 pi))))
  (if (and (> angle (/ pi 2.0)) (<= angle (* pi 1.5))) (rem (+ angle pi) (* 2.0 pi)) angle))

(defun
  r20-rb082:rbtk:relations
  (pairs / ordered key vals entries pair)
  (setq ordered (r20-rb082:rbtk:sorted pairs))
  (while
    ordered
    (setq key (caar ordered) vals nil)
    (while (and ordered (equal key (caar ordered))) (setq vals (cons (cadar ordered) vals) ordered (cdr ordered)))
    (setq entries (cons (cons key (reverse vals)) entries)))
  (r20-rb082:rbtk:map entries))

(defun
  r20-rb082:rbtk:round-even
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

(defun r20-rb082:rbtk:sorted (items) (vl-sort items (quote r20-rb082:rbtk:less)))

(defun
  r20-rb082:rbtk:take
  (n items / out)
  (repeat n (setq out (cons (car items) out) items (cdr items)))
  (reverse out))

(defun
  r20-rb082:rbtk:world-point
  (p origin angle)
  (list
    (+ (car origin) (* (cos angle) (car p)) (- (* (sin angle) (cadr p))))
    (+ (cadr origin) (* (sin angle) (car p)) (* (cos angle) (cadr p)))))

(defun
  r20-rb082:rbtk:xy
  (data / normal)
  (setq normal (cdr (assoc 210 data)))
  (or (null normal) (equal normal (quote (0.0 0.0 1.0)) 1e-09)))

(defun
  r20-rb082:rbz:within
  (point box)
  (and box (<= (car box) (car point) (nth 2 box)) (<= (cadr box) (cadr point) (nth 3 box))))

(defun
  r20-rb082:read-grid
  (window settings / ss i data values poly bounds rows key previous entry unique)
  (setq
    ss
    (r20-rbwf:ssget
      "_X"
      (quote ((0 . "LWPOLYLINE") (8 . "RBCELL-DEMAND,RBCELL-CHECK") (410 . "Model") (-3 ("RBCELL")))))
    i
    0)
  (repeat
    (if ss (sslength ss) 0)
    (setq data (r20-rbwf:entget (ssname ss i) (quote ("RBCELL"))) i (1+ i))
    (if
      (and
        (setq values (r20-rb082:record data))
        (equal (nth 2 values) (r20-rb082:rb2:g (quote spacing) settings) 1e-08)
        (equal (strcase (nth 4 values)) (strcase (r20-rb082:rb2:g (quote text-layer) settings)))
        (r20-rb082:rbtk:xy data)
        (or (null (assoc 38 data)) (equal (cdr (assoc 38 data)) 0.0 1e-07))
        (= 1 (logand 1 (cdr (assoc 70 data))))
        (not (vl-some (quote (lambda (p) (and (= (car p) 42) (/= (cdr p) 0.0)))) data))
        (setq poly (mapcar (quote cdr) (vl-remove-if-not (quote (lambda (p) (= (car p) 10))) data)))
        (>= (length poly) 3)
        (vl-every (quote (lambda (p) (r20-rb082:inside-window (list nil nil p) window))) poly))
      (setq
        bounds
        (r20-rb082:rbtk:bounds poly)
        key
        (list
          (r20-rb082:rbtk:sorted poly)
          (r20-rb082:rbtk:angle-key (nth 3 values))
          (nth 1 values)
          (vl-symbol-name (car values)))
        rows
        (cons (list key poly bounds (nth 1 values) (nth 3 values) (car values)) rows))))
  (foreach
    entry
    (vl-sort rows (quote (lambda (a b) (r20-rb082:rbtk:less (car a) (car b)))))
    (if (not (equal (car entry) previous)) (setq previous (car entry) unique (cons entry unique))))
  (reverse unique))

(defun
  r20-rb082:read-layout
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
    (r20-rb082:world-window window)
    suffix
    (substr stage 3)
    pattern
    (strcat stage "-?-?-")
    ss
    (r20-rbwf:ssget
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
      (r20-rbwf:entget (ssname ss i) (list stage))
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
        (setq polygon (r20-rb082:poly data))
        (r20-rb082:touches-area polygon view))
      (progn
        (r20-rb082:rbt:need
          (vl-every (quote (lambda (p) (r20-rb082:inside-window (list nil nil p) window))) polygon)
          (strcat "选框切到" suffix "矩形，请完整框住要整理的范围。"))
        (r20-rb082:rbt:need
          (setq source (r20-rb082:source-rect data polygon stage))
          (strcat "框内有旧版" suffix "范围框，请用新版" suffix "重新生成一次。"))
        (setq
          tag
          (substr layer 1 (- (strlen layer) 6))
          settings
          (list (cons (quote text-layer) (cadr source)) (cons (quote spacing) (cadr (nth 3 (car source))))))
        (r20-rb082:rbt:need
          (or (null prefix) (and (= prefix tag) (equal settings frame)))
          (strcat "框内有多组" suffix "结果，请按同一筋向、板面和参数分别框选。"))
        (setq prefix tag frame settings base (cons (car source) base)))))
  (r20-rb082:rbt:need base (strcat "框内没有识别到" suffix "范围框，请框选新版" suffix "结果。"))
  (setq i 0)
  (repeat
    (sslength ss)
    (setq
      data
      (r20-rbwf:entget (ssname ss i) (list stage))
      i
      (1+ i)
      layer
      (cdr (assoc 8 data))
      type
      (cdr (assoc 0 data)))
    (if
      (wcmatch layer (strcat prefix "-CHECK," prefix "-GAP," prefix "-LIMIT," prefix "-PROTECT"))
      (cond
        ((and (= type "LWPOLYLINE") (setq polygon (r20-rb082:poly data)) (r20-rb082:touches-area polygon view))
          (setq barriers (cons polygon barriers))
          (if
            (= layer (strcat prefix "-PROTECT"))
            (setq protections (cons polygon protections))
            (setq notes (cons data notes))))
        ((and
            (member type (quote ("TEXT" "CIRCLE")))
            (r20-rb082:inside-window (list nil nil (list (cadr (assoc 10 data)) (caddr (assoc 10 data)))) window))
          (if (= type "CIRCLE") (setq uncertain t))
          (setq notes (cons data notes))))))
  (list base prefix frame notes barriers uncertain protections))

(defun
  r20-rb082:record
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
          (r20-rb082:rbtk:axis-angle (atan (cadr axis) (car axis)))
          layer)))))

(defun
  r20-rb082:rectangle
  (id box spec theta origin / poly)
  (setq poly (r20-rb082:world (r20-rb082:corners box) (list origin theta)))
  (list id poly (r20-rb082:rbtk:bounds poly) spec theta box origin))

(defun r20-rb082:same-axis (a b) (equal (r20-rb082:rbtk:angle-key a) (r20-rb082:rbtk:angle-key b)))

(defun r20-rb082:same-frame (a b) (equal (nth 4 a) (nth 4 b) 1e-09))

(defun
  r20-rb082:sketch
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
    (r20-rb082:rbtk:world-point (list x y) origin theta)
    a
    (r20-rb082:rbtk:world-point (list l y) origin theta)
    z
    (r20-rb082:rbtk:world-point (list r y) origin theta)
    depth
    (min 200.0 (* 0.2 across) (* 0.2 net-length))
    width
    (min 50.0 (* 0.14 (min net-length across)))
    readable
    (r20-rb082:rbtk:readable theta)
    side
    (+ readable (/ pi 2.0))
    c
    (r20-rb082:rbtk:world-point (list x b) origin theta)
    d
    (r20-rb082:rbtk:world-point (list x top) origin theta)
    label
    (strcat "附加" face ": %%132" (itoa (car (nth 3 rect))) "@" (rtos (cadr (nth 3 rect)) 2 2))
    length-label
    (rtos net-length 2 0)
    label-box
    (r20-rb082:rb4a:textbox (if (= *r20-rb082-symbol-mode* "TSSD") label (vl-string-subst "OO" "%%132" label)) 1.0 style)
    size
    (min 150.0 (/ (* 0.65 net-length) (- (caadr label-box) (caar label-box))) (* 0.2 across))
    layer-data
    (list
      (r20-rb082:frame (cadr rect) range-layer)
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
        (r20-rb082:rb4a:textbox length-label (* 0.85 size) style)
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
          (r20-rb082:line layer 2 c d)
          (r20-rb082:arrow layer 2 c (- theta (/ pi 2.0)) depth)
          (r20-rb082:arrow layer 2 d (+ theta (/ pi 2.0)) depth)
          (r20-rb082:line layer 3 dim-a dim-left)
          (r20-rb082:line layer 3 dim-right dim-b)
          (r20-rb082:line layer 3 a (polar dim-a (+ side pi) (* 0.3 size)))
          (r20-rb082:line layer 3 z (polar dim-b (+ side pi) (* 0.3 size)))
          (r20-rb082:arrow layer 3 dim-a (+ theta pi) dim-depth)
          (r20-rb082:arrow layer 3 dim-b theta dim-depth)
          (list
            (quote (0 . "CIRCLE"))
            (quote (100 . "AcDbEntity"))
            (cons 8 layer)
            (quote (62 . 2))
            (quote (100 . "AcDbCircle"))
            (cons 10 (append center (quote (0.0))))
            (cons 40 (min (* 0.62 size) (* 0.1 across))))
          (r20-rb082:text layer 7 dim-mid (* 0.85 size) length-label 0.0 style t))
        (r20-rb082:bar-label layer color label-point size label readable style)))
    layer-data))

(defun
  r20-rb082:source-rect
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
        (r20-rb082:rbtk:axis-angle (atan (cadr axis) (car axis)))
        bounds
        (r20-rb082:local-box polygon (car polygon) theta))
      (if
        (equal (r20-rb082:area polygon) (r20-rb082:box-area bounds) (max 0.01 (* 1e-08 (r20-rb082:area polygon))))
        (list
          (r20-rb082:rectangle 0 bounds (list (cdr (nth 2 info)) (cdr (nth 3 info))) theta (car polygon))
          (cdr (nth 5 info)))))))

(defun r20-rb082:span (box axis) (- (nth (+ axis 2) box) (nth axis box)))

(defun
  r20-rb082:subtract-covers
  (poly hits / pairs)
  (setq pairs (mapcar (quote (lambda (p) (list (nth 2 p) (cadr p)))) hits))
  (r20-rb082:outside-caps (list poly) pairs))

(defun
  r20-rb082:text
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
      (cons 41 (r20-rb082:rb4a:width style))
      (cons 50 theta)))
  (if centered (append data (list (quote (72 . 1)) (cons 11 (append point (quote (0.0)))))) data))

(defun r20-rb082:touches-area (a b) (> (r20-rb082:area (r20-rb082:rbt:intersection a b)) 0.01))

(defun
  r20-rb082:world
  (poly family)
  (mapcar (quote (lambda (point) (r20-rb082:rbtk:world-point point (car family) (cadr family)))) poly))

(defun
  r20-rb082:world-window
  (window)
  (mapcar
    (quote (lambda (p / world) (setq world (trans (append p (quote (0.0))) 1 0)) (list (car world) (cadr world))))
    (r20-rb082:corners window)))

(defun
  r20-rb082:components
  (layout / index unseen groups seed queue group item peer)
  (setq index (r20-rb082:rbtk:index layout) unseen layout)
  (while
    unseen
    (setq seed (car unseen) queue (list seed) group queue)
    (while
      queue
      (setq item (car queue) queue (cdr queue))
      (foreach
        peer
        (r20-rb082:neighbors item index)
        (if
          (and
            (not (member peer group))
            (r20-rb082:same-frame seed peer)
            (or (r20-rb082:edge-touch (cadr item) (cadr peer)) (r20-rb082:touches-area (cadr item) (cadr peer))))
          (setq group (cons peer group) queue (cons peer queue)))))
    (setq unseen (vl-remove-if (quote (lambda (rect) (member rect group))) unseen) groups (cons group groups)))
  (reverse groups))

(defun
  r20-rb082:normalize
  (group / seed theta origin)
  (setq seed (car group) theta (nth 4 seed) origin (nth 6 seed))
  (mapcar
    (quote
      (lambda
        (rect)
        (r20-rb082:rectangle (car rect) (r20-rb082:local-box (cadr rect) origin theta) (nth 3 rect) theta origin)))
    group))

(defun r20-rb082:area-overlap (a b) (and (> (r20-rb082:overlap a b 0) 1e-06) (> (r20-rb082:overlap a b 1) 1e-06)))

(defun
  r20-rb082:has-overlap
  (layout / tail rect other found)
  (setq tail layout)
  (while
    (and tail (null found))
    (setq rect (car tail) tail (cdr tail))
    (foreach other tail (if (r20-rb082:touches-area (cadr rect) (cadr other)) (setq found t))))
  found)

(defun
  r20-rb082:spec-for
  (box group demand-index / seed trial need cap selected rect row)
  (setq seed (car group) trial (r20-rb082:rectangle 0 box (nth 3 seed) (nth 4 seed) (nth 6 seed)) need 0.0)
  (foreach rect group (if (r20-rb082:area-overlap box (nth 5 rect)) (setq need (max need (r20-rb082:capacity rect)))))
  (foreach
    row
    (r20-rb082:rb2:query (nth 2 trial) demand-index)
    (if
      (and (r20-rb082:same-axis (nth 4 seed) (nth 4 row)) (r20-rb082:touches-area (cadr trial) (cadr row)))
      (setq need (max need (* 100.0 (nth 3 row))))))
  (foreach
    rect
    group
    (setq cap (r20-rb082:capacity rect))
    (if (and (>= (+ cap 1e-07) need) (or (null selected) (< cap (r20-rb082:capacity selected)))) (setq selected rect)))
  (if selected (nth 3 selected)))

(defun
  r20-rb082:legal
  (rect group index window barriers demand-index / ids cap)
  (setq ids (mapcar (quote car) group) cap (r20-rb082:capacity rect))
  (and
    (r20-rb082:clear-extension (nth 5 rect) (list (nth 6 rect) (nth 4 rect)) window barriers)
    (not
      (vl-some
        (quote (lambda (hit) (r20-rb082:touches-area (cadr hit) (cadr rect))))
        (r20-rb082:rb2:query (nth 2 rect) barriers)))
    (not
      (vl-some
        (quote (lambda (other) (and (not (member (car other) ids)) (r20-rb082:touches-area (cadr rect) (cadr other)))))
        (r20-rb082:rb2:query (nth 2 rect) index)))
    (not
      (vl-some
        (quote
          (lambda
            (row)
            (and
              (r20-rb082:touches-area (cadr rect) (cadr row))
              (or (not (r20-rb082:same-axis (nth 4 rect) (nth 4 row))) (< (+ cap 1e-07) (* 100.0 (nth 3 row)))))))
        (r20-rb082:rb2:query (nth 2 rect) demand-index)))))

(defun
  r20-rb082:make-checked
  (box group index window barriers demand-index / seed spec rect)
  (setq seed (car group) spec (r20-rb082:spec-for box group demand-index))
  (if
    spec
    (progn
      (setq rect (r20-rb082:rectangle 0 box spec (nth 4 seed) (nth 6 seed)))
      (if (r20-rb082:legal rect group index window barriers demand-index) rect))))

(defun
  r20-rb082:row-runs
  (active gap / sorted runs run edge rect)
  (setq
    sorted
    (vl-sort
      active
      (quote
        (lambda
          (a b)
          (if
            (equal (car (nth 5 a)) (car (nth 5 b)) 1e-08)
            (< (car a) (car b))
            (< (car (nth 5 a)) (car (nth 5 b))))))))
  (foreach
    rect
    sorted
    (if (and run (> (car (nth 5 rect)) (+ edge gap 1e-06))) (setq runs (cons (reverse run) runs) run nil edge nil))
    (setq run (cons rect run) edge (if edge (max edge (nth 2 (nth 5 rect))) (nth 2 (nth 5 rect)))))
  (if run (setq runs (cons (reverse run) runs)))
  (reverse runs))

(defun
  r20-rb082:thin-endpoints
  (box peer limit / main small)
  (setq main (if (>= (r20-rb082:span box 1) (r20-rb082:span peer 1)) box peer) small (if (equal main box) peer box))
  (and
    (<= (max 0.0 (- (car main) (car small))) (+ limit 1e-06))
    (<= (max 0.0 (- (nth 2 small) (nth 2 main))) (+ limit 1e-06))))

(defun
  r20-rb082:fold
  (layout width-limit group index window barriers demand-index / changed a b box peer proposal trial)
  (setq changed t)
  (while
    changed
    (setq changed nil)
    (foreach
      a
      layout
      (if
        (null changed)
        (foreach
          b
          layout
          (setq box (nth 5 a) peer (nth 5 b))
          (if
            (and
              (null changed)
              (not (equal a b))
              (or (equal (nth 3 box) (cadr peer) 1e-06) (equal (nth 3 peer) (cadr box) 1e-06))
              (> (r20-rb082:overlap box peer 0) 1e-06)
              (or
                (and
                  (equal (car box) (car peer) 1e-06)
                  (equal (nth 2 box) (nth 2 peer) 1e-06)
                  (equal (nth 3 a) (nth 3 b)))
                (and
                  (<= (min (r20-rb082:span box 1) (r20-rb082:span peer 1)) (+ width-limit 1e-06))
                  (r20-rb082:thin-endpoints box peer width-limit)))
              (setq
                trial
                (r20-rb082:make-checked (r20-rb082:rbtk:box-union box peer) group index window barriers demand-index))
              (not
                (vl-some
                  (quote
                    (lambda
                      (other)
                      (and (not (member other (list a b))) (r20-rb082:touches-area (cadr trial) (cadr other)))))
                  layout)))
            (setq changed (list a b) proposal trial)))))
    (if changed (setq layout (cons proposal (vl-remove-if (quote (lambda (rect) (member rect changed))) layout)))))
  layout)

(defun
  r20-rb082:shoulder
  (bands group index window barriers demand-index / box area rect trial)
  (setq area 0.0)
  (foreach
    rect
    bands
    (setq box (r20-rb082:rbtk:box-union box (nth 5 rect)) area (+ area (r20-rb082:box-area (nth 5 rect)))))
  (if
    (and
      (cdr bands)
      (>= area (* 0.7 (r20-rb082:box-area box)))
      (setq trial (r20-rb082:make-checked box group index window barriers demand-index))
      (equal (nth 3 trial) (nth 3 (car bands))))
    (list trial)
    bands))

(defun
  r20-rb082:finish-run
  (bands group index window barriers demand-index limit / anchor span widest rect tie lower upper)
  (setq widest -1.0)
  (foreach
    rect
    bands
    (setq span (r20-rb082:span (nth 5 rect) 0))
    (cond
      ((> span (+ widest 1e-06)) (setq anchor rect widest span tie nil))
      ((equal span widest 1e-06) (setq tie t))))
  (if
    (and (cddr bands) (not tie))
    (progn
      (foreach
        rect
        bands
        (if
          (< (cadr (nth 5 rect)) (cadr (nth 5 anchor)))
          (setq lower (cons rect lower))
          (if (not (eq rect anchor)) (setq upper (cons rect upper)))))
      (setq lower (reverse lower) upper (reverse upper))
      (append
        (if
          (and
            (cdr lower)
            (vl-every (quote (lambda (r) (> (- widest (r20-rb082:span (nth 5 r) 0)) (+ limit 1e-06)))) lower))
          (r20-rb082:shoulder lower group index window barriers demand-index)
          lower)
        (list anchor)
        (if
          (and
            (cdr upper)
            (vl-every (quote (lambda (r) (> (- widest (r20-rb082:span (nth 5 r) 0)) (+ limit 1e-06)))) upper))
          (r20-rb082:shoulder upper group index window barriers demand-index)
          upper)))
    bands))

(defun
  r20-rb082:finish-bands
  (layout group index window barriers demand-index limit / ordered run left right current previous box out)
  (setq
    ordered
    (vl-sort
      layout
      (quote (lambda (a b) (r20-rb082:rbtk:less (cons (cadr (nth 5 a)) (nth 5 a)) (cons (cadr (nth 5 b)) (nth 5 b)))))))
  (foreach
    current
    ordered
    (setq box (nth 5 current))
    (if
      (and
        run
        (or
          (not (equal (nth 3 previous) (nth 3 current)))
          (not (equal (nth 3 (nth 5 previous)) (cadr box) 1e-06))
          (<= (- (min right (nth 2 box)) (max left (car box))) 1e-06)))
      (setq
        out
        (append (r20-rb082:finish-run (reverse run) group index window barriers demand-index limit) out)
        run
        nil))
    (setq
      left
      (if run (max left (car box)) (car box))
      right
      (if run (min right (nth 2 box)) (nth 2 box))
      run
      (cons current run)
      previous
      current))
  (if run (setq out (append (r20-rb082:finish-run (reverse run) group index window barriers demand-index limit) out)))
  out)

(defun
  r20-rb082:rows
  (group
    index
    window
    barriers
    demand-index
    blank-limit
    /
    edges
    rect
    ys
    low
    high
    mid
    active
    envelope
    run
    box
    expanded
    trial
    output
    failed
    runs)
  (foreach
    rect
    group
    (setq
      box
      (nth 5 rect)
      envelope
      (r20-rb082:rbtk:box-union envelope box)
      edges
      (cons (cadr box) (cons (nth 3 box) edges))))
  (setq ys (r20-rb082:unique-sorted edges))
  (while
    (and (cdr ys) (null failed))
    (setq low (car ys) high (cadr ys) ys (cdr ys) mid (/ (+ low high) 2.0) active nil)
    (foreach rect group (if (< (cadr (nth 5 rect)) mid (nth 3 (nth 5 rect))) (setq active (cons rect active))))
    (foreach
      run
      (r20-rb082:row-runs active blank-limit)
      (setq box nil)
      (foreach rect run (setq box (r20-rb082:rbtk:box-union box (nth 5 rect))))
      (setq
        box
        (list (car box) low (nth 2 box) high)
        expanded
        (list
          (if (<= (- (car box) (car envelope)) (+ blank-limit 1e-06)) (car envelope) (car box))
          low
          (if (<= (- (nth 2 envelope) (nth 2 box)) (+ blank-limit 1e-06)) (nth 2 envelope) (nth 2 box))
          high)
        trial
        (r20-rb082:make-checked expanded group index window barriers demand-index))
      (if (null trial) (setq trial (r20-rb082:make-checked box group index window barriers demand-index)))
      (if trial (setq output (cons trial output)) (setq failed t))))
  (if
    (null failed)
    (r20-rb082:finish-bands
      (r20-rb082:fold (reverse output) blank-limit group index window barriers demand-index)
      group
      index
      window
      barriers
      demand-index
      blank-limit)))

(defun
  r20-rb082:unique-sorted
  (values / sorted out value)
  (setq sorted (vl-sort values (quote <)))
  (foreach value sorted (if (or (null out) (not (equal value (car out) 1e-06))) (setq out (cons value out))))
  (reverse out))

(defun
  r20-rb082:rect-difference
  (box cutters / ys cutter lo hi mid spans slices span)
  (setq
    cutters
    (vl-remove-if-not (quote (lambda (b) (r20-rb082:area-overlap box b))) cutters)
    ys
    (list (cadr box) (nth 3 box)))
  (foreach
    cutter
    cutters
    (setq ys (cons (max (cadr box) (cadr cutter)) (cons (min (nth 3 box) (nth 3 cutter)) ys))))
  (setq ys (r20-rb082:unique-sorted ys))
  (while
    (cdr ys)
    (setq lo (car ys) hi (cadr ys) mid (/ (+ lo hi) 2.0) ys (cdr ys) spans nil)
    (if
      (> (- hi lo) 1e-06)
      (progn
        (foreach
          cutter
          cutters
          (if (< (cadr cutter) mid (nth 3 cutter)) (setq spans (cons (list (car cutter) (nth 2 cutter)) spans))))
        (foreach
          span
          (r20-rb082:cut-intervals (car box) (nth 2 box) spans)
          (setq slices (cons (list (car span) lo (cadr span) hi) slices))))))
  (r20-rb082:fold-strips slices))

(defun
  r20-rb082:seams
  (layout / tail rect other a b count)
  (setq count 0 tail layout)
  (while
    tail
    (setq rect (car tail) tail (cdr tail) a (nth 5 rect))
    (foreach
      other
      tail
      (setq b (nth 5 other))
      (if
        (and (> (r20-rb082:overlap a b 1) 1e-06) (or (equal (nth 2 a) (car b) 1e-06) (equal (nth 2 b) (car a) 1e-06)))
        (setq count (1+ count)))))
  count)

(defun
  r20-rb082:additions
  (layout group / boxes rect box piece out seed)
  (setq seed (car group) boxes (mapcar (quote (lambda (r) (nth 5 r))) group))
  (foreach
    rect
    layout
    (foreach
      piece
      (r20-rb082:rect-difference (nth 5 rect) boxes)
      (if
        (> (r20-rb082:box-area piece) 0.01)
        (setq out (cons (r20-rb082:world (r20-rb082:corners piece) (list (nth 6 seed) (nth 4 seed))) out)))))
  out)

(defun
  r20-rb082:plan
  (base
    demand
    window
    barriers
    blank-limit
    mode
    /
    indexed
    index
    demand-index
    groups
    group
    normalized
    bounds
    rect
    proposal
    result
    accepted
    retained
    additions
    fallback
    check)
  (setq
    indexed
    (r20-rb082:index-layout base)
    index
    (r20-rb082:rbtk:index indexed)
    demand-index
    (r20-rb082:rbtk:index (r20-rb082:index-layout demand))
    groups
    (r20-rb082:components indexed)
    accepted
    0
    retained
    0)
  (foreach
    group
    groups
    (setq normalized (r20-rb082:normalize group) proposal nil bounds nil)
    (if
      (not (r20-rb082:has-overlap group))
      (if
        (= mode "Z")
        (progn
          (foreach rect normalized (setq bounds (r20-rb082:rbtk:box-union bounds (nth 5 rect))))
          (if
            (setq rect (r20-rb082:make-checked bounds normalized index window barriers demand-index))
            (setq proposal (list rect))))
        (setq proposal (r20-rb082:rows normalized index window barriers demand-index blank-limit))))
    (if
      (and
        proposal
        (not (r20-rb082:has-overlap proposal))
        (or (< (length proposal) (length group)) (< (r20-rb082:seams proposal) (r20-rb082:seams normalized)))
        (r20-rbwf:covers-base group proposal)
        (<= (nth 2 (r20-rb082:missing demand proposal group)) 0.01))
      (setq
        result
        (append proposal result)
        accepted
        (1+ accepted)
        additions
        (append (r20-rb082:additions proposal normalized) additions))
      (setq result (append group result) retained (1+ retained))))
  (setq result (r20-rb082:index-layout result) check (r20-rb082:missing demand result indexed))
  (if
    (or (r20-rb082:has-overlap result) (not (r20-rbwf:covers-base indexed result)) (> (nth 2 check) 0.01))
    (list base 0 (length groups) nil t (r20-rb082:missing demand base base))
    (list result accepted retained additions nil check)))

(defun
  r20-rb082:geometry
  (layout
    stored
    prefix
    additions
    gaps
    /
    range-layer
    color
    face
    settings
    style
    rect
    note
    geometry
    data
    layer
    protect)
  (setq
    range-layer
    (strcat prefix "-RANGE")
    settings
    (nth 2 stored)
    color
    (if (= (r20-rbwf:get (quote axis) *r20-rbwf-group*) "X") 1 3)
    face
    (r20-rbwf:get (quote face) *r20-rbwf-group*))
  (r20-rb082:rbt:need
    (and (r20-rb082:rbtio:ensure-layer prefix color) (r20-rb082:rbtio:ensure-layer range-layer 4))
    "无法建立08.2图层。")
  (setq style (r20-rb082:font nil))
  (foreach
    rect
    layout
    (setq geometry (append (r20-rb082:output-rect rect prefix range-layer color face style settings) geometry)))
  (foreach
    note
    (nth 3 stored)
    (setq
      layer
      (strcat prefix (substr (cdr (assoc 8 note)) (1+ (strlen (cadr stored)))))
      data
      (vl-remove-if (quote (lambda (pair) (member (car pair) (quote (-1 5 330 -3 67 410))))) note))
    (r20-rb082:rbt:need (r20-rb082:rbtio:ensure-layer layer (if (wcmatch layer "*-LIMIT") 6 30)) "无法建立待核图层。")
    (setq geometry (cons (subst (cons 8 layer) (assoc 8 data) data) geometry)))
  (foreach
    protect
    (nth 6 stored)
    (setq layer (strcat prefix "-PROTECT"))
    (r20-rb082:rbt:need (r20-rb082:rbtio:ensure-layer layer 30) "无法建立保护图层。")
    (setq geometry (cons (append (r20-rb082:frame protect layer) (quote ((60 . 1)))) geometry)))
  (foreach
    protect
    additions
    (setq layer (strcat prefix "-EXTENSION"))
    (r20-rb082:rbt:need (r20-rb082:rbtio:ensure-layer layer 6) "无法建立补入范围图层。")
    (setq geometry (cons (r20-rb082:frame protect layer) geometry)))
  (foreach
    protect
    gaps
    (setq layer (strcat prefix "-GAP"))
    (r20-rb082:rbt:need (r20-rb082:rbtio:ensure-layer layer 30) "无法建立覆盖缺口图层。")
    (setq geometry (cons (r20-rb082:frame protect layer) geometry)))
  geometry)

(defun
  r20-rbwf082:entry
  (/
    *error*
    *r20-rb082-rbtk-last-error*
    *r20-rb082-symbol-mode*
    a
    b
    window
    stored
    base
    settings
    grid
    demand
    all-needs
    prefix
    old
    mode
    blank-limit
    result)
  (defun
    *error*
    (message) (setq *r20-rbwf-last-error* message)
    (princ (strcat "\n08.2停止：" (if *r20-rb082-rbtk-last-error* *r20-rb082-rbtk-last-error* message)))
    (princ))
  (r20-rb082:rbt:need (setq a (r20-rbwf:getpoint "\n完整框选08.1或08结果及对应01网格，第一个角点：")) "已取消。")
  (r20-rb082:rbt:need (setq b (r20-rbwf:getcorner a "\n对角点：")) "已取消。")
  (setq
    window
    (r20-rb082:rbtk:bounds (list a b))
    stored
    (r20-rbwf:band-source window (quote r20-rb082:read-layout))
    base
    (car stored)
    settings
    (nth 2 stored)
    prefix
    (strcat "RB082-" (r20-rbwf:get (quote axis) *r20-rbwf-group*) "-" (r20-rbwf:get (quote face) *r20-rbwf-group*)))
  (foreach
    old
    (r20-rb082:made)
    (if
      (and
        (= (cdr (assoc 8 (r20-rbwf:entget old nil))) (strcat prefix "-RANGE"))
        (r20-rb082:touches-area (r20-rb082:poly (r20-rbwf:entget old nil)) (r20-rb082:world-window window)))
      (r20-rb082:rbt:need nil "框内已有08.2结果。请先用RBBANDCLEAR清除，或用RBVIEW对照。")))
  (setq grid (r20-rb082:read-grid window settings))
  (r20-rb082:rbt:need grid "框内没有对应01逐格数据，不能复核。请保留01图层，关闭显示也能读取。")
  (setq
    demand
    (vl-remove-if-not (quote (lambda (row) (eq (nth 5 row) (quote demand)))) grid)
    all-needs
    grid
    mode
    (r20-rbwf:get (quote band-mode) *r20-rbwf-group*))
  (if
    (null mode)
    (progn
      (initget "F Z")
      (setq mode (r20-rbwf:getkword "\n贯通方式 [F范围分带/Z相接组整块]<F>："))
      (if (null mode) (setq mode "F"))
      (r20-rbwf:set (quote band-mode) mode)))
  (setq blank-limit (r20-rbwf:get (quote range-limit) *r20-rbwf-group*))
  (if (null blank-limit) (setq blank-limit (* 2.0 (cdr (assoc (quote spacing) settings)))))
  (princ
    (strcat
      "\n08.2按钢筋长度方向贯通，范围方向"
      (if (= mode "Z") "相接组整块" "分带")
      "。分带补空与窄带整理沿用范围阈值 "
      (rtos blank-limit 2 3)
      " mm。"))
  (setq
    result
    (if
      (or (nth 5 stored) (null demand))
      (list base 0 0 nil t (r20-rb082:missing demand base base))
      (r20-rb082:plan base all-needs window (r20-rb082:polygon-index (nth 4 stored)) blank-limit mode)))
  (if (nth 4 result) (princ "\n未落格、无可核需求或整体验证不通过，保留输入结果，不取消原块。"))
  (r20-rb082:draw (r20-rb082:geometry (car result) stored prefix (nth 3 result) (car (nth 5 result))))
  (princ
    (strcat
      "\n08.2 "
      (itoa (length base))
      " -> "
      (itoa (length (car result)))
      " 块，采用 "
      (itoa (cadr result))
      " 组，保持原布置 "
      (itoa (caddr result))
      " 组。补入角区 "
      (itoa (length (nth 3 result)))
      " 片，覆盖待核 "
      (itoa (length (car (nth 5 result))))
      " 片。"))
  (princ "\nRBVIEW输入08.2查看。紫色EXTENSION为补入范围，请对照实际板边；09需加载本次新版。")
  (princ))

(defun
  r20-rb09-rb07:area
  (poly / origin)
  (if
    poly
    (progn
      (setq origin (car poly))
      (abs (r20-rb09-rb07:rbtk:area (mapcar (quote (lambda (pt) (mapcar (quote -) pt origin))) poly))))
    0.0))

(defun
  r20-rb09-rb07:arrow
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
  r20-rb09-rb07:bar-label
  (layer color anchor height label theta style / record out item)
  (setq record (list "text" layer color anchor height label theta 0))
  (if
    (= *r20-rb09-rb07-symbol-mode* "TSSD")
    (list (r20-rb09-rb07:text layer color anchor height label theta style t))
    (progn
      (foreach
        item
        (r20-rb09-rb07:rb4a:label record style)
        (setq
          out
          (cons
            (cond
              ((= (car item) "text") (r20-rb09-rb07:text layer color (nth 3 item) height (nth 5 item) theta style nil))
              ((= (car item) "line") (r20-rb09-rb07:line layer color (car (nth 3 item)) (cadr (nth 3 item))))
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

(defun r20-rb09-rb07:box-area (box) (* (r20-rb09-rb07:span box 0) (r20-rb09-rb07:span box 1)))

(defun
  r20-rb09-rb07:corners
  (box)
  (list
    (list (car box) (cadr box))
    (list (nth 2 box) (cadr box))
    (list (nth 2 box) (nth 3 box))
    (list (car box) (nth 3 box))))

(defun
  r20-rb09-rb07:draw
  (geometry / data made attempt)
  (r20-rb09-rb07:rbt:need (or (r20-rbwf:tblsearch "APPID" "RB09") (regapp "RB09")) "无法注册05标记。")
  (setq
    attempt
    (vl-catch-all-apply
      (quote
        (lambda
          ()
          (foreach
            data
            geometry
            (r20-rb09-rb07:rbt:need
              (r20-rbwf:entmake (if (assoc -3 data) data (append data (quote ((-3 ("RB09" (1000 . "STEP09-1"))))))))
              "无法写入07结果。")
            (setq made (cons (entlast) made)))))
      nil))
  (if
    (vl-catch-all-error-p attempt)
    (progn (foreach data made (entdel data)) (r20-rb09-rb07:rbt:need nil "07结果写入失败，已撤回本次图元。"))))

(defun
  r20-rb09-rb07:font
  (requested / small big font style)
  (setq small (findfile "tssdeng.shx") big (findfile "tssdchn.shx"))
  (if (null big) (setq big (findfile "gbcbig.shx")))
  (if
    (and small big)
    (progn
      (setq *r20-rb09-rb07-symbol-mode* "TSSD")
      (r20-rb09-rb07:rb4a:style
        "RB09-REBAR-TSSD"
        (strcat (vl-filename-base small) (vl-filename-extension small))
        (strcat (vl-filename-base big) (vl-filename-extension big))
        0.7))
    (progn
      (setq font (findfile (strcat (getenv "WINDIR") "/Fonts/simfang.ttf")))
      (if (null font) (setq font (findfile (strcat (getenv "WINDIR") "/Fonts/simsun.ttc"))))
      (r20-rb09-rb07:rbt:need font "未找到可显示中文的系统字体，未生成；请检查Windows仿宋或宋体。")
      (setq *r20-rb09-rb07-symbol-mode* "GEOMETRY")
      (princ "\n工程钢筋字体不齐：已采用系统中文字体，三级钢符号使用原生图形备用画法。")
      (r20-rb09-rb07:rb4a:style "RB09-REBAR-CN" font "" 0.7))))

(defun
  r20-rb09-rb07:frame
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
  r20-rb09-rb07:inside-window
  (number box)
  (r20-rb09-rb07:rbz:within (trans (append (nth 2 number) (quote (0.0))) 0 1) box))

(defun
  r20-rb09-rb07:line
  (layer color a b)
  (list
    (quote (0 . "LINE"))
    (quote (100 . "AcDbEntity"))
    (cons 8 layer)
    (cons 62 color)
    (quote (100 . "AcDbLine"))
    (cons 10 (append a (quote (0.0))))
    (cons 11 (append b (quote (0.0))))))

(defun
  r20-rb09-rb07:local-box
  (poly origin theta)
  (r20-rb09-rb07:rbtk:bounds (r20-rb09-rb07:rbtk:local-points poly origin theta)))

(defun
  r20-rb09-rb07:made
  (/ ss i data entities)
  (setq ss (r20-rbwf:ssget "_X" (quote ((8 . "RB09-*") (410 . "Model") (-3 ("RB09"))))) i 0)
  (repeat
    (if ss (sslength ss) 0)
    (setq data (ssname ss i) i (1+ i))
    (if
      (equal (cdr (assoc 1000 (cdadr (assoc -3 (r20-rbwf:entget data (quote ("RB09"))))))) "STEP09-1")
      (setq entities (cons data entities))))
  entities)

(defun
  r20-rb09-rb07:output-range
  (item layer settings / frame theta)
  (setq frame (r20-rb09-rb07:frame (cadr item) layer) theta (nth 4 item))
  (append
    frame
    (list
      (list
        -3
        (list
          "RB09"
          (quote (1000 . "STEP09-1"))
          (quote (1000 . "RECT-1"))
          (cons 1070 (car (nth 3 item)))
          (cons 1040 (cadr (nth 3 item)))
          (list 1013 (cos theta) (sin theta) 0.0)
          (cons 1000 (r20-rb09-rb07:rb2:g (quote text-layer) settings)))))))

(defun
  r20-rb09-rb07:poly
  (data)
  (mapcar (quote cdr) (vl-remove-if-not (quote (lambda (pair) (= (car pair) 10))) data)))

(defun r20-rb09-rb07:rb2:g (k p) (cdr (assoc k p)))

(defun
  r20-rb09-rb07:rb2:query
  (box tree / out cell)
  (if
    (and tree (r20-rb09-rb07:rbt:bounds-overlap box (car tree)))
    (if
      (cadr tree)
      (progn
        (foreach cell (cadr tree) (if (r20-rb09-rb07:rbt:bounds-overlap box (nth 2 cell)) (setq out (cons cell out))))
        out)
      (append (r20-rb09-rb07:rb2:query box (nth 2 tree)) (r20-rb09-rb07:rb2:query box (nth 3 tree))))))

(defun
  r20-rb09-rb07:rb4a:label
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
        (r20-rb09-rb07:rb4a:textbox prefix h style)
        rightbox
        (r20-rb09-rb07:rb4a:textbox suffix h style)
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
        (r20-rb09-rb07:rbtk:world-point (list (+ lw gap (/ glyph 2.0)) (* h 0.47)) start ang))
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
                      (r20-rb09-rb07:rbtk:world-point
                        q
                        (r20-rb09-rb07:rbtk:world-point (list (+ lw gap (/ glyph 2.0)) 0.0) start ang)
                        ang)))
                  v))))))
      (setq point (polar start ang (- (+ lw (* 2.0 gap) glyph) (caar rightbox))))
      (append result (list (list "text" layer color point h suffix ang 0))))))

(defun
  r20-rb09-rb07:rb4a:style
  (base font big width / candidate n d)
  (setq candidate base n 0)
  (while
    (and
      (setq d (r20-rbwf:tblsearch "STYLE" candidate))
      (not
        (and
          (= (strcase (cdr (assoc 3 d))) (strcase font))
          (= (strcase (if (assoc 4 d) (cdr (assoc 4 d)) "")) (strcase big))
          (< (abs (- (cdr (assoc 41 d)) width)) 1e-08)
          (= (cdr (assoc 70 d)) 0)
          (= (cdr (assoc 71 d)) 0))))
    (setq n (1+ n) candidate (strcat base "-" (itoa n)))
    (r20-rb09-rb07:rbt:need (< n 100) "标注字体样式名称冲突过多，未生成。"))
  (if
    (null d)
    (r20-rb09-rb07:rbt:need
      (r20-rbwf:entmake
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
  r20-rb09-rb07:rb4a:textbox
  (s height style / box)
  (setq
    box
    (textbox
      (list
        (quote (0 . "TEXT"))
        (cons 1 s)
        (cons 7 style)
        (cons 40 height)
        (cons 41 (r20-rb09-rb07:rb4a:width style))
        (quote (50 . 0.0))
        (quote (72 . 0))
        (quote (73 . 0)))))
  (r20-rb09-rb07:rbt:need box "无法测量附加筋标注，未生成。")
  box)

(defun
  r20-rb09-rb07:rb4a:width
  (style / d)
  (setq d (r20-rbwf:tblsearch "STYLE" style))
  (if (assoc 41 d) (cdr (assoc 41 d)) 0.7))

(defun
  r20-rb09-rb07:rbt:bounds-overlap
  (a b)
  (and (< (car a) (nth 2 b)) (< (car b) (nth 2 a)) (< (cadr a) (nth 3 b)) (< (cadr b) (nth 3 a))))

(defun
  r20-rb09-rb07:rbt:clean-poly
  (ps / result p)
  (foreach p ps (if (or (null result) (> (distance p (car result)) 1e-05)) (setq result (cons p result))))
  (setq result (reverse result))
  (if
    (and (> (length result) 1) (< (distance (car result) (last result)) 1e-05))
    (setq result (reverse (cdr (reverse result)))))
  (if (and (>= (length result) 3) (> (abs (r20-rb09-rb07:rbtk:area result)) 0.0001)) result))

(defun
  r20-rb09-rb07:rbt:half
  (ps a b sign / out prev dp dc curr ratio hit)
  (if
    ps
    (progn
      (setq prev (last ps) dp (* sign (r20-rb09-rb07:rbtk:cross a b prev)))
      (foreach
        curr
        ps
        (setq dc (* sign (r20-rb09-rb07:rbtk:cross a b curr)))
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
      (r20-rb09-rb07:rbt:clean-poly (reverse out)))))

(defun
  r20-rb09-rb07:rbt:intersection
  (subject clip / tail remaining)
  (if (< (r20-rb09-rb07:rbtk:area clip) 0.0) (setq clip (reverse clip)))
  (setq remaining subject tail (append clip (list (car clip))))
  (while
    (and remaining (cdr tail))
    (setq remaining (r20-rb09-rb07:rbt:half remaining (car tail) (cadr tail) 1.0) tail (cdr tail)))
  remaining)

(defun r20-rb09-rb07:rbt:need (test message) (if (not test) (r20-rb09-rb07:rbtk:fail message)))

(defun
  r20-rb09-rb07:rbtf:locked
  (layer / data)
  (setq data (r20-rbwf:tblsearch "LAYER" layer))
  (or (null data) (/= 0 (logand 4 (cdr (assoc 70 data))))))

(defun
  r20-rb09-rb07:rbtio:ensure-layer
  (name color)
  (if
    (r20-rbwf:tblsearch "LAYER" name)
    (not (r20-rb09-rb07:rbtf:locked name))
    (r20-rbwf:entmake
      (list
        (quote (0 . "LAYER"))
        (quote (100 . "AcDbSymbolTableRecord"))
        (quote (100 . "AcDbLayerTableRecord"))
        (cons 2 name)
        (quote (70 . 0))
        (cons 62 color)
        (quote (6 . "Continuous"))))))

(defun
  r20-rb09-rb07:rbtk:area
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
  r20-rb09-rb07:rbtk:axis-angle
  (angle)
  (setq angle (rem angle pi))
  (if (< angle 0.0) (setq angle (+ angle pi)))
  (if (< (min angle (- pi angle)) 1e-10) 0.0 angle))

(defun
  r20-rb09-rb07:rbtk:bounds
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
  r20-rb09-rb07:rbtk:box-union
  (a b)
  (if a (list (min (car a) (car b)) (min (cadr a) (cadr b)) (max (nth 2 a) (nth 2 b)) (max (nth 3 a) (nth 3 b))) b))

(defun
  r20-rb09-rb07:rbtk:cross
  (a b c)
  (- (* (- (car b) (car a)) (- (cadr c) (cadr b))) (* (- (cadr b) (cadr a)) (- (car c) (car b)))))

(defun r20-rb09-rb07:rbtk:drop (n items) (repeat n (setq items (cdr items))) items)

(defun
  r20-rb09-rb07:rbtk:fail
  (message)
  (setq *r20-rbwf-last-error* message)
  (setq *r20-rb09-rb07-rbtk-last-error* message)
  (exit))

(defun
  r20-rb09-rb07:rbtk:get
  (key tree / found result entry)
  (while
    (and tree (not found))
    (setq entry (car tree))
    (cond
      ((equal key (car entry)) (setq result (cdr entry) found t))
      ((r20-rb09-rb07:rbtk:less key (car entry)) (setq tree (cadr tree)))
      (t (setq tree (caddr tree)))))
  result)

(defun
  r20-rb09-rb07:rbtk:index
  (cells / box cell axis ordered half left right)
  (foreach cell cells (setq box (r20-rb09-rb07:rbtk:box-union box (nth 2 cell))))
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
        (r20-rb09-rb07:rbtk:index (r20-rb09-rb07:rbtk:take half ordered))
        right
        (r20-rb09-rb07:rbtk:index (r20-rb09-rb07:rbtk:drop half ordered)))
      (list box nil left right))))

(defun
  r20-rb09-rb07:rbtk:less
  (a b)
  (cond
    ((equal a b) nil)
    ((and (listp a) (listp b))
      (while (and a b (equal (car a) (car b))) (setq a (cdr a) b (cdr b)))
      (cond ((null a) (not (null b))) ((null b) nil) (t (r20-rb09-rb07:rbtk:less (car a) (car b)))))
    (t (< a b))))

(defun
  r20-rb09-rb07:rbtk:local-points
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
  r20-rb09-rb07:rbtk:map
  (entries / *r20-rb09-rb07-rbtk-map-tail*)
  (setq *r20-rb09-rb07-rbtk-map-tail* (vl-sort entries (quote (lambda (a b) (r20-rb09-rb07:rbtk:less (car a) (car b))))))
  (r20-rb09-rb07:rbtk:map-count (length *r20-rb09-rb07-rbtk-map-tail*)))

(defun
  r20-rb09-rb07:rbtk:map-count
  (n / left entry right half)
  (if
    (> n 0)
    (progn
      (setq
        half
        (fix (/ n 2))
        left
        (r20-rb09-rb07:rbtk:map-count half)
        entry
        (car *r20-rb09-rb07-rbtk-map-tail*)
        *r20-rb09-rb07-rbtk-map-tail*
        (cdr *r20-rb09-rb07-rbtk-map-tail*)
        right
        (r20-rb09-rb07:rbtk:map-count (- n half 1)))
      (list entry left right))))

(defun
  r20-rb09-rb07:rbtk:readable
  (angle)
  (setq angle (rem angle (* 2.0 pi)))
  (if (< angle 0) (setq angle (+ angle (* 2.0 pi))))
  (if (and (> angle (/ pi 2.0)) (<= angle (* pi 1.5))) (rem (+ angle pi) (* 2.0 pi)) angle))

(defun
  r20-rb09-rb07:rbtk:relations
  (pairs / ordered key vals entries pair)
  (setq ordered (r20-rb09-rb07:rbtk:sorted pairs))
  (while
    ordered
    (setq key (caar ordered) vals nil)
    (while (and ordered (equal key (caar ordered))) (setq vals (cons (cadar ordered) vals) ordered (cdr ordered)))
    (setq entries (cons (cons key (reverse vals)) entries)))
  (r20-rb09-rb07:rbtk:map entries))

(defun r20-rb09-rb07:rbtk:sorted (items) (vl-sort items (quote r20-rb09-rb07:rbtk:less)))

(defun
  r20-rb09-rb07:rbtk:take
  (n items / out)
  (repeat n (setq out (cons (car items) out) items (cdr items)))
  (reverse out))

(defun
  r20-rb09-rb07:rbtk:world-point
  (p origin angle)
  (list
    (+ (car origin) (* (cos angle) (car p)) (- (* (sin angle) (cadr p))))
    (+ (cadr origin) (* (sin angle) (car p)) (* (cos angle) (cadr p)))))

(defun
  r20-rb09-rb07:rbz:within
  (point box)
  (and box (<= (car box) (car point) (nth 2 box)) (<= (cadr box) (cadr point) (nth 3 box))))

(defun
  r20-rb09-rb07:read-layout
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
    (r20-rb09-rb07:world-window window)
    suffix
    (substr stage 3)
    pattern
    (strcat stage "-?-?-")
    ss
    (r20-rbwf:ssget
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
      (r20-rbwf:entget (ssname ss i) (list stage))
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
        (setq polygon (r20-rb09-rb07:poly data))
        (r20-rb09-rb07:touches-area polygon view))
      (progn
        (r20-rb09-rb07:rbt:need
          (vl-every (quote (lambda (p) (r20-rb09-rb07:inside-window (list nil nil p) window))) polygon)
          (strcat "选框切到" suffix "矩形，请完整框住要整理的范围。"))
        (r20-rb09-rb07:rbt:need
          (setq source (r20-rb09-rb07:source-rect data polygon stage))
          (strcat "框内有旧版" suffix "范围框，请用新版" suffix "重新生成一次。"))
        (setq
          tag
          (substr layer 1 (- (strlen layer) 6))
          settings
          (list (cons (quote text-layer) (cadr source)) (cons (quote spacing) (cadr (nth 3 (car source))))))
        (r20-rb09-rb07:rbt:need
          (or (null prefix) (and (= prefix tag) (equal settings frame)))
          (strcat "框内有多组" suffix "结果，请按同一筋向、板面和参数分别框选。"))
        (setq prefix tag frame settings base (cons (car source) base)))))
  (r20-rb09-rb07:rbt:need base (strcat "框内没有识别到" suffix "范围框，请框选新版" suffix "结果。"))
  (setq i 0)
  (repeat
    (sslength ss)
    (setq
      data
      (r20-rbwf:entget (ssname ss i) (list stage))
      i
      (1+ i)
      layer
      (cdr (assoc 8 data))
      type
      (cdr (assoc 0 data)))
    (if
      (wcmatch layer (strcat prefix "-CHECK," prefix "-GAP," prefix "-LIMIT," prefix "-PROTECT"))
      (cond
        ((and (= type "LWPOLYLINE") (setq polygon (r20-rb09-rb07:poly data)) (r20-rb09-rb07:touches-area polygon view))
          (setq barriers (cons polygon barriers))
          (if
            (= layer (strcat prefix "-PROTECT"))
            (setq protections (cons polygon protections))
            (setq notes (cons data notes))))
        ((and
            (member type (quote ("TEXT" "CIRCLE")))
            (r20-rb09-rb07:inside-window (list nil nil (list (cadr (assoc 10 data)) (caddr (assoc 10 data)))) window))
          (if (= type "CIRCLE") (setq uncertain t))
          (setq notes (cons data notes))))))
  (list base prefix frame notes barriers uncertain protections))

(defun
  r20-rb09-rb07:rectangle
  (id box spec theta origin / poly)
  (setq poly (r20-rb09-rb07:world (r20-rb09-rb07:corners box) (list origin theta)))
  (list id poly (r20-rb09-rb07:rbtk:bounds poly) spec theta box origin))

(defun
  r20-rb09-rb07:source-rect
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
        (r20-rb09-rb07:rbtk:axis-angle (atan (cadr axis) (car axis)))
        bounds
        (r20-rb09-rb07:local-box polygon (car polygon) theta))
      (if
        (equal (r20-rb09-rb07:area polygon) (r20-rb09-rb07:box-area bounds) (max 0.01 (* 1e-08 (r20-rb09-rb07:area polygon))))
        (list
          (r20-rb09-rb07:rectangle 0 bounds (list (cdr (nth 2 info)) (cdr (nth 3 info))) theta (car polygon))
          (cdr (nth 5 info)))))))

(defun r20-rb09-rb07:span (box axis) (- (nth (+ axis 2) box) (nth axis box)))

(defun
  r20-rb09-rb07:text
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
      (cons 41 (r20-rb09-rb07:rb4a:width style))
      (cons 50 theta)))
  (if centered (append data (list (quote (72 . 1)) (cons 11 (append point (quote (0.0)))))) data))

(defun r20-rb09-rb07:touches-area (a b) (> (r20-rb09-rb07:area (r20-rb09-rb07:rbt:intersection a b)) 0.01))

(defun
  r20-rb09-rb07:visit
  (id lo hi node / mid)
  (if
    (= lo hi)
    t
    (progn
      (setq mid (+ lo (fix (/ (- hi lo) 2))))
      (if
        (<= id mid)
        (cons (r20-rb09-rb07:visit id lo mid (car node)) (cdr node))
        (cons (car node) (r20-rb09-rb07:visit id (1+ mid) hi (cdr node)))))))

(defun
  r20-rb09-rb07:visited
  (id lo hi node / mid)
  (if
    node
    (if
      (= lo hi)
      t
      (progn
        (setq mid (+ lo (fix (/ (- hi lo) 2))))
        (if (<= id mid) (r20-rb09-rb07:visited id lo mid (car node)) (r20-rb09-rb07:visited id (1+ mid) hi (cdr node)))))))

(defun
  r20-rb09-rb07:world
  (poly family)
  (mapcar (quote (lambda (point) (r20-rb09-rb07:rbtk:world-point point (car family) (cadr family)))) poly))

(defun
  r20-rb09-rb07:world-window
  (window)
  (mapcar
    (quote (lambda (p / world) (setq world (trans (append p (quote (0.0))) 1 0)) (list (car world) (cadr world))))
    (r20-rb09-rb07:corners window)))

(defun r20-rb09:output-key (rect) (cons (nth 4 rect) (nth 3 rect)))

(defun
  r20-rb09:seams
  (nodes / tree node box peer other low high shared shorter inset out)
  (setq tree (r20-rb09-rb07:rbtk:index nodes))
  (foreach
    node
    nodes
    (setq box (nth 2 node))
    (foreach
      peer
      (r20-rb09-rb07:rb2:query (list (- (nth 2 box) 0.001) (cadr box) (+ (nth 2 box) 0.001) (nth 3 box)) tree)
      (setq
        other
        (nth 2 peer)
        low
        (max (cadr box) (cadr other))
        high
        (min (nth 3 box) (nth 3 other))
        shared
        (- high low)
        shorter
        (min (- (nth 3 box) (cadr box)) (- (nth 3 other) (cadr other))))
      (if
        (and
          (/= (car node) (car peer))
          (equal (nth 2 box) (car other) 1e-06)
          (> shared 0.002)
          (>= (+ shared 1e-06) (* 0.5 shorter)))
        (progn (setq inset (* 0.25 shared)) (setq out (cons (list (- high inset) (+ low inset) node peer) out))))))
  (vl-sort
    out
    (quote
      (lambda
        (a b)
        (r20-rb09-rb07:rbtk:less
          (list (car a) (car (nth 2 a)) (car (nth 3 a)))
          (list (car b) (car (nth 2 b)) (car (nth 3 b))))))))

(defun
  r20-rb09:seam-rows
  (seams / top bottom selected left edge row chains out)
  (while
    seams
    (setq top (caar seams) bottom (cadar seams) selected nil left nil chains nil)
    (foreach
      edge
      seams
      (if
        (< (cadr edge) (- top 0.001))
        (setq selected (cons edge selected) bottom (max bottom (cadr edge)))
        (setq left (cons edge left))))
    (setq row (/ (+ bottom top) 2.0) seams (reverse left))
    (foreach
      edge
      (vl-sort
        selected
        (quote
          (lambda
            (a b)
            (r20-rb09-rb07:rbtk:less
              (list (car (nth 2 (nth 2 a))) (car (nth 2 a)) (car (nth 3 a)))
              (list (car (nth 2 (nth 2 b))) (car (nth 2 b)) (car (nth 3 b)))))))
      (if
        (setq left (assoc (car (nth 2 edge)) chains))
        (setq chains (vl-remove left chains))
        (setq left (list nil (nth 2 edge))))
      (setq chains (cons (cons (car (nth 3 edge)) (cons (nth 3 edge) (cdr left))) chains)))
    (foreach left chains (setq out (cons (cons row (reverse (cdr left))) out))))
  (reverse out))

(defun
  r20-rb09:redundant-row
  (id row links removed limit)
  (vl-every
    (quote
      (lambda
        (node)
        (vl-some
          (quote (lambda (peer) (and (/= peer id) (not (r20-rb09-rb07:visited peer 1 limit removed)))))
          (r20-rb09-rb07:rbtk:get (car node) links))))
    (cdr row)))

(defun
  r20-rb09:keep-joins
  (rows
    /
    i
    record
    records
    row
    node
    node-id
    relations
    links
    index
    node-limit
    limit
    visited
    seen
    removed
    front
    group
    id
    row-id
    peer
    count
    choice
    kept
    out)
  (setq i 0 node-limit 0)
  (foreach
    row
    rows
    (setq i (1+ i) records (cons (cons i row) records))
    (foreach
      node
      (cdr row)
      (setq node-id (car node) node-limit (max node-limit node-id) relations (cons (list node-id i) relations))))
  (setq
    records
    (reverse records)
    limit
    i
    index
    (r20-rb09-rb07:rbtk:map records)
    links
    (r20-rb09-rb07:rbtk:relations relations))
  (foreach
    record
    records
    (setq id (car record))
    (if
      (not (r20-rb09-rb07:visited id 1 limit visited))
      (progn
        (setq front (list id) visited (r20-rb09-rb07:visit id 1 limit visited) group nil count 0)
        (while
          front
          (setq
            row-id
            (car front)
            row
            (r20-rb09-rb07:rbtk:get row-id index)
            front
            (cdr front)
            group
            (cons (list (length (cdr row)) row-id) group))
          (foreach
            node
            (cdr row)
            (setq node-id (car node))
            (if
              (not (r20-rb09-rb07:visited node-id 1 node-limit seen))
              (progn
                (setq seen (r20-rb09-rb07:visit node-id 1 node-limit seen) count (1+ count))
                (foreach
                  peer
                  (r20-rb09-rb07:rbtk:get node-id links)
                  (if
                    (not (r20-rb09-rb07:visited peer 1 limit visited))
                    (setq visited (r20-rb09-rb07:visit peer 1 limit visited) front (cons peer front))))))))
        (setq kept nil)
        (foreach
          choice
          (r20-rb09-rb07:rbtk:sorted group)
          (setq row-id (cadr choice) row (r20-rb09-rb07:rbtk:get row-id index))
          (if
            (r20-rb09:redundant-row row-id row links removed limit)
            (setq removed (r20-rb09-rb07:visit row-id 1 limit removed))
            (setq kept (cons row kept))))
        (if (< (length kept) count) (setq out (append kept out))))))
  out)

(defun
  r20-rb09:output-family
  (rectangles / origin theta nodes rows served row node box rect)
  (setq origin (quote (0.0 0.0)) theta (nth 4 (car rectangles)))
  (foreach
    rect
    rectangles
    (setq nodes (cons (list (car rect) rect (r20-rb09-rb07:local-box (cadr rect) origin theta)) nodes)))
  (setq rows (r20-rb09:keep-joins (r20-rb09:seam-rows (r20-rb09:seams nodes))))
  (foreach row rows (foreach node (cdr row) (setq served (cons (car node) served))))
  (foreach
    node
    nodes
    (if
      (not (member (car node) served))
      (progn (setq box (nth 2 node)) (setq rows (cons (list (/ (+ (cadr box) (nth 3 box)) 2.0) node) rows)))))
  (list
    origin
    theta
    (vl-sort rows (quote (lambda (a b) (r20-rb09-rb07:rbtk:less (list (car a) (caadr a)) (list (car b) (caadr b))))))))

(defun
  r20-rb09:output-families
  (rectangles / i rect ordered group key current out)
  (setq i 0)
  (foreach rect rectangles (setq ordered (cons (cons (setq i (1+ i)) (cdr rect)) ordered)))
  (setq
    ordered
    (vl-sort
      ordered
      (quote
        (lambda
          (a b)
          (r20-rb09-rb07:rbtk:less (cons (r20-rb09:output-key a) (list (car a))) (cons (r20-rb09:output-key b) (list (car b))))))))
  (foreach
    rect
    ordered
    (setq key (r20-rb09:output-key rect))
    (if (and group (not (equal key current))) (setq out (cons (r20-rb09:output-family (reverse group)) out) group nil))
    (setq group (cons rect group) current key))
  (if group (setq out (cons (r20-rb09:output-family (reverse group)) out)))
  (reverse out))

(defun
  r20-rb09:row-limits
  (row / nodes node box bottom top left right depth)
  (setq nodes (cdr row) left (car (nth 2 (car nodes))) right (nth 2 (nth 2 (last nodes))))
  (foreach
    node
    nodes
    (setq
      box
      (nth 2 node)
      bottom
      (if bottom (max bottom (cadr box)) (cadr box))
      top
      (if top (min top (nth 3 box)) (nth 3 box))
      depth
      (if depth (min depth (- (nth 3 box) (cadr box))) (- (nth 3 box) (cadr box)))))
  (list left right bottom top (min 50.0 (* 0.14 (min (- right left) depth)))))

(defun
  r20-rb09:row-clearance
  (y occupied / span clearance score)
  (setq score 0.0)
  (foreach span occupied (setq clearance (- (abs (- y (car span))) (cdr span)) score (min score clearance)))
  score)

(defun
  r20-rb09:offset-row
  (y low high occupied / span point candidates score best best-score)
  (setq candidates (list y low high) best y best-score (r20-rb09:row-clearance y occupied))
  (foreach
    span
    occupied
    (setq candidates (cons (- (car span) (cdr span)) (cons (+ (car span) (cdr span)) candidates))))
  (foreach
    point
    candidates
    (setq point (max low (min high point)) score (r20-rb09:row-clearance point occupied))
    (if
      (or
        (> score (+ best-score 1e-07))
        (and (equal score best-score 1e-07) (< (abs (- point y)) (abs (- best y)))))
      (setq best point best-score score)))
  best)

(defun
  r20-rb09:stagger-rows
  (families
    /
    records
    family
    row
    limits
    left
    right
    y
    theta
    id
    tree
    bounds
    entry
    prior
    other
    py
    occupied
    out
    rows
    half
    low
    high
    spec)
  (setq id 0)
  (foreach
    family
    families
    (setq theta (cadr family))
    (foreach
      row
      (caddr family)
      (setq
        limits
        (r20-rb09:row-limits row)
        left
        (car limits)
        right
        (cadr limits)
        y
        (car row)
        bounds
        (r20-rb09-rb07:rbtk:bounds (r20-rb09-rb07:world (list (list left y) (list right y)) (list (car family) theta)))
        spec
        (nth 3 (cadr (cadr row)))
        records
        (cons
          (list (setq id (1+ id)) row (mapcar (quote +) bounds (quote (-61.0 -61.0 61.0 61.0))) theta limits spec)
          records))))
  (setq tree (r20-rb09-rb07:rbtk:index records) records (reverse records) id 0)
  (foreach
    family
    families
    (setq rows nil)
    (foreach
      row
      (caddr family)
      (setq
        entry
        (car records)
        records
        (cdr records)
        id
        (car entry)
        limits
        (nth 4 entry)
        left
        (car limits)
        right
        (cadr limits)
        y
        (car row)
        half
        (/ (nth 4 limits) 2.0)
        occupied
        nil)
      (foreach
        other
        (r20-rb09-rb07:rb2:query (nth 2 entry) tree)
        (if
          (and
            (< (car other) id)
            (equal (nth 3 entry) (nth 3 other) 1e-09)
            (not (equal (nth 5 entry) (nth 5 other)))
            (or (equal left (cadr (nth 4 other)) 0.001) (equal right (car (nth 4 other)) 0.001))
            (setq py (cdr (assoc (car other) prior))))
          (setq occupied (cons (cons py (+ half (/ (nth 4 (nth 4 other)) 2.0) 5.0)) occupied))))
      (if
        (< (r20-rb09:row-clearance y occupied) -1e-07)
        (progn
          (setq
            low
            (min y (max (- y 55.0) (+ (nth 2 limits) half 0.001)))
            high
            (max y (min (+ y 55.0) (- (nth 3 limits) half 0.001))))
          (setq y (r20-rb09:offset-row y low high occupied))))
      (setq prior (cons (cons id y) prior) rows (cons (cons y (cdr row)) rows)))
    (setq out (cons (list (car family) (cadr family) (reverse rows)) out)))
  (reverse out))

(defun
  r20-rb09:label-box
  (row / node box best span width)
  (foreach
    node
    (cdr row)
    (setq box (nth 2 node) width (- (nth 2 box) (car box)))
    (if (or (null span) (> width span)) (setq best box span width)))
  best)

(defun r20-rb09:label-side (box y) (if (>= (- (nth 3 box) y) (- y (cadr box))) 1.0 -1.0))

(defun r20-rb09:output-label (face spec) (strcat "附加" face ": %%132" (itoa (car spec)) "@" (rtos (cadr spec) 2 2)))

(defun
  r20-rb09:output-size
  (label len depth style / box)
  (setq
    box
    (r20-rb09-rb07:rb4a:textbox
      (if (= *r20-rb09-rb07-symbol-mode* "TSSD") label (vl-string-subst "OO" "%%132" label))
      1.0
      style))
  (min 150.0 (/ (* 0.65 len) (max 0.01 (- (caadr box) (caar box)))) (* 0.2 depth)))

(defun
  r20-rb09:output-bar
  (row
    origin
    theta
    bar-layer
    text-layer
    color
    face
    style
    /
    limits
    y
    left
    right
    box
    span
    depth
    start
    end
    label
    size
    center
    side
    offset)
  (setq
    limits
    (r20-rb09:row-limits row)
    y
    (car row)
    left
    (car limits)
    right
    (cadr limits)
    start
    (r20-rb09-rb07:rbtk:world-point (list left y) origin theta)
    end
    (r20-rb09-rb07:rbtk:world-point (list right y) origin theta)
    box
    (r20-rb09:label-box row)
    span
    (- (nth 2 box) (car box))
    depth
    (- (nth 3 box) (cadr box))
    center
    (r20-rb09-rb07:rbtk:world-point (list (/ (+ (car box) (nth 2 box)) 2.0) y) origin theta)
    label
    (r20-rb09:output-label face (nth 3 (cadr (cadr row))))
    side
    (r20-rb09:label-side box y)
    size
    (r20-rb09:output-size label span depth style))
  (if
    (< size 12.0)
    (setq
      label
      (substr label (1+ (vl-string-search "%%132" label)))
      size
      (r20-rb09:output-size label span depth style)))
  (setq offset (min (* 1.45 size) (* 0.25 depth)))
  (cons
    (list
      (quote (0 . "LWPOLYLINE"))
      (quote (100 . "AcDbEntity"))
      (cons 8 bar-layer)
      (cons 62 color)
      (quote (100 . "AcDbPolyline"))
      (quote (90 . 2))
      (quote (70 . 0))
      (cons 43 (nth 4 limits))
      (cons 10 start)
      (cons 10 end))
    (if
      (>= size 12.0)
      (r20-rb09-rb07:bar-label
        text-layer
        color
        (polar center (+ theta (* side (/ pi 2.0))) offset)
        size
        label
        (r20-rb09-rb07:rbtk:readable theta)
        style))))

(defun
  r20-rb09:output-circle
  (point radius layer)
  (list
    (quote (0 . "CIRCLE"))
    (quote (100 . "AcDbEntity"))
    (cons 8 layer)
    (quote (62 . 2))
    (quote (100 . "AcDbCircle"))
    (cons 10 (append point (quote (0.0))))
    (cons 40 radius)))

(defun
  r20-rb09:scope-chains
  (rows
    /
    nodes
    row
    node
    todo
    chains
    seed
    members
    left
    right
    low
    high
    candidate
    box
    overlap
    best
    best-width
    chosen
    changed
    anchor
    longest
    span)
  (foreach row rows (foreach node (cdr row) (if (not (assoc (car node) nodes)) (setq nodes (cons node nodes)))))
  (setq
    todo
    (vl-sort
      nodes
      (quote
        (lambda
          (a b)
          (r20-rb09-rb07:rbtk:less
            (list (cadr (nth 2 a)) (car (nth 2 a)) (car a))
            (list (cadr (nth 2 b)) (car (nth 2 b)) (car b)))))))
  (while
    todo
    (setq
      seed
      (car todo)
      todo
      (cdr todo)
      members
      (list seed)
      box
      (nth 2 seed)
      left
      (car box)
      right
      (nth 2 box)
      low
      (cadr box)
      high
      (nth 3 box)
      changed
      t)
    (while
      changed
      (setq best nil best-width 0.0)
      (foreach
        candidate
        todo
        (setq box (nth 2 candidate) overlap (- (min right (nth 2 box)) (max left (car box))))
        (if
          (and (equal high (cadr box) 1e-06) (> overlap (+ best-width 1e-06)))
          (setq best candidate best-width overlap)))
      (setq changed best)
      (if
        best
        (progn
          (setq
            box
            (nth 2 best)
            members
            (cons best members)
            todo
            (vl-remove best todo)
            left
            (max left (car box))
            right
            (min right (nth 2 box))
            high
            (nth 3 box)))))
    (setq longest -1.0 anchor nil)
    (foreach
      node
      members
      (setq box (nth 2 node) span (- (nth 3 box) (cadr box)))
      (if (> span longest) (setq longest span anchor (/ (+ (car box) (nth 2 box)) 2.0))))
    (setq anchor (max left (min right anchor)) chains (cons (list anchor low high (reverse members)) chains)))
  (reverse chains))

(defun r20-rb09:scope-for (id scopes) (vl-some (quote (lambda (scope) (if (assoc id (nth 3 scope)) scope))) scopes))

(defun
  r20-rb09:output-dimension
  (box
    y
    origin
    theta
    arrow-layer
    text-layer
    size
    style
    label-side
    /
    len
    across
    side
    room
    offset
    depth
    left
    right
    center
    gap
    label
    label-box)
  (setq
    len
    (- (nth 2 box) (car box))
    across
    (- (nth 3 box) (cadr box))
    side
    (* (- label-side) (/ pi 2.0))
    room
    (if (> label-side 0) (- y (cadr box)) (- (nth 3 box) y))
    offset
    (min (* 1.8 size) (* 0.28 across)))
  (if (< room (* 1.5 size)) (setq size (min size (/ room 1.5)) offset (min offset (* 0.7 room))))
  (if
    (>= size 12.0)
    (progn
      (setq
        left
        (polar (r20-rb09-rb07:rbtk:world-point (list (car box) y) origin theta) (+ theta side) offset)
        right
        (polar (r20-rb09-rb07:rbtk:world-point (list (nth 2 box) y) origin theta) (+ theta side) offset)
        center
        (mapcar (quote (lambda (a b) (/ (+ a b) 2.0))) left right)
        label
        (rtos len 2 0)
        label-box
        (r20-rb09-rb07:rb4a:textbox label (* 0.85 size) style)
        gap
        (min
          (* 0.34 len)
          (+
            (/
              (+
                (* (abs (cos theta)) (- (caadr label-box) (caar label-box)))
                (* (abs (sin theta)) (- (cadadr label-box) (cadar label-box))))
              2.0)
            (* 0.3 size)))
        depth
        (min 200.0 (* 0.2 across) (* 0.12 len)))
      (list
        (r20-rb09-rb07:line arrow-layer 3 left (polar center (+ theta pi) gap))
        (r20-rb09-rb07:line arrow-layer 3 (polar center theta gap) right)
        (r20-rb09-rb07:arrow arrow-layer 3 left (+ theta pi) depth)
        (r20-rb09-rb07:arrow arrow-layer 3 right theta depth)
        (r20-rb09-rb07:text text-layer 7 center (* 0.85 size) label 0.0 style t)))))

(defun
  r20-rb09:output-family-geometry
  (family
    bar-layer
    arrow-layer
    text-layer
    color
    face
    style
    /
    origin
    theta
    rows
    row
    node
    box
    len
    across
    x
    center
    depth
    size
    a
    b
    drawn
    geometry
    label-side
    owner
    scopes
    scope)
  (setq origin (car family) theta (cadr family) rows (caddr family) scopes (r20-rb09:scope-chains rows))
  (foreach
    row
    rows
    (setq
      owner
      (r20-rb09:label-box row)
      label-side
      (r20-rb09:label-side owner (car row))
      geometry
      (append (r20-rb09:output-bar row origin theta bar-layer text-layer color face style) geometry))
    (foreach
      node
      (cdr row)
      (setq
        box
        (nth 2 node)
        len
        (- (nth 2 box) (car box))
        across
        (- (nth 3 box) (cadr box))
        scope
        (r20-rb09:scope-for (car node) scopes)
        x
        (car scope)
        center
        (r20-rb09-rb07:rbtk:world-point (list x (car row)) origin theta)
        depth
        (min 200.0 (* 0.2 across) (* 0.2 len))
        size
        (r20-rb09:output-size (r20-rb09:output-label face (nth 3 (cadr node))) len across style))
      (setq geometry (cons (r20-rb09:output-circle center (min (* 0.62 size) (* 0.1 across)) arrow-layer) geometry))
      (if
        (not (member (car node) drawn))
        (progn
          (setq
            drawn
            (cons (car node) drawn)
            a
            (r20-rb09-rb07:rbtk:world-point (list x (cadr box)) origin theta)
            b
            (r20-rb09-rb07:rbtk:world-point (list x (nth 3 box)) origin theta)
            geometry
            (cons (r20-rb09-rb07:line arrow-layer 2 a b) geometry)
            geometry
            (cons (r20-rb09-rb07:arrow arrow-layer 2 a (- theta (/ pi 2.0)) depth) geometry)
            geometry
            (cons (r20-rb09-rb07:arrow arrow-layer 2 b (+ theta (/ pi 2.0)) depth) geometry))
          (if
            (>= size 12.0)
            (setq
              geometry
              (append
                (r20-rb09:output-dimension
                  box
                  (car row)
                  origin
                  theta
                  arrow-layer
                  text-layer
                  size
                  style
                  (if
                    (and
                      (not (equal box owner))
                      (< (if (> label-side 0) (- (car row) (cadr box)) (- (nth 3 box) (car row))) (* 1.5 size)))
                    (- (r20-rb09:label-side box (car row)))
                    label-side))
                geometry)))))))
  geometry)

(defun
  r20-rb09:ensure-output
  (layer color)
  (r20-rb09-rb07:rbt:need
    (and
      (r20-rb09-rb07:rbtio:ensure-layer (strcat layer "-RANGE") color)
      (r20-rb09-rb07:rbtio:ensure-layer (strcat layer "-BAR") color)
      (r20-rb09-rb07:rbtio:ensure-layer (strcat layer "-ARROW") 2)
      (r20-rb09-rb07:rbtio:ensure-layer (strcat layer "-TEXT") color))
    "无法建立出图图层。"))

(defun
  r20-rb09:output-geometry
  (rectangles layer color face settings / style family rect geometry)
  (if
    rectangles
    (progn
      (setq style (r20-rb09-rb07:font nil))
      (foreach
        family
        (r20-rb09:stagger-rows (r20-rb09:output-families rectangles))
        (setq
          geometry
          (append
            (r20-rb09:output-family-geometry
              family
              (strcat layer "-BAR")
              (strcat layer "-ARROW")
              (strcat layer "-TEXT")
              color
              face
              style)
            geometry)))
      (foreach
        rect
        rectangles
        (setq geometry (cons (r20-rb09-rb07:output-range rect (strcat layer "-RANGE") settings) geometry)))))
  geometry)

(defun
  r20-rb09:guard-output
  (layer box / item data)
  (foreach
    item
    (r20-rb09-rb07:made)
    (setq data (r20-rbwf:entget item nil))
    (if
      (and
        (wcmatch
          (cdr (assoc 8 data))
          (strcat layer "-RANGE," layer "-BAR," layer "-CHECK," layer "-GAP," layer "-LIMIT"))
        (= (cdr (assoc 0 data)) "LWPOLYLINE"))
      (r20-rb09-rb07:rbt:need
        (not
          (r20-rb09-rb07:rbt:bounds-overlap
            box
            (mapcar (quote +) (quote (-1e-06 -1e-06 1e-06 1e-06)) (r20-rb09-rb07:rbtk:bounds (r20-rb09-rb07:poly data)))))
        "选区已有同方向同板面的出图结果，请先用RBOUTPUTCLEAR清除旧出图。"))))

(defun
  r20-rbwf09:entry
  (/
    *error*
    *r20-rb09-rb07-rbtk-last-error*
    *r20-rb09-rb07-symbol-mode*
    a
    b
    window
    stored
    layer
    color
    face
    note
    note-layer
    geometry)
  (defun
    *error*
    (message) (setq *r20-rbwf-last-error* message)
    (princ (strcat "\n出图停止：" (if *r20-rb09-rb07-rbtk-last-error* *r20-rb09-rb07-rbtk-last-error* message)))
    (princ))
  (r20-rb09-rb07:rbt:need (> (getvar "CVPORT") 1) "请在模型空间使用。")
  (r20-rb09-rb07:rbt:need (setq a (r20-rbwf:getpoint "\n框选08结果，第一个角点：")) "已取消。")
  (r20-rb09-rb07:rbt:need (setq b (r20-rbwf:getcorner a "\n对角点：")) "已取消。")
  (setq window (r20-rb09-rb07:rbtk:bounds (list a b)))
  (r20-rb09-rb07:rbt:need (> (r20-rb09-rb07:box-area window) 0.0) "请框出有面积的范围。")
  (setq
    stored
    (r20-rbwf:output-source window (quote r20-rb09-rb07:read-layout))
    layer
    (strcat "RB09" (substr (cadr stored) 5))
    color
    (if (= (substr (cadr stored) 6 1) "X") 1 3)
    face
    (substr (cadr stored) 8 1))
  (r20-rb09:guard-output layer (r20-rb09-rb07:rbtk:bounds (r20-rb09-rb07:world-window window)))
  (r20-rb09:ensure-output layer color)
  (setq geometry (r20-rb09:output-geometry (car stored) layer color face (nth 2 stored)))
  (foreach
    note
    (nth 3 stored)
    (setq note-layer (strcat "RB09" (substr (cdr (assoc 8 note)) 5)))
    (r20-rb09-rb07:rbt:need
      (r20-rb09-rb07:rbtio:ensure-layer note-layer (if (wcmatch note-layer "*-LIMIT,*-EXTENSION") 6 30))
      "无法建立出图待核图层。")
    (setq
      note
      (vl-remove-if (quote (lambda (pair) (member (car pair) (quote (-1 5 330 -3 67 410))))) note)
      geometry
      (cons (subst (cons 8 note-layer) (assoc 8 note) note) geometry)))
  (r20-rb09-rb07:draw geometry)
  (r20-rbwf:show-stages (quote ("09")) nil)
  (princ "\n已按所选优化范围分层出图。外框默认隐藏，RBOUTPUTFRAME切换；RBOUTPUTCLEAR清除出图结果。")
  (princ))
; Collect RBZD input before any calculation or drawing starts.

(defun r20-auto:fields (answers)
  (append '(first-corner opposite-corner axis face text-sample mesh-sample mode unit)
    (if (= (r20-rbwf:get 'mode answers) "T") '(base-diameter base-spacing))
    '(spacing cap-mode)
    (if (member (r20-rbwf:get 'cap-mode answers) '("P" "L")) '(cap-layers))
    '(output-mode)
    (if (= (r20-rbwf:get 'output-mode answers) "M")
      '(spread direction-limit range-limit band-mode))))

(defun r20-auto:window (a b)
  (r20-rbwf:bounds (mapcar '(lambda (point) (trans point 1 0))
    (list a b (list (car a) (cadr b) 0.0) (list (car b) (cadr a) 0.0)))))

(defun r20-auto:corner (first / answer)
  (setq original-osmode (getvar "OSMODE"))
  (setvar "OSMODE" (logior original-osmode 16384))
  (initget 1 "U")
  (setq answer (if first
    (getcorner first "\n对角点 [返回(U)]：")
    (getpoint "\n框选一张计算图，第一个角点：")))
  (setvar "OSMODE" original-osmode)
  (setq original-osmode nil)
  (if (and first (listp answer)
           (or (= (car first) (car answer)) (= (cadr first) (cadr answer))))
    (progn (princ "\n请框出有面积的计算图范围。") 'retry)
    answer))

(defun r20-auto:choice (prompt keys fallback)
  (initget (strcat keys " U"))
  (r20-rbwf:default (getkword (strcat "\n" prompt " <" fallback ">：")) fallback))

(defun r20-auto:number (prompt previous fallback / shown)
  (setq shown (r20-rbwf:default previous fallback))
  (initget (if shown 6 7) "U")
  ;; Keep an accepted default implicit so that related changes recompute it.
  (r20-rbwf:default (getreal (strcat "\n" prompt
    (if shown (strcat "<" (rtos shown 2 3) ">") "") " [返回(U)]：")) previous))

(defun r20-auto:additional-spacing (answers)
  (r20-rbwf:default (r20-rbwf:get 'spacing answers)
    (if (= (r20-rbwf:get 'mode answers) "T") (r20-rbwf:get 'base-spacing answers) 160.0)))

(defun r20-auto:selection-retry (previous / choice)
  (setq choice (if previous
    (r20-auto:choice "样本选择 [沿用(K)/重选(S)/返回(U)]" "K S" "K")
    (r20-auto:choice "样本选择 [重选(S)/返回(U)]" "S" "S")))
  (cond ((= choice "K") previous)
        ((= choice "U") "U")
        (T 'retry)))

(defun r20-auto:sample-data (entity kind window / data layer)
  (if (and entity (setq data (entget entity) layer (cdr (assoc 8 data)))
           (if (eq kind 'text-sample)
             (and (= (cdr (assoc 0 data)) "TEXT")
                  (r20-rbcell:rbtf:number (r20-rbcell:rbtf:text data))
                  (r20-rbcell:rbz:within (r20-rbcell:rbtk:anchor data) window))
             (and (r20-rbcell:rbtk:vertices data)
                  (r20-rbcell:rbtio:mesh-near data window))))
    (list layer entity)))

(defun r20-auto:source-sample (kind window previous / label filter picked i sample candidates)
  (if (eq kind 'text-sample)
    (setq label "计算数字" filter '((0 . "TEXT")))
    (setq label "计算网格" filter '((0 . "LWPOLYLINE") (-4 . "&=") (70 . 1)
      (-4 . "<OR") (90 . 3) (90 . 4) (-4 . "OR>"))))
  (princ (strcat "\n点选或框选" label
    "，选完按空格或回车确认。空选回车可重选或返回。"))
  (setq picked (ssget (append filter '((410 . "Model")
    (-4 . "<NOT") (-4 . "<OR") (-3 ("RBWF")) (-3 ("RBCELL")) (-4 . "OR>") (-4 . "NOT>"))))
    i 0)
  (repeat (if picked (sslength picked) 0)
    (setq sample (r20-auto:sample-data (ssname picked i) kind window) i (1+ i))
    (if (and sample (not (assoc (car sample) candidates)))
      (setq candidates (cons sample candidates))))
  (cond
    ((and candidates (null (cdr candidates)))
      (princ (strcat "\n已确认" label "图层：" (caar candidates)))
      (car candidates))
    (T
      (princ (if candidates
        (strcat "\n框选到多个" label "图层，请只选一层。")
        (strcat "\n没有选到计算图范围内的有效" label "。")))
      (r20-auto:selection-retry (r20-auto:sample-data (cadr previous) kind window)))))

(defun r20-auto:cap-sample (answers / excluded layers previous layer)
  (setq excluded (mapcar 'strcase (list (car (r20-rbwf:get 'text-sample answers))
    (car (r20-rbwf:get 'mesh-sample answers))))
    previous (r20-rbwf:get 'cap-layers answers)
    layers (if (= (r20-rbwf:get 'cap-mode answers) "P")
      (r20-rbcell:pick-cap-layers excluded) (r20-rbcell:enter-cap-layers excluded)))
  (if (null layers)
    (progn
      (princ "\n没有选到承台图层。可重选或返回修改承台方式。")
      (setq layers (r20-auto:selection-retry (if (vl-every '(lambda (name)
        (and (tblsearch "LAYER" name) (not (member (strcase name) excluded)))) previous) previous)))))
  (if (listp layers)
    (progn
      (princ (strcat "\n已确认 " (itoa (length layers)) " 个承台图层："))
      (foreach layer layers (princ (strcat "\n  " layer)))))
  layers)

(defun r20-auto:read-field (field answers / old first spacing)
  (setq old (r20-rbwf:get field answers) first (r20-rbwf:get 'first-corner answers))
  (cond
    ((eq field 'first-corner) (r20-auto:corner nil))
    ((eq field 'opposite-corner) (r20-auto:corner first))
    ((eq field 'axis) (r20-auto:choice "计算图方向 [X红/Y绿/返回(U)]" "X Y" (r20-rbwf:default old "X")))
    ((eq field 'face) (r20-auto:choice "板面 [B底/T顶/返回(U)]" "B T" (r20-rbwf:default old "B")))
    ((member field '(text-sample mesh-sample))
      (r20-auto:source-sample field (r20-auto:window first (r20-rbwf:get 'opposite-corner answers)) old))
    ((eq field 'mode) (r20-auto:choice "数字含义 [总需求(T)/附加差值(R)/返回(U)]" "T R" (r20-rbwf:default old "T")))
    ((eq field 'unit) (r20-auto:choice "面积单位 [平方厘米每米(C)/平方毫米每米(M)/返回(U)]" "C M"
      (r20-rbwf:default old "C")))
    ((eq field 'base-diameter) (r20-auto:number "通长筋直径(mm)" old nil))
    ((eq field 'base-spacing) (r20-auto:number "通长筋间距(mm)" old nil))
    ((eq field 'spacing) (r20-auto:number "附加筋间距(mm)" old (r20-auto:additional-spacing answers)))
    ((eq field 'cap-mode) (r20-auto:choice "承台边界 [自动识别(A)/选图层(P)/输层名(L)/不设(N)/返回(U)]"
      "A P L N" (r20-rbwf:default old "A")))
    ((eq field 'cap-layers) (r20-auto:cap-sample answers))
    ((eq field 'output-mode)
      (setq spacing (r20-auto:additional-spacing answers))
      (princ (strcat "\n默认出图采用分区最大需求差 5 cm2/m、钢筋方向长度阈值 3000 mm、"
        "钢筋范围长度阈值 " (rtos (* 2.0 spacing) 2 3) " mm（附加筋间距的两倍）、F 范围分带。"))
      (r20-auto:choice "出图设置 [默认出图(D)/逐项调整(M)/返回(U)]" "D M" (r20-rbwf:default old "D")))
    ((eq field 'spread) (r20-auto:number "分区最大需求差(cm2/m)" old 5.0))
    ((eq field 'direction-limit) (r20-auto:number "钢筋方向长度阈值(mm)" old 3000.0))
    ((eq field 'range-limit) (r20-auto:number "钢筋范围长度阈值(mm)" old (* 2.0 (r20-auto:additional-spacing answers))))
    ((eq field 'band-mode) (r20-auto:choice "贯通方式 [范围分带(F)/相接组整块(Z)/返回(U)]" "F Z"
      (r20-rbwf:default old "F")))))

(defun r20-auto:collect-options (/ field answer answers history)
  (setq field 'first-corner)
  (while field
    (setq answer (r20-auto:read-field field answers))
    (cond
      ((equal answer "U")
        (if history
          (setq field (car history) history (cdr history))
          (princ "\n已经是第一项。")))
      ((eq answer 'retry))
      (T (setq answers (r20-rbwf:put field answer answers)
               history (cons field history)
               field (cadr (member field (r20-auto:fields answers)))))))
  answers)

(defun r20-auto:configure (answers / manual total spacing cap-mode cap-layers)
  (setq *r20-rbwf-a* (r20-rbwf:get 'first-corner answers)
    *r20-rbwf-b* (r20-rbwf:get 'opposite-corner answers)
    *r20-rbwf-window* (r20-auto:window *r20-rbwf-a* *r20-rbwf-b*)
    *r20-rbwf-group* (list (cons 'id (r20-rbwf:new-id)) '(version . 1)
      (cons 'window *r20-rbwf-window*) (cons 'axis (r20-rbwf:get 'axis answers))
      (cons 'face (r20-rbwf:get 'face answers)))
    *r20-rbwf-step* "01"
    total (= (r20-rbwf:get 'mode answers) "T")
    manual (= (r20-rbwf:get 'output-mode answers) "M")
    spacing (r20-auto:additional-spacing answers)
    cap-mode (r20-rbwf:get 'cap-mode answers)
    cap-layers (if (member cap-mode '("P" "L")) (r20-rbwf:get 'cap-layers answers)))
  (setq *r20-rbcell-settings* (r20-rbwf:basic-settings (list
    (cons 'text-layer (car (r20-rbwf:get 'text-sample answers)))
    (cons 'mesh-layer (car (r20-rbwf:get 'mesh-sample answers)))
    (cons 'mode (if total "Total" "Residual"))
    (cons 'unit (if (= (r20-rbwf:get 'unit answers) "M") "MM2" "CM2"))
    (cons 'base (if total (/ (r20-rbcell:rbtk:bar-area (r20-rbwf:get 'base-diameter answers)
      (r20-rbwf:get 'base-spacing answers)) 100.0) 0.0))
    (cons 'base-diameter (if total (r20-rbwf:get 'base-diameter answers)))
    (cons 'base-spacing (if total (r20-rbwf:get 'base-spacing answers)))
    (cons 'spacing spacing) (cons 'ct-mode (if cap-layers "P" cap-mode))
    (cons 'ct-layers cap-layers))))
  (r20-rbwf:set 'spread (r20-rbwf:default (if manual (r20-rbwf:get 'spread answers)) 5.0))
  (setq *r20-rbwf-direction-limit*
    (r20-rbwf:set 'direction-limit (r20-rbwf:default (if manual (r20-rbwf:get 'direction-limit answers)) 3000.0)))
  (r20-rbwf:set 'range-limit (r20-rbwf:default (if manual (r20-rbwf:get 'range-limit answers)) (* 2.0 spacing)))
  (r20-rbwf:set 'band-mode (r20-rbwf:default (if manual (r20-rbwf:get 'band-mode answers)) "F")))

; Maintenance source UTF-8. The builder embeds the exact tested stage chain.

(defun r20-auto:eligible (entity / owner info)
  (setq owner (r20-rbwf:owner entity)
        info (r20-rbwf:parse-layer (cdr (assoc 8 (entget entity)))))
  (or (null *r20-rbwf-group*) (null info)
      (and owner (= owner (r20-rbwf:get 'id *r20-rbwf-group*)))))

; This build accepts only its own newly generated stage objects. Existing
; plots, including legacy unowned objects, can never become this run's input.
(defun r20-rbwf:eligible (entity) (r20-auto:eligible entity))

(defun r20-auto:drop-record (dictionary key / entity)
  (if (setq entity (dictremove dictionary key)) (entdel entity)))

(defun r20-auto:cleanup (success / entity stamp stage data layer id)
  (setq id (r20-rbwf:get 'id *r20-rbwf-group*))
  (foreach entity *r20-rbwf-created*
    (if (setq data (entget entity '("RBWF")))
      (progn
        (setq stamp (r20-rbwf:app data "RBWF") stage (cdr (caddr stamp)))
        (cond
          ((and success (= stage "09")))
          ((and success (= stage "01"))
            ; Keep the audit provenance with the drawing, invisible and locked
            ; away from the printable output; no entity handles are serialized.
            (setq layer (strcat "RB20-" (r20-rbwf:get 'axis *r20-rbwf-group*) "-"
              (r20-rbwf:get 'face *r20-rbwf-group*) "-DATA"))
            (if (not (tblsearch "LAYER" layer))
              (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
                '(100 . "AcDbLayerTableRecord") (cons 2 layer) '(70 . 0) '(62 . -8))))
            (setq data (subst (cons 8 layer) (assoc 8 data) data))
            (setq data (if (assoc 60 data) (subst '(60 . 1) (assoc 60 data) data)
              (append data '((60 . 1)))))
            (entmod data))
          (T (entdel entity))))))
  (if id
    (progn
      (r20-auto:drop-record (namedobjdict) (strcat "RBZONE_STEP2_V1_" id))
      (r20-auto:drop-record (namedobjdict) (strcat "RBMERGE_STEP3_V1_" id))
      (if (not success) (r20-auto:drop-record (r20-rbwf:dictionary) id)))))

(defun r20-auto:stage (step entry / result)
  (setq *r20-rbwf-step* step *r20-rbwf-first-point* T
        *r20-rbwf-second-point* T *r20-rbwf-last-error* nil)
  (princ (strcat "\n[" step "] 正在处理……"))
  (setq result (vl-catch-all-apply entry nil))
  (if (or *r20-rbwf-last-error* (vl-catch-all-error-p result))
    (progn
      (setq *r20-auto-message* (strcat step "："
        (if *r20-rbwf-last-error* *r20-rbwf-last-error* (vl-catch-all-error-message result))))
      (exit)))
  T)

(defun r20-auto:warnings-only (/ entity data geometry layer)
  (setq *r20-rbwf-step* "09"
    layer (strcat "RB09-" (r20-rbwf:get 'axis *r20-rbwf-group*) "-"
      (r20-rbwf:get 'face *r20-rbwf-group*) "-CHECK"))
  (r20-rbcell:rbtio:ensure-layer layer 30)
  (foreach entity *r20-rbwf-created*
    (setq data (entget entity))
    (if (wcmatch (cdr (assoc 8 data)) "*-CHECK,*-LIMIT,*-UNPLACED,*-CONFLICT")
      (progn
        (setq data (vl-remove-if '(lambda (pair) (member (car pair) '(-1 5 330 -3 67 410))) data))
        (setq geometry (cons (subst (cons 8 layer) (assoc 8 data) data) geometry)))))
  (r20-rbcell:draw geometry)
  (princ "\n本组没有已确认的正附加需求；已有异常仍保留待核标记。"))

(defun r20-auto:calculate (/ row demand)
  (r20-auto:stage "01" 'r20-rbwf01:entry)
  (foreach row (r20-rbcell:rb2:g 'cells *r20-rbcell-last*)
    (if (eq (r20-rbcell:rb2:g 'status row) 'demand) (setq demand T)))
  (if demand
    (progn
      (r20-auto:stage "02" 'r20-rbwf02:entry)
      (r20-auto:stage "03" 'r20-rbwf03:entry)
      (r20-auto:stage "04.1" 'r20-rbwf041:entry)
      (r20-auto:stage "05" 'r20-rbwf05:entry)
      (r20-auto:stage "06" 'r20-rbwf06:entry)
      (r20-auto:stage "07" 'r20-rbwf07:entry)
      (r20-auto:stage "08" 'r20-rbwf08:entry)
      (r20-auto:stage "08.1" 'r20-rbwf081:entry)
      (r20-auto:stage "08.2" 'r20-rbwf082:entry)
      (r20-auto:stage "09" 'r20-rbwf09:entry))
    (r20-auto:warnings-only))
  T)

(defun r20-auto:run (/
    *error* *r20-rbwf-group* *r20-rbwf-step* *r20-rbwf-window*
    *r20-rbwf-a* *r20-rbwf-b* *r20-rbwf-first-point* *r20-rbwf-second-point*
    *r20-rbwf-created* *r20-rbwf-saved* *r20-rbwf-direction-limit* *r20-rbwf-last-error*
    *r20-rbcell-settings* *r20-rbcell-last* *r20-rbmerge-handoff* *r20-rbzone-handoff*
    *r20-auto-message* result done original-layer original-osmode)
  (defun *error* (message)
    (r20-auto:cleanup nil)
    (if original-osmode (setvar "OSMODE" original-osmode))
    (if original-layer (setvar "CLAYER" original-layer))
    (princ (strcat "\nRBZD已停止，新生成的本次对象已撤回。"
      (strcat "原因：" (cond (*r20-auto-message*) (*r20-rbwf-last-error*) (T message)))))
    (princ))
  (if (<= (getvar "CVPORT") 1) (progn (princ "\n请在模型空间运行。") (exit)))
  (setq original-layer (getvar "CLAYER"))
  (r20-auto:configure (r20-auto:collect-options))
  ; Fresh settings are already collected. RBCELL's K/C prompt is bypassed
  ; only here, rather than changing its calculation or the standalone file.
  (setq result (vl-catch-all-apply 'r20-auto:calculate nil)
        done (and (not (vl-catch-all-error-p result)) (null *r20-auto-message*)))
  (if done
    (progn
      (r20-auto:cleanup T)
      (r20-rbwf:show-stages '("09") nil)
      (r20-rbwf:save-group)
      (princ (strcat "\n11-24布置插件6出图完成，组号 " (r20-rbwf:get 'id *r20-rbwf-group*)
        "。外框默认隐藏；RBOUTPUTFRAME切换。橙色/紫色标记请复核。")))
    (progn (r20-auto:cleanup nil)
      (princ (strcat "\n本次生成已撤回，原图和已有结果保留。"
        (if *r20-auto-message* *r20-auto-message* (vl-catch-all-error-message result))))))
  (setvar "CLAYER" original-layer)
  (princ))

; Avoid a second condition prompt inside step 01. All other keyword requests
; still use the unchanged shared workflow implementation.
(defun r20-rbwf:getkword (prompt / answer)
  (setq answer (cond
    ((vl-string-search "沿用K/重设C" prompt) "K")
    ((vl-string-search "本次计算书筋向" prompt) (r20-rbwf:get 'axis *r20-rbwf-group*))
    ((vl-string-search "标注板面" prompt) (r20-rbwf:get 'face *r20-rbwf-group*))))
  (if answer (progn (initget 0) answer) (getkword prompt)))

(defun c:RBZD () (r20-auto:run))
(defun c:RBOUTPUTFRAME (/ row names name show)
  (setq row (tblnext "LAYER" T))
  (while row
    (if (wcmatch (cdr (assoc 2 row)) "RB09-?-?-RANGE")
      (setq names (cons (cdr (assoc 2 row)) names)))
    (setq row (tblnext "LAYER")))
  (setq show (vl-some '(lambda (name) (< (cdr (assoc 62 (tblsearch "LAYER" name))) 0)) names))
  (foreach name names (r20-rbwf:set-layer-visible name show))
  (princ (if show "\n已显示范围框。" "\n已隐藏范围框。")) (princ))

(princ "\n已加载 11-24 钟编筏板布置插件6。RBZD自动出图；RBOUTPUTFRAME显示/隐藏框。")
(princ)

; 元柳桜
