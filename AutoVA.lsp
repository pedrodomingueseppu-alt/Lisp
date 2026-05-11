;;; AutoVA by PedroDomingues.lsp
;;; Comando: VA
;;; Gera planta de vermelhos/amarelos comparando planta existente e proposta.
;;; Amarelo = so existe na existente, layer 02.Amarelos, RGB 248,215,49.
;;; Vermelho = so existe na proposta, layer 02.Vermelhos, red.
;;; Comum = troco sobreposto, desenhado uma vez com a cor original.
;;; Suporta LINE, polilinhas, arcos/circulos/elipses, faces simples,
;;; DIMENSION e blocos INSERT. As curvas sao segmentadas so para comparar;
;;; quando possivel, a saida volta a ser ARC ou CIRCLE.
;;; Janela inicial com configuracao de tolerancia, alinhamento e modo de tramas.
;;; HATCH e dividido em tramas soltas por contorno fechado e sai em ANSI31, escala 0.01:
;;; igual = 02.Trama angulo 0, so existente = amarelo angulo 0,
;;; so proposta = vermelho angulo 90.
;;; Tambem permite correr sem tramas ou converter as tramas em linhas agrupadas.

(vl-load-com)

(setq *va-tol* 0.001)
(setq *va-yellow-layer* "02.Amarelos")
(setq *va-red-layer* "02.Vermelhos")
(setq *va-common-layer* "VA_COMUM_ORIGINAL")
(setq *va-hatch-common-layer* "02.Trama")
(setq *va-yellow-truecolor* 16308017) ; RGB 248,215,49
(setq *va-hatch-pattern* "ANSI31")
(setq *va-hatch-scale* 0.01)
(setq *va-hatch-mode* "HATCH") ; NONE, HATCH, LINES
(setq *va-hatch-line-spacing* 0.01)
(setq *va-legacy-output-layers* '("VA_EXISTENTE_AMARELO" "VA_PROPOSTA_VERMELHO"))
(setq *va-xdata-app* "VA_RESULT")
(setq *va-curve-angle-step* (/ pi 18.0))
(setq *va-max-block-depth* 12)
(setq *va-output-delta* '(0.0 0.0 0.0))
(setq *va-unsupported* 0)
(setq *va-drawn* 0)
(setq *va-common-drawn* 0)
(setq *va-unique-drawn* 0)
(setq *va-hatches-drawn* 0)
(setq *va-hatches-common* 0)
(setq *va-hatches-unique* 0)
(setq *va-hatch-lines-drawn* 0)
(setq *va-hatch-output-attempts* 0)
(setq *va-hatch-output-failed* 0)
(setq *va-hatch-subtract-failed* 0)
(setq *va-hatch-nonassoc-fallbacks* 0)
(setq *va-hatch-curve-fallbacks* 0)
(setq *va-final-hatch-curves* nil)
(setq *va-current-output-hatch-layer* nil)
(setq *va-contour-hatch-attempts* 0)
(setq *va-contour-hatches-drawn* 0)
(setq *va-contour-hatches-common* 0)
(setq *va-contour-hatches-unique* 0)
(setq *va-contour-loops-found* 0)
(setq *va-contour-loops-open* 0)
(setq *va-contour-regions-failed* 0)
(setq *va-contour-hatch-enabled* nil)
(setq *va-deleted* 0)
(setq *va-source-id* 0)
(setq *va-drawn-sources* nil)
(setq *va-source-state-cache* nil)
(setq *va-temp-objects* nil)
(setq *va-hatch-line-output-objects* nil)
(setq *va-group-id* 0)
(setq *va-debug-stage* "")
(setq *va-ui-mode* *va-hatch-mode*)
(setq *va-ui-tol* *va-tol*)
(setq *va-ui-hatch-scale* *va-hatch-scale*)
(setq *va-ui-hatch-line-spacing* *va-hatch-line-spacing*)
(setq *va-ui-aligned* nil)
(setq *va-ui-output-mode* "AUTO")

(defun va:pt3 (p)
  (cond
    ((null p) nil)
    ((= (length p) 2) (list (car p) (cadr p) 0.0))
    (T (list (car p) (cadr p) (caddr p)))
  )
)

(defun va:v+ (a b) (mapcar '+ (va:pt3 a) (va:pt3 b)))
(defun va:v- (a b) (mapcar '- (va:pt3 a) (va:pt3 b)))
(defun va:v* (s v) (mapcar '(lambda (x) (* s x)) (va:pt3 v)))
(defun va:dot (a b) (+ (* (car a) (car b)) (* (cadr a) (cadr b))))
(defun va:cross2 (a b) (- (* (car a) (cadr b)) (* (cadr a) (car b))))
(defun va:len2 (v) (va:dot v v))
(defun va:len (v) (sqrt (va:len2 v)))
(defun va:dist (a b) (va:len (va:v- a b)))
(defun va:min2 (a b) (if (< a b) a b))
(defun va:max2 (a b) (if (> a b) a b))

(defun va:ceil (x / i)
  (setq i (fix x))
  (if (> x i) (1+ i) i)
)

(defun va:round-int (x)
  (if (>= x 0.0)
    (fix (+ x 0.5))
    (- (fix (+ (- x) 0.5)))
  )
)

(defun va:keynum (x)
  (itoa (va:round-int (/ x *va-tol*)))
)

(defun va:polar2 (p ang dist)
  (list
    (+ (car p) (* dist (cos ang)))
    (+ (cadr p) (* dist (sin ang)))
    (if (caddr p) (caddr p) 0.0)
  )
)

(defun va:pt-at (p1 p2 tt)
  (va:v+ p1 (va:v* tt (va:v- p2 p1)))
)

(defun va:angle-span (start end)
  (while (< end start)
    (setq end (+ end (* 2.0 pi)))
  )
  (- end start)
)

(defun va:xf-identity (dx dy)
  (list 1.0 0.0 0.0 1.0 dx dy)
)

(defun va:xf-point (xf p / x y)
  (setq p (va:pt3 p))
  (setq x (car p))
  (setq y (cadr p))
  (list
    (+ (* (nth 0 xf) x) (* (nth 1 xf) y) (nth 4 xf))
    (+ (* (nth 2 xf) x) (* (nth 3 xf) y) (nth 5 xf))
    (caddr p)
  )
)

(defun va:xf-uniform-scale (xf / sx sy dot lim)
  (setq sx (sqrt (+ (* (nth 0 xf) (nth 0 xf)) (* (nth 2 xf) (nth 2 xf)))))
  (setq sy (sqrt (+ (* (nth 1 xf) (nth 1 xf)) (* (nth 3 xf) (nth 3 xf)))))
  (setq dot (+ (* (nth 0 xf) (nth 1 xf)) (* (nth 2 xf) (nth 3 xf))))
  (setq lim (* (va:max2 sx sy) 0.001))
  (if (and (> sx *va-tol*) (> sy *va-tol*) (<= (abs (- sx sy)) lim) (<= (abs dot) (* sx sy 0.001)))
    (/ (+ sx sy) 2.0)
    nil
  )
)

(defun va:xf-angle (xf ang / x y)
  (setq x (cos ang))
  (setq y (sin ang))
  (angle
    '(0.0 0.0 0.0)
    (list
      (+ (* (nth 0 xf) x) (* (nth 1 xf) y))
      (+ (* (nth 2 xf) x) (* (nth 3 xf) y))
      0.0
    )
  )
)

(defun va:xf-orientation (xf)
  (if (< (- (* (nth 0 xf) (nth 3 xf)) (* (nth 1 xf) (nth 2 xf))) 0.0)
    -1.0
    1.0
  )
)

(defun va:new-source-id ()
  (setq *va-source-id* (1+ *va-source-id*))
)

(defun va:source-drawn-p (id)
  (if (member id *va-drawn-sources*) T nil)
)

(defun va:mark-source-drawn (id)
  (if (not (va:source-drawn-p id))
    (setq *va-drawn-sources* (cons id *va-drawn-sources*))
  )
)

(defun va:source-state-key (id want-common)
  (strcat (itoa id) ":" (if want-common "C" "U"))
)

(defun va:source-state-cache-get (id want-common / rec)
  (setq rec (assoc (va:source-state-key id want-common) *va-source-state-cache*))
  (if rec (cdr rec) nil)
)

(defun va:source-state-cache-put (id want-common value)
  (setq *va-source-state-cache*
    (cons (cons (va:source-state-key id want-common) value) *va-source-state-cache*)
  )
  value
)

(defun va:xf-compose (parent child)
  (list
    (+ (* (nth 0 parent) (nth 0 child)) (* (nth 1 parent) (nth 2 child)))
    (+ (* (nth 0 parent) (nth 1 child)) (* (nth 1 parent) (nth 3 child)))
    (+ (* (nth 2 parent) (nth 0 child)) (* (nth 3 parent) (nth 2 child)))
    (+ (* (nth 2 parent) (nth 1 child)) (* (nth 3 parent) (nth 3 child)))
    (+ (* (nth 0 parent) (nth 4 child)) (* (nth 1 parent) (nth 5 child)) (nth 4 parent))
    (+ (* (nth 2 parent) (nth 4 child)) (* (nth 3 parent) (nth 5 child)) (nth 5 parent))
  )
)

(defun va:insert-xf (ed / ins sx sy rot c s)
  (setq ins (va:pt3 (cdr (assoc 10 ed))))
  (setq sx (if (assoc 41 ed) (cdr (assoc 41 ed)) 1.0))
  (setq sy (if (assoc 42 ed) (cdr (assoc 42 ed)) 1.0))
  (setq rot (if (assoc 50 ed) (cdr (assoc 50 ed)) 0.0))
  (setq c (cos rot))
  (setq s (sin rot))
  (list
    (* sx c)
    (* sy (- s))
    (* sx s)
    (* sy c)
    (car ins)
    (cadr ins)
  )
)

(defun va:flag-set-p (flags bit)
  (= bit (logand bit flags))
)

(defun va:parse-real (txt fallback / val)
  (if (not (= (type txt) 'STR))
    (setq txt "")
  )
  (setq val (distof txt 2))
  (if (numberp val) val fallback)
)

(defun va:real-string (value)
  (if (numberp value)
    (rtos value 2 6)
    "0.000000"
  )
)

(defun va:safe-string (value fallback)
  (cond
    ((= (type value) 'STR) value)
    ((= (type fallback) 'STR) fallback)
    (T "")
  )
)

(defun va:set-stage (stage)
  (setq *va-debug-stage* (va:safe-string stage ""))
)

(defun va:set-tile (key value / res)
  (if (and (= (type key) 'STR) (= (type value) 'STR))
    (setq res (vl-catch-all-apply 'set_tile (list key value)))
    (setq res (vl-catch-all-apply 'set_tile (list (va:safe-string key "") (va:safe-string value ""))))
  )
  (if (vl-catch-all-error-p res) nil res)
)

(defun va:get-tile (key / res)
  (setq res (vl-catch-all-apply 'get_tile (list key)))
  (if (or (vl-catch-all-error-p res) (not (= (type res) 'STR)))
    ""
    res
  )
)

(defun va:capture-config-tiles ()
  (setq *va-ui-mode*
    (cond
      ((= (va:get-tile "hatch_none") "1") "NONE")
      ((= (va:get-tile "hatch_lines") "1") "LINES")
      (T "HATCH")
    )
  )
  (setq *va-ui-tol* (va:parse-real (va:get-tile "tol") *va-ui-tol*))
  (setq *va-ui-hatch-scale* (va:parse-real (va:get-tile "scale") *va-ui-hatch-scale*))
  (setq *va-ui-hatch-line-spacing* (va:parse-real (va:get-tile "spacing") *va-ui-hatch-line-spacing*))
  (if (<= *va-ui-tol* 0.0) (setq *va-ui-tol* 0.001))
  (if (<= *va-ui-hatch-scale* 0.0) (setq *va-ui-hatch-scale* 0.01))
  (if (<= *va-ui-hatch-line-spacing* 0.0) (setq *va-ui-hatch-line-spacing* *va-ui-hatch-scale*))
  (setq *va-ui-aligned* (= (va:get-tile "aligned") "1"))
  (setq *va-ui-output-mode* (if (= (va:get-tile "output_point") "1") "POINT" "AUTO"))
)

(defun va:ensure-trailing-slash (path / lastc)
  (if (and (= (type path) 'STR) (> (strlen path) 0))
    (progn
      (setq lastc (substr path (strlen path) 1))
      (if (or (= lastc "\\") (= lastc "/"))
        path
        (strcat path "\\")
      )
    )
    nil
  )
)

(defun va:temp-file (name / file dir)
  (setq file (vl-catch-all-apply 'vl-filename-mktemp (list name)))
  (if (vl-catch-all-error-p file)
    (setq file nil)
  )
  (if (and file (= (type file) 'STR) (> (strlen file) 0))
    file
    (progn
      (setq dir (getvar "TEMPPREFIX"))
      (if (or (null dir) (= dir ""))
        (setq dir (getenv "TEMP"))
      )
      (if (or (null dir) (= dir ""))
        (setq dir (getenv "TMP"))
      )
      (if (or (null dir) (= dir ""))
        (setq dir (getvar "DWGPREFIX"))
      )
      (setq dir (va:ensure-trailing-slash dir))
      (if dir
        (strcat dir name)
        name
      )
    )
  )
)

(defun va:ensure-layer (name color truecolor lineweight / rec data)
  (setq rec (tblsearch "LAYER" name))
  (if rec
    (progn
      (setq data rec)
      (if (assoc 62 data)
        (setq data (subst (cons 62 color) (assoc 62 data) data))
        (setq data (append data (list (cons 62 color))))
      )
      (if truecolor
        (if (assoc 420 data)
          (setq data (subst (cons 420 truecolor) (assoc 420 data) data))
          (setq data (append data (list (cons 420 truecolor))))
        )
        (setq data (vl-remove-if '(lambda (p) (= (car p) 420)) data))
      )
      (if lineweight
        (if (assoc 370 data)
          (setq data (subst (cons 370 lineweight) (assoc 370 data) data))
          (setq data (append data (list (cons 370 lineweight))))
        )
      )
      (entmod data)
      (tblsearch "LAYER" name)
    )
    (entmakex
      (append
        (list
          '(0 . "LAYER")
          '(100 . "AcDbSymbolTableRecord")
          '(100 . "AcDbLayerTableRecord")
          (cons 2 name)
          '(70 . 0)
          (cons 62 color)
          (cons 6 "Continuous")
        )
        (if truecolor (list (cons 420 truecolor)) nil)
        (if lineweight (list (cons 370 lineweight)) nil)
      )
    )
  )
)

(defun va:layer-color (layer / rec color)
  (setq rec (tblsearch "LAYER" layer))
  (setq color (if (and rec (assoc 62 rec)) (cdr (assoc 62 rec)) 7))
  (abs color)
)

(defun va:effective-color (ed / color)
  (setq color (cdr (assoc 62 ed)))
  (cond
    ((and color (> (abs color) 0) (/= (abs color) 256)) (abs color))
    ((assoc 8 ed) (va:layer-color (cdr (assoc 8 ed))))
    (T 7)
  )
)

(defun va:keep-props (ed / codes code out)
  (setq codes '(6 370 48 39 420))
  (setq out (list (cons 62 (va:effective-color ed))))
  (foreach code codes
    (if (assoc code ed)
      (setq out (append out (list (assoc code ed))))
    )
  )
  out
)

(defun va:strip-props (props codes)
  (vl-remove-if
    '(lambda (p) (member (car p) codes))
    props
  )
)

(defun va:props-on-layer (props layer)
  (append
    (list (cons 8 layer))
    (va:strip-props props '(8))
  )
)

(defun va:props-with-color (props layer color)
  (append
    (list (cons 8 layer) (cons 62 256))
    (va:strip-props props '(8 62 420))
  )
)

(defun va:set-dxf (data code value)
  (if (assoc code data)
    (subst (cons code value) (assoc code data) data)
    (append data (list (cons code value)))
  )
)

(defun va:set-copy-props (newen srcen layer mode / data src color tc)
  (setq data (entget newen))
  (setq src (entget srcen))
  (setq data (va:set-dxf data 8 layer))
  (cond
    ((= mode "BYLAYER")
      (setq data (vl-remove-if '(lambda (p) (= (car p) 420)) data))
      (setq data (va:set-dxf data 62 256))
      (setq data (va:set-dxf data 370 -1))
    )
    ((= mode "COMMON")
      (setq color (va:effective-color src))
      (setq data (va:set-dxf data 62 color))
      (if (setq tc (assoc 420 src))
        (setq data (va:set-dxf data 420 (cdr tc)))
        (setq data (vl-remove-if '(lambda (p) (= (car p) 420)) data))
      )
    )
  )
  (entmod data)
  (entupd newen)
)

(defun va:remove-hatch-background-data (data)
  (vl-remove-if
    '(lambda (p)
      (member (car p) '(63 420 421 430 431 440 441 450 451 452 453 460 461 462 463 470))
    )
    data
  )
)

(defun va:clear-hatch-background (new newen / bg)
  (vl-catch-all-apply 'setpropertyvalue (list newen "HatchBackgroundColor" "NONE"))
  (setq bg (vl-catch-all-apply 'vla-get-backgroundcolor (list new)))
  (if (not (vl-catch-all-error-p bg))
    (progn
      ;; Valor interno usado pelo AutoCAD para BackgroundColor = None.
      (vl-catch-all-apply 'vla-put-entitycolor (list bg -939524096))
      (vl-catch-all-apply 'vla-put-backgroundcolor (list new bg))
    )
  )
)

(defun va:format-hatch (new newen angle / data)
  ;; Configura padrao apenas via VLA: setpattern reconstroi as linhas internas
  ;; (codigos 53/43/44/45/46/79/49). Reescrever a code 52 via entmod ANTES de
  ;; um evaluate fazia o AutoCAD aplicar a rotacao duas vezes para angulos
  ;; nao-zero, deixando a trama invisivel ou identica ao caso de 0 rad.
  (vl-catch-all-apply 'vla-setpattern (list new 0 *va-hatch-pattern*))
  (vl-catch-all-apply 'vla-put-patternscale (list new *va-hatch-scale*))
  (vl-catch-all-apply 'vla-put-patternangle (list new angle))
  (vl-catch-all-apply 'vla-put-patterndouble (list new :vlax-false))
  (va:clear-hatch-background new newen)
  (setq data (va:remove-hatch-background-data (entget newen)))
  (entmod data)
  (entupd newen)
  (vl-catch-all-apply 'vla-evaluate (list new))
  (va:clear-hatch-background new newen)
  (setq data (va:remove-hatch-background-data (entget newen)))
  (entmod data)
  (entupd newen)
  (vl-catch-all-apply 'vla-update (list new))
)

(defun va:ensure-xdata-app ()
  (if (not (tblsearch "APPID" *va-xdata-app*))
    (entmakex
      (list
        '(0 . "APPID")
        '(100 . "AcDbSymbolTableRecord")
        '(100 . "AcDbRegAppTableRecord")
        (cons 2 *va-xdata-app*)
        '(70 . 0)
      )
    )
  )
)

(defun va:tag-output (en / ed)
  (if en
    (progn
      (va:ensure-xdata-app)
      (setq ed (entget en))
      (entmod
        (append
          ed
          (list (list -3 (list *va-xdata-app* (cons 1000 "VA"))))
        )
      )
      (entupd en)
    )
  )
)

(defun va:modelspace ()
  (vla-get-modelspace
    (vla-get-activedocument (vlax-get-acad-object))
  )
)

(defun va:active-document ()
  (vla-get-activedocument (vlax-get-acad-object))
)

(defun va:object-array (objs / arr i obj)
  (if objs
    (progn
      (setq arr (vlax-make-safearray vlax-vbObject (cons 0 (1- (length objs)))))
      (setq i 0)
      (foreach obj objs
        (vlax-safearray-put-element arr i obj)
        (setq i (1+ i))
      )
      arr
    )
    nil
  )
)

(defun va:new-group-name (/ groups name exists)
  (setq groups (vla-get-groups (va:active-document)))
  (setq exists T)
  (while exists
    (setq *va-group-id* (1+ *va-group-id*))
    (setq name (strcat "VA_HATCH_" (itoa *va-group-id*)))
    (setq exists
      (not
        (vl-catch-all-error-p
          (vl-catch-all-apply 'vla-item (list groups name))
        )
      )
    )
  )
  name
)

(defun va:group-output-objects (objs / groups grp result)
  (if objs
    (progn
      (setq groups (vla-get-groups (va:active-document)))
      (setq grp (vl-catch-all-apply 'vla-add (list groups (va:new-group-name))))
      (if (vl-catch-all-error-p grp)
        nil
        (progn
          (setq result (vl-catch-all-apply 'vla-appenditems (list grp (va:object-array objs))))
          (if (vl-catch-all-error-p result)
            nil
            grp
          )
        )
      )
    )
    nil
  )
)

(defun va:delete-output-groups (/ groups grp name)
  (setq groups (vla-get-groups (va:active-document)))
  (vlax-for grp groups
    (setq name (vla-get-name grp))
    (if (wcmatch name "VA_HATCH_*")
      (vl-catch-all-apply 'vla-delete (list grp))
    )
  )
)

(defun va:variant-object-list (value / arr lst)
  (setq arr (vl-catch-all-apply 'vlax-variant-value (list value)))
  (if (vl-catch-all-error-p arr)
    (setq arr value)
  )
  (setq lst (vl-catch-all-apply 'vlax-safearray->list (list arr)))
  (if (vl-catch-all-error-p lst) nil lst)
)

(defun va:remember-temp-object (obj)
  (if obj
    (setq *va-temp-objects* (cons obj *va-temp-objects*))
  )
  obj
)

(defun va:forget-temp-object (obj)
  (if obj
    (setq *va-temp-objects*
      (vl-remove-if '(lambda (x) (eq x obj)) *va-temp-objects*)
    )
  )
)

(defun va:delete-vla-object (obj)
  (if obj
    (progn
      (vl-catch-all-apply 'vla-delete (list obj))
      (va:forget-temp-object obj)
    )
  )
)

(defun va:delete-temp-objects (/ obj)
  (foreach obj *va-temp-objects*
    (vl-catch-all-apply 'vla-delete (list obj))
  )
  (setq *va-temp-objects* nil)
)

(defun va:vla-ename (obj / en)
  (setq en (vl-catch-all-apply 'vlax-vla-object->ename (list obj)))
  (if (vl-catch-all-error-p en) nil en)
)

(defun va:explode-vla-object (obj / result objs item)
  (setq result (vl-catch-all-apply 'vla-explode (list obj)))
  (if (vl-catch-all-error-p result)
    nil
    (progn
      (setq objs (va:variant-object-list result))
      (foreach item objs (va:remember-temp-object item))
      objs
    )
  )
)

(defun va:region-area (reg / result)
  (setq result (vl-catch-all-apply 'vla-get-area (list reg)))
  (if (vl-catch-all-error-p result) 0.0 result)
)

(defun va:region-valid-p (reg)
  (> (va:region-area reg) (* *va-tol* *va-tol* 10.0))
)

(defun va:copy-vla-object (obj / result)
  (setq result (vl-catch-all-apply 'vla-copy (list obj)))
  (if (vl-catch-all-error-p result)
    nil
    (va:remember-temp-object result)
  )
)

(defun va:move-vla-object (obj delta)
  (vl-catch-all-apply
    'vla-move
    (list obj (vlax-3d-point '(0.0 0.0 0.0)) (vlax-3d-point delta))
  )
)

(defun va:region-boolean (target cutter op / result)
  (setq result (vl-catch-all-apply 'vla-boolean (list target op cutter)))
  (if (vl-catch-all-error-p result) nil T)
)

(defun va:remember-final-hatch-curve (en / layer rec)
  (setq layer *va-current-output-hatch-layer*)
  (if (and en layer)
    (progn
      (setq rec (assoc layer *va-final-hatch-curves*))
      (if rec
        (setq *va-final-hatch-curves*
          (subst (cons layer (cons en (cdr rec))) rec *va-final-hatch-curves*)
        )
        (setq *va-final-hatch-curves*
          (cons (list layer en) *va-final-hatch-curves*)
        )
      )
    )
  )
  en
)

(defun va:draw-piece-with-hatch-layer (piece props hatch-layer / old result)
  (setq old *va-current-output-hatch-layer*)
  (setq *va-current-output-hatch-layer*
    (if (and *va-contour-hatch-enabled* (not (= *va-hatch-mode* "NONE"))) hatch-layer nil)
  )
  (setq result (va:draw-piece piece props))
  (setq *va-current-output-hatch-layer* old)
  result
)

(defun va:draw-whole-source-with-hatch-layer (seg props hatch-layer / old result)
  (setq old *va-current-output-hatch-layer*)
  (setq *va-current-output-hatch-layer*
    (if (and *va-contour-hatch-enabled* (not (= *va-hatch-mode* "NONE"))) hatch-layer nil)
  )
  (setq result (va:draw-whole-source seg props))
  (setq *va-current-output-hatch-layer* old)
  result
)

(defun va:make-line (p1 p2 props / q1 q2 en)
  (setq q1 (va:v+ p1 *va-output-delta*))
  (setq q2 (va:v+ p2 *va-output-delta*))
  (if (> (va:dist q1 q2) *va-tol*)
    (progn
      (setq en
        (entmakex
          (append
            (list '(0 . "LINE") '(100 . "AcDbEntity"))
            props
            (list '(100 . "AcDbLine") (cons 10 (va:pt3 q1)) (cons 11 (va:pt3 q2)))
          )
        )
      )
      (va:tag-output en)
      (va:remember-final-hatch-curve en)
      (setq *va-drawn* (1+ *va-drawn*))
      en
    )
  )
)

(defun va:make-arc (center radius start end props / c en)
  (setq c (va:v+ center *va-output-delta*))
  (if (> (abs radius) *va-tol*)
    (progn
      (setq en
        (entmakex
          (append
            (list '(0 . "ARC") '(100 . "AcDbEntity"))
            props
            (list
              '(100 . "AcDbCircle")
              (cons 10 (va:pt3 c))
              (cons 40 (abs radius))
              '(100 . "AcDbArc")
              (cons 50 start)
              (cons 51 end)
            )
          )
        )
      )
      (va:tag-output en)
      (va:remember-final-hatch-curve en)
      (setq *va-drawn* (1+ *va-drawn*))
      en
    )
  )
)

(defun va:make-circle (center radius props / c en)
  (setq c (va:v+ center *va-output-delta*))
  (if (> (abs radius) *va-tol*)
    (progn
      (setq en
        (entmakex
          (append
            (list '(0 . "CIRCLE") '(100 . "AcDbEntity"))
            props
            (list '(100 . "AcDbCircle") (cons 10 (va:pt3 c)) (cons 40 (abs radius)))
          )
        )
      )
      (va:tag-output en)
      (va:remember-final-hatch-curve en)
      (setq *va-drawn* (1+ *va-drawn*))
      en
    )
  )
)

(defun va:draw-piece (piece props / meta f1 f2 center radius start sweep a1 a2)
  (setq meta (nth 4 piece))
  (setq f1 (nth 5 piece))
  (setq f2 (nth 6 piece))
  (if (and meta (= (car meta) "ARC") f1 f2)
    (progn
      (setq center (nth 3 meta))
      (setq radius (nth 4 meta))
      (setq start (nth 5 meta))
      (setq sweep (nth 6 meta))
      (setq a1 (+ start (* sweep f1)))
      (setq a2 (+ start (* sweep f2)))
      (if (>= sweep 0.0)
        (va:make-arc center radius a1 a2 props)
        (va:make-arc center radius a2 a1 props)
      )
    )
    (va:make-line (car piece) (cadr piece) props)
  )
)

(defun va:ss->list (ss / i out)
  (setq i 0 out nil)
  (if ss
    (repeat (sslength ss)
      (setq out (cons (ssname ss i) out))
      (setq i (1+ i))
    )
  )
  (reverse out)
)

(defun va:delete-layer-entities (layer / ss i)
  (setq ss (ssget "_X" (list (cons 8 layer))))
  (if ss
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (entdel (ssname ss i))
        (setq *va-deleted* (1+ *va-deleted*))
        (setq i (1+ i))
      )
    )
  )
)

(defun va:delete-tagged-output (/ ss i)
  (setq ss (ssget "_X" (list (list -3 (list *va-xdata-app*)))))
  (if ss
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (entdel (ssname ss i))
        (setq *va-deleted* (1+ *va-deleted*))
        (setq i (1+ i))
      )
    )
  )
)

(defun va:delete-output ()
  (va:delete-output-groups)
  (va:delete-tagged-output)
  (foreach layer (append (list *va-common-layer*) *va-legacy-output-layers*)
    (va:delete-layer-entities layer)
  )
)

(defun va:lw-vertices (ed / verts cur d code)
  (setq verts nil cur nil)
  (foreach d ed
    (setq code (car d))
    (cond
      ((= code 10)
        (if cur (setq verts (append verts (list cur))))
        (setq cur (list (va:pt3 (cdr d)) 0.0))
      )
      ((= code 42)
        (if cur (setq cur (list (car cur) (cdr d))))
      )
    )
  )
  (if cur (setq verts (append verts (list cur))))
  verts
)

(defun va:poly-vertices (en / verts ve ed typ p bulge)
  (setq verts nil)
  (setq ve (entnext en))
  (while ve
    (setq ed (entget ve))
    (setq typ (cdr (assoc 0 ed)))
    (cond
      ((= typ "VERTEX")
        (setq p (cdr (assoc 10 ed)))
        (setq bulge (if (assoc 42 ed) (cdr (assoc 42 ed)) 0.0))
        (if p
          (setq verts (append verts (list (list (va:pt3 p) bulge))))
        )
      )
      ((= typ "SEQEND")
        (setq ve nil)
      )
    )
    (if ve (setq ve (entnext ve)))
  )
  verts
)

(defun va:line-to-segment (p1 p2 xf props / q1 q2)
  (setq q1 (va:xf-point xf p1))
  (setq q2 (va:xf-point xf p2))
  (if (> (va:dist q1 q2) *va-tol*)
    (list (list q1 q2 props nil))
    nil
  )
)

(defun va:curve-entity-to-segments (en xf props / obj pts out p1 p2 q1 q2 spacing)
  (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list en)))
  (if (vl-catch-all-error-p obj)
    (progn
      (setq *va-unsupported* (1+ *va-unsupported*))
      nil
    )
    (progn
      (setq spacing (va:max2 *va-hatch-line-spacing* (* *va-tol* 10.0)))
      (setq pts (va:curve-sampled-points obj spacing))
      (setq out nil)
      (while (and pts (cdr pts))
        (setq p1 (car pts))
        (setq p2 (cadr pts))
        (setq q1 (va:xf-point xf p1))
        (setq q2 (va:xf-point xf p2))
        (if (> (va:dist q1 q2) *va-tol*)
          (setq out (cons (list q1 q2 props nil) out))
        )
        (setq pts (cdr pts))
      )
      (if out
        (reverse out)
        (progn
          (setq *va-unsupported* (1+ *va-unsupported*))
          nil
        )
      )
    )
  )
)

(defun va:ename-bbox (en delta / obj result minpt maxpt minlst maxlst)
  (setq obj (vlax-ename->vla-object en))
  (setq result (vl-catch-all-apply 'vla-getboundingbox (list obj 'minpt 'maxpt)))
  (if (vl-catch-all-error-p result)
    nil
    (progn
      (setq minlst (vlax-safearray->list minpt))
      (setq maxlst (vlax-safearray->list maxpt))
      (list (va:v+ minlst delta) (va:v+ maxlst delta))
    )
  )
)

(defun va:hatch-area (en / obj result)
  (setq obj (vlax-ename->vla-object en))
  (setq result (vl-catch-all-apply 'vla-get-area (list obj)))
  (if (vl-catch-all-error-p result) 0.0 result)
)

(defun va:hatch-loop-count (ed)
  (if (assoc 91 ed) (cdr (assoc 91 ed)) 0)
)

(defun va:bbox-add-point (bbox p / q p1 p2)
  (setq q (va:pt3 p))
  (if bbox
    (progn
      (setq p1 (car bbox))
      (setq p2 (cadr bbox))
      (list
        (list (va:min2 (car p1) (car q)) (va:min2 (cadr p1) (cadr q)) 0.0)
        (list (va:max2 (car p2) (car q)) (va:max2 (cadr p2) (cadr q)) 0.0)
      )
    )
    (list q q)
  )
)

(defun va:bbox-add-radius (bbox center radius / c r)
  (setq c (va:pt3 center))
  (setq r (abs radius))
  (setq bbox (va:bbox-add-point bbox (list (- (car c) r) (- (cadr c) r) 0.0)))
  (va:bbox-add-point bbox (list (+ (car c) r) (+ (cadr c) r) 0.0))
)

(defun va:hatch-dxf-bbox (ed delta / bbox d code val p edge-type center in-boundary in-seed)
  (setq bbox nil)
  (setq edge-type nil)
  (setq center nil)
  (setq in-boundary nil)
  (setq in-seed nil)
  (foreach d ed
    (setq code (car d))
    (setq val (cdr d))
    (cond
      ((= code 98)
        (setq in-seed T)
        (setq center nil)
      )
      ((= code 92)
        (setq in-boundary T)
        (setq in-seed nil)
        (setq edge-type nil)
        (setq center nil)
      )
      ((and in-boundary (not in-seed) (= code 72) (numberp val))
        (setq edge-type val)
        (setq center nil)
      )
      ((and in-boundary (not in-seed) (member code '(10 11 12 13)) (listp val))
        (setq p (va:v+ val delta))
        (setq bbox (va:bbox-add-point bbox p))
        (if (and (= code 10) (= edge-type 2))
          (setq center p)
          (setq center nil)
        )
      )
      ((and in-boundary (not in-seed) (= code 40) center (numberp val))
        (setq bbox (va:bbox-add-radius bbox center val))
        (setq center nil)
      )
    )
  )
  bbox
)

(defun va:hatch-bbox (en ed delta / bbox)
  (setq bbox (va:hatch-dxf-bbox ed delta))
  (if bbox bbox (va:ename-bbox en delta))
)

(defun va:hatch-point-code-p (code)
  (if (member code '(10 11 12 13)) T nil)
)

(defun va:hatch-shift-pair (pair delta / code val)
  (setq code (car pair))
  (setq val (cdr pair))
  (if (and (va:hatch-point-code-p code) (listp val))
    (cons code (va:v+ val delta))
    pair
  )
)

(defun va:hatch-shift-edge-pair (pair delta edge-type / code val shift)
  (setq code (car pair))
  (setq val (cdr pair))
  (setq shift
    (cond
      ((= edge-type 1) (member code '(10 11)))
      ((= edge-type 2) (= code 10))
      ((= edge-type 3) (= code 10))
      ((= edge-type 4) (member code '(10 11)))
      (T nil)
    )
  )
  (if (and shift (listp val))
    (cons code (va:v+ val delta))
    pair
  )
)

(defun va:hatch-shift-loop (loop delta)
  (mapcar '(lambda (pair) (va:hatch-shift-pair pair delta)) loop)
)

(defun va:hatch-tail-start-code-p (code)
  (if (member code '(75 76 47 98 450 451 452 453 460 461 462 463 470)) T nil)
)

(defun va:hatch-skip-source-refs (rest / count)
  (if (and rest (= (car (car rest)) 97))
    (progn
      (setq count (cdr (car rest)))
      (setq rest (cdr rest))
      (while (and rest (> count 0) (= (car (car rest)) 330))
        (setq rest (cdr rest))
        (setq count (1- count))
      )
    )
  )
  rest
)

(defun va:hatch-read-loop (rest delta / pair flags loop poly n vcount edge-count edge-type done code val)
  (setq pair (car rest))
  (setq flags (cdr pair))
  (setq loop (list pair))
  (setq rest (cdr rest))
  (setq poly (va:flag-set-p flags 2))
  (if poly
    (progn
      (setq done nil)
      (while (and rest (not done))
        (setq pair (car rest))
        (setq code (car pair))
        (cond
          ((= code 97)
            (setq rest (va:hatch-skip-source-refs rest))
            (setq done T)
          )
          ((or (= code 92) (va:hatch-tail-start-code-p code))
            (setq done T)
          )
          (T
            (setq rest (cdr rest))
            (setq loop (cons (va:hatch-shift-pair pair delta) loop))
          )
        )
      )
    )
    (progn
      (setq edge-count nil)
      (while (and rest (null edge-count))
        (setq pair (car rest))
        (setq rest (cdr rest))
        (setq code (car pair))
        (setq val (cdr pair))
        (setq loop (cons (va:hatch-shift-pair pair delta) loop))
        (if (= code 93) (setq edge-count val))
      )
      (setq done nil)
      (setq edge-type nil)
      (while (and rest (not done))
        (setq pair (car rest))
        (setq code (car pair))
        (setq val (cdr pair))
        (cond
          ((= code 97)
            (setq rest (va:hatch-skip-source-refs rest))
            (setq done T)
          )
          ((or (= code 92) (va:hatch-tail-start-code-p code))
            (setq done T)
          )
          (T
            (setq rest (cdr rest))
            (setq loop (cons (va:hatch-shift-edge-pair pair delta edge-type) loop))
            (if (= code 72)
              (setq edge-type val)
            )
          )
        )
      )
    )
  )
  (list (reverse (cons (cons 97 0) loop)) rest)
)

(defun va:hatch-strip-seeds (tail / out pair code count)
  (setq out nil)
  (while tail
    (setq pair (car tail))
    (setq tail (cdr tail))
    (setq code (car pair))
    (if (= code 98)
      (progn
        (setq count (if (numberp (cdr pair)) (cdr pair) 0))
        (setq out (cons (cons 98 0) out))
        (while (and tail (> count 0))
          (if (= (car (car tail)) 10)
            (setq count (1- count))
          )
          (setq tail (cdr tail))
        )
      )
      (setq out (cons pair out))
    )
  )
  (reverse out)
)

(defun va:hatch-normalize-tail (tail / out)
  (setq out (va:hatch-strip-seeds tail))
  (if (null out)
    (setq out (list '(75 . 0) '(76 . 1) '(98 . 0)))
  )
  (if (not (assoc 75 out))
    (setq out (cons '(75 . 0) out))
  )
  (if (not (assoc 76 out))
    (setq out (append out (list '(76 . 1))))
  )
  (if (not (assoc 98 out))
    (setq out (append out (list '(98 . 0))))
  )
  out
)

(defun va:hatch-read-loops (ed delta / count rest loops parsed)
  (setq count (if (assoc 91 ed) (cdr (assoc 91 ed)) 0))
  (setq rest ed)
  (while (and rest (/= (car (car rest)) 91))
    (setq rest (cdr rest))
  )
  (if rest (setq rest (cdr rest)))
  (setq loops nil)
  (while (and rest (> count 0))
    (while (and rest (/= (car (car rest)) 92))
      (setq rest (cdr rest))
    )
    (if rest
      (progn
        (setq parsed (va:hatch-read-loop rest delta))
        (setq loops (cons (car parsed) loops))
        (setq rest (cadr parsed))
        (setq count (1- count))
      )
      (setq count 0)
    )
  )
  (list (reverse loops) (va:hatch-normalize-tail rest))
)

(defun va:hatch-loop-bbox (loop / bbox d code val edge-type center p)
  (setq bbox nil)
  (setq edge-type nil)
  (setq center nil)
  (foreach d loop
    (setq code (car d))
    (setq val (cdr d))
    (cond
      ((and (= code 72) (numberp val))
        (setq edge-type val)
        (setq center nil)
      )
      ((and (va:hatch-point-code-p code) (listp val))
        (setq p (va:pt3 val))
        (setq bbox (va:bbox-add-point bbox p))
        (if (and (= code 10) (= edge-type 2))
          (setq center p)
          (setq center nil)
        )
      )
      ((and (= code 40) center (numberp val))
        (setq bbox (va:bbox-add-radius bbox center val))
        (setq center nil)
      )
    )
  )
  bbox
)

(defun va:hatch-loop-signature (loop bbox area)
  (if bbox
    (strcat
      "HL|A" (va:keynum area)
      "|B"
      (va:keynum (car (car bbox))) ","
      (va:keynum (cadr (car bbox))) ","
      (va:keynum (car (cadr bbox))) ","
      (va:keynum (cadr (cadr bbox)))
      (va:hatch-boundary-key loop '(0.0 0.0 0.0))
    )
    nil
  )
)

(defun va:bbox-contains-bbox-p (outer inner / op1 op2 ip1 ip2 tol)
  (setq op1 (car outer))
  (setq op2 (cadr outer))
  (setq ip1 (car inner))
  (setq ip2 (cadr inner))
  (setq tol (* *va-tol* 10.0))
  (and
    (<= (- (car op1) tol) (car ip1))
    (<= (- (cadr op1) tol) (cadr ip1))
    (>= (+ (car op2) tol) (car ip2))
    (>= (+ (cadr op2) tol) (cadr ip2))
  )
)

(defun va:hatch-loop-flags (loop / pair)
  (setq pair (assoc 92 loop))
  (if pair (cdr pair) 0)
)

(defun va:hatch-loop-outer-p (loop / flags)
  (setq flags (va:hatch-loop-flags loop))
  (or (va:flag-set-p flags 1) (va:flag-set-p flags 16))
)

(defun va:hatch-any-outer-loop-p (loops / found loop)
  (setq found nil)
  (foreach loop loops
    (if (va:hatch-loop-outer-p loop)
      (setq found T)
    )
  )
  found
)

(defun va:hatch-loop-polyline-p (loop)
  (va:flag-set-p (va:hatch-loop-flags loop) 2)
)

(defun va:hatch-loop-poly-vertices (loop / verts curp curbulge d code val)
  (setq verts nil)
  (setq curp nil)
  (setq curbulge 0.0)
  (foreach d loop
    (setq code (car d))
    (setq val (cdr d))
    (cond
      ((and (= code 10) (listp val))
        (if curp
          (setq verts (append verts (list (list curp curbulge))))
        )
        (setq curp (va:pt3 val))
        (setq curbulge 0.0)
      )
      ((and (= code 42) (numberp val))
        (setq curbulge val)
      )
    )
  )
  (if curp
    (setq verts (append verts (list (list curp curbulge))))
  )
  (if
    (and
      (> (length verts) 1)
      (<= (va:dist (car (car verts)) (car (car (reverse verts)))) *va-tol*)
    )
    (setq verts (reverse (cdr (reverse verts))))
  )
  verts
)

(defun va:temp-curve-object (en / obj)
  (if en
    (progn
      (setq obj (vlax-ename->vla-object en))
      (va:remember-temp-object obj)
      obj
    )
    nil
  )
)

(defun va:dedupe-closed-verts (verts / out v p bulge)
  (setq out nil)
  (foreach v verts
    (setq p (va:pt3 (car v)))
    (setq bulge (if (numberp (cadr v)) (cadr v) 0.0))
    (if
      (and
        p
        (or
          (null out)
          (> (va:dist p (car (car out))) *va-tol*)
        )
      )
      (setq out (cons (list p bulge) out))
    )
  )
  (setq out (reverse out))
  (while
    (and
      (> (length out) 1)
      (<= (va:dist (car (car out)) (car (car (reverse out)))) *va-tol*)
    )
    (setq out (reverse (cdr (reverse out))))
  )
  out
)

(defun va:make-temp-lwpolyline (verts / data v p bulge en)
  (setq verts (va:dedupe-closed-verts verts))
  (if (>= (length verts) 3)
    (progn
      (setq data
        (list
          '(0 . "LWPOLYLINE")
          '(100 . "AcDbEntity")
          '(8 . "0")
          '(100 . "AcDbPolyline")
          (cons 90 (length verts))
          '(70 . 1)
        )
      )
      (foreach v verts
        (setq p (car v))
        (setq bulge (cadr v))
        (setq data (append data (list (cons 10 (list (car p) (cadr p))))))
        (if (> (abs bulge) 1e-12)
          (setq data (append data (list (cons 42 bulge))))
        )
      )
      (setq en (entmakex data))
      (va:temp-curve-object en)
    )
    nil
  )
)

(defun va:make-temp-line-curve (p1 p2 / en)
  (if (and p1 p2 (> (va:dist p1 p2) *va-tol*))
    (progn
      (setq en
        (entmakex
          (list
            '(0 . "LINE")
            '(100 . "AcDbEntity")
            '(8 . "0")
            '(100 . "AcDbLine")
            (cons 10 (va:pt3 p1))
            (cons 11 (va:pt3 p2))
          )
        )
      )
      (va:temp-curve-object en)
    )
    nil
  )
)

(defun va:make-temp-arc-curve (center radius start end ccw / span en)
  (if (and center radius start end (> (abs radius) *va-tol*))
    (progn
      (setq span (va:angle-span start end))
      (cond
        ((< (abs (- span (* 2.0 pi))) 1e-8)
          (setq en
            (entmakex
              (list
                '(0 . "CIRCLE")
                '(100 . "AcDbEntity")
                '(8 . "0")
                '(100 . "AcDbCircle")
                (cons 10 (va:pt3 center))
                (cons 40 (abs radius))
              )
            )
          )
        )
        (ccw
          (setq en
            (entmakex
              (list
                '(0 . "ARC")
                '(100 . "AcDbEntity")
                '(8 . "0")
                '(100 . "AcDbCircle")
                (cons 10 (va:pt3 center))
                (cons 40 (abs radius))
                '(100 . "AcDbArc")
                (cons 50 start)
                (cons 51 end)
              )
            )
          )
        )
        (T
          (setq en
            (entmakex
              (list
                '(0 . "ARC")
                '(100 . "AcDbEntity")
                '(8 . "0")
                '(100 . "AcDbCircle")
                (cons 10 (va:pt3 center))
                (cons 40 (abs radius))
                '(100 . "AcDbArc")
                (cons 50 end)
                (cons 51 start)
              )
            )
          )
        )
      )
      (va:temp-curve-object en)
    )
    nil
  )
)

(defun va:hatch-flush-edge (edge-type edge-data / obj p1 p2 center radius start end ccw)
  (cond
    ((= edge-type 1)
      (setq p1 (cdr (assoc 10 edge-data)))
      (setq p2 (cdr (assoc 11 edge-data)))
      (va:make-temp-line-curve p1 p2)
    )
    ((= edge-type 2)
      (setq center (cdr (assoc 10 edge-data)))
      (setq radius (cdr (assoc 40 edge-data)))
      (setq start (cdr (assoc 50 edge-data)))
      (setq end (cdr (assoc 51 edge-data)))
      (setq ccw (if (assoc 73 edge-data) (/= (cdr (assoc 73 edge-data)) 0) T))
      (va:make-temp-arc-curve center radius start end ccw)
    )
    (T nil)
  )
)

(defun va:hatch-edge-values (code edge-data / out d)
  (setq out nil)
  (foreach d (reverse edge-data)
    (if (= (car d) code)
      (setq out (append out (list (cdr d))))
    )
  )
  out
)

(defun va:hatch-add-sample-point (pts p / q)
  (setq q (va:pt3 p))
  (if
    (and
      q
      (or
        (null pts)
        (> (va:dist q (car pts)) *va-tol*)
      )
    )
    (cons q pts)
    pts
  )
)

(defun va:hatch-sample-line-edge (edge-data pts / p1 p2)
  (setq p1 (cdr (assoc 10 edge-data)))
  (setq p2 (cdr (assoc 11 edge-data)))
  (setq pts (va:hatch-add-sample-point pts p1))
  (va:hatch-add-sample-point pts p2)
)

(defun va:hatch-sample-arc-edge (edge-data pts / center radius start end ccw sweep n i ang)
  (setq center (cdr (assoc 10 edge-data)))
  (setq radius (cdr (assoc 40 edge-data)))
  (setq start (cdr (assoc 50 edge-data)))
  (setq end (cdr (assoc 51 edge-data)))
  (setq ccw (if (assoc 73 edge-data) (/= (cdr (assoc 73 edge-data)) 0) T))
  (if (and center radius start end (> (abs radius) *va-tol*))
    (progn
      (setq sweep
        (if ccw
          (va:angle-span start end)
          (- (va:angle-span end start))
        )
      )
      (if (< (abs sweep) 1e-8)
        (setq sweep (if ccw (* 2.0 pi) (- (* 2.0 pi))))
      )
      (setq n (va:curve-count sweep))
      (setq i 0)
      (while (<= i n)
        (setq ang (+ start (* sweep (/ (float i) n))))
        (setq pts (va:hatch-add-sample-point pts (va:polar2 center ang radius)))
        (setq i (1+ i))
      )
    )
  )
  pts
)

(defun va:hatch-sample-ellipse-edge (edge-data pts / center major ratio start end ccw sweep n i param)
  (setq center (va:pt3 (cdr (assoc 10 edge-data))))
  (setq major (va:pt3 (cdr (assoc 11 edge-data))))
  (setq ratio (cdr (assoc 40 edge-data)))
  (setq start (cdr (assoc 50 edge-data)))
  (setq end (cdr (assoc 51 edge-data)))
  (setq ccw (if (assoc 73 edge-data) (/= (cdr (assoc 73 edge-data)) 0) T))
  (if
    (and
      center
      major
      ratio
      start
      end
      (> (va:len major) *va-tol*)
      (> (abs ratio) *va-tol*)
    )
    (progn
      (setq sweep
        (if ccw
          (va:angle-span start end)
          (- (va:angle-span end start))
        )
      )
      (if (< (abs sweep) 1e-8)
        (setq sweep (if ccw (* 2.0 pi) (- (* 2.0 pi))))
      )
      (setq n (va:curve-count sweep))
      (setq i 0)
      (while (<= i n)
        (setq param (+ start (* sweep (/ (float i) n))))
        (setq pts (va:hatch-add-sample-point pts (va:ellipse-point center major ratio param)))
        (setq i (1+ i))
      )
    )
  )
  pts
)

(defun va:hatch-sample-spline-edge (edge-data pts / points p)
  (setq points (va:hatch-edge-values 10 edge-data))
  (if (null points)
    (setq points (va:hatch-edge-values 11 edge-data))
  )
  (foreach p points
    (setq pts (va:hatch-add-sample-point pts p))
  )
  pts
)

(defun va:hatch-sample-edge (edge-type edge-data pts)
  (cond
    ((= edge-type 1) (va:hatch-sample-line-edge edge-data pts))
    ((= edge-type 2) (va:hatch-sample-arc-edge edge-data pts))
    ((= edge-type 3) (va:hatch-sample-ellipse-edge edge-data pts))
    ((= edge-type 4) (va:hatch-sample-spline-edge edge-data pts))
    (T pts)
  )
)

(defun va:hatch-loop-sampled-points (loop / pts edge-type edge-data d code)
  (setq pts nil)
  (setq edge-type nil)
  (setq edge-data nil)
  (foreach d loop
    (setq code (car d))
    (cond
      ((= code 72)
        (if edge-type
          (setq pts (va:hatch-sample-edge edge-type edge-data pts))
        )
        (setq edge-type (cdr d))
        (setq edge-data nil)
      )
      (edge-type
        (setq edge-data (cons d edge-data))
      )
    )
  )
  (if edge-type
    (setq pts (va:hatch-sample-edge edge-type edge-data pts))
  )
  (reverse pts)
)

(defun va:hatch-loop-sampled-vertices (loop / verts p)
  (setq verts nil)
  (foreach p (va:hatch-loop-sampled-points loop)
    (setq verts (cons (list p 0.0) verts))
  )
  (reverse verts)
)

(defun va:hatch-loop-complex-edge-p (loop / hit d)
  (setq hit nil)
  (foreach d loop
    (if (and (= (car d) 72) (member (cdr d) '(3 4)))
      (setq hit T)
    )
  )
  hit
)

(defun va:hatch-edge-curves (loop / curves edge-type edge-data d code obj)
  (setq curves nil)
  (setq edge-type nil)
  (setq edge-data nil)
  (foreach d loop
    (setq code (car d))
    (cond
      ((= code 72)
        (if edge-type
          (progn
            (setq obj (va:hatch-flush-edge edge-type edge-data))
            (if obj (setq curves (cons obj curves)))
          )
        )
        (setq edge-type (cdr d))
        (setq edge-data nil)
      )
      ((and edge-type (member code '(10 11 12 13 40 50 51 73)))
        (setq edge-data (cons d edge-data))
      )
    )
  )
  (if edge-type
    (progn
      (setq obj (va:hatch-flush-edge edge-type edge-data))
      (if obj (setq curves (cons obj curves)))
    )
  )
  (reverse curves)
)

(defun va:hatch-loop-curves (loop / obj)
  (if (va:hatch-loop-polyline-p loop)
    (progn
      (setq obj (va:make-temp-lwpolyline (va:hatch-loop-poly-vertices loop)))
      (if obj (list obj) nil)
    )
    (va:hatch-edge-curves loop)
  )
)

(defun va:regions-from-curves (curves / arr result regions curve reg)
  (if curves
    (progn
      (setq arr (va:object-array curves))
      (setq result (vl-catch-all-apply 'vla-addregion (list (va:modelspace) arr)))
      (foreach curve curves (va:delete-vla-object curve))
      (if (vl-catch-all-error-p result)
        nil
        (progn
          (setq regions (vl-catch-all-apply 'vlax-variant-value (list result)))
          (if (vl-catch-all-error-p regions)
            nil
            (progn
              (setq regions (vl-catch-all-apply 'vlax-safearray->list (list regions)))
              (if (vl-catch-all-error-p regions)
                nil
                (progn
                  (foreach reg regions (va:remember-temp-object reg))
                  regions
                )
              )
            )
          )
        )
      )
    )
    nil
  )
)

(defun va:regions-from-hatch-loop (loop / regions obj)
  (setq regions
    (if (va:hatch-loop-complex-edge-p loop)
      nil
      (va:regions-from-curves (va:hatch-loop-curves loop))
    )
  )
  (if (or regions (va:hatch-loop-polyline-p loop))
    regions
    (progn
      (setq obj (va:make-temp-lwpolyline (va:hatch-loop-sampled-vertices loop)))
      (if obj
        (va:regions-from-curves (list obj))
        nil
      )
    )
  )
)

(defun va:hatch-boundary-key (ed delta / key d code val p in-boundary in-seed)
  (setq key "")
  (setq in-boundary nil)
  (setq in-seed nil)
  (foreach d ed
    (setq code (car d))
    (setq val (cdr d))
    (cond
      ((= code 98)
        (setq in-seed T)
      )
      ((= code 91)
        (setq key (strcat key "|" (itoa code) ":" (itoa val)))
      )
      ((= code 92)
        (setq in-boundary T)
        (setq in-seed nil)
        (setq key (strcat key "|" (itoa code) ":" (itoa val)))
      )
      ((and in-boundary (not in-seed) (member code '(93 72 73 74)))
        (setq key (strcat key "|" (itoa code) ":" (itoa val)))
      )
      ((and in-boundary (not in-seed) (member code '(10 11 12 13)) (listp val))
        (setq p (va:v+ val delta))
        (setq key
          (strcat
            key "|" (itoa code) ":"
            (va:keynum (car p)) ","
            (va:keynum (cadr p))
          )
        )
      )
      ((and in-boundary (not in-seed) (member code '(40 42 50 51)) (numberp val))
        (setq key (strcat key "|" (itoa code) ":" (va:keynum val)))
      )
    )
  )
  key
)

(defun va:hatch-signature (en delta / ed bbox area)
  (setq ed (entget en))
  (setq bbox (va:hatch-bbox en ed delta))
  (setq area (va:hatch-area en))
  (if bbox
    (strcat
      "H|A" (va:keynum area)
      "|L" (itoa (va:hatch-loop-count ed))
      "|B"
      (va:keynum (car (car bbox))) ","
      (va:keynum (cadr (car bbox))) ","
      (va:keynum (car (cadr bbox))) ","
      (va:keynum (cadr (cadr bbox)))
      (va:hatch-boundary-key ed delta)
    )
    nil
  )
)

(defun va:hatch-loop-record-contained-p (rec records / hit other)
  (setq hit nil)
  (foreach other records
    (if
      (and
        (not hit)
        (not (eq (car rec) (car other)))
        (> (nth 2 other) (nth 2 rec))
        (va:bbox-contains-bbox-p (cadr other) (cadr rec))
      )
      (setq hit T)
    )
  )
  hit
)

(defun va:hatch-subtract-inner-loops (outer inners / inner cutter)
  (foreach inner inners
    (if (va:bbox-contains-bbox-p (cadr outer) (cadr inner))
      (progn
        (setq cutter (va:copy-vla-object (car inner)))
        (if cutter
          (progn
            (va:region-boolean (car outer) cutter 2)
            (va:delete-vla-object cutter)
          )
        )
      )
    )
  )
)

(defun va:collect-hatches (ss delta / out en ed parsed loops has-outer loop records regions reg regen bbox area rec outers inners)
  (setq out nil)
  (foreach en (va:ss->list ss)
    (setq ed (entget en))
    (if (= (cdr (assoc 0 ed)) "HATCH")
      (progn
        (setq parsed (va:hatch-read-loops ed delta))
        (setq loops (car parsed))
        (setq has-outer (va:hatch-any-outer-loop-p loops))
        (if loops
          (progn
            (setq records nil)
            (foreach loop loops
              (setq regions (va:regions-from-hatch-loop loop))
              (if regions
                (foreach reg regions
                  (setq regen (va:vla-ename reg))
                  (setq bbox (if regen (va:ename-bbox regen '(0.0 0.0 0.0)) (va:hatch-loop-bbox loop)))
                  (setq area (va:region-area reg))
                  (if (and bbox (va:region-valid-p reg))
                    (setq records (cons (list reg bbox area (va:hatch-loop-outer-p loop)) records))
                    (progn
                      (va:delete-vla-object reg)
                      (setq *va-unsupported* (1+ *va-unsupported*))
                    )
                  )
                )
                (setq *va-unsupported* (1+ *va-unsupported*))
              )
            )
            (setq outers nil)
            (setq inners nil)
            (foreach rec records
              (if
                (if has-outer
                  (nth 3 rec)
                  (not (va:hatch-loop-record-contained-p rec records))
                )
                (setq outers (cons rec outers))
                (setq inners (cons rec inners))
              )
            )
            (foreach rec outers
              (va:hatch-subtract-inner-loops rec inners)
              (if (va:region-valid-p (car rec))
                (setq out (cons (list (car rec) (cadr rec) (nth 2 rec) en) out))
                (progn
                  (va:delete-vla-object (car rec))
                  (setq *va-unsupported* (1+ *va-unsupported*))
                )
              )
            )
            (foreach rec inners
              (va:delete-vla-object (car rec))
            )
          )
          (setq *va-unsupported* (1+ *va-unsupported*))
        )
      )
    )
  )
  (reverse out)
)

(defun va:curve-count (sweep / n)
  (setq n (va:ceil (/ (abs sweep) *va-curve-angle-step*)))
  (if (< n 1) 1 n)
)

(defun va:xf-angle-sweep (xf a1 a2 / orient wa1 wa2)
  (setq orient (va:xf-orientation xf))
  (setq wa1 (va:xf-angle xf a1))
  (setq wa2 (va:xf-angle xf a2))
  (if (> (* (- a2 a1) orient) 0.0)
    (list wa1 (va:angle-span wa1 wa2))
    (list wa1 (- (va:angle-span wa2 wa1)))
  )
)

(defun va:arc-meta (center radius a1 a2 xf kind id srcstart srcsweep / scale wc wr sample source)
  (setq scale (va:xf-uniform-scale xf))
  (if scale
    (progn
      (setq wc (va:xf-point xf center))
      (setq wr (* (abs radius) scale))
      (setq sample (va:xf-angle-sweep xf a1 a2))
      (setq source (va:xf-angle-sweep xf srcstart (+ srcstart srcsweep)))
      (list "ARC" id kind wc wr (car sample) (cadr sample) (car source) (cadr source))
    )
    nil
  )
)

(defun va:arc-sample-to-segments (center radius start sweep xf props kind / out n i p1 p2 q1 q2 a1 a2 id meta)
  (setq out nil)
  (if (and center radius (> (abs radius) *va-tol*) (> (abs sweep) 1e-10))
    (progn
      (setq id (va:new-source-id))
      (setq n (va:curve-count sweep))
      (setq i 0)
      (while (< i n)
        (setq a1 (+ start (* sweep (/ (float i) n))))
        (setq a2 (+ start (* sweep (/ (float (1+ i)) n))))
        (setq p1 (va:polar2 center a1 radius))
        (setq p2 (va:polar2 center a2 radius))
        (setq q1 (va:xf-point xf p1))
        (setq q2 (va:xf-point xf p2))
        (setq meta (va:arc-meta center radius a1 a2 xf kind id start sweep))
        (if (> (va:dist q1 q2) *va-tol*)
          (setq out (cons (list q1 q2 props meta) out))
        )
        (setq i (1+ i))
      )
    )
  )
  out
)

(defun va:ellipse-point (center major ratio param / minor)
  (setq minor (list (* (- (cadr major)) ratio) (* (car major) ratio) 0.0))
  (va:v+
    center
    (va:v+
      (va:v* (cos param) major)
      (va:v* (sin param) minor)
    )
  )
)

(defun va:ellipse-to-segments (ed xf props / center major ratio start end sweep out n i p1 p2 t1 t2)
  (setq center (va:pt3 (cdr (assoc 10 ed))))
  (setq major (va:pt3 (cdr (assoc 11 ed))))
  (setq ratio (if (assoc 40 ed) (cdr (assoc 40 ed)) 1.0))
  (setq start (if (assoc 41 ed) (cdr (assoc 41 ed)) 0.0))
  (setq end (if (assoc 42 ed) (cdr (assoc 42 ed)) (* 2.0 pi)))
  (setq sweep (va:angle-span start end))
  (if (< sweep 1e-8) (setq sweep (* 2.0 pi)))
  (setq out nil)
  (if (and (> (va:len major) *va-tol*) (> ratio *va-tol*))
    (progn
      (setq n (va:curve-count sweep))
      (setq i 0)
      (while (< i n)
        (setq t1 (+ start (* sweep (/ (float i) n))))
        (setq t2 (+ start (* sweep (/ (float (1+ i)) n))))
        (setq p1 (va:ellipse-point center major ratio t1))
        (setq p2 (va:ellipse-point center major ratio t2))
        (setq out (append (va:line-to-segment p1 p2 xf props) out))
        (setq i (1+ i))
      )
    )
  )
  out
)

(defun va:bulge-to-segments (p1 p2 bulge xf props / chord theta radius mid dir left h center start)
  (setq p1 (va:pt3 p1))
  (setq p2 (va:pt3 p2))
  (setq chord (va:dist p1 p2))
  (cond
    ((<= chord *va-tol*) nil)
    ((<= (abs bulge) *va-tol*) (va:line-to-segment p1 p2 xf props))
    (T
      (setq theta (* 4.0 (atan bulge)))
      (setq radius (/ chord (* 2.0 (sin (/ (abs theta) 2.0)))))
      (setq mid (va:pt-at p1 p2 0.5))
      (setq dir (va:v- p2 p1))
      (setq left (list (/ (- (cadr dir)) chord) (/ (car dir) chord) 0.0))
      (setq h (* radius (cos (/ (abs theta) 2.0))))
      (setq center (va:v+ mid (va:v* (if (minusp bulge) (- h) h) left)))
      (setq start (angle center p1))
      (va:arc-sample-to-segments center radius start theta xf props "ARC")
    )
  )
)

(defun va:verts-to-segments (verts closed xf props / out n limit i a b bulge)
  (setq out nil)
  (setq n (length verts))
  (if (>= n 2)
    (progn
      (setq limit (if closed n (1- n)))
      (setq i 0)
      (while (< i limit)
        (setq a (nth i verts))
        (setq b (nth (rem (1+ i) n) verts))
        (setq bulge (cadr a))
        (setq out (append (va:bulge-to-segments (car a) (car b) bulge xf props) out))
        (setq i (1+ i))
      )
    )
  )
  out
)

(defun va:next-main-entity (en / ed typ nx nxed)
  (setq ed (entget en))
  (setq typ (cdr (assoc 0 ed)))
  (if (= typ "POLYLINE")
    (progn
      (setq nx (entnext en))
      (while (and nx (/= (cdr (assoc 0 (entget nx))) "SEQEND"))
        (setq nx (entnext nx))
      )
      (if nx (entnext nx) nil)
    )
    (entnext en)
  )
)

(defun va:block-to-segments (name xf depth / out btr en ed typ)
  (setq out nil)
  (if (< depth *va-max-block-depth*)
    (progn
      (setq btr (tblobjname "BLOCK" name))
      (if btr
        (progn
          (setq en (entnext btr))
          (while en
            (setq ed (entget en))
            (setq typ (cdr (assoc 0 ed)))
            (if (= typ "ENDBLK")
              (setq en nil)
              (progn
                (setq out (append (va:entity-to-segments en xf (1+ depth)) out))
                (setq en (va:next-main-entity en))
              )
            )
          )
        )
        (setq *va-unsupported* (1+ *va-unsupported*))
      )
    )
    (setq *va-unsupported* (1+ *va-unsupported*))
  )
  out
)

(defun va:face-to-segments (ed xf props / p1 p2 p3 p4 out)
  (setq p1 (cdr (assoc 10 ed)))
  (setq p2 (cdr (assoc 11 ed)))
  (setq p3 (cdr (assoc 12 ed)))
  (setq p4 (if (assoc 13 ed) (cdr (assoc 13 ed)) p3))
  (setq out nil)
  (if (and p1 p2) (setq out (append (va:line-to-segment p1 p2 xf props) out)))
  (if (and p2 p3) (setq out (append (va:line-to-segment p2 p3 xf props) out)))
  (if (and p3 p4 (> (va:dist p3 p4) *va-tol*))
    (setq out (append (va:line-to-segment p3 p4 xf props) out))
  )
  (if (and p4 p1) (setq out (append (va:line-to-segment p4 p1 xf props) out)))
  out
)

(defun va:entity-to-segments (en xf depth / ed typ props p1 p2 flags closed center radius start end sweep childxf name)
  (setq ed (entget en))
  (setq typ (cdr (assoc 0 ed)))
  (setq props (va:keep-props ed))
  (cond
    ((= typ "LINE")
      (setq p1 (cdr (assoc 10 ed)))
      (setq p2 (cdr (assoc 11 ed)))
      (va:line-to-segment p1 p2 xf props)
    )
    ((= typ "LWPOLYLINE")
      (setq flags (if (assoc 70 ed) (cdr (assoc 70 ed)) 0))
      (setq closed (va:flag-set-p flags 1))
      (va:verts-to-segments (va:lw-vertices ed) closed xf props)
    )
    ((= typ "POLYLINE")
      (setq flags (if (assoc 70 ed) (cdr (assoc 70 ed)) 0))
      (setq closed (va:flag-set-p flags 1))
      (va:verts-to-segments (va:poly-vertices en) closed xf props)
    )
    ((= typ "ARC")
      (setq center (va:pt3 (cdr (assoc 10 ed))))
      (setq radius (cdr (assoc 40 ed)))
      (setq start (cdr (assoc 50 ed)))
      (setq end (cdr (assoc 51 ed)))
      (setq sweep (va:angle-span start end))
      (va:arc-sample-to-segments center radius start sweep xf props "ARC")
    )
    ((= typ "CIRCLE")
      (setq center (va:pt3 (cdr (assoc 10 ed))))
      (setq radius (cdr (assoc 40 ed)))
      (va:arc-sample-to-segments center radius 0.0 (* 2.0 pi) xf props "CIRCLE")
    )
    ((= typ "ELLIPSE")
      (va:ellipse-to-segments ed xf props)
    )
    ((= typ "SPLINE")
      (va:curve-entity-to-segments en xf props)
    )
    ((= typ "HATCH")
      nil
    )
    ((or (= typ "SOLID") (= typ "TRACE") (= typ "3DFACE"))
      (va:face-to-segments ed xf props)
    )
    ((= typ "INSERT")
      (setq name (cdr (assoc 2 ed)))
      (setq childxf (va:xf-compose xf (va:insert-xf ed)))
      (va:block-to-segments name childxf depth)
    )
    ((= typ "DIMENSION")
      (setq name (cdr (assoc 2 ed)))
      (if name
        (va:block-to-segments name xf depth)
        (progn
          (setq *va-unsupported* (1+ *va-unsupported*))
          nil
        )
      )
    )
    (T
      (setq *va-unsupported* (1+ *va-unsupported*))
      nil
    )
  )
)

(defun va:extract-segments (ss delta / out en)
  (setq out nil)
  (foreach en (va:ss->list ss)
    (setq out (append (va:entity-to-segments en (va:xf-identity (car delta) (cadr delta)) 0) out))
  )
  (reverse out)
)

(defun va:floor (x / i)
  (setq i (fix x))
  (if (and (< x 0.0) (/= x i))
    (1- i)
    i
  )
)

(defun va:seg-bbox (seg / p1 p2)
  (setq p1 (car seg))
  (setq p2 (cadr seg))
  (list
    (va:min2 (car p1) (car p2))
    (va:min2 (cadr p1) (cadr p2))
    (va:max2 (car p1) (car p2))
    (va:max2 (cadr p1) (cadr p2))
  )
)

(defun va:grid-key (ix iy)
  (strcat (itoa ix) "," (itoa iy))
)

(defun va:index-add (buckets key seg / rec)
  (if (setq rec (assoc key buckets))
    (subst (cons key (cons seg (cdr rec))) rec buckets)
    (cons (list key seg) buckets)
  )
)

(defun va:cells-for-bbox (bbox cell / ix0 ix1 iy0 iy1)
  (setq ix0 (va:floor (/ (- (nth 0 bbox) *va-tol*) cell)))
  (setq iy0 (va:floor (/ (- (nth 1 bbox) *va-tol*) cell)))
  (setq ix1 (va:floor (/ (+ (nth 2 bbox) *va-tol*) cell)))
  (setq iy1 (va:floor (/ (+ (nth 3 bbox) *va-tol*) cell)))
  (list ix0 ix1 iy0 iy1)
)

(defun va:build-index (segs / bbox diag cell buckets seg cells ix iy)
  (setq bbox (va:segments-bbox segs))
  (if bbox
    (progn
      (setq diag (va:dist (car bbox) (cadr bbox)))
      (setq cell (va:max2 (* *va-tol* 100.0) (/ diag 80.0)))
      (if (<= cell *va-tol*) (setq cell 1.0))
      (setq buckets nil)
      (foreach seg segs
        (setq cells (va:cells-for-bbox (va:seg-bbox seg) cell))
        (setq ix (nth 0 cells))
        (while (<= ix (nth 1 cells))
          (setq iy (nth 2 cells))
          (while (<= iy (nth 3 cells))
            (setq buckets (va:index-add buckets (va:grid-key ix iy) seg))
            (setq iy (1+ iy))
          )
          (setq ix (1+ ix))
        )
      )
      (list cell buckets)
    )
    nil
  )
)

(defun va:index-candidates (index seg / cell buckets cells ix iy rec out item)
  (if index
    (progn
      (setq cell (car index))
      (setq buckets (cadr index))
      (setq cells (va:cells-for-bbox (va:seg-bbox seg) cell))
      (setq out nil)
      (setq ix (nth 0 cells))
      (while (<= ix (nth 1 cells))
        (setq iy (nth 2 cells))
        (while (<= iy (nth 3 cells))
          (if (setq rec (assoc (va:grid-key ix iy) buckets))
            (foreach item (cdr rec)
              (if (not (member item out))
                (setq out (cons item out))
              )
            )
          )
          (setq iy (1+ iy))
        )
        (setq ix (1+ ix))
      )
      out
    )
    nil
  )
)

(defun va:bbox-overlap-p (a b / a1 a2 b1 b2 aminx amaxx aminy amaxy bminx bmaxx bminy bmaxy tol)
  (setq a1 (car a) a2 (cadr a) b1 (car b) b2 (cadr b) tol *va-tol*)
  (setq aminx (- (va:min2 (car a1) (car a2)) tol))
  (setq amaxx (+ (va:max2 (car a1) (car a2)) tol))
  (setq aminy (- (va:min2 (cadr a1) (cadr a2)) tol))
  (setq amaxy (+ (va:max2 (cadr a1) (cadr a2)) tol))
  (setq bminx (- (va:min2 (car b1) (car b2)) tol))
  (setq bmaxx (+ (va:max2 (car b1) (car b2)) tol))
  (setq bminy (- (va:min2 (cadr b1) (cadr b2)) tol))
  (setq bmaxy (+ (va:max2 (cadr b1) (cadr b2)) tol))
  (and (<= aminx bmaxx) (<= bminx amaxx) (<= aminy bmaxy) (<= bminy amaxy))
)

(defun va:overlap-interval (seg other / a1 a2 b1 b2 da db la lb den par col1 col2 t1 t2 lo hi)
  (setq a1 (car seg) a2 (cadr seg) b1 (car other) b2 (cadr other))
  (setq da (va:v- a2 a1) db (va:v- b2 b1))
  (setq la (va:len da) lb (va:len db))
  (if (and (> la *va-tol*) (> lb *va-tol*) (va:bbox-overlap-p seg other))
    (progn
      (setq par (abs (va:cross2 da db)))
      (if (<= par (* *va-tol* la lb))
        (progn
          (setq col1 (/ (abs (va:cross2 da (va:v- b1 a1))) la))
          (setq col2 (/ (abs (va:cross2 da (va:v- b2 a1))) la))
          (if (and (<= col1 *va-tol*) (<= col2 *va-tol*))
            (progn
              (setq den (va:len2 da))
              (setq t1 (/ (va:dot (va:v- b1 a1) da) den))
              (setq t2 (/ (va:dot (va:v- b2 a1) da) den))
              (setq lo (va:max2 0.0 (va:min2 t1 t2)))
              (setq hi (va:min2 1.0 (va:max2 t1 t2)))
              (if (> (va:dist (va:pt-at a1 a2 lo) (va:pt-at a1 a2 hi)) *va-tol*)
                (list lo hi)
                nil
              )
            )
          )
        )
      )
    )
  )
)

(defun va:add-param (tt lst / eps)
  (setq eps 1e-8)
  (if (not (vl-some '(lambda (x) (< (abs (- x tt)) eps)) lst))
    (cons tt lst)
    lst
  )
)

(defun va:mid-common-p (mid intervals)
  (vl-some
    '(lambda (iv) (and (>= mid (- (car iv) 1e-8)) (<= mid (+ (cadr iv) 1e-8))))
    intervals
  )
)

(defun va:classify-segment (seg others index / params intervals ov params2 pieces i a b mid p1 p2 common candidates)
  (setq params '(0.0 1.0))
  (setq intervals nil)
  (setq candidates (if index (va:index-candidates index seg) others))
  (foreach other candidates
    (setq ov (va:overlap-interval seg other))
    (if ov
      (progn
        (setq intervals (cons ov intervals))
        (setq params (va:add-param (car ov) params))
        (setq params (va:add-param (cadr ov) params))
      )
    )
  )
  (setq params2 (vl-sort params '<))
  (setq pieces nil i 0)
  (while (< i (1- (length params2)))
    (setq a (nth i params2))
    (setq b (nth (1+ i) params2))
    (if (> (va:dist (va:pt-at (car seg) (cadr seg) a) (va:pt-at (car seg) (cadr seg) b)) *va-tol*)
      (progn
        (setq mid (/ (+ a b) 2.0))
        (setq p1 (va:pt-at (car seg) (cadr seg) a))
        (setq p2 (va:pt-at (car seg) (cadr seg) b))
        (setq common (if (va:mid-common-p mid intervals) T nil))
        (setq pieces (cons (list p1 p2 common (caddr seg) (cadddr seg) a b) pieces))
      )
    )
    (setq i (1+ i))
  )
  (reverse pieces)
)

(defun va:curve-segment-p (seg / meta)
  (setq meta (cadddr seg))
  (if (and meta (= (car meta) "ARC")) T nil)
)

(defun va:source-id (seg / meta)
  (setq meta (cadddr seg))
  (if meta (cadr meta) nil)
)

(defun va:source-kind (seg / meta)
  (setq meta (cadddr seg))
  (if meta (nth 2 meta) nil)
)

(defun va:source-all-state-p (segs others index id want-common / cached ok any seg piece)
  (setq cached (va:source-state-cache-get id want-common))
  (if cached
    (= cached "YES")
    (progn
      (setq ok T)
      (setq any nil)
      (foreach seg segs
        (if (= (va:source-id seg) id)
          (progn
            (setq any T)
            (foreach piece (va:classify-segment seg others index)
              (if (not (eq (if (caddr piece) T nil) want-common))
                (setq ok nil)
              )
            )
          )
        )
      )
      (setq ok (and any ok))
      (va:source-state-cache-put id want-common (if ok "YES" "NO"))
      ok
    )
  )
)

(defun va:draw-whole-source (seg props / meta center radius start sweep)
  (setq meta (cadddr seg))
  (setq center (nth 3 meta))
  (setq radius (nth 4 meta))
  (if (= (nth 2 meta) "CIRCLE")
    (va:make-circle center radius props)
    (progn
      (setq start (nth 7 meta))
      (setq sweep (nth 8 meta))
      (if (>= sweep 0.0)
        (va:make-arc center radius start (+ start sweep) props)
        (va:make-arc center radius (+ start sweep) start props)
      )
    )
  )
)

(defun va:draw-existing (segs proposed proposed-index / seg piece props)
  (foreach seg segs
    (cond
      ((and (va:curve-segment-p seg) (va:source-drawn-p (va:source-id seg)))
        nil
      )
      ((and (va:curve-segment-p seg) (va:source-all-state-p segs proposed proposed-index (va:source-id seg) T))
        (va:draw-whole-source-with-hatch-layer seg (va:props-on-layer (caddr seg) *va-common-layer*) *va-hatch-common-layer*)
        (va:mark-source-drawn (va:source-id seg))
        (setq *va-common-drawn* (1+ *va-common-drawn*))
      )
      ((and (va:curve-segment-p seg) (va:source-all-state-p segs proposed proposed-index (va:source-id seg) nil))
        (va:draw-whole-source-with-hatch-layer seg (va:props-with-color (caddr seg) *va-yellow-layer* 2) *va-yellow-layer*)
        (va:mark-source-drawn (va:source-id seg))
        (setq *va-unique-drawn* (1+ *va-unique-drawn*))
      )
      (T
        (foreach piece (va:classify-segment seg proposed proposed-index)
          (setq props (cadddr piece))
          (if (caddr piece)
            (progn
              (va:draw-piece-with-hatch-layer piece (va:props-on-layer props *va-common-layer*) *va-hatch-common-layer*)
              (setq *va-common-drawn* (1+ *va-common-drawn*))
            )
            (progn
              (va:draw-piece-with-hatch-layer piece (va:props-with-color props *va-yellow-layer* 2) *va-yellow-layer*)
              (setq *va-unique-drawn* (1+ *va-unique-drawn*))
            )
          )
        )
      )
    )
  )
)

(defun va:draw-proposed-unique (segs existing existing-index / seg piece props)
  (foreach seg segs
    (cond
      ((and (va:curve-segment-p seg) (va:source-drawn-p (va:source-id seg)))
        nil
      )
      ((and (va:curve-segment-p seg) (va:source-all-state-p segs existing existing-index (va:source-id seg) nil))
        (va:draw-whole-source-with-hatch-layer seg (va:props-with-color (caddr seg) *va-red-layer* 1) *va-red-layer*)
        (va:mark-source-drawn (va:source-id seg))
        (setq *va-unique-drawn* (1+ *va-unique-drawn*))
      )
      (T
        (foreach piece (va:classify-segment seg existing existing-index)
          (if (not (caddr piece))
            (progn
              (setq props (cadddr piece))
              (va:draw-piece-with-hatch-layer piece (va:props-with-color props *va-red-layer* 1) *va-red-layer*)
              (setq *va-unique-drawn* (1+ *va-unique-drawn*))
            )
          )
        )
      )
    )
  )
)

(defun va:bbox-size (bbox / p1 p2)
  (setq p1 (car bbox))
  (setq p2 (cadr bbox))
  (list
    (abs (- (car p2) (car p1)))
    (abs (- (cadr p2) (cadr p1)))
  )
)

(defun va:bbox-area2d (bbox / size)
  (setq size (va:bbox-size bbox))
  (* (car size) (cadr size))
)

(defun va:bbox-overlap-area (bbox1 bbox2 / p11 p12 p21 p22 minx miny maxx maxy)
  (setq p11 (car bbox1))
  (setq p12 (cadr bbox1))
  (setq p21 (car bbox2))
  (setq p22 (cadr bbox2))
  (setq minx (va:max2 (car p11) (car p21)))
  (setq miny (va:max2 (cadr p11) (cadr p21)))
  (setq maxx (va:min2 (car p12) (car p22)))
  (setq maxy (va:min2 (cadr p12) (cadr p22)))
  (if (and (> maxx minx) (> maxy miny))
    (* (- maxx minx) (- maxy miny))
    0.0
  )
)

(defun va:bbox-overlap-ratio (bbox1 bbox2 / inter a1 a2 base)
  (setq inter (va:bbox-overlap-area bbox1 bbox2))
  (setq a1 (va:bbox-area2d bbox1))
  (setq a2 (va:bbox-area2d bbox2))
  (setq base (va:min2 a1 a2))
  (if (> base 0.0)
    (/ inter base)
    0.0
  )
)

(defun va:bbox-close-p (bbox1 bbox2 / p11 p12 p21 p22 size1 size2 scale lim)
  (setq size1 (va:bbox-size bbox1))
  (setq size2 (va:bbox-size bbox2))
  (setq scale (va:max2 1.0 (va:max2 (va:max2 (car size1) (cadr size1)) (va:max2 (car size2) (cadr size2)))))
  (setq lim (va:max2 (* *va-tol* 10.0) (* scale 0.000001)))
  (setq p11 (car bbox1))
  (setq p12 (cadr bbox1))
  (setq p21 (car bbox2))
  (setq p22 (cadr bbox2))
  (and
    (<= (abs (- (car p11) (car p21))) lim)
    (<= (abs (- (cadr p11) (cadr p21))) lim)
    (<= (abs (- (car p12) (car p22))) lim)
    (<= (abs (- (cadr p12) (cadr p22))) lim)
  )
)

(defun va:area-close-p (area1 area2 / lim scale)
  (setq scale (va:max2 1.0 (va:max2 (abs area1) (abs area2))))
  (setq lim (va:max2 (* *va-tol* 10.0) (* scale 0.000001)))
  (<= (abs (- area1 area2)) lim)
)

(defun va:hatch-item-region (item) (car item))
(defun va:hatch-item-bbox (item) (cadr item))

(defun va:hatch-items-bbox-overlap-p (a b)
  (> (va:bbox-overlap-area (va:hatch-item-bbox a) (va:hatch-item-bbox b))
     (* *va-tol* *va-tol*)
  )
)

(defun va:set-hatch-output-props (newen layer / data)
  (setq data (entget newen))
  (setq data (va:set-dxf data 8 layer))
  (setq data (vl-remove-if '(lambda (p) (= (car p) 420)) data))
  (setq data (va:set-dxf data 62 256))
  (setq data (va:set-dxf data 370 -1))
  (entmod data)
  (entupd newen)
)

(defun va:curve-object-name (obj / result)
  (setq result (vl-catch-all-apply 'vla-get-objectname (list obj)))
  (if (vl-catch-all-error-p result) "" result)
)

(defun va:curve-sample-count (obj length spacing / name step n)
  (setq name (strcase (va:curve-object-name obj)))
  (if (= name "ACDBLINE")
    1
    (progn
      (setq step (va:max2 (* spacing 4.0) (* *va-tol* 20.0)))
      (setq n (va:ceil (/ (abs length) step)))
      (cond
        ((< n 4) 4)
        ((> n 96) 96)
        (T n)
      )
    )
  )
)

(defun va:curve-sampled-points (obj spacing / sp ep d1 d2 len n i dist p pts)
  (setq sp (vl-catch-all-apply 'vlax-curve-getStartParam (list obj)))
  (setq ep (vl-catch-all-apply 'vlax-curve-getEndParam (list obj)))
  (if (or (vl-catch-all-error-p sp) (vl-catch-all-error-p ep))
    nil
    (progn
      (setq d1 (vl-catch-all-apply 'vlax-curve-getDistAtParam (list obj sp)))
      (setq d2 (vl-catch-all-apply 'vlax-curve-getDistAtParam (list obj ep)))
      (if (or (vl-catch-all-error-p d1) (vl-catch-all-error-p d2))
        nil
        (progn
          (setq len (abs (- d2 d1)))
          (setq n (va:curve-sample-count obj len spacing))
          (setq i 0)
          (setq pts nil)
          (while (<= i n)
            (setq dist (+ d1 (* (- d2 d1) (/ (float i) n))))
            (setq p (vl-catch-all-apply 'vlax-curve-getPointAtDist (list obj dist)))
            (if (not (vl-catch-all-error-p p))
              (setq pts (cons (va:pt3 p) pts))
            )
            (setq i (1+ i))
          )
          (reverse pts)
        )
      )
    )
  )
)

(defun va:points-to-segments (pts / out p1 p2)
  (setq out nil)
  (while (and pts (cdr pts))
    (setq p1 (car pts))
    (setq p2 (cadr pts))
    (if (> (va:dist p1 p2) *va-tol*)
      (setq out (cons (list p1 p2) out))
    )
    (setq pts (cdr pts))
  )
  out
)

(defun va:boundary-line-segments (curves spacing / out curve pts)
  (setq out nil)
  (foreach curve curves
    (setq pts (va:curve-sampled-points curve spacing))
    (if pts
      (setq out (append (va:points-to-segments pts) out))
    )
  )
  out
)

(defun va:point-line-local (p angle / u v)
  (setq u (list (cos angle) (sin angle) 0.0))
  (setq v (list (- (sin angle)) (cos angle) 0.0))
  (list (va:dot p u) (va:dot p v) 0.0)
)

(defun va:point-line-world (x y angle / u v)
  (setq u (list (cos angle) (sin angle) 0.0))
  (setq v (list (- (sin angle)) (cos angle) 0.0))
  (va:v+ (va:v* x u) (va:v* y v))
)

(defun va:segments-local-bbox (segs angle / bbox seg)
  (setq bbox nil)
  (foreach seg segs
    (setq bbox (va:bbox-add-point bbox (va:point-line-local (car seg) angle)))
    (setq bbox (va:bbox-add-point bbox (va:point-line-local (cadr seg) angle)))
  )
  bbox
)

(defun va:add-scan-x (xs x / hit val)
  (setq hit nil)
  (foreach val xs
    (if (<= (abs (- val x)) (* *va-tol* 2.0))
      (setq hit T)
    )
  )
  (if hit xs (cons x xs))
)

(defun va:scanline-intersections (segs y angle / xs seg a b y1 y2 x1 x2 mn mx x)
  (setq xs nil)
  (foreach seg segs
    (setq a (va:point-line-local (car seg) angle))
    (setq b (va:point-line-local (cadr seg) angle))
    (setq x1 (car a))
    (setq y1 (cadr a))
    (setq x2 (car b))
    (setq y2 (cadr b))
    (if (> (abs (- y2 y1)) *va-tol*)
      (progn
        (setq mn (va:min2 y1 y2))
        (setq mx (va:max2 y1 y2))
        (if (and (>= y mn) (< y mx))
          (progn
            (setq x (+ x1 (* (- x2 x1) (/ (- y y1) (- y2 y1)))))
            (setq xs (va:add-scan-x xs x))
          )
        )
      )
    )
  )
  (vl-sort xs '<)
)

(defun va:make-hatch-output-line (p1 p2 layer / en obj)
  (if (> (va:dist p1 p2) *va-tol*)
    (progn
      (setq en
        (entmakex
          (list
            '(0 . "LINE")
            '(100 . "AcDbEntity")
            (cons 8 layer)
            '(62 . 256)
            '(370 . -1)
            '(100 . "AcDbLine")
            (cons 10 (va:pt3 p1))
            (cons 11 (va:pt3 p2))
          )
        )
      )
      (if en
        (progn
          (va:tag-output en)
          (setq obj (vlax-ename->vla-object en))
          (setq *va-hatch-line-output-objects* (cons obj *va-hatch-line-output-objects*))
          (setq *va-hatch-lines-drawn* (1+ *va-hatch-lines-drawn*))
          obj
        )
        nil
      )
    )
    nil
  )
)

(defun va:draw-line-fill-from-segments (segs layer angle spacing / bbox miny maxy y xs x1 x2 p1 p2 any)
  (setq bbox (va:segments-local-bbox segs angle))
  (setq any nil)
  (if (and bbox (> spacing *va-tol*))
    (progn
      (setq miny (cadr (car bbox)))
      (setq maxy (cadr (cadr bbox)))
      (setq y (* spacing (fix (/ miny spacing))))
      (while (< y miny)
        (setq y (+ y spacing))
      )
      (while (<= y maxy)
        (setq xs (va:scanline-intersections segs y angle))
        (while (and xs (cdr xs))
          (setq x1 (car xs))
          (setq x2 (cadr xs))
          (if (> (- x2 x1) *va-tol*)
            (progn
              (setq p1 (va:point-line-world x1 y angle))
              (setq p2 (va:point-line-world x2 y angle))
              (if (va:make-hatch-output-line p1 p2 layer)
                (setq any T)
              )
            )
          )
          (setq xs (cddr xs))
        )
        (setq y (+ y spacing))
      )
    )
  )
  any
)

(defun va:hatch-region-lines-output (reg layer angle / curves segs ok spacing)
  (setq spacing (va:max2 *va-hatch-line-spacing* *va-tol*))
  (setq curves (va:explode-vla-object reg))
  (if curves
    (progn
      (setq segs (va:boundary-line-segments curves spacing))
      (foreach curve curves (va:delete-vla-object curve))
      (setq ok (va:draw-line-fill-from-segments segs layer angle spacing))
      (if ok
        (setq *va-hatches-drawn* (1+ *va-hatches-drawn*))
        (setq *va-unsupported* (1+ *va-unsupported*))
      )
      ok
    )
    (progn
      (setq *va-unsupported* (1+ *va-unsupported*))
      nil
    )
  )
)

(defun va:hatch-boundary-output-try (boundary layer angle associative / hatch result arr newen)
  (if boundary
    (progn
      (setq hatch (vl-catch-all-apply 'vla-addhatch (list (va:modelspace) 0 *va-hatch-pattern* associative)))
      (if (vl-catch-all-error-p hatch)
        nil
        (progn
          (setq arr (va:object-array boundary))
          (setq result (vl-catch-all-apply 'vla-appendouterloop (list hatch arr)))
          (if (vl-catch-all-error-p result)
            (progn
              (vl-catch-all-apply 'vla-delete (list hatch))
              nil
            )
            (progn
              (setq result (vl-catch-all-apply 'vla-evaluate (list hatch)))
              (if (vl-catch-all-error-p result)
                (progn
                  (vl-catch-all-apply 'vla-delete (list hatch))
                  nil
                )
                (progn
                  (vl-catch-all-apply 'vla-put-associativehatch (list hatch :vlax-false))
                  (setq newen (va:vla-ename hatch))
                  (if newen
                    (progn
                      (va:set-hatch-output-props newen layer)
                      (va:format-hatch hatch newen angle)
                      (va:tag-output newen)
                      (vl-catch-all-apply 'vla-update (list hatch))
                      (setq *va-hatches-drawn* (1+ *va-hatches-drawn*))
                      T
                    )
                    (progn
                      (vl-catch-all-apply 'vla-delete (list hatch))
                      nil
                    )
                  )
                )
              )
            )
          )
        )
      )
    )
    nil
  )
)

(defun va:hatch-boundary-output (boundary layer angle / ok)
  (setq ok (va:hatch-boundary-output-try boundary layer angle :vlax-true))
  (if ok
    T
    (progn
      (setq ok (va:hatch-boundary-output-try boundary layer angle :vlax-false))
      (if ok
        (progn
          (setq *va-hatch-nonassoc-fallbacks* (1+ *va-hatch-nonassoc-fallbacks*))
          T
        )
        nil
      )
    )
  )
)

(defun va:curve-point (fn obj / p)
  (setq p (vl-catch-all-apply fn (list obj)))
  (if (vl-catch-all-error-p p) nil (va:pt3 p))
)

(defun va:curve-start-point (obj)
  (va:curve-point 'vlax-curve-getStartPoint obj)
)

(defun va:curve-end-point (obj)
  (va:curve-point 'vlax-curve-getEndPoint obj)
)

(defun va:curve-closed-p (obj / res)
  (setq res (vl-catch-all-apply 'vlax-curve-isClosed (list obj)))
  (if (vl-catch-all-error-p res) nil res)
)

(defun va:same-point-p (a b)
  (and a b (<= (va:dist a b) (* *va-tol* 10.0)))
)

(defun va:remove-object-once (obj lst / out removed item)
  (setq out nil)
  (setq removed nil)
  (foreach item lst
    (if (and (not removed) (eq item obj))
      (setq removed T)
      (setq out (cons item out))
    )
  )
  (reverse out)
)

(defun va:find-connectable-curve (remaining start end / found obj sp ep)
  (setq found nil)
  (foreach obj remaining
    (if (not found)
      (progn
        (setq sp (va:curve-start-point obj))
        (setq ep (va:curve-end-point obj))
        (cond
          ((va:same-point-p sp end)
            (setq found (list obj "APPEND" ep))
          )
          ((va:same-point-p ep end)
            (setq found (list obj "APPEND" sp))
          )
          ((va:same-point-p ep start)
            (setq found (list obj "PREPEND" sp))
          )
          ((va:same-point-p sp start)
            (setq found (list obj "PREPEND" ep))
          )
        )
      )
    )
  )
  found
)

(defun va:single-closed-loop-from-curves (curves / remaining loop obj start end found stopped)
  (if curves
    (progn
      (setq obj (car curves))
      (setq remaining (cdr curves))
      (setq loop (list obj))
      (if (va:curve-closed-p obj)
        (if (null remaining) loop nil)
        (progn
          (setq start (va:curve-start-point obj))
          (setq end (va:curve-end-point obj))
          (setq stopped nil)
          (while (and remaining start end (not stopped) (not (va:same-point-p start end)))
            (setq found (va:find-connectable-curve remaining start end))
            (if found
              (progn
                (setq obj (car found))
                (setq remaining (va:remove-object-once obj remaining))
                (if (= (cadr found) "APPEND")
                  (progn
                    (setq loop (append loop (list obj)))
                    (setq end (caddr found))
                  )
                  (progn
                    (setq loop (cons obj loop))
                    (setq start (caddr found))
                  )
                )
              )
              (setq stopped T)
            )
          )
          (if (and (null remaining) (va:same-point-p start end))
            loop
            nil
          )
        )
      )
    )
    nil
  )
)

(defun va:closed-loops-from-curves (curves / remaining loops loop obj start end found stopped)
  (setq remaining curves)
  (setq loops nil)
  (while remaining
    (setq obj (car remaining))
    (setq remaining (cdr remaining))
    (setq loop (list obj))
    (if (va:curve-closed-p obj)
      (setq loops (cons loop loops))
      (progn
        (setq start (va:curve-start-point obj))
        (setq end (va:curve-end-point obj))
        (setq stopped nil)
        (while (and remaining start end (not stopped) (not (va:same-point-p start end)))
          (setq found (va:find-connectable-curve remaining start end))
          (if found
            (progn
              (setq obj (car found))
              (setq remaining (va:remove-object-once obj remaining))
              (if (= (cadr found) "APPEND")
                (progn
                  (setq loop (append loop (list obj)))
                  (setq end (caddr found))
                )
                (progn
                  (setq loop (cons obj loop))
                  (setq start (caddr found))
                )
              )
            )
            (setq stopped T)
          )
        )
        (if (and start end (va:same-point-p start end))
          (setq loops (cons loop loops))
          (setq *va-contour-loops-open* (1+ *va-contour-loops-open*))
        )
      )
    )
  )
  (reverse loops)
)

(defun va:hatch-region-single-loop-output (reg layer angle / curves loop ok curve)
  (setq curves (va:explode-vla-object reg))
  (if curves
    (progn
      (setq loop (va:single-closed-loop-from-curves curves))
      (setq ok
        (if loop
          (va:hatch-boundary-output loop layer angle)
          nil
        )
      )
      (foreach curve curves (va:delete-vla-object curve))
      (if ok
        (progn
          (setq *va-hatch-curve-fallbacks* (1+ *va-hatch-curve-fallbacks*))
          T
        )
        nil
      )
    )
    nil
  )
)

(defun va:regions-from-region-boundary (reg / curves)
  (setq curves (va:explode-vla-object reg))
  (if curves
    (va:regions-from-curves curves)
    nil
  )
)

(defun va:hatch-region-output-at-place (reg layer angle split-ok / ok split any child)
  (if (and reg (va:region-valid-p reg))
    (progn
      (setq ok (va:hatch-boundary-output (list reg) layer angle))
      (if (not ok)
        (setq ok (va:hatch-region-single-loop-output reg layer angle))
      )
      (if ok
        (progn
          (va:delete-vla-object reg)
          T
        )
        (if split-ok
          (progn
            (setq split (va:regions-from-region-boundary reg))
            (va:delete-vla-object reg)
            (if split
              (progn
                (setq any nil)
                (foreach child split
                  (if (va:hatch-region-output-at-place child layer angle nil)
                    (setq any T)
                  )
                )
                any
              )
              (progn
                (setq *va-unsupported* (1+ *va-unsupported*))
                nil
              )
            )
          )
          (progn
            (va:delete-vla-object reg)
            (setq *va-unsupported* (1+ *va-unsupported*))
            nil
          )
        )
      )
    )
    (progn
      (va:delete-vla-object reg)
      nil
    )
  )
)

(defun va:hatch-region-output (reg layer angle / ok)
  (if (and reg (va:region-valid-p reg))
    (progn
      (setq *va-hatch-output-attempts* (1+ *va-hatch-output-attempts*))
      (va:move-vla-object reg *va-output-delta*)
      (setq ok
        (if (= *va-hatch-mode* "LINES")
          (progn
            (if (va:hatch-region-lines-output reg layer angle)
              (progn
                (va:delete-vla-object reg)
                T
              )
              (progn
                (va:delete-vla-object reg)
                nil
              )
            )
          )
          (va:hatch-region-output-at-place reg layer angle T)
        )
      )
      (if (not ok)
        (setq *va-hatch-output-failed* (1+ *va-hatch-output-failed*))
      )
      ok
    )
    (progn
      (va:delete-vla-object reg)
      nil
    )
  )
)

(defun va:copy-final-hatch-curve (en / obj)
  (if (and en (entget en))
    (progn
      (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list en)))
      (if (vl-catch-all-error-p obj)
        nil
        (va:copy-vla-object obj)
      )
    )
    nil
  )
)

(defun va:copy-final-hatch-curves (ens / copied obj en)
  (setq copied nil)
  (foreach en ens
    (setq obj (va:copy-final-hatch-curve en))
    (if obj (setq copied (cons obj copied)))
  )
  (reverse copied)
)

(defun va:final-hatch-angle (layer)
  (if (equal layer *va-red-layer*)
    (/ pi 2.0)
    0.0
  )
)

(defun va:note-final-contour-hatch (layer)
  (setq *va-contour-hatches-drawn* (1+ *va-contour-hatches-drawn*))
  (if (equal layer *va-hatch-common-layer*)
    (progn
      (setq *va-contour-hatches-common* (1+ *va-contour-hatches-common*))
      (setq *va-hatches-common* (1+ *va-hatches-common*))
    )
    (progn
      (setq *va-contour-hatches-unique* (1+ *va-contour-hatches-unique*))
      (setq *va-hatches-unique* (1+ *va-hatches-unique*))
    )
  )
)

(defun va:draw-final-contour-hatch-loop (loop layer / regions reg any)
  (setq any nil)
  (setq regions (va:regions-from-curves loop))
  (if regions
    (foreach reg regions
      (setq *va-hatch-output-attempts* (1+ *va-hatch-output-attempts*))
      (setq *va-contour-hatch-attempts* (1+ *va-contour-hatch-attempts*))
      (if (va:hatch-region-output-at-place reg layer (va:final-hatch-angle layer) T)
        (progn
          (va:note-final-contour-hatch layer)
          (setq any T)
        )
        (progn
          (setq *va-contour-regions-failed* (1+ *va-contour-regions-failed*))
          (setq *va-hatch-output-failed* (1+ *va-hatch-output-failed*))
        )
      )
    )
    (progn
      (setq *va-contour-hatch-attempts* (1+ *va-contour-hatch-attempts*))
      (setq *va-contour-regions-failed* (1+ *va-contour-regions-failed*))
      (setq *va-hatch-output-failed* (1+ *va-hatch-output-failed*))
    )
  )
  any
)

(defun va:draw-final-contour-hatches (/ rec layer curves loops loop curve)
  (foreach rec *va-final-hatch-curves*
    (setq layer (car rec))
    (setq curves (va:copy-final-hatch-curves (cdr rec)))
    (if curves
      (progn
        (setq loops (va:closed-loops-from-curves curves))
        (setq *va-contour-loops-found* (+ *va-contour-loops-found* (length loops)))
        (foreach loop loops
          (va:draw-final-contour-hatch-loop loop layer)
        )
        (foreach curve curves (va:delete-vla-object curve))
      )
    )
  )
)

(defun va:region-intersection-copy (a b / work cutter ok)
  (setq work (va:copy-vla-object a))
  (setq cutter (va:copy-vla-object b))
  (setq ok (and work cutter (va:region-boolean work cutter 1)))
  (if cutter (va:delete-vla-object cutter))
  (if (and ok (va:region-valid-p work))
    work
    (progn
      (va:delete-vla-object work)
      nil
    )
  )
)

(defun va:region-subtract-copy (base cutters / work cutter item any-failed)
  (setq work (va:copy-vla-object (va:hatch-item-region base)))
  (if work
    (progn
      (setq any-failed nil)
      (foreach item cutters
        (if (and (va:region-valid-p work) (va:hatch-items-bbox-overlap-p base item))
          (progn
            (setq cutter (va:copy-vla-object (va:hatch-item-region item)))
            (if cutter
              (progn
                (if (not (va:region-boolean work cutter 2))
                  (setq any-failed T)
                )
                (va:delete-vla-object cutter)
              )
              (setq any-failed T)
            )
          )
        )
      )
      (if any-failed
        (setq *va-hatch-subtract-failed* (1+ *va-hatch-subtract-failed*))
      )
      (if (va:region-valid-p work)
        work
        (progn
          (va:delete-vla-object work)
          nil
        )
      )
    )
    nil
  )
)

(defun va:delete-hatch-region-items (items / item)
  (foreach item items
    (va:delete-vla-object (va:hatch-item-region item))
  )
)

(defun va:finish-hatch-line-group ()
  (if (and (= *va-hatch-mode* "LINES") *va-hatch-line-output-objects*)
    (va:group-output-objects (reverse *va-hatch-line-output-objects*))
  )
  (setq *va-hatch-line-output-objects* nil)
)

(defun va:hatch-mode-label ()
  (cond
    ((= *va-hatch-mode* "NONE") "Sem tramas")
    ((= *va-hatch-mode* "LINES") "Linhas agrupadas")
    (T "HATCH normal")
  )
)

(defun va:draw-hatches (existing-hatches proposed-hatches / ex pr reg)
  (foreach ex existing-hatches
    (foreach pr proposed-hatches
      (if (va:hatch-items-bbox-overlap-p ex pr)
        (progn
          (setq reg (va:region-intersection-copy (va:hatch-item-region ex) (va:hatch-item-region pr)))
          (if reg
            (if (va:hatch-region-output reg *va-hatch-common-layer* 0.0)
              (setq *va-hatches-common* (1+ *va-hatches-common*))
            )
          )
        )
      )
    )
  )
  (foreach ex existing-hatches
    (setq reg (va:region-subtract-copy ex proposed-hatches))
    (if reg
      (if (va:hatch-region-output reg *va-yellow-layer* 0.0)
        (setq *va-hatches-unique* (1+ *va-hatches-unique*))
      )
    )
  )
  (foreach pr proposed-hatches
    (setq reg (va:region-subtract-copy pr existing-hatches))
    (if reg
      (if (va:hatch-region-output reg *va-red-layer* (/ pi 2.0))
        (setq *va-hatches-unique* (1+ *va-hatches-unique*))
      )
    )
  )
  (va:delete-hatch-region-items existing-hatches)
  (va:delete-hatch-region-items proposed-hatches)
  (va:finish-hatch-line-group)
)

(defun va:hatches-bbox (items / init minx miny maxx maxy bb p1 p2 item)
  (setq init nil)
  (foreach item items
    (setq bb (va:hatch-item-bbox item))
    (setq p1 (car bb))
    (setq p2 (cadr bb))
    (if (not init)
      (progn
        (setq minx (car p1) miny (cadr p1) maxx (car p2) maxy (cadr p2))
        (setq init T)
      )
      (progn
        (setq minx (va:min2 minx (car p1)))
        (setq miny (va:min2 miny (cadr p1)))
        (setq maxx (va:max2 maxx (car p2)))
        (setq maxy (va:max2 maxy (cadr p2)))
      )
    )
  )
  (if init
    (list (list minx miny 0.0) (list maxx maxy 0.0))
    nil
  )
)

(defun va:merge-bbox (a b / minx miny maxx maxy)
  (cond
    ((and a b)
      (setq minx (va:min2 (car (car a)) (car (car b))))
      (setq miny (va:min2 (cadr (car a)) (cadr (car b))))
      (setq maxx (va:max2 (car (cadr a)) (car (cadr b))))
      (setq maxy (va:max2 (cadr (cadr a)) (cadr (cadr b))))
      (list (list minx miny 0.0) (list maxx maxy 0.0))
    )
    (a a)
    (b b)
  )
)

(defun va:segments-bbox (segs / init minx miny maxx maxy p)
  (setq init nil)
  (foreach seg segs
    (foreach p (list (car seg) (cadr seg))
      (if (not init)
        (progn
          (setq minx (car p) maxx (car p) miny (cadr p) maxy (cadr p))
          (setq init T)
        )
        (progn
          (setq minx (va:min2 minx (car p)))
          (setq maxx (va:max2 maxx (car p)))
          (setq miny (va:min2 miny (cadr p)))
          (setq maxy (va:max2 maxy (cadr p)))
        )
      )
    )
  )
  (if init
    (list (list minx miny 0.0) (list maxx maxy 0.0))
    nil
  )
)

(defun va:ss-status-label (label ss)
  (if ss
    (strcat label ": " (itoa (sslength ss)) " entidades selecionadas")
    (strcat label ": por selecionar")
  )
)

(defun va:refs-status-label (aligned pex ppr)
  (cond
    (aligned "Pontos de referencia: nao necessarios")
    ((and pex ppr) "Pontos de referencia: definidos")
    (pex "Pontos de referencia: falta ponto da proposta")
    (ppr "Pontos de referencia: falta ponto da existente")
    (T "Pontos de referencia: por definir")
  )
)

(defun va:output-status-label (output-mode outpt)
  (if (= output-mode "POINT")
    (if outpt
      "Colocacao: ponto definido no Model"
      "Colocacao: ponto no Model por definir"
    )
    "Colocacao: automatica abaixo da proposta"
  )
)

(defun va:ss-bbox (ss / bbox en bb)
  (setq bbox nil)
  (foreach en (va:ss->list ss)
    (setq bb (va:ename-bbox en '(0.0 0.0 0.0)))
    (if bb
      (setq bbox (va:merge-bbox bbox bb))
    )
  )
  bbox
)

(defun va:auto-output-point-below-proposed (ex-bbox pr-bbox pex ppr / ex-min pr-min pr-max gap height refgap)
  (if (and ex-bbox pr-bbox)
    (progn
      (setq ex-min (car ex-bbox))
      (setq pr-min (car pr-bbox))
      (setq pr-max (cadr pr-bbox))
      (setq refgap
        (if (and pex ppr)
          (abs (- (cadr ppr) (cadr pex)))
          nil
        )
      )
      (setq gap
        (if (and refgap (> refgap *va-tol*))
          refgap
          (abs (- (cadr pr-min) (cadr ex-min)))
        )
      )
      (setq height (abs (- (cadr pr-max) (cadr pr-min))))
      (if (< gap *va-tol*)
        (setq gap (va:max2 height *va-tol*))
      )
      (list (car pr-min) (- (cadr pr-min) gap) 0.0)
    )
    nil
  )
)

(defun va:show-config (/ dcl-file fh dcl-id status mode tol scale spacing aligned output-mode outpt result done ss-ex ss-pr pex ppr picked p1)
  (va:set-stage "janela configuracao: preparar")
  (setq dcl-file (va:temp-file "VA_Config.dcl"))
  (setq result nil)
  (setq done nil)
  (setq mode
    (cond
      ((= *va-hatch-mode* "NONE") "NONE")
      ((= *va-hatch-mode* "LINES") "LINES")
      (T "HATCH")
    )
  )
  (setq tol *va-tol*)
  (setq scale *va-hatch-scale*)
  (setq spacing *va-hatch-line-spacing*)
  (setq aligned nil)
  (setq output-mode "AUTO")
  (setq outpt nil)
  (if (and dcl-file (setq fh (open dcl-file "w")))
    (progn
      (va:set-stage "janela configuracao: escrever DCL")
      (write-line "va_config : dialog {" fh)
      (write-line "  label = \"VA - Configuracao\";" fh)
      (write-line "  : column {" fh)
      (write-line "    : boxed_column {" fh)
      (write-line "      label = \"Comparacao\";" fh)
      (write-line "      : edit_box { key = \"tol\"; label = \"Tolerancia geometrica\"; edit_width = 12; }" fh)
      (write-line "      : toggle { key = \"aligned\"; label = \"Plantas ja sobrepostas/alinhadas\"; }" fh)
      (write-line "    }" fh)
      (write-line "    : boxed_column {" fh)
      (write-line "      label = \"Selecao\";" fh)
      (write-line "      : text { key = \"existing_status\"; width = 58; }" fh)
      (write-line "      : button { key = \"select_existing\"; label = \"Selecionar planta existente\"; width = 28; }" fh)
      (write-line "      : text { key = \"proposed_status\"; width = 58; }" fh)
      (write-line "      : button { key = \"select_proposed\"; label = \"Selecionar planta proposta\"; width = 28; }" fh)
      (write-line "      : text { key = \"refs_status\"; width = 58; }" fh)
      (write-line "      : row {" fh)
      (write-line "        : button { key = \"pick_ref_existing\"; label = \"Ponto na existente\"; width = 22; }" fh)
      (write-line "        : button { key = \"pick_ref_proposed\"; label = \"Ponto na proposta\"; width = 22; }" fh)
      (write-line "      }" fh)
      (write-line "    }" fh)
      (write-line "    : boxed_column {" fh)
      (write-line "      label = \"Tramas\";" fh)
      (write-line "      : radio_column {" fh)
      (write-line "        : radio_button { key = \"hatch_none\"; label = \"Sem tramas\"; }" fh)
      (write-line "        : radio_button { key = \"hatch_native\"; label = \"HATCH normal\"; }" fh)
      (write-line "        : radio_button { key = \"hatch_lines\"; label = \"Linhas agrupadas\"; }" fh)
      (write-line "      }" fh)
      (write-line "      : edit_box { key = \"scale\"; label = \"Escala HATCH\"; edit_width = 12; }" fh)
      (write-line "      : edit_box { key = \"spacing\"; label = \"Espacamento linhas\"; edit_width = 12; }" fh)
      (write-line "    }" fh)
      (write-line "    : boxed_column {" fh)
      (write-line "      label = \"Colocacao da planta VA\";" fh)
      (write-line "      : radio_column {" fh)
      (write-line "        : radio_button { key = \"output_auto\"; label = \"Automatica: mesma distancia abaixo da proposta\"; }" fh)
      (write-line "        : radio_button { key = \"output_point\"; label = \"Definir ponto no Model\"; }" fh)
      (write-line "      }" fh)
      (write-line "      : text { key = \"output_status\"; width = 58; }" fh)
      (write-line "      : button { key = \"pick_output\"; label = \"Escolher ponto no Model\"; width = 26; }" fh)
      (write-line "    }" fh)
      (write-line "    : boxed_column {" fh)
      (write-line "      label = \"Creditos\";" fh)
      (write-line "      : text { label = \"Desenvolvido por Pedro Domingues\"; alignment = centered; }" fh)
      (write-line "    }" fh)
      (write-line "    : row {" fh)
      (write-line "      fixed_width = true;" fh)
      (write-line "      alignment = centered;" fh)
      (write-line "      : button { key = \"accept\"; label = \"Executar\"; is_default = true; width = 14; }" fh)
      (write-line "      : button { key = \"cancel\"; label = \"Cancelar\"; is_cancel = true; width = 14; }" fh)
      (write-line "    }" fh)
      (write-line "  }" fh)
      (write-line "}" fh)
      (close fh)

      (va:set-stage "janela configuracao: carregar DCL")
      (setq dcl-id (load_dialog dcl-file))
      (while (and (not done) (numberp dcl-id) (> dcl-id 0))
        (va:set-stage "janela configuracao: abrir dialogo")
        (if (new_dialog "va_config" dcl-id)
          (progn
            (va:set-stage "janela configuracao: preencher campos")
            (va:set-tile "tol" (va:real-string tol))
            (va:set-tile "aligned" (if aligned "1" "0"))
            (cond
              ((= mode "NONE") (va:set-tile "hatch_none" "1"))
              ((= mode "LINES") (va:set-tile "hatch_lines" "1"))
              (T (va:set-tile "hatch_native" "1"))
            )
            (va:set-tile "scale" (va:real-string scale))
            (va:set-tile "spacing" (va:real-string spacing))
            (va:set-tile "existing_status" (va:ss-status-label "Existente" ss-ex))
            (va:set-tile "proposed_status" (va:ss-status-label "Proposta" ss-pr))
            (va:set-tile "refs_status" (va:refs-status-label aligned pex ppr))
            (if (= output-mode "POINT")
              (va:set-tile "output_point" "1")
              (va:set-tile "output_auto" "1")
            )
            (va:set-tile "output_status" (va:output-status-label output-mode outpt))
            (va:capture-config-tiles)
            (va:set-stage "janela configuracao: a aguardar")
            (action_tile "select_existing" "(va:capture-config-tiles) (done_dialog 2)")
            (action_tile "select_proposed" "(va:capture-config-tiles) (done_dialog 3)")
            (action_tile "pick_ref_existing" "(va:capture-config-tiles) (done_dialog 4)")
            (action_tile "pick_ref_proposed" "(va:capture-config-tiles) (done_dialog 5)")
            (action_tile "pick_output" "(va:capture-config-tiles) (done_dialog 6)")
            (action_tile "accept" "(va:capture-config-tiles) (done_dialog 1)")
            (action_tile "cancel" "(done_dialog 0)")
            (setq status (start_dialog))
            (if (member status '(1 2 3 4 5 6))
              (progn
              (setq mode *va-ui-mode*)
              (setq tol *va-ui-tol*)
              (setq scale *va-ui-hatch-scale*)
              (setq spacing *va-ui-hatch-line-spacing*)
              (if (<= tol 0.0) (setq tol 0.001))
              (if (<= scale 0.0) (setq scale 0.01))
              (if (<= spacing 0.0) (setq spacing scale))
              (setq aligned *va-ui-aligned*)
                (setq output-mode *va-ui-output-mode*)
              )
            )
            (cond
              ((= status 0)
                (setq done T)
                (setq result nil)
              )
              ((= status 1)
                (cond
                  ((not ss-ex)
                    (alert "VA\n\nSeleciona primeiro a planta existente.")
                  )
                  ((not ss-pr)
                    (alert "VA\n\nSeleciona primeiro a planta proposta.")
                  )
                  ((and (not aligned) (not (and pex ppr)))
                    (alert "VA\n\nSeleciona os pontos de referencia ou marca a opcao das plantas ja sobrepostas/alinhadas.")
                  )
                  ((and (= output-mode "POINT") (not outpt))
                    (alert "VA\n\nEscolhe o ponto no Model para colocar a planta VA ou usa a colocacao automatica.")
                  )
                  (T
                    (setq result (list mode tol aligned scale spacing ss-ex ss-pr pex ppr output-mode outpt))
                    (setq done T)
                  )
                )
              )
              ((= status 2)
                (prompt "\nSeleciona a planta EXISTENTE: ")
                (setq picked (ssget))
                (if picked (setq ss-ex picked))
              )
              ((= status 3)
                (prompt "\nSeleciona a planta PROPOSTA: ")
                (setq picked (ssget))
                (if picked (setq ss-pr picked))
              )
              ((= status 4)
                (setq aligned nil)
                (setq p1 (getpoint "\nPonto de referencia na EXISTENTE: "))
                (if p1 (setq pex p1))
              )
              ((= status 5)
                (setq aligned nil)
                (setq p1 (getpoint "\nPonto correspondente na PROPOSTA: "))
                (if p1 (setq ppr p1))
              )
              ((= status 6)
                (setq output-mode "POINT")
                (setq p1 (getpoint "\nPonto para colocar a planta VA, canto inferior esquerdo: "))
                (if p1 (setq outpt p1))
              )
              (T
                (setq done T)
                (setq result nil)
              )
            )
          )
          (setq done T)
        )
      )
      (if (and (numberp dcl-id) (> dcl-id 0))
        (unload_dialog dcl-id)
      )
      (if dcl-file (vl-file-delete dcl-file))
    )
    (alert "VA\n\nNao foi possivel criar a janela de configuracao.")
  )
  result
)

(defun va:report-health-label ()
  (cond
    ((= *va-hatch-mode* "NONE") "Concluido sem tramas")
    ((or (> *va-hatch-output-failed* 0) (> *va-hatch-subtract-failed* 0) (> *va-contour-regions-failed* 0)) "Concluido com avisos nas tramas")
    ((> *va-unsupported* 0) "Concluido com avisos")
    (T "Concluido com sucesso")
  )
)

(defun va:report-line (label value)
  (strcat label ": " value)
)

(defun va:report-count-line (label value)
  (va:report-line label (itoa value))
)

(defun va:report-fallback (deleted existing-count proposed-count drawn unique common hatch-drawn hatch-unique hatch-common unsupported)
  (alert
    (strcat
      "AutoVA by PedroDomingues\n"
      "Relatorio final\n\n"
      "RESUMO\n"
      (va:report-line "Resultado" (va:report-health-label)) "\n"
      (va:report-line "Modo de tramas" (va:hatch-mode-label)) "\n"
      (va:report-count-line "Resultados antigos apagados" deleted) "\n\n"
      "COMPARACAO\n"
      (va:report-count-line "Segmentos existentes analisados" existing-count) "\n"
      (va:report-count-line "Segmentos proposta analisados" proposed-count) "\n"
      (va:report-count-line "Trocos desenhados" drawn) "\n"
      (va:report-count-line "Trocos unicos vermelho/amarelo" unique) "\n"
      (va:report-count-line "Trocos comuns originais" common) "\n\n"
      "TRAMAS\n"
      (va:report-count-line "HATCH tentados" *va-hatch-output-attempts*) "\n"
      (va:report-count-line "HATCH criados" hatch-drawn) "\n"
      (va:report-count-line "Linhas de trama desenhadas" *va-hatch-lines-drawn*) "\n"
      (va:report-count-line "HATCH unicos vermelho/amarelo" hatch-unique) "\n"
      (va:report-count-line "HATCH comuns/preto" hatch-common) "\n"
      (va:report-count-line "Criados em modo nao associativo" *va-hatch-nonassoc-fallbacks*) "\n"
      (va:report-count-line "Criados por contorno simples" *va-hatch-curve-fallbacks*) "\n"
      (va:report-count-line "Contornos VA fechados" *va-contour-loops-found*) "\n"
      (va:report-count-line "HATCH extra por contorno VA" *va-contour-hatches-drawn*) "\n"
      (va:report-count-line "Contornos VA abertos/ignorados" *va-contour-loops-open*) "\n"
      (va:report-count-line "Contornos VA sem HATCH" *va-contour-regions-failed*) "\n"
      (va:report-count-line "HATCH por rever" *va-hatch-output-failed*) "\n"
      (va:report-count-line "Cortes bloqueados por seguranca" *va-hatch-subtract-failed*) "\n\n"
      "QUALIDADE\n"
      (va:report-count-line "Entidades/trechos nao suportados" unsupported) "\n\n"
      "Desenvolvido por Pedro Domingues"
    )
  )
)

(defun va:show-report (deleted existing-count proposed-count drawn unique common hatch-drawn hatch-unique hatch-common unsupported / dcl-file fh dcl-id)
  (va:set-stage "relatorio: preparar")
  (setq dcl-file (va:temp-file "VA_Relatorio.dcl"))
  (if (and dcl-file (setq fh (open dcl-file "w")))
    (progn
      (va:set-stage "relatorio: escrever DCL")
      (write-line "va_report : dialog {" fh)
      (write-line "  label = \"AutoVA - Relatorio final\";" fh)
      (write-line "  : column {" fh)
      (write-line "    : text { label = \"AutoVA by PedroDomingues\"; alignment = centered; }" fh)
      (write-line "    : text { label = \"Comparacao de vermelhos e amarelos\"; alignment = centered; }" fh)
      (write-line "    : spacer { height = 1; }" fh)
      (write-line "    : boxed_column {" fh)
      (write-line "      label = \"Resumo\";" fh)
      (write-line "      : text { key = \"status\"; }" fh)
      (write-line "      : text { key = \"mode\"; }" fh)
      (write-line "      : text { key = \"deleted\"; }" fh)
      (write-line "    }" fh)
      (write-line "    : boxed_column {" fh)
      (write-line "      label = \"Comparacao\";" fh)
      (write-line "      : text { key = \"existing\"; }" fh)
      (write-line "      : text { key = \"proposed\"; }" fh)
      (write-line "      : text { key = \"drawn\"; }" fh)
      (write-line "      : text { key = \"unique\"; }" fh)
      (write-line "      : text { key = \"common\"; }" fh)
      (write-line "    }" fh)
      (write-line "    : boxed_column {" fh)
      (write-line "      label = \"Tramas\";" fh)
      (write-line "      : text { key = \"hatchattempts\"; }" fh)
      (write-line "      : text { key = \"hatchdrawn\"; }" fh)
      (write-line "      : text { key = \"hatchlines\"; }" fh)
      (write-line "      : text { key = \"hatchunique\"; }" fh)
      (write-line "      : text { key = \"hatchcommon\"; }" fh)
      (write-line "      : text { key = \"nonassocfallbacks\"; }" fh)
      (write-line "      : text { key = \"curvefallbacks\"; }" fh)
      (write-line "      : text { key = \"contourloops\"; }" fh)
      (write-line "      : text { key = \"contourdrawn\"; }" fh)
      (write-line "      : text { key = \"contouropen\"; }" fh)
      (write-line "      : text { key = \"contourfailed\"; }" fh)
      (write-line "      : text { key = \"hatchfailed\"; }" fh)
      (write-line "      : text { key = \"subtractfailed\"; }" fh)
      (write-line "    }" fh)
      (write-line "    : boxed_column {" fh)
      (write-line "      label = \"Qualidade\";" fh)
      (write-line "      : text { key = \"unsupported\"; }" fh)
      (write-line "    }" fh)
      (write-line "    : spacer { height = 1; }" fh)
      (write-line "    : boxed_column {" fh)
      (write-line "      label = \"Layers usadas\";" fh)
      (write-line "      : text { label = \"Amarelo: 02.Amarelos (RGB 248,215,49)\"; }" fh)
      (write-line "      : text { label = \"Vermelho: 02.Vermelhos (red)\"; }" fh)
      (write-line "      : text { label = \"Trama comum/preta: 02.Trama (cor 252)\"; }" fh)
      (write-line "      : text { label = \"Comum: VA_COMUM_ORIGINAL\"; }" fh)
      (write-line "    }" fh)
      (write-line "    : spacer { height = 1; }" fh)
      (write-line "    : boxed_column {" fh)
      (write-line "      label = \"Creditos\";" fh)
      (write-line "      : text { label = \"Desenvolvido por Pedro Domingues\"; alignment = centered; }" fh)
      (write-line "    }" fh)
      (write-line "  }" fh)
      (write-line "  ok_only;" fh)
      (write-line "}" fh)
      (close fh)

      (va:set-stage "relatorio: carregar DCL")
      (setq dcl-id (load_dialog dcl-file))
      (if (and (numberp dcl-id) (> dcl-id 0) (new_dialog "va_report" dcl-id))
        (progn
          (va:set-stage "relatorio: preencher campos")
          (va:set-tile "status" (va:report-line "Resultado" (va:report-health-label)))
          (va:set-tile "mode" (va:report-line "Modo de tramas" (va:hatch-mode-label)))
          (va:set-tile "deleted" (va:report-count-line "Resultados antigos apagados" deleted))
          (va:set-tile "existing" (va:report-count-line "Segmentos existentes analisados" existing-count))
          (va:set-tile "proposed" (va:report-count-line "Segmentos proposta analisados" proposed-count))
          (va:set-tile "drawn" (va:report-count-line "Trocos desenhados" drawn))
          (va:set-tile "unique" (va:report-count-line "Trocos unicos vermelho/amarelo" unique))
          (va:set-tile "common" (va:report-count-line "Trocos comuns originais" common))
          (va:set-tile "hatchattempts" (va:report-count-line "HATCH tentados" *va-hatch-output-attempts*))
          (va:set-tile "hatchdrawn" (va:report-count-line "HATCH criados" hatch-drawn))
          (va:set-tile "hatchlines" (va:report-count-line "Linhas de trama desenhadas" *va-hatch-lines-drawn*))
          (va:set-tile "hatchunique" (va:report-count-line "HATCH unicos vermelho/amarelo" hatch-unique))
          (va:set-tile "hatchcommon" (va:report-count-line "HATCH comuns/preto" hatch-common))
          (va:set-tile "nonassocfallbacks" (va:report-count-line "Criados em modo nao associativo" *va-hatch-nonassoc-fallbacks*))
          (va:set-tile "curvefallbacks" (va:report-count-line "Criados por contorno simples" *va-hatch-curve-fallbacks*))
          (va:set-tile "contourloops" (va:report-count-line "Contornos VA fechados" *va-contour-loops-found*))
          (va:set-tile "contourdrawn" (va:report-count-line "HATCH extra por contorno VA" *va-contour-hatches-drawn*))
          (va:set-tile "contouropen" (va:report-count-line "Contornos VA abertos/ignorados" *va-contour-loops-open*))
          (va:set-tile "contourfailed" (va:report-count-line "Contornos VA sem HATCH" *va-contour-regions-failed*))
          (va:set-tile "hatchfailed" (va:report-count-line "HATCH por rever" *va-hatch-output-failed*))
          (va:set-tile "subtractfailed" (va:report-count-line "Cortes bloqueados por seguranca" *va-hatch-subtract-failed*))
          (va:set-tile "unsupported" (va:report-count-line "Entidades/trechos nao suportados" unsupported))
          (action_tile "accept" "(done_dialog 1)")
          (start_dialog)
          (unload_dialog dcl-id)
        )
        (progn
          (if (and (numberp dcl-id) (> dcl-id 0)) (unload_dialog dcl-id))
          (va:report-fallback deleted existing-count proposed-count drawn unique common hatch-drawn hatch-unique hatch-common unsupported)
        )
      )
      (if dcl-file (vl-file-delete dcl-file))
    )
    (va:report-fallback deleted existing-count proposed-count drawn unique common hatch-drawn hatch-unique hatch-common unsupported)
  )
)

(defun c:VA (/ *error* oldcmdecho config ss-ex ss-pr aligned pex ppr output-mode delta existing proposed existing-hatches proposed-hatches existing-index proposed-index seg-bbox hatch-bbox bbox outpt ex-layout-bbox pr-layout-bbox)
  (defun *error* (msg)
    (va:delete-temp-objects)
    (if oldcmdecho (setvar "CMDECHO" oldcmdecho))
    (if (and msg (not (member msg '("Function cancelled" "quit / exit abort"))))
      (progn
        (prompt (strcat "\nErro: " msg))
        (if (and (boundp '*va-debug-stage*) (= (type *va-debug-stage*) 'STR) (> (strlen *va-debug-stage*) 0))
          (prompt (strcat "\nFase VA: " *va-debug-stage*))
        )
      )
    )
    (princ)
  )

  (va:set-stage "inicio do comando")
  (setq oldcmdecho (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)
  (setq *va-output-delta* '(0.0 0.0 0.0))
  (setq *va-unsupported* 0 *va-drawn* 0 *va-common-drawn* 0 *va-unique-drawn* 0 *va-deleted* 0)
  (setq *va-hatches-drawn* 0 *va-hatches-common* 0 *va-hatches-unique* 0)
  (setq *va-hatch-lines-drawn* 0)
  (setq *va-hatch-output-attempts* 0 *va-hatch-output-failed* 0 *va-hatch-subtract-failed* 0)
  (setq *va-hatch-nonassoc-fallbacks* 0 *va-hatch-curve-fallbacks* 0)
  (setq *va-final-hatch-curves* nil)
  (setq *va-current-output-hatch-layer* nil)
  (setq *va-contour-hatch-attempts* 0 *va-contour-hatches-drawn* 0)
  (setq *va-contour-hatches-common* 0 *va-contour-hatches-unique* 0)
  (setq *va-contour-loops-found* 0 *va-contour-loops-open* 0 *va-contour-regions-failed* 0)
  (setq *va-source-id* 0)
  (setq *va-drawn-sources* nil)
  (setq *va-source-state-cache* nil)
  (setq *va-temp-objects* nil)
  (setq *va-hatch-line-output-objects* nil)
  (setq *va-group-id* 0)

  (va:set-stage "abrir configuracao")
  (setq config (va:show-config))
  (if config
    (progn
      (va:set-stage "ler configuracao")
      (setq *va-hatch-mode* (nth 0 config))
      (if (not (member *va-hatch-mode* '("NONE" "HATCH" "LINES")))
        (setq *va-hatch-mode* "HATCH")
      )
      (setq *va-tol* (nth 1 config))
      (setq aligned (nth 2 config))
      (setq *va-hatch-scale* (nth 3 config))
      (setq *va-hatch-line-spacing* (nth 4 config))
      (setq ss-ex (nth 5 config))
      (setq ss-pr (nth 6 config))
      (setq pex (nth 7 config))
      (setq ppr (nth 8 config))
      (setq output-mode (nth 9 config))
      (setq outpt (nth 10 config))

      (va:set-stage "apagar resultado anterior")
      (va:delete-output)

      (cond
        ((not ss-ex)
          (prompt "\nNada selecionado para a planta existente.")
        )
        ((not ss-pr)
          (prompt "\nNada selecionado para a planta proposta.")
        )
        (T
          (va:set-stage "calcular alinhamento")
          (setq delta '(0.0 0.0 0.0))
          (if (not aligned)
            (if (and pex ppr)
              (setq delta (va:v- pex ppr))
            )
          )

          (va:set-stage "preparar layers")
          (va:ensure-layer *va-yellow-layer* 2 *va-yellow-truecolor* nil)
          (va:ensure-layer *va-red-layer* 1 nil nil)
          (va:ensure-layer *va-common-layer* 7 nil nil)
          (va:ensure-layer *va-hatch-common-layer* 252 nil 0)

          (va:set-stage "extrair segmentos")
          (prompt "\nA extrair segmentos...")
          (setq existing (va:extract-segments ss-ex '(0.0 0.0 0.0)))
          (setq proposed (va:extract-segments ss-pr delta))
          (setq existing-hatches nil)
          (setq proposed-hatches nil)
          (if (not (= *va-hatch-mode* "NONE"))
            (progn
              (va:set-stage "recolher hatches")
              (prompt "\nA recolher hatches...")
              (setq existing-hatches (va:collect-hatches ss-ex '(0.0 0.0 0.0)))
              (setq proposed-hatches (va:collect-hatches ss-pr delta))
            )
          )
          (va:set-stage "criar indice espacial")
          (prompt "\nA criar indice espacial...")
          (setq existing-index (va:build-index existing))
          (setq proposed-index (va:build-index proposed))

          (setq seg-bbox (va:segments-bbox (append existing proposed)))
          (setq hatch-bbox
            (if (not (= *va-hatch-mode* "NONE"))
              (va:hatches-bbox (append existing-hatches proposed-hatches))
              nil
            )
          )
          (setq bbox (va:merge-bbox seg-bbox hatch-bbox))
          (if bbox
            (progn
              (if (= output-mode "AUTO")
                (progn
                  (va:set-stage "calcular colocacao automatica")
                  (setq ex-layout-bbox (va:ss-bbox ss-ex))
                  (setq pr-layout-bbox (va:ss-bbox ss-pr))
                  (setq outpt (va:auto-output-point-below-proposed ex-layout-bbox pr-layout-bbox pex ppr))
                )
              )
              (if outpt
                (setq *va-output-delta* (va:v- outpt (car bbox)))
              )
            )
          )

          (va:set-stage "desenhar resultados")
          (prompt "\nA comparar, cortar e desenhar a planta final...")
          (va:draw-existing existing proposed proposed-index)
          (va:draw-proposed-unique proposed existing existing-index)
          (if (not (= *va-hatch-mode* "NONE"))
            (progn
              (va:draw-hatches existing-hatches proposed-hatches)
              (if *va-contour-hatch-enabled*
                (progn
                  (va:set-stage "criar tramas por contornos VA")
                  (prompt "\nA criar tramas extra por contornos VA fechados...")
                  (va:draw-final-contour-hatches)
                )
              )
            )
          )

          (prompt
            (strcat
              "\nConcluido."
              "\nModo de tramas: " (va:hatch-mode-label)
              "\nResultados antigos apagados: " (itoa *va-deleted*)
              "\nSegmentos existentes: " (itoa (length existing))
              "\nSegmentos proposta: " (itoa (length proposed))
              "\nTrocos desenhados: " (itoa *va-drawn*)
              "\nTrocos unicos vermelho/amarelo: " (itoa *va-unique-drawn*)
              "\nTrocos comuns originais: " (itoa *va-common-drawn*)
              "\nSaidas de trama desenhadas: " (itoa *va-hatches-drawn*)
              "\nTramas unicas vermelho/amarelo: " (itoa *va-hatches-unique*)
              "\nTramas comuns/preto: " (itoa *va-hatches-common*)
              "\nLinhas de trama desenhadas: " (itoa *va-hatch-lines-drawn*)
              "\nTramas criadas em modo nao associativo: " (itoa *va-hatch-nonassoc-fallbacks*)
              "\nTramas criadas por contorno simples: " (itoa *va-hatch-curve-fallbacks*)
              "\nContornos VA fechados: " (itoa *va-contour-loops-found*)
              "\nTramas extra por contorno VA: " (itoa *va-contour-hatches-drawn*)
              "\nContornos VA abertos/ignorados: " (itoa *va-contour-loops-open*)
              "\nContornos VA sem HATCH: " (itoa *va-contour-regions-failed*)
              "\nTramas por rever: " (itoa *va-hatch-output-failed*)
              "\nCortes bloqueados por seguranca: " (itoa *va-hatch-subtract-failed*)
              "\nEntidades/trechos nao suportados: " (itoa *va-unsupported*)
            )
          )
          (va:set-stage "mostrar relatorio")
          (va:show-report
            *va-deleted*
            (length existing)
            (length proposed)
            *va-drawn*
            *va-unique-drawn*
            *va-common-drawn*
            *va-hatches-drawn*
            *va-hatches-unique*
            *va-hatches-common*
            *va-unsupported*
          )
        )
      )
    )
    (prompt "\nVA cancelado.")
  )

  (setvar "CMDECHO" oldcmdecho)
  (va:delete-temp-objects)
  (va:set-stage "")
  (princ)
)

(princ "\nAutoVA by PedroDomingues carregado. Usa o comando VA.")
(princ)
