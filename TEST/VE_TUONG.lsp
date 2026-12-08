;;; ==========================================================================
;;; VE_TUONG.lsp  -  Ve tuong theo luoi truc (AutoCAD 2021, don vi mm)
;;;   VT : nhap day tuong bien, day tuong giua -> quet chon luoi truc -> xong.
;;;        Tuong chay giua 2 giao diem truc dau-cuoi, goc va nga ba tu noi.
;;;   Quy tac (giong lenh COT):
;;;   - Tuong 220: tim tuong trung truc.
;;;   - Tuong bien: mep NGOAI tuong cach truc 110, tuong nam phia trong nha.
;;;       220 -> dung tam; 300 -> lech vao trong 40; 110 -> nam ngoai truc,
;;;       mat trong tuong trung truc.
;;;   - Tuong giua >= 220: mep cach truc 110, lech ve phia giua nha
;;;       (dong tim voi cot cung be rong ve bang COT). Tuong giua < 220: dung tam.
;;;   - Cot ve bang COT nam tren luoi duoc khoet ra: net tuong dung o mep cot.
;;;   Gap cot (cot ve bang COT, block cot co san tren layer cot / ten cot*, C22x22..)
;;;   thi tuong tu cat va bit 2 dau o mep cot. Moi doan tuong la 1 POLYLINE KIN
;;;   tren layer "TUONG" (mau 4, nhu 2 ban ve mau) -> hatch vat lieu de dang.
;;;   Lenh VC (CUA_TUONG.lsp) tu pha polyline ra LINE khi cat cua.
;;; ==========================================================================
(vl-load-com)

(setq *vt-layer* "TUONG")
(setq *vt-color* 4)
(setq *vt-bien*  110.0)
(if (not *vt-tb*) (setq *vt-tb* 220.0))   ; day tuong bien
(if (not *vt-tg*) (setq *vt-tg* 220.0))   ; day tuong giua

;;; ---- vector ----------------------------------------------------------------
(defun vt:dot (a b) (+ (* (car a) (car b)) (* (cadr a) (cadr b))))
(defun vt:cross (a b) (- (* (car a) (cadr b)) (* (cadr a) (car b))))
(defun vt:add (a b) (list (+ (car a) (car b)) (+ (cadr a) (cadr b))))
(defun vt:sub (a b) (list (- (car a) (car b)) (- (cadr a) (cadr b))))
(defun vt:mul (v k) (list (* (car v) k) (* (cadr v) k)))
(defun vt:unit (v / l) (setq l (sqrt (vt:dot v v))) (list (/ (car v) l) (/ (cadr v) l)))
(defun vt:fmt (x) (rtos x 2 0))
(defun vt:doc () (vla-get-ActiveDocument (vlax-get-acad-object)))
(defun vt:ms () (vla-get-ModelSpace (vt:doc)))

;;; ---- undo / loi --------------------------------------------------------------
(defun vt:err (msg)
  (vla-EndUndoMark (vt:doc))
  (if (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*EXIT*"))
    (princ (strcat "\nLoi: " msg)))
  (setq *error* vt:olderr)
  (princ)
)
(defun vt:begin ()
  (setq vt:olderr *error* *error* vt:err)
  (vla-StartUndoMark (vt:doc))
  (if (not (tblsearch "LAYER" *vt-layer*))
    (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
                   '(100 . "AcDbLayerTableRecord") (cons 2 *vt-layer*) '(70 . 0)
                   (cons 62 *vt-color*) '(6 . "Continuous"))))
)
(defun vt:end ()
  (vla-EndUndoMark (vt:doc))
  (setq *error* vt:olderr)
  (princ)
)

;;; ---- nhap day tuong ------------------------------------------------------------
(defun vt:hoi (msg def / v)
  (initget 6)
  (setq v (getreal (strcat msg " <" (vt:fmt def) ">: ")))
  (if v v def)
)

;;; ---- loc net truc (giong VE_COT) ---------------------------------------------
(defun vt:la-truc (e / d lay lt)
  (setq d (entget e) lay (strcase (cdr (assoc 8 d))) lt (cdr (assoc 6 d)))
  (if (or (null lt) (= (strcase lt) "BYLAYER"))
    (setq lt (cdr (assoc 6 (tblsearch "LAYER" lay)))))
  (or (wcmatch lay "TAM,*TRUC*,*AXIS*,*GRID*,*LUOI*")
      (and lt (wcmatch (strcase lt) "*CENTER*,*DASHDOT*,*TRUC*")))
)
(defun vt:loc-truc (ss / i e lst out)
  (setq i 0)
  (repeat (sslength ss)
    (setq e (ssname ss i) i (1+ i) lst (cons e lst))
    (if (vt:la-truc e) (setq out (cons e out))))
  (if out out lst)
)

;;; ---- phan tich truc -------------------------------------------------------------
;; truc: (obj p u nv)   nv = phap tuyen huong +X/+Y
(defun vt:truc (obj / p u nv)
  (setq p (vlax-curve-getStartPoint obj)
        u (vt:unit (vlax-curve-getFirstDeriv obj (vlax-curve-getStartParam obj)))
        nv (list (- (cadr u)) (car u)))
  (if (< (+ (car nv) (cadr nv)) 0) (setq nv (vt:mul nv -1.0)))
  (list obj (list (car p) (cadr p)) u nv)
)
(defun vt:tam (lst / s m)
  (setq s '(0.0 0.0))
  (foreach a lst
    (setq m (vlax-curve-getPointAtDist (car a)
              (/ (vlax-curve-getDistAtParam (car a) (vlax-curve-getEndParam (car a))) 2.0)))
    (setq s (vt:add s (list (car m) (cadr m)))))
  (vt:mul s (/ 1.0 (length lst)))
)
;; -> (huong-lech bien-p)
(defun vt:huong (a lst ctr / offs o nv)
  (setq nv (cadddr a))
  (foreach b lst
    (if (and (not (eq (car a) (car b)))
             (< (abs (vt:cross (caddr a) (caddr b))) 1e-6))
      (progn
        (setq o (vt:dot (vt:sub (cadr b) (cadr a)) nv))
        (if (> (abs o) 1.0) (setq offs (cons o offs))))))
  (cond
    ((null offs) (list nv T))                                  ; 1 truc: coi la bien
    ((vl-every '(lambda (x) (> x 0)) offs) (list nv T))
    ((vl-every '(lambda (x) (< x 0)) offs) (list (vt:mul nv -1.0) T))
    ((< (vt:dot (vt:sub ctr (cadr a)) nv) -1.0) (list (vt:mul nv -1.0) nil))
    (T (list nv nil))
  )
)
;; day tuong va do lech tim (theo huong lech) cua truc
(defun vt:thk (bien) (if bien *vt-tb* *vt-tg*))
(defun vt:lech (t0 bien)
  (if (or bien (>= t0 219.9)) (- (/ t0 2.0) *vt-bien*) 0.0)
)

;;; ---- region ----------------------------------------------------------------------
(defun vt:rect-region (pts / pl arr r)
  (setq pl (vlax-invoke (vt:ms) 'AddLightWeightPolyline
             (apply 'append (mapcar '(lambda (q) (list (car q) (cadr q))) pts))))
  (vla-put-Closed pl :vlax-true)
  (setq arr (vlax-make-safearray vlax-vbObject '(0 . 0)))
  (vlax-safearray-fill arr (list pl))
  (setq r (vl-catch-all-apply 'vla-AddRegion (list (vt:ms) arr)))
  (vla-Delete pl)
  (if (vl-catch-all-error-p r) nil (car (vlax-safearray->list (vlax-variant-value r))))
)

;; pha region ra net; region nhieu manh thi pha ra region con roi pha tiep
(defun vt:pha (rg / ex out)
  (setq ex (vl-catch-all-apply 'vlax-invoke (list rg 'Explode)))
  (if (vl-catch-all-error-p ex)
    (progn (princ (strcat "\nLoi pha region: " (vl-catch-all-error-message ex))) nil)
    (progn
      (vla-Delete rg)
      (foreach o ex
        (if (= (vla-get-ObjectName o) "AcDbRegion")
          (setq out (append (vt:pha o) out))
          (progn (vla-put-Layer o *vt-layer*) (setq out (cons o out)))))
      out))
)

;; 4 goc cot (INSERT ve bang COT) tu block: hinh x 0..B, y -H..0
(defun vt:goc-cot (e / d ip a ex ey xd b h)
  (setq d (entget e '("VECOT"))
        xd (cdr (assoc "VECOT" (cdr (assoc -3 d))))
        b (cdr (assoc 1040 xd))
        h (cdr (assoc 1040 (cdr (member (assoc 1040 xd) xd))))
        ip (cdr (assoc 10 d)) a (cdr (assoc 50 d))
        ex (list (cos a) (sin a)) ey (list (- (sin a)) (cos a)))
  (if (and b h)
    (mapcar '(lambda (s) (vt:add ip (vt:add (vt:mul ex (* (car s) b)) (vt:mul ey (* (cadr s) h)))))
            '((0 0) (1 0) (1 -1) (0 -1))))
)

;; khung bao (WCS) cua 1 doi tuong -> 4 goc
(defun vt:bbox (e / o a b r)
  (setq o (vlax-ename->vla-object e)
        r (vl-catch-all-apply 'vla-GetBoundingBox (list o 'a 'b)))
  (if (not (vl-catch-all-error-p r))
    (progn
      (setq a (vlax-safearray->list a) b (vlax-safearray->list b))
      (list (list (car a) (cadr a)) (list (car b) (cadr a))
            (list (car b) (cadr b)) (list (car a) (cadr b)))))
)
;; tat ca cot nam tai giao diem truc: cot ve bang COT, block cot co san
;; (layer cot, ten cot*, C##x##) va polyline kin tren layer cot
;; -> list cac danh sach 4 goc
(defun vt:cac-cot (pts / lst ss i e c bb out)
  (foreach f (list '((-3 ("VECOT")))
                   '((0 . "INSERT,LWPOLYLINE") (8 . "cot"))
                   '((0 . "INSERT") (2 . "cot*,C##x##,C#x#")))
    (if (setq ss (ssget "_X" f))
      (progn
        (setq i 0)
        (repeat (sslength ss)
          (setq e (ssname ss i) i (1+ i))
          (if (not (member e lst)) (setq lst (cons e lst)))))))
  (foreach e lst
    (setq c (if (assoc -3 (entget e '("VECOT"))) (vt:goc-cot e))
          bb (vt:bbox e))
    (if (and bb
             (or (= (cdr (assoc 0 (entget e))) "INSERT")
                 (= 1 (logand 1 (cdr (assoc 70 (entget e))))))
             (vl-some '(lambda (q) (and (<= (- (car (car bb)) 5.0) (car q) (+ (car (caddr bb)) 5.0))
                                        (<= (- (cadr (car bb)) 5.0) (cadr q) (+ (cadr (caddr bb)) 5.0))))
                      pts))
      (setq out (cons (if c c bb) out))))
  out
)

;; noi cac LINE (vla) thanh vong kin -> LWPOLYLINE layer tuong; xoa LINE
(defun vt:noi-vong (objs / segs s loop cur st found n pl lst i a b)
  (foreach o objs
    (if (= (vla-get-ObjectName o) "AcDbLine")
      (setq segs (cons (list (vlax-get o 'StartPoint) (vlax-get o 'EndPoint)) segs))))
  (setq n 0)
  (while segs
    (setq s (car segs) segs (cdr segs)
          st (car s) cur (cadr s) loop (list (car s) (cadr s)) found T)
    (while (and found (> (distance cur st) 0.1))
      (setq found nil)
      (foreach x segs
        (if (and (not found) (< (distance (car x) cur) 0.1))
          (setq found T cur (cadr x) loop (append loop (list cur)) segs (vl-remove x segs))
          (if (and (not found) (< (distance (cadr x) cur) 0.1))
            (setq found T cur (car x) loop (append loop (list cur)) segs (vl-remove x segs))))))
    ;; bo diem cuoi trung diem dau, bo diem thang hang
    (if (< (distance (last loop) (car loop)) 0.1) (setq loop (reverse (cdr (reverse loop)))))
    (setq lst '())
    (setq i 0)
    (foreach p loop
      (setq a (nth (rem (+ i (1- (length loop))) (length loop)) loop)
            b (nth (rem (1+ i) (length loop)) loop) i (1+ i))
      (if (> (abs (vt:cross (vt:sub p a) (vt:sub b p))) 1e-3)
        (setq lst (cons p lst))))
    (if (>= (length lst) 3)
      (progn
        (entmake (append (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 *vt-layer*)
                               '(100 . "AcDbPolyline") (cons 90 (length lst)) '(70 . 1))
                         (mapcar '(lambda (q) (list 10 (car q) (cadr q))) (reverse lst))))
        (setq n (1+ n)))))
  (foreach o objs (if (not (vlax-erased-p o)) (vla-Delete o)))
  n
)

;;; ==========================================================================
;;; VT - ve tuong
;;; ==========================================================================
(defun c:VT (/ ss lst ctr a b res p tt ends ta sa ca t1 t2 e1 e2 kb rg regs u nv
               main i e cols pts n ex)
  (vt:begin)
  (setq *vt-tb* (vt:hoi "\nDay tuong BIEN" *vt-tb*)
        *vt-tg* (vt:hoi "\nDay tuong GIUA" *vt-tg*))
  (princ "\nQuet chon luoi truc: ")
  (if (setq ss (ssget '((0 . "LINE,XLINE,LWPOLYLINE"))))
    (progn
      (setq lst (mapcar '(lambda (e) (vt:truc (vlax-ename->vla-object e))) (vt:loc-truc ss)))
      (setq ctr (vt:tam lst))
      ;; truc: (obj p u nv huong bien thk lech)
      (setq lst (mapcar '(lambda (a / h)
                           (setq h (vt:huong a lst ctr))
                           (append a (list (car h) (cadr h) (vt:thk (cadr h))
                                           (vt:lech (vt:thk (cadr h)) (cadr h)))))
                        lst))
      (setq regs '() pts '())
      (foreach a lst
        (setq u (caddr a) ends '())
        ;; giao diem voi cac truc khong song song: (t . truc-b)
        (foreach b lst
          (if (> (abs (vt:cross u (caddr b))) 1e-6)
            (progn
              (setq res (vlax-invoke (car a) 'IntersectWith (car b) 0))
              (while (and res (>= (length res) 3))
                (setq p (list (car res) (cadr res)) res (cdddr res))
                (if (not (vl-some '(lambda (q) (< (distance p q) 1.0)) pts))
                  (setq pts (cons p pts)))
                (setq ends (cons (cons (vt:dot (vt:sub p (cadr a)) u) b) ends))))))
        (if (>= (length ends) 2)
          (progn
            (setq ends (vl-sort ends '(lambda (x y) (< (car x) (car y)))))
            (setq ta (nth 6 a) sa (nth 7 a)
                  ca (vt:add (cadr a) (vt:mul (nth 4 a) sa))      ; diem tren tim tuong
                  nv (cadddr a))
            ;; keo dai 2 dau toi mat ngoai tuong vuong goc
            (setq b (cdr (car ends))
                  kb (* (nth 7 b) (vt:dot (nth 4 b) u))
                  e1 (max 0.0 (- (/ (nth 6 b) 2.0) kb))
                  b (cdr (last ends))
                  kb (* (nth 7 b) (vt:dot (nth 4 b) u))
                  e2 (max 0.0 (+ (/ (nth 6 b) 2.0) kb)))
            (setq t1 (- (car (car ends)) e1) t2 (+ (car (last ends)) e2))
            (setq rg (vt:rect-region
                       (list (vt:add (vt:add ca (vt:mul u t1)) (vt:mul nv (/ ta -2.0)))
                             (vt:add (vt:add ca (vt:mul u t2)) (vt:mul nv (/ ta -2.0)))
                             (vt:add (vt:add ca (vt:mul u t2)) (vt:mul nv (/ ta 2.0)))
                             (vt:add (vt:add ca (vt:mul u t1)) (vt:mul nv (/ ta 2.0))))))
            (if rg (setq regs (cons rg regs)))))
      )
      (if regs
        (progn
          ;; gop tat ca tuong thanh 1 khoi
          (setq main (car regs))
          (foreach rg (cdr regs) (vla-Boolean main 0 rg))          ; 0 = union
          ;; cat tuong tai cot (cot COT, block cot co san, polyline cot)
          (setq n 0)
          (foreach c (vt:cac-cot pts)
            (if (setq rg (vt:rect-region c))
              (progn (vla-Boolean main 2 rg) (setq n (1+ n)))))       ; 2 = tru
          ;; pha khoi ra net, roi noi lai: moi doan tuong = 1 polyline kin
          (if (setq ex (vt:pha main))
            (princ (strcat "\nDa ve " (itoa (vt:noi-vong ex)) " doan tuong kin (bien "
                           (vt:fmt *vt-tb*) ", giua " (vt:fmt *vt-tg*) ")"
                           (if (> n 0) (strcat ", cat tai " (itoa n) " cot.") "."))))
        )
        (princ "\nKhong co doan tuong nao (can it nhat 2 truc cat nhau).")
      )
    )
    (princ "\nKhong chon duoc truc nao.")
  )
  (vt:end)
)

(princ "\nVE_TUONG da nap. Lenh: VT (ve tuong theo luoi truc).")
(princ)
