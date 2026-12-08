;;; ==========================================================================
;;; VE_COT.lsp  -  Ve cot theo luoi truc (AutoCAD 2021, don vi mm)
;;;   COT : nhap kich thuoc cot -> quet chon luoi truc -> cot tai moi giao diem.
;;;         MOI cot deu lech sao cho truc cach 1 mep cot dung 110 (theo ca 2 phuong):
;;;         - truc bien: mep ngoai cach truc 110 (cot nam phia trong nha)
;;;         - truc giua: mep cach truc 110, cot lech ve phia giua nha
;;;         Cot 220 thi o truc giua tu nam chinh giua truc.
;;;   XC  : chon nhieu cot -> nhap goc -> xoay, van giu quy tac 110.
;;;   LC  : lat phia lech cua cot giua (Ngang / Doc) neu muon cot lech sang ben kia.
;;; Cot = block "cot220" (giong ban ve mau: polyline + hatch SOLID, layer "cot",
;;; mau theo layer = vang). Kich thuoc khac tao block "cot<B>x<H>" cung kieu.
;;; ==========================================================================
(vl-load-com)

;;; ---- Cau hinh -------------------------------------------------------------
(setq *cot-layer* "cot")   ; layer cot (theo 2 ban ve mau)
(setq *cot-color* 2)       ; mau layer cot trong ban ve mau (vang)
(setq *cot-bien*  110.0)   ; khoang cach tu truc den mep cot

(if (not *cot-b*) (setq *cot-b* 220.0))
(if (not *cot-h*) (setq *cot-h* 220.0))
(if (not *cot-xoay*) (setq *cot-xoay* 90.0))

;;; ---- Ham phu --------------------------------------------------------------
(defun vc:split (s ch / i out)
  (setq out '())
  (while (setq i (vl-string-search ch s))
    (setq out (cons (substr s 1 i) out) s (substr s (+ i 2))))
  (reverse (cons s out))
)
(defun vc:fmt (x) (rtos x 2 0))
(defun vc:dot (a b) (+ (* (car a) (car b)) (* (cadr a) (cadr b))))
(defun vc:cross (a b) (- (* (car a) (cadr b)) (* (cadr a) (car b))))
(defun vc:unit (v / l)
  (setq l (sqrt (vc:dot v v)))
  (list (/ (car v) l) (/ (cadr v) l))
)
(defun vc:add (a b) (list (+ (car a) (car b)) (+ (cadr a) (cadr b))))
(defun vc:sub (a b) (list (- (car a) (car b)) (- (cadr a) (cadr b))))
(defun vc:mul (v k) (list (* (car v) k) (* (cadr v) k)))
(defun vc:doc () (vla-get-ActiveDocument (vlax-get-acad-object)))

(defun vc:init ()
  (if (not (tblsearch "LAYER" *cot-layer*))
    (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
                   '(100 . "AcDbLayerTableRecord") (cons 2 *cot-layer*) '(70 . 0)
                   (cons 62 *cot-color*) '(6 . "Continuous"))))
  (if (not (tblsearch "APPID" "VECOT")) (regapp "VECOT"))
)

(defun vc:space (/ doc)
  (setq doc (vc:doc))
  (if (= (getvar "CVPORT") 1) (vla-get-PaperSpace doc) (vla-get-ModelSpace doc))
)

;;; ---- Block cot ------------------------------------------------------------
;; Block giong "cot220" cua ban ve mau: goc chen = goc tren-trai,
;; hinh x = 0..B, y = -H..0; polyline + hatch SOLID, layer cot, mau ByLayer.
(defun vc:ten-blk (b h)
  (if (and (equal b 220.0 0.01) (equal h 220.0 0.01))
    "cot220"
    (strcat "cot" (vc:fmt b) "x" (vc:fmt h)))
)
(defun vc:blk (b h / nm blks blk pl hat arr)
  (setq nm (vc:ten-blk b h))
  (if (not (tblsearch "BLOCK" nm))
    (progn
      (setq blks (vla-get-Blocks (vc:doc))
            blk  (vla-Add blks (vlax-3d-point 0 0 0) nm))
      (setq pl (vlax-invoke blk 'AddLightWeightPolyline
                 (list 0.0 (- h) b (- h) b 0.0 0.0 0.0)))
      (vla-put-Closed pl :vlax-true)
      (vla-put-Layer pl *cot-layer*)
      (setq hat (vla-AddHatch blk 1 "SOLID" :vlax-true))
      (vla-put-Layer hat *cot-layer*)
      (setq arr (vlax-make-safearray vlax-vbObject '(0 . 0)))
      (vlax-safearray-fill arr (list pl))
      (vla-AppendOuterLoop hat arr)
      (vla-Evaluate hat)
    )
  )
  nm
)

;; Nhap "220x300", "220*300" hoac "300"
(defun vc:hoi-kt (/ s lst)
  (setq s (getstring (strcat "\nKich thuoc cot BxH <"
                             (vc:fmt *cot-b*) "x" (vc:fmt *cot-h*) ">: ")))
  (if (/= s "")
    (progn
      (setq lst (vc:split (vl-string-translate "X*" "xx" s) "x"))
      (cond
        ((and (= (length lst) 1) (> (atof (car lst)) 0))
         (setq *cot-b* (atof (car lst)) *cot-h* *cot-b*))
        ((and (= (length lst) 2) (> (atof (car lst)) 0) (> (atof (cadr lst)) 0))
         (setq *cot-b* (atof (car lst)) *cot-h* (atof (cadr lst))))
        (t (princ "\nKich thuoc khong hop le, giu gia tri cu."))
      )
    )
  )
)

;;; ---- Ve 1 cot ---------------------------------------------------------------
;; p    : giao diem truc (WCS)
;; ang  : goc xoay cot (radian). Canh B nam theo goc ang.
;; dirs : voi moi truc di qua p, huong cot lech ve (vector don vi vuong goc truc).
;;        Tam cot day theo huong do sao cho mep phia sau cach truc *cot-bien*.
(defun vc:ve (p b h ang dirs / ex ey b2 h2 c he ip z nm o)
  (setq ex (list (cos ang) (sin ang))
        ey (list (- (sin ang)) (cos ang))
        b2 (/ b 2.0) h2 (/ h 2.0)
        z  (if (caddr p) (caddr p) 0.0)
        c  (list (car p) (cadr p)))
  (foreach d dirs
    (setq he (+ (* b2 (abs (vc:dot ex d))) (* h2 (abs (vc:dot ey d)))))
    (setq c (vc:add c (vc:mul d (- he *cot-bien*))))
  )
  ;; goc chen block = goc tren-trai cua cot (toa do block x 0..B, y -H..0)
  (setq ip (vc:add c (vc:add (vc:mul ex (- b2)) (vc:mul ey h2)))
        nm (vc:blk b h))
  (setq o (vla-InsertBlock (vc:space) (vlax-3d-point (car ip) (cadr ip) z)
                           nm 1.0 1.0 1.0 ang))
  (vla-put-Layer o *cot-layer*)
  ;; luu thong tin vao cot de lenh XC / LC ve lai dung
  (setq o (vlax-vla-object->ename o))
  (entmod
    (append (entget o)
      (list (list -3
              (append
                (list "VECOT"
                      (cons 1010 (list (car p) (cadr p) z))
                      (cons 1040 b) (cons 1040 h) (cons 1040 ang))
                (mapcar '(lambda (d) (cons 1010 (list (car d) (cadr d) 0.0))) dirs))))))
  o
)

;;; ---- Undo / loi -------------------------------------------------------------
(defun vc:err (msg)
  (vla-EndUndoMark (vc:doc))
  (if (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*EXIT*"))
    (princ (strcat "\nLoi: " msg)))
  (setq *error* vc:olderr)
  (princ)
)
(defun vc:begin ()
  (setq vc:olderr *error* *error* vc:err)
  (vla-StartUndoMark (vc:doc))
  (vc:init)
)
(defun vc:end ()
  (vla-EndUndoMark (vc:doc))
  (setq *error* vc:olderr)
  (princ)
)

;;; ---- Phan tich luoi truc ----------------------------------------------------
;; Moi truc: (obj diem huong phap-tuyen)
(defun vc:truc (obj / p u)
  (setq p (vlax-curve-getStartPoint obj)
        u (vc:unit (vlax-curve-getFirstDeriv obj (vlax-curve-getStartParam obj))))
  (list obj (list (car p) (cadr p)) u (list (- (cadr u)) (car u)))
)

;; tam luoi = trung binh trung diem cac truc
(defun vc:tam (lst / s m)
  (setq s '(0.0 0.0))
  (foreach a lst
    (setq m (vlax-curve-getPointAtDist (car a)
              (/ (vlax-curve-getDistAtParam (car a) (vlax-curve-getEndParam (car a))) 2.0)))
    (setq s (vc:add s (list (car m) (cadr m)))))
  (vc:mul s (/ 1.0 (length lst)))
)

;; Huong cot lech ve so voi truc a:
;;  truc bien -> vao phia cac truc khac (trong nha)
;;  truc giua -> ve phia tam luoi; truc qua dung tam -> ve phia +X / +Y
(defun vc:huong (a lst ctr / offs o nv k)
  (setq offs '() nv (cadddr a))
  (if (< (+ (car nv) (cadr nv)) 0) (setq nv (vc:mul nv -1.0)))   ; nv huong +X/+Y
  (foreach b lst
    (if (and (not (eq (car a) (car b)))
             (< (abs (vc:cross (caddr a) (caddr b))) 1e-6))
      (progn
        (setq o (vc:dot (vc:sub (cadr b) (cadr a)) nv))
        (if (> (abs o) 1.0) (setq offs (cons o offs)))
      )
    )
  )
  (cond
    ((and offs (vl-every '(lambda (x) (> x 0)) offs)) nv)
    ((and offs (vl-every '(lambda (x) (< x 0)) offs)) (vc:mul nv -1.0))
    ((< (setq k (vc:dot (vc:sub ctr (cadr a)) nv)) -1.0) (vc:mul nv -1.0))
    (t nv)
  )
)

;; goc cua truc gan phuong ngang nhat, dua ve khoang (-90,90]
(defun vc:goc (ua ub / u)
  (setq u (if (>= (abs (car ua)) (abs (car ub))) ua ub))
  (if (< (car u) 0) (setq u (vc:mul u -1.0)))
  (atan (cadr u) (car u))
)

;; Loc bo net khong phai truc (tuong, kich thuoc...) khi quet chon ca mat bang:
;; neu trong vung chon co net nam tren layer truc (TAM, *TRUC*, *AXIS*, *GRID*) hoac
;; co linetype CENTER/DASHDOT thi chi giu nhung net do.
(defun vc:la-truc (e / d lay lt)
  (setq d (entget e) lay (strcase (cdr (assoc 8 d)))
        lt (cdr (assoc 6 d)))
  (if (or (null lt) (= (strcase lt) "BYLAYER"))
    (setq lt (cdr (assoc 6 (tblsearch "LAYER" lay)))))
  (or (wcmatch lay "TAM,*TRUC*,*AXIS*,*GRID*,*LUOI*")
      (and lt (wcmatch (strcase lt) "*CENTER*,*DASHDOT*,*TRUC*")))
)
(defun vc:loc-truc (ss / i e lst out)
  (setq i 0)
  (repeat (sslength ss)
    (setq e (ssname ss i) i (1+ i) lst (cons e lst))
    (if (vc:la-truc e) (setq out (cons e out))))
  (if out out lst)
)

;;; ---- doc / xoa cot da ve ---------------------------------------------------
;; hatch gan voi vien cot (ban cu ve bang polyline + hatch)
(defun vc:hatch-cua (e / out)
  (foreach it (entget e)
    (if (and (= (car it) 330) (entget (cdr it))
             (= (cdr (assoc 0 (entget (cdr it)))) "HATCH"))
      (setq out (cons (cdr it) out))))
  out
)
(defun vc:xoa (e)
  (if (= (cdr (assoc 0 (entget e))) "LWPOLYLINE")
    (foreach he (vc:hatch-cua e) (entdel he)))
  (entdel e)
)
(defun vc:doc-xdata (e / xd p dirs nums)
  (setq xd (cdr (assoc "VECOT" (cdr (assoc -3 (entget e '("VECOT")))))))
  (setq nums '() dirs '())
  (foreach it xd
    (cond
      ((= (car it) 1010) (if p (setq dirs (cons (cdr it) dirs)) (setq p (cdr it))))
      ((= (car it) 1040) (setq nums (cons (cdr it) nums)))
    )
  )
  (setq nums (reverse nums))
  (if (and p (= (length nums) 3))
    (list p (car nums) (cadr nums) (caddr nums) (reverse dirs)))
)
(setq *cot-loc* '((0 . "INSERT,LWPOLYLINE") (-3 ("VECOT"))))

;;; ==========================================================================
;;; COT - ve cot tai giao diem luoi truc
;;; ==========================================================================
(defun c:COT (/ ss i lst a b res p pts n dirs ctr)
  (vc:begin)
  (princ (strcat "\nLayer: " *cot-layer* "  (truc cach mep cot " (vc:fmt *cot-bien*) ")"))
  (vc:hoi-kt)
  (princ "\nQuet chon luoi truc: ")
  (if (setq ss (ssget '((0 . "LINE,XLINE,LWPOLYLINE"))))
    (progn
      (setq lst (mapcar '(lambda (e) (vc:truc (vlax-ename->vla-object e)))
                        (vc:loc-truc ss)))
      (setq ctr (vc:tam lst))
      ;; them huong lech vao moi truc: (obj p u n huong)
      (setq lst (mapcar '(lambda (a) (append a (list (vc:huong a lst ctr)))) lst))
      ;; giao diem da co cot (ve bang COT truoc do) thi bo qua, khong ve chong
      (setq pts '() n 0 i 0 ss (ssget "_X" *cot-loc*))
      (if ss
        (repeat (sslength ss)
          (if (setq p (car (vc:doc-xdata (ssname ss i)))) (setq pts (cons p pts)))
          (setq i (1+ i))))
      (while lst
        (setq a (car lst) lst (cdr lst))
        (foreach b lst
          (if (> (abs (vc:cross (caddr a) (caddr b))) 1e-6)
            (progn
              (setq res (vlax-invoke (car a) 'IntersectWith (car b) 0))
              (while (and res (>= (length res) 3))
                (setq p (list (car res) (cadr res) (caddr res)) res (cdddr res))
                (if (not (vl-some '(lambda (q) (< (distance p q) 1.0)) pts))
                  (progn
                    (setq pts (cons p pts))
                    (setq dirs (list (nth 4 a) (nth 4 b)))
                    ;; canh B luon theo truc gan phuong ngang nhat (dong nhat moi cot)
                    (if (vc:ve p *cot-b* *cot-h* (vc:goc (caddr a) (caddr b)) dirs)
                      (setq n (1+ n)))
                  )
                )
              )
            )
          )
        )
      )
      (princ (strcat "\nDa ve " (itoa n) " cot "
                     (vc:fmt *cot-b*) "x" (vc:fmt *cot-h*) "."))
    )
    (princ "\nKhong chon duoc truc nao.")
  )
  (vc:end)
)

;;; ==========================================================================
;;; XC - xoay nhieu cot, giu quy tac truc cach mep 110
;;; ==========================================================================
(defun c:XC (/ ss da i e d n)
  (vc:begin)
  (princ "\nChon cac cot can xoay: ")
  (if (setq ss (ssget *cot-loc*))
    (progn
      (setq da (getreal (strcat "\nGoc xoay them (do) <" (vc:fmt *cot-xoay*) ">: ")))
      (if da (setq *cot-xoay* da))
      (setq i 0 n 0)
      (repeat (sslength ss)
        (setq e (ssname ss i) i (1+ i))
        (if (setq d (vc:doc-xdata e))
          (progn
            (vc:xoa e)
            (if (vc:ve (nth 0 d) (nth 1 d) (nth 2 d)
                       (+ (nth 3 d) (* pi (/ *cot-xoay* 180.0)))
                       (nth 4 d))
              (setq n (1+ n)))
          )
        )
      )
      (princ (strcat "\nDa xoay " (itoa n) " cot."))
    )
    (princ "\nKhong co cot nao (chi xoay duoc cot ve bang lenh COT).")
  )
  (vc:end)
)

;;; ==========================================================================
;;; LC - lat phia lech cua cot (Ngang = lech trai/phai, Doc = lech len/xuong)
;;; ==========================================================================
(defun c:LC (/ ss k i e d n dirs)
  (vc:begin)
  (princ "\nChon cac cot can lat phia lech: ")
  (if (setq ss (ssget *cot-loc*))
    (progn
      (initget "Ngang Doc")
      (setq k (getkword "\nLat phia lech [Ngang (trai-phai)/Doc (len-xuong)] <Ngang>: "))
      (if (null k) (setq k "Ngang"))
      (setq i 0 n 0)
      (repeat (sslength ss)
        (setq e (ssname ss i) i (1+ i))
        (if (setq d (vc:doc-xdata e))
          (progn
            ;; dao huong cua truc co phuong lech gan X (Ngang) hoac gan Y (Doc)
            (setq dirs (mapcar '(lambda (v)
                                  (if (if (= k "Ngang")
                                        (>= (abs (car v)) (abs (cadr v)))
                                        (> (abs (cadr v)) (abs (car v))))
                                    (list (- (car v)) (- (cadr v)) 0.0)
                                    v))
                               (nth 4 d)))
            (vc:xoa e)
            (if (vc:ve (nth 0 d) (nth 1 d) (nth 2 d) (nth 3 d) dirs)
              (setq n (1+ n)))
          )
        )
      )
      (princ (strcat "\nDa lat " (itoa n) " cot."))
    )
    (princ "\nKhong co cot nao (chi lat duoc cot ve bang lenh COT).")
  )
  (vc:end)
)

(princ "\nVE_COT da nap. Lenh: COT (ve cot), XC (xoay cot), LC (lat phia lech cot).")
(princ)
