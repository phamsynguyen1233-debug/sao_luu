;;; ==========================================================================
;;; DIM_NHANH.lsp  -  Ghi kich thuoc nhanh 3 lop quanh nha (AutoCAD 2021, mm)
;;;   DMN : quet chon ca ban ve (truc + tuong + cot + cua) -> Enter.
;;;         Tu ghi 4 phia, moi phia 3 lop tinh tu mat ngoai nha ra:
;;;           lop 1 (1000): chi tiet - cac diem tren mat ngoai tuong/cot
;;;                         (goc nha, mep cot, mep lo cua)
;;;           lop 2 (1350): khoang cach truc
;;;           lop 3 (1700): tong ngoai - ngoai
;;;         Ben trong nha chua ghi.
;;;   Theo 2 ban ve mau: layer "Dim-ver" (mau 7), dim style "V 1-90"
;;;   (chu RD romans 0.5, cao 200 x DIMSCALE 0.9, dau gach _ARCHTICK,
;;;   duong dim mau 179, chu mau 3). File chua co thi LISP tu tao.
;;;   Truc: net tren layer TAM (xam 252), TRUC, AXIS, GRID hoac linetype CENTER.
;;; ==========================================================================
(vl-load-com)

(setq *dn-layer* "Dim-ver")
(setq *dn-style* "V 1-90")
(setq *dn-lop*   '(1000.0 1350.0 1700.0))  ; khoang cach 3 lop tu mat ngoai nha
(setq *dn-goc*   300.0)                     ; goc duong giong cach mat ngoai nha
(setq *dn-tuong* "TUONG")                   ; layer tuong
(setq *dn-cot*   "cot")                     ; layer cot

(defun dn:doc () (vla-get-ActiveDocument (vlax-get-acad-object)))
(defun dn:ms () (vla-get-ModelSpace (dn:doc)))

;;; ---- layer + dim style -----------------------------------------------------
(defun dn:layer (nm col)
  (if (not (tblsearch "LAYER" nm))
    (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
                   '(100 . "AcDbLayerTableRecord") (cons 2 nm) '(70 . 0)
                   (cons 62 col) '(6 . "Continuous"))))
)
(defun dn:style (/ old cm)
  (if (not (tblsearch "DIMSTYLE" *dn-style*))
    (progn
      ;; kieu chu RD nhu ban mau
      (if (not (tblsearch "STYLE" "RD"))
        (entmake (list '(0 . "STYLE") '(100 . "AcDbSymbolTableRecord")
                       '(100 . "AcDbTextStyleTableRecord") '(2 . "RD") '(70 . 0)
                       '(40 . 0.0) '(41 . 0.5) '(50 . 0.0) '(71 . 0) '(42 . 200.0)
                       '(3 . "romans.shx")
                       (cons 4 (if (findfile "romansvn.shx") "romansvn.shx" "")))))
      (setq cm (getvar "CMDECHO")) (setvar "CMDECHO" 0)
      (foreach v '(("DIMSCALE" 0.9) ("DIMASZ" 100.0) ("DIMEXO" 0.0) ("DIMDLI" 0.0)
                   ("DIMEXE" 100.0) ("DIMDLE" 100.0) ("DIMTXT" 200.0) ("DIMGAP" 80.0)
                   ("DIMTAD" 1) ("DIMTIH" 0) ("DIMTOH" 0) ("DIMTOFL" 1) ("DIMTIX" 1)
                   ("DIMCLRD" 179) ("DIMCLRE" 179) ("DIMCLRT" 3) ("DIMTMOVE" 2)
                   ("DIMATFIT" 1) ("DIMDEC" 0) ("DIMTDEC" 0) ("DIMLUNIT" 2)
                   ("DIMFXL" 50.0) ("DIMTXSTY" "RD") ("DIMBLK" "_ARCHTICK")
                   ("DIMLDRBLK" "_Open30"))
        (vl-catch-all-apply 'setvar v))
      (command "_.-DIMSTYLE" "_S" *dn-style*)
      (while (> (getvar "CMDACTIVE") 0) (command ""))
      (setvar "CMDECHO" cm)
    )
  )
  (vla-put-ActiveDimStyle (dn:doc) (vla-Item (vla-get-DimStyles (dn:doc)) *dn-style*))
)

;;; ---- loc doi tuong -----------------------------------------------------------
(defun dn:la-truc (d / lay lt)
  (setq lay (strcase (cdr (assoc 8 d))) lt (cdr (assoc 6 d)))
  (if (or (null lt) (= (strcase lt) "BYLAYER"))
    (setq lt (cdr (assoc 6 (tblsearch "LAYER" lay)))))
  (and (member (cdr (assoc 0 d)) '("LINE" "XLINE"))
       (or (wcmatch lay "TAM,*TRUC*,*AXIS*,*GRID*,*LUOI*")
           (and lt (wcmatch (strcase lt) "*CENTER*,*DASHDOT*,*TRUC*"))))
)
;; cac diem dac trung cua 1 doi tuong tuong/cot (WCS 2D)
(defun dn:diem (e d / o a b r)
  (cond
    ((= (cdr (assoc 0 d)) "LINE")
     (list (cdr (assoc 10 d)) (cdr (assoc 11 d))))
    ((= (cdr (assoc 0 d)) "LWPOLYLINE")
     (mapcar 'cdr (vl-remove-if-not '(lambda (x) (= (car x) 10)) d)))
    ((= (cdr (assoc 0 d)) "INSERT")
     (setq o (vlax-ename->vla-object e)
           r (vl-catch-all-apply 'vla-GetBoundingBox (list o 'a 'b)))
     (if (not (vl-catch-all-error-p r))
       (progn (setq a (vlax-safearray->list a) b (vlax-safearray->list b))
              (list a b (list (car a) (cadr b)) (list (car b) (cadr a))))))
  )
)

;;; ---- tao 1 kich thuoc -----------------------------------------------------------
(defun dn:dim (p1 p2 pl rot / o)
  (setq o (vla-AddDimRotated (dn:ms) (vlax-3d-point p1) (vlax-3d-point p2)
                             (vlax-3d-point pl) rot))
  (vla-put-Layer o *dn-layer*)
  o
)
;; chuoi kich thuoc theo phuong: vs = cac toa do doc theo canh (da sap xep),
;; ngang = T: canh tren/duoi (dim ngang), goc = toa do duong goc, ln = toa do duong dim
(defun dn:chuoi (vs ngang goc ln / n a b)
  (setq n 0)
  (while (cadr vs)
    (setq a (car vs) b (cadr vs) vs (cdr vs))
    (if (> (- b a) 1.0)
      (progn
        (if ngang
          (dn:dim (list a goc 0.0) (list b goc 0.0) (list (/ (+ a b) 2.0) ln 0.0) 0.0)
          (dn:dim (list goc a 0.0) (list goc b 0.0) (list ln (/ (+ a b) 2.0) 0.0) (/ pi 2.0)))
        (setq n (1+ n)))))
  n
)
(defun dn:uniq (lst / out)
  (foreach x (vl-sort lst '<)
    (if (or (null out) (> (- x (car out)) 1.0)) (setq out (cons x out))))
  (reverse out)
)

;;; ==========================================================================
;;; DMN
;;; ==========================================================================
(defun c:DMN (/ a b ss i e d pts trx try x0 x1 y0 y1 tol canh s k sgn v face det tr goc ln n cnt
                olderr)
  (setq olderr *error*)
  (defun *error* (m)
    (vla-EndUndoMark (dn:doc))
    (if (not (wcmatch (strcase m) "*CANCEL*,*QUIT*,*EXIT*")) (princ (strcat "\nLoi: " m)))
    (setq *error* olderr) (princ))
  (princ "\nQuet chon ca ban ve (truc, tuong, cot, cua): ")
  (if (setq ss (ssget))
    (progn
      (vla-StartUndoMark (dn:doc))
      (dn:layer *dn-layer* 7)
      (dn:style)
      ;; doc truc va diem tuong/cot
      (setq i 0 pts '() trx '() try '())
      (repeat (sslength ss)
        (setq e (ssname ss i) i (1+ i) d (entget e))
        (cond
          ((dn:la-truc d)
           (setq a (cdr (assoc 10 d)) b (cdr (assoc 11 d)))
           (if (= (cdr (assoc 0 d)) "XLINE") (setq b (mapcar '+ a b)))
           (cond ((< (abs (- (car a) (car b))) 1.0) (setq trx (cons (car a) trx)))    ; truc doc
                 ((< (abs (- (cadr a) (cadr b))) 1.0) (setq try (cons (cadr a) try))))) ; truc ngang
          ((wcmatch (strcase (cdr (assoc 8 d))) (strcase (strcat *dn-tuong* "," *dn-cot*)))
           (setq pts (append (dn:diem e d) pts)))))
      (if (null pts)
        (princ (strcat "\nKhong thay tuong/cot (layer " *dn-tuong* ", " *dn-cot* ") trong vung chon."))
        (progn
          (setq x0 (apply 'min (mapcar 'car pts)) x1 (apply 'max (mapcar 'car pts))
                y0 (apply 'min (mapcar 'cadr pts)) y1 (apply 'max (mapcar 'cadr pts))
                tol 5.0 cnt 0
                trx (dn:uniq trx) try (dn:uniq try))
          ;; 4 canh: (ten  ngang?  mat-ngoai  huong-ra)
          (foreach canh (list (list "duoi" T y0 -1.0) (list "tren" T y1 1.0)
                              (list "trai" nil x0 -1.0) (list "phai" nil x1 1.0))
            (setq k (cadr canh) face (caddr canh) sgn (cadddr canh))
            ;; diem chi tiet: diem nam tren mat ngoai canh nay
            (setq det (dn:uniq
                        (mapcar '(lambda (p) (if k (car p) (cadr p)))
                                (vl-remove-if-not
                                  '(lambda (p) (< (abs (- (if k (cadr p) (car p)) face)) tol))
                                  pts))))
            (setq tr (if k trx try)
                  goc (+ face (* sgn *dn-goc*)))
            ;; lop 1 chi tiet (bo neu chi co 2 diem = trung lop tong)
            (if (> (length det) 2)
              (setq cnt (+ cnt (dn:chuoi det k goc (+ face (* sgn (nth 0 *dn-lop*)))))))
            ;; lop 2 truc
            (if (> (length tr) 1)
              (setq cnt (+ cnt (dn:chuoi tr k goc (+ face (* sgn (nth 1 *dn-lop*)))))))
            ;; lop 3 tong
            (setq cnt (+ cnt (dn:chuoi (if k (list x0 x1) (list y0 y1)) k goc
                                       (+ face (* sgn (nth 2 *dn-lop*))))))
          )
          (princ (strcat "\nDa ghi " (itoa cnt) " kich thuoc, layer " *dn-layer*
                         ", style " *dn-style* "."))
        )
      )
      (vla-EndUndoMark (dn:doc))
    )
    (princ "\nKhong chon gi.")
  )
  (setq *error* olderr)
  (princ)
)

(princ "\nDIM_NHANH da nap. Lenh: DMN (ghi kich thuoc 3 lop quanh nha).")
(princ)
