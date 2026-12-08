;;; ==========================================================================
;;; CUA_TUONG.lsp  -  Chen cua vao tuong 2 net bang 1 click (AutoCAD 2021, mm)

;;;   (Diem click = CHAN CUA: mep lo phia ban le, lo cua keo theo tuong ve phia con lai)
;;;   VC : go VC -> so canh (1-4) Enter -> click MEP CUA tren tuong ->
;;;        keo chuot theo huong cua, go be rong hoac Enter = mac dinh. Xong.
;;;   VCT: ban co hop thoai chon Cua di / Cua so, 1-2-3-4 canh, ban le Trai/Phai,
;;;        huong mo Tren/Duoi, be rong -> click vao net tuong la xong:
;;;        tuong tu cat, tu bit dau, cua tu ve (tam cua = diem click).
;;;        Sau moi lan dat: go B = dao ban le, H = dao huong mo, hoac click tiep.
;;;   DC : dao cua da dat (B = trai/phai, H = trong/ngoai)
;;;   Cua di dung block dong: 1 canh "cuadi910_dong", 2-4 canh "cuadi_2c_dong",
;;;   "cuadi_3c_dong", "cuadi_4c_dong" (tu nap tu file .dwg cung ten trong thu muc
;;;   *CT:BLKDIR*). Grip: mui ten keo be rong, mui ten lat trai/phai, lat tren/duoi.
;;;   Dao cua sau khi dat: lenh DC (B = doi ban le, H = doi huong mo) hoac bam grip.
;;;   TUONG KEO THEO: keo grip be rong / MOVE cua doc theo tuong -> lo tuong tu
;;;   sua theo sau lenh. Sua be rong o bang Properties thi go CTT de cap nhat.
;;; Yeu cau: tuong 2 net song song (LINE/PLINE) cung layer, UCS World.
;;; ==========================================================================
(vl-load-com)

;;; ---------- vector ----------
(defun ct:v+ (a b) (mapcar '+ a b))
(defun ct:v- (a b) (mapcar '- a b))
(defun ct:v* (a k) (mapcar '(lambda (x) (* x k)) a))
(defun ct:dot (a b) (+ (* (car a) (car b)) (* (cadr a) (cadr b))))
(defun ct:cross (a b) (- (* (car a) (cadr b)) (* (cadr a) (car b))))
(defun ct:unit (a / l)
  (setq l (sqrt (+ (* (car a) (car a)) (* (cadr a) (cadr a)))))
  (if (> l 1e-12) (list (/ (car a) l) (/ (cadr a) l) 0.0))
)
(defun ct:perp (a) (list (- (cadr a)) (car a) 0.0))
(defun ct:mid (a b) (ct:v* (ct:v+ a b) 0.5))

;;; ---------- tien ich ----------
(defun ct:mklayer (nm col)
  (if (not (tblsearch "LAYER" nm))
    (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
                   '(100 . "AcDbLayerTableRecord") (cons 2 nm) '(70 . 0)
                   (cons 62 col) '(6 . "Continuous")))
  )
)

(defun ct:curve-p (e)
  (and e (member (cdr (assoc 0 (entget e))) '("LINE" "LWPOLYLINE" "POLYLINE")))
)

(defun ct:tan (e p)
  (ct:unit (vlax-curve-getFirstDeriv e
             (vlax-curve-getParamAtPoint e (vlax-curve-getClosestPointTo e p))))
)

;;; Tim net (LINE/PLINE) di qua diem p, bo qua excl
(defun ct:curve-at (p excl / d ss i e dd best bd)
  (setq d (* (/ (getvar "VIEWSIZE") (cadr (getvar "SCREENSIZE")))
             (max 3 (getvar "PICKBOX"))))
  (setq ss (ssget "_C" (ct:v- p (list d d 0.0)) (ct:v+ p (list d d 0.0))
                  '((0 . "LINE,LWPOLYLINE,POLYLINE"))))
  (if ss
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq e (ssname ss i) i (1+ i))
        (if (not (eq e excl))
          (progn
            (setq dd (distance p (vlax-curve-getClosestPointTo e p)))
            (if (or (null bd) (< dd bd)) (setq bd dd best e))
          )
        )
      )
    )
  )
  best
)

;;; Tim net tuong song song con lai (cung layer) theo phuong vuong goc tai p1
(defun ct:find-other (p1 u lay / n d ss i e q lst tmp obj best bd)
  (setq n (ct:perp u) d *CT:MAXT*)
  (setq ss (ssget "_C" (ct:v- p1 (list d d 0.0)) (ct:v+ p1 (list d d 0.0))
                  (list '(0 . "LINE,LWPOLYLINE,POLYLINE") (cons 8 lay))))
  (if ss
    (progn
      (setq tmp (entmakex (list '(0 . "LINE")
                                (cons 10 (ct:v- p1 (ct:v* n d)))
                                (cons 11 (ct:v+ p1 (ct:v* n d)))))
            obj (vlax-ename->vla-object tmp)
            i 0)
      (repeat (sslength ss)
        (setq e (ssname ss i) i (1+ i))
        (setq lst (vlax-invoke obj 'IntersectWith (vlax-ename->vla-object e) 0))
        (while lst
          (setq q (list (car lst) (cadr lst) (caddr lst)) lst (cdddr lst))
          (if (and (> (distance q p1) 1.0)
                   (< (abs (ct:cross u (ct:tan e q))) 0.02)
                   (or (null bd) (< (distance q p1) bd)))
            (setq bd (distance q p1) best (list e q))
          )
        )
      )
      (entdel tmp)
    )
  )
  best
)

;;; Cat 1 net giua 2 diem (net kin: luon cat doan ngan)
(defun ct:break (e pa pb / da db L tmp)
  (setq pa (vlax-curve-getClosestPointTo e pa)
        pb (vlax-curve-getClosestPointTo e pb))
  (if (vlax-curve-isClosed e)
    (progn
      (setq da (vlax-curve-getDistAtPoint e pa)
            db (vlax-curve-getDistAtPoint e pb)
            L  (vlax-curve-getDistAtParam e (vlax-curve-getEndParam e)))
      (if (or (and (< da db) (> (- db da) (/ L 2.0)))
              (and (> da db) (<= (- da db) (/ L 2.0))))
        (setq tmp pa pa pb pb tmp)
      )
    )
  )
  ;; chon net bang (list ename diem) - truyen ename tran lam BREAK treo cho chon doi tuong
  (command "_.BREAK" (list e pa) "_F" "_non" pa "_non" pb)
)

;;; Lay lai net chua doan [pa pb] (sau khi cat, ten doi tuong co the doi)
(defun ct:reacquire (e pa pb / m)
  (setq m (ct:mid pa pb))
  (if (and e (entget e)
           (< (distance m (vlax-curve-getClosestPointTo e m)) 1e-3))
    e
    (ct:curve-at m nil)
  )
)

(defun ct:line (a b lay)
  (entmake (list '(0 . "LINE") (cons 8 lay) (cons 10 a) (cons 11 b)))
)

;;; ---------- bat dau / ket thuc ----------
(defun ct:begin ()
  (setq *CT:OLD* (list (getvar "OSMODE") (getvar "CMDECHO")))
  (setvar "CMDECHO" 0)
  (command "_.UNDO" "_BE")
  (setvar "OSMODE" 0)
)
(defun ct:end (inerr)
  (if *CT:OLD*
    (progn
      (setvar "OSMODE" (car *CT:OLD*))
      (if inerr (command-s "_.UNDO" "_E") (command "_.UNDO" "_E"))
      (setvar "CMDECHO" (cadr *CT:OLD*))
      (setq *CT:OLD* nil)
    )
  )
)

;;; ---------- thong so mac dinh ----------
(if (not *CT:MAXT*)   (setq *CT:MAXT* 400.0))      ; be day tuong toi da de tu tim net
(if (not *CT:LAYCUA*) (setq *CT:LAYCUA* "CUA"))
(setq *CT:DYN* nil)   ; block dong tao bang BEDIT bi treo tren may nay -> tat
;;; Block cua 1 canh: ban dong cua block cuadi910 (goc chen = mep khuon phia ban le,
;;; tren mat tuong, lo cua keo ve -X, canh mo ve +Y, khuon an vao tuong ve -Y).
;;; Thuoc tinh dong: Rong (keo dai), LatTraiPhai, LatTrenDuoi, DayTuong (be day tuong,
;;; de lat tren/duoi dung sang mat tuong ben kia).
;;; Cua 2-4 canh: cuadi_2c_dong, cuadi_3c_dong, cuadi_4c_dong (dung tu canh cua cuadi910,
;;; khuon o 2 dau, cung goc chen va cung 4 thuoc tinh dong).
(setq *CT:BLKDIR*  "C:/Users/PC66/Desktop/CLAUDE/TEST/")
(setq *CT:NAPBLK*  nil)   ; danh sach block da nap lai tu file trong ban ve nay
(defun ct:blkname (nc) (if (= nc 1) "cuadi910_dong" (strcat "cuadi_" (itoa nc) "c_dong")))
(if (not *CT:OPT*)    (setq *CT:OPT* (list "di" 1 "trai" "tren")))
(if (not *CT:WDI*)    (setq *CT:WDI* (list 900.0 1400.0 1800.0 2400.0)))
(if (not *CT:WSO*)    (setq *CT:WSO* (list 600.0 1200.0 1500.0 2000.0)))

(defun ct:wdef (loai nc) (nth (1- nc) (if (= loai "di") *CT:WDI* *CT:WSO*)))
(defun ct:setw (loai nc w / l i)
  (setq l (if (= loai "di") *CT:WDI* *CT:WSO*) i 0)
  (setq l (mapcar '(lambda (x) (setq i (1+ i)) (if (= i nc) w x)) l))
  (if (= loai "di") (setq *CT:WDI* l) (setq *CT:WSO* l))
)

;;; ---------- block cua N canh ----------
;;; Goc block = TAM lo cua tren MAT tuong, cua mo ve +Y, rong mac dinh 1000.
;;; Block dong: "Rong" (grip mui ten keo be rong, 2 dau doi xung),
;;;             "LatTraiPhai" (mui ten lat ban le), "LatTrongNgoai" (mui ten lat
;;;             sang mat tuong ben kia, duong lat o giua tuong -> theo be day tuong).
(defun ct:geom (nc / lw i xc xh d tk)
  (setq lw (/ 1000.0 nc) tk (* 0.05 lw) i 0)
  (repeat nc
    (setq xc (+ -500.0 (* lw (+ i 0.5))))
    (if (<= xc 0.001)
      (setq xh (+ -500.0 (* lw i)) d 1.0)
      (setq xh (+ -500.0 (* lw (1+ i))) d -1.0)
    )
    (entmake (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") '(8 . "NETMANH")
                   '(100 . "AcDbPolyline") '(90 . 4) '(70 . 1)
                   (list 10 xh 0.0) (list 10 (+ xh (* d tk)) 0.0)
                   (list 10 (+ xh (* d tk)) lw) (list 10 xh lw)))
    (entmake (list '(0 . "ARC") '(8 . "NETMANH") (list 10 xh 0.0 0.0) (cons 40 lw)
                   (cons 50 (if (> d 0) 0.0 (/ pi 2.0)))
                   (cons 51 (if (> d 0) (/ pi 2.0) pi))))
    (setq i (1+ i))
  )
)

;;; Bien block thuong thanh block dong bang Block Editor. Tra ve T neu thanh cong.
(defun ct:dynamize (nm thk / r ss par cm y)
  (setq cm (getvar "CMDECHO") y (- (/ thk 2.0)))
  (setvar "CMDECHO" 0)
  (setq r
    (vl-catch-all-apply
      '(lambda ()
         (command "_.-BEDIT" nm)
         (if (/= 1 (getvar "BLOCKEDITOR")) (exit))
         (command "_.ZOOM" "_W" "_non" (list -800.0 (- (* 2 y) 300.0)) "_non" (list 800.0 1300.0))
         (setq ss (ssget "_C" '(-700.0 -10.0) '(700.0 1100.0) '((0 . "LWPOLYLINE,ARC"))))
         ;; 1. Rong: linear, goc o giua, 2 grip, Scale action quanh tam
         (command "_.BPARAMETER" "_L" "_N" "Rong" "_B" "_M"
                  "_non" '(-500.0 0.0) "_non" '(500.0 0.0) "_non" (list 0.0 (- (* 2 y) 150.0)) "2")
         (while (> (getvar "CMDACTIVE") 0) (command ""))
         (setq par (entlast))
         (command "_.BACTION" par "_S" ss "" "_non" '(0.0 -400.0))
         (while (> (getvar "CMDACTIVE") 0) (command ""))
         ;; 2. LatTraiPhai: duong lat thang dung qua tam
         (command "_.BPARAMETER" "_F" "_N" "LatTraiPhai"
                  "_non" '(0.0 0.0) "_non" '(0.0 1000.0) "_non" '(0.0 1100.0) "1")
         (while (> (getvar "CMDACTIVE") 0) (command ""))
         (command "_.BACTION" (entlast) ss "" "_non" '(150.0 1100.0))
         (while (> (getvar "CMDACTIVE") 0) (command ""))
         ;; 3. LatTrongNgoai: duong lat nam ngang o giua tuong (y = -thk/2)
         (command "_.BPARAMETER" "_F" "_N" "LatTrongNgoai"
                  "_non" (list -500.0 y) "_non" (list 500.0 y) "_non" (list 650.0 y) "1")
         (while (> (getvar "CMDACTIVE") 0) (command ""))
         (setq ss (ssadd par ss))   ; lat ca tham so Rong -> tam scale lat theo
         (command "_.BACTION" (entlast) ss "" "_non" (list 650.0 (- y 150.0)))
         (while (> (getvar "CMDACTIVE") 0) (command ""))
         (command "_.BSAVE")
         (command "_.BCLOSE")
         (while (> (getvar "CMDACTIVE") 0) (command ""))
       )
    )
  )
  (if (= 1 (getvar "BLOCKEDITOR"))
    (progn (command "_.BCLOSE") (while (> (getvar "CMDACTIVE") 0) (command "_D"))))
  (setvar "CMDECHO" cm)
  (and (not (vl-catch-all-error-p r)) (ct:isdyn nm))
)

(defun ct:isdyn (nm / b)
  (setq b (vl-catch-all-apply 'vla-item
            (list (vla-get-blocks (vla-get-activedocument (vlax-get-acad-object))) nm)))
  (and (not (vl-catch-all-error-p b)) (= :vlax-true (vla-get-IsDynamicBlock b)))
)

;;; Tao (neu chua co) block cua nc canh cho tuong day thk. Tra ve ten block.
(defun ct:mkblock (nc thk / nm)
  (setq nm (strcat "CT_CUA_" (itoa nc) "C_T" (itoa (fix (+ thk 0.5)))))
  (if (not (tblsearch "BLOCK" nm))
    (progn
      (ct:mklayer "NETMANH" 44)            ; net manh mau nau
      (entmake (list '(0 . "BLOCK") (cons 2 nm) '(70 . 0) '(10 0.0 0.0 0.0)))
      (ct:geom nc)
      (entmake '((0 . "ENDBLK")))
      (if (and *CT:DYN* (not (ct:dynamize nm thk)))
        (progn
          (setq *CT:DYN* nil)
          (princ "\nKhong tao duoc block dong, dung block thuong (dao cua bang B/H hoac lenh DC).")
        )
      )
    )
  )
  nm
)

;;; ---------- block cua cua ban ----------
;;; Dam bao block nm co trong ban ve. Lan dau dung trong moi ban ve thi nap (hoac nap lai)
;;; dinh nghia tu file nm.dwg, de ban ve cu cung nhan ban block moi nhat.
;;; *CT:NAPBLK* la bien rieng cua tung ban ve. Tra ve T neu block co trong ban ve.
(defun ct:userblk (nm / fn)
  (if (and (not (member nm *CT:NAPBLK*))
           (setq fn (cond ((findfile (strcat nm ".dwg")))
                          ((findfile (strcat *CT:BLKDIR* nm ".dwg"))))))
    (progn
      ;; "ten=file" = dinh nghia lai block tu file; khong chen, huy o buoc chon diem
      (command "_.-INSERT" (strcat nm "=" fn))
      (while (> (getvar "CMDACTIVE") 0)
        (if (wcmatch (strcase (getvar "LASTPROMPT")) "*REDEFINE*,*DINH NGHIA*")
          (command "_Y")
          (command)))
      (setq *CT:NAPBLK* (cons nm *CT:NAPBLK*))
    )
  )
  (if (tblsearch "BLOCK" nm) T)
)

(defun ct:userdoor-p (e)
  (wcmatch (strcase (ct:effname e)) "CUADI910_DONG,CUADI_#C_DONG")
)

;;; Chen cua 1 canh (block dong). f = mep lo phia ban le, tren mat tuong phia +n;
;;; u = phuong tuong, n = phap tuyen "Tren"; s = +1/-1 lo keo theo +u/-u;
;;; duoi = T neu mo ve phia -n. Block luon chen xoay theo u, khong lat ty le:
;;; goc chen = mep lo phia +u, tren mat +n; lat bang thuoc tinh dong.
(defun ct:put-userdoor (nm f u s duoi w thk / ip o e)
  (setq ip (if (> s 0) (ct:v+ f (ct:v* u w)) f))
  (setq o (vla-InsertBlock
            (vla-get-ModelSpace (vla-get-ActiveDocument (vlax-get-acad-object)))
            (vlax-3d-point ip) nm 1.0 1.0 1.0 (angle '(0.0 0.0) u)))
  (vla-put-Layer o *CT:LAYCUA*)
  (setq e (vlax-vla-object->ename o))
  ;; thu tu: be day tuong, be rong, roi moi lat
  (ct:dynprop e "DayTuong" thk)
  (ct:dynprop e "Rong" w)
  (if (> s 0) (ct:dynprop e "LatTraiPhai" 1))
  (if duoi (ct:dynprop e "LatTrenDuoi" 1))
  e
)

;;; ---------- thuoc tinh dong ----------
(defun ct:dynprop (e pname val / o r)
  (setq o (vlax-ename->vla-object e) r nil)
  (if (= :vlax-true (vla-get-IsDynamicBlock o))
    (foreach p (vlax-invoke o 'GetDynamicBlockProperties)
      (if (= (strcase (vla-get-PropertyName p)) (strcase pname))
        (progn
          (if val (vl-catch-all-apply 'vla-put-Value (list p (vlax-make-variant val (if (= (type val) 'INT) vlax-vbInteger vlax-vbDouble)))))
          (setq r (vlax-variant-value (vla-get-Value p)))
        )
      )
    )
  )
  r
)

(defun ct:effname (e / o)
  (setq o (vlax-ename->vla-object e))
  (if (vlax-property-available-p o 'EffectiveName) (vla-get-EffectiveName o) (cdr (assoc 2 (entget e))))
)

;;; ---------- dao cua ----------
(defun ct:door-p (e / ed)
  (and e (setq ed (entget e))
       (= (cdr (assoc 0 ed)) "INSERT")
       (or (wcmatch (strcase (ct:effname e)) "CT_CUA_#C_T*") (ct:userdoor-p e)))
)

(defun ct:flip (e mode / v ed sx sy r ins ly thk nm xd lx)
  (cond
   ((ct:userdoor-p e)
    ;; block cua dong: Banle = LatTraiPhai, Huong = LatTrenDuoi
    (setq nm (if (= mode "Huong") "LatTrenDuoi" "LatTraiPhai")
          v  (ct:dynprop e nm nil))
    (if v (ct:dynprop e nm (if (= v 0) 1 0)))
   )
   ((setq v (ct:dynprop e (if (= mode "Huong") "LatTrongNgoai" "LatTraiPhai") nil))
    (ct:dynprop e (if (= mode "Huong") "LatTrongNgoai" "LatTraiPhai") (if (= v 0) 1 0)))
   (T
      ;; block thuong: lat bang ty le am
      (setq ed (entget e) sx (cdr (assoc 41 ed)) sy (cdr (assoc 42 ed))
            r (cdr (assoc 50 ed)) ins (cdr (assoc 10 ed)) nm (ct:effname e))
      (if (= mode "Huong")
        (progn
          (setq thk (atof (substr nm (+ 2 (vl-string-search "_T" nm))))
                ly  (ct:v* (list (cos (+ r (/ pi 2))) (sin (+ r (/ pi 2))) 0.0) (if (< sy 0) -1.0 1.0)))
          (entmod (subst (cons 42 (- sy)) (assoc 42 ed)
                    (subst (cons 10 (ct:v- ins (ct:v* ly thk))) (assoc 10 ed) ed)))
        )
        (entmod (subst (cons 41 (- sx)) (assoc 41 ed) ed))
      )
   )
  )
  (entupd e)
)

;;; ---------- hop thoai ----------
(defun ct:write-dcl (/ fn f)
  (setq fn (vl-filename-mktemp "ctcua.dcl") f (open fn "w"))
  (foreach l
    '("ctcua : dialog { label = \"Chen cua vao tuong\";"
      " : row {"
      "  : boxed_radio_column { label = \"Loai\"; key = \"loai\";"
      "    : radio_button { key = \"di\"; label = \"Cua di\"; }"
      "    : radio_button { key = \"so\"; label = \"Cua so\"; } }"
      "  : boxed_radio_column { label = \"So canh\"; key = \"socanh\";"
      "    : radio_button { key = \"n1\"; label = \"1 canh\"; }"
      "    : radio_button { key = \"n2\"; label = \"2 canh\"; }"
      "    : radio_button { key = \"n3\"; label = \"3 canh\"; }"
      "    : radio_button { key = \"n4\"; label = \"4 canh\"; } }"
      " }"
      " : row {"
      "  : boxed_radio_column { label = \"Ban le\"; key = \"banle\";"
      "    : radio_button { key = \"trai\"; label = \"Trai\"; }"
      "    : radio_button { key = \"phai\"; label = \"Phai\"; } }"
      "  : boxed_radio_column { label = \"Huong mo\"; key = \"huong\";"
      "    : radio_button { key = \"tren\"; label = \"Tren\"; }"
      "    : radio_button { key = \"duoi\"; label = \"Duoi\"; } }"
      " }"
      " : edit_box { key = \"rong\"; label = \"Be rong (mm):\"; edit_width = 8; }"
      " : text { label = \"Tuong dung: Trai = phia duoi, Tren = phia trai\"; }"
      " ok_cancel;"
      "}")
    (write-line l f)
  )
  (close f)
  fn
)

(defun ct:dlg-mode (loai)
  (mode_tile "banle" (if (= loai "di") 0 1))
  (mode_tile "huong" (if (= loai "di") 0 1))
)

;;; tra ve (loai socanh banle huong rong) hoac nil
(defun ct:dialog (/ fn id loai nc res)
  (setq fn (ct:write-dcl) id (load_dialog fn))
  (if (and (>= id 0) (new_dialog "ctcua" id))
    (progn
      (setq loai (nth 0 *CT:OPT*) nc (nth 1 *CT:OPT*))
      (set_tile "loai" loai)
      (set_tile "socanh" (strcat "n" (itoa nc)))
      (set_tile "banle" (nth 2 *CT:OPT*))
      (set_tile "huong" (nth 3 *CT:OPT*))
      (set_tile "rong" (rtos (ct:wdef loai nc) 2 0))
      (ct:dlg-mode loai)
      (action_tile "loai"
        "(setq loai $value) (ct:dlg-mode loai) (set_tile \"rong\" (rtos (ct:wdef loai nc) 2 0))")
      (action_tile "socanh"
        "(setq nc (atoi (substr $value 2))) (set_tile \"rong\" (rtos (ct:wdef loai nc) 2 0))")
      (action_tile "accept"
        "(setq res (list (get_tile \"loai\") (atoi (substr (get_tile \"socanh\") 2)) (get_tile \"banle\") (get_tile \"huong\") (atof (get_tile \"rong\")))) (done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (start_dialog)
    )
    (princ "\nKhong mo duoc hop thoai.")
  )
  (if (>= id 0) (unload_dialog id))
  (vl-file-delete fn)
  res
)

;;; Tim net tuong gan nhat quanh diem click (bo qua truc, kich thuoc, cua, text)
(defun ct:wall-near (p / d ss i e dd best bd)
  (setq d *CT:MAXT*)
  (setq ss (ssget "_C" (ct:v- p (list d d 0.0)) (ct:v+ p (list d d 0.0))
                  (list '(0 . "LINE,LWPOLYLINE,POLYLINE")
                        '(-4 . "<NOT") (cons 8 (strcat "*TRUC*,*AXIS*,*DIM*,*KICH*,*TEXT*," *CT:LAYCUA*)) '(-4 . "NOT>"))))
  (if ss
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq e (ssname ss i) i (1+ i)
              dd (distance p (vlax-curve-getClosestPointTo e p)))
        (if (or (null bd) (< dd bd)) (setq bd dd best e))
      )
    )
  )
  best
)

;;; ---------- dat 1 cua tai diem click ----------
;;; opt = (loai nc banle huong w). Tra ve ename cua (cua di) hoac T, nil neu loi
(defun ct:place (pk opt / loai nc banle huong w eA lay u n r eB pa pb nb thk
                       a1 a2 b1 b2 fplus fminus k nm res i d1 s p2 ha hb sw L1 L2)
  (setq loai (nth 0 opt) nc (nth 1 opt) banle (nth 2 opt) huong (nth 3 opt) w (nth 4 opt))
  (setq eA (ct:curve-at pk nil))
  (if (not eA) (setq eA (ct:wall-near pk)))
  ;; tuong ve bang VT la polyline kin (de hatch): pha ra LINE roi moi cat cua
  (if (and eA (= (cdr (assoc 0 (entget eA))) "LWPOLYLINE")
           (= 1 (logand 1 (cdr (assoc 70 (entget eA))))))
    (progn
      (command "_.EXPLODE" eA)
      (while (> (getvar "CMDACTIVE") 0) (command ""))
      (setq eA (ct:curve-at pk nil))
      (if (not eA) (setq eA (ct:wall-near pk)))))
  (if (not (ct:curve-p eA))
    (progn (princ (strcat "\nKhong co net tuong gan diem click (click cach net tuong duoi " (rtos *CT:MAXT* 2 0) " mm).")) nil)
    (progn
      (setq pa  (vlax-curve-getClosestPointTo eA pk)
            u   (ct:tan eA pa)
            lay (cdr (assoc 8 (entget eA))))
      ;; chuan hoa: u huong sang phai (hoac len tren neu tuong dung)
      (if (or (< (car u) -1e-9) (and (< (abs (car u)) 1e-9) (< (cadr u) 0)))
        (setq u (ct:v* u -1.0)))
      (setq n (ct:perp u)                     ; n = phia "Tren"
            r (ct:find-other pa u lay))
      (if (null r)
        (progn
          (princ (strcat "\nKhong tu tim thay net tuong con lai (cung layer " lay
                         ", day <= " (rtos *CT:MAXT* 2 0) ")."))
          (setq eB (car (entsel "\nChon net tuong ben kia: ")))
          (if (ct:curve-p eB) (setq r (list eB (vlax-curve-getClosestPointTo eB pa))))
        )
      )
      (if (null r)
        (progn (princ "\nHuy.") nil)
        (progn
          (setq eB (car r) pb (cadr r))
          ;; diem click = CHAN CUA (mep lo phia ban le) -> doi ve tam lo
          ;; ban le Trai / cua so: lo keo sang phai (+u); ban le Phai: lo keo sang trai
          (if (null w)
            (progn
              ;; hoi huong + be rong: keo chuot theo tuong roi go so, Enter = mac dinh sang phai/len
              (setq p2 (getpoint pa (strcat "\nKeo chuot theo huong cua roi go be rong <"
                                            (rtos (ct:wdef "di" nc) 2 0) ">: ")))
              (setq s (if p2 (ct:dot (ct:v- p2 pa) u) (ct:wdef "di" nc)))
              (if (< (abs s) 1.0) (setq s (ct:wdef "di" nc)))
              (setq w (abs s)
                    banle (if (> s 0) "trai" "phai")
                    s (if (> s 0) 1.0 -1.0))
              (ct:setw "di" nc w)
            )
            (setq s (if (and (= loai "di") (= banle "phai")) -1.0 1.0))
          )
          (setq ha pa hb pb)                  ; 2 mep khuon phia ban le (2 mat tuong)
          (setq pa (ct:v+ pa (ct:v* u (* s (/ w 2.0))))
                pb (ct:v+ pb (ct:v* u (* s (/ w 2.0)))))
          (setq thk (distance pa pb)
                nb (ct:unit (ct:v- pb pa))
                a1 (ct:v- pa (ct:v* u (/ w 2.0))) a2 (ct:v+ pa (ct:v* u (/ w 2.0)))
                b1 (ct:v- pb (ct:v* u (/ w 2.0))) b2 (ct:v+ pb (ct:v* u (/ w 2.0))))
          (if (> (ct:dot nb n) 0) (setq fplus pb fminus pa) (setq fplus pa fminus pb))
          (ct:begin)
          (ct:mklayer *CT:LAYCUA* 3)
          ;; 1. cat tuong
          (ct:break eA a1 a2)
          (setq eB (ct:reacquire eB b1 b2))
          (if eB (ct:break eB b1 b2))
          ;; 2. bit dau tuong
          (ct:line a1 b1 lay) (setq L1 (entlast))
          (ct:line a2 b2 lay) (setq L2 (entlast))
          ;; 3. ve cua
          (cond
           ((and (= loai "di") (ct:userblk (ct:blkname nc)))
            ;; cua 1-4 canh: dung block dong cuadi910_dong / cuadi_Nc_dong
            (setq res (ct:put-userdoor (ct:blkname nc)
                        (if (> (ct:dot (ct:v- hb ha) n) 0) hb ha)   ; mep lo tren mat +n
                        u s (= huong "duoi") w thk))
            (ct:tag res L1 L2)                ; tuong keo theo khi doi be rong cua
           )
           ((= loai "di")
            (progn
              (setq nm (ct:mkblock nc thk))
              (if (ct:isdyn nm)
                (progn
                  ;; block dong: chen ty le 1 o mat tuong phia +n, roi dat thuoc tinh
                  (entmake (list '(0 . "INSERT") (cons 2 nm) (cons 8 *CT:LAYCUA*)
                                 (cons 10 fplus) '(41 . 1.0) '(42 . 1.0) '(43 . 1.0)
                                 (cons 50 (angle '(0.0 0.0) u))))
                  (setq res (entlast))
                  (ct:dynprop res "Rong" w)
                  (if (= banle "phai") (ct:dynprop res "LatTraiPhai" 1))
                  (if (= huong "duoi") (ct:dynprop res "LatTrongNgoai" 1))
                )
                (progn
                  ;; block thuong: ty le = w/1000
                  (setq k (/ w 1000.0))
                  (entmake (list '(0 . "INSERT") (cons 2 nm) (cons 8 *CT:LAYCUA*)
                                 (cons 10 fplus) (cons 41 k) (cons 42 k) (cons 43 k)
                                 (cons 50 (angle '(0.0 0.0) u))))
                  (setq res (entlast))
                  (if (= banle "phai") (ct:flip res "Banle"))
                  (if (= huong "duoi") (ct:flip res "Huong"))
                )
              )
            ))
           (T
              ;; cua so: 4 net + vach chia canh
              (foreach d1 (list 0.0 (/ thk 3.0) (/ (* 2.0 thk) 3.0) thk)
                (ct:line (ct:v+ a1 (ct:v* nb d1)) (ct:v+ a2 (ct:v* nb d1)) *CT:LAYCUA*))
              (setq i 1)
              (repeat (1- nc)
                (setq d1 (ct:v+ a1 (ct:v* u (* w (/ (float i) nc)))))
                (ct:line (ct:v+ d1 (ct:v* nb (/ thk 3.0))) (ct:v+ d1 (ct:v* nb (/ (* 2.0 thk) 3.0))) *CT:LAYCUA*)
                (setq i (1+ i))
              )
              (setq res T)
           )
          )
          (ct:end nil)
          res
        )
      )
    )
  )
)

;;; ---------- lenh VC ----------
(defun c:VCT (/ *error* opt p lastd)
  (defun *error* (msg)
    (ct:end T)
    (if (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*EXIT*,*BREAK*"))
      (princ (strcat "\nLoi: " msg)))
    (princ)
  )
  (if (= 0 (getvar "WORLDUCS"))
    (princ "\nHay chuyen ve UCS World (UCS > W) roi chay lai.")
    (if (setq opt (ct:dialog))
      (progn
        (setq *CT:OPT* (list (nth 0 opt) (nth 1 opt) (nth 2 opt) (nth 3 opt)))
        (ct:setw (nth 0 opt) (nth 1 opt) (nth 4 opt))
        (setq p T)
        (while p
          (initget "Banle Huong")
          (setq p (getpoint "\nClick CHAN CUA tren tuong <Enter = ket thuc>: "))
          (cond
            ((null p) nil)
            ((= (type p) 'STR)
             (if (= (type lastd) 'ENAME) (ct:flip lastd p) (princ "\nChua co cua di de dao.")))
            (T (setq lastd (ct:place p opt)))
          )
        )
      )
    )
  )
  (princ)
)

;;; ---------- lenh VC (don gian): so canh -> click mep cua -> Enter ----------
(if (not *CT:NC*) (setq *CT:NC* 1))
(defun c:VC (/ *error* nc p)
  (defun *error* (msg)
    (ct:end T)
    (if (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*EXIT*,*BREAK*"))
      (princ (strcat "\nLoi: " msg)))
    (princ)
  )
  (if (= 0 (getvar "WORLDUCS"))
    (princ "\nHay chuyen ve UCS World (UCS > W) roi chay lai.")
    (progn
      ;; mac dinh luon la 1 canh (block cua dong cuadi910_dong)
      (initget 6)
      (setq nc (getint "\nSo canh cua [1/2/3/4] <1>: "))
      (if (null nc) (setq nc 1))
      (if (> nc 4) (setq nc 4))
      (while (setq p (getpoint "\nClick MEP CUA tren tuong <Enter = ket thuc>: "))
        (ct:place p (list "di" nc "trai" "tren" nil))
      )
    )
  )
  (princ)
)

;;; ---------- lenh DC ----------
(defun c:DC (/ s k)
  (while (setq s (entsel "\nChon cua can dao <Ket thuc>: "))
    (if (ct:door-p (car s))
      (progn
        (initget "Banle Huong")
        (setq k (getkword "\nDao [Banle (trai-phai)/Huong (tren-duoi)] <Banle>: "))
        (ct:flip (car s) (if (= k "Huong") "Huong" "Banle"))
      )
      (princ "\nDoi tuong nay khong phai cua tao bang lenh VC.")
    )
  )
  (princ)
)

;;; ---------- TUONG KEO THEO CUA ----------
;;; Moi cua di dat bang VC duoc gan xdata "CT_CUA": handle cua chinh no + handle
;;; 2 net bit dau tuong. Sau moi lenh (keo grip, MOVE, lat...), reactor do lai
;;; lo cua tu hinh hoc block va dua 2 net bit dau + cac net tuong noi vao chung
;;; den dung mep lo moi. Khong luu vi tri cu: net bit dau la "su that", nen UNDO
;;; cung tu khop lai.
(defun ct:tag (door L1 L2 / )
  (if (not (tblsearch "APPID" "CT_CUA")) (regapp "CT_CUA"))
  (if (and (= (type door) 'ENAME) L1 L2)
    (entmod (append (entget door)
                    (list (list -3 (list "CT_CUA"
                                         (cons 1000 (cdr (assoc 5 (entget door))))
                                         (cons 1005 (cdr (assoc 5 (entget L1))))
                                         (cons 1005 (cdr (assoc 5 (entget L2))))))))))
)

;;; khoang x cua cac LINE KHUON (nam tron trong dai tuong y = -thk..0) trong
;;; dinh nghia block (toa do block) -> (xmin xmax) = 2 mep lo cua
(defun ct:blk-xrange (bn thk / e d lo hi x y1 y2)
  (setq e (tblobjname "BLOCK" bn))
  (while (setq e (entnext e))
    (setq d (entget e))
    (if (and (= (cdr (assoc 0 d)) "LINE")
             (setq y1 (caddr (assoc 10 d)) y2 (caddr (assoc 11 d)))
             (<= (- -1.0 thk) (min y1 y2)) (<= (max y1 y2) 1.0))
      (foreach x (list (cadr (assoc 10 d)) (cadr (assoc 11 d)))
        (if (or (null lo) (< x lo)) (setq lo x))
        (if (or (null hi) (> x hi)) (setq hi x)))))
  (if lo (list lo hi))
)

;;; cac LINE (layer lay, khac excl) co 1 dau trung diem q -> list (ename . 10/11)
(defun ct:ends-at (q lay excl / t0 ss i e d r k)
  (setq t0 0.5)
  (foreach k '(10 11)
    (if (setq ss (ssget "_X" (list '(0 . "LINE") (cons 8 lay)
                                 '(-4 . ">,>,*") (list k (- (car q) t0) (- (cadr q) t0) 0.0)
                                 '(-4 . "<,<,*") (list k (+ (car q) t0) (+ (cadr q) t0) 0.0))))
      (progn
        (setq i 0)
        (repeat (sslength ss)
          (setq e (ssname ss i) i (1+ i))
          (if (not (eq e excl)) (setq r (cons (cons e k) r)))))))
  r
)

;;; dua 1 net bit dau (va net tuong noi vao no) di doan dv
(defun ct:shift-cap (L dv / d lay p10 p11 ok lst x de q qn other)
  (setq d (entget L) lay (cdr (assoc 8 d))
        p10 (cdr (assoc 10 d)) p11 (cdr (assoc 11 d)) ok T lst nil)
  (foreach q (list p10 p11)
    (foreach x (ct:ends-at q lay L)
      (setq de (entget (car x))
            other (cdr (assoc (if (= (cdr x) 10) 11 10) de))
            qn (ct:v+ (cdr (assoc (cdr x) de)) dv))
      ;; khong cho net tuong bi dao chieu / ngan duoi 1 mm
      (if (or (< (distance other qn) 1.0)
              (< (ct:dot (ct:v- (cdr (assoc (cdr x) de)) other) (ct:v- qn other)) 0))
        (setq ok nil)
        (setq lst (cons (list (car x) (cdr x) qn) lst)))))
  (if ok
    (progn
      (foreach x lst
        (setq de (entget (car x)))
        (entmod (subst (cons (cadr x) (caddr x)) (assoc (cadr x) de) de)))
      (entmod (subst (cons 10 (ct:v+ p10 dv)) (assoc 10 d)
                (subst (cons 11 (ct:v+ p11 dv)) (assoc 11 d) d)))
      T)
    (progn (princ "\nCUA_TUONG: lo cua vuot qua doan tuong, khong keo tuong duoc.") nil))
)

;;; dong bo tuong cho 1 cua
(defun ct:sync-door (e / d xd hd L1 L2 ip u n sx xr R c t1 t2 m1 m2 tg dir1 dir2 tmp)
  (setq d (entget e '("CT_CUA"))
        xd (cdr (cadr (assoc -3 d))))
  (cond
    ((null xd) nil)
    ;; cua COPY ra: handle khong khop -> bo xdata, khong dung tuong cua goc
    ((/= (cdr (assoc 1000 xd)) (cdr (assoc 5 d)))
     (entmod (append (vl-remove (assoc -3 d) d) '((-3 ("CT_CUA"))))))
    (T
     (setq hd (vl-remove-if-not '(lambda (x) (= (car x) 1005)) xd)
           L1 (handent (cdr (car hd))) L2 (handent (cdr (cadr hd))))
     (if (and L1 L2 (entget L1) (entget L2)
              (setq xr (ct:blk-xrange (cdr (assoc 2 d))
                                      (cond ((ct:dynprop-get e "DayTuong")) (*CT:MAXT*)))))
       (progn
         (setq ip (cdr (assoc 10 d))
               u  (list (cos (cdr (assoc 50 d))) (sin (cdr (assoc 50 d))) 0.0)
               n  (ct:perp u)
               sx (cdr (assoc 41 d))
               R  (abs (* sx (- (cadr xr) (car xr))))
               c  (* sx (/ (+ (car xr) (cadr xr)) 2.0)))
         ;; vi tri 2 net bit dau doc theo u
         (setq m1 (ct:mid (cdr (assoc 10 (entget L1))) (cdr (assoc 11 (entget L1))))
               m2 (ct:mid (cdr (assoc 10 (entget L2))) (cdr (assoc 11 (entget L2))))
               dir1 (ct:unit (ct:v- (cdr (assoc 11 (entget L1))) (cdr (assoc 10 (entget L1)))))
               t1 (ct:dot (ct:v- m1 ip) u) t2 (ct:dot (ct:v- m2 ip) u))
         (if (> t1 t2) (setq tmp L1 L1 L2 L2 tmp tmp t1 t1 t2 t2 tmp))
         ;; chi keo khi cua van nam tren tuong do (khong xoay, khong roi xa)
         (if (and (< (abs (ct:dot dir1 u)) 0.01)
                  (< (abs (ct:dot (ct:v- m1 ip) n)) (+ *CT:MAXT* 50.0)))
           (progn
             (if (> (abs (- (- c (/ R 2.0)) t1)) 0.5)
               (ct:shift-cap L1 (ct:v* u (- (- c (/ R 2.0)) t1))))
             (if (> (abs (- (+ c (/ R 2.0)) t2)) 0.5)
               (ct:shift-cap L2 (ct:v* u (- (+ c (/ R 2.0)) t2))))))))))
)

(defun ct:dynprop-get (e pname / r)
  (foreach p (vlax-invoke (vlax-ename->vla-object e) 'GetDynamicBlockProperties)
    (if (= (strcase (vla-get-PropertyName p)) (strcase pname))
      (setq r (vlax-variant-value (vla-get-Value p)))))
  r
)

(defun ct:sync-all (/ ss i)
  (if (setq ss (ssget "_X" '((0 . "INSERT") (-3 ("CT_CUA")))))
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (vl-catch-all-apply 'ct:sync-door (list (ssname ss i)))
        (setq i (1+ i)))))
)

(defun ct:rx-cb (rx args)
  (if (not (wcmatch (strcase (car args)) "*UNDO,U,REDO,MREDO,SAVE*,QSAVE,CLOSE*,PLOT*,ZOOM,PAN,REGEN*"))
    (vl-catch-all-apply 'ct:sync-all nil))
)
(if *CT:RX* (vlr-remove *CT:RX*))
(setq *CT:RX* (vlr-command-reactor "CT_CUA"
                '((:vlr-commandEnded . ct:rx-cb))))
;;; lenh tay: dong bo lai tuong (vd sau khi sua be rong o bang Properties)
(defun c:CTT () (ct:sync-all) (princ))

(princ "\nCUA_TUONG da tai. Lenh: VC (chen cua nhanh), VCT (hop thoai, co cua so), DC (dao cua).")
(princ)
