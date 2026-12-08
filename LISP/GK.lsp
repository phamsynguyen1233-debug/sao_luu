;;; ==================================================================
;;; GK - GHEP KHUNG TU DONG  v5  (mau theo TK MUONG KT va MUONG CHINH MY KT)
;;;
;;; Cach dung (vao Layout co block khung, vd "khung nhat vuong"):
;;;   GK -> chon BLOCK KHUNG -> chon loai [Tracdoc/tracNgang/Khoiluong/Binhdo]
;;;      -> quet chon ban ve trong Model -> Enter. Xong.
;;;   Binhdo: quet chon vung co tim tuyen (1 hoac nhieu tuyen cung luc).
;;;   Ten tuyen tu nhan (chu so tuyen gan ban ve / leader layer TENTUYEN).
;;;   Moi tuyen 1 hang; trac doc -> trac ngang -> khoi luong noi tiep ben phai.
;;; Go U de huy ca luot.
;;; ==================================================================
(vl-load-com)

;; ---------------- tien ich ----------------
(defun gk:bb (o / a b)
  (vla-GetBoundingBox o 'a 'b)
  (setq a (vlax-safearray->list a) b (vlax-safearray->list b))
  (list (list (car a) (cadr a)) (list (car b) (cadr b))))
(defun gk:hit (a b g)
  (and (<= (- (caar a) g) (+ (caadr b) g)) (<= (- (caar b) g) (+ (caadr a) g))
       (<= (- (cadar a) g) (+ (cadadr b) g)) (<= (- (cadar b) g) (+ (cadadr a) g))))
(defun gk:join (a b) (list (mapcar 'min (car a) (car b)) (mapcar 'max (cadr a) (cadr b))))
(defun gk:w (b) (- (caadr b) (caar b)))
(defun gk:h (b) (- (cadadr b) (cadar b)))
(defun gk:cen (b) (list (* 0.5 (+ (caar b) (caadr b))) (* 0.5 (+ (cadar b) (cadadr b))) 0.0))
(defun gk:in (p b) (and (>= (car p) (caar b)) (<= (car p) (caadr b)) (>= (cadr p) (cadar b)) (<= (cadr p) (cadadr b))))
(defun gk:area (b) (* (max 1e-6 (gk:w b)) (max 1e-6 (gk:h b))))
(defun gk:fl5 (x) (* 5.0 (fix (/ x 5.0))))
(defun gk:doc () (vla-get-ActiveDocument (vlax-get-acad-object)))
(defun gk:blk (name) (vla-get-Block (vla-Item (vla-get-Layouts (gk:doc)) name)))

;; tach doi tuong thanh tung cum
(defun gk:cluster (ss g / i bb boxes res cur rest chg nb)
  (setq i 0)
  (while (< i (sslength ss))
    (setq bb (vl-catch-all-apply 'gk:bb (list (vlax-ename->vla-object (ssname ss i)))))
    (if (not (vl-catch-all-error-p bb)) (setq boxes (cons bb boxes)))
    (setq i (1+ i)))
  (setq boxes (vl-sort boxes '(lambda (a b) (< (caar a) (caar b)))))
  (while boxes
    (setq cur (car boxes) boxes (cdr boxes) chg T)
    (while chg
      (setq chg nil rest nil)
      (foreach b boxes (if (gk:hit cur b g) (setq cur (gk:join cur b) chg T) (setq rest (cons b rest))))
      (setq boxes (reverse rest)))
    (setq res (cons cur res)))
  (setq chg T)
  (while chg
    (setq chg nil nb nil)
    (while res
      (setq cur (car res) res (cdr res) rest nil)
      (foreach b res (if (gk:hit cur b g) (setq cur (gk:join cur b) chg T) (setq rest (cons b rest))))
      (setq nb (cons cur nb) res rest))
    (setq res nb))
  res)

;; gop cum nho (chu, tieu de) vao cum lon ngay tren/duoi
(defun gk:absorb (lst / chg res a big tol gapy)
  (setq chg T)
  (while chg
    (setq chg nil res nil)
    (while lst
      (setq a (car lst) lst (cdr lst) big nil)
      (foreach b (append lst res)
        (if (and (not big) (< (gk:area a) (* 0.1 (gk:area b))))
          (progn
            (setq tol (* 0.05 (gk:w b))
                  gapy (max (- (cadar a) (cadadr b)) (- (cadar b) (cadadr a)) 0.0))
            (if (and (>= (caar a) (- (caar b) tol)) (<= (caadr a) (+ (caadr b) tol)) (< gapy (* 0.3 (gk:h b))))
              (setq big b)))))
      (if big
        (progn (setq chg T)
          (if (member big lst) (setq lst (subst (gk:join big a) big lst)) (setq res (subst (gk:join big a) big res))))
        (setq res (cons a res))))
    (setq lst res))
  lst)

(defun gk:sort (lst / tol)
  (setq tol (* 0.5 (apply 'min (mapcar 'gk:h lst))))
  (vl-sort lst '(lambda (a b / ya yb)
     (setq ya (cadr (gk:cen a)) yb (cadr (gk:cen b)))
     (if (> (abs (- ya yb)) tol) (> ya yb) (< (caar a) (caar b))))))

;; ---------------- ty le theo mau KT ----------------
;; base: ty le chuan; cap: ty le lon nhat. Ban ve nho thi phong to (lam tron 5).
;; small = T: tuyen ngan (trac doc nam gon 1 to) -> luon lay vua khung chia 1.1
(defun gk:scale (b base cap vw vh small / fit)
  (setq fit (min (/ vw (max 1e-6 (gk:w b))) (/ vh (max 1e-6 (gk:h b)))))
  (if small (* gk:*k* (gk:fl5 (/ (min cap (/ fit 1.1)) gk:*k*))) base))

;; item = (tam rong cao tyle xoay bbox s0 s1)
(defun gk:mk (b sf) (list (gk:cen b) (gk:w b) (gk:h b) sf 0.0 b))

;; Trac doc / trac ngang / KL: gop cac ban ve lien tiep vao 1 to neu vua o ty le chuan,
;; ban ve qua dai cat ngang, qua cao cat doc.
;; Trac doc / trac ngang / KL: gop ban ve lien tiep vao 1 to neu vua o ty le chuan,
;; ban ve qua dai cat ngang (tu trai), qua cao cat doc (tu tren) o ty le chuan.
;; Cac to con lai dung chung 1 ty le (phong to neu ban ve nho, lam tron 5).
(defun gk:items-trac (boxes base cap vw vh small / items mw mh cur u n i pw ph x0 y0 sfc)
  (setq mw (* 0.97 (/ vw base)) mh (* 0.97 (/ vh base))
        pw (* 0.98 (/ vw base)) ph (* 0.98 (/ vh base))
        boxes (gk:sort (gk:absorb boxes)))
  (foreach b boxes
    (cond
      ((or (> (gk:w b) mw) (> (gk:h b) mh))
       (if cur (setq items (cons (list cur nil) items) cur nil))
       (if (> (gk:w b) mw)
         (progn (setq n (1+ (fix (/ (- (gk:w b) 1e-6) pw))) i 0 x0 (caar b))
           (repeat n
             (setq items (cons (list (list (list (+ x0 (* i pw)) (cadar b)) (list (+ x0 (* (1+ i) pw)) (cadadr b))) T) items) i (1+ i))))
         (progn (setq n (1+ (fix (/ (- (gk:h b) 1e-6) ph))) i 0 y0 (cadadr b))
           (repeat n
             (setq items (cons (list (list (list (caar b) (- y0 (* (1+ i) ph))) (list (caadr b) (- y0 (* i ph)))) T) items) i (1+ i))))))
      ((null cur) (setq cur b))
      (T (setq u (gk:join cur b))
         (if (and (<= (gk:w u) mw) (<= (gk:h u) mh)) (setq cur u) (setq items (cons (list cur nil) items) cur b)))))
  (if cur (setq items (cons (list cur nil) items)))
  (setq items (reverse items) sfc nil)
  (if (and (= small 'TD) (= (length items) 1) (not (cadar items))) (setq small T))
  (if (= small 'TD) (setq small nil))
  (foreach it items (if (not (cadr it)) (setq sfc (if sfc (min sfc (gk:scale (car it) base cap vw vh small)) (gk:scale (car it) base cap vw vh small)))))
  (mapcar '(lambda (it) (gk:mk (car it) (if (cadr it) base sfc))) items))

;; Trac ngang: moi to 4 mat cat (dem theo chu "Coc ..."), thu tu tren->duoi, trai->phai.
;; Cum it mat cat thi gop cum ke tiep cho du 4; cum >4 mat cat thi cat ngang thanh dai 4.
;; To cuoi con le 1-3 mat cat gom vao 1 khung. Ty le chung cho ca tuyen.
(defun gk:fitb (b vw vh) (min (/ vw (max 1e-6 (gk:w b))) (/ vh (max 1e-6 (gk:h b)))))
(defun gk:ncoc (b cocs / n) (setq n 0) (foreach c cocs (if (gk:in (car c) b) (setq n (1+ n)))) n)
(defun gk:items-tn (boxes cocs base cap vw vh small / lst gs cur cn n m i hh y0 sfc sf)
  (setq boxes (gk:sort (gk:absorb boxes)))
  ;; tach cum qua 4 mat cat
  (foreach b boxes
    (setq n (gk:ncoc b cocs))
    (if (> n 4)
      (progn (setq m (/ (+ n 3) 4) hh (/ (gk:h b) m) y0 (cadadr b) i 0)
        (repeat m
          (setq lst (cons (list (list (list (caar b) (- y0 (* (1+ i) hh))) (list (caadr b) (- y0 (* i hh)))) 4) lst) i (1+ i))))
      (if (> n 0) (setq lst (cons (list b n) lst)))))
  (setq lst (reverse lst) cn 0)
  ;; gop cum cho du 4 mat cat / to
  (foreach x lst
    (if (and cur (> (+ cn (cadr x)) 4)) (setq gs (cons cur gs) cur nil cn 0))
    (setq cur (if cur (gk:join cur (car x)) (car x)) cn (+ cn (cadr x))))
  (if cur (setq gs (cons cur gs)))
  (setq gs (reverse gs))
  (foreach g gs
    (setq sf (min (gk:scale g base cap vw vh small) (/ (gk:fitb g vw vh) 1.0)))
    (setq sfc (if sfc (min sfc sf) sf)))
  (if (< sfc base) (setq sfc (* gk:*k* (gk:fl5 (/ sfc gk:*k*)))))
  (mapcar '(lambda (g) (gk:mk g sfc)) gs))

;; ---------------- binh do ----------------
(defun gk:rot (p o a) (list (+ (* (- (car p) (car o)) (cos a)) (* (- (cadr p) (cadr o)) (sin a)))
                            (- (* (- (cadr p) (cadr o)) (cos a)) (* (- (car p) (car o)) (sin a)))))
(defun gk:fit (en s0 s1 / o a st s q umin umax vmin vmax)
  (setq o (vlax-curve-getPointAtDist en s0) a (angle o (vlax-curve-getPointAtDist en s1))
        st (max 0.5 (/ (- s1 s0) 80.0)) s s0 umin 1e99 umax -1e99 vmin 1e99 vmax -1e99)
  (while (<= s (+ s1 1e-6))
    (setq q (gk:rot (vlax-curve-getPointAtDist en (min s s1)) o a)
          umin (min umin (car q)) umax (max umax (car q)) vmin (min vmin (cadr q)) vmax (max vmax (cadr q)) s (+ s st)))
  (list (- umax umin) (- vmax vmin) a o (* 0.5 (+ umin umax)) (* 0.5 (+ vmin vmax))))
(defun gk:ok (f wu hu) (and (<= (car f) wu) (<= (cadr f) hu)))
(defun gk:pieces (en wu hu / L s0 s1 res n seg ok i)
  (setq L (vlax-curve-getDistAtParam en (vlax-curve-getEndParam en)) s0 0.0)
  (while (< s0 (- L 0.01))
    (setq s1 (min L (+ s0 wu)))
    (while (and (not (gk:ok (gk:fit en s0 s1) wu hu)) (> (- s1 s0) 5.0)) (setq s1 (- s1 2.0)))
    (setq res (cons (list s0 s1) res) s0 s1))
  (setq n (length res) seg (/ L n) ok T i 0)
  (repeat n (if (not (gk:ok (gk:fit en (* i seg) (* (1+ i) seg)) wu hu)) (setq ok nil)) (setq i (1+ i)))
  (if ok (progn (setq res nil i 0)
           (repeat n (setq res (cons (list (* i seg) (if (= (1+ i) n) L (* (1+ i) seg))) res) i (1+ i)))))
  (reverse res))
(defun gk:items-bd (en sf vw vh / f a o items)
  (foreach pc (gk:pieces en (* 0.9 (/ vw sf)) (* 0.6 (/ vh sf)))
    (setq f (gk:fit en (car pc) (cadr pc)) a (caddr f) o (cadddr f))
    (setq items (cons (list (list (- (+ (car o) (* (nth 4 f) (cos a))) (* (nth 5 f) (sin a)))
                                  (+ (cadr o) (* (nth 4 f) (sin a)) (* (nth 5 f) (cos a))) 0.0)
                            (car f) (cadr f) sf a nil (car pc) (cadr pc)) items)))
  (reverse items))
(defun gk:km (s / km m) (setq km (fix (/ (+ s 1e-6) 1000.0)) m (- s (* km 1000.0)))
  (strcat "Km" (itoa km) "+" (if (< m 100) (if (< m 10) "00" "0") "") (rtos m 2 2)))
(defun gk:noitiep (en items den hv / ms ly s p ang L th o p1 p2)
  (setq ms (gk:blk "Model") ly (if (tblsearch "LAYER" "DIEM_CHIA_DOAN") "DIEM_CHIA_DOAN" (getvar "CLAYER")))
  (foreach it (cdr items)
    (setq s (nth 6 it) p (vlax-curve-getPointAtDist en s)
          ang (angle '(0 0 0) (vlax-curve-getFirstDeriv en (vlax-curve-getParamAtDist en s)))
          L (* 0.18 hv) th (* 2.5 (/ den 1000.0))
          p1 (polar p (+ ang (/ pi 2)) L) p2 (polar p (- ang (/ pi 2)) L))
    (setq o (vla-AddLine ms (vlax-3d-point p1) (vlax-3d-point p2)))
    (vla-put-Layer o ly) (vla-put-Color o 1) (vla-put-Lineweight o 50)
    (setq o (vla-AddMText ms (vlax-3d-point p1) 0.0 (strcat "{\\fArial|b1|i0|c0|p34;N\\U+1ED0I TI\\U+1EBEP\\P" (gk:km s) "}")))
    (vla-put-Height o th) (vla-put-AttachmentPoint o 8)
    (vla-put-InsertionPoint o (vlax-3d-point (polar p1 (+ ang (/ pi 2)) (* 0.4 th))))
    (vla-put-Rotation o ang) (vla-put-Layer o ly) (vla-put-Color o 1)))

;; ten tuyen: chu tren layer TENTUYEN co leader chi vao dau tim
(defun gk:tentuyen (en / p0 ss i e best d pts txt)
  (setq p0 (vlax-curve-getStartPoint en) best nil)
  (if (setq ss (ssget "_X" '((0 . "LEADER") (8 . "TENTUYEN"))))
    (progn (setq i 0)
      (while (< i (sslength ss))
        (setq e (entget (ssname ss i)) pts (cdr (assoc 10 e)))
        (if (< (distance (list (car pts) (cadr pts)) (list (car p0) (cadr p0))) 1.0)
          (setq best (cdr (assoc 10 (reverse e)))))
        (setq i (1+ i)))))
  (if (and best (setq ss (ssget "_X" '((0 . "TEXT,MTEXT") (8 . "TENTUYEN")))))
    (progn (setq i 0 d 1e99)
      (while (< i (sslength ss))
        (setq e (entget (ssname ss i)))
        (if (< (distance (cdr (assoc 10 e)) best) d) (setq d (distance (cdr (assoc 10 e)) best) txt (cdr (assoc 1 e))))
        (setq i (1+ i)))))
  txt)

;; ---------------- dat view MV ----------------
(defun gk:zoomvp (vp cen sf tw / bb cx cy hw hh id)
  (vla-put-DisplayLocked vp :vlax-false)
  (vla-put-ViewportOn vp :vlax-true)
  (setq bb (gk:bb vp) cx (car (gk:cen bb)) cy (cadr (gk:cen bb)) hw (* 0.7 (gk:w bb)) hh (* 0.7 (gk:h bb)))
  (command "_.PSPACE")
  (command "_.ZOOM" "_W" (list (- cx hw) (- cy hh)) (list (+ cx hw) (+ cy hh)))
  (setq id (cdr (assoc 69 (entget (vlax-vla-object->ename vp)))))
  (if (not id) (progn (command "_.REGEN") (setq id (cdr (assoc 69 (entget (vlax-vla-object->ename vp)))))))
  (vla-put-TwistAngle vp (if (and tw (/= tw 0.0)) (rem (+ (* 4 pi) (- tw)) (* 2 pi)) 0.0))
  (command "_.MSPACE")
  (if id (setvar "CVPORT" id))
  (command "_.ZOOM" "_C" (list (car cen) (cadr cen)) (/ (gk:h bb) sf))
  (command "_.PSPACE")
  (vla-put-CustomScale vp sf)
  (vla-put-DisplayLocked vp :vlax-true)
  T)

;; ---------------- to mau (toa do theo khung nhat vuong 70622.6 x 52037.7) ----------------
(setq gk:*W* 70622.6 gk:*H* 52037.7)
(defun gk:mtext (ps p txt h w / o ly st)
  (setq o (vla-AddMText ps (vlax-3d-point p) w txt))
  (vla-put-AttachmentPoint o 2) (vla-put-InsertionPoint o (vlax-3d-point p)) (vla-put-Height o h)
  (if (tblsearch "STYLE" "HOA_KT") (vla-put-StyleName o "HOA_KT"))
  (if (tblsearch "LAYER" "Text") (vla-put-Layer o "Text"))
  (vla-put-Color o 6)
  o)
(defun gk:north (ps cx cy r tw / d p1 p2 o)
  (setq d (+ (/ pi 2) tw) p1 (polar (list cx cy 0.0) (+ d pi) r) p2 (polar (list cx cy 0.0) d r))
  (foreach o (list (vla-AddCircle ps (vlax-3d-point cx cy 0) r)
                   (vla-AddLine ps (vlax-3d-point p1) (vlax-3d-point p2))
                   (vla-AddSolid ps (vlax-3d-point p2)
                     (vlax-3d-point (polar (list cx cy 0.0) (+ d (/ pi 2)) (* 0.27 r)))
                     (vlax-3d-point (polar (list cx cy 0.0) (- d (/ pi 2)) (* 0.27 r)))
                     (vlax-3d-point (polar (list cx cy 0.0) (- d (/ pi 2)) (* 0.27 r)))))
    (if (tblsearch "LAYER" "Text") (vla-put-Layer o "Text")))
  (setq o (vla-AddMText ps (vlax-3d-point (polar (list cx cy 0.0) d (* 1.46 r))) 0.0 "{\\fArial|b1|i0|c0|p34;B}"))
  (vla-put-Height o (* 0.46 r)) (vla-put-AttachmentPoint o 5)
  (vla-put-InsertionPoint o (vlax-3d-point (polar (list cx cy 0.0) d (* 1.46 r))))
  (if (tblsearch "LAYER" "Text") (vla-put-Layer o "Text")))

;; tao 1 to: fr = block khung mau, fx fy = goc trai duoi khung moi
(defun gk:sheet (fr fx fy kind name num it den / k ps cp bb vp vw vh cx cy title pre nst)
  (setq ps (gk:blk (getvar "CTAB")) bb (gk:bb fr) k (/ (gk:w bb) gk:*W*))
  (setq cp (vla-Copy fr))
  (vla-Move cp (vlax-3d-point (caar bb) (cadar bb) 0) (vlax-3d-point fx fy 0))
  (if (= kind "Binhdo")
    (setq vw (* k 62320.0) vh (* k 51340.0) cx (+ fx (* k 31497.5)) cy (+ fy (* k 26006.0)))
    (setq vw (* k 62631.1) vh (* k 51666.0) cx (+ fx (* k 31408.5)) cy (+ fy (* k 25925.9))))
  (command "_.PSPACE")
  (command "_.ZOOM" "_W" (list (- fx (* k 5000)) (- fy (* k 5000))) (list (+ fx (* k 75000)) (+ fy (* k 57000))))
  (command "_.MVIEW" (list (- cx (/ vw 2)) (- cy (/ vh 2))) (list (+ cx (/ vw 2)) (+ cy (/ vh 2))))
  (setq vp (vlax-ename->vla-object (entlast)))
  (if (= kind "Binhdo") (vla-put-Layer vp "Defpoints"))
  (gk:zoomvp vp (car it) (nth 3 it) (nth 4 it))
  (setq nst (if (< num 10) (strcat "0" (itoa num)) (itoa num)))
  (cond
    ((= kind "Tracdoc")   (setq title (strcat "T{\\fArial|b0|i0|c0|p34;R\\U+1EAEC D\\U+1ECCC TUY\\U+1EBEN " name "}") pre "tD-"))
    ((= kind "tracNgang") (setq title (strcat "T{\\fArial|b0|i0|c0|p34;R\\U+1EAEC NGANG TUY\\U+1EBEN " name (if (nth 6 it) (strcat "\\P" (nth 6 it)) "") "}") pre "tn-"))
    ((= kind "Khoiluong") (setq title (strcat "B{\\fArial|b0|i0|c0|p34;\\U+1EA2NG T\\U+1ED4NG H\\U+1EE2P KH\\U+1ED0I L\\U+01AF\\U+1EE2NG \\PTUY\\U+1EBEN " name "}") pre "KL-"))
    (T (setq title (strcat "B{\\fArial|b0|i0|c0|p34;\\U+00CCNH \\U+0110\\U+1ED2 TUY\\U+1EBEN " name "}") pre "b\\U+00AE-")))
  (gk:mtext ps (list (+ fx (* k 66643.3)) (+ fy (* k 9200.64)) 0.0) title (* k 415.99) (* k 8960.5))
  (gk:mtext ps (list (+ fx (* k 67859.4)) (+ fy (* k 5897.86)) 0.0) pre (* k 361.907) (* k 7795.53))
  (gk:mtext ps (list (+ fx (* k 68417.8)) (+ fy (* k 5897.86)) 0.0) nst (* k 361.907) (* k 7795.53))
  (if (= kind "Binhdo")
    (progn
      (gk:mtext ps (list (+ fx (* k 68417.8)) (+ fy (* k 4967.86)) 0.0) (strcat "1/" (itoa den)) (* k 361.907) (* k 7795.53))
      (gk:north ps (+ fx (* k 4277.0)) (+ fy (* k 47536.0)) (* k 1300.0) (- (nth 4 it)))))
  vp)

;; ---------------- tim vi tri dat to trong layout ----------------
;; tra ve (x y so_to_da_co): noi tiep hang cua tuyen, hoac hang moi ben duoi
(defun gk:slot (fr name / ps frs bb k S RP rowy maxx minx miny n tb pat used fb first)
  (setq ps (gk:blk (getvar "CTAB")) bb (gk:bb fr) k (/ (gk:w bb) gk:*W*)
        S (* k 74153.73) RP (* k 60000.0)
        pat (strcat "*TUY*N " name "}*,*TUY*N " name "\\P*"))
  (vlax-for o ps
    (if (and (= (vla-get-ObjectName o) "AcDbBlockReference") (= (vla-get-EffectiveName o) (vla-get-EffectiveName fr)))
      (setq frs (cons (gk:bb o) frs))))
  ;; khung co MV = da dung (bo qua MV giay dau tien cua layout)
  (setq used nil)
  (foreach fb frs
    (setq first T)
    (vlax-for o ps
      (if (= (vla-get-ObjectName o) "AcDbViewport")
        (progn
          (if (and (not first) (> (vla-get-Width o) (* 0.3 (gk:w fb))) (< (vla-get-Width o) (* 1.5 (gk:w fb)))
                   (gk:in (gk:cen (gk:bb o)) fb) (not (member fb used)))
            (setq used (cons fb used)))
          (setq first nil)))))
  ;; hang cua tuyen
  (setq rowy nil)
  (vlax-for o ps
    (if (and (not rowy) (= (vla-get-ObjectName o) "AcDbMText") (wcmatch (vla-get-TextString o) pat))
      (foreach fb used (if (gk:in (vlax-safearray->list (vlax-variant-value (vla-get-InsertionPoint o))) fb) (setq rowy (cadar fb))))))
  (cond
    (rowy
     (setq maxx -1e99 n 0)
     (foreach fb used (if (equal (cadar fb) rowy (* 0.1 RP)) (setq maxx (max maxx (caar fb)) n (1+ n))))
     (list (+ maxx S) rowy n))
    ((not (member bb used)) (list (caar bb) (cadar bb) 0))       ; khung chon con trong: dat len no
    (T
     (setq miny 1e99 minx 1e99)
     (foreach fb used (setq miny (min miny (cadar fb)) minx (min minx (caar fb))))
     (list minx (- miny RP) 0))))

;; tuyen ngan: trong layout da co to trac doc cua tuyen nay voi ty le khac ty le chuan
(defun gk:smallp (name base / ps pat res frs first)
  (setq ps (gk:blk (getvar "CTAB")) pat (strcat "T{*R*C D*C TUY*N " name "}*"))
  (vlax-for o ps
    (if (and (= (vla-get-ObjectName o) "AcDbMText") (wcmatch (vla-get-TextString o) pat))
      (setq frs (cons (vlax-safearray->list (vlax-variant-value (vla-get-InsertionPoint o))) frs))))
  (setq first T)
  (vlax-for o ps
    (if (and (= (vla-get-ObjectName o) "AcDbViewport") (if first (setq first nil) T))
      (foreach p frs
        (if (and (< (abs (- (cadr p) (cadr (gk:cen (gk:bb o))))) 30000.0) (< (- (car p) (car (gk:cen (gk:bb o)))) 40000.0) (> (- (car p) (car (gk:cen (gk:bb o)))) 30000.0)
                 (> (abs (- (vla-get-CustomScale o) base)) 0.01))
          (setq res T)))))
  res)

;; ---------------- loi chinh ----------------
(defun gk:do (fr kind name items den / pos x y n k S vp fbb)
  (setq fbb (gk:bb fr) k (/ (gk:w fbb) gk:*W*) S (* k 74153.73))
  (setq pos (gk:slot fr name) x (car pos) y (cadr pos) n (caddr pos))
  ;; neu dat len chinh khung chon (khung trong) thi xoa khung chon sau khi copy
  (foreach it items
    (gk:sheet fr x y kind name (setq n (1+ n)) it den)
    (setq x (+ x S)))
  (if (and (equal (caar fbb) (car pos) 1.0) (equal (cadar fbb) (cadr pos) 1.0)) (vla-Delete fr))
  (length items))

;; ten coc trong cua so (trac ngang): "COC a- COC b"
(defun gk:cocs (lst b / in nm)
  (foreach c lst (if (gk:in (car c) b) (setq in (cons c in))))
  (if in
    (progn
      (setq in (vl-sort in '(lambda (a c) (if (> (abs (- (cadar a) (cadar c))) 1.0) (> (cadar a) (cadar c)) (< (caar a) (caar c))))))
      (if (= (length in) 1) (strcat "C\\U+1ECCC " (cadr (car in)))
        (strcat "C\\U+1ECCC " (cadr (car in)) "- C\\U+1ECCC " (cadr (last in)))))))

(defun gk:coclist (ss / i e s r)
  (setq i 0)
  (while (< i (sslength ss))
    (setq e (entget (ssname ss i)))
    (if (= (cdr (assoc 0 e)) "TEXT")
      (progn (setq s (cdr (assoc 1 e)))
        (if (and (wcmatch s "C*c *") (not (wcmatch s "Cao*,C*c *:*")) (< (strlen s) 20))
          (setq r (cons (list (cdr (assoc 10 e)) (strcase (substr s (+ 2 (vl-string-search " " s))))) r)))))
    (setq i (1+ i)))
  r)

;; ---------------- tu nhan ten tuyen ----------------
(defun gk:plain (s / i)
  (while (setq i (vl-string-search ";" s)) (setq s (substr s (+ i 2))))
  (vl-string-trim " {}" s))
(defun gk:findname (ss / i e s h best bh hs med ben)
  (setq i 0 bh 0.0)
  (while (< i (sslength ss))
    (setq e (entget (ssname ss i)))
    (if (wcmatch (cdr (assoc 0 e)) "TEXT,MTEXT")
      (progn (setq s (gk:plain (cdr (assoc 1 e))) h (cdr (assoc 40 e)) hs (cons h hs))
        (if (and (wcmatch s "#,##,###,#-#,##-#,#.#,##.#") (> h bh)) (setq best s bh h ben (ssname ss i)))))
    (setq i (1+ i)))
  (if hs (setq med (nth (/ (length hs) 2) (vl-sort hs '<))))
  (if (and best (> bh (* 2.5 med))) (cons best ben)))

;; tim tuyen trong vung chon: moi leader TENTUYEN chi vao dau 1 tuyen.
;; Neu nhieu duong cung bat dau tai do: uu tien layer TIM, roi duong dai nhat.
(defun gk:len (en) (vlax-curve-getDistAtParam en (vlax-curve-getEndParam en)))
(defun gk:tims (ss / i en tips ls r p e best sc bsc)
  (if (setq ls (ssget "_X" '((0 . "LEADER") (8 . "TENTUYEN"))))
    (progn (setq i 0)
      (while (< i (sslength ls)) (setq tips (cons (cdr (assoc 10 (entget (ssname ls i)))) tips) i (1+ i)))))
  (foreach q tips
    (setq i 0 best nil bsc -1.0)
    (while (< i (sslength ss))
      (setq en (ssname ss i) e (entget en))
      (if (and (wcmatch (cdr (assoc 0 e)) "LWPOLYLINE,POLYLINE,LINE,ARC,SPLINE") (> (gk:len en) 1.0))
        (progn (setq p (vlax-curve-getStartPoint en))
          (if (< (distance (list (car p) (cadr p)) (list (car q) (cadr q))) 0.5)
            (progn (setq sc (+ (gk:len en) (if (= (strcase (cdr (assoc 8 e))) "TIM") 1e6 0.0)))
              (if (> sc bsc) (setq best en bsc sc))))))
      (setq i (1+ i)))
    (if (and best (not (member best r))) (setq r (cons best r))))
  (if (not r)
    (progn (setq i 0)
      (while (< i (sslength ss))
        (setq en (ssname ss i) e (entget en))
        (if (and (= (strcase (cdr (assoc 8 e))) "TIM") (wcmatch (cdr (assoc 0 e)) "LWPOLYLINE,POLYLINE") (> (gk:len en) 1.0))
          (setq r (cons en r)))
        (setq i (1+ i)))))
  r)

;; ---------------- xu ly 1 lan quet ----------------
;; fr: block khung; kind: loai; ss: vung chon trong Model; lay: layout
;; tra ve danh sach (ten so_to)
(defun gk:main (fr kind ss lay / k vw vh base cap name items sm cocs res en len den kf tl frn)
  (setq k (/ (gk:w (gk:bb fr)) gk:*W*) frn (vla-get-EffectiveName fr))
  (if (equal k 1.0 0.002) (setq k 1.0))
  (setq gk:*k* k)
  (cond
    ((= kind "Binhdo")
     (setq tl (gk:tims ss))
     (setq tl (mapcar '(lambda (en) (list (gk:tentuyen en) en)) tl))
     (setq tl (vl-sort tl '(lambda (a b) (< (atof (if (car a) (car a) "0")) (atof (if (car b) (car b) "0"))))))
     (foreach t1 tl
       (setq name (car t1) en (cadr t1))
       (if (not name) (setq name (getstring "\nTen tuyen: ")))
       (setq len (vlax-curve-getDistAtParam en (vlax-curve-getEndParam en))
             den (if (<= len 60.0) 200 500)
             kf (/ (gk:h (gk:bb fr)) 297.0) vw (* k 62320.0) vh (* k 51340.0))
       (setvar "CTAB" "Model")
       (setq items (gk:items-bd en (/ (* kf 1000.0) den) vw vh))
       (gk:noitiep en items den (/ vh (/ (* kf 1000.0) den)))
       (setvar "CTAB" lay) (command "_.PSPACE")
       (gk:do fr kind name items den)
       (setq res (cons (list name (length items)) res))
       (if (vlax-erased-p fr) (setq fr (gk:lastframe lay frn))))
     (if (and tl (tblsearch "LAYER" "TENTUYEN") (/= (strcase (getvar "CLAYER")) "TENTUYEN"))
       (command "_.-LAYER" "_F" "TENTUYEN" "")))
    (T
     (setq vw (* k 62631.1) vh (* k 51666.0))
     ;; chu so tuyen lon: lay lam ten roi bo khoi vung chon (khong tinh vao ban ve)
     (setq name (gk:findname ss))
     (if name (progn (ssdel (cdr name) ss) (setq name (car name))))
     (if (and (not name) (/= kind "Tracdoc")) (setq name gk:*name*))
     (if (not name) (setq name (getstring "\nKhong thay so tuyen. Ten tuyen: ")))
     (setq gk:*name* name)
     (cond ((= kind "Tracdoc")   (setq base 213.093806 cap 298.33))
           ((= kind "tracNgang") (setq base 735.516885 cap 1029.7))
           (T                    (setq base 125.404825 cap 300.0)))
     (setq base (* k base) cap (* k cap))
     (setvar "CTAB" lay)
     (setq sm (if (= kind "Tracdoc") 'TD (gk:smallp name (* k 213.093806))))
     (setvar "CTAB" "Model")
     (setq items (if (= kind "tracNgang") (gk:items-tn (gk:cluster ss 0.5) (gk:coclist ss) base cap vw vh sm) (gk:items-trac (gk:cluster ss 0.5) base cap vw vh sm)))
     (if (= kind "tracNgang")
       (progn (setq cocs (gk:coclist ss))
         (setq items (mapcar '(lambda (it) (list (nth 0 it) (nth 1 it) (nth 2 it) (nth 3 it) 0.0 (nth 5 it) (gk:cocs cocs (nth 5 it)))) items))))
     (setvar "CTAB" lay) (command "_.PSPACE")
     (gk:do fr kind name items nil)
     (setq res (list (list name (length items))))))
  (reverse res))

;; khung con lai sau khi khung chon bi thay the
(defun gk:lastframe (lay frn / r)
  (vlax-for o (gk:blk lay)
    (if (and (= (vla-get-ObjectName o) "AcDbBlockReference") (= (vla-get-EffectiveName o) frn)) (setq r o)))
  r)

(defun c:GK (/ *error* doc lay fr e kind ss res oldEcho)
  (setq doc (gk:doc))
  (defun *error* (msg)
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*EXIT*"))) (princ (strcat "\nLoi: " msg)))
    (if oldEcho (setvar "CMDECHO" oldEcho))
    (vl-catch-all-apply 'vla-EndUndoMark (list doc)) (princ))
  (if (= (getvar "CTAB") "Model") (progn (alert "Hay vao Layout co block khung roi go GK.") (exit)))
  (setq oldEcho (getvar "CMDECHO")) (setvar "CMDECHO" 0)
  (setq lay (getvar "CTAB")) (command "_.PSPACE")
  (if (< (getvar "MAXACTVP") 64) (setvar "MAXACTVP" 64))
  (setq e (entsel "\nChon BLOCK KHUNG: "))
  (if (or (not e) (/= (cdr (assoc 0 (entget (car e)))) "INSERT")) (progn (alert "Chua chon block khung.") (setvar "CMDECHO" oldEcho) (exit)))
  (setq fr (vlax-ename->vla-object (car e)))
  (initget "Tracdoc tracNgang Khoiluong Binhdo")
  (setq kind (getkword (strcat "\nLoai ban ve [Tracdoc/tracNgang/Khoiluong/Binhdo] <" (if gk:*kind* gk:*kind* "Tracdoc") ">: ")))
  (if (not kind) (setq kind (if gk:*kind* gk:*kind* "Tracdoc")))
  (setq gk:*kind* kind)
  (setvar "CTAB" "Model")
  (princ "\nQuet chon ban ve roi Enter: ")
  (setq ss (ssget))
  (setvar "CTAB" lay) (command "_.PSPACE")
  (if ss
    (progn
      (vla-StartUndoMark doc)
      (setq res (gk:main fr kind ss lay))
      (command "_.REGENALL")
      (vla-EndUndoMark doc)
      (foreach r res (princ (strcat "\nTuyen " (if (car r) (car r) "?") ": " (itoa (cadr r)) " to " kind))))
    (princ "\nChua chon ban ve."))
  (setvar "CMDECHO" oldEcho)
  (princ))

(princ "\nDa nap GK v5 - Ghep khung tu dong. Go GK de chay.")
(princ)
