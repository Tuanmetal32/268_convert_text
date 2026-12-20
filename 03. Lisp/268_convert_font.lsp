;;; ============================================================================
;;; 268_convert_font.lsp  -  Lenh: 268CV
;;; Chuan hoa ban ve: doi font TCVN3/VNI -> Unicode, them hau to layer -TK268,
;;; chinh co chu theo ty le in (ca ban ve / theo vung chon), quet va cai font.
;;; Chay trong AutoCAD, ZWCAD, OpenCAD Studio (LISP chuan, khong convert DWG).
;;; Phien ban 1.0 (19/12/2026)
;;; Luu y: file nay luu dang UTF-8. Neu phan mem khong doc duoc UTF-8 thi giao
;;; dien tu dong chuyen sang tieng Viet khong dau.
;;; ============================================================================

(vl-catch-all-apply 'vl-load-com nil)

;;; ---------------------------------------------------------------------------
;;; 0. CAU HINH MAC DINH  (co the ghi de bang file 268cv.ini, xem HUONG DAN)
;;; ---------------------------------------------------------------------------
(setq *cv-ver* "3.9.4")
(setq *cv-cfg*
  (list
    (cons "suffix"   "-TK268")
    ;; Duong dan LAN (kho font tren NAS). Sua o day hoac trong 268cv.ini
    (cons "lan_uni"  "\\\\192.168.1.199\\docker\\kho-font-unicode\\Unicode")
    (cons "lan_tcvn" "\\\\192.168.1.199\\docker\\kho-font")
    ;; Dia chi ngoai LAN (Internet). Mat khau KHONG ghi o day: nguoi dung nhap khi dung.
    (cons "wan_url"  "https://quangyen268.duckdns.org/font")
    (cons "extra"    "")))                       ; them duong dan khac, ngan cach bang dau ;

;; Cac bang quy tac co chu (mm in ra giay)
(setq *cv-opt*
  (list
    (cons "min"    2.2)   ; nho hon -> tang len muc nay
    (cons "lo"     3.3)   ; khoang gan 3,5 -> dua ve 3,5
    (cons "hi"     3.7)
    (cons "title"  6.0)   ; tieu de chinh tu muc nay tro len -> lam tron so nguyen
    (cons "r_min"  T) (cons "r_25" T) (cons "r_35" T) (cons "r_title" T) (cons "r_other" T)
    (cons "dims"   T)
    (cons "scale"  nil))) ; nil = tu phat hien

;; Ban do font cu -> font Unicode gan giong (co the them trong [Font] cua 268cv.ini)
(setq *cv-fontmap-user* nil)

;;; ---------------------------------------------------------------------------
;;; 1. TIEN ICH CHUNG
;;; ---------------------------------------------------------------------------
;; Kiem tra moi truong co doc duoc UTF-8 khong (chuoi duoi day la 1 ky tu "e" co dau)
(setq *cv-uni* (if (= (strlen "ệ") 1) T nil))

(defun cv:hexval (c)               ; ma ky tu -> gia tri 0..15 hoac nil
  (cond ((and (>= c 48) (<= c 57)) (- c 48))
        ((and (>= c 65) (<= c 70)) (- c 55))
        ((and (>= c 97) (<= c 102)) (- c 87))
        (t nil)))
(defun cv:hex4p (s / ok)
  (setq ok (= (strlen s) 4))
  (if ok (foreach c (vl-string->list s) (if (null (cv:hexval c)) (setq ok nil))))
  ok)
(defun cv:hex2int (s / r)
  (setq r 0)
  (foreach c (vl-string->list s) (setq r (+ (* r 16) (cv:hexval c))))
  r)
(defun cv:hex4 (n / d s i)
  (setq s "" i 0)
  (repeat 4
    (setq d (rem n 16) n (/ n 16))
    (setq s (strcat (chr (if (< d 10) (+ 48 d) (+ 55 d))) s)))
  s)

(defun cv:cp->str (cp)
  (if (< cp 128) (chr cp) (strcat "\\U+" (cv:hex4 cp))))
(defun cv:encode (cps / s)
  (setq s "")
  (foreach c cps (setq s (strcat s (cv:cp->str c))))
  s)
;; chuoi -> danh sach ma Unicode (hieu \U+XXXX)
(defun cv:decode (s / i n c out)
  (setq i 1 n (strlen s) out nil)
  (while (<= i n)
    (setq c (substr s i 1))
    (cond
      ((and (= c "\\") (<= (+ i 6) n)
            (= (strcase (substr s (+ i 1) 2)) "U+")
            (cv:hex4p (substr s (+ i 3) 4)))
       (setq out (cons (cv:hex2int (substr s (+ i 3) 4)) out) i (+ i 7)))
      (t (setq out (cons (ascii c) out) i (1+ i)))))
  (reverse out))

;; bang cp1252 (0x80-0x9F) de doi nguoc ve byte
(setq *cv-cp1252*
  '((8364 . 128) (8218 . 130) (402 . 131) (8222 . 132) (8230 . 133) (8224 . 134) (8225 . 135)
    (710 . 136) (8240 . 137) (352 . 138) (8249 . 139) (338 . 140) (381 . 142)
    (8216 . 145) (8217 . 146) (8220 . 147) (8221 . 148) (8226 . 149) (8211 . 150) (8212 . 151)
    (732 . 152) (8482 . 153) (353 . 154) (8250 . 155) (339 . 156) (382 . 158) (376 . 159)))
(defun cv:tobyte (cp / m)
  (cond ((< cp 256) cp)
        ((setq m (assoc cp *cv-cp1252*)) (cdr m))
        (t nil)))

;; Chu hoa tieng Viet (theo ma Unicode)
(defun cv:up (cp)
  (cond ((and (>= cp 97) (<= cp 122)) (- cp 32))
        ((and (>= cp 224) (<= cp 254) (/= cp 247)) (- cp 32))
        ((member cp '(259 273 297 361 417 432)) (- cp 1))
        ((and (>= cp 7841) (<= cp 7929) (= (rem cp 2) 1)) (- cp 1))
        (t cp)))

;; Bang bo dau (chu thuong); chu hoa suy ra bang cv:up
(setq *cv-unacc-src*
  '((97 224 225 226 227 259 7841 7843 7845 7847 7849 7851 7853 7855 7857 7859 7861 7863)
    (101 232 233 234 7865 7867 7869 7871 7873 7875 7877 7879)
    (105 236 237 297 7881 7883)
    (111 242 243 244 245 417 7885 7887 7889 7891 7893 7895 7897 7899 7901 7903 7905 7907)
    (117 249 250 361 432 7909 7911 7913 7915 7917 7919 7921)
    (121 253 7923 7925 7927 7929)
    (100 273)))
(setq *cv-unacc* nil)
(foreach g *cv-unacc-src*
  (foreach cp (cdr g)
    (setq *cv-unacc* (cons (cons cp (car g)) *cv-unacc*))
    (setq *cv-unacc* (cons (cons (cv:up cp) (cv:up (car g))) *cv-unacc*))))

(defun cv:unaccent (s / out)       ; chuoi (co the chua \U+) -> chuoi khong dau
  (setq out "")
  (foreach cp (cv:decode s)
    (setq out (strcat out
      (cond ((< cp 128) (chr cp))
            ((assoc cp *cv-unacc*) (chr (cdr (assoc cp *cv-unacc*))))
            (t "?")))))
  out)

;; giao dien: neu khong doc duoc UTF-8 thi bo dau (giai ma UTF-8 thu cong)
(defun cv:utf8->cps (s / l out b b2 b3)
  (setq l (vl-string->list s) out nil)
  (while l
    (setq b (car l) l (cdr l))
    (cond
      ((< b 128) (setq out (cons b out)))
      ((and (>= b 192) (< b 224) l)
       (setq b2 (car l) l (cdr l))
       (setq out (cons (+ (* (- b 192) 64) (- b2 128)) out)))
      ((and (>= b 224) (< b 240) (cdr l))
       (setq b2 (car l) b3 (cadr l) l (cddr l))
       (setq out (cons (+ (* (- b 224) 4096) (* (- b2 128) 64) (- b3 128)) out)))
      (t (setq out (cons 63 out)))))
  (reverse out))
(defun cv:t (s / out)
  (if *cv-uni*
    s
    (progn
      (setq out "")
      (foreach cp (cv:utf8->cps s)
        (setq out (strcat out
          (cond ((< cp 128) (chr cp))
                ((assoc cp *cv-unacc*) (chr (cdr (assoc cp *cv-unacc*))))
                (t "?")))))
      out)))

;; in ra dong lenh
(setq *cv-log* nil)
(defun cv:say (s)
  (setq *cv-log* (cons s *cv-log*))
  (princ (strcat "\n" (cv:t s)))
  (princ))

;; chuoi
(defun cv:replace-all (s old new / p)
  (while (setq p (vl-string-search old s))
    (setq s (strcat (substr s 1 p) new (substr s (+ p (strlen old) 1)))))
  s)
(defun cv:split (s sep / out p)
  (setq out nil)
  (while (setq p (vl-string-search sep s))
    (setq out (cons (substr s 1 p) out))
    (setq s (substr s (+ p (strlen sep) 1))))
  (reverse (cons s out)))
(defun cv:trim (s) (vl-string-trim " \t\r\n" s))
(defun cv:cfg (k) (cdr (assoc k *cv-cfg*)))
(defun cv:setcfg (k v)
  (if (assoc k *cv-cfg*)
    (setq *cv-cfg* (subst (cons k v) (assoc k *cv-cfg*) *cv-cfg*))
    (setq *cv-cfg* (cons (cons k v) *cv-cfg*))))
(defun cv:opt (k) (cdr (assoc k *cv-opt*)))
(defun cv:setopt (k v)
  (setq *cv-opt* (subst (cons k v) (assoc k *cv-opt*) *cv-opt*)))
(defun cv:round (x n / m) (setq m (expt 10.0 n)) (/ (fix (+ (* x m) 0.5)) m))
(defun cv:fmt (x)                          ; so thuc -> chuoi gon, dau phay thap phan
  (cv:replace-all (rtos x 2 2) "." ","))
(defun cv:num (s / v)                      ; chuoi (dau . hoac ,) -> so thuc
  (setq v (cv:replace-all (cv:trim s) "," "."))
  (if (and (> (strlen v) 0) (numberp (distof v 2))) (distof v 2) nil))

;;; ---------------------------------------------------------------------------
;;; 2. FILE CAU HINH (268cv.ini)
;;; ---------------------------------------------------------------------------
(defun cv:win-p () (if (getenv "LOCALAPPDATA") T nil))
(defun cv:user-dir ( / b d)
  (setq b (cond ((getenv "APPDATA") (getenv "APPDATA"))
                ((getenv "HOME") (strcat (getenv "HOME") "/.config"))
                (t nil)))
  (if b
    (progn
      (setq d (strcat b (if (cv:win-p) "\\268cv" "/268cv")))
      (if (not (vl-file-directory-p d)) (vl-catch-all-apply 'vl-mkdir (list d)))
      d)
    nil))
(defun cv:ini-user-path ( / d)
  (setq d (cv:user-dir))
  (if d (strcat d (if (cv:win-p) "\\268cv.ini" "/268cv.ini")) nil))

(defun cv:ini-read (path / f l sec p k v)
  (if (and path (findfile path) (setq f (open path "r")))
    (progn
      (setq sec "")
      (while (setq l (read-line f))
        (setq l (cv:trim l))
        (cond
          ((or (= l "") (= (substr l 1 1) ";") (= (substr l 1 1) "#")) nil)
          ((and (= (substr l 1 1) "[") (vl-string-search "]" l))
           (setq sec (strcase (substr l 2 (- (vl-string-search "]" l) 1)))))
          ((setq p (vl-string-search "=" l))
           (setq k (cv:trim (substr l 1 p)) v (cv:trim (substr l (+ p 2))))
           (cond
             ((= sec "FONT") (setq *cv-fontmap-user* (cons (cons (strcase k) v) *cv-fontmap-user*)))
             ((= sec "COCHU")
              (if (cv:num v) (cv:setopt (strcase k T) (cv:num v))))
             (t (cv:setcfg (strcase k T) v))))))
      (close f))))

(defun cv:ini-load ( / here)
  (setq *cv-fontmap-user* nil)
  (setq here (findfile "268cv.ini"))            ; ini di kem file LISP (cau hinh chung)
  (if here (cv:ini-read here))
  (cv:ini-read (cv:ini-user-path)))            ; ini rieng tung may (ghi de)

(defun cv:ini-save-extra ( / p f)              ; ghi lai duong dan them vao ini cua nguoi dung
  (setq p (cv:ini-user-path))
  (if p
    (progn
      (setq f (open p "w"))
      (write-line "; 268_convert_font - cau hinh rieng cua may nay" f)
      (write-line (strcat "extra=" (cv:cfg "extra")) f)
      (close f)
      T)
    nil))

;;; ---------------------------------------------------------------------------
;;; 3. BANG MA TCVN3 / VNI -> UNICODE
;;; ---------------------------------------------------------------------------
(setq *cv-tcvn* '(
  (128 . 192) (129 . 7842) (130 . 195) (131 . 193) (132 . 7840) (133 . 7862) (134 . 7852) (135 . 200)
  (136 . 7866) (137 . 7868) (138 . 201) (139 . 7864) (140 . 7878) (141 . 204) (142 . 7880) (143 . 296)
  (144 . 205) (145 . 7882) (146 . 210) (147 . 7886) (148 . 213) (149 . 211) (150 . 7884) (151 . 7896)
  (152 . 7900) (153 . 7902) (154 . 7904) (155 . 7898) (156 . 7906) (157 . 217) (158 . 7910) (159 . 360)
  (161 . 258) (162 . 194) (163 . 202) (164 . 212) (165 . 416) (166 . 431) (167 . 272) (168 . 259)
  (169 . 226) (170 . 234) (171 . 244) (172 . 417) (173 . 432) (174 . 273) (175 . 7856) (181 . 224)
  (182 . 7843) (183 . 227) (184 . 225) (185 . 7841) (186 . 7858) (187 . 7857) (188 . 7859) (189 . 7861)
  (190 . 7855) (191 . 7860) (192 . 7854) (193 . 7846) (194 . 7848) (195 . 7850) (196 . 7844) (197 . 7872)
  (198 . 7863) (199 . 7847) (200 . 7849) (201 . 7851) (202 . 7845) (203 . 7853) (204 . 232) (205 . 7874)
  (206 . 7867) (207 . 7869) (208 . 233) (209 . 7865) (210 . 7873) (211 . 7875) (212 . 7877) (213 . 7871)
  (214 . 7879) (215 . 236) (216 . 7881) (217 . 7876) (218 . 7870) (219 . 7890) (220 . 297) (221 . 237)
  (222 . 7883) (223 . 242) (224 . 7892) (225 . 7887) (226 . 245) (227 . 243) (228 . 7885) (229 . 7891)
  (230 . 7893) (231 . 7895) (232 . 7889) (233 . 7897) (234 . 7901) (235 . 7903) (236 . 7905) (237 . 7899)
  (238 . 7907) (239 . 249) (240 . 7894) (241 . 7911) (242 . 361) (243 . 250) (244 . 7909) (245 . 7915)
  (246 . 7917) (247 . 7919) (248 . 7913) (249 . 7921) (250 . 7923) (251 . 7927) (252 . 7929) (253 . 253)
  (254 . 7925) (255 . 7888)))


;; VNI: (chu goc . dau) -> ma Unicode, chu thuong; chu hoa suy ra bang cv:up
(setq *cv-vni-pairs*
  '(((97 . 249) . 225) ((97 . 248) . 224) ((97 . 251) . 7843) ((97 . 245) . 227) ((97 . 239) . 7841)
    ((97 . 234) . 259) ((97 . 233) . 7855) ((97 . 232) . 7857) ((97 . 250) . 7859) ((97 . 252) . 7861) ((97 . 235) . 7863)
    ((97 . 226) . 226) ((97 . 225) . 7845) ((97 . 224) . 7847) ((97 . 229) . 7849) ((97 . 227) . 7851) ((97 . 228) . 7853)
    ((101 . 249) . 233) ((101 . 248) . 232) ((101 . 251) . 7867) ((101 . 245) . 7869) ((101 . 239) . 7865)
    ((101 . 226) . 234) ((101 . 225) . 7871) ((101 . 224) . 7873) ((101 . 229) . 7875) ((101 . 227) . 7877) ((101 . 228) . 7879)
    ((111 . 249) . 243) ((111 . 248) . 242) ((111 . 251) . 7887) ((111 . 245) . 245) ((111 . 239) . 7885)
    ((111 . 226) . 244) ((111 . 225) . 7889) ((111 . 224) . 7891) ((111 . 229) . 7893) ((111 . 227) . 7895) ((111 . 228) . 7897)
    ((244 . 249) . 7899) ((244 . 248) . 7901) ((244 . 251) . 7903) ((244 . 245) . 7905) ((244 . 239) . 7907)
    ((117 . 249) . 250) ((117 . 248) . 249) ((117 . 251) . 7911) ((117 . 245) . 361) ((117 . 239) . 7909)
    ((246 . 249) . 7913) ((246 . 248) . 7915) ((246 . 251) . 7917) ((246 . 245) . 7919) ((246 . 239) . 7921)
    ((121 . 249) . 253) ((121 . 248) . 7923) ((121 . 251) . 7927) ((121 . 245) . 7929)))
(setq *cv-vni-single*
  '((241 . 273) (236 . 236) (237 . 237) (230 . 7881) (243 . 297) (242 . 7883) (238 . 7925)
    (244 . 417) (246 . 432)))
;; them chu hoa
(setq *cv-vni-all* *cv-vni-pairs*)
(foreach p *cv-vni-pairs*
  (setq *cv-vni-all*
    (cons (cons (cons (cv:up (caar p)) (cv:up (cdar p))) (cv:up (cdr p))) *cv-vni-all*)))
(setq *cv-vni-single-all* *cv-vni-single*)
(foreach p *cv-vni-single*
  (setq *cv-vni-single-all*
    (cons (cons (cv:up (car p)) (cv:up (cdr p))) *cv-vni-single-all*)))

;; doi danh sach ma (da la ma byte) -> Unicode. Tra ve (danh-sach-moi . co-doi)
(defun cv:conv-tcvn (cps upper / out m ch b chg bad)
  (foreach c cps
    (setq b (cv:tobyte c))
    (cond
      ((null b) (setq bad T) (setq out (cons c out)))
      ((< b 128) (setq out (cons c out)))
      ((setq m (assoc b *cv-tcvn*)) (setq out (cons (cdr m) out) chg T))
      (t (setq out (cons c out)))))
  (if bad
    (cons cps nil)
    (cv:apply-upper (reverse out) upper chg)))

;; Font chu hoa (.VnTimeH, vntimeh.shx...) hien MOI chu cai in hoa, ke ca chu thuong ASCII ("odt/55" hien ODT/55):
;; doi sang font thuong phai viet hoa that su de giu nguyen cach trinh bay
(defun cv:apply-upper (cps upper chg / up)
  (if upper
    (progn
      (setq up (mapcar 'cv:up cps))
      (cons up (or chg (not (equal up cps)))))
    (cons cps chg)))

(defun cv:conv-vni (cps upper / bl out b nx m chg bad)
  (setq bl nil)
  (foreach c cps
    (setq b (cv:tobyte c))
    (if b (setq bl (cons b bl)) (setq bad T)))
  (setq bl (reverse bl))
  (if bad
    (cons cps nil)
    (progn
      (while bl
        (setq b (car bl) nx (cadr bl))
        (cond
          ((and nx (setq m (assoc (cons b nx) *cv-vni-all*)))
           (setq out (cons (cdr m) out) bl (cddr bl) chg T))
          ((and (>= b 128) (setq m (assoc b *cv-vni-single-all*)))
           (setq out (cons (cdr m) out) bl (cdr bl) chg T))
          (t (setq out (cons b out) bl (cdr bl)))))
      (cv:apply-upper (reverse out) upper chg))))

;; chuoi thuan van ban -> chuoi moi hoac nil neu khong doi
(defun cv:digitp (c) (and c (>= c 48) (<= c 57)))
;; ky hieu dac biet cua font VN cu: dau ` = duong kinh (Ø) -> %%c ; "10A200" (chu A giua 2 so, thep) hien thanh "a" -> a
(defun cv:syms (cps / out prev nxt rest chg c)
  (setq rest cps prev nil)
  (while rest
    (setq c (car rest) nxt (cadr rest))
    (cond
      ((= c 96) (setq out (cons 99 (cons 37 (cons 37 out))) chg T))
      ((and (= c 65) (cv:digitp prev) (cv:digitp nxt)) (setq out (cons 97 out) chg T))
      (t (setq out (cons c out))))
    (setq prev c rest (cdr rest)))
  (cons (reverse out) chg))

(defun cv:conv-text (s kind upper / r sy)
  (if (and s (> (strlen s) 0))
    (progn
      (setq r (if (= kind "VNI")
                (cv:conv-vni (cv:decode s) upper)
                (cv:conv-tcvn (cv:decode s) upper)))
      (if (and (car r) (null upper))                ; font chu hoa thi A van la A
        (progn (setq sy (cv:syms (car r)))
               (if (cdr sy) (setq r (cons (car sy) T)))))
      (if (and (car r) upper)
        (progn (setq sy (cv:syms-up (car r)))
               (if (cdr sy) (setq r (cons (car sy) T)))))
      (if (cdr r) (cv:encode (car r)) nil))
    nil))
(defun cv:syms-up (cps / out chg c)               ; font chu hoa: chi doi ` -> %%C
  (foreach c cps
    (if (= c 96) (setq out (cons 67 (cons 37 (cons 37 out))) chg T) (setq out (cons c out))))
  (cons (reverse out) chg))

;;; ---------------------------------------------------------------------------
;;; 4. NHAN DIEN FONT CU VA TIM FONT UNICODE GAN GIONG
;;; ---------------------------------------------------------------------------
(defun cv:font-base (name / s i)           ; bo duong dan va duoi file
  (setq s name)
  (while (setq i (vl-string-position 92 s)) (setq s (substr s (+ i 2))))
  (while (setq i (vl-string-position 47 s)) (setq s (substr s (+ i 2))))
  (if (and (> (strlen s) 4) (member (strcase (substr s (- (strlen s) 3))) '(".TTF" ".SHX" ".TTC" ".OTF")))
    (setq s (substr s 1 (- (strlen s) 4))))
  s)

;; Tra ve (loai co-hoa) neu la font cu: loai = "TCVN" | "VNI"
(defun cv:font-kind (name / s u core last prev)
  (if (or (null name) (= name ""))
    nil
    (progn
      (setq s (cv:font-base name) u (strcase s))
      (if (= (substr u 1 1) ".") (setq u (substr u 2) s (substr s 2)))
      (cond
        ((or (wcmatch u "VNI*") (wcmatch u "*VNI-*")) (list "VNI" nil))
        ((or (wcmatch u "TCVN*") (and (wcmatch u "VN[A-Z]*") (> (strlen u) 3)))
         (setq last (substr s (strlen s) 1)
               prev (if (> (strlen s) 1) (substr s (1- (strlen s)) 1) ""))
         ;; chu H cuoi: ten viet hoa chu H sau chu thuong (.VnTimeH) hoac dung ho H da biet (VNTIMEH)
         (list "TCVN"
               (if (and (= (strcase last) "H")                 ; vntimeh.shx viet thuong van la font chu hoa
                        (or (and (= last "H") (wcmatch prev "[a-z]"))
                            (member (substr u 1 (1- (strlen u)))
                                    '("VNTIME" "VNARIAL" "VNHELVET" "VNAVANT" "VNBOOK" "VNCOOPER"
                                      "VNCENTURY" "VNROMAN" "VNCOUR" "VNPALATIN" "VNBLACK" "VNFREE"))))
                 T nil)))
        (t nil)))))

(defun cv:font-target (old / s u hit)      ; ten font cu -> ten font Unicode gan giong
  (setq s (cv:font-base old) u (strcase s))
  (if (= (substr u 1 1) ".") (setq u (substr u 2)))
  (cond
    ((setq hit (assoc (strcase old) *cv-fontmap-user*)) (cdr hit))
    ((setq hit (assoc u *cv-fontmap-user*)) (cdr hit))
    ((wcmatch u "*NARROW*,*COND*,*NARR*") (if (cv:opt "narrow") "Arial Narrow" "Arial"))   ; Arial Narrow ban cu thieu chu Viet co dau nang: mac dinh dung Arial
    ((wcmatch u "*COUR*,*MONO*,*TYPEWR*,*CONSOLE*") "Courier New")
    ((wcmatch u "*BLACK*,*HEAVY*,*IMPACT*") "Arial Black")
    ((wcmatch u "*SCRIPT*,*HAND*,*CALLIG*,*BRUSH*") "Segoe Script")
    ((and (wcmatch (strcase old) "*.SHX") (wcmatch u "*TIME*,*TMS*,*ROMAN*,*SERIF*,*SIMLI*,*AVANT*,*HELVET*")) "Arial")   ; goc SHX manh: Arial (du glyph tieng Viet) + giu he so rong cua style
    ((wcmatch u "*TIME*,*TMS*,*ROMAN*,*SERIF*,*BOOK*,*CENTURY*,*PALAT*,*GARAMOND*,*SCHOOL*,*SOUVEN*,*BODONI*,*CLARENDON*,*CAMBRIA*") "Times New Roman")
    (t "Arial")))

(defun cv:face-file (face)                 ; ten tep .ttf thong dung
  (cond
    ((= face "Arial") "arial.ttf")
    ((= face "Times New Roman") "times.ttf")
    ((= face "Courier New") "cour.ttf")
    ((= face "Arial Narrow") "arialn.ttf")
    ((= face "Arial Black") "ariblk.ttf")
    ((= face "Segoe Script") "segoesc.ttf")
    (t (strcat (cv:replace-all (strcase face T) " " "") ".ttf"))))

;; font da cai tren may chua? (doc registry Windows; khong doc duoc -> coi nhu da co)
(setq *cv-fontlist* 'unset)
(defun cv:fontlist ( / out k v)
  (if (eq *cv-fontlist* 'unset)
    (progn
      (setq out nil)
      (foreach k '("HKEY_LOCAL_MACHINE\\SOFTWARE\\Microsoft\\Windows NT\\CurrentVersion\\Fonts"
                   "HKEY_CURRENT_USER\\Software\\Microsoft\\Windows NT\\CurrentVersion\\Fonts")
        (setq v (vl-catch-all-apply 'vl-registry-descendents (list k T)))
        (if (and v (not (vl-catch-all-error-p v)))
          (foreach n v (setq out (cons (strcase n) out)))))
      (setq *cv-fontlist* out)))
  *cv-fontlist*)
(defun cv:font-installed-p (face / l)
  (setq l (cv:fontlist))
  (if (null l)
    T
    (if (vl-some '(lambda (n) (wcmatch n (strcat (strcase face) "*"))) l) T nil)))

;;; ---------------------------------------------------------------------------
;;; 5. THONG TIN STYLE CHU
;;; ---------------------------------------------------------------------------
(setq *cv-style-fail* nil)
(setq *cv-sty* nil)   ; danh sach (TEN-HOA loai co-hoa font-cu font-moi)

(defun cv:style-face (en / ed xd)
  (setq ed (entget en '("ACAD")))
  (setq xd (cdr (assoc "ACAD" (cdr (assoc -3 ed)))))
  (if xd (cdr (assoc 1000 xd)) nil))

(defun cv:font-missing-p (face file)        ; font cua style khong co tren may?
  (cond
    ((and face (/= face "")) (not (cv:font-installed-p face)))
    ((and file (/= file "")) (null (findfile file)))
    (t nil)))

(setq *cv-cand* nil *cv-guess* nil)
(defun cv:guess-ent (en / ed typ sty str new hit smp)
  (setq ed (entget en) typ (cdr (assoc 0 ed)))
  (if (member typ '("TEXT" "ATTRIB" "ATTDEF" "MTEXT"))
    (progn
      (setq sty (strcase (if (cdr (assoc 7 ed)) (cdr (assoc 7 ed)) "")))
      (if (member sty *cv-cand*)
        (progn
          (setq str (if (= typ "MTEXT") (cv:mtext-get ed) (cdr (assoc 1 ed))))
          (setq new (if (= typ "MTEXT")
                      (cv:mtext-conv str (list "TCVN" nil))
                      (cv:conv-text str "TCVN" nil)))
          ;; chi tin neu ket qua co chu Viet dac trung (ma >= 256)
          (if (and new (vl-some '(lambda (c) (>= c 256)) (cv:decode new)))
            (progn
              (setq hit (assoc sty *cv-guess*))
              (setq smp (cv:unaccent (if (> (strlen new) 40) (substr new 1 40) new)))
              (if hit
                (setq *cv-guess* (subst (list sty (1+ (cadr hit)) (caddr hit)) hit *cv-guess*))
                (setq *cv-guess* (cons (list sty 1 smp) *cv-guess*))))))))))

;; Style co font la/thieu: neu chu trong do dung ma TCVN3 thi doan la TCVN3
(defun cv:guess-styles (cands / ss i c)
  (setq *cv-cand* (mapcar 'car cands) *cv-guess* nil)
  (if *cv-cand*
    (progn
      (setq ss (ssget "_X" '((0 . "TEXT,MTEXT,ATTDEF"))))
      (if ss
        (repeat (setq i (sslength ss))
          (setq i (1- i))
          (cv:guess-ent (ssname ss i))))
      (foreach nm (cv:block-list) (cv:each-in-block nm 'cv:guess-ent))))
  (foreach g *cv-guess*
    (setq c (assoc (car g) cands))
    (if c
      (setq *cv-sty* (append *cv-sty*
               (list (list (car g) "TCVN" nil (nth 1 c) (cv:font-target (nth 1 c))
                           (strcat "đoán theo nội dung (" (itoa (cadr g)) " chữ, vd: " (caddr g) ")"))))))))

(defun cv:scan-styles ( / r nm file en face old k cands c)
  (setq *cv-sty* nil cands nil)
  (setq r (tblnext "STYLE" T))
  (while r
    (setq nm (cdr (assoc 2 r)) file (cdr (assoc 3 r)))
    (if (and nm (/= nm "")
             (= 0 (logand 16 (if (assoc 70 r) (cdr (assoc 70 r)) 0)))
             (not (vl-string-search "|" nm)))
      (progn
        (setq en (tblobjname "STYLE" nm))
        (setq face (if en (cv:style-face en) nil))
        (setq old (if (and face (/= face "")) face file))
        (setq k (cv:font-kind old))
        (if (null k) (setq k (cv:font-kind file) old file))
        (cond
          (k (setq *cv-sty* (cons (list (strcase nm) (car k) (cadr k) old (cv:font-target old)) *cv-sty*)))
          ;; font la va khong co tren may -> thu doan theo noi dung chu
          ((and (/= (cv:cfg "guess") "0") (cv:font-missing-p face file))
           (setq cands (cons (list (strcase nm) (if (and old (/= old "")) old "Arial")) cands))))))
    (setq r (tblnext "STYLE")))
  (setq *cv-sty* (reverse *cv-sty*))
  (if cands (cv:guess-styles (reverse cands)))
  *cv-sty*)

(defun cv:style-info (nm)                  ; -> (loai co-hoa font-cu font-moi) hoac nil
  (if nm (cdr (assoc (strcase nm) *cv-sty*)) nil))

;; dat font TrueType cho style bang ActiveX SetFont: ghi ca ten font ("Times New Roman") lan ten file,
;; nen hop Font Name hien dung ten, khong co dau canh bao "!" nhu khi chi ghi ten file
(defun cv:style-setfont (nm face / d st)
  (setq d (cv:acaddoc))
  (if (and d (not (vl-catch-all-error-p d)))
    (progn
      (setq st (vla-item (vla-get-textstyles d) nm))
      (vla-setfont st face :vlax-false :vlax-false 0 34)
      T)
    nil))

(defun cv:style-apply (nm face / en ed flags old r)
  (setq en (tblobjname "STYLE" nm))
  (setq r (if (and en (not (cv:oc-p))) (vl-catch-all-apply 'cv:style-setfont (list nm face)) nil))
  (if (and en (or (null r) (vl-catch-all-error-p r)))        ; du phong: entmod (OpenCAD hoac ActiveX loi)
    (progn
      (setq ed (entget en '("ACAD")))
      (setq old (cdr (assoc 1071 (cdr (assoc "ACAD" (cdr (assoc -3 ed)))))))
      (setq flags 34)
      (setq ed (vl-remove (assoc -3 ed) ed))
      (setq ed (subst (cons 3 (cv:face-file face)) (assoc 3 ed) ed))
      (if (assoc 4 ed) (setq ed (subst (cons 4 "") (assoc 4 ed) ed)))
      (regapp "ACAD")
      (vl-catch-all-apply 'entmod (list (append ed (list (list -3 (list "ACAD" (cons 1000 face) (cons 1071 flags)))))))
      ;; OpenCAD Studio chua cho LISP doi font cua style (entmod bo qua nhom 3): kiem tra lai
      (if (and (cv:oc-p)
               (/= (strcase (cdr (assoc 3 (tblsearch "STYLE" nm)))) (strcase (cv:face-file face))))
        (setq *cv-style-fail* (cons (cons nm face) *cv-style-fail*)))
      T)
    (if en T nil)))

(defun cv:style-of-dimstyle (dn / r h e)   ; kieu chu cua dimstyle
  (setq r (if dn (tblsearch "DIMSTYLE" dn) nil))
  (if (and r (assoc 340 r) (setq e (cv:to-ename (cdr (assoc 340 r)))))
    (cdr (assoc 2 (entget e)))
    (getvar "DIMTXSTY")))

;;; ---------------------------------------------------------------------------
;;; 6. DOI MA CHU TRONG DOI TUONG
;;; ---------------------------------------------------------------------------
(setq *cv-cnt* nil)
(defun cv:count (k) (setq *cv-cnt* (if (assoc k *cv-cnt*) (subst (cons k (1+ (cdr (assoc k *cv-cnt*)))) (assoc k *cv-cnt*) *cv-cnt*) (cons (cons k 1) *cv-cnt*))))
(defun cv:cnt (k) (if (assoc k *cv-cnt*) (cdr (assoc k *cv-cnt*)) 0))

;; MTEXT: xu ly ma dinh dang, chi doi phan chu
(defun cv:mtext-conv (s kinfo / i n c out buf stack j spec slen nm fk cur chg r)
  ;; kinfo = (loai co-hoa) hoac nil; tra ve chuoi moi hoac nil neu khong doi
  (setq i 1 n (strlen s) out "" buf "" stack nil cur kinfo chg nil)
  (defun cv:mt-flush ( / r)
    (if (> (strlen buf) 0)
      (progn
        (setq r (if cur (cv:conv-text buf (car cur) (cadr cur)) nil))
        (if r (setq out (strcat out r) chg T) (setq out (strcat out buf)))
        (setq buf ""))))
  (while (<= i n)
    (setq c (substr s i 1))
    (cond
      ((= c "{") (cv:mt-flush) (setq stack (cons cur stack) out (strcat out c) i (1+ i)))
      ((= c "}") (cv:mt-flush) (setq cur (if stack (car stack) cur) stack (cdr stack) out (strcat out c) i (1+ i)))
      ((and (= c "\\") (< i n))
       (setq nm (substr s (1+ i) 1))
       (cond
         ;; \U+XXXX la ky tu van ban
         ((and (= (strcase nm) "U") (< (+ i 6) n) (= (substr s (+ i 2) 1) "+"))
          (setq buf (strcat buf (substr s i 7)) i (+ i 7)))
         ;; ma co doi so ket thuc bang ;
         ((member nm '("f" "F" "H" "C" "c" "T" "Q" "W" "A" "S" "p" "N" "h" "q" "t" "w" "a" "s"))
          (cv:mt-flush)
          (setq j (vl-string-search ";" s i))
          (if (null j) (setq j (1- n)))
          (setq spec (substr s i (- (+ j 2) i)))       ; gom ca dau ;
          (setq slen (strlen spec))                     ; do dai goc (truoc khi doi ten font)
          (if (member nm '("f" "F"))
            (progn
              (setq fk (substr spec 3 (- (strlen spec) 3)))      ; "Name|b0|i0..."
              (setq fk (car (cv:split fk "|")))
              (setq cur (cv:font-kind fk))
              (if cur
                (progn
                  (setq spec (strcat (substr spec 1 2) (cv:font-target fk)
                                     (substr spec (+ 3 (strlen fk)))))
                  (setq chg T)))))
          (setq out (strcat out spec) i (+ i slen)))
         (t (cv:mt-flush) (setq out (strcat out (substr s i 2)) i (+ i 2)))))
      (t (setq buf (strcat buf c) i (1+ i)))))
  (cv:mt-flush)
  (if chg out nil))

(defun cv:mtext-get (ed / s)
  (setq s "")
  (foreach g ed (if (= (car g) 3) (setq s (strcat s (cdr g)))))
  (strcat s (cdr (assoc 1 ed))))
(defun cv:chunk (s / out p k)              ; cat chuoi thanh doan <=240 ky tu, khong cat giua \U+
  (setq out nil)
  (while (> (strlen s) 240)
    (setq p 240)
    (setq k (cv:last-bs s p))
    (if (and k (> k (- p 6)) (= (strcase (substr s k 3)) "\\U+")) (setq p (1- k)))
    (setq out (cons (substr s 1 p) out) s (substr s (1+ p))))
  (reverse (cons s out)))
(defun cv:last-bs (s p / i r)
  (setq i p r nil)
  (while (and (> i 0) (> i (- p 7)) (null r))
    (if (= (substr s i 1) "\\") (setq r i))
    (setq i (1- i)))
  r)
(defun cv:mtext-set (ed s / chunks out done)
  (setq chunks (cv:chunk s) out nil done nil)
  (foreach g ed
    (cond
      ((= (car g) 3) nil)
      ((and (= (car g) 1) (not done))
       (foreach c (reverse (cdr (reverse chunks))) (setq out (cons (cons 3 c) out)))
       (setq out (cons (cons 1 (last chunks)) out) done T))
      (t (setq out (cons g out)))))
  (reverse out))

;; mot doi tuong -> so chuoi da doi (0 neu khong)
(defun cv:to-ename (x)                      ; nhom 340/343: AutoCAD tra ename, ban khac co the tra handle
  (cond ((= (type x) (quote ENAME)) x)
        ((= (type x) (quote STR)) (handent x))
        (t nil)))

(defun cv:conv-entity (en / ed typ sty info new r k str dn ha n)
  (setq ed (entget en) typ (cdr (assoc 0 ed)) n 0)
  (cond
    ((member typ '("TEXT" "ATTRIB" "ATTDEF"))
     (setq info (cv:style-info (cdr (assoc 7 ed))))
     (if info
       (if (setq new (cv:conv-text (cdr (assoc 1 ed)) (car info) (cadr info)))
         (progn (entmod (subst (cons 1 new) (assoc 1 ed) ed)) (setq n 1)
                (cv:count (if (= typ "TEXT") "text" "attrib"))))))
    ((= typ "MTEXT")
     (setq info (cv:style-info (cdr (assoc 7 ed))))
     (setq str (cv:mtext-get ed))
     (if (setq new (cv:mtext-conv str (if info (list (car info) (cadr info)) nil)))
       (progn (entmod (cv:mtext-set ed new)) (setq n 1) (cv:count "mtext"))))
    ((= typ "DIMENSION")
     (setq str (cdr (assoc 1 ed)))
     (if (and str (/= str "") (/= str "<>"))
       (progn
         (setq info (cv:style-info (cv:style-of-dimstyle (cdr (assoc 3 ed)))))
         (if (and info (setq new (cv:conv-text str (car info) (cadr info))))
           (progn (entmod (subst (cons 1 new) (assoc 1 ed) ed)) (setq n 1) (cv:count "dim"))))))
    ((= typ "MULTILEADER")
     (setq str (cdr (assoc 304 ed)))
     (if str
       (progn
         (setq info (if (assoc 343 ed)
                      (cv:style-info (cdr (assoc 2 (entget (cv:to-ename (cdr (assoc 343 ed)))))))
                      nil))
         (if (setq new (cv:mtext-conv str (if info (list (car info) (cadr info)) nil)))
           (progn (entmod (subst (cons 304 new) (assoc 304 ed) ed)) (setq n 1) (cv:count "mleader"))))))
    ((= typ "ACAD_TABLE") (cv:count "table-skip"))
    ((and (= typ "INSERT") (eq 1 (cdr (assoc 66 ed))))
     (setq k (entnext en))
     (while (and k (= (cdr (assoc 0 (entget k))) "ATTRIB"))
       (setq n (+ n (cv:conv-entity k)))
       (setq k (entnext k)))))
  n)

;; duyet moi doi tuong trong dinh nghia block
(defun cv:block-list ( / r out nm fl)
  (setq r (tblnext "BLOCK" T) out nil)
  (while r
    (setq nm (cdr (assoc 2 r)) fl (cdr (assoc 70 r)))
    (if (and nm (/= (substr nm 1 1) "*") (= 0 (logand 4 fl)) (not (vl-string-search "|" nm)))
      (setq out (cons nm out)))
    (setq r (tblnext "BLOCK")))
  (reverse out))
(defun cv:xref-list ( / r out fl)
  (setq r (tblnext "BLOCK" T) out nil)
  (while r
    (setq fl (cdr (assoc 70 r)))
    (if (and fl (/= 0 (logand 4 fl)) (assoc 1 r))
      (setq out (cons (list (cdr (assoc 2 r)) (cdr (assoc 1 r))) out)))
    (setq r (tblnext "BLOCK")))
  (reverse out))

(defun cv:each-in-block (nm fn / en e2 ed)
  (setq en (tblobjname "BLOCK" nm))
  (if en
    (progn
      (setq e2 (entnext en))
      (while (and e2 (/= (cdr (assoc 0 (setq ed (entget e2)))) "ENDBLK"))
        (apply fn (list e2))
        (setq e2 (entnext e2))))))

;;; ---------------------------------------------------------------------------
;;; 7. BAO CAO / SAO LUU / XAC NHAN XREF
;;; ---------------------------------------------------------------------------
(defun cv:dwg-path ( / n p)
  (setq n (getvar "DWGNAME") p (getvar "DWGPREFIX"))
  (if (and n p (not (wcmatch (strcase n) "DRAWING#.DWG"))) (strcat p n) nil))

(defun cv:fix-name (path / base ext i cand)         ; ten_fix01.dwg, fix02 ...
  (setq ext (strcase (substr path (- (strlen path) 3))))
  (setq base (substr path 1 (- (strlen path) 4)))
  (setq i 1)
  (while (findfile (setq cand (strcat base "_fix" (if (< i 10) "0" "") (itoa i) (substr path (- (strlen path) 3)))))
    (setq i (1+ i)))
  cand)

(defun cv:backup (path / dst)
  (if (and path (findfile path))
    (progn
      (setq dst (cv:fix-name path))
      (if (vl-file-copy path dst)
        (progn (cv:say (strcat "Sao lưu: " dst)) dst)
        (progn (cv:say (strcat "KHÔNG sao lưu được: " path)) nil)))
    nil))

(setq *cv-xref-ok* nil)      ; o "Cho phep sua xref rieng"
(setq *cv-xref-ans* nil)     ; cau tra loi "Co"/"Khong" trong lan chay nay
(defun cv:ask-xref ( / a)
  (cond
    ((null *cv-xref-ok*) nil)
    ((null (cv:xref-list)) nil)
    ((cv:oc-p) (cv:say "Sửa xref chưa hỗ trợ trên OpenCAD Studio - bỏ qua xref.") nil)
    (*cv-xref-ans* (= *cv-xref-ans* "Co"))
    (t
      (initget "Co Khong")
      (setq a (getkword (cv:t "\nCó sửa xref không? [Co/Khong] <Khong>: ")))
      (setq *cv-xref-ans* (if a a "Khong"))
      (= *cv-xref-ans* "Co"))))

;;; ---------------------------------------------------------------------------
;;; 8. CHUC NANG 1: DOI FONT TCVN3/VNI -> UNICODE
;;; ---------------------------------------------------------------------------
(defun cv:do-font-ss ( / ss i en)
  (setq ss (ssget "_X" '((0 . "TEXT,MTEXT,ATTDEF,DIMENSION,MULTILEADER,INSERT,ACAD_TABLE"))))
  (if ss
    (repeat (setq i (sslength ss))
      (setq i (1- i) en (ssname ss i))
      (vl-catch-all-apply 'cv:conv-entity (list en)))))

(defun cv:do-font (blocks / lines styles nm)
  (cv:scan-styles)
  (if (null *cv-sty*)
    (progn
      (cv:say "Không tìm thấy style chữ dùng font TCVN3/VNI. Không có gì để đổi.")
      ;; van thu MTEXT co font noi tuyen
      (cv:do-font-ss)
      (if (> (+ (cv:cnt "mtext") (cv:cnt "mleader")) 0)
        (cv:say (strcat "Đã đổi chữ trong MTEXT có font nội tuyến: " (itoa (cv:cnt "mtext")))))
      nil)
    (progn
      (setq lines
        (mapcar '(lambda (s) (strcat (nth 3 s) "  ->  " (nth 4 s)
                                     (if (= (nth 1 s) "VNI") "   [VNI]" "")
                                     (if (nth 2 s) "   [chữ hoa]" "")
                                     (if (nth 5 s) (strcat "   [" (nth 5 s) "]") "")
                                     "   (style " (car s) ")"))
                *cv-sty*))
      (if (cv:dlg-list "Đổi font - xem trước đề xuất" lines "Chạy")
        (progn
          (cv:do-font-ss)
          (if blocks
            (foreach nm (cv:block-list)
              (cv:each-in-block nm 'cv:conv-entity)
              (cv:count "block")))
          (if (cv:ask-xref) (cv:xref-run '("font")))
          ;; doi style SAU khi da doi chu (can font cu de biet loai)
          (setq *cv-style-fail* nil)
          (foreach s *cv-sty* (cv:style-apply (car s) (nth 4 s)))
          (if *cv-style-fail*
            (progn
              (cv:say "OpenCAD Studio chưa cho LISP đổi font của style. Chữ đã đổi sang Unicode; hãy đổi font style bằng lệnh STYLE:")
              (foreach f (reverse *cv-style-fail*) (cv:say (strcat "   style " (car f) "  ->  font " (cdr f))))))
          (cv:say (strcat "Font: TEXT " (itoa (cv:cnt "text")) " | MTEXT " (itoa (cv:cnt "mtext"))
                          " | ATTRIB " (itoa (cv:cnt "attrib")) " | DIM " (itoa (cv:cnt "dim"))
                          " | MLEADER " (itoa (cv:cnt "mleader")) " | Block " (itoa (cv:cnt "block"))
                          " | Style đã đổi " (itoa (length *cv-sty*))))
          (if (> (cv:cnt "table-skip") 0)
            (cv:say (strcat "Lưu ý: có " (itoa (cv:cnt "table-skip")) " bảng (TABLE) chưa đổi được - sửa tay.")))
          (cv:regen)
          T)
        nil))))

;;; ---------------------------------------------------------------------------
;;; 9. CHUC NANG 2: CHUAN HOA LAYER (HAU TO -TK268)
;;; ---------------------------------------------------------------------------
(defun cv:ends-with (nm suf / ln ls)
  (setq ln (strlen nm) ls (strlen suf))
  (and (>= ln ls) (= (strcase (substr nm (1+ (- ln ls)))) (strcase suf))))
(defun cv:layer-plan ( / r nm suf out)
  (setq suf (cv:cfg "suffix") out nil)
  (setq r (tblnext "LAYER" T))
  (while r
    (setq nm (cdr (assoc 2 r)))
    (cond
      ((or (= (strcase nm) "0") (= (strcase nm) "DEFPOINTS"))
       (setq out (cons (list nm nm "giu nguyen (layer he thong)") out)))
      ((vl-string-search "|" nm)
       (setq out (cons (list nm nm "layer cua xref") out)))
      ((or (cv:ends-with nm suf) (= (substr (strcase nm) 1 6) "TK268_"))   ; da co hau to (hoac tien to kieu cu)
       (setq out (cons (list nm nm "da co tien to") out)))
      ((tblsearch "LAYER" (strcat nm suf))
       (setq out (cons (list nm nm "trung ten - khong doi") out)))
      (t (setq out (cons (list nm (strcat nm suf) "se doi") out))))
    (setq r (tblnext "LAYER")))
  (reverse out))
(defun cv:layer-st (k)
  (cond ((= k "se doi") "sẽ đổi")
        ((wcmatch k "giu nguyen*") "giữ nguyên (layer hệ thống)")
        ((= k "layer cua xref") "layer của xref")
        ((= k "da co tien to") "đã có hậu tố")
        (t "trùng tên - không đổi")))
(defun cv:layer-rename (old new / en ed)
  (setq en (tblobjname "LAYER" old))
  (if en
    (progn
      (setq ed (entget en))
      (vl-catch-all-apply 'entmod (list (subst (cons 2 new) (assoc 2 ed) ed)))
      (cond
        ((tblsearch "LAYER" new) T)
        ((cv:oc-p) nil)                                   ; OpenCAD: lenh command voi doi so khong chay, de treo lenh RENAME
        (t                                                ; du phong: lenh RENAME
          (vl-catch-all-apply 'command (list "_.-RENAME" "_LA" old new))
          (if (tblsearch "LAYER" new) T nil))))
    nil))

(defun cv:do-layer ( / plan lines n bad)
  (setq plan (cv:layer-plan))
  (setq lines (mapcar '(lambda (p) (strcat (car p) "  ->  " (cadr p) "   [" (cv:layer-st (caddr p)) "]")) plan))
  (if (cv:dlg-list "Chuẩn hóa layer - xem trước" lines "Chạy")
    (progn
      (setq n 0 bad 0)
      (foreach p plan
        (if (= (caddr p) "se doi")
          (if (cv:layer-rename (car p) (cadr p)) (setq n (1+ n)) (setq bad (1+ bad)))))
      (if (cv:ask-xref) (cv:xref-run '("layer")))
      (cv:say (strcat "Layer: đã đổi " (itoa n) " | không đổi: " (itoa (- (length plan) n))
                      (if (> bad 0) (strcat " | LỖI " (itoa bad)) "")))

      T)
    nil))

;;; ---------------------------------------------------------------------------
;;; 10. CHUC NANG 3 & 4: CHINH CO CHU THEO TY LE IN
;;; ---------------------------------------------------------------------------
(setq *cv-N* nil)
(setq *cv-pending* nil)

(defun cv:std-scale (x / best d dd)
  (setq best x d 1e9)
  (foreach s '(1 2 5 10 15 20 25 30 40 50 75 100 150 200 250 300 400 500 750 1000 2000 5000)
    (setq dd (abs (- s x)))
    (if (and (< dd d) (< dd (* 0.03 s))) (setq best s d dd)))
  (if (= best x) (fix (+ x 0.5)) best))

(defun cv:detect-N ( / ss i ed h45 h41 lst best bc n key cnt tbl)
  (setq lst nil)
  (setq ss (ssget "_X" '((0 . "VIEWPORT"))))
  (if ss
    (repeat (setq i (sslength ss))
      (setq i (1- i) ed (entget (ssname ss i)))
      (if (and (assoc 69 ed) (> (cdr (assoc 69 ed)) 1)
               (assoc 45 ed) (assoc 41 ed) (> (cdr (assoc 41 ed)) 1e-6))
        (setq lst (cons (cv:std-scale (/ (cdr (assoc 45 ed)) (cdr (assoc 41 ed)))) lst)))))
  (cond
    (lst
      (setq tbl nil)
      (foreach v lst
        (if (assoc v tbl)
          (setq tbl (subst (cons v (1+ (cdr (assoc v tbl)))) (assoc v tbl) tbl))
          (setq tbl (cons (cons v 1) tbl))))
      (setq best (car tbl))
      (foreach e tbl (if (> (cdr e) (cdr best)) (setq best e)))
      (cons (float (car best)) "viewport trong layout"))
    ((and (getvar "DIMSCALE") (> (getvar "DIMSCALE") 1.0))
     (cons (getvar "DIMSCALE") "DIMSCALE"))
    (t nil)))

(defun cv:get-N ( / v n)
  (cond
    ((cv:opt "scale") (cons (cv:opt "scale") "nhap tay"))
    ((setq v (cv:detect-N)) v)
    ((cv:oc-p)
      (cv:say "Không tự phát hiện được tỷ lệ in: hãy nhập mẫu số tỷ lệ (vd 100) vào ô trong hộp thoại 268CV rồi chạy lại.")
      nil)
    (t
      (setq n (getreal (cv:t "\nKhông tự phát hiện được tỷ lệ. Nhập mẫu số tỷ lệ in (ví dụ 100 cho 1:100): ")))
      (if (and n (> n 0)) (cons n "nhap tay") nil))))

;; phan loai chu
(defun cv:classify (ed str / typ lay u)
  (setq typ (cdr (assoc 0 ed)) lay (strcase (cdr (assoc 8 ed))))
  (setq u (strcase (cv:unaccent (if str str ""))))
  (cond
    ((= typ "DIMENSION") "kichthuoc")
    ((wcmatch lay "*TIEUDE*,*TITLE*,*KHUNGTEN*,*TENBV*") "tieude")
    ((wcmatch lay "*KICHTHUOC*,*DIM*,*COTHEP*") "kichthuoc")
    ((wcmatch lay "*TENPHONG*,*ROOM*") "noibat")
    ((wcmatch u "*MAT BANG*,*MAT CAT*,*MAT DUNG*,*CHI TIET*,*SO DO*,*BAN VE*,*TEN CONG TRINH*") "tieude")
    ((wcmatch u "PHONG *,SANH*,CAU THANG*,WC*,BEP*,KHO*,BAN CONG*,LOGGIA*,HANH LANG*,*PHONG NGU*,*PHONG KHACH*") "noibat")
    ((and (> (strlen u) 0) (<= (strlen u) 8) (wcmatch u "#*") (not (wcmatch u "*[A-Z]*"))) "kichthuoc")
    (t "ghichu")))

(defun cv:near (p lst / r)
  (foreach s lst (if (< (abs (- p s)) 0.02) (setq r s)))
  r)

;; ---- ty le theo vung: moi o luoi quyet dinh ty le rieng tu chinh chieu cao chu cua no ----
(setq *cv-reg* nil *cv-Nloc* nil *cv-vps* nil *cv-cells* nil *cv-cellG* 40000.0 *cv-regcache* nil)
(defun cv:scale-list () '(1 2 5 10 12 15 20 25 30 40 45 50 60 75 80 100 120 125 150 200 250 300 400 500 750 1000 2000))
(defun cv:floor (q / i) (setq i (fix q)) (if (> i q) (1- i) i))
(defun cv:cell-key (pt) (list (cv:floor (/ (car pt) *cv-cellG*)) (cv:floor (/ (cadr pt) *cv-cellG*))))
(defun cv:snap-scale (x / best d)          ; gan nhat trong danh sach ty le chuan (sai <6%), khong co -> nil
  (setq best nil d 1e9)
  (foreach s (cv:scale-list)
    (if (and (< (abs (- s x)) d) (< (abs (- s x)) (* 0.06 s))) (setq best s d (abs (- s x)))))
  (if best (float best) (if (< x 1.0) 1.0 nil)))
(defun cv:hit-count (hs s / n r)
  (setq n 0)
  (foreach h hs
    (setq r (/ h s))
    (if (vl-some '(lambda (q) (< (abs (- r q)) (* 0.03 q))) '(2.2 2.5 3.0 3.5)) (setq n (1+ n))))
  n)
(defun cv:cell-est (hs / n best bs c mode mc hh k tbl)
  (setq n (length hs))
  (cond
    ((< n 3) nil)
    (t
      (setq best 0 bs nil)
      (foreach s (cv:scale-list)
        (setq c (cv:hit-count hs s))
        (if (> c best) (setq best c bs s)))
      (cond
        ((and bs (>= best 3) (>= best (* 0.25 n))) (float bs))
        (t
          (setq tbl nil)
          (foreach h hs
            (setq hh (cv:round h 1))
            (if (assoc hh tbl) (setq tbl (subst (cons hh (1+ (cdr (assoc hh tbl)))) (assoc hh tbl) tbl))
              (setq tbl (cons (cons hh 1) tbl))))
          (setq mode (car tbl))
          (foreach e tbl (if (> (cdr e) (cdr mode)) (setq mode e)))
          (if (>= (cdr mode) (* 0.3 n))
            (cv:snap-scale (/ (car mode) 2.5))
            nil))))))
(defun cv:grid-add (pt h / k e)
  (setq k (cv:cell-key pt))
  (if (setq e (assoc k *cv-cells*))
    (setq *cv-cells* (subst (cons k (cons h (cdr e))) e *cv-cells*))
    (setq *cv-cells* (cons (list k h) *cv-cells*))))
(defun cv:cell-N (k / e c)
  (cond
    ((setq c (assoc k *cv-regcache*)) (cdr c))
    (t
      (setq e (assoc k *cv-cells*))
      (setq c (if e (cv:cell-est (cdr e)) nil))
      (setq *cv-regcache* (cons (cons k c) *cv-regcache*))
      c)))
(defun cv:region-N (pt / v k N dx dy nb vals)
  (cond
    ((null pt) nil)
    ((setq v (vl-some '(lambda (r) (if (and (<= (nth 1 r) (car pt) (nth 2 r)) (<= (nth 3 r) (cadr pt) (nth 4 r))) (car r) nil)) *cv-vps*))
     v)
    (t
      (setq k (cv:cell-key pt))
      (setq N (cv:cell-N k))
      (if (null N)
        (progn
          (setq vals nil)
          (foreach dx '(-1 0 1)
            (foreach dy '(-1 0 1)
              (setq nb (cv:cell-N (list (+ (car k) dx) (+ (cadr k) dy))))
              (if (and nb (not (member nb vals))) (setq vals (cons nb vals)))))
          (if (= (length vals) 1) (setq N (car vals)))))
      N)))
(defun cv:build-regions ( / ss i ed h hs sorted med n x vp s)
  (setq *cv-cells* nil *cv-regcache* nil *cv-vps* nil hs nil)
  (setq ss (ssget "_X" '((0 . "TEXT,MTEXT"))))
  (if ss
    (repeat (setq i (sslength ss))
      (setq i (1- i) ed (entget (ssname ss i)))
      (if (not (and (assoc 67 ed) (= 1 (cdr (assoc 67 ed)))))
        (if (and (assoc 40 ed) (assoc 10 ed) (> (cdr (assoc 40 ed)) 1e-9))
          (progn (setq hs (cons (cdr (assoc 40 ed)) hs))
                 (cv:grid-add (cdr (assoc 10 ed)) (cdr (assoc 40 ed))))))))
  (if hs
    (progn
      (setq sorted (vl-sort hs '<) n (length sorted) med (nth (/ n 2) sorted))
      (setq *cv-cellG* (cond ((>= med 10.0) 40000.0) ((>= med 0.1) 400.0) (t 40.0)))
      (if (cv:opt "cell") (setq *cv-cellG* (float (cv:opt "cell"))))
      ;; gom lai theo o luoi voi kich thuoc o da chon
      (setq x *cv-cells* *cv-cells* nil)
      (setq ss (ssget "_X" '((0 . "TEXT,MTEXT"))))
      (if ss
        (repeat (setq i (sslength ss))
          (setq i (1- i) ed (entget (ssname ss i)))
          (if (not (and (assoc 67 ed) (= 1 (cdr (assoc 67 ed)))))
            (if (and (assoc 40 ed) (assoc 10 ed) (> (cdr (assoc 40 ed)) 1e-9))
              (cv:grid-add (cdr (assoc 10 ed)) (cdr (assoc 40 ed)))))))))
  ;; cua so viewport trong layout: vung model nam trong viewport lay ty le cua viewport
  (setq ss (ssget "_X" '((0 . "VIEWPORT"))))
  (if ss
    (repeat (setq i (sslength ss))
      (setq i (1- i) ed (entget (ssname ss i)))
      (if (and (assoc 69 ed) (> (cdr (assoc 69 ed)) 1) (assoc 45 ed) (assoc 41 ed) (assoc 40 ed)
               (assoc 12 ed) (> (cdr (assoc 41 ed)) 1e-6))
        (progn
          (setq s (cv:std-scale (/ (cdr (assoc 45 ed)) (cdr (assoc 41 ed)))))
          (setq vp (list (float s)
                         (- (car (cdr (assoc 12 ed))) (/ (* (cdr (assoc 40 ed)) s) 2.0))
                         (+ (car (cdr (assoc 12 ed))) (/ (* (cdr (assoc 40 ed)) s) 2.0))
                         (- (cadr (cdr (assoc 12 ed))) (/ (* (cdr (assoc 41 ed)) s) 2.0))
                         (+ (cadr (cdr (assoc 12 ed))) (/ (* (cdr (assoc 41 ed)) s) 2.0))))
          (setq *cv-vps* (cons vp *cv-vps*))))))
  (setq *cv-reg* T))
(defun cv:region-report ( / tbl k N e)
  (setq tbl nil)
  (foreach c *cv-cells*
    (setq N (cv:cell-N (car c)))
    (if N
      (if (setq e (assoc N tbl))
        (setq tbl (subst (cons N (+ (cdr e) (length (cdr c)))) e tbl))
        (setq tbl (cons (cons N (length (cdr c))) tbl)))))
  (setq tbl (vl-sort tbl '(lambda (a b) (> (cdr a) (cdr b)))))
  (cv:say (strcat "Tỷ lệ theo vùng: "
                  (apply 'strcat (mapcar '(lambda (e) (strcat "1:" (rtos (car e) 2 0) " (" (itoa (cdr e)) " chữ)  ")) tbl))
                  (if (> (cv:cnt "size-skip") 0)
                      (strcat "| giữ nguyên " (itoa (cv:cnt "size-skip")) " chữ vì không rõ tỷ lệ") ""))))

;; quy tac co chu: p = co in (mm); tra ve co in moi hoac nil neu giu nguyen
(defun cv:size-rule (p kind / lo hi)
  (setq lo (cv:opt "lo") hi (cv:opt "hi"))
  (cond
    ((and (cv:opt "r_title") (= kind "tieude") (>= p (cv:opt "title")))
     (if (< (abs (- p (fix (+ p 0.5)))) 0.005) nil (float (fix (+ p 0.5)))))
    ((cv:near p '(2.2 2.5 3.0 3.5)) nil)
    ((and (cv:opt "r_min") (< p (cv:opt "min"))) (cv:opt "min"))
    ((and (cv:opt "r_25") (> p (cv:opt "min")) (< p 3.0)) 2.5)
    ((and (cv:opt "r_35") (>= p lo) (<= p hi)) 3.5)
    ((not (cv:opt "r_other")) nil)
    ((= kind "tieude") (if (>= p hi) (if (< p (cv:opt "title")) 5.0 nil) nil))
    ((= kind "kichthuoc") 2.5)
    ((= kind "noibat") 3.5)
    ((= kind "ghichu")
     (cond ((> p hi) nil)
           ((< (abs (- p 3.0)) (abs (- p 3.5))) 3.0)
           (t 3.5)))
    (t nil)))

(defun cv:size-entity (en / ed typ h N p kind new str pt)
  (setq ed (entget en) typ (cdr (assoc 0 ed)))
  (cond
    ((member typ '("TEXT" "MTEXT" "ATTRIB" "ATTDEF"))
     (setq h (cdr (assoc 40 ed)))
     (if (and h (> h 1e-9))
       (progn
         (setq pt (cdr (assoc 10 ed)))
         (setq N (cond
                   ((and (assoc 67 ed) (= 1 (cdr (assoc 67 ed)))) 1.0)
                   (*cv-Nloc* *cv-Nloc*)
                   (*cv-reg* (cv:region-N pt))
                   (t (car *cv-N*))))
         (if (null N)
           (cv:count "size-skip")
           (progn
             (setq p (/ h N))
             (setq str (if (= typ "MTEXT") (cv:mtext-get ed) (cdr (assoc 1 ed))))
             (setq kind (cv:classify ed str))
             (setq new (cv:size-rule p kind))
             (if (and new (> (abs (- new p)) 0.005))
               (progn
                 (entmod (subst (cons 40 (cv:round (* new N) 4)) (assoc 40 ed) ed))
                 (cv:count (strcat "size-" kind))
                 (cv:count "size")))))))))
  (if (and (= typ "INSERT") (eq 1 (cdr (assoc 66 ed))))
    (progn
      (setq en (entnext en))
      (while (and en (= (cdr (assoc 0 (entget en))) "ATTRIB"))
        (cv:size-entity en)
        (setq en (entnext en))))))

;; sua dimstyle: DIMSCALE = N, giu nguyen kich thuoc hieu dung cua mui ten..., DIMTXT = 2.5
(defun cv:fix-dimstyles (N / r nm old k ed)
  (setq r (tblnext "DIMSTYLE" T))
  (while r
    (setq nm (cdr (assoc 2 r)))
    (if (and (= 0 (logand 16 (if (assoc 70 r) (cdr (assoc 70 r)) 0))) (not (vl-string-search "|" nm)))
      (progn
        (setq old (if (assoc 40 r) (cdr (assoc 40 r)) 1.0))
        (if (< old 1e-9) (setq old 1.0))
        (setq ed r)
        (foreach g '(41 42 43 44 141 142 147)
          (if (assoc g ed)
            (setq ed (subst (cons g (* (cdr (assoc g r)) (/ old N))) (assoc g ed) ed))))
        (if (assoc 40 ed) (setq ed (subst (cons 40 N) (assoc 40 ed) ed)) (setq ed (append ed (list (cons 40 N)))))
        (if (assoc 140 ed) (setq ed (subst (cons 140 2.5) (assoc 140 ed) ed)))
        (vl-catch-all-apply 'entmod (list ed))
        (cv:count "dimstyle")))
    (setq r (tblnext "DIMSTYLE"))))

(defun cv:size-report ()
  (cv:say (strcat "Cỡ chữ: đã chỉnh " (itoa (cv:cnt "size")) " chữ"
                  " (tiêu đề " (itoa (cv:cnt "size-tieude"))
                  " | nổi bật " (itoa (cv:cnt "size-noibat"))
                  " | ghi chú " (itoa (cv:cnt "size-ghichu"))
                  " | kích thước " (itoa (cv:cnt "size-kichthuoc")) ")"
                  (if (> (cv:cnt "dimstyle") 0) (strcat " | dimstyle " (itoa (cv:cnt "dimstyle"))) ""))))

(defun cv:blk-N (nm / ss ed sx rn)       ; ty le cho chu trong dinh nghia block = ty le vung cua INSERT dau tien / he so scale
  (setq ss (ssget "_X" (list '(0 . "INSERT") (cons 2 nm))))
  (if ss
    (progn
      (setq ed (entget (ssname ss 0)))
      (setq sx (abs (if (assoc 41 ed) (cdr (assoc 41 ed)) 1.0)))
      (if (< sx 1e-9) (setq sx 1.0))
      (setq rn (cv:region-N (cdr (assoc 10 ed))))
      (if rn (/ rn sx) nil))
    nil))

(defun cv:do-size-all (blocks / ss i en nm)
  (if (null (cv:dlg-size)) nil
    (progn
      (setq *cv-N* (cv:get-N))
      (if (null *cv-N*) (progn (cv:say "Không có tỷ lệ - bỏ qua chỉnh cỡ chữ.") nil)
        (progn
          (cv:say (strcat "Tỷ lệ in chung: 1:" (rtos (car *cv-N*) 2 0) " (" (cdr *cv-N*) ")"))
          (setq *cv-reg* nil *cv-Nloc* nil)
          (if (not (cv:opt "scale")) (cv:build-regions))   ; tu nhap ty le thi dung dung ty le do cho ca ban ve
          (setq ss (ssget "_X" '((0 . "TEXT,MTEXT,ATTDEF,INSERT"))))
          (if ss (repeat (setq i (sslength ss)) (setq i (1- i)) (cv:size-entity (ssname ss i))))
          (if blocks
            (foreach nm (cv:block-list)
              (setq *cv-Nloc* (if *cv-reg* (cv:blk-N nm) (car *cv-N*)))
              (if *cv-Nloc* (cv:each-in-block nm 'cv:size-entity) (cv:count "size-skip"))
              (setq *cv-Nloc* nil)))
          (if *cv-reg* (cv:region-report))
          (setq *cv-reg* nil)
          (if (cv:opt "dims") (cv:fix-dimstyles (car *cv-N*)))
          (if (cv:ask-xref) (cv:xref-run '("size")))
          (cv:size-report)
          (cv:regen)
          T)))))

;; theo vung chon
(defun cv:insert-count (nm / ss)
  (setq ss (ssget "_X" (list '(0 . "INSERT") (cons 2 nm))))
  (if ss (sslength ss) 0))

(defun cv:do-size-sel (blocks / ss i en ed typ nm done sel-ins other)
  (if (null (cv:dlg-size)) nil
    (progn
      (setq *cv-N* (cv:get-N))
      (if (null *cv-N*) nil
        (progn
          (cv:say (strcat "Tỷ lệ in: 1:" (rtos (car *cv-N*) 2 0) " (" (cdr *cv-N*) ")"))
          (setq *cv-reg* nil *cv-Nloc* (car *cv-N*))
          (if (cv:oc-p)
            (progn
              (setq ss (ssget "_I"))        ; OpenCAD: dung vung da chon san truoc khi go 268CV
              (if (null ss) (cv:say "Chưa có đối tượng nào được chọn: hãy chọn vùng cần chỉnh TRƯỚC, rồi gõ 268CV và tích mục 4.")))
            (progn
              (princ (cv:t "\nQuét chọn vùng cần chỉnh cỡ chữ (Enter để xác nhận): "))
              (setq ss (ssget))))
          (if (null ss)
            (progn (cv:say "Không chọn đối tượng nào.") nil)
            (progn
              (setq done nil)
              (repeat (setq i (sslength ss))
                (setq i (1- i) en (ssname ss i) ed (entget en) typ (cdr (assoc 0 ed)))
                (cond
                  ((member typ '("TEXT" "MTEXT" "ATTDEF")) (cv:size-entity en))
                  ((= typ "INSERT")
                   (cv:size-entity en)                        ; thuoc tinh (ATTRIB)
                   (setq nm (cdr (assoc 2 ed)))
                   (cond
                     ((assoc nm done) nil)
                     ((and (tblsearch "BLOCK" nm)
                           (/= 0 (logand 4 (cdr (assoc 70 (tblsearch "BLOCK" nm))))))
                      (setq done (cons (cons nm 'xref) done))
                      (if (cv:ask-xref) (cv:xref-run '("size")) (cv:say (strcat "Bỏ qua xref " nm))))
                     (t
                      (setq done (cons (cons nm 'blk) done))
                      (cv:each-in-block nm 'cv:size-entity)
                      (cv:count "block")
                      (setq other (- (cv:insert-count nm) 1))
                      (if (> other 0)
                        (cv:say (strcat "Block " nm ": sửa trong định nghĩa nên " (itoa other) " bản sao khác cũng đổi theo"))))))
                  ((= typ "DIMENSION") (cv:count "dim-skip"))))
              (if (> (cv:cnt "dim-skip") 0)
                (cv:say (strcat "Lưu ý: " (itoa (cv:cnt "dim-skip")) " dimension trong vùng không chỉnh riêng được - dùng nút 3 (chỉnh theo dimstyle).")))
              (setq *cv-Nloc* nil)
              (cv:size-report)
              (cv:regen)
              T)))))))

;;; ---------------------------------------------------------------------------
;;; 11. XREF (qua ObjectDBX - chi AutoCAD; phan mem khac se bao khong ho tro)
;;; ---------------------------------------------------------------------------
(defun cv:xref-path (p / f)
  (setq f (findfile p))
  (if (null f) (setq f (findfile (strcat (getvar "DWGPREFIX") p))))
  f)

(defun cv:dbx-open (path / acad dbx ver)
  (setq acad (vl-catch-all-apply 'vlax-get-acad-object nil))
  (if (or (null acad) (vl-catch-all-error-p acad))
    nil
    (progn
      (setq ver (itoa (atoi (substr (getvar "ACADVER") 1 2))))
      (setq dbx (vl-catch-all-apply 'vla-getinterfaceobject
                  (list acad (strcat "ObjectDBX.AxDbDocument." ver))))
      (if (or (null dbx) (vl-catch-all-error-p dbx))
        (setq dbx (vl-catch-all-apply 'vla-getinterfaceobject (list acad "ObjectDBX.AxDbDocument"))))
      (if (or (null dbx) (vl-catch-all-error-p dbx))
        nil
        (if (vl-catch-all-error-p (vl-catch-all-apply 'vla-open (list dbx path)))
          nil
          dbx)))))

(defun cv:dbx-styles (dbx / tbl out tf b i c p nm k)
  (setq out nil)
  (vlax-for st (vla-get-textstyles dbx)
    (setq tf "" b nil i nil c nil p nil)
    (vl-catch-all-apply 'vla-getfont (list st 'tf 'b 'i 'c 'p))
    (setq nm (vla-get-name st))
    (setq k (cv:font-kind (if (and tf (/= tf "")) tf (vla-get-fontfile st))))
    (if k (setq out (cons (list (strcase nm) (car k) (cadr k)
                                (if (and tf (/= tf "")) tf (vla-get-fontfile st))
                                (cv:font-target (if (and tf (/= tf "")) tf (vla-get-fontfile st)))
                                st b i) out))))
  out)

(defun cv:dbx-text (obj sty acts / on s new h N p kind info)
  (setq on (vla-get-objectname obj))
  (cond
    ((member on '("AcDbText" "AcDbMText" "AcDbAttributeDefinition"))
     (if (member "font" acts)
       (progn
         (setq s (vla-get-textstring obj))
         (setq info (cdr (assoc (strcase (vla-get-stylename obj)) sty)))
         (setq new (if (= on "AcDbMText")
                     (cv:mtext-conv s (if info (list (car info) (cadr info)) nil))
                     (if info (cv:conv-text s (car info) (cadr info)) nil)))
         (if new (progn (vla-put-textstring obj new) (cv:count "xref-text")))))
     (if (and (member "size" acts) *cv-N*)
       (progn
         (setq h (vla-get-height obj) N (car *cv-N*))
         (if (> h 1e-9)
           (progn
             (setq kind (cv:classify (list (cons 0 "TEXT") (cons 8 (vla-get-layer obj))) (vla-get-textstring obj)))
             (setq p (cv:size-rule (/ h N) kind))
             (if p (progn (vla-put-height obj (cv:round (* p N) 4)) (cv:count "xref-size"))))))))))

(defun cv:xref-run (acts / x path dbx sty done pre ok)
  (foreach x (cv:xref-list)
    (setq path (cv:xref-path (cadr x)))
    (cond
      ((member path done) nil)
      ((null path) (cv:say (strcat "Không tìm thấy file xref: " (cadr x))))
      (t
        (setq done (cons path done))
        (if *cv-backup* (cv:backup path))
        (setq dbx (cv:dbx-open path))
        (if (null dbx)
          (cv:say (strcat "Không sửa được xref " (cadr x) ": phần mềm này không hỗ trợ ObjectDBX (chỉ AutoCAD)."))
          (progn
            (setq sty (if (member "font" acts) (cv:dbx-styles dbx) nil))
            (setq pre (cv:cfg "suffix"))
            (vlax-for blk (vla-get-blocks dbx)
              (if (/= (substr (vla-get-name blk) 1 1) "*")
                (vlax-for o blk (cv:dbx-text o sty acts))
                (if (member (vla-get-name blk) '("*Model_Space"))
                  (vlax-for o blk (cv:dbx-text o sty acts)))))
            (if (member "font" acts)
              (foreach s sty (vl-catch-all-apply 'vla-setfont (list (nth 5 s) (nth 4 s) (nth 6 s) (nth 7 s) 0 34))))
            (if (member "layer" acts)
              (vlax-for l (vla-get-layers dbx)
                (setq ok (vla-get-name l))
                (if (and (/= (strcase ok) "0") (/= (strcase ok) "DEFPOINTS")
                         (not (cv:ends-with ok pre))
                         (not (vl-string-search "|" ok)))
                  (vl-catch-all-apply 'vla-put-name (list l (strcat ok pre))))))
            (if (vl-catch-all-error-p (vl-catch-all-apply 'vla-saveas (list dbx path)))
              (cv:say (strcat "Không lưu được xref " path))
              (cv:say (strcat "Đã sửa xref: " path)))
            (vl-catch-all-apply 'vlax-release-object (list dbx))))))))

;;; ---------------------------------------------------------------------------
;;; 12. QUET VA CAI FONT (LAN / NGOAI LAN)
;;; ---------------------------------------------------------------------------
(defun cv:obf (s / l)                     ; lam roi mat khau (khong phai ma hoa an toan)
  (vl-list->string (mapcar '(lambda (c) (+ c 1)) (reverse (vl-string->list s)))))
(defun cv:unobf (s)
  (vl-list->string (reverse (mapcar '(lambda (c) (- c 1)) (vl-string->list s)))))
(defun cv:pw-load ( / v)
  (setq v (vl-catch-all-apply 'vl-registry-read (list "HKEY_CURRENT_USER\\Software\\268CV" "pw")))
  (if (and v (not (vl-catch-all-error-p v)) (= (type v) 'STR)) (cv:unobf v) ""))
(defun cv:pw-save (pw)
  (vl-catch-all-apply 'vl-registry-write (list "HKEY_CURRENT_USER\\Software\\268CV" "pw" (cv:obf pw))))

(defun cv:urlenc (s)
  (setq s (cv:replace-all s "%" "%25"))
  (setq s (cv:replace-all s " " "%20"))
  (setq s (cv:replace-all s "[" "%5B"))
  (cv:replace-all s "]" "%5D"))

;; GET qua MSXML (Windows). Tra ve (ma-trang-thai chuoi-noi-dung doi-tuong) hoac nil
(setq *cv-last-url* nil *cv-last-pw* nil)
(defun cv:http (url pw / x st)
  (setq *cv-last-url* url *cv-last-pw* pw)
  (setq x (vl-catch-all-apply 'vlax-create-object (list "MSXML2.ServerXMLHTTP.6.0")))
  (if (or (null x) (vl-catch-all-error-p x))
    nil
    (if (vl-catch-all-error-p
          (vl-catch-all-apply
            '(lambda ()
               (vlax-invoke-method x 'open "GET" url :vlax-false)
               (if (and pw (/= pw "")) (vlax-invoke-method x 'setRequestHeader "X-268-Pass" pw))
               (vlax-invoke-method x 'send))))
      nil
      (list (vlax-get-property x 'status) (vlax-get-property x 'responseText) x))))

(defun cv:missing-arg ()                    ; doi so "bo trong" cho ham COM co tham so tuy chon
  (vlax-make-variant -2147352572 10))

(defun cv:save-adodb (x path / s)
  (setq s (vlax-create-object "ADODB.Stream"))
  (vlax-put-property s 'Type 1)
  (vlax-invoke-method s 'Open (cv:missing-arg) (cv:missing-arg) (cv:missing-arg) (cv:missing-arg) (cv:missing-arg))
  (vlax-invoke-method s 'Write (vlax-get-property x 'responseBody))
  (vlax-invoke-method s 'SaveToFile path 2)
  (vlax-invoke-method s 'Close)
  (vlax-release-object s)
  T)

;; du phong: dung curl.exe co san cua Windows 10/11 de tai thang ve file
(defun cv:save-curl (path / sh cmd rc)
  (if (and *cv-last-url* (cv:win-p))
    (progn
      (if (findfile path) (vl-file-delete path))
      (setq sh (vlax-create-object "WScript.Shell"))
      (setq cmd (strcat "curl.exe -s -f -L -o \"" path "\" "
                        (if (and *cv-last-pw* (/= *cv-last-pw* "")) (strcat "-H \"X-268-Pass: " *cv-last-pw* "\" ") "")
                        "\"" *cv-last-url* "\""))
      (setq rc (vlax-invoke-method sh 'Run cmd 0 :vlax-true))
      (vlax-release-object sh)
      (if (and (= rc 0) (findfile path)) T nil))
    nil))

(defun cv:http-save (x path / r)
  (setq r (vl-catch-all-apply 'cv:save-adodb (list x path)))
  (if (and (not (vl-catch-all-error-p r)) r (findfile path))
    T
    (progn
      (setq r (vl-catch-all-apply 'cv:save-curl (list path)))
      (if (and (not (vl-catch-all-error-p r)) r) T nil))))

(defun cv:tmp-dir ( / d)
  (setq d (getenv "TEMP"))
  (if (null d) (setq d "/tmp"))
  d)

(defun cv:font-dir ( / d)
  (if (cv:win-p)
    (progn
      (setq d (strcat (getenv "LOCALAPPDATA") "\\Microsoft\\Windows\\Fonts"))
      (if (not (vl-file-directory-p d)) (vl-mkdir d))
      d)
    (progn
      (setq d (strcat (getenv "HOME") "/.local/share/fonts"))
      (if (not (vl-file-directory-p d)) (vl-mkdir d))
      d)))

(defun cv:install-font (file / dst nm)
  (setq nm (cv:font-base file))
  (setq dst (strcat (cv:font-dir) (if (cv:win-p) "\\" "/") (vl-filename-base file) (vl-filename-extension file)))
  (if (findfile dst) (vl-file-delete dst))
  (if (vl-file-copy file dst)
    (progn
      (if (cv:win-p)
        (vl-catch-all-apply 'vl-registry-write
          (list "HKEY_CURRENT_USER\\Software\\Microsoft\\Windows NT\\CurrentVersion\\Fonts"
                (strcat (vl-filename-base file) " (TrueType)") dst)))
      dst)
    nil))

;; tim file font cua mot ho font trong thu muc (de quy 1 cap): tra ve danh sach duong dan
(defun cv:find-in-dir (root fam / out d sub)
  (setq out nil)
  (if (and root (vl-file-directory-p root))
    (progn
      ;; thu muc trung ten ho font
      (foreach d (vl-directory-files root nil -1)
        (if (and (not (member d '("." ".."))) (= (strcase d) (strcase fam)))
          (setq sub (strcat root (if (cv:win-p) "\\" "/") d))))
      (if sub
        (foreach f (vl-directory-files sub "*.ttf" 1)
          (setq out (cons (strcat sub (if (cv:win-p) "\\" "/") f) out))))
      ;; hoac file ten bat dau bang ho font ngay trong thu muc
      (foreach f (vl-directory-files root (strcat (cv:replace-all fam " " "") "*.ttf") 1)
        (setq out (cons (strcat root (if (cv:win-p) "\\" "/") f) out)))))
  out)

(defun cv:fonts-from-wan (fam pw / url r lines out)
  (setq url (strcat (cv:cfg "wan_url") "/api/find?q=" (cv:urlenc fam)))
  (setq r (cv:http url pw))
  (cond
    ((null r) (cv:say "Không kết nối được máy chủ font ngoài LAN (kiểm tra Internet).") nil)
    ((= (car r) 401) (cv:say "Sai mật khẩu.") 'badpw)
    ((/= (car r) 200) (cv:say (strcat "Máy chủ trả về lỗi " (itoa (car r)))) nil)
    (t
      (setq out nil)
      (foreach l (cv:split (cadr r) "\n")
        (setq l (cv:trim l))
        (if (/= l "") (setq out (cons l out))))
      out)))

(defun cv:fonts-run (mode folder pw / need got dst n fam files tmp r x alt rel f)
  (setq need nil)
  (foreach s *cv-sty* (if (not (member (nth 4 s) need)) (setq need (cons (nth 4 s) need))))
  (if (null need)
    (progn
      (cv:scan-styles)
      (foreach s *cv-sty* (if (not (member (nth 4 s) need)) (setq need (cons (nth 4 s) need))))))
  (if (null need) (setq need '("Arial" "Times New Roman")))
  (setq need (vl-remove-if 'cv:font-installed-p need))
  (if (null need)
    (progn (cv:say "Các font Unicode cần dùng đã có trên máy.") T)
    (progn
      (cv:say (strcat "Cần cài font: " (apply 'strcat (mapcar '(lambda (f) (strcat f "; ")) need))))
      (setq n 0)
      (foreach fam need
        (setq files nil)
        ;; font thuong hieu cua Windows khong co trong kho -> thay bang font tuong thich so do
        (setq r fam)
        (foreach alt (cond ((= fam "Arial") '("Arial" "Arimo")) ((= fam "Times New Roman") '("Times New Roman" "Tinos"))
                           ((= fam "Courier New") '("Courier New" "Cousine")) (t (list fam)))
          (if (null files)
            (progn
              (if (member mode '("auto" "lan"))
                (setq files (append files (cv:find-in-dir (cv:cfg "lan_uni") alt))))
              (if (and (null files) (= mode "folder") folder)
                (setq files (cv:find-in-dir folder alt))))))
        (if (and (null files) (member mode '("auto" "wan")))
          (foreach alt (cond ((= fam "Arial") '("Arimo")) ((= fam "Times New Roman") '("Tinos"))
                             ((= fam "Courier New") '("Cousine")) (t (list fam)))
            (if (null files)
              (progn
                (setq r (cv:fonts-from-wan alt pw))
                (cond
                  ((eq r 'badpw) (setq files 'badpw))
                  ((and (listp r) r)
                   (setq files nil)
                   (foreach rel r
                     (setq tmp (strcat (cv:tmp-dir) (if (cv:win-p) "\\" "/") (vl-filename-base rel) (vl-filename-extension rel)))
                     (setq x (cv:http (strcat (cv:cfg "wan_url") "/api/get?f=" (cv:urlenc rel)) pw))
                     (if (and x (= (car x) 200) (cv:http-save (caddr x) tmp))
                       (setq files (cons tmp files))))))))))
        (cond
          ((eq files 'badpw) (setq n -1000))
          ((null files) (cv:say (strcat "Không tìm thấy font " fam " ở các nguồn đã chọn.")))
          (t (foreach f files
               (if (cv:install-font f) (setq n (1+ n)))))))
      (if (< n 0)
        nil
        (progn
          (cv:say (strcat "Đã cài " (itoa n) " file font vào " (cv:font-dir) ". Mở lại phần mềm CAD để nhận font mới."))
          T)))))

;;; ---------------------------------------------------------------------------
;;; 13. HOP THOAI (DCL tu sinh)
;;; ---------------------------------------------------------------------------
(defun cv:write-dcl (lines / p f)
  (setq p (vl-filename-mktemp "268cv" nil ".dcl"))
  (setq f (open p "w"))
  (foreach l lines (write-line l f))
  (close f)
  p)
(defun cv:dcl-q (s) (strcat "\"" (cv:replace-all (cv:t s) "\"" "'") "\""))

;; OpenCAD Studio: hop thoai DCL thu hai trong cung mot lenh bi hien nham hop thoai dau tien
;; => tu hop thoai thu hai tro di dung dong lenh (getkword/getstring) thay cho DCL.
(defun cv:oc-p ( / v)
  (setq v (vl-catch-all-apply 'getvar (list "PLATFORM")))
  (and v (not (vl-catch-all-error-p v)) (= (type v) 'STR) (wcmatch (strcase v) "*OPENCAD*")))
(defun cv:cl-yes (prompt / a)                ; hoi Co/Khong tren dong lenh, Enter = Co
  (initget "Co Khong")
  (setq a (getkword (cv:t (strcat "\n" prompt " [Co/Khong] <Co>: "))))
  (or (null a) (= a "Co")))
(defun cv:cl-num (prompt cur / a)            ; nhap so, Enter giu gia tri hien tai
  (setq a (getstring (cv:t (strcat "\n" prompt " <" cur ">: "))))
  (if (and a (cv:num a)) (cv:num a) nil))

(defun cv:show (lines name init / p id r)
  (setq p (cv:write-dcl lines))
  (setq id (load_dialog p))
  (if (or (null id) (< id 0))
    (progn (cv:say "Không mở được hộp thoại (DCL).") nil)
    (progn
      (if (new_dialog name id)
        (progn
          (eval init)
          (setq r (vl-catch-all-apply 'start_dialog nil))
          (if (vl-catch-all-error-p r)
            (progn (princ (strcat "\n268CV loi hop thoai: " (vl-catch-all-error-message r))) (setq r nil))))
        (setq r nil))
      (unload_dialog id)
      (vl-file-delete p)
      r)))

;; hop thoai danh sach + nut Chay/Huy
(defun cv:dlg-list (title items ok / r n)
  (if (cv:oc-p)
    (progn
      (princ (cv:t (strcat "\n--- " title " ---")))
      (setq n 0)
      (foreach i items
        (setq n (1+ n))
        (if (<= n 12) (princ (cv:t (strcat "\n  " i)))))
      (if (> n 12) (princ (cv:t (strcat "\n  ... và " (itoa (- n 12)) " dòng nữa"))))
      T)
    (cv:dlg-list-dcl title items ok)))
(defun cv:dlg-list-dcl (title items ok / r)
  (setq r
    (cv:show
      (list
        (strcat "cv_list : dialog { label = " (cv:dcl-q title) ";")
        "  : list_box { key = \"lst\"; width = 90; height = 14; allow_accept = false; }"
        "  : row { alignment = right;"
        (strcat "    : button { key = \"accept\"; label = " (cv:dcl-q ok) "; is_default = true; width = 14; fixed_width = true; }")
        (strcat "    : button { key = \"cancel\"; label = " (cv:dcl-q "Hủy") "; is_cancel = true; width = 14; fixed_width = true; }")
        "  }"
        "}")
      "cv_list"
      '(progn (start_list "lst") (foreach i items (add_list i)) (end_list))))
  (= r 1))

;; hop thoai chinh
(defun cv:dlg-main ( / r res haspw)
  (setq res nil)
  (setq haspw (/= (cv:pw-load) ""))          ; da luu mat khau ngoai LAN -> an o nhap
  (setq r
    (cv:show
      (list
        (strcat "cv_main : dialog { label = " (cv:dcl-q (strcat "268CV - Chuẩn hóa bản vẽ ver" *cv-ver*)) ";")
        (strcat "  : text { label = " (cv:dcl-q "Chọn một hoặc nhiều chức năng rồi bấm Xử lý:") "; }")
        (strcat "  : toggle { key = \"t1\"; label = " (cv:dcl-q "1. Đổi font TCVN3/VNI → Unicode") "; value = \"1\"; }")
        (strcat "  : toggle { key = \"t2\"; label = " (cv:dcl-q "2. Chuẩn hóa layer (hậu tố -TK268)") "; value = \"1\"; }")
        (strcat "  : toggle { key = \"t3\"; label = " (cv:dcl-q "3. Chỉnh cỡ chữ — cả bản vẽ") "; value = \"1\"; }")
        (strcat "  : toggle { key = \"t4\"; label = " (cv:dcl-q "4. Chỉnh cỡ chữ — theo vùng chọn") "; }")
        (strcat "  : toggle { key = \"t5\"; label = " (cv:dcl-q "5. Làm sạch bản vẽ (lệnh PU / PURGE)") "; value = \"1\"; }")
        (if (cv:oc-p) "" (strcat "  : toggle { key = \"t6\"; label = " (cv:dcl-q "6. Cấu hình và đường dẫn") "; }"))
        "  : spacer { height = 0.5; }"
        (strcat "  : toggle { key = \"o_block\"; label = " (cv:dcl-q "Gồm chữ trong block") "; value = \"1\"; }")
        (strcat "  : toggle { key = \"o_xref\"; label = " (cv:dcl-q "Cho phép sửa xref riêng (mặc định tắt: Không sửa xref)") "; value = \"0\"; }")
        (strcat "  : toggle { key = \"o_bak\"; label = " (cv:dcl-q "Sao lưu file trước khi sửa (bản mới có hậu tố fix01, fix02…)") "; value = \"0\"; }")
        (strcat "  : edit_box { key = \"e_scale\"; label = " (cv:dcl-q "Mẫu số tỷ lệ in (vd 100; để trống = tự phát hiện):") "; edit_width = 8; }")
        (if haspw "" (strcat "  : edit_box { key = \"e_pw\"; label = " (cv:dcl-q "Mật khẩu ngoài LAN (nhập một lần, lưu trên máy):") "; password_char = \"*\"; edit_width = 14; }"))
        (strcat "  : edit_box { key = \"e_path\"; label = " (cv:dcl-q "Thêm đường dẫn font (tùy chọn):") "; edit_width = 34; }")
        "  : spacer { height = 0.5; }"
        "  : row { alignment = right;"
        (strcat "    : button { key = \"accept\"; label = " (cv:dcl-q "Xử lý") "; is_default = true; width = 14; fixed_width = true; }")
        (strcat "    : button { key = \"cancel\"; label = " (cv:dcl-q "Đóng") "; is_cancel = true; width = 14; fixed_width = true; }")
        "  }"
        "}")
      "cv_main"
      (list 'action_tile "accept"
         (strcat "(setq res (mapcar '(lambda (k) (cons k (get_tile k))) '(\"t1\" \"t2\" \"t3\" \"t4\" \"t5\" "
                 (if (cv:oc-p) "" "\"t6\" ")
                 "\"o_block\" \"o_xref\" \"o_bak\" \"e_scale\" " (if haspw "" "\"e_pw\" ") "\"e_path\"))) (done_dialog 1)"))))
  (if (= r 1) res nil))

;; hop thoai co chu
(defun cv:dlg-size ( / r out)
  (if (cv:oc-p)
    (cv:dlg-size-cl)
    (cv:dlg-size-dcl)))
(defun cv:dlg-size-cl ()                      ; OpenCAD: khong hoi them, dung ty le da nhap o hop thoai chinh
  (cv:say (strcat "Cỡ chữ in (mm): tối thiểu " (cv:fmt (cv:opt "min")) " | 3,5: " (cv:fmt (cv:opt "lo")) "–" (cv:fmt (cv:opt "hi")) " | tiêu đề từ " (cv:fmt (cv:opt "title"))))
  T)
(defun cv:dlg-size-dcl ( / r out)
  (setq out nil)
  (setq r
    (cv:show
      (list
        (strcat "cv_size : dialog { label = " (cv:dcl-q "Cỡ chữ theo tỷ lệ in") ";")
        "  : row {"
        (strcat "    : text { label = " (cv:dcl-q "Mẫu số tỷ lệ (để trống = tự phát hiện, vd 100 cho 1:100):") "; }")
        "    : edit_box { key = \"e_scale\"; width = 8; edit_width = 8; }"
        "  }"
        (strcat "  : toggle { key = \"r_min\"; label = " (cv:dcl-q "Chữ nhỏ hơn mức tối thiểu → tăng lên mức đó") "; value = \"1\"; }")
        "  : row {"
        (strcat "    : text { label = " (cv:dcl-q "    Mức tối thiểu (mm):") "; }")
        "    : edit_box { key = \"e_min\"; width = 8; edit_width = 8; }"
        "  }"
        (strcat "  : toggle { key = \"r_25\"; label = " (cv:dcl-q "Chữ trên mức tối thiểu và nhỏ hơn 3,0 → đưa về 2,5") "; value = \"1\"; }")
        (strcat "  : toggle { key = \"r_35\"; label = " (cv:dcl-q "Chữ gần 3,5 → đưa về 3,5. Khoảng (mm):") "; value = \"1\"; }")
        "  : row {"
        (strcat "    : edit_box { key = \"e_lo\"; label = " (cv:dcl-q "Từ") "; width = 12; edit_width = 6; }")
        (strcat "    : edit_box { key = \"e_hi\"; label = " (cv:dcl-q "đến") "; width = 12; edit_width = 6; }")
        "  }"
        (strcat "  : toggle { key = \"r_title\"; label = " (cv:dcl-q "Tiêu đề chính từ (mm) trở lên → làm tròn về số nguyên:") "; value = \"1\"; }")
        "  : edit_box { key = \"e_title\"; width = 12; edit_width = 6; }"
        (strcat "  : toggle { key = \"r_other\"; label = " (cv:dcl-q "Cỡ lẻ còn lại: Tự nhận diện chữ là gì để căn chỉnh") "; value = \"1\"; }")
        (strcat "  : toggle { key = \"dims\"; label = " (cv:dcl-q "Chỉnh luôn dimension (DIMSCALE / DIMTXT)") "; value = \"1\"; }")
        "  : row { alignment = right;"
        (strcat "    : button { key = \"accept\"; label = " (cv:dcl-q "Chạy") "; is_default = true; width = 12; fixed_width = true; }")
        (strcat "    : button { key = \"cancel\"; label = " (cv:dcl-q "Hủy") "; is_cancel = true; width = 12; fixed_width = true; }")
        "  }"
        "}")
      "cv_size"
      '(progn
         (set_tile "e_scale" (if (cv:opt "scale") (cv:fmt (cv:opt "scale")) ""))
         (set_tile "e_min" (cv:fmt (cv:opt "min")))
         (set_tile "e_lo" (cv:fmt (cv:opt "lo")))
         (set_tile "e_hi" (cv:fmt (cv:opt "hi")))
         (set_tile "e_title" (cv:fmt (cv:opt "title")))
         (action_tile "accept"
           "(setq out (list (get_tile \"e_scale\") (get_tile \"e_min\") (get_tile \"e_lo\") (get_tile \"e_hi\") (get_tile \"e_title\") (get_tile \"r_min\") (get_tile \"r_25\") (get_tile \"r_35\") (get_tile \"r_title\") (get_tile \"r_other\") (get_tile \"dims\"))) (done_dialog 1)"))))
  (if (= r 1)
    (progn
      (cv:setopt "scale" (if (cv:num (nth 0 out)) (cv:num (nth 0 out)) nil))
      (if (cv:num (nth 1 out)) (cv:setopt "min" (cv:num (nth 1 out))))
      (if (cv:num (nth 2 out)) (cv:setopt "lo" (cv:num (nth 2 out))))
      (if (cv:num (nth 3 out)) (cv:setopt "hi" (cv:num (nth 3 out))))
      (if (cv:num (nth 4 out)) (cv:setopt "title" (cv:num (nth 4 out))))
      (cv:setopt "r_min" (= (nth 5 out) "1"))
      (cv:setopt "r_25" (= (nth 6 out) "1"))
      (cv:setopt "r_35" (= (nth 7 out) "1"))
      (cv:setopt "r_title" (= (nth 8 out) "1"))
      (cv:setopt "r_other" (= (nth 9 out) "1"))
      (cv:setopt "dims" (= (nth 10 out) "1"))
      T)
    nil))

;; hop thoai quet & cai font
(defun cv:dlg-fonts ( / r out)
  (setq out nil)
  (setq r
    (cv:show
      (list
        (strcat "cv_font : dialog { label = " (cv:dcl-q "Font: Quét & cài") ";")
        "  : radio_column { key = \"mode\";"
        (strcat "    : radio_button { key = \"m_auto\"; label = " (cv:dcl-q "Tự động (LAN trước, Internet sau)") "; value = \"1\"; }")
        (strcat "    : radio_button { key = \"m_lan\"; label = " (cv:dcl-q "Chỉ trong LAN") "; }")
        (strcat "    : radio_button { key = \"m_wan\"; label = " (cv:dcl-q "Chỉ ngoài LAN (cần mật khẩu)") "; }")
        (strcat "    : radio_button { key = \"m_dir\"; label = " (cv:dcl-q "Thư mục tự chọn:") "; }")
        "  }"
        "  : edit_box { key = \"e_dir\"; width = 50; edit_width = 40; }"
        (strcat "  : edit_box { key = \"e_pw\"; label = " (cv:dcl-q "Mật khẩu (ngoài LAN):") "; password_char = \"*\"; edit_width = 20; }")
        (strcat "  : toggle { key = \"t_rem\"; label = " (cv:dcl-q "Nhớ mật khẩu trên máy này") "; }")
        "  : row { alignment = right;"
        (strcat "    : button { key = \"accept\"; label = " (cv:dcl-q "Quét & cài") "; is_default = true; width = 14; fixed_width = true; }")
        (strcat "    : button { key = \"cancel\"; label = " (cv:dcl-q "Đóng") "; is_cancel = true; width = 14; fixed_width = true; }")
        "  }"
        "}")
      "cv_font"
      '(progn
         (set_tile "e_pw" (cv:pw-load))
         (set_tile "t_rem" (if (/= (cv:pw-load) "") "1" "0"))
         (action_tile "accept"
           "(setq out (list (get_tile \"mode\") (get_tile \"e_dir\") (get_tile \"e_pw\") (get_tile \"t_rem\"))) (done_dialog 1)"))))
  (if (= r 1) out nil))

;; tu dong sau khi doi font: LAN truoc, Internet sau (dung mat khau da nho), khong hien hop thoai
(defun cv:do-fonts-auto ()
  (cv:fonts-run "auto" "" (cv:pw-ensure)))

(defun cv:do-fonts ( / o mode)
  (if (setq o (cv:dlg-fonts))
    (progn
      (setq mode (cond ((= (car o) "m_lan") "lan") ((= (car o) "m_wan") "wan") ((= (car o) "m_dir") "folder") (t "auto")))
      (if (= (cadddr o) "1") (cv:pw-save (caddr o)) (cv:pw-save ""))
      (cv:fonts-run mode (cadr o) (caddr o)))
    nil))

;; hop thoai cau hinh
(defun cv:dlg-config-cl ( / a line)
  (setq a "")
  (while (/= a "Xong")
    (princ (cv:t "\n--- Cấu hình 268CV ---"))
    (princ (cv:t (strcat "\n  LAN      " (cv:cfg "lan_uni"))))
    (princ (cv:t (strcat "\n  LAN      " (cv:cfg "lan_tcvn"))))
    (princ (cv:t (strcat "\n  Internet " (cv:cfg "wan_url"))))
    (foreach e (cv:split (cv:cfg "extra") ";") (if (/= (cv:trim e) "") (princ (cv:t (strcat "\n  Thêm     " e)))))
    (princ (cv:t (strcat "\n  Hậu tố layer: " (cv:cfg "suffix"))))
    (initget "Duongdan Matkhau Xong")
    (setq a (getkword (cv:t "\nChọn [Duongdan (thêm đường dẫn font)/Matkhau (mật khẩu ngoài LAN)/Xong] <Xong>: ")))
    (if (null a) (setq a "Xong"))
    (cond
      ((= a "Duongdan")
        (setq line (getstring T (cv:t "\nThư mục (vd D:/Fonts hoặc //may/chia-se) hoặc địa chỉ https: ")))
        (if (and line (/= (cv:trim line) ""))
          (progn
            (cv:setcfg "extra" (if (= (cv:cfg "extra") "") (cv:trim line) (strcat (cv:cfg "extra") ";" (cv:trim line))))
            (cv:ini-save-extra))))
      ((= a "Matkhau")
        (setq line (getstring T (cv:t "\nMật khẩu ngoài LAN (lưu trên máy này; để trống = xóa): ")))
        (if line (cv:pw-save (cv:trim line)))))))

(defun cv:dlg-config ( / again r line out)
  (if (cv:oc-p) (progn (cv:dlg-config-cl) (setq again nil)) (setq again T))
  (while again
    (setq again nil)
    (setq r
      (cv:show
        (list
          (strcat "cv_cfg : dialog { label = " (cv:dcl-q "Cấu hình 268CV") ";")
          "  : list_box { key = \"lst\"; width = 90; height = 9; }"
          "  : row { alignment = right;"
          (strcat "    : button { key = \"b_add\"; label = " (cv:dcl-q "Thêm đường dẫn…") "; width = 18; fixed_width = true; }")
          (strcat "    : button { key = \"b_pw\"; label = " (cv:dcl-q "Mật khẩu ngoài LAN…") "; width = 22; fixed_width = true; }")
          (strcat "    : button { key = \"accept\"; label = " (cv:dcl-q "Đóng") "; is_default = true; is_cancel = true; width = 12; fixed_width = true; }")
          "  }"
          "}")
        "cv_cfg"
        '(progn
           (start_list "lst")
           (add_list (strcat "LAN      " (cv:cfg "lan_uni")))
           (add_list (strcat "LAN      " (cv:cfg "lan_tcvn")))
           (add_list (strcat "Internet " (cv:cfg "wan_url")))
           (foreach e (cv:split (cv:cfg "extra") ";") (if (/= (cv:trim e) "") (add_list (strcat "Thêm     " e))))
           (add_list (strcat "Hậu tố layer: " (cv:cfg "suffix")))
           (add_list (strcat "Cỡ chữ in (mm): tối thiểu " (cv:fmt (cv:opt "min")) " | 3,5: " (cv:fmt (cv:opt "lo")) "–" (cv:fmt (cv:opt "hi")) " | tiêu đề từ " (cv:fmt (cv:opt "title"))))
           (end_list)
           (action_tile "b_add" "(done_dialog 2)")
           (action_tile "b_pw" "(done_dialog 3)"))))
    (if (= r 3)
      (progn
        (setq line (cv:dlg-input "Mật khẩu ngoài LAN (lưu trên máy này)" "Nhập mật khẩu để tải font và cập nhật LISP qua Internet (để trống = xóa):"))
        (if line (cv:pw-save (cv:trim line)))
        (setq again T)))
    (if (= r 2)
      (progn
        (setq line (cv:dlg-input "Thêm đường dẫn font" "Thư mục (vd D:/Fonts hoặc //may/chia-se) hoặc địa chỉ https:"))
        (if (and line (/= (cv:trim line) ""))
          (progn
            (cv:setcfg "extra" (if (= (cv:cfg "extra") "") (cv:trim line) (strcat (cv:cfg "extra") ";" (cv:trim line))))
            (cv:ini-save-extra)))
        (setq again T)))))

(defun cv:dlg-input (title prompt / r out)
  (if (cv:oc-p)
    (getstring T (cv:t (strcat "\n" prompt ": ")))
    (cv:dlg-input-dcl title prompt)))
(defun cv:dlg-input-dcl (title prompt / r out)
  (setq r
    (cv:show
      (list
        (strcat "cv_in : dialog { label = " (cv:dcl-q title) ";")
        (strcat "  : text { label = " (cv:dcl-q prompt) "; }")
        (strcat "  : edit_box { key = \"e\"; width = 70; edit_width = 60;" (if (wcmatch prompt "*mật khẩu*,*Mật khẩu*") " password_char = \"*\";" "") " }")
        "  : row { alignment = right;"
        "    : button { key = \"accept\"; label = \"OK\"; is_default = true; width = 10; fixed_width = true; }"
        (strcat "    : button { key = \"cancel\"; label = " (cv:dcl-q "Hủy") "; is_cancel = true; width = 10; fixed_width = true; }")
        "  }"
        "}")
      "cv_in"
      '(action_tile "accept" "(setq out (get_tile \"e\")) (done_dialog 1)")))
  (if (= r 1) out nil))

;;; ---------------------------------------------------------------------------
;;; 13b. TU CAP NHAT: hoi may chu (wan_url) xem co ban moi khong; co thi hoi, tai ve, ghi de chinh file nay
;;; ---------------------------------------------------------------------------
(defun cv:ver-num (s / out n)
  (setq out nil n "")
  (foreach c (vl-string->list s)
    (if (and (>= c 48) (<= c 57))
      (setq n (strcat n (chr c)))
      (if (/= n "") (setq out (cons (atoi n) out) n ""))))
  (if (/= n "") (setq out (cons (atoi n) out)))
  (reverse out))
(defun cv:ver> (a b / x y res)                       ; a moi hon b?
  (setq x (cv:ver-num a) y (cv:ver-num b))
  (while (and (or x y) (null res))
    (cond ((> (if x (car x) 0) (if y (car y) 0)) (setq res 1))
          ((< (if x (car x) 0) (if y (car y) 0)) (setq res -1)))
    (setq x (cdr x) y (cdr y)))
  (eq res 1))

;; duong dan file LISP dang chay: tim theo ten, hoac nho tu lan truoc (registry)
(defun cv:self-scan ( / dirs out d fl fn best bt tm)
  ;; file bi doi ten (vd "268_convert_font (2).lsp"): tim trong cac thu muc hay dung, lay file dung phien ban dang chay
  (setq dirs (list (strcat (getenv "USERPROFILE") "\\Downloads") (strcat (getenv "USERPROFILE") "\\Desktop")
                   (strcat (getenv "USERPROFILE") "\\Documents") "C:\\268CV" (strcat (getenv "APPDATA") "\\268cv")
                   (getvar "DWGPREFIX")))
  (foreach d dirs
    (if (and d (vl-file-directory-p d))
      (foreach fn (vl-directory-files d "268_convert_font*.lsp" 1)
        (setq fl (strcat (if (wcmatch d "*\\") d (strcat d "\\")) fn))
        (if (and (not (wcmatch (strcase fn) "*.BAK*,*_NEW.LSP"))
                 (vl-some '(lambda (l) (vl-string-search (strcat "(setq *cv-ver* \"" *cv-ver* "\")") l)) (cv:file-text fl)))
          (progn
            (setq tm (vl-file-systime fl))
            (setq tm (if tm (apply '+ (mapcar '* tm '(100000000000 10000000000 0 100000000 1000000 10000 100))) 0))
            (if (or (null best) (> tm bt)) (setq best fl bt tm)))))))
  best)

(defun cv:self-pick ( / v)                    ; duong dan do nguoi dung tu chon (uu tien cao nhat)
  (setq v (vl-catch-all-apply 'vl-registry-read (list "HKEY_CURRENT_USER\\Software\\268CV" "selfpick")))
  (if (and v (not (vl-catch-all-error-p v)) (= (type v) 'STR) (findfile v)) v nil))

(defun cv:self-ask ( / f)                    ; hoi nguoi dung chon file LISP dang dung
  (vl-catch-all-apply 'alert (list (cv:t "Không tự tìm thấy vị trí file LISP đang dùng.\n\nBấm OK, rồi chọn file 268_convert_font.lsp đang nạp (nằm trong thư mục bạn đã tải về / chép vào). Bản mới sẽ được ghi đè đúng chỗ đó.\n\nBấm Hủy ở hộp chọn file nếu muốn lưu vào thư mục riêng của máy.")))
  (setq f (vl-catch-all-apply 'getfiled (list (cv:t "Chọn file 268_convert_font.lsp đang dùng") "" "lsp" 0)))
  (if (and f (not (vl-catch-all-error-p f)) (= (type f) 'STR) (findfile f))
    (progn
      (vl-catch-all-apply 'vl-registry-write (list "HKEY_CURRENT_USER\\Software\\268CV" "selfpick" f))
      f)
    nil))

(defun cv:self-find ( / f v)
  (setq f (cv:self-pick))
  (if (null f) (setq f (findfile "268_convert_font.lsp")))
  (if (null f) (setq f (vl-catch-all-apply 'cv:self-scan nil)))
  (if (and f (vl-catch-all-error-p f)) (setq f nil))
  (if (null f)
    (progn
      (setq v (vl-catch-all-apply 'vl-registry-read (list "HKEY_CURRENT_USER\\Software\\268CV" "self")))
      (if (and v (not (vl-catch-all-error-p v)) (= (type v) 'STR) (findfile v)) (setq f v))))
  (if f (vl-catch-all-apply 'vl-registry-write (list "HKEY_CURRENT_USER\\Software\\268CV" "self" f)))
  f)

;; GET co gioi han thoi gian (ms). Tra ve (ma noi-dung doi-tuong) hoac nil
(defun cv:http-t (url pw ms / x)
  (setq *cv-last-url* url *cv-last-pw* pw)
  (setq x (vl-catch-all-apply 'vlax-create-object (list "MSXML2.ServerXMLHTTP.6.0")))
  (if (or (null x) (vl-catch-all-error-p x))
    nil
    (if (vl-catch-all-error-p
          (vl-catch-all-apply
            '(lambda ()
               (vlax-invoke-method x 'setTimeouts ms ms ms ms)
               (vlax-invoke-method x 'open "GET" url :vlax-false)
               (if (and pw (/= pw "")) (vlax-invoke-method x 'setRequestHeader "X-268-Pass" pw))
               (vlax-invoke-method x 'send))))
      nil
      (list (vlax-get-property x 'status) (vlax-get-property x 'responseText) x))))

(defun cv:file-text (path / f l out)
  (if (and path (setq f (open path "r")))
    (progn (while (setq l (read-line f)) (setq out (cons l out))) (close f) (reverse out))))

;; kiem tra file tai ve co dung la ban LISP day du khong
(defun cv:lsp-valid (path / ls)
  (setq ls (cv:file-text path))
  (and ls (> (length ls) 500)
       (vl-some '(lambda (l) (vl-string-search "(setq *cv-ver* \"" l)) ls)
       (vl-some '(lambda (l) (vl-string-search "(defun c:268CV" l)) ls)))

(defun cv:http-denied ( / r)                   ; may chu co doi mat khau voi may nay khong?
  (setq r (cv:http-t (strcat (cv:cfg "wan_url") "/api/status") "" 4000))
  (and r (= (car r) 401)))

(defun cv:pw-ensure ( / pw r)
  ;; May chu tu nhan ra may trong LAN (khong can mat khau). Chi hoi mat khau khi may chu tu choi (401).
  (setq pw (cv:pw-load))
  (setq r (cv:http-t (strcat (cv:cfg "wan_url") "/api/status") pw 4000))
  (cond
    ((and r (= (car r) 401))
      (setq pw (cv:dlg-input "Máy chủ font - cần mật khẩu" "Máy này ngoài mạng nội bộ. Nhập mật khẩu ngoài LAN (lưu trên máy, chỉ hỏi một lần):"))
      (setq pw (if pw (cv:trim pw) ""))
      (cv:pw-save pw)
      pw)
    (t pw)))

(defun cv:say2 (m)                           ; thong bao cap nhat: in dong lenh + hop thong bao de khong bo sot
  (cv:say m)
  (vl-catch-all-apply 'alert (list (cv:t m))))

(defun cv:update-apply (base newv / pw self tmp bak x ok)
  ;; tai ban moi, thay file dang chay, nap lai. Tra ve T neu da cap nhat.
  (setq self (cv:self-find))
  (setq pw (cv:pw-ensure))                     ; trong LAN: khong hoi; ngoai LAN: hoi neu chua co
  (cond
    ((and (= pw "") (cv:http-denied))
      (cv:say2 "Chưa nhập mật khẩu nên chưa cập nhật được. Lần sau gõ 268CV và bấm Cập nhật để nhập lại.")
      nil)
    (t
      (setq tmp (strcat (cv:tmp-dir) "\\268_convert_font_new.lsp"))
      (if (findfile tmp) (vl-file-delete tmp))
      (setq x (cv:http-t (strcat base "/api/lisp") pw 20000))
      (cond
        ((or (null x) (/= (car x) 200))
          (if (and x (= (car x) 401)) (cv:pw-save ""))   ; sai mat khau -> xoa de lan sau hoi lai
          (cv:say2 (if (and x (= (car x) 401)) "Sai mật khẩu - đã xóa mật khẩu đã lưu. Bấm Cập nhật lần nữa để nhập lại." "Không tải được bản mới (kiểm tra mạng)."))
          nil)
        ((not (and (cv:http-save (caddr x) tmp) (cv:lsp-valid tmp)))
          (cv:say2 "File tải về không hợp lệ - giữ nguyên bản cũ.")
          nil)
        (t
          (if (null self) (setq self (cv:self-ask)))   ; khong tim thay -> cho nguoi dung tro duong dan
          (if (null self)                     ; van khong co -> dat vao thu muc rieng cua may
            (progn
              (setq self (strcat (cv:user-dir) "\\268_convert_font.lsp"))
              (cv:say2 (strcat "Không rõ file LISP cũ nằm ở đâu. Bản mới lưu tại: " self ". Hãy nạp file này (APPLOAD, Startup Suite) để lần sau dùng bản mới."))))
          (setq bak (strcat self ".bak"))
          (if (findfile bak) (vl-file-delete bak))
          (if (findfile self) (vl-file-copy self bak))
          (if (findfile self) (vl-file-delete self))
          (cond
            ((vl-file-copy tmp self)
              (setq ok (vl-catch-all-apply 'load (list self)))
              (cond
                ((vl-catch-all-error-p ok)
                  (if (findfile bak)
                    (progn (vl-file-delete self) (vl-file-copy bak self) (vl-catch-all-apply 'load (list self))))
                  (cv:say2 "Bản mới nạp bị lỗi - đã quay lại bản cũ.")
                  nil)
                (t
                  (cv:say2 (strcat "Đã cập nhật lên phiên bản " newv ". Gõ 268CV lần nữa để dùng."))
                  T)))
            (t
              (if (and (findfile bak) (null (findfile self))) (vl-file-copy bak self))
              (cv:say2 "Không ghi đè được file LISP (thư mục không cho ghi?). Hãy chép file vào nơi ghi được, vd C:\\268CV.")
              nil)))))))

(defun cv:autoupdate ( / base r newv done)
  (setq base (cv:cfg "wan_url"))
  (if (and (cv:win-p) (/= (cv:cfg "update") "0") base (/= base ""))
    (progn
      (setq r (cv:http-t (strcat base "/api/lispver") nil 2500))
      (if (and r (= (car r) 200))
        (progn
          (setq newv (cv:trim (cadr r)))
          (if (and (/= newv "") (cv:ver> newv *cv-ver*))
            (if (cv:dlg-list "Có bản cập nhật 268CV"
                  (list (strcat "Phiên bản đang dùng: " *cv-ver*)
                        (strcat "Phiên bản mới:       " newv)
                        ""
                        "Bấm Cập nhật để tự tải về, thay file cũ và nạp lại."
                        "File cũ được giữ lại thành 268_convert_font.lsp.bak."
                        "Bấm Hủy để dùng bản hiện tại (sẽ hỏi lại lần sau).")
                  "Cập nhật")
              (setq done (cv:update-apply base newv))))))))
  done)

;;; ---------------------------------------------------------------------------
;;; 14. LENH CHINH: 268CV
;;; ---------------------------------------------------------------------------
;; nhom hoan tac va regen: dung ActiveX (lenh UNDO/REGEN qua command lam OpenCAD Studio bao "Command cancelled")
(defun cv:acaddoc ( / a)
  (setq a (vl-catch-all-apply 'vlax-get-acad-object nil))
  (if (and a (not (vl-catch-all-error-p a)))
    (vl-catch-all-apply 'vla-get-activedocument (list a))
    nil))
(defun cv:undo-begin ( / d)
  (setq d (cv:acaddoc))
  (if (and d (not (vl-catch-all-error-p d))) (vl-catch-all-apply 'vla-startundomark (list d))))
(defun cv:undo-end ( / d)
  (setq d (cv:acaddoc))
  (if (and d (not (vl-catch-all-error-p d))) (vl-catch-all-apply 'vla-endundomark (list d))))
(defun cv:regen ( / d)
  (setq d (cv:acaddoc))
  (if (and d (not (vl-catch-all-error-p d))) (vl-catch-all-apply 'vla-regen (list d 1))))

(setq *cv-backup* nil)
(setq *cv-updated* nil)
(cv:self-find)
(defun cv:on (opts k) (= (cdr (assoc k opts)) "1"))

(defun cv:est-sec (opts / n ss sec)
  ;; uoc tinh thoi gian tren OpenCAD (layer ~0,4 s; block co thuoc tinh ~0,2 s)
  (setq sec 5.0)
  (if (cv:on opts "t2")
    (progn (setq n 0) (foreach p (cv:layer-plan) (if (= (caddr p) "se doi") (setq n (1+ n)))) (setq sec (+ sec (* 0.4 n)))))
  (if (or (cv:on opts "t3") (cv:on opts "t4"))
    (progn (setq ss (ssget "_X" '((0 . "INSERT") (66 . 1)))) (setq sec (+ sec 10.0 (if ss (* 0.2 (sslength ss)) 0)))))
  (if (cv:on opts "t1") (setq sec (+ sec 20.0)))
  sec)
(defun cv:fmt-sec (x)
  (if (< x 90) (strcat (itoa (fix (+ x 0.5))) " giây") (strcat (itoa (fix (+ (/ x 60.0) 0.5))) " phút")))
(defun cv:step (label fn / t0)
  (setq t0 (getvar "MILLISECS"))
  (cv:say (strcat "⏳ Đang xử lý: " label " ... vui lòng chờ, đừng bấm gì thêm."))
  (apply fn nil)
  (cv:say (strcat "✔ Xong: " label " (" (cv:fmt-sec (/ (- (getvar "MILLISECS") t0) 1000.0)) ")")))

(defun cv:tbl-count (tbl / r n)
  (setq r (tblnext tbl T) n 0)
  (while r (setq n (1+ n) r (tblnext tbl)))
  n)

;; lam sach ban ve (PURGE tat ca, lap vai lan vi xoa xong thi lo ra muc con thua)
(defun cv:do-purge ( / d b a err r k)
  (setq b (list (cv:tbl-count "LAYER") (cv:tbl-count "BLOCK") (cv:tbl-count "STYLE") (cv:tbl-count "LTYPE") (cv:tbl-count "DIMSTYLE")))
  (setq d (cv:acaddoc) err nil k 0)
  (repeat 4
    (setq r (if (and d (not (vl-catch-all-error-p d)))
              (vl-catch-all-apply 'vla-purgeall (list d))
              'noapi))
    (if (and (or (eq r 'noapi) (vl-catch-all-error-p r)) (not (cv:oc-p)) (not err))   ; du phong: lenh -PURGE (AutoCAD/ZWCAD)
      (progn
        (setq r (vl-catch-all-apply 'command (list "_.-PURGE" "_A" "*" "_N")))
        (if (vl-catch-all-error-p r) (setq err T))))
    (setq k (1+ k)))
  (setq a (list (cv:tbl-count "LAYER") (cv:tbl-count "BLOCK") (cv:tbl-count "STYLE") (cv:tbl-count "LTYPE") (cv:tbl-count "DIMSTYLE")))
  (cond
    ((and (cv:oc-p) (equal a b))
      (cv:say "Làm sạch: OpenCAD Studio chưa hỗ trợ PURGE từ LISP (hoặc bản vẽ đã sạch). Hãy gõ lệnh PURGE trong OpenCAD nếu cần."))
    (t
      (cv:say (strcat "Làm sạch: đã xóa layer " (itoa (- (car b) (car a))) " | block " (itoa (- (cadr b) (cadr a)))
                      " | style chữ " (itoa (- (caddr b) (caddr a))) " | kiểu đường " (itoa (- (cadddr b) (cadddr a)))
                      " | dimstyle " (itoa (- (nth 4 b) (nth 4 a))))))))

;; Sua chu hoa/thuong sau khi chuyen ma: chuoi chi co chu cai ASCII VIET HOA (>=2) + chu Viet thuong co dau
;; (vd "DẤU NốI Hệ THốNG") la chu hoa bi doi bang chu thuong -> viet hoa not cac chu Viet con lai
(defun cv:fix-case-str (s / cps nup nlow nvn)
  (if (and s (> (strlen s) 0))
    (progn
      (setq cps (cv:decode s) nup 0 nlow 0 nvn 0)
      (foreach c cps
        (cond ((and (>= c 65) (<= c 90)) (setq nup (1+ nup)))
              ((and (>= c 97) (<= c 122)) (setq nlow (1+ nlow)))
              ((and (>= c 128) (/= (cv:up c) c)) (setq nvn (1+ nvn)))))
      (if (and (= nlow 0) (>= nup 2) (> nvn 0))
        (cv:encode (mapcar 'cv:up cps))
        nil))
    nil))

(defun cv:case-entity (en / ed typ new k)
  (setq ed (entget en) typ (cdr (assoc 0 ed)))
  (cond
    ((member typ '("TEXT" "ATTRIB" "ATTDEF"))
     (if (setq new (cv:fix-case-str (cdr (assoc 1 ed))))
       (progn (entmod (subst (cons 1 new) (assoc 1 ed) ed)) (cv:count "case"))))
    ((= typ "MTEXT")
     (if (setq new (cv:fix-case-str (cv:mtext-get ed)))
       (progn (entmod (cv:mtext-set ed new)) (cv:count "case"))))
    ((and (= typ "INSERT") (eq 1 (cdr (assoc 66 ed))))
     (setq k (entnext en))
     (while (and k (= (cdr (assoc 0 (entget k))) "ATTRIB"))
       (cv:case-entity k)
       (setq k (entnext k))))))

(defun cv:fix-case-all (blocks / ss i)
  (setq ss (ssget "_X" '((0 . "TEXT,MTEXT,ATTDEF,INSERT"))))
  (if ss (repeat (setq i (sslength ss)) (setq i (1- i)) (vl-catch-all-apply 'cv:case-entity (list (ssname ss i)))))
  (if blocks (foreach nm (cv:block-list) (cv:each-in-block nm 'cv:case-entity)))
  (cv:say (strcat "Chữ hoa/thường: đã sửa " (itoa (cv:cnt "case")) " chuỗi (chữ in hoa bị chuyển thành chữ thường có dấu)")))

(defun cv:run-steps (opts blocks)
  (if (cv:oc-p)
    (cv:say (strcat "⏳ Ước tính cần khoảng " (cv:fmt-sec (cv:est-sec opts)) ". OpenCAD Studio sẽ đứng hình trong lúc chạy - bình thường, chờ dòng Xong.")))
  (if (cv:on opts "t1") (cv:step "đổi font" '(lambda () (if (cv:do-font blocks) (cv:do-fonts-auto)))))
  (if (cv:on opts "t1") (cv:step "sửa chữ hoa/thường sau chuyển mã" (list 'lambda nil (list 'cv:fix-case-all (if blocks T nil)))))
  (if (cv:on opts "t3") (cv:step "chỉnh cỡ chữ cả bản vẽ" '(lambda () (cv:do-size-all blocks))))
  (if (cv:on opts "t4") (cv:step "chỉnh cỡ chữ vùng chọn" '(lambda () (cv:do-size-sel blocks))))
  (if (cv:on opts "t6") (cv:dlg-config))
  (if (cv:on opts "t2") (cv:step "chuẩn hóa layer" '(lambda () (cv:do-layer))))
  (if (cv:on opts "t5") (cv:step "làm sạch bản vẽ (PU)" '(lambda () (cv:do-purge)))))

;; thuc hien cac chuc nang da chon (sau hop thoai; tren OpenCAD chay o lenh rieng - xem c:268GO)
;; bao may chu cac font truoc con thieu trong ban ve -> may chu tu tim tren Internet, them vao kho de lan sau co san
(defun cv:missing-fonts ( / r nm file en face out)
  (setq r (tblnext "STYLE" T) out nil)
  (while r
    (setq nm (cdr (assoc 2 r)) file (cdr (assoc 3 r)))
    (if (and nm (/= nm "") (= 0 (logand 16 (if (assoc 70 r) (cdr (assoc 70 r)) 0))) (not (vl-string-search "|" nm)))
      (progn
        (setq en (tblobjname "STYLE" nm))
        (setq face (if en (cv:style-face en) nil))
        (if (and (cv:font-missing-p face file)
                 (not (cv:font-kind (if (and face (/= face "")) face file)))          ; TCVN3/VNI da co co che rieng
                 (not (wcmatch (strcase (if file file "")) "*.SHX"))
                 ;; chi bao font TrueType: co duoi .ttf/.otf/.ttc hoac ten font (xdata); ten tran khong duoi (txt, simplex...) la font net SHX
                 (or (and face (/= face "")) (wcmatch (strcase (if file file "")) "*.TTF,*.OTF,*.TTC")))
          (progn
            (setq file (if (and face (/= face "")) face file))
            (if (and file (/= file "") (not (member file out))) (setq out (cons file out)))))))
    (setq r (tblnext "STYLE")))
  (reverse out))

(defun cv:report-missing ( / l r pw)
  (if (and (cv:win-p) (/= (cv:cfg "report") "0"))
    (progn
      (setq l (vl-catch-all-apply 'cv:missing-fonts nil))
      (if (and l (not (vl-catch-all-error-p l)))
        (progn
          (setq pw (cv:pw-load))
          (setq r (cv:http-t (strcat (cv:cfg "wan_url") "/api/missing?f=" (cv:urlenc (apply 'strcat (mapcar '(lambda (x) (strcat x ";")) l)))) pw 4000))
          (if (and r (= (car r) 200))
            (cv:say (strcat "Font còn thiếu trong bản vẽ (" (itoa (length l)) "): " (apply 'strcat (mapcar '(lambda (x) (strcat x "; ")) l))
                            "- đã báo máy chủ tự tìm trên Internet và thêm vào kho để lần sau dùng."))))))))

(defun cv:execute (opts / blocks path oldecho)
  (setq oldecho (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)
  (setq blocks (cv:on opts "o_block"))
  (setq *cv-xref-ok* (cv:on opts "o_xref"))
  (setq *cv-backup* (cv:on opts "o_bak"))
  (if *cv-backup*
    (progn
      (setq path (cv:dwg-path))
      (cond
        ((null path) (cv:say "Bản vẽ chưa lưu thành file - không sao lưu được. Hãy lưu bản vẽ trước."))
        (t
          (if (/= 0 (getvar "DBMOD"))
            (cv:say "Lưu ý: bản vẽ có thay đổi chưa lưu - sao lưu theo bản đã lưu trên đĩa."))
          (cv:backup path)))))
  (cv:undo-begin)
  (cv:run-steps opts blocks)
  (cv:undo-end)
  (setvar "CMDECHO" oldecho)
  (cv:report-missing)
  (cv:say "Xong. Ctrl+Z hoàn tác được phần sửa trong bản vẽ hiện tại (không gồm file xref đã ghi)."))

(defun c:268CV ( / *error* opts)
  (defun *error* (msg)
    (if (and msg (not (member (strcase msg) '("FUNCTION CANCELLED" "QUIT / EXIT ABORT" "CONSOLE BREAK"))))
      (progn
        (princ (strcat "\n268CV loi: " msg))
        (princ "\n--- chi tiet loi (gui lai dong nay cho nguoi lam) ---")
        (vl-catch-all-apply 'vl-bt nil)))
    (cv:undo-end)
    (princ))
  (cv:ini-load)
  (setq *cv-log* nil *cv-cnt* nil *cv-xref-ans* nil)
  (cond
    ;; OpenCAD: lan truoc da chon xong -> lan nay (Enter lap lai lenh) thuc hien luon
    ((and (cv:oc-p) *cv-pending*) (c:268GO))
    (t
      (princ (strcat "\n268_convert_font v" *cv-ver*))
      (setq *cv-updated* (cv:autoupdate))
      (setq *cv-pending* nil)
      (if (and (null *cv-updated*) (setq opts (cv:dlg-main)))
        (progn
          (cv:say (strcat "Đã chọn chức năng: "
                          (apply 'strcat (mapcar '(lambda (k) (if (cv:on opts k) (strcat (substr k 2 1) " ") "")) '("t1" "t2" "t3" "t4" "t5" "t6")))
                          (if (vl-some '(lambda (k) (cv:on opts k)) '("t1" "t2" "t3" "t4" "t5" "t6")) "" "(chưa chọn mục nào - hãy tích 1-6 rồi bấm Xử lý)")))
          (if (and (cdr (assoc "e_pw" opts)) (/= (cv:trim (cdr (assoc "e_pw" opts))) ""))
            (progn (cv:pw-save (cv:trim (cdr (assoc "e_pw" opts)))) (cv:say "Đã lưu mật khẩu ngoài LAN trên máy này.")))
          (if (and (cdr (assoc "e_path" opts)) (/= (cv:trim (cdr (assoc "e_path" opts))) ""))
            (progn
              (cv:setcfg "extra" (if (= (cv:cfg "extra") "") (cv:trim (cdr (assoc "e_path" opts))) (strcat (cv:cfg "extra") ";" (cv:trim (cdr (assoc "e_path" opts))))))
              (cv:ini-save-extra)
              (cv:say "Đã thêm đường dẫn font.")))
          (cv:setopt "scale" (if (and (cdr (assoc "e_scale" opts)) (cv:num (cdr (assoc "e_scale" opts)))) (cv:num (cdr (assoc "e_scale" opts))) nil))
          (if (cv:oc-p)
            (progn
              ;; OpenCAD Studio: ngay sau hop thoai moi lenh chay cham ~100 lan va bi cat o 10 giay,
              ;; nen chi ghi nho lua chon; phan xu ly chay o lenh rieng (Enter hoac 268GO)
              (setq *cv-pending* opts)
              (cv:say "Đã ghi nhận. Bấm Enter (lặp lại lệnh) hoặc gõ 268GO để bắt đầu xử lý."))
            (cv:execute opts)))
        (if *cv-updated* (princ) (cv:say "Đã đóng.")))))
  (princ))

(defun c:268_convert_font () (c:268CV))

;; OpenCAD Studio: thuc hien cac chuc nang da chon trong hop thoai 268CV
(defun c:268GO ( / *error* opts)
  (defun *error* (msg)
    (if (and msg (not (member (strcase msg) '("FUNCTION CANCELLED" "QUIT / EXIT ABORT" "CONSOLE BREAK"))))
      (princ (strcat "\n268GO loi: " msg)))
    (cv:undo-end)
    (princ))
  (cond
    ((null *cv-pending*) (cv:say "Chưa có lựa chọn nào đang chờ. Gõ 268CV để chọn chức năng."))
    (t
      (setq opts *cv-pending* *cv-pending* nil *cv-cnt* nil)
      (cv:execute opts)))
  (princ))

(princ (cv:t (strcat "\n268_convert_font v" *cv-ver* " đã nạp. Gõ 268CV để bắt đầu.")))
(princ)
