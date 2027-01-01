#lang racket
(provide unl_p5)
(require "unl_defs.rkt")
;printed pages 133-175; the scan lacks page 131, so printed page n is pg/p(n-1).png

;an entry of the list of word classes, with a hanging indentation
(define (Wc name . html*)
  (keyword-apply P '(#:attr*) '(((style "margin-left: 2em; text-indent: -2em")))
                 (B (C name)) " " -- " " html*))

;flow charts: a single line is taken on failure, a double one on success
;a point is (x . y)
(define (pts->d p*)
  (string-append
   "M " (string-join (map (lambda (p) (format "~a ~a" (show (car p)) (show (cdr p)))) p*) " L ")))
(define (show x) (n2s (/ (round (* 100.0 x)) 100)))
(define (conjugate z) (make-rectangular (real-part z) (- (imag-part z))))
;the polyline shifted sideways by k, with mitred joints
(define (shift-line p* k)
  (define z* (map (lambda (p) (make-rectangular (car p) (cdr p))) p*))
  (define (dir a b) (/ (- b a) (magnitude (- b a))))
  (define d* (map dir (drop-right z* 1) (cdr z*)))
  (define (normal d) (* d 0+i))
  (for/list ((z z*) (d1 (cons (car d*) d*)) (d2 (append d* (list (last d*)))))
    (define n (+ (normal d1) (normal d2)))
    (define m (/ n (magnitude n)))
    (define c (real-part (* m (conjugate (normal d1)))))
    (define w (+ z (* m (/ k c))))
    (cons (real-part w) (imag-part w))))
;an open arrow head at the last point
(define (head p*)
  (define a (car (take-right p* 2)))
  (define b (last p*))
  (define t (atan (- (cdr b) (cdr a)) (- (car b) (car a))))
  (define (end u) (cons (- (car b) (* 9 (cos (+ t u)))) (- (cdr b) (* 9 (sin (+ t u))))))
  (:path (pts->d (list (end 0.5) b (end -0.5)))))
(define (pair* l) (if (null? l) '() (cons (cons (car l) (cadr l)) (pair* (cddr l)))))
;(:no x y x y ...) a single arrow, (:yes x y x y ...) a double one
(define (:no . l)
  (define p* (pair* l))
  `(g () ,(:path (pts->d p*)) ,(head p*)))
(define (:yes #:head? [head? #t] . l)
  (define p* (pair* l))
  `(g () ,(:path (pts->d (shift-line p* 1.5))) ,(:path (pts->d (shift-line p* -1.5)))
      . ,(if head? (list (head p*)) '())))
(define (:cond x y . str*)
  `(g () . ,(for/list ((str str*) (i (in-naturals)))
              (:label x (+ y (* 16 i)) str #:size 13))))

(define fig:tense
  (diagram
   620 510
   (:cond 75 10 "进入") (:no 75 20 75 33)
   (:cond 75 44 "下一词是PAST?") (:no 130 44 170 44)
   (:cond 225 44 "下一词是PRES?") (:no 280 44 340 44)
   (:cond 395 44 "下一词是WILL?") (:no 450 44 490 44)
   (:cond 550 44 "下一词是MODAL?")
   (:yes 75 54 75 88) (:yes 225 54 225 88) (:yes 395 54 395 88) (:yes 550 54 550 88)
   (:code 75 100 "T = (PAST)" #:anchor "middle")
   (:code 225 100 "T = (PRES)" #:anchor "middle")
   (:code 395 100 "T = (FUTURE)" #:anchor "middle")
   (:code 550 100 "T = (MODAL)" #:anchor "middle")
   (:yes 75 110 75 145) (:yes 225 110 132 150)
   (:yes 395 110 395 147) (:yes 550 110 440 152)
   (:cond 75 156 "下一词是DO" "且第二词是INF?")
   (:cond 395 158 "移去1个词")
   (:yes 395 168 395 197)
   ;the loop and the way out
   (:yes 468 360 600 360 600 200 155 200 155 226)
   (:yes 52 182 20 210 20 490 538 490)
   (:no 110 182 110 226)
   (:cond 125 238 "下一词是HAVE" "且第二词是EN?")
   (:yes 180 238 225 238) (:code 232 238 "T = PAST . T")
   (:yes 325 238 375 238) (:cond 415 238 "移去1个词")
   (:yes 415 228 415 204)
   (:no 125 264 125 292) (:cond 125 304 "下一词是BE?")
   (:no 125 314 125 486)
   (:yes 170 304 217 304) (:cond 275 304 "第二词是GOING" "且第三词是TO" "且第四词是INF?")
   (:yes 332 304 375 304) (:code 382 304 "T = FUTURE . T")
   (:yes 432 314 432 348) (:cond 432 360 "移去3个词")
   (:no 275 346 275 388)
   (:cond 275 400 "下一词是ING?") (:yes 325 400 375 400) (:code 382 400 "T = PRES . T")
   (:cond 275 440 "下一词是EN?") (:yes 325 440 375 440) (:code 382 440 "FQ PASV")
   (:yes 472 406 556 478) (:yes 440 444 538 482)
   (:label 558 490 "退出" #:size 13)))

;a listing of a syntactic structure: the lines are '(indentation "features" "words") or "",
;the words are centred at the column c, or end there when #:right? is true
(define (Structure #:right? [right? #f] c . line*)
  (define (line l)
    (cond ((string? l) l)
          (else
           (define left (string-append (make-string (car l) #\space) (cadr l)))
           (define words (if (null? (cddr l)) "" (caddr l)))
           (define k (string-length words))
           (define start (if right? (- c k) (- c (quotient k 2))))
           (if (= k 0)
               left
               (string-append left
                              (make-string (max (if (string=? left "") 0 2) (- start (string-length left))) #\space)
                              words)))))
  (Framed (Cb (string-join (map line line*) "\n"))))

(define fig:endings
  (let ()
    (define (r k) (+ 40 (* 31 k)))
    (define (T x k str) (:code x (r k) str))
    (define (right x k str) (+ x (tw str) 3))
    ;vertical arrows between the rows k1 and k2
    (define (gap k1 k2) (if (< k1 k2) 9 -9))
    (define (:noV x k1 k2) (:no x (+ (r k1) (gap k1 k2)) x (- (r k2) (gap k1 k2))))
    (define (:yesV x k1 k2) (:yes x (+ (r k1) (gap k1 k2)) x (- (r k2) (gap k1 k2))))
    ;from the text str at (x, k) horizontally to x1
    (define (:noH x k str x1) (:no (right x k str) (r k) x1 (r k)))
    (define (:yesH x k str x1) (:yes (right x k str) (r k) x1 (r k)))
    (define bus 619)
    (define (:noB x k str) (:seg (right x k str) (r k) (- bus 1.5) (r k)))
    (define (:yesB x k str) (:yes #:head? #f (right x k str) (r k) (- bus 1.5) (r k)))
    (define (:tip x0 y0 x1 y1) (head (list (cons x0 y0) (cons x1 y1))))
    (apply
     diagram 640 (+ (r 21) 14)
     (append
      (list
       (:code 12 10 "START") (:seg 11 19 49 19)
       ;the endings
       (T 6 0 "end=N'T?") (:yesH 6 0 "end=N'T?" 124) (:noV 30 0 1)
       (T 6 1 "end='S?") (:yesH 6 1 "end='S?" 124) (:noV 30 1 2)
       (T 6 2 "end='?") (:yesH 6 2 "end='?" 124) (:noV 30 2 3)
       (T 6 3 "end=S?") (:yesH 6 3 "end=S?" 124) (:noV 30 3 11)
       (T 6 11 "end=LY?") (:yesH 6 11 "end=LY?" 124) (:noV 30 11 12)
       ;N'T and 'S
       (T 127 0 "cutoff N'T")
       (:yes #:head? #f 203 (+ (r 0) 3) 250 (- (r 1) 2)) (:tip 203 (+ (r 0) 3) 232 (- (r 0) -19.5))
       (T 127 1 "cutoff 'S") (:yesH 127 1 "cutoff 'S" 604) (T 608 1 "TRY")
       ;' and S
       (T 127 2 "cutoff '") (:yesV 148 2 3)
       (T 127 3 "cutoff S") (:yesV 148 3 4)
       (T 127 4 "1st=E?") (:yesV 148 4 5)
       (:seg 175 (- (r 4) 3) 300 (+ (r 1) 1.5))
       (:tip 175 (- (r 4) 3) 237.5 (/ (+ (r 4) (r 1) -1.5) 2))
       (T 127 5 "2nd=I?") (:yesH 127 5 "2nd=I?" 244) (:noV 148 5 6)
       (T 248 5 "cutoff IE") (:yesH 248 5 "cutoff IE" 394) (T 398 5 "add Y")
       (:yes #:head? #f 438 (+ (r 5) 3) 490 (- (r 6) 2)) (:tip 438 (+ (r 5) 3) 468 (+ (r 5) 18))
       (T 127 6 "2nd=H?") (:yesH 127 6 "2nd=H?" 244) (:noV 148 6 7)
       (T 248 6 "3rd=T?") (:yesB 248 6 "3rd=T?") (:tip 500 (r 6) 560 (r 6))
       (:no 280 (+ (r 6) 9) 328 (- (r 7) 6))
       (T 127 7 "2nd=X?") (:yesH 127 7 "2nd=X?" 326) (:noV 148 7 8)
       (T 330 7 "cutoff E")
       (:yes #:head? #f 392 (- (r 7) 3) 470 (+ (r 6) 2)) (:tip 392 (- (r 7) 3) 436 (- (r 7) 17.7))
       (T 127 8 "2nd=S or Z?") (:yesH 127 8 "2nd=S or Z?" 296) (:noV 148 8 9)
       (T 300 8 "3rd=S or Z?") (:yesV 352 8 7) (:noB 300 8 "3rd=S or Z?")
       (T 127 9 "2nd=V?") (:noV 148 9 10) (T 137 10 "TRY")
       (:yes 173 (+ (r 9) 4) 208 (- (r 10) 7)) (T 210 10 "TRY")
       (:no 235 (- (r 10) 6) 264 (+ (r 9) 9))
       (T 248 9 "cutoff VE") (:yesH 248 9 "cutoff VE" 394) (T 398 9 "add FE") (:yesB 398 9 "add FE")
       ;LY
       (T 127 11 "cutoff LY") (:yesH 127 11 "cutoff LY" 286)
       (T 290 11 "1st=I?") (:noV 311 11 10) (:yesH 290 11 "1st=I?" 406)
       (T 300 10 "TRY") (:noH 300 10 "TRY" 416) (T 420 10 "add LE") (:yesB 420 10 "add LE")
       (T 410 11 "cutoff I") (:yesH 410 11 "cutoff I" 548) (T 552 11 "add Y") (:yesB 552 11 "add Y"))
      ;ING, ED, EN, ER, EST
      (append*
       (for/list ((e '("ING" "ED" "EN" "ER" "EST")) (k '(12 14 16 18 20)))
         (define cut (string-append "cutoff " e))
         (append
          (list (T 6 k (string-append "end=" e "?"))
                (:yes 46 (+ (r k) 9) 58 (- (r (+ k 1)) 8))
                (T 34 (+ k 1) cut))
          (if (equal? e "EST") '() (list (:noV 16 k (+ k 2))))
          (if (member e '("ING" "EST"))
              '()
              (list (:yes #:head? #f (right 34 (+ k 1) cut) (r (+ k 1)) 158.5 (r (+ k 1))))))))
      (list
       (:yesH 34 13 "cutoff ING" 196)
       (:yes #:head? #f (right 34 21 "cutoff EST") (r 21) 160 (r 21) 160 (+ (r 13) 1.5))
       (:tip 160 (r 15) 160 (r 14))
       (T 200 13 "is 1st VOWEL?") (:yesH 200 13 "is 1st VOWEL?" 388) (:noV 218 13 14)
       (T 392 13 "1st=I?") (:yes 416 (- (r 13) 9) 434 (+ (r 11) 9)) (:noH 392 13 "1st=I?" 511)
       (T 515 13 "1st=Y?") (:yesB 515 13 "1st=Y?") (:noV 536 13 14)
       (T 515 14 "1st=E?") (:yes 511 (r 14) 439 (r 14)) (:no 540 (+ (r 14) 9) 553 (- (r 15) 8))
       (T 392 14 "2nd=E?") (:yes 388 (r 14) 334 (r 14)) (:noV 404 14 15) (T 308 14 "TRY")
       (T 392 15 "TRY") (:noH 392 15 "TRY" 536) (T 540 15 "add E") (:yesB 540 15 "add E")
       (T 200 14 "1st=H?") (:yes 246 (+ (r 14) 4) 297 (- (r 15) 5)) (:noV 218 14 16)
       (T 300 15 "2nd=T?") (:noV 319 15 14) (:yesH 300 15 "2nd=T?" 388)
       (T 200 16 "1st=2nd?") (:yesH 200 16 "1st=2nd?" 341) (:noV 218 16 18)
       (T 345 16 "is 1st LIQUID?") (:yesV 411 16 17) (T 400 17 "TRY") (:noV 411 17 18) (:noV 436 16 18)
       (T 380 18 "cutoff 1st") (:yes 454 (- (r 18) 7) 470 (+ (r 17) 7)) (T 472 17 "TRY")
       (T 200 18 "is 2nd VOWEL?") (:yesV 218 18 20) (:no 262 (+ (r 18) 9) 282 (- (r 19) 9))
       (T 262 19 "is 1st LIQUID?") (:yesH 262 19 "is 1st LIQUID?" 441) (:no 345 (+ (r 19) 9) 428 (- (r 20) 6))
       (T 445 19 "end=RL?") (:yesV 486 19 17) (:no 500 (- (r 19) 9) 550 (+ (r 15) 9))
       (T 200 20 "is 3rd VOWEL?") (:yesH 200 20 "is 3rd VOWEL?" 428) (:noV 218 20 21)
       (T 432 20 "is 1st NOEND?") (:noB 432 20 "is 1st NOEND?") (:yes 516 (- (r 20) 9) 563 (+ (r 15) 9))
       (T 210 21 "add E")
       (:yes (right 210 21 "add E") (r 21) bus (r 21) bus (+ (r 1) 10))
       (:tip 380 (r 21) 440 (r 21)) (:tip bus (r 13) bus (r 12)))))))

;the gap between the bar and the line of a nameless entry condition
(define (fill-gap p) (:seg (- (car p) 7) (cdr p) (+ (car p) 1) (cdr p)))
(define fig:net6
  (Net '("VG" (and (or "FINITE" "IMPER" "EN" ("TO" (or "TODEL" "---")) "ING")
                   (or "BE" ("" (or "PASV" "ACTV")))
                   (or "NEG" "---")))
       #:extra (lambda (at) (list (fill-gap (at ""))))))
(define fig:net7
  (Net '("DET" (and (or ("INDEF" (or "QDET" "---"))
                        ("DEF" (or "DEM" "---"))
                        ("QNTFR" (and (or "OFD-INCOM" "---") (or "NEG" "---") (or "NONUM" "---"))))
                    (or "NPL" "NS" "MASS")))))
(define fig:net8
  (let-values (((ey r e* svg*)
                (net-draw
                 '("VB" (and (or ("AUX" (and (or "NEG" "---")
                                             (or "QAUX" "---")
                                             (or "BE" "DO" "HAVE" "WILL" "MODAL")
                                             (or "VFS" "")))
                                 ("" (and (or "") (or "VPRT" "---") (or ""))))
                             (or "PRES" "PAST" "ING" "EN" "INF")))
                 6 4)))
    (define at* (map cdr (filter (lambda (e) (equal? (car e) "")) e*)))
    (define-values (p1 entry p2 p3) (apply values at*))
    (define (x0 p) (- (car p) 6))
    (define x1 (+ (max (car p1) (car p2)) 24))
    (define y1 (/ (+ (cdr p1) (cdr p2)) 2))
    (define (tick? svg p)
      (equal? svg (:seg (x0 p) (- (cdr p) 8) (x0 p) (+ (cdr p) 8))))
    (apply diagram 480 (+ 12 (* rh 23))
           (append
            (filter (lambda (svg) (not (or (tick? svg p2) (tick? svg p3)))) svg*)
            (list (fill-gap entry)
                  (:seg (x0 p1) (cdr p1) x1 (cdr p1)) (:seg (x0 p2) (cdr p2) x1 (cdr p2))
                  (:seg x1 (cdr p1) x1 (cdr p2)) (:seg x1 y1 (+ x1 22) y1)
                  (:label (+ (x0 p3) 4) (cdr p3) "及物性系统 (见正文)" #:anchor "start"))
            (net-at (+ x1 22) (- y1 rh) '(or "VPL" "V3PS"))))))
(define fig:net9
  (Net '("COMPOUND" (and (or "AND" "OR" "NOR" "BUTNOT")
                         (or "BOTH" "---")
                         (or "LIST" "LISTA" "---")))))

;the verb groups of Figure 32
(define (Tenses . row*)
  (map (lambda (row)
         (Tr (Td #:attr* '((style "text-align: right")) (Code (car row)))
             (Td "-")
             (Td (Code (cadr row)))))
       row*))
(define (TH str) (Tr (Td #:attr* '((colspan "3") (style "text-align: center")) (B str))))
(define (FRow class features)
  (Tr (Td #:attr* '((style "padding-right: 2em; vertical-align: top")) (Code class))
      (Td (Code features))))

(define unl_p5
  (list
   (SSec "2.3.8" "动词词组")
   (P "英语的动词词组被设计成传达一种复杂的时态组合, 使得一个事件能够关联起若干个时间参照. 例如, 我们可能有:")
   (Exs ("s135" "By next week you " (U "will have been living") " here for a month. (到下周, 你就在这里住了一个月了.)"))
   (P "这被称为具有时态" (Q "present in past in future")
      " (将来中的过去中的现在). 它的基本参照是将来" -- (Q "next week")
      ", 但是它又从那个时间回指过去, 并且还表明事件仍在进行. 这种递归的时态结构已由Halliday分析过 "
      (Cite "Halliday 1966b") ", 而我们的语法采用了其方案的一个变体.")
   (P "本质上, 选择是在四种时态之间进行的, 即" (C "PAST") " (过去), " (C "PRESENT") " (现在), "
      (C "FUTURE") " (将来) 和" (C "MODAL") " (情态). 一旦在它们之间做出了选择, 就可以递归地做出第二个, "
      "第三个, 第四个, 乃至第五个选择. 时态的组合在句法中由助动词" (Q "be") ", " (Q "have") "和"
      (Q "going to") "的序列体现, 连同动词的" (C "ING") ", " (C "EN") "和不定式 (" (C "INF")
      ") 形式. 对于递归的限制是:")
   (Ol (Li (C "PRESENT") "只能出现在序列的外端 (第一个和/或最后一个选择).")
       (Li "除了在最后两个位置上, 同一时态不能连续选择两次.")
       (Li "将来除了在最后的位置上之外, 只能出现一次.")
       (Li "情态只能处于最后的位置."))
   (P "重要的是区分一个词在" (C "VG") "中的位置和它的时态在递归的时态特征中的位置" -- "方向是相反的. 在"
      (ExRef "s135") "中, " (Q "will") "是第一个词, " (Q "living") "是最后一个词, 而时态是"
      (C "PRESENT") " in " (C "PAST") " in " (C "FUTURE") ". 一些动词词组的样例及其时态是: (取自"
      (Cite "Halliday 1966b") ")")
   (Fg "32"
       (Framed
        (apply
         CTable
         (append
          (list (TH "主动"))
          (Tenses '("took" "past")
                  '("takes" "present")
                  '("will take" "future")
                  '("can take" "modal")
                  '("has taken" "past in present")
                  '("was taking" "present in past")
                  '("was going to have taken" "past in future in past")
                  '("was going to have been taking" "present in past in future in past"))
          (list (TH "被动"))
          (Tenses '("is taken" "present")
                  '("could have been taken" "past in modal")
                  '("has been going to have been taken" "past in future in past in present")))))
       "动词词组的时态")
   (P "一个限定" (C "VG") " (参与这一时态系统的" (C "VG") -- "其他类型见下文) 的结构是动词和助动词的一个序列, 其中最后一个是"
      (Q "主动词") " (标记为" (C "MVB") "并由分析器记住), 而第一个要么是一个" (C "MODAL") ", 要么是单词"
      (Q "will") ", 要么是一个" (Q "限定") "动词 (即带有时态以及与主语的数一致的动词). 序列之中可以夹杂有副词, 或者单词"
      (Q "not") " (或其缩减形式" (Q "n't") "). 描述动词序列和时态之间的关系的最佳方式是给出一个分析" (C "VG")
      "的流程图. 这是以过程的形式表示句法的有用性的一个很好的例子, 因为它以清晰而简洁的方式描述了一个相对复杂的系统.")
   (P "在流程图 (" (FigRef "33") ") 中, 变量" (C "T") "代表时态, 而符号" (Q (C "."))
      "表示将一个成员添加到一个列表的前端. " (Q (C "=")) "表示FORTRAN意义上的替换, 而函数" (Q (C "REMOVE"))
      "从输入字符串中移去词. 所使用的特征是" (SecRef "2.3.9") "中为动词所描述的那些. 命令" (C "(FQ PASV)")
      "表示整个" (C "VG") "要被标记以特征" (C "PASV") " (被动语态). 流程图并不表示整个分析, 而只表示与确定时态有关的那个部分.")
   (Fg "33" fig:tense "VG时态结构的句法")
   (P "这个时态系统只对" (C "FINITE") "动词词组起作用. 一般的" (C "VG") "的网络是:")
   (Fg "34" fig:net6 "网络6")
   (P "有几种类型的" (C "VG") "并不进入正常的时态系统, 而是具有特化的形式. " (C "IMPER") " " (C "VG") "用于祈使句:")
   (Exs ("s136" (U "Fire") " when ready.")
        ("s137" (U "Don't drop") " the baby."))
   (P "它由一个处于不定式 (" (C "INF") ") 形式的动词构成, 前面可能有助动词" (Q "do") "或其否定形式" (Q "don't")
      ". " (C "EN") " " (C "VG") "用于" (C "EN RSQ CLAUSE") ", 例如:")
   (Exs ("s138" "a man " (U "forsaken") " by his friends"))
   (P "并且由一个过去分词动词构成. " (C "ING") " " (C "VG") "由一个" (C "ING") "动词, 或者动词" (Q "being")
      "后跟一个" (C "EN") "动词构成. 它用于各种类型的" (C "ING") "小句:")
   (Exs ("s139" (U "Being married") " is great.")
        ("s140" "the girl " (U "sitting") " near the wall"))
   (P "类似地, " (C "TO") " " (C "VG") "用于" (C "TO") "小句. 在连接结构的情形下, 第二个小句的" (Q "to") "可以省略, 就像在")
   (Exs ("s141" "We wanted to stop the war and " (U "end") " repression."))
   (P "中那样. 这样的" (C "VG") "被标记为" (C "TODEL") ".")
   (P "我们将主动词为" (Q "be") "的那些动词词组与其他的分开, 因为它们并不经历" (C "PASV") "和" (C "ACTV")
      "之间的进一步选择. 这两者对应于小句的相同特征, 而在结构中则见于如下事实: 一个" (C "PASV") " " (C "VG")
      "包含助动词" (Q "be") "的一个形式, 后跟处于" (C "EN") "形式的主动词, 就像在")
   (Exs ("s142" "The paper " (U "was finished") " by the deadline.")
        ("s143" "He wanted " (U "to be kissed") " by the bride."))
   (P "中那样.")
   (P "最后, 任何" (C "VG") "都可以是否定的 (" (C "NEG") "), 要么通过使用助动词的否定形式, 例如" (Q "don't") ", "
      (Q "hasn't") "或" (Q "won't") ", 要么通过包含单词" (Q "not") ".")

   (SSec "2.3.9" "词")
   (P "我们的语法使用了若干个独立的词类, 每一个词类都可以由赋予各个词的特征划分为子类. 词的群体之间的一种区别应该由不同的类来表示, "
      "还是由同一类中的不同特征来表示, 对此有必要做出任意的决定. 实际上我们可以有一种更加像树的词类结构, 其中类和特征的想法结合在一起. "
      "由于这还没有做, 我们将按字母顺序给出不同的类的一个列表, 并对于其中每一个给出相关特征的描述. "
      "许多词可以用于多个类, 并且有些类在很大程度上重叠 (例如" (C "NOUN") "和" (C "CLASF")
      "). 在我们的词典中, 我们只是列出一个词对于它所能属于的所有类的全部句法特征. 当分析器将一个词分析为某个类的成员时, 它会拣选出那些适用的特征. "
      (FigRef "35") "是词类及其特征的一个列表.")
   (Fg "35"
       (CTable
        (HRow "类" "特征")
        (FRow "ADV" "ADV ADVADV LOBJ PLACE PREPADV TIMW TIM2 VBAD")
        (FRow "BINDER" "BINDER")
        (FRow "CLASF" "CLASF")
        (FRow "DET" "DEF DEM DET INCOM INDEF NEG NONUM NPL NS OFD PART QDET QNTFR")
        (FRow "ADJ" "ADJ COMPAR SUP")
        (FRow "NOUN" "MASS NOUN NPL NS POSS TIME TIM1")
        (FRow "NUM" "NPL NS NUM")
        (FRow "NUMD" "NUMD NUMDALONE NUMDAN NUMDAT")
        (FRow "ORD" "ORD TIMORD")
        (FRow "PREP" "PLACE PREP NEED2")
        (FRow "PREP2" "PREP2")
        (FRow "PRON" "DEFPOSS NEG NFS NPL NS OBJ POSS PRON REL SUBJ")
        (FRow "PRONREL" "NPL NS PRONREL")
        (FRow "PROPN" "NPL NS POSS PROPN")
        (FRow "PRT" "PRT")
        (FRow "QADJ" "PLACE QADJ")
        (FRow "TPRON" "NEG NPL NS TPRON")
        (FRow "VB" "AUX BE DO EN HAVE IMPERF INF ING INGOB INGOB2 INT ITRNS ITRNSL MODAL MVB NEG PAST PRES QUAX REPOB REPOB2 SUBTOB SUBTOB2 TOOB TOOB2 TO2 TRANS TRANSL TRANSL2 TRANS2 VB VFS VPL VPRT V3PS WILL"))
       "词类和适用的特征 {译注: " (C "VB") "一行的" (C "QUAX") "应为" (C "QAUX") ", 参见" (FigRef "37") ".}")
   (Wc "ADJ" "形容词是" (C "NG") "的成分之一, 也是" (C "ADJG") "的主要部分. 这个类包括" (Q "big") ", " (Q "ready") "和"
       (Q "strange") "这样的词. 仅有的特征是最高级 (" (C "SUP") ", 如" (Q "biggest") ") 和比较级 ("
       (C "COMPAR") ", 如" (Q "bigger") ").")
   (Wc "ADV" "我们使用" (Q "副词") "这个名字来指称用于修饰其他词或小句的一整群词. 它有点像是由那些在别处都不真正合适的词构成的一个"
       (Q "大杂烩") ". 基本的分类取决于被修饰的是什么, 其各项为" (C "(ADVADV VBAD PREPADV CLAUSEADV)") ". " (C "ADVADV")
       "是像" (Q "very") "这样的修饰其他副词和形容词的词. " (C "VBAD") "修饰动词, 并且包括以" (Q "-ly") "结尾的那一类词, 例如"
       (Q "quickly") "和" (Q "easily") ". " (C "PREPADV") "修饰介词, 例如" (Q "directly above the stove")
       " (在炉子的正上方) 中的" (Q "directly") ". " (C "CLAUSEADV") "是小句的一个成分, 可以是" (C "TIMW") "或者" (C "PLACE")
       ". 像" (Q "usually") ", " (Q "never") ", " (Q "then") "或" (Q "often") "这样的" (C "TIMW") "作为指明时间的"
       (C "CLAUSE") "成分出现. " (C "PLACE") " " (C "ADV") " " (Q "there") "可以是一个附加语, 如")
   (Indent
    (Exs ("s144" (U "There") " I saw a miracle."))
    (P "也可以是一个" (C "LOBJ") ", 如")
    (Exs ("s145" "Put it " (U "there."))))
   (Wc "BINDER" "从属连词用于将一个次要小句" (Q "绑定") "到一个主要小句, 如")
   (Indent
    (Exs ("s146" (U "Before") " you got there, we left.")
         ("s147" "I'll go " (U "if") " you do."))
    (P "我们不给从属连词赋予任何其他的特征."))
   (Wc "CLASF" "在" (SecRef "2.3.5") "中我们讨论了" (C "CLASF") "作为" (C "NG") "的成分的使用. " (C "CLASF") "常常是另一个"
       (C "NOUN") ", 但是它出现在类似于形容词的位置上, 如" (Q (U "boy") " scout") ".")
   (Wc "DET" "限定词 (" (C "DET") ") 用作" (C "NG") "的成分, 如" (SecRef "2.3.5")
       "所述. 它们可以具有若干种不同的特征, 如以下网络所描述的:")
   (Fg "36" fig:net7 "网络7")
   (Indent
    (P (C "DET") "可以是不定的 (" (C "INDEF") "), 如" (Q "a") "或" (Q "an") ", 或者疑问限定词 (" (C "QDET") ") " (Q "which")
       ", " (Q "what") "和" (Q "how many") ". 它可以是有定的 (" (C "DEF") "), 如" (Q "the") ", 或者指示限定词 ("
       (C "DEM") ") " (Q "this") ", " (Q "that") ", " (Q "those") "和" (Q "these") ". 或者它可以是一个量词 ("
       (C "QNTFR") "), 如" (Q "any") ", " (Q "every") ", " (Q "some") ", 等等. 量词可以具有特征" (C "OFD")
       ", 表明它们可以用在像")
    (Exs ("s148" (U "some") " of my best friends"))
    (P "这样的" (C "OF") " " (C "NG") "中. 我们原本有一个名为" (C "INCOM") "的单独特征, 表明它们是否可以用在像")
    (Exs ("s149" "Buy " (U "some.")))
    (P "这样的不完整的" (C "NG") "中, 但是后来的分析表明这两个特征是相同的. 并非所有的量词都是" (C "OFD") -- "我们不能说"
       (Q "every of the cats") "或" (Q "Buy every.") ". 量词也可以是否定的 (" (C "NEG") "), 如" (Q "none") "或" (Q "no")
       ", 或者可以是" (C "NONUM") ", 表明它们不能与数一起使用, 例如" (Q "many") "或" (Q "none") " (我们可以说"
       (Q "any three cats") "或" (Q "no three cats") ", 但不能说" (Q "none three") "或" (Q "many three") "). "
       (C "NG") "程序在决定寻找什么" (C "NG") "成分时会考虑这些特征. 它还必须找到" (C "DET") "和" (C "NOUN")
       "之间的数的一致. " (C "DET") "可以具有特征" (Q "单数") " (" (C "NS") "), " (Q "复数") " (" (C "NPL") ") 或" (C "MASS")
       " (如" (Q "some") "或" (Q "no") ", 它们可以和像" (Q "water") "这样的" (C "MASS") "名词搭配). 一个" (C "DET")
       "可以具有其中不止一个特征" -- (Q "the") "三个都有, 而" (Q "all") "是" (C "MASS") "和" (C "NPL") ", " (Q "a") "则只是" (C "NS") "."))
   (Wc "NOUN" (C "NG") "的主要成分是它的" (C "NOUN") ". 它具有数的特征, 与它所必须匹配的限定词的特征相同. 单词" (Q "parsnip") "是"
       (C "NS") ", " (Q "parsnips") "是" (C "NPL") ", 而" (Q "wheat") "是" (C "MASS") ". 有些名词可以具有其中不止一个特征, 例如"
       (Q "fish") "三个都是, 因为它可以用在" (Q "a fish") ", " (Q "three fish") "或" (Q "Fish is my favorite food.")
       "之中. 另外, " (C "NOUN") "可以是所有格 (" (C "POSS") "), 如" (Q "parsnip's") ".")
   (Indent
    (P "为了辨别一个" (C "NG") "是否在" (C "CLAUSE") "中充当时间元素, 我们需要知道它的" (C "NOUN")
       "是否可以指称时间. 因此我们有两个特征" -- (C "TIME") "词, 例如" (Q "day") "和" (Q "month") ", 如")
    (Exs ("s150" "The next " (U "day") " it started to snow."))
    (P "以及" (C "TIM1") "词, 例如" (Q "yesterday") "和" (Q "tomorrow") ". 这说明了句法和语义之间的相互作用. 像" (Q "the next visit")
       " (下一次访问) 这样的短语可以用来表明一个时间, 因为" (Q "visit") "是一个事件. 实际的区别应该是" (Q "事件") "和" (Q "非事件")
       "之间的语义差别.")
    (P "可以容易地修改语法, 使其在决定一个" (C "NOUN") "能否作为" (C "TIME") " " (C "NG")
       "的中心词时考察它的语义特征而不是句法特征."))
   (Wc "NUM" "数词 (" (C "NUM") ") 这一类很大 (不可数无穷), 但是从句法上说并不很有趣. 就我们的目的而言, 我们只注明特征" (C "NS")
       " (对于" (Q "one") ") 和" (C "NPL") " (对于所有其余的). 事实上, 我们的系统不接受数字形式的数, 并且只被教会了数到十.")
   (Wc "NUMD" "在复杂的数的说明中, 例如" (Q "at least three") "或" (Q "more than a million") ", 有一个" (C "NUMD")
       ". 它们可以具有的特征是" (C "(NUMDAN NUMDAS NUMDAT NUMDALONE)") ". " (Q "more") "和" (Q "fewer") "这样的" (C "NUMDAN")
       "词与" (Q "than") "一起使用, 而" (Q "few") "这样的" (C "NUMDAS") "词适合于框架" (Q "as...as") ", 并且" (C "NUMDAT")
       "前面有" (Q "at") ", 如" (Q "at least") "和" (Q "at most") ". " (C "NUMDALONE") "表明" (C "NUMD")
       "可以单独与数一起出现, 包括" (Q "exactly") "和" (Q "approximately") ".")
   (Wc "ORD" "序数词 (" (C "ORD") ") 这一类包括序数" (Q "first") ", " (Q "second") "等等, 以及其他几个能够适合限定词和数之间的位置的词, 例如"
       (Q "next") ", " (Q "last") "和" (Q "only") ". 注意, 最高级 (" (C "SUP") ") 形容词 (" (C "ADJ") ") 也能填充" (C "NG") "中的这个槽.")
   (Wc "PREP" "每个" (C "PREPG") "都以一个介词 (" (C "PREP") ") 开头, 该介词要么单独出现, 要么作为" (Q "on top of")
       "这样的组合的一部分出现. 在组合的情形下, 跟在最初的" (C "PREP") "之后的词具有特征" (C "PREP2") ". 不能脱离" (C "PREP2")
       "而出现的" (C "PREP") " (例如出现在" (Q "next to") "之中的" (Q "next") ") 标记为" (C "NEED2") ".")
   (Wc "PRON" "代词 (" (C "PRON") ") 可以沿着若干个维度分类, 我们可以设想一个大多数位置都被填充了的大的多维表格. 它们具有数的特征"
       (C "(NS NPL NFS)") " (注意, 我们并没有使用更通常的第一, 第二和第三人称以及单数和复数的划分, 而是使用了一种简化的划分, 其中具有相同句法行为的类被归并在一起). "
       "它们可以是所有格 (" (C "POSS") "), 如" (Q "your") "或" (Q "my") ", 或者" (C "POSSDEF") ", 如" (Q "yours") "或" (Q "mine")
       " {译注: " (FigRef "35") "和" (SecRef "2.3.5") "中这个特征写作" (C "DEFPOSS") "}. 有些人称代词区分主语 (" (C "SUBJ") ") 形式, 如"
       (Q "I") ", 和宾语 (" (C "OBJ") ") 形式, 如" (Q "me") ". 还有一些特殊的类, 例如指示 (" (C "DEM") ") 代词 (" (Q "this") "和"
       (Q "that") ") 以及" (C "PRONREL") -- "用于关系小句的代词, 例如" (Q "who") ", " (Q "which") "和" (Q "that")
       ". 其中那些能够用作疑问成分的, 例如" (Q "which") "和" (Q "who") ", 标记为" (C "QUEST") ".")
   (Wc "PROPN" "专有名词包括像" (Q "Carol") "这样的单个词, 或者像" (Q "The American Legion")
       " (美国退伍军人协会) 这样的短语, 后者可以被分析, 但是被解释为表示一个特定的对象 (物理的或抽象的). " (C "PROPN") "可以是"
       (C "NPL") "或者" (C "NS") ", 并且除非另有定义, 否则假定为" (C "NS") ".")
   (Wc "PRT" "在" (SecRef "2.3.4") "中, 我们讨论了使用" (Q "小品词") "和动词的组合的小句, 例如" (Q "pick up") "或" (Q "knock out")
       ". 其中的第二个词是一个" (C "PRT") ".")
   (Wc "QADJ" "有一类" (C "QUESTION CLAUSE") "使用像" (Q "where") ", " (Q "when") "或" (Q "how") "这样的" (C "QADJ")
       "作为其疑问成分. 它们也可以用于各种关系小句, 如" (SecRef "2.3.3") "所解释的.")
   (Wc "TPRON" "有一小类由量词和后缀" (Q "-thing") "构成的词, 它们进入一种特殊类型的" (C "NG") "构造, 如" (Q "anything green")
       ". 这并不是量词后跟名词的缩写, 因为" (C "NG") " " (Q "any block green") "会具有同样的结构, 但却不合语法.")
   (Wc "VB" "在我们的语法中, 动词具有所有词中最为复杂的特征网络. 这些特征描述了它的时态, 及物性, 数和用法, 并且标记出像" (Q "be")
       "这样的特殊动词. 该网络见" (FigRef "37") ".")
   (Indent
    (P "动词分为助动词 (" (C "AUX") ") 和其他动词 (无标记). 助动词是在复杂的" (C "VG") "结构中与其他动词结合的" (Q "帮助动词")
       ". 它们可以具有特殊的否定 (" (C "NEG") ") 形式, 例如" (Q "can't") ", 或者可以独立地出现在" (C "QUESTION")
       "的开头, 在这种情况下它们具有功能" (C "QAUX") ", 如")
    (Exs ("s151" (U "Will") " I ever finish?"))
    (P "助动词包括" (Q "be") ", " (Q "do") ", " (Q "have") ", " (Q "will") ", 以及像" (Q "could") ", " (Q "can") "和" (Q "must")
       "这样的" (C "MODAL") ". 对于它们使用单独的特征, 因为它们对于确定" (C "VG") "的结构而言至关重要. " (C "AUX")
       "可以从人称和数的系统中选择, 区分" (Q "第三人称单数") " (" (C "V3PS") "), 如" (Q "is") ", " (Q "复数") ", 如" (Q "have")
       ", 或者" (Q "第一人称单数") " (" (C "VFS") "), 后者仅用于" (Q "am") "."))
   (Fg "37" fig:net8 "网络8")
   (Indent
    (P "非助动词的动词可以是" (C "VPRT") ", 即与" (C "PRT") "相结合, 并且它们具有一整簇及物性特征. 在" (SecRef "2.3.4")
       "中我们描述了" (C "CLAUSE") "的不同的及物性特征, 而这些特征是由动词控制的. 因此我们有特征"
       (C "(TRANS ITRNS TRANS2 TRANSL ITRNSL INT)") ". 另外, 动词还能控制什么类型的" (C "RSNG CLAUSE")
       "可以充当它的各种宾语. 特征名将" (C "CLAUSE") "的类型" (C "(ING TO REPORT SUBTO SUBING)") "与" (C "-OB") "或" (C "-OB2")
       "组合起来, 得到特征的一个乘积集合, 例如" (C "SUBTOB") "和" (C "INGOB2") ".")
    (P "例如, 动词" (Q "want") "具有特征" (C "TOOB") "和" (C "SUBTOB") ", 但没有" (C "INGOB") ", " (C "REPOB") "等等, 因为"
       (Q "I want to go.") "和" (Q "I want you to go.") "是合语法的, 而" (Q "I want going.") ", " (Q "I want that you go.")
       "等等则不是.")
    (P "最后, 所有这些种类的动词都可以处于各种形式, 例如" (C "ING") " (" (Q "breaking") "), " (C "EN") " (" (Q "broken")
       "), 不定式" (C "INF") " (" (Q "break") "), " (C "PAST") " (" (Q "broke") ") 和现在时" (C "PRES") " (" (Q "breaks")
       "). 网络并没有说明所有的关系, 因为有些类型 (如" (C "MODAL") ") 并不做出所有这些选择."))

   (SSec "2.3.10" "连接")
   (P "英语最为复杂的部分之一是连接的系统. 本节呈现一个简化了的版本, 它是使用PROGRAMMAR的特殊中断功能实现的 (细节见"
      (SecRef "2.4.2") "). 这使得分析特别简单.")
   (P "基本的概念是, 句子中的" (Em "任何单位") "都可以由一个同一类型的" (C "COMPOUND") "单位来替换. 在句子")
   (Exs ("s152" "I baked " (U "a chocolate cake, three pies, and some hashish brownies.")))
   (P "中, 宾语是一个具有三个组成部分的" (C "COMPOUND") " " (C "NG") ". 可以有复合的" (C "ADJ") ", 如")
   (Exs ("s153" "a " (U "red or yellow") " flag"))
   (P "或者一个短语可以是有歧义的, 如")
   (Exs ("s154" (U "black cats and horses")))
   (P "这可以解释为具有一个" (C "COMPOUND") " " (C "NG") ", 由" (C "NG") " " (Q "black cats") "和" (Q "horses")
      "构成, 或者解释为单个的" (C "NG") ", 它带有一个" (C "COMPOUND") " " (C "NOUN") ", 即" (Q "cats and horses") ".")
   (P (C "COMPOUND") "单位的特征由其组成部分和连接的类型确定. 连接特征来自于以下网络:")
   (Fg "38" fig:net9 "网络9")
   (P "第一个选择是实际使用的连词. 特征" (C "BOTH") "表明在" (C "COMPOUND") "结构的开头有一个词, 如")
   (Exs ("s155" (U "both") " you and your family"))
   (P "具体的词取决于连词" -- (Q "both") "与" (Q "and") "搭配, " (Q "either") "与" (Q "or") "搭配, 而" (Q "neither") "与" (Q "nor")
      "搭配. 特征" (C "BOTH") "和" (C "NOR") "结合于")
   (Exs ("s156" "neither you nor I"))
   (P "连接结构可以由两个元素和一个连词构成 (如前三个例子), 或者是一个用逗号连接并且在最后一个元素之前有连词的" (C "LIST")
      " (如" (ExRef "s152") "), 或者它可以是一个用连词连接的列表 (" (C "LISTA") "), 如")
   (Exs ("s157" "cabbages " (U "and") " kings " (U "and") " sealing wax " (U "and") " things"))
   (P "除第一个之外的每个成分都被标记以特征" (C "COMPONENT") ". " (C "COMPOUND")
      "单位也从它的成分那里取得特征. 它可以具有与其句法功能有关的特征, 例如数和时态. 例如, 一个带有特征" (C "AND") "的"
      (C "COMPOUND") " " (C "NG") "必定是复数 (" (C "NPL") "), 而带有特征" (C "OR") "的则会具有其最初成分的数的特征.")
   (P "最后, 可以有" (Q "分叉") "的结构, 例如:")
   (Exs ("s158" "We dropped the watermelon and ran."))
   (P "注意到这不能以同样的方式来看待, 因为" (Q "dropped the watermelon")
      "不是任何单位的单个成分. 这个句子被看作是两个小句的连接, 它们共享主语" (Q "we") ". 第二个小句被标记以特征" (C "SUBJFORK")
      "来表明这一点. 类似地, 主语和动词可以被共享, 如")
   (Exs ("s159" "He gave Greg the apple and Gloria the pear."))
   (P "小句" (Q "Gloria the pear") "被标记为" (C "VBFORK") "和" (C "SUBJFORK")
      ". 与分叉有关的成分只是那些对于小句结构而言必要的成分. 在")
   (Exs ("s160" "They easily saw the trouble and cheerfully fixed it."))
   (P "中, 分析器并不确定" (Q "easily") "是否适用于两个成分, 而是将这个决定留给语义. 这与我们的句法面向表层结构的取向相一致, 也与"
      (Q "深层结构") "的许多内容更属于语义分析器的领域这一信念相一致.")

   (SSec "2.3.11" "跟随分析器的运行")
   (P "让我们通过两个例子来跟随分析器, 看看语法在实际中是如何使用的. 我们不会真的去观察所有的细节, "
      "也不会处理语义程序与语法相互混合的方式. 作为替代, 我们将跟随一个有所简化的版本, 以便对语法工作的方式, "
      "以及它与上文所描述的不同特征相互作用的方式获得一种感觉. 我们选择了一个非常简单的句子, 以及另一个足够困难的句子, "
      "后者能够演练语法的一些更为复杂的特性. 第一个句子是我们的样例对话 (" (SecRef "1.3") ") 的第一个句子:")
   (Indent (P "Pick up a big red block. (拿起一块大的红色积木.)"))
   (P "系统从试图分析一个句子开始, 而如上文所解释的, 这意味着寻找一个" (C "MAJOR CLAUSE") ". 它通过调用"
      (C "(PARSE CLAUSE MAJOR)") "来激活语法. 由于" (C "CLAUSE") "是我们的单位之一, 有一个为它定义的程序. "
      (C "CLAUSE") "程序以初始特征列表" (C "(CLAUSE MAJOR)") "被调用.")
   (P (C "CLAUSE") "程序查看第一个词, 以便决定" (C "CLAUSE") "以什么单位开头. 如果它看到一个副词, 它就假定句子以单个词构成的修饰语开头. "
      "如果它看到一个介词 (" (C "PREP") "), 它就寻找一个起始的" (C "PREPG") ". 如果它看到一个" (C "BINDER") ", 它就调用"
      (C "CLAUSE") "程序来寻找一个" (C "BOUND CLAUSE") ". 在英语中 (可能在所有的语言中都是这样), 一个构造的第一个词往往给出了一个非常好的线索, "
      "表明这个构造将会是什么. 我们得到了关于要寻找什么结构的" (Q "预先通知") ", 而这使得分析容易了许多. 我们的语法试图尽可能多地利用这些自然的"
      (Q "信号") ". 在目前的情形下, 起始的词是一个动词, 而这表明我们可能有一个" (C "IMPERATIVE CLAUSE") ". 程序调用"
      (C "(PARSE VG IMPER)") ", 以初始的" (C "VG") "特征列表" (C "(VG IMPER)") "启动" (C "VG") "程序, 寻找一个类型正确的" (C "VG")
      ". " (C "VG") "程序检查这个初始特征列表, 看到它正在寻找一个祈使的 (" (C "IMPER") ") " (C "VG") ". 这必须要么以动词" (Q "do")
      "的某个形式开头, 要么以主动词本身开头. 由于下一个词不是" (Q "do") ", 它调用" (C "(PARSE VB INF (MVB))")
      ". 这是对于" (C "PARSE") "的一种不同的调用, 因为" (C "VB") "并不是我们所定义的单位. 它是一个词类, 而这一调用是说, 检查输入中的下一个词 (在这一情形下仍然是第一个词), "
      "看它是否的确是一个动词 (" (C "VB") ") 的不定式 (" (C "INF") ") 形式. 如果是的话, 就要将它附着到分析树上, 并给予其附加的特征" (C "MVB")
      " (主动词). 当前的结构可以图示为:")
   (Fg "39"
       (Structure 41
        '(0 "(CLAUSE MAJOR)" "(pick...)")
        '(5 "(VG IMPER)*" "(pick...)")
        '(10 "(VB MVB INF TRANS VPRT)" "pick"))
       "句法结构1")
   (P "我们使用若干约定来图示句法结构. 我们不使用树的格式 (它很快就会长出页面之外), 而是使用一种更像传统提纲的格式, "
      "任何短语的子短语都紧接着标示在它的下方并且缩进. 我们使用符号" (Q (C "*")) "来表明当前处于活动状态的程序, "
      "并在提纲的右边显示句子的每一部分的实际的词, 大于" (C "WORD") "的单位则放在括号之中. 在一个单位右边的英文词中的一串点号表明, 该单位的程序尚未完成.")
   (P (FigRef "39") "表明我们有一个" (C "CLAUSE") ", 它带有一个成分, 是一个" (C "VG") ", 并且" (C "VG") "程序是活动的. 到目前为止, "
      (C "VG") "只由一个" (C "VB") "构成. 注意到" (C "VB") "的列表上出现了一些新的性质. 我们没有提到过" (C "TRANS") "或者" (C "VPRT")
      ". 它们来自于单词" (Q "pick") "的定义, 是在我们对于一个词调用函数" (C "PARSE") "时得来的 (细节见" (SecRef "2.4.4") ").")
   (P "通常" (C "VG") "程序会检查各种时态和数, 但是在" (C "IMPER") " " (C "VB")
      "的特殊情形下, 它在找到动词之后立即返回. 我们将在下一个例子中看到其他的情形.")
   (P "当" (C "VG") "程序成功时, " (C "CLAUSE") "再次接管. 由于它已经为一个祈使 (" (C "IMPER") ") " (C "CLAUSE") "找到了正确种类的"
      (C "VG") ", 它将特征" (C "IMPER") "放到" (C "CLAUSE") "的特征列表上. 然后它检查" (C "MVB") "是否具有特征" (C "VPRT")
      ", 这一特征表明它是一种带有小品词的特殊动词. 它发现" (Q "pick") "就是这样的一个动词, 接着检查下一个词是否是一个" (C "PRT")
      ", 而它的确是. 然后它在词典中检查组合" (Q "pick up") "是否有定义, 而当它发现这为真时, 它调用" (C "(PARSE PRT)") "将" (Q "up")
      "添加到分析树上. 注意, 我们本可以让" (C "VG") "程序来做寻找" (C "PRT") "的工作, 但是那样它就会在遇到像" (Q "Pick the red block up.")
      "这样的句子时陷入困难, 其中的" (C "PRT") "被移位了. 通过让" (C "CLAUSE") "程序来做这种寻找, 问题得到了简化.")
   (P "一旦分析了" (C "PRT") ", " (C "CLAUSE") "程序就在其自己的特征列表上标记特征" (C "PRT") ". 然后它查看" (Q "pick up")
      "的词典条目, 看看那里有什么及物性特征. 它是及物的 (" (C "TRANS") "), 这表明我们应该寻找一个宾语" -- (C "OBJ1")
      ". 词典条目并没有表明这是一个可以带有特殊类型的" (C "RSNG") "小句作为宾语的动词, 因此宾语必须要么是一个" (C "NG") ", 要么是一个"
      (C "WHRS") "小句 (它可以出现在" (C "NG") "所能出现的任何地方). 如果宾语是一个" (C "WHRS") "小句, 那么它就会以一个关系代词开头, 例如"
      (Q "Pick up " (U "what") " I told you to.") ". 由于下一个词是" (Q "a") ", 情况并非如此, 因此" (C "CLAUSE") "程序通过调用"
      (C "(PARSE NG OBJ OBJ1)") "来寻找宾语, 要求" (C "NG") "程序找到一个能够充当" (C "OBJ1") "的" (C "NG") ". 结构现在是:")
   (Fg "40"
       (Structure 44
        '(0 "(CLAUSE MAJOR IMPER PRT)" "(pick up...)")
        '(5 "(VG IMPER )" "(pick)")
        '(10 "(VB MVB INF TRANS PRT)" "pick")
        '(5 "(PRT)" "up")
        '(5 "(NG OBJ OBJ1)*" "(...)"))
       "句法结构2 {译注: 图中" (C "VB") "的特征" (C "PRT") "应为" (C "VPRT") ", 参见" (FigRef "39") "和" (FigRef "41") ".}")
   (P (C "NG") "程序被启动, 并注意到即将到来的词是一个" (C "DET") ", 即" (Q "a") ". 它调用" (C "(PARSE DET)")
      "将其添加到分析树上, 然后使用函数" (C "TRNSF") "将相关的特征从" (C "DET") "转移到整个" (C "NG") "上. 它感兴趣的是限定的类型 ("
      (C "DEF") "还是" (C "INDEF") "还是" (C "QNTFR") "), 以及数 (" (C "NS") "还是" (C "NPL") "). 它还给" (C "NG") "添加特征" (C "DET")
      "来表明它有一个限定词. " (C "NG") "的特征列表现在是:")
   (Cb "(NG OBJ OBJ1 DET INDEF NS)")
   (P "因为" (Q "a") "是一个单数不定限定词. 然后" (C "NG") "程序注意到特征" (C "INDEF") ", 并决定不去寻找数或者序数 (我们不能说"
      (Q "a next three blocks") "), 也不寻找" (C "OF") "构造 (" (Q "a of them") "是不可能的). 它立即继续, 通过调用" (C "(PARSE ADJ)")
      "来寻找一个形容词 (" (C "ADJ") "). 当这对于下一个词" (Q "big") "成功时, 一个简单的程序循环返回到" (C "(PARSE ADJ)")
      "语句, 它对于" (Q "red") "再次成功. 在下一趟中它失败了, 并使程序继续去寻找一个分类词, 因为" (Q "block") "不是" (C "ADJ") ". 但是在我们的词典中"
      (Q "block") "也不是" (C "CLASF") ", 所以" (C "NG") "程序继续通过调用" (C "(PARSE NOUN)") "来寻找一个" (C "NOUN")
      ". 这以" (C "NOUN") " " (Q "block") "成功, 它是单数的, 而程序检查它是否与已经从限定词得到的数的特征相一致 (以消除像" (Q "these boy")
      "这样不合法的组合). 在这一情形下, 两者都是单数 (" (C "NS") "), 所以程序满意了. 通常它会继续去寻找后置修饰语, 但是在这一情形下句子中已经什么也不剩了. "
      "记得我们有一种特别容易的方式在PROGRAMMAR程序中表明, 如果句子用尽了, 在任何一点上应该采取什么动作. 我们只要在任何分支语句中放置第三个方向就可以做到. "
      "在这一情形下, 由于我们已经找到了一个" (C "NG") "所需的全部基本成分, " (Q "第三分支") "告诉我们" (C "NG")
      "程序应该返回成功. 如果我们是在限定词之后用尽了句子, 那么它就会让我们去检查一个不完整的 (" (C "INCOM") ") " (C "NG")
      ", 而如果我们是在一个" (C "ADJ") "之后用尽了句子, 那么它就会进入一个回溯程序, 检查它是否将一个" (C "NOUN") "错误地解释为" (C "ADJ") "了.")
   (P "在这一情形下, " (C "NG") "程序返回, 而" (C "CLAUSE") "程序类似地注意到句子已经结束. 由于一个" (C "TRANS")
      "动词只需要一个宾语, 并且那个宾语已经找到了, " (C "CLAUSE") "程序标记特征" (C "TRANS")
      "并返回, 结束分析. 在实际使用时, 在这里会调用一个语义程序来理解和执行命令" --
      "事实上, 语义程序会在整个过程之中的各个点上被调用. 最终的结果看起来像是:")
   (Fg "41"
       (Structure 47
        '(0 "(CLAUSE MAJOR IMPER PRT TRANS)" "(pick up a big red block)")
        ""
        '(5 "(VG IMPER)" "(pick)")
        '(10 "(VB MVB INF TRANS VPRT)" "pick")
        ""
        '(5 "(PRT)" "up")
        ""
        '(5 "(NG OBJ OBJ1 DET INDEF NS)" "(a big red block)")
        '(10 "(DET INDEF NS)" "a")
        '(10 "(ADJ)" "big")
        '(10 "(ADJ)" "red")
        '(10 "(NOUN NS)" "block."))
       "句法结构3")
   (P "现在让我们取一个更为复杂的句子, 例如:")
   (Indent (P "How many blocks are supported by the cube which I wanted you to pick up? (我刚才想让你拿起来的那个立方体支撑着多少块积木?)"))
   (P "我们不会深入那么多的细节, 但是会强调这个例子所展现的新特性. 首先, 分析器通过标点符号识别出这个句子是一个疑问句. 它以问号结尾. 这种"
      (Q "作弊") "并非真正必要, 而且将来会修改语法以寻找疑问句的其他信号 (例如, 以像" (Q "how many") "或" (Q "which") "这样的限定词开头).")
   (P "无论如何, 特征" (C "QUESTION") "被注明, 并且程序必须决定它是什么类型的疑问句. 它检查" (C "CLAUSE") "是否以一个" (C "QADJ")
      "开头, 例如" (Q "why") ", " (Q "where") "等等, 或者以一个可能开始一个" (C "PREPG QUEST") "的介词 (" (C "PREP") ") 开头 (例如"
      (Q "In what year...") ").")
   (P "在我们的例子中所有这些都失败了, 因此它决定" (C "CLAUSE") "必定以一个" (C "NG") "作为其疑问成分 (称为" (C "NGQ")
      "), 标记这个特征, 并调用" (C "(PARSE NG QUEST)") ". " (C "NG") "程序首先注意到其初始特征列表上的" (C "QUEST")
      ", 并寻找一个疑问限定词 (" (C "DET QDET") "). 由于这样的词只有三个 (" (Q "which") ", " (Q "what") "和" (Q "how many")
      "), 程序显式地检查它们, 将" (Q "how") "分析为一个" (C "QDET") ", 然后调用" (C "(PARSE NIL MANY)") "将单词" (Q "many")
      "添加到分析树上, 而不去操心它的特征. (调用" (C "(PARSE NIL X)") "检查下一个词是否实际上就是单词" (Q "x") ".)")
   (P "由于找到了一个限定词, 它的性质被添加到" (C "NG") "的特征列表上 (在这一情形下是" (C "(NUMDET INDEF NPL)") "), 并且" (C "NG")
      "程序继续其正常的事务, 寻找形容词, 分类词和名词. 它只找到了" (C "NOUN") " " (Q "blocks") ", 具有特征" (C "(NOUN NPL)") ". 单词"
      (Q "block") "出现在词典中时带有特征" (C "NS") ", 但是识别出复数词尾的输入程序对于形式" (Q "blocks") "将" (C "NS") "改成了"
      (C "NPL") ". " (C "NOUN") "和" (C "NG") "的其余部分之间的一致性被检查, 并且由于" (Q "how many") "添加了特征" (C "NPL")
      ", 一切顺利. 这一次, 句子中还有剩余的部分, 因此" (C "NG") "程序继续进行, 寻找一个后置修饰语. 它检查下一个词是否是一个介词 (" (C "PREP")
      ") (如" (Q "blocks " (U "on") " the table") "), 一个关系词 (" (Q "blocks " (U "which") "...") "), 一个过去分词 ("
      (Q "blocks " (U "supported") " by...") "), 一个" (C "ING") "动词 (" (Q "blocks " (U "sitting") " on...")
      "), 一个比较级形容词 (" (Q "blocks " (U "bigger") " than...") "), 或者单词" (Q "as") " (" (Q "blocks " (U "as") " big as...")
      "). 如果其中任何一个为真, 它就尝试分析相应的修饰短语. 如果不是, 它就尝试找到一个" (C "RSQ CLAUSE") " (" (Q "blocks " (U "the block supports"))
      "). 在这一情形下, 所有这些都失败了, 因为下一个词是" (Q "are") ", 因此" (C "NG")
      "程序决定它不会找到任何后置修饰语, 并返回它已经得到的东西. 这给予我们:")
   (Fg "42"
       (Structure 48
        '(0 "(CLAUSE MAJOR QUESTION NGQ)*" "(how many blocks...)")
        '(5 "(NQ QUEST DET NUMDET NPL INDEF)" "(how many blocks)")
        '(10 "(DET QDET NPL INDEF)" "how")
        '(10 "()" "many")
        '(10 "(NOUN NPL)" "blocks"))
       "句法结构4 {译注: 图中的" (C "NQ") "应为" (C "NG") ".}")
   (P "接下来" (C "CLAUSE") "程序想要一个" (C "VG") ", 因此它调用" (C "(PARSE VG NAUX)") ". 特征" (C "NAUX") "表明我们想要的是一个并非仅由助动词 ("
      (C "AUX") ") 构成的" (C "VG") ", 助动词例如" (Q "be") "或" (Q "have") ". 如果我们看到了这样的一个" (C "VG")
      ", 它就会表明一个像" (Q "How many blocks " (U "are") " the boxes supporting?") "这样的结构, 其中疑问" (C "NG") "是" (C "CLAUSE")
      "的宾语. 我们想要首先检查疑问" (C "NG") "是" (C "CLAUSE") "的主语的情形.")
   (P (C "VG") "程序被设计为处理像" (Q "had been going to be...") "这样的助动词的组合, 并且注意到第一个动词是" (Q "be")
      "的一个形式. 它调用" (C "(PARSE VB AUX BE)") ", 假定" (Q "are")
      "是一个助动词, 而不是句子的主动词 (如果结果证明这是错误的, 那么还有回溯). 它将初始的时态和人称特征从这个动词转移到整个" (C "VG")
      " (英语的" (C "VG") "总是将打头的动词用于这些特征, 如" (Q "He " (U "has") " been...") ", 其中与" (Q "he") "相一致的是" (Q "has")
      "). 在这一情形下" (Q "are") "是复数 (" (C "VPL") ") 和现在时 (" (C "PRES") ").")
   (P "当" (Q "be") "用作助动词时, 它后跟一个处于" (C "ING") "或者" (C "EN") "形式的动词. 由于" (Q "supported") "是一个" (C "EN")
      "形式 (并且已被输入程序如此标记), " (C "VG") "程序调用" (C "(PARSE VB EN (MVB))") ", 将" (Q "supported")
      "标记为小句的主动词. " (Q "be") "后跟一个" (C "EN") "形式的用法表明这是一个" (C "PASV") " " (C "VG") ", 因此特征" (C "PASV") "被标记, 而"
      (C "VG") "程序准备好检查一致性. 注意, 到目前为止我们还没有为这个小句找到主语 (" (C "SUBJ") "), 因为" (C "QUESTION") " " (C "NG")
      "可能是一个宾语, 如" (Q (U "How many blocks") " does the box support?") ". 然而" (C "VG")
      "程序知道这一点, 并且意识到它必须与标记为" (C "QUEST") "的成分, 而不是与标记为" (C "SUBJ")
      "的成分, 检查一致性. 它使用PROGRAMMAR的指针移动函数找到这个成分, 并注意到它是" (C "NPL") ", 与" (C "VPL") "相一致. 因此" (C "VG")
      "感到高兴, 并返回它的值. 我们现在有:")
   (Fg "43"
       (Structure 50
        '(0 "(CLAUSE MAJOR QUESTION NGQ)*" "(how many blocks are supported...)")
        ""
        '(4 "(NG QUEST DET NUMDET NPL INDEF)" "(how many blocks)")
        '(9 "(DET QDET NPL INDEF)" "how")
        '(9 "()" "many")
        '(9 "(NOUN NPL)" "blocks")
        ""
        '(4 "(VG NAUX VPL PASV (PRES))" "(are supported)")
        '(9 "(VB AUX BE PRES VPL)" "are")
        '(9 "(VB MVB EN TRANS)" "supported"))
       "句法结构5")
   (P (C "CLAUSE") "程序恢复运行, 并标记特征" (C "SUBJQ") ", 因为它找到了正确种类的" (C "VG") ", 表明" (C "NG") " " (Q "how many blocks")
      "的确是主语. 接下来它检查我们是否有像第一个例子中那样的一个" (C "PRT") "情况. 我们没有, 因此它接着检查" (C "VG") "是否是" (C "PASV")
      ", 并给小句标记以特征" (C "PASV") ". 这表明不会有宾语, 但是可能会有一个" (C "AGENT") "短语. 它检查到下一个词是" (Q "by")
      ", 并调用" (C "(PARSE PREPG AGENT)") ".")
   (P (C "PREPG") "程序相当简单" -- "它首先调用" (C "(PARSE PREP)") ", 然后调用" (C "(PARSE NG OBJ PREPOBJ)") ". 单词" (Q "by") "是一个"
      (C "PREP") ", 因此第一个调用成功, 而" (C "NG") "被调用并如之前所描述的那样运作, 找到了" (C "DET") " " (Q "the") "和" (C "NOUN") " "
      (Q "cube") ", 并检查适当的数的特征. 在这一情形下, " (Q "the") "既是" (C "NPL") "又是" (C "NS") ", 而" (Q "cube") "只是" (C "NS")
      ", 因此在检查之后" (C "NG") "只具有特征" (C "NS") ".")
   (P (C "NG") "程序接下来寻找后置修饰语, 如上文所述, 而这一次它成功了. 单词" (Q "which") "发出信号, 表明存在着一个修饰" (Q "cube") "的"
      (C "RSQ WHRS CLAUSE") ". 因此" (C "NG") "程序调用" (C "(PARSE CLAUSE RSQ WHRS)") ". 分析树现在看起来像是:")
   (Fg "44"
       (Structure 52
        '(0 "(CLAUSE MAJOR QUESTION NGQ SUBJQ PASV)")
        '(18 "(how many blocks are supported by the cube...)")
        ""
        '(5 "(NG QUEST DET NUMDET NPL INDEF)" "(how many blocks)")
        '(10 "(DET QDET NPL INDEF)" "how")
        '(10 "()" "many")
        '(10 "(NOUN NPL)" "blocks")
        ""
        '(5 "(VG NAUX VPL PASV (PRES))" "(are supported)")
        '(10 "(VB AUX BE PRES VPL)" "are")
        '(10 "(VB MVB EN TRANS)" "supported")
        ""
        '(5 "(PREPG AGENT)" "(by the cube...)")
        '(10 "(PREP)" "by")
        ""
        '(10 "(NG OBJ PREPOBJ DET DEF NS)" "(the cube...)")
        '(15 "(DET DEF NPL NS)" "the")
        '(15 "(NOUN NS)" "cube")
        '(15 "(CLAUSE RSQ WHRS)*" "(...)"))
       "句法结构6")
   (P (C "CLAUSE") "程序立即被特征" (C "WHRS") "分派去寻找一个" (C "RELWD") ". 它找到了" (Q "which") ", 并将自己标记为" (C "NGREL")
      ". 然后它继续去寻找一个" (C "(VG NAUX)") ", 正如我们上文的" (C "QUESTION NGQ") "小句所做的那样. 记得" (C "WH-") "疑问句和"
      (C "WHRS") "小句共享了网络的一大部分, 它们也共享了程序的许多部分. 这一次" (C "VG") "程序失败了, 因为下一个词是" (Q "I")
      ", 因此" (C "CLAUSE") "程序决定小句" (Q "which I...") "不是一个" (C "SUBJREL") ". 它添加临时特征" (C "NSUBREL")
      ", 表明这一否定性的知识, 但是还没有决定我们到底有的是什么. 然后它转到正常小句程序中开始寻找小句的主要成分" -- "主语, 动词, 等等" --
      "的那一点. 我们调用" (C "(PARSE NG SUBJ)") ", 并以" (C "PRONG") " " (Q "I") "成功. 然后我们寻找一个" (C "VG") ", 并找到" (Q "wanted")
      ". 在这一情形下, 由于动词是" (C "PAST") "时态, 它不需要与主语相一致 (只有以" (C "PRES") "开头的时态才显示一致性). 特征" (C "NAGR")
      "标记出一致性的不适用. 从" (C "WHRS") "结点往下的分析树现在是:")
   (Fg "45"
       (Structure 48
        '(0 "(CLAUSE RSQ WHRS NGREL NSUBREL)*" "(which I wanted...)")
        ""
        '(5 "(RELWD)" "which")
        ""
        '(5 "(NG SUBJ PRONG NFS)" "(I)")
        '(10 "(PRON NFS)" "I")
        ""
        '(5 "(VG NAGR (PAST))" "(wanted)")
        '(10 "(VB MVB PAST TRANS TOOBJ SUBTOBJ)" "wanted"))
       "句法结构7")
   (P (C "CLAUSE") "程序注意到" (C "MVB") "是" (C "TRANS") ", 并开始寻找一个" (C "OBJ1") ". 这一次它还注意到该动词是一个" (C "TOOBJ")
      "和一个" (C "SUBTOBJ") " (它可以带有一个" (C "TO") "小句作为宾语, 如" (Q "I wanted " (U "to go.")) ", 或者带有一个" (C "SUBTO") ", 如"
      (Q "I wanted " (U "you to go.")) "). 由于下一个词不是" (Q "to") ", 它决定寻找一个" (C "SUBTO") "小句, 调用"
      (C "(PARSE CLAUSE RSNG OBJ OBJ1 SUBTO)") ". 事实上, 这种对于不同种类的" (C "RSNG") "小句的检查是由一个名为" (C "PARSEREL")
      "的小函数完成的, 它查看" (C "MVB") "的特征, 并调用适当的小句. " (C "PARSEREL")
      "用在语法中的若干处, 而将语法写成程序的主要优势之一就在于, 我们可以编写这样的辅助程序 (无论是以PROGRAMMAR还是以LISP), 以充分利用句法中的规律性.")
   (P (C "CLAUSE") "程序被递归地调用, 以寻找" (C "SUBTO") "小句" (Q "you to pick up") ". 它找到主语" (Q "you") ", 并调用" (C "(PARSE VG TO)")
      ", 因为它需要一个" (Q "to") "类型的动词词组. " (C "VG") "程序注意到这个特征, 并找到适当的" (C "VG") " (它同样是" (C "NAGR") "). "
      (C "PRT") "机制如第一个例子中所描述的那样运作, 而我们的结构的底部现在看起来像是:")
   (Fg "46"
       (Structure 48
        '(0 "(CLAUSE RSQ WHRS NGREL NSUBREL)" "(which I wanted you to pick up)")
        '(5 "(RELWD)" "which")
        '(5 "(NG SUBJ PRONG NFS)" "(I)")
        '(10 "(PRON NFS)" "I")
        '(5 "(VG NAGR (PAST))" "(wanted)")
        '(10 "(VB MVB PAST TRANS TOOBJ SUBTOBJ)" "wanted")
        ""
        '(5 "(CLAUSE RSNG SUBTO OBJ OBJ1 PRT)*" "(you to pick up)")
        ""
        '(10 "(NG SUBJ PRONG NPL)" "(you)")
        '(15 "(PRON NPL)" "you")
        ""
        '(10 "(VG TO NAGR)" "(to pick)")
        '(15 "()" "to")
        '(15 "(VB MVB INF TRANS VPRT)" "pick")
        ""
        '(10 "(PRT)" "up"))
       "句法结构8")
   (P "注意到我们有一个及物的动词-小品词组合" (Q "pick up") ", 没有宾语, 并且句子中没有剩下的词. 通常这会导致程序开始回溯" -- "检查" (C "MVB")
      "是否也是不及物的, 或者是否有某种方式重新分析小句. 然而我们处于一种特殊的境况之中, 即一个嵌入小句, 它在分析树上位于一个带有"
      (Q "未附着") "的关系词的关系小句之下的某处. 在小句" (Q "which I told you to pick up") " {译注: 例句中的动词是" (Q "wanted") "而不是" (Q "told")
      "} 中, " (Q "I") "是主语, 而" (C "CLAUSE") " " (Q "you to pick up") "是宾语. " (Q "which") "还没有与任何东西相关联. 有一个名为" (C "UPCHECK")
      "的小程序, 它使用PROGRAMMAR在分析树上四处查看的能力. 它寻找这种特殊的情况, 并且当它找到时, 它做三件事情: 1) 将当前的小句标记为"
      (C "UPREL") ", 并针对它所缺少的东西标记以适当类型的" (C "UPREL") " (在这一情形下是" (C "OBJ1UPREL") "). 2) 从带有未附着的关系词的小句中移除特征"
      (C "NSUBREL") ". 3) 将其替换为" (C "DOWNREL") ", 表明关系词已经在下方找到了. 这都可以由简单的程序完成, "
      "使用的是PROGRAMMAR中用于在树上四处移动 (见" (SecRef "2.4.10") ") 和操纵结点处的特征 (见" (SecRef "2.4.11")
      ") 的基本原语. 留在分析树中的信息足以让语义例程弄清楚所涉及的各个部分之间的确切关系.")
   (P "在这个例子中, 一旦" (C "CLAUSE") " " (Q "to pick up") "被标记为" (C "OBJ1UPREL")
      ", 它就有了足够的宾语, 并且可以返回成功, 因为已经到达了句子的末尾. " (C "CLAUSE") " " (Q "which I want you to pick up")
      "有一个宾语, 并且它的关系代词也与某个东西相匹配, 因此它也成功了, " (C "NG") " " (Q "the cube...") ", " (C "PREPG") " " (Q "by the cube..")
      "以及" (C "MAJOR CLAUSE") "也是如此. 最终的结果如" (FigRef "47") "所示.")
   (P "即使在这个相当长的描述中, 我们也略去了许多正在发生的事情. 例如, 我们没有提到" (C "CLAUSE") "程序检查副词 (如" (Q "usually") "或" (Q "quickly")
      ") 的所有地方, 或者" (C "VG") "程序寻找" (Q "not") "的所有地方, 等等. 这些都是" (Q "快速") "的检查, 因为有一个PROGRAMMAR命令检查下一个词的特征. "
      "如果跟随实际的程序, 那么过程的进程会恰好如所描述的那样, 没有回溯, 也没有分析主要结构的其他尝试.")
   (Fg "47"
       (Structure #:right? #t 64
        '(0 "(CLAUSE MAJOR QUESTION NGQ SUBJQ PASV AGENT)")
        ""
        '(2 "(NG  QUEST DET NUMDET NPL INDEF)" "(how many blocks)")
        '(5 "(DET QDET NPL INDEF)" "how")
        '(5 "()" "many")
        '(5 "(NOUN NPL)" "blocks")
        ""
        '(2 "(VG NAUX VPL PASV (PRES))" "(are supported)")
        '(5 "(VB AUX BE PRES VPL)" "are")
        '(5 "(VB MVB EN TRANS)" "supported")
        ""
        '(2 "(PREPG AGENT)" "(by the cube which I wanted you to pick up)")
        '(5 "(PREP)" "by")
        ""
        '(5 "(NG OBJ PREPOBJ DET DEF NS)")
        '(0 "" "(the cube which I wanted you to pick up)")
        '(9 "(DET DEF NPL NS)" "the")
        '(9 "(NOUN NS)" "cube")
        ""
        '(9 "(CLAUSE RSQ WHRS NGREL DOWNREL TRANS)")
        '(0 "" "(which I wanted you to pick up)")
        '(14 "(RELWD)" "which")
        ""
        '(14 "(NG SUBJ PRONG NFS)" "(I)")
        '(18 "(PRON NFS)" "I")
        ""
        '(14 "(VG NAGR (PAST))" "(wanted)")
        '(18 "(VB MVB PAST TRANS TOOBJ SUBTOBJ)" "wanted")
        ""
        '(14 "(CLAUSE RSNG SUBTO OBJ OBJ1 PRT")
        '(21 "TRANS UPREL OBJ1UPREL)" "(you to pick up)")
        ""
        '(19 "(NG SUBJ PRONG NPL)" "(you)")
        '(23 "(PRON NPL)" "you")
        ""
        '(19 "(VG TO NAGR)" "(to pick)")
        '(23 "()" "to")
        '(23 "(VB MVB INF TRANS VPRT)" "pick")
        ""
        '(20 "(PRT)" "up"))
       "句法结构9" (Br) (Q "How many blocks are supported by the cube which I wanted you to pick up?"))
   (P "与其他系统相比, 甚至与我们自己在" (SecRef "2.2")
      "中的例子相比, 这可能看起来是一个相当复杂的过程和复杂的语法. 这是因为语言的确是一种高度复杂的现象. 与任何先前的语言理解系统相比, "
      "我们试图处理英语的复杂性中多得多的部分. 只是由于PROGRAMMAR给了我们一个容易在其中纳入复杂性的框架, 才有可能将如此详细的语法作为一个项目的仅仅一个部分纳入其中, "
      "而这个项目是由一个人在不到两年的时间内完成的.")

   (SSec "2.3.12" "词尾分析")
   (P "本节描述程序在识别词的屈折词尾时所使用的" (Q "拼写规则") ". 对于口语而言, 这些会被称为" (Q "形态音位")
      "规则, 但是由于我们处理的是书面语言, 它们是" (Q "形态字位") "的.")
   (P "这些规则使得读者能够识别出, 例如, " (Q "pleasing") "是" (Q "please") "的一个形式, 而" (Q "beating") "是" (Q "beat")
      "的一个形式. 在添加词尾时, 双写辅音, 去掉" (Q "e") ", 将" (Q "i") "变为" (Q "y")
      " {译注: 添加词尾时实际上是将" (Q "y") "变为" (Q "i") ", 如" (Q "ply") " - " (Q "plied")
      "; 移除词尾时才反过来} 等等遵循着一套有结构的约定, 而移除词尾也有一套相应的约定.")
   (P "像" (Q "running") "这样的词在词典中不需要有单独的条目, 因为它是" (Q "run")
      "的一个规则的屈折形式. 程序可以使用一个解释性的过程来发现底层形式, 并附上针对该屈折的适当的句法特征.")
   (P "在为这些规则设计一种形式系统时, 将它们表达为一个用于解释的程序似乎是最为自然的. " (FigRef "48") "中的流程图被设计为处理若干种屈折词尾" --
      (Q "-n't") "用于否定, " (Q "-'s") "和" (Q "-'") "用于所有格, " (Q "-s") "及其各种形式用于复数名词和单数第三人称动词, " (Q "-ing") ", "
      (Q "-ed") "和" (Q "-en") "动词形式, 最高级" (Q "-est") "和比较级" (Q "-er") ", 以及副词性的" (Q "-ly") ".")
   (P "如流程图所示, 这些词尾在形态字位结构上有许多共同的方面, 而程序表示能够捕获这些一般性, 也能够详细说明每个词尾所特有的那些方面. "
      "它不是一个完整的描述, 但是覆盖了各种各样的词, 并且可以容易地扩展以处理更多的特殊情形.")
   (Fg "48" fig:endings "英语词尾的分析")
   (P "除了正常的流程图约定之外, 该描述还使用了一些简单的记号. 对于分支条件的" (Q "否") "和" (Q "是") "的回答分别由单箭头和双箭头表示. 函数"
      (Q (C "cutoff")) "表明要从词的末尾切除什么. 序数" (Q (C "1st")) ", " (Q (C "2nd"))
      "等等从词的末尾往回数字母, 忽略那些已被切除的. 有几类字母与词尾有关" -- (C "VOWEL") " (元音) 包括" (C "(A E I O U Y)") ", "
      (C "LIQUID") " (流音) 是" (C "(L R S V Z)") ", 而" (C "NOEND") "是" (C "(C G S V Z)") ". 标号" (Q (C "TRY"))
      "代表程序中尝试在词典中查找所假设的词根的部分. 它使用尚未被" (Q "切除") "的任何字母. 在某些地方, 程序尝试一种解释, 然后如果失败了, 就实行一种不同的分析并再次尝试.")
   (P "程序能够正确地分析像以下这样的词根: bashes - bash, bathes - bathe, leaning - lean, leaving - leave, dented - dent, danced - dance, "
      "dogs - dog, kisses - kiss, curved - curve, curled - curl, rotting - rot, rolling - roll, played - play, plied - ply, realest - real, "
      "palest - pale, knives - knife, prettily - pretty, nobly - noble, 等等.")
   (P "重要的是要注意, 例外并不需要显式地包括在分析程序之中. 单词" (Q "was")
      "直接就在词典之中, 因此永远不会应用这些规则来试图分析它. 词汇的特异性和一般性之间的区分是经验性的. 像关联" (Q "sang") "和" (Q "sing") ", 或者"
      (Q "rang") "和" (Q "ring") "的那条规则这样的能产规则, 很可以包括在一个更完整的程序之中, 而能产性较低的规则 (例如将" (Q "will") "与" (Q "won't")
      "关联起来) 则会留作单独的词典条目.")
   (P "将这个程序看作一个简单的有限状态机是很诱人的, 但是出于若干原因, 这并不是最佳的形式系统. 首先, 在决定转移时能够对于一个词所做的测试, "
      "一般而言并不是对于下一个输入字母的简单检查. 例如, 某种分析是否可行, 或许取决于词中有多少个音节, 或者取决于某种涉及元音转换的复杂的音系计算. "
      "在许多情形下, 还应该应用语义和句法的信息.")
   (P "单独的形态字位分析就足以完成英语词尾解释的一大部分. 事实上, 有些系统 (" (Cite "Thorne 1969")
      ") 使用它来避免拥有一部开放类词的词典. 输入中的词的屈折确定了它们的句法类的可能性. 当然, 没有词典, "
      "这些系统除了试图将词与同一词根的其他出现相匹配之外, 无法尝试处理词的意义.")
   (P "人们很少在如此无知的水平上运作. 他们使用自己的词汇知识来意识到" (Q "under") "并不是某个形容词" (Q "und") "的比较级形式, 而" (Q "bely")
      "也不是" (Q "be") "的副词形式. 这种知识可以容易地整合到解释性的程序之中. 一旦找到了一种可能的形态字位分析, 就可以在词典中检查假设的词根. "
      "如果它不在那里, 程序可以尝试另一种分析. 注意到在流程图中, 以双写的" (C "LIQUID") "结尾并后跟一个屈折的词, 首先以带有双写辅音的形式来尝试 (如"
      (Q "rolling") " - " (Q "roll") "), 然后如果失败了, 就再以单个辅音做另一次尝试 (" (Q "patrolled") " - " (Q "patrol") ").")
   (P "如果在词典中找到了词根, 就检查其句法类, 看词尾是否合适 (例如, 词尾" (Q "-est") "只能应用于" (C "ADJ")
      "). 句法特征的列表被改变以将词尾纳入考虑. 例如, 词尾" (Q "-s") "将特征" (C "NS") " (单数名词) 变为" (C "NPL") " (复数名词), 并将特征"
      (C "INF") " (不定式动词) 变为" (C "V3PS") " (第三人称单数动词). 一个适合于不止一个范畴的词可能有不止一集特征被改变, 以确定所有可能的解释.")
   (P "分析更为复杂的词尾, 例如名物化的" (Q "-tion") ", " (Q "-ment") "和" (Q "-er") "词尾, 所涉及的问题将在以后的论文中讨论.")
   ))
