#lang racket
(provide planner_p8)
(require "planner_defs.rkt")
;results of an example, one per line
(define (Res . x*) (apply Indent (add-between x* (Br))))
;figures; coordinates are those of the scan, mapped by view = (ox oy scale . strips), see squeeze-x
(define view (make-parameter '(0 0 1)))
(define (vx x) (squeeze-x (cdddr (view)) (* (third (view)) (- x (first (view))))))
(define (vy y) (* (third (view)) (- y (second (view)))))
(define (r1 x) (/ (round (* 10.0 x)) 10))
(define (fmt . x*)
  (string-join (map (lambda (x) (if (string? x) x (number->string (r1 x)))) x*) " "))
;smooth path through mapped points
(define (spline p*)
  (define v (list->vector p*))
  (define n (vector-length v))
  (define (at i) (vector-ref v (max 0 (min (- n 1) i))))
  (define (ctrl p a b sign)
    (list (+ (first p) (* sign 1/6 (- (first b) (first a))))
          (+ (second p) (* sign 1/6 (- (second b) (second a))))))
  (string-join
   (cons (apply fmt "M" (at 0))
         (for/list ((i (in-range 0 (- n 1))))
           (apply fmt "C"
                  (append (ctrl (at i) (at (- i 1)) (at (+ i 1)) 1)
                          (ctrl (at (+ i 1)) (at i) (at (+ i 2)) -1)
                          (at (+ i 1))))))
   " "))
(define (tangent p* i)
  (define a (list-ref p* (max 0 (- i 1))))
  (define b (list-ref p* (min (- (length p*) 1) (+ i 1))))
  (define dx (- (first b) (first a)))
  (define dy (- (second b) (second a)))
  (define l (sqrt (+ (* dx dx) (* dy dy))))
  (values (/ dx l) (/ dy l)))
;open arrow head at the i-th point
(define (chevron p* i [s 7] [t 5])
  (define-values (dx dy) (tangent p* i))
  (match-define (list x y) (list-ref p* i))
  (:path (fmt "M" (- x (* s dx) (* t dy)) (+ (- y (* s dy)) (* t dx))
              "L" x y
              "L" (+ (- x (* s dx)) (* t dy)) (- (- y (* s dy)) (* t dx)))))
(define (map-points p*)
  (map (lambda (p) (list (vx (first p)) (vy (second p)))) p*))
;single pointer; #:mid gives the points with an arrow head in the middle of the line
(define (:ptr #:arrow? [arrow? #t] #:dashed? [dashed? #f] #:mid [mid '()] . p*)
  (define q* (map-points p*))
  `(g () ,(:path (spline q*) #:arrow? arrow? #:dashed? dashed?)
      . ,(map (lambda (i) (chevron q* i 5 3.5)) mid)))
;double pointer
(define (:dbl . p*)
  (define q* (map-points p*))
  (define (shift d)
    (define l (length q*))
    (for/list ((q q*) (i (in-naturals)))
      (define-values (dx dy) (tangent q* i))
      (define e (if (= i (- l 1)) 2 0))
      (list (- (first q) (* d dy) (* e dx))
            (- (+ (second q) (* d dx)) (* e dy)))))
  `(g () ,(:path (spline (shift 2)))
      ,(:path (spline (shift -2)))
      ,(chevron q* (- (length q*) 1))))
;an activation: a row is a height, (height text), or (height text text)
(define (:act x y w . row*)
  (define s (third (view)))
  (define (cell x1 x2 y h str)
    (if (string=? str "")
        '()
        (list (:code (vx (/ (+ x1 x2) 2)) (vy (+ y (/ h 2))) str #:anchor "middle" #:size 11))))
  (let loop ((row* row*) (y1 y) (svg* '()))
    (if (null? row*)
        `(g () . ,(reverse svg*))
        (let* ((row (if (number? (car row*)) (list (car row*) "") (car row*)))
               (h (car row))
               (box (:rect (vx x) (vy y1) (* s w) (* s h))))
          (loop (cdr row*) (+ y1 h)
                (append
                 (if (null? (cddr row))
                     (cell x (+ x w) y1 h (cadr row))
                     (list* (:seg (vx (+ x (/ w 2))) (vy y1) (vx (+ x (/ w 2))) (vy (+ y1 h)))
                            (append (cell x (+ x (/ w 2)) y1 h (cadr row))
                                    (cell (+ x (/ w 2)) (+ x w) y1 h (caddr row)))))
                 (cons box svg*)))))))
(define (:txt x y str) (:code (vx x) (vy y) str))
(define-syntax-rule (In v x ...) (parameterize ((view v)) x ...))
;format of activations
(define fig:format
  (Fig
   (diagram
    560 480
    (:label 120 14 "标识符绑定")
    (:seg 120 130 120 28 #:arrow? #t)
    `(g () . ,(map (lambda (y) (:seg 113 y 127 y)) '(44 54 64 74 84 94 104 114 124)))
    (:label 220 58 "返回控制")
    (:seg 220 130 220 72 #:arrow? #t)
    (:rect 40 130 270 90)
    (:label 175 175 "正在求值的模式")
    (:rect 40 220 270 90)
    (:rect 40 310 270 90)
    (:label 175 355 "正在被匹配的值")
    (:path "M 40 400 L 40 475 L 310 475 L 310 400" #:dashed? #t)
    (:label 175 437 "新的标识符绑定")
    (:seg 310 265 425 265 #:arrow? #t #:dashed? #t)
    (:label 470 265 "回溯控制"))
   "快照中演员活动的格式"))
;palindrome
(define fig:palindrome-1
  (In '(-4 60 0.58 . ((115 222 34) (279 309 16) (365 394 15) (451 480 15) (537 653 36) (774 794 6)))
   (Fig
    (diagram
     641 600
     (:txt 32 145 "<IS") (:txt 32 210 "<PALINDROME>") (:txt 32 278 "(A A)>")
     (:txt 930 145 "<DEFINE PALINDROME") (:txt 968 212 "<ACTOR [ ]") (:txt 1006 275 "<EITHER")
     (:txt 1045 342 "( )") (:txt 1085 409 "<DECLARATION [x]")
     (:txt 1122 474 "(←") (:txt 1162 474 "x") (:txt 1185 474 "{PALINDROME}") (:txt 1365 474 ".x)>>>>")
     (:act 528 126 98 37 35)
     (:act 528 241 98 35 18 19)
     (:act 528 361 98 33 32 33)
     (:act 528 508 98 33 33 34)
     (:act 379 641 98 32 '(35 "FAIL") 33)
     (:act 676 641 98 33 33 33 '(48 "x" "-"))
     (:act 823 822 98 35 31 32)
     (:act 823 970 98 34 32 31)
     (:dbl '(575 241) '(575 198)) (:dbl '(575 361) '(575 312)) (:dbl '(575 508) '(575 458))
     (:dbl '(478 641) '(526 608)) (:dbl '(678 641) '(628 608))
     (:dbl '(828 822) '(776 788)) (:dbl '(872 970) '(872 920))
     ;patterns
     (:ptr '(570 140) '(480 131) '(350 108) '(250 85) '(170 79) '(105 88) '(53 124))
     (:ptr '(570 256) '(480 241) '(380 208) '(280 174) '(200 159) '(130 162) '(57 188))
     (:ptr '(580 378) '(630 375) '(730 346) '(840 292) '(957 220))
     (:ptr '(583 523) '(650 517) '(750 475) '(860 405) '(994 290))
     (:ptr '(428 660) '(540 653) '(660 632) '(770 587) '(890 497) '(1040 357))
     (:ptr '(747 658) '(810 657) '(890 625) '(980 545) '(1078 423))
     (:ptr '(867 840) '(895 795) '(960 723) '(1020 635) '(1070 540) '(1117 482))
     (:ptr '(885 992) '(950 980) '(1020 930) '(1080 840) '(1125 720) '(1152 600) '(1168 490))
     ;values
     (:ptr '(552 304) '(480 303) '(355 328) '(240 368) '(170 384) '(100 384) '(50 364) '(18 325) '(28 284)
           #:mid '(2 3))
     (:ptr '(567 442) '(500 430) '(430 400) '(365 369) '(300 356) '(240 368) #:arrow? #f #:mid '(3))
     (:ptr '(567 588) '(500 580) '(450 566) '(390 540) '(340 502) '(270 445) '(210 401) '(150 385) '(100 384)
           #:arrow? #f #:mid '(2 5))
     (:ptr '(713 718) '(634 706) '(580 685) '(510 640) '(450 592) '(390 540) #:arrow? #f #:mid '(1 4))
     (:ptr '(868 904) '(790 901) '(710 870) '(650 810) '(610 733) '(580 685) #:arrow? #f #:mid '(4))
     (:ptr '(413 724) '(350 713) '(270 675) '(205 620) '(152 550) '(115 450) '(85 395) '(50 364)
           #:arrow? #f #:mid '(4))
     (:ptr '(848 1049) '(780 1037) '(700 985) '(630 890) '(570 770) '(530 680) '(480 625) '(390 574)
           '(270 512) '(170 444) '(105 385) '(75 330) '(66 290)))
    "快照1 (回文)")))
(define fig:palindrome-2
  (In '(-4 40 0.57 . ((120 310 50) (366 394 14) (450 487 20) (543 598 28) (654 711 40)))
   (Fig
    (diagram
     632 765
     (:txt 48 130 "<IS") (:txt 48 198 "<PALINDROME>") (:txt 48 264 "(A  A)>")
     (:txt 940 137 "<DEFINE PALINDROME") (:txt 980 204 "<ACTOR [ ]") (:txt 1018 270 "<EITHER")
     (:txt 1058 336 "( )") (:txt 1095 403 "<DECLARATION [x]")
     (:txt 1132 471 "(←") (:txt 1172 471 "x") (:txt 1195 471 "{PALINDROME}") (:txt 1375 471 ".x)>>>>")
     (:act 541 117 100 35 '(34 "TRUE"))
     (:act 541 234 100 33 33)
     (:act 541 351 98 33 32 35)
     (:act 541 498 98 35 31 33)
     (:act 687 633 98 34 31 33 '(48 "x" "A"))
     (:act 850 634 98 34 31 35)
     (:act 850 816 98 34 31 35)
     (:act 1046 818 98 34 31 35)
     (:act 1046 966 98 34 32 33)
     (:act 1046 1115 98 34 32 33)
     (:act 1046 1265 98 33 32 34)
     (:act 1243 818 98 35 31 35)
     (:dbl '(591 234) '(591 188)) (:dbl '(591 351) '(591 301)) (:dbl '(591 498) '(591 450))
     (:dbl '(690 633) '(641 598)) (:dbl '(850 683) '(788 683)) (:dbl '(899 816) '(899 735))
     (:dbl '(1095 966) '(1095 919)) (:dbl '(1095 1115) '(1095 1066)) (:dbl '(1095 1265) '(1095 1214))
     (:dbl '(1103 818) '(968 695)) (:dbl '(1292 818) '(982 665))
     ;backtrack control
     (:ptr '(1046 830) '(1005 848) '(951 866) #:dashed? #t)
     (:ptr '(1243 860) '(1212 885) '(1203 940) '(1210 1020) '(1218 1120) '(1212 1200) '(1190 1270) '(1146 1315)
           #:dashed? #t)
     ;patterns
     (:ptr '(588 130) '(500 118) '(390 93) '(280 68) '(190 60) '(115 74) '(64 110))
     (:ptr '(580 245) '(490 232) '(380 197) '(270 160) '(175 146) '(115 155) '(73 180))
     (:ptr '(608 366) '(665 366) '(750 342) '(850 293) '(970 208))
     (:ptr '(592 515) '(660 512) '(750 475) '(850 408) '(1010 279))
     (:ptr '(733 650) '(800 632) '(880 577) '(970 480) '(1082 410))
     (:ptr '(902 653) '(970 590) '(1040 530) '(1124 479))
     (:ptr '(910 838) '(970 818) '(1030 765) '(1100 655) '(1145 560) '(1177 489))
     (:ptr '(1106 840) '(1142 745) '(1178 620) '(1202 489))
     (:ptr '(1302 842) '(1352 815) '(1398 740) '(1412 630) '(1396 489))
     (:ptr '(1070 983) '(1018 967) '(985 920) '(978 860) '(988 770) '(996 660) '(985 490) '(973 350) '(978 220))
     (:ptr '(1070 1134) '(1030 1100) '(1002 1040) '(994 950) '(1005 820) '(1025 620) '(1036 440) '(1030 294))
     (:ptr '(1110 1285) '(1150 1230) '(1173 1130) '(1178 1000) '(1170 820) '(1145 690) '(1100 570) '(1060 470)
           '(1049 410) '(1056 353))
     ;values
     (:ptr '(578 431) '(500 415) '(415 378) '(328 352) '(255 346) '(200 354) '(140 364) '(80 360) '(38 340) '(20 300)
           '(42 264) #:mid '(3 6))
     (:ptr '(580 578) '(510 563) '(450 520) '(380 455) '(310 396) '(240 361) '(200 354) #:arrow? #f #:mid '(3 5))
     (:ptr '(723 715) '(620 693) '(535 648) '(460 608) '(400 550) '(345 475) '(290 390) '(240 361)
           #:arrow? #f #:mid '(2 5))
     (:ptr '(893 715) '(850 742) '(800 810) '(735 843) '(670 830) '(590 770) '(530 697) '(490 635) '(460 608)
           #:arrow? #f #:mid '(6))
     (:ptr '(888 897) '(720 892) '(550 886) '(310 874) '(210 840) '(130 770) '(75 660) '(47 530) '(50 400) '(68 286)
           #:mid '(2))
     (:ptr '(1087 899) '(1040 899) '(980 914) '(890 943) '(800 953) '(700 950) '(510 943) '(320 932) '(220 890)
           '(155 800) '(120 680) '(103 520) '(98 370) '(97 325) '(88 282) #:mid '(5 6))
     (:ptr '(98 370) '(103 325) '(114 288))
     (:ptr '(1093 1049) '(1000 1051) '(890 1045) '(820 1032) '(755 1005) '(690 977) '(600 946)
           #:arrow? #f #:mid '(2 5))
     (:ptr '(1070 1197) '(1010 1183) '(944 1143) '(890 1090) '(855 1052) '(820 1032) #:arrow? #f #:mid '(2))
     (:ptr '(1062 1349) '(1010 1320) '(970 1260) '(945 1205) '(915 1130) '(890 1090) #:arrow? #f #:mid '(3))
     (:ptr '(1284 899) '(1110 936) '(900 977) '(740 1005) '(610 1018) '(480 1008) '(360 966) '(270 880) '(200 760)
           '(150 600) '(128 440) '(124 292)))
    "快照2 (回文)")))
;(<EITHER ?a ?b> ?a) and (<VEL ?a ?b> ?a) against (3 4)
;name: EITHER or VEL; top, a, b, is, lst: contents of the boxes; value?: pointer to (3 4)
;last: #f or contents of the box matching the last ?a; alt: #f, "a" or "b", the alternative being tried
(define (snapshot caption name
                  #:top [top ""] #:a [a "-"] #:b [b "-"] #:is [is ""] #:lst [lst ""]
                  #:value? [value? #t] #:last [last #f] #:alt [alt #f])
  (define x0 618)
  (define (at i) (+ x0 (* i 12)))
  (define k (string-length name))
  (define str (format "(<~a ?a ?b> ?a)" name))
  (define alt-x (at (+ k 3 (if (equal? alt "b") 3 0) 1)))
  (define last-x (at (+ k 10)))
  (In '(180 185 0.65)
   (Fig
    (diagram
     520 590
     (:act 200 197 88 34 `(33 ,top) `(33 "a" ,a) `(33 "b" ,b))
     (:act 200 501 88 34 `(35 ,is))
     (:act 200 657 88 27 `(22 ,lst) 20)
     (:dbl '(244 501) '(244 330)) (:dbl '(244 657) '(244 570))
     (:txt 550 548 "<PROG [a b]") (:txt 574 603 "<IS?") (:txt x0 659 str) (:txt 642 715 "(3 4)>>")
     (:ptr '(266 214) '(310 235) '(355 300) '(400 400) '(450 490) '(540 546))
     (:ptr '(260 519) '(310 525) '(390 561) '(460 592) '(564 606))
     (:ptr '(260 674) '(350 672) '(480 660) '(608 659))
     (if value? (:ptr '(260 716) '(420 712) '(632 715)) '(g ()))
     (if alt
         `(g ()
             ,(:act 403 823 89 33 25 '(29 "3"))
             ,(:act 403 996 89 33 27 '(28 "3"))
             ,(:dbl '(458 823) '(440 795) '(400 781) '(310 763) '(280 748) '(266 727))
             ,(:dbl '(447 996) '(447 912))
             ,(:ptr '(452 848) '(500 836) '(550 795) '(595 730) `(,(at 1.5) 675))
             ,(:ptr '(466 1016) '(560 1017) '(660 993) '(740 940) '(785 870) '(790 790) '(765 720)
                    `(,alt-x 675)))
         '(g ()))
     (cond
       ((not last) '(g ()))
       (alt
        `(g ()
            ,(:act 200 909 88 32 `(28 ,last) '(28 "4"))
            ,(:dbl '(232 909) '(232 726))
            ,(:ptr '(245 925) '(400 952) '(560 958) '(690 925) '(780 860) '(825 770) `(,last-x 675))
            ,(:ptr '(288 955) '(320 975) '(345 1010) '(398 1030) #:dashed? #t)))
       (else
        `(g ()
            ,(:act 200 909 88 32 `(28 ,last) '(28 "4"))
            ,(:dbl '(244 909) '(244 726))
            ,(:ptr '(262 925) '(400 952) '(560 958) '(690 925) '(780 860) '(825 770) `(,last-x 675))))))
    caption)))
(define planner_p8
  (list
   (Sec "4.6" "模式中的演员")
   (P "演员的例子有表示析取的" (C "VEL") ", 表示否定的" (C "NON") ", 表示合取的" (C "ALL")
      ", 以及表示一般正则表达式中Kleene星的" (C "STAR") ". 我们使用字符" (C "{") "和" (C "}")
      "来界定要作为段来匹配的演员调用.")
   (Cb "
<prog [a b c]
  ;\"we are inside a program. we have declared the
    identifiers a b and c.
    In the assignment statement below the pattern
    (k {all _a _b} _c) is matched against
    (k x y z).
    The pattern {all _a _b} matches an expression
    only if both _a and _b match the expression.\"
  <is? (k {all _a _b} _c) (k x y z)>>
")
   (Res (Span (C "a") "得到值" (C "(x y)"))
        (Span (C "b") "得到值" (C "(x y)"))
        (Span (C "c") "得到值" (C "z")))
   (Cb "
<prog [x c]
  <is? (!_x {either (th) (tw)} !_c) (a o tw th)>>
")
   (Res (Span (C "x") "得到值" (C "(a o)"))
        (Span (C "c") "得到值" (C "(th)")))
   (Cb "
<prog [x]
  <is? ({star a} _x) (a a a a)>>
")
   (Res (Span (C "x") "得到值" (C "a")))
   (P "演员" (C "WHEN") "的参数是一个子句的列表. 如果演员" (C "WHEN")
      "试图匹配的对象具有这样的性质, 即它匹配其中某个子句的第一个元素, 那么它就必须匹配该子句的其余元素.")
   (Cb "
<prog [[!=fix x]]
  <is? <when [<?> _x]> 3>>
")
   (Res (Span (C "x") "得到值" (C "3") ", 因为" (C "3") "是一个定点数."))
   (P "在下面的表达式中, " (C "<all _a _b>") "匹配" (C "3") "仅当" (C "_a") "和" (C "_b") "都匹配" (C "3")
      ". 因此" (C "a") "和" (C "b") "都被设为" (C "3") ".")
   (Cb "
<prog [a b]
  <is? <all _a _b> 3>>
")
   (P "下面定义了若干演员.")
   (P "回文被定义为一个顺读和倒读都相同的列表. 因此" (C "(a (b) (b) a)") ", " (C "()") "和" (C "((a b) (a b))")
      "都是回文. 更形式化地说, 在MATCHLESS中, 回文可以定义为一个没有参数的演员:")
   (Cb "
<define palindrome
  <actor []
    ;\"palindrome is a actor of no arguments\"
    <either
      <empty>
      ;\"a palindrome is either empty or\"
      <declaration [x]
        ;\"declare a new local x\"
        <list _x {palindrome} .x>
        ;\"let x be the first element of the
          linear structure.
          Also x must
          be the last element
          with a palindrome
          in between\">>>>
")
   (P "例如, " (C "<is? <palindrome> (a 1 1 a)>") "为真.")
   fig:format
   (P "注: 一个活动的" (U "标识符绑定") "指针和" (U "返回控制") "指针通常是相同的, 因此合并成一个像这样的双重指针.")
   fig:palindrome-1
   fig:palindrome-2
   (P "{译注: 以上两图中的" (C "←") "即正文代码中的前缀" (C "_") ", 而图中的空列表" (C "()") "对应于正文代码中的"
      (C "<empty>") ".}")
   (P "形式" (C "ACTOR") "就像LISP的" (C "function") ", 只不过它用于演员而不是函数. 上面的定义读作: "
      "回文是一个列表或向量, 它要么为空, 要么是一个以" (C "x") "开头并以" (C "x") "结尾而中间是一个回文的列表或向量. 演员"
      (C "SAME") "使得每次调用" (C "palindrome") "时标识符" (C "x") "都被重新绑定. {译注: 上面的定义中没有出现" (C "SAME")
      ", 起这个作用的是" (C "declaration") ".} 演员" (C "REVERSE") "被定义为使得" (C "<is? <reverse .x> .y>")
      "为真仅当" (C "x") "的值是" (C "y") "的值的反转. " (C "reverse") "的定义是")
   (Cb "
<define reverse
  <actor [x]
    <when
      [<monadic>
       ;\"if the object being matched is monadic
         then it must be equal to x\"
       .x]
      [<declaration [first rest]
         ;\"otherwise let first
           be the first element
           of the matching object
           and rest
           be the segment of the rest of
           the elements of the
           matching object.\"
         <linear _first !_rest>
         ;\"when <linear {reverse .rest} .first>
           matches .x we are done\"
         <be <is?
               <linear
                 {reverse .rest}
                 .first>
               .x>>>]>>>
")
   (P "例如, " (C "<is? <reverse (x y z)> (z y x)>") "为真.")
   (P "演员的许多想法来自Post产生式, BNF, 一般正则表达式, ELINST (Slagle的代数模式匹配器), SNOBOL, CONVERT和LISP. "
      "我们在后面给出使用这些演员的例子.")
   (SSec "4.6.1" "演员的定义")
   (SSec "4.6.1.1" "控制演员")
   (SSec "4.6.1.1.1" "条件演员")
   (Proc "<== |x|>" "匹配一个对象仅当" (C "|x|") "的值与该对象同一.")
   (Proc "<NON |pattern|>" "匹配一个对象仅当" (C "|pattern|") "不匹配该对象. 因此" (C "<non c>") "匹配" (C "a")
         ", 但是" (C "<non a>") "不匹配" (C "a") ".")
   (Proc "<VEL -patterns->"
         "匹配一个对象仅当依次尝试的模式中有某个匹配该对象. 如果一个简单失败回退到演员" (C "VEL")
         ", 那么就依次尝试下一个可选的模式. 如果所有的可选项都已穷尽, 那么" (C "VEL") "自身向后传播一个简单失败. 例如"
         (Cb "
<prog [[a 3]]
  <_ (<vel 4 _a> <+ .a 1>) (4 5)>>
")
         (Res (Span (C "a") "被初始化为" (C "3"))
              (Span (C "4") "与" (C "4") "匹配")
              (Span (C "<+ 3 1>") "未能匹配" (C "5"))
              (Span (C "_a") "与" (C "4") "匹配, 使" (C "a") "得到值" (C "4"))
              (Span (C "<+ 4 1>") "匹配" (C "5")))
         (Cb "
<prog [a b]
  <_
    (<vel ?a ?b> ?a)
    (3 4)>>
")
         (Res (Span (C "a") "得到值" (C "3"))
              (Span (C "3") "不匹配" (C "4") ", 所以产生一个简单失败")
              (Span (C "a") "得到值" (C "#unassigned"))
              (Span (C "b") "得到值" (C "3"))
              (Span (C "a") "得到值" (C "4")))
         (snapshot "快照1 (VEL)" "VEL" #:alt "a")
         (snapshot "快照2 (VEL)" "VEL" #:a "3" #:alt "a" #:last "FAIL")
         (snapshot "快照3 (VEL)" "VEL" #:alt "b")
         (snapshot "快照4 (VEL)" "VEL" #:top "TRUE" #:a "4" #:b "3" #:is "TRUE" #:value? #f #:alt "b" #:last "")
         (P "下面的例子表明" (C "VEL") "如何不同于" (C "EITHER") ":")
         (Cb "
<prog [a b]
  <is?
    (<either ?a ?b>
     ?a)
    (3 4)>>
")
         (P "求值为" (C "<>") ", 也就是假, 因为" (C "EITHER") "不会尝试将" (C "?b") "与" (C "3") "匹配, 这是由于"
            (C "?a") "已经成功地匹配了" (C "3") ".")
         (snapshot "快照1 (EITHER)" "EITHER" #:alt "a")
         (snapshot "快照2 (EITHER)" "EITHER" #:top "FALSE" #:a "3" #:is "FALSE" #:lst "FAIL" #:value? #f
                   #:last "FAIL"))
   (Proc "<ALL -patterns->" "匹配一个对象仅当每个模式依次匹配该对象.")
   (Proc "<IS-ACTOR |pattern|>" "将匹配一个对象仅当该对象匹配" (C "|pattern|") "的值.")
   (Proc "<BE |predicate|>"
         "匹配一个对象仅当" (C "|predicate|") "不为假. 换言之, 演员" (C "BE")
         "忽略它应当匹配的对象, 而只考虑谓词的值."
         (P (C "<be <is? 3 3>>") "匹配任何东西")
         (P (C "<be <>>") "不匹配任何东西, 因为" (C "<>") "为假."))
   (Proc "<MATCHING [|object| |tail| |loc|] |predicate|>"
         "与演员" (C "BE") "完全一样, 只不过标识符" (C "|object|") "绑定到正在被匹配的对象, " (C "|tail|")
         "绑定到它的尾部 (如果有的话), 而" (C "|loc|") "绑定到指向" (C "|object|") "的一个定位符 (如果有的话).")
   (Proc "<WHEN +checker+ -clauses->"
         "其中每个子句具有形式" (C "[|pattern| -more-patterns-]") "或者形式"
         (C "#DECLARE [[-declarations-] |pattern| -more-patterns-]")
         ", 匹配一个对象, 如果依次尝试的子句中有某个的第一个元素匹配该对象, 并且接着该子句的其余元素也匹配该对象."
         (Cb "
<prog [x y]
  <is?
    <when [<number> _x] [_y]>
    foo>>
;\"y gets the value foo since foo is not a number\"
")
         (Cb "
<prog [[!=fix [y 1] x]]
  <is?
    <when
      [<be <is? _x <+ .y 1>>>
       <+ .x 2>]>
    4>>
;\"x gets the value 4\"
")
         (P "{译注: 在第二个例子中, " (C "y") "的初值为" (C "1") ", 所以" (C "x") "得到的值应为" (C "2") ", 原文注释中的"
            (C "4") "应为笔误.}"))
   (SSec "4.6.1.1.2" "块结构")
   (Proc "<DECLARATION [-declarations-] -patterns->"
         "匹配一个对象仅当在绑定了" (C "-declarations-") "之后每个模式依次匹配该对象."
         (Cb "
<_ #declaration[[x] _x] 4>
")
         (Res (Span (C "x") "得到值" (C "4"))))
   (Proc "<ACTIVE <|procedure| -args-> |place|>"
         "将模式" (C "|procedure|") "与" (C "|place|") "中当前所有活跃的过程相匹配. 如果匹配成功, 那么就将" (C "-args-")
         "与该过程的参数相匹配. " (C "|place|") "可以是一个进程, 也可以具有形式" (C "[¬\"BETWEEN\" |name1| |name2|]")
         ", 其中" (C "|name1|") "和" (C "|name2|") "是一个进程的块的名字.")
   (SSec "4.6.1.2" "数据演员")
   (SSec "4.6.1.2.1" "专门演员")
   (SSec "4.6.1.2.1.1" "结构演员")
   (P "任何由" (C "(") "和" (C ")") "界定的表达式都匹配一个列表. 任何由" (C "[") "和" (C "]")
      "界定的表达式都匹配一个向量或一个元组.")
   (Proc "<?>" "匹配任何东西.")
   (Proc "<? |n|>"
         "匹配一个对象仅当该对象的长度为" (C "|n|") "的值. 例如以下各式为真:"
         (Res (Span (C "<is? <?> (b a c)>") "为真.")
              (Span (C "<is? ({?}) ()>") "为真.")
              (Span (C "<is? (a {?}) (a)>") "为真.")
              (Span (C "<is? (a {?}) (a b)>") "为真.")))
   (P "具有形式" (C "'|x|") "的东西只匹配那些等于" (C "|x|") "的对象. 例如, " (C "'.a") "匹配" (C ".a") ", 而" (C "'a") "匹配"
      (C "a") ".")
   (Proc "<? |n| |pattern|>"
         "将匹配任何长度为" (C "|n|") "并且又匹配" (C "|pattern|") "的东西."
         (Cb "
<prog [four-elements]
  <is?
    [<? 3> <? 4 :four-elements> <?>]
    [a b c d e f g h i]>
  ;\"four-elements has the value [d e f g]\">
")
         (P "{译注: 原文的" (C "prog") "所声明的标识符写作" (C "four-characters") ", 应为笔误.}"))
   (Proc "<STAR -patterns->"
         "匹配一个对象仅当该对象由与诸模式相匹配的元素的序列 (包括空序列) 构成. 例如, " (C "<star 3>") "匹配" (C "(3 3 3)")
         ", 而" (C "(a {star b c} e)") "匹配" (C "(a b c b c e)") ".")
   (Proc "<DAGGER -patterns->"
         "匹配一个对象仅当该对象由至少一个与诸模式相匹配的元素的序列构成. 例如, " (C "<dagger 3>") "匹配" (C "(3)") "和"
         (C "(3 3)") ", 但是不匹配" (C "()") ".")
   (Proc "<OPTIONS -patterns->"
         "匹配一个元素的序列, 这些元素从左到右匹配诸模式的一个子序列. 例如, " (C "<options a !=fix !=atom>") "匹配"
         (C "(a 3)") ".")
   (Proc "<HAS -properties->"
         "匹配任何具有适当性质的对象, 其中每个性质具有以下形式之一:"
         (P (C "[|indicator| <FAIL>]") "失败, 如果在" (C "|indicator|") "之下有一个对象.")
         (P (C "[|indicator|]") "移除" (C "|indicator|") "之下的值, 如果它存在的话.")
         (P (C "[|indicator| |pat|]") "是说该对象在" (C "|indicator|") "之下有一份与模式" (C "|pat|") "相匹配的数据.")
         (P "演员" (C "HAS") "使得MATCHLESS能够在任意的图结构上进行模式匹配. 下面给出的LISP句法的例子表明了我们可以如何书写图上的文法. "
            "发展图上的模式结构这一想法在PLANNER中得到了推广和扩展.")
         (Cb "
<_
  <has [\"x\" 3] [4] [c <replace 5>]>
  <node [c [4]] [4 5] [\"x\" 3]>>
")
         (P "求值为")
         (Cb "
#node [[\"x\" 3] [c 5]]
"))
   (Proc "<SELECT |pat| |other|>"
         "匹配任何这样的结构, 其诸元素之一匹配" (C "|pat|") "而该结构的剩余部分匹配" (C "|other|") "."
         (Cb "
<prog [r]
  <_ <select 3 _r> <class 4 3 5>>
  ;\"r gets the value <class 4 5>\">
")
         (P "{译注: 原文此处漏掉了包围" (C "<select 3 _r> <class 4 3 5>") "的" (C "<_ ...>") ".}"))
   (Proc "<OF |pat| |collect| |other|>"
         "匹配任何这样的结构, 该结构中所有匹配" (C "|pat|") "的元素构成的列表匹配模式" (C "|collect|") ", 而其余的匹配模式"
         (C "|other|") ". 例如"
         (Cb "
<prog [integers others]
  <_
    <of !=fix _integers _others>
    [a 3 b 5 9]>>
")
         (Res (Span (C "integers") "得到值" (C "(3 5 9)"))
              (Span (C "others") "得到值" (C "(a b)"))))
   (Proc "<STRUCTURE>" "匹配任何列表, 向量或节点.")
   (Proc "<EMPTY>" "匹配任何空的结构.")
   (Proc "<MONAD>" "匹配任何不能分解的对象.")
   (Proc "<LINEAR -patterns->"
         "匹配任何其元素按顺序匹配诸模式的列表, 向量或元组. 例如, " (C "<linear 3 4>") "匹配" (C "(3 4)") ", 它也匹配"
         (C "[3 4]") ".")
   (Proc "<ELEMENT |x|>" "匹配任何是" (C "|x|") "的元素的对象.")
   (Proc "<CONTAINS |pat|>"
         "匹配任何包含一个匹配" (C "|pat|") "的对象的结构."
         (Cb "
!%<block (<oblist contains!-> <oblist>)>

<define contains
  <actor ['y]
    <container
      <eval !'<actor () .y>>>>>

<define container
  <actor [x]
    <when
      [<.x>
       ;\"if the actor x matches
         the matching object
         then we are done\"]
      [<monadic>
       ;\"if the matching object is
         monadic then fail\"
       <fail>]
      [<linear <container .x> {?}>
       ;\"if the first element in the
         matching object contains x
         then we are done\"]
      [<?>
       ;\"else the rest of the matching object
         must contain x\"
       <linear <?> {container .x}>]>>>

!%<end-block>
"))
   (Proc "<REPLACE |x|>"
         "匹配任何对象. 作为一个副作用, 被匹配的对象被替换为" (C "|x|") "的值."
         (Cb "
<prog [y]
  <is?
    <all
      _y
      (<replace a> {replace (b)})>
    (c d e)>>
")
         (Res (Span (C "y") "得到值" (C "(a b)")))
         (P "我们可以定义一个演员" (C "rev") ", 它将其所匹配的任何列表变为该列表的反转.")
         (Cb "
<define rev
  <actor []
    <either
      <empty>
      <linear <?>>
      <declaration [first last]
        <linear :first {?} :last>
        <linear
          <replace .last>
          {rev}
          <replace .first>>>>>>
")
         (P "现在如果求值")
         (Cb "
<_ :c (e f g)>
<_ <rev> .c>
")
         (P "那么" (C "c") "就神秘地具有了值" (C "(g f e)") ", 因为演员" (C "rev") "为了造出反转而毁坏了初始的列表."))
   (Proc "<PRECEDES |x|>"
         "将匹配任何在表达式的全序中先于" (C "|x|") "的表达式. 例如, " (C "<precedes \"c\">") "将匹配" (C "\"a\"") ", 因为"
         (C "\"a\"") "先于" (C "\"c\"") ".")
   (Proc "<FOLLOWS |x|>" "将匹配任何在表达式的全序中后于" (C "|x|") "的表达式.")
   (SSec "4.6.1.2.1.1.1" "列表")
   (Proc "<LIST!-DECOMPOSER -patterns->"
         "匹配其元素匹配" (C "-patterns-") "的列表. 它等价于" (C "(-patterns-)") ".")
   (SSec "4.6.1.2.1.1.2" "向量")
   (Proc "<VECTOR!-DECOMPOSER -patterns->"
         "匹配其元素匹配" (C "-patterns-") "的向量. 它等价于" (C "[-patterns-]") ".")
   (SSec "4.6.1.2.1.1.3" "字符串")
   (Proc "<STRING!-DECOMPOSER -patterns->"
         "匹配其子串匹配" (C "-patterns-") "的字符串."
         (Cb "
<prog [first rest]
  <_
    <string !_first \" \" !_rest>
    \"see the boy\">>
")
         (Res (Span (C "first") "得到值" (C "\"see\""))
              (Span (C "rest") "得到值" (C "\"the boy\"")))
         (Cb "
<prog [root]
  <_ <string !_root \"s\"> \"cats\">>
")
         (Res (Span (C "root") "得到值" (C "\"cat\""))))
   (SSec "4.6.1.2.1.1.4" "图")
   (Proc "<NODE!-DECOMPOSER -properties->"
         "等价于" (C "<ALL !=NODE <HAS -properties->>") ". {译注: 原文此处写作" (C "NODE!-DECOPOSER") ", 应为笔误.}")
   (SSec "4.6.1.2.1.2" "原子")
   (Proc "<ATOM!-DECOMPOSER |s| |o|>"
         "将匹配这样一个原子, 其打印名是字符串" (C "|s|") ", 并且它在名为" (C "|o|") "的oblist上.")
   (SSec "4.6.1.2.1.3" "字和数演员")
   (Proc "<NUMBER>" "匹配一个对象仅当该对象是一个数. 例如, " (C "<number>") "匹配" (C "3") ".")
   (Proc "<LESS |n|>" "匹配任何小于" (C "|n|") "的值的数.")
   (Proc "<LESS= |n|>" "匹配任何小于或等于" (C "|n|") "的值的数.")
   (Proc "<GREATER |n|>" "匹配任何大于" (C "|n|") "的值的数.")
   (Proc "<GREATER= |n|>" "匹配任何大于或等于" (C "|n|") "的值的数.")
   (Proc "<FIELDS -specifications->"
         "匹配任何依次满足每个字段规约的定点数. 一个定点数" (C "x") "满足具有形式" (C "[|bits| |pattern|]")
         "的规约, 仅当由" (C "|bits|") "所定义的" (C "x") "的字节这个数匹配" (C "|pattern|") ". 表达式" (C "<bits |s| |p|>")
         "定义了一个宽" (C "|s|") "位的字节, 它距离字的右端" (C "|p|") "位."
         (P (C "<fields [<bits 3 0> 4] [<bits 1 35> 1]>") "匹配一个低3位为" (C "4") "并且符号位为1的定点数."))
   (SSec "4.6.1.2.1.4" "代数演员")
   (P "提供代数演员的动机在于使得模式导向的代数化简能够容易地完成. 通常并不清楚哪一种化简后的形式最为有用. "
      "使用PLANNER的分层回溯控制结构, 可以将一种形式作为假设来尝试, 然后根据这一经验或许再尝试另一种更合适的形式.")
   (Proc "<!+ -patterns- |rest-of-summands|>"
         "匹配一个这样的和, 每个模式匹配一个加数, 而其余的加数匹配模式" (C "|rest-of-summands|") "."
         (Cb "
<is?
  <!+ a b <?>>
  '<+ c b a>>
")
         (Res "为真.")
         (Cb "
<prog [y z x]
  <is?
    <!+ <all <non c> _z> _y _x>
    '<+ c b a>>>
")
         (Res (Span (C "z") "得到值" (C "b"))
              (Span (C "y") "得到值" (C "c"))
              (Span (C "x") "得到值" (C "a")))
         (Cb "
<prog [y x]
  <is?
    <!+ _y b _x>
    '<+ 1 c b d>>>
")
         (Res (Span (C "y") "得到值" (C "1"))
              (Span (C "x") "得到值" (C "<+ d c>"))))
   (Proc "<SUM-OF |pat| |terms-that-match-pat| |rest-of-summands|>"
         "匹配任何这样的和, 匹配" (C "|pat|") "的那些加数之和又匹配模式" (C "|terms-that-match-pat|")
         ", 而其余的加数匹配模式" (C "|rest-of-summands|") "."
         (Cb "
<prog [y]
  <is?
    <sum-of <!* x <?>> _y <?>>
    '<+ <* 3 x> <* y a>>>>
")
         (Res (Span (C "y") "得到值" (C "<+ <* 3 x>>"))))
   (Proc "<!* -patterns- |rest-of-factors|>"
         "匹配一个这样的因子的积, 每个模式匹配积中的一个因子, 而其余的因子匹配模式" (C "|rest-of-factors|") "."
         (P (C "<is? <!* 5 b c> '<* c b 5>>") "为真.")
         (Cb "
<prog [x y]
  <is?
    <!* <all <number> _x> _y <?>>
    '<* <+ 2 a> 3 a>>>
")
         (Res (Span (C "x") "得到值" (C "3"))
              (Span (C "y") "得到值" (C "<+ 2 a>")))
         (Cb "
<prog [x]
  <is? <!* 3 _x 1> 0>>
")
         (Res (Span (C "x") "得到值" (C "0"))))
   (Proc "<PRODUCT-OF |pat| |factors-that-match-pat| |rest-of-factors|>"
         "匹配任何这样的因子的积, 匹配" (C "|pat|") "的那些因子之积又匹配" (C "|factors-that-match-pat|")
         ", 而其余的因子匹配模式" (C "|rest-of-factors|") "."
         (Cb "
<prog [x y]
  <is?
    <product-of <non <number>> _x _y>
    !'<* a 3 b 5.0>>>
")
         (Res (Span (C "x") "得到值" (C "<* a b>"))
              (Span (C "y") "得到值" (C "<* 3 5.0>"))))
   (Proc "<POWER |base| |exponent|>"
         "匹配一个幂."
         (Cb "
<prog [x y]
  <is? <power _x _y> '<expt y 2>>>
")
         (Res (Span (C "x") "得到值" (C "y"))
              (Span (C "y") "得到值" (C "2")))
         (Cb "
<prog [x y]
  <is? <power _x _y> 0>>
")
         (Res (Span (C "x") "得到值" (C "0"))))
   (Proc "<EXTRACT |pat| |terms-with-pat-extracted| |rest-of-terms|>"
         "匹配一个这样的项之和, 包含一个匹配" (C "|pat|") "的因子的那些项之和匹配" (C "|terms-with-pat-extracted|")
         ", 而其余的项之和匹配模式" (C "|rest-of-terms|") ". 演员" (C "EXTRACT") "归功于W. Bledsoe."
         (Cb "
<is?
  <extract x <!+ 3 a 0> y>
  !'<+ !'<* a x> y !'<* x 3>>>
")
         (Res "为真"))
   (P "Joel Moses发明了使用模式来定义" (C "x") "的二次式这个例子.")
   (Cb "
<define quadratic
  <actor [x a b c]
    <extract
      <power .x 2>
      <all <non 0> <non <contains .x>> <.a>>
      <extract
        .x
        <all <non <contains .x>> <.b>>
        <all <non <contains .x>> <.c>>>>>>
")
   (P "{译注: 原文中" (C "<.a>") "和" (C "<.b>") "所在的两行末尾各多出一个" (C ">") ", 而最后一行末尾少了两个, 应为笔误.}")
   (P "因此如果")
   (Cb "
<prog [[\"special\" a1 b1 c1]]
  <is?
    <quadratic
      y
      <actor [] _a1>
      <actor [] _b1>
      <actor [] _c1>>
    <!+
      a
      <!* 3 y>
      <!* z '<expt y 2> 4>
      <!* c y>>>>
")
   (P "那么")
   (Res (Span (C "a1") "得到值" (C "<* z 4>"))
        (Span (C "b1") "得到值" (C "<+ 3 c>"))
        (Span (C "c1") "得到值" (C "a")))
   (SSec "4.6.1.2.1.5" "定位符")
   (P "{译注: 原文此节只有标题, 没有内容.}")
   (SSec "4.6.1.2.2" "类型")
   (Proc "<OF-TYPE |atom|>"
         "匹配一个对象" (C "|o|") "仅当" (C "<==? <TYPE |o|> |atom|>") ", 即仅当" (C "|o|") "的类型为" (C "|atom|")
         ". 表达式" (C "<OF-TYPE |atom|>") "可以缩写为" (C "!=|atom|") ".")
   (Proc "<AS |pat| |inj|>"
         "匹配一个对象" (C "x") "仅当" (C "x") "具有单射" (C "|inj|") "的值域的类型并且" (C "<RETRACT x>") "匹配模式"
         (C "|pat|") ".")
   (SSec "4.6.1.3" "标识符")
   (Proc "<GIVEN |theta| -bindings->"
         "如果标识符" (C "|theta|") "有一个值, 那么其行为就像" (C "<VALUE |theta| -bindings->") ". 否则的话, "
         (C "<GIVEN |theta| -bindings->") "匹配一个对象" (C "x") "仅当标识符" (C "|theta|") "匹配" (C "x") "."
         (P (C "?|theta|") "是" (C "<GIVEN |theta|>") "的缩写")
         (P (C "!?|theta|") "是" (C "{GIVEN |theta|}") "的缩写"))
   (Proc "<ALTER!-PERSISTENT |theta| -bindings->"
         "匹配任何与标识符" (C "|theta|") "相匹配的表达式" (C "x") ", 并赋予" (C "|theta|") "值" (C "x") "."
         (P (C ":|theta|") "是" (C "<ALTER |theta|>") "的缩写")
         (P (C "!:|theta|") "是" (C "{ALTER |theta|}") "的缩写"))
   (Proc "<ALTER!-TENTATIVE |theta| -bindings->"
         "匹配任何能与标识符" (C "|theta|") "相匹配的表达式" (C "x") ". 标识符" (C "|theta|") "被赋予值" (C "x")
         ". 然而, 如果一个失败回溯到" (C "ALTER!-TENTATIVE") ", 那么" (C "|theta|") "就恢复为它先前的值."
         (P (C "_|theta|") "是" (C "<ALTER!-TENTATIVE |theta|>") "的缩写")
         (P (C "!_|theta|") "是" (C "{ALTER!-TENTATIVE |theta|}") "的缩写"))
   (SSec "4.6.2" "使用演员的例子")
   (P "我们关于使用演员的其余例子来自于在MATCHLESS中给出LISP句法的一个严格定义. 那些对于LISP句法的细节不感兴趣的读者不应阅读"
      (SecRef "4.6.2") ". 以下的文法基本上解释了LISP句法的所有上下文相关的特性. 它规定函数调用必须具有正确数目的参数. 显式的"
      (C "go") "必须有一个它可以去往的标签. 该句法规定某些标识符是自由的而其他的是受绑定的.")
   (Cb "
<define top-function
  <actor []
    <declaration
      [[\"special\" [tags ()] [boundvars ()]]]
      (function <varlist> <form>)>>>
")
   (P "因此, 例如" (C "<top-function>") "匹配" (C "(function () ())") ". 演员" (C "top-function") "引入了模式标识符"
      (C "tags") "和" (C "boundvars") ", 并将它们绑定到" (C "- -") ", 也就是空段.")
   (Cb "
<define varlist
  <actor []
    <star
      <declaration
        [[!=atom curvar]]
        _curvar
        <be <is? _boundvars (.curvar !.boundvars)>>>>>>
")
   (P "演员" (C "varlist") "依次检查每个标识符以确保它是一个原子, 然后将该标识符放入" (C "boundvars") "之中.")
   (Cb "
<define form
  <actor []
    <when
      [<monadic>
       <either <constant> <var>>]
      [(!=atom {?})
       <when
         [(prog {?})
          <progform>]
         [(cond {?})
          <condform>]
         [(setq {?})
          (<?> <var> <form>)]
         [(go {?})
          <goform>]
         [(<has [subr <?>]> {?})
          (<?> {star <form>})]
         [(<has [expr <?>]> {?})
          <exprform>]
         [(<has [fexpr <?>]> {?})
          <?>]
         [(<has [fsubr <?>]> {?})
          <?>]
         [(<has [lsubr <?>]> {?})
          (<?> {star <form>})]
         [(<has [lexpr <?>]> {?})
          (<?> {star <form>})]
         [<?>
          <matching
            [expr ¬\"optional\"]
            <print (.expr undefined)>>]>]
      [((function {?}) {?})
       <function-function>]
      [<?>
       (<form> {star <form>})]>>>
")
   (P "上面的定义是说, 如果一个形式是一个单子 (monad), 那么它必须是一个常量或者一个标识符; 如果它的第一个元素是一个原子, 那么如果它以原子"
      (C "prog") "开头, 那么它就必须是一个" (C "progform") ", 等等; 如果它以" (C "((function ..) .. )") "开头, 那么它必须是一个"
      (C "function-function") "; 否则, 它必须是一个形式后面跟着一个形式的列表.")
   (Cb "
<define constant <actor [] <either t () <number>>>>
")
   (P "仅有的常量是" (C "t") ", " (C "()") "和数.")
   (Cb "
<define var
  <actor !=atom []
    <either
      <element .boundvars>
      <unbound>>>>
")
   (P "一个标识符要么在" (C "boundvars") "之中, 要么未被绑定.")
   (Cb "
<define condform
  <actor [] (cond {dagger ({star <form>})})>>

<define progform
  <actor []
    <declaration
      [[\"special\"
        [tags .tags]
        [localtags ()]
        [boundvars .boundvars]]]
      (prog
        <varlist>
        {all
          <collect-tags>
          <be <is? _tags (!.localtags !.tags)>>
          <star <either !=atom <form>>>})>>>
")
   (P "在进入" (C "progform") "时, " (C "tags") "和" (C "boundvars") "被重新绑定到它们先前的值. " (C "prog") "的"
      (C "prog") "标识符被放入" (C "boundvars") "之中, " (C "prog") "中的标签由" (C "collect-tags") "放入" (C "tags")
      "之中, 并且检查" (C "prog") "的体以判断它是否是良形的.")
   (Cb "
<define collect-tags
  <actor []
    <star
      <either
        <declaration
          [[!=atom curtag]
           [\"special\" localtags]]
          _curtag
          <be <is?
                _localtags
                (.curtag !.localtags)>>
          <when [<element .localtags>
                 <error \"multiple defined tag\">]>>
        <?>>>>>

<define exprform
  <actor []
    <declaration
      [args functionvar]
      (<has [expr (function _functionvar {?})]>
       {all <star <form>> _args})
      <be <==? <length .functionvar> <length .args>>>>>>
")
   (P "{译注: 在" (C "collect-tags") "的定义中, 原文将结束" (C "when") "和" (C "declaration") "的两个" (C ">")
      "放在了最后的" (C "<?>") "之后, 应为笔误.}")
   (P "一个" (C "exprform") "是对于一个" (C "expr") "的具有正确数目的参数的调用. 注意在紧靠演员" (C "exprform") "的内部, 标识符"
      (C "args") "和" (C "functionvar") "被重新绑定但仍保持未赋值.")
   (Cb "
<define goform
  <actor []
    (go
      <when
        [!=atom
         <either
           <element .tags>
           <print (.curtag undefined tag)>>]
        [<form>]>)>>
")
   (P "一个" (C "goform") "要么是一个去往某个必须在" (C ".tags") "之中的标签的显式" (C "go") "调用, 要么是一个计算出来的"
      (C "go") ".")
   (Cb "
<define function-function
  <actor []
    <declaration
      [args functionvar]
      (<declaration
         [[\"special\" [boundvars (.boundvars)]]]
         (function
           <all <varlist> _functionvar>
           <form>)>
       {all <star <form>> _args})
      <be <==? <length .functionvar> <length .args>>>>>>
")
   (P "{译注: 原文最后一行写作" (C "<be <==? <length .functionvar .args>>>>>>") ", 应为笔误, 此处依照" (C "exprform")
      "的定义改正.}")
   (P "在一个" (C "function-function") "之中, 函数的受绑定标识符必须添加到" (C "boundvars") "之中, 并且这个"
      (C "function-function") "必须具有适当数目的参数.")
   (P "上面的句法可以很容易地在若干方向上加以扩展. 例如, 我们可以很容易地修改它, 使得它接受类型声明并进行类型检查. "
      "MATCHLESS的句法可以很容易地在MATCHLESS中定义.")
   (Sec "4.7" "MUMBLE")
   (P (SecRef "4.7") "在逻辑上与本报告的其余部分完全分离. 为了理解本文的其余部分, 没有必要阅读这一节.")
   (P "我们感兴趣的是探索在机器上实现PLANNER这样的系统的良好方式. 一种方式是将系统嵌入到LISP或PL-1这样的语言之中. "
      "嵌入的问题在于宿主语言对于调用序列和保存临时量有其自己的约定. 这些约定可能与正在实现的系统不相容. "
      "另一种方法是尝试发展一种形式系统, 它足够灵活, 能够适应更高层次的系统的约定, 但仍然足够高效, 以至于将其用作实现语言是可行的. "
      "MATCHLESS的应用式子语言似乎大致处于恰当的层次, 其限制在于数据在运行时不再具有与之关联的类型. "
      "因此, 所有的类型信息都必须能够在编译时处理. 一般的类型定义形式系统仍然保留, 尽管这些定义必须在编译时处理.")
   (Sec "4.8" "编辑器")
   (Proc "<EDIT |x|>"
         "使得能够编辑结构" (C "|x|") ". 编辑器维护一个特殊的标识符" (C "CURSOR!-EDIT")
         ", 它代表编辑器在结构之中的位置. 一个命令可以用其名字的首字母来缩写. 编辑器利用结构修改命令的暂时版本, "
         "使得一系列编辑的结果能够通过回溯来撤销. Gregory Phister提出了一些建议并实现了一个编辑器.")
   (Proc "<BENEATH |cursor|>" "是" (C "|cursor|") "之下的表达式, 或者如果没有的话, 是" (C "<>") ".")
   (Proc "<CONTAINS |cursor|>" "是包含" (C "|cursor|") "的结构, 或者如果没有的话, 是" (C "<>") ".")
   (Proc "<ARC |cursor|>"
         "是这样的指示符, 在" (C "<CONTAINS |cursor|>") "之中可于其下找到" (C "<BENEATH |cursor|>") "; 或者如果"
         (C "<CONTAINS |cursor|>") "是" (C "<>") "的话, 是" (C "<>") ". 也就是说, 如果" (C "<CONTAINS |cursor|>") "不是"
         (C "<>") ", 那么"
         (Cb "
<get
  <contains |cursor|>
  <arc |cursor|>>
")
         (P "就是" (C "<beneath |cursor|>") "."))
   (Proc "<GO |n| |cursor|>"
         "如果" (C "|n|") "为正, 将" (C "|cursor|") "向右移动" (C "|n|") "个位置; 如果" (C "|n|") "为负, 向左移动" (C "|n|")
         "个位置.")
   (Proc "<WALK |n| |cursor|>" "使" (C "|cursor|") "沿着树游走" (C "|n|") "个位置.")
   (Proc "<UP |n| |cursor|>" "从" (C "|cursor|") "上升" (C "|n|") "层结构.")
   (Proc "<DOWN |n| |cursor|>"
         "从" (C "|cursor|") "下降" (C "|n|") "层结构. 如果" (C "|n|") "为正, 光标向右下移动, 否则向左下移动.")
   (Proc "<SEARCH |pattern| |n| |cursor|>"
         "搜索匹配" (C "|pattern|") "的对象的第" (C "|n|") "次出现. 如果" (C "|n|") "为正, 向右搜索, 否则向左搜索.")
   (Proc "<FIND |pattern| |n| |cursor|>" "将只在" (C "|cursor|") "之下的对象中进行搜索.")
   (Proc "<REPLACE |pattern| |x| |n| |cursor|>"
         "将匹配" (C "|pattern|") "的对象的" (C "|n|") "次出现替换为" (C "|x|") "的值. 如果" (C "|n|")
         "为正, 向右搜索, 否则向左搜索.")
   (Proc "<CHANGE |pattern| |x| |n| |cursor|>"
         "在" (C "|cursor|") "之下的结构上, 将匹配" (C "|pattern|") "的对象的" (C "|n|") "次出现改为" (C "|x|") "的值.")
   (Proc "<INSERT -expressions- |cursor|>" "将" (C "-expressions-") "插入到结构之中.")
   (Proc "<KILL |n| |cursor|>" "删除光标之下的表达式以及其后的" (C "<- |n| 1>") "个表达式.")))
