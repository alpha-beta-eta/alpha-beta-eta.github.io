#lang racket
(provide planner_p10)
(require "planner_defs.rkt")
;(Evals ("code" "result") ...)
(define-syntax-rule (Evals (code result ...) ...)
  (Indent (Table (Tr (Td (C code)) (Td result ...)) ...)))
;figures, drawn in the coordinates of the scans
(define (scaled width height k dx dy . svg*)
  (diagram
   width height
   `(g ((transform ,(format "scale(~a) translate(~a ~a)" k dx dy))
        (stroke-width "1.6"))
       . ,svg*)))
(define (:c x y str) (:code x y str #:size 21))
(define (num x) (n2s (/ (round (* 10.0 x)) 10)))
;the head of an arrow pointing to (x, y) in the direction (dx, dy)
(define (:chev x y dx dy [size 12])
  (define a (atan dy dx))
  (define (end b)
    (format "~a ~a" (num (- x (* size (cos (+ a b))))) (num (- y (* size (sin (+ a b)))))))
  (:path (format "M ~a L ~a ~a L ~a" (end 0.5) (num x) (num y) (end -0.5))))
;a smooth curve through the points, with a head at the end
;and at the points whose indices are in at
(define (:curve #:head? [head? #t] #:at [at '()] . pt*)
  (define v (list->vector pt*))
  (define n (vector-length v))
  (define (p i) (vector-ref v (max 0 (min (- n 1) i))))
  (define (mix a b c)
    (list (+ (car a) (/ (- (car c) (car b)) 6)) (+ (cadr a) (/ (- (cadr c) (cadr b)) 6))))
  (define (show a) (format "~a ~a" (num (car a)) (num (cadr a))))
  (define d
    (string-append
     "M " (show (p 0))
     (string-append*
      (for/list ((i (in-range (- n 1))))
        (format " C ~a, ~a, ~a"
                (show (mix (p i) (p (- i 1)) (p (+ i 1))))
                (show (mix (p (+ i 1)) (p (+ i 2)) (p i)))
                (show (p (+ i 1))))))))
  (define e (p (- n 1)))
  (define q (mix e e (p (- n 2))))
  `(g () ,(:path d)
      ,@(if head?
            (list (:chev (car e) (cadr e) (- (car e) (car q)) (- (cadr e) (cadr q))))
            '())
      ,@(map (lambda (i)
               (define a (p (- i 1)))
               (define b (p i))
               (define c (p (+ i 1)))
               (:chev (car b) (cadr b) (- (car c) (car a)) (- (cadr c) (cadr a))))
             at)))
;a double arrow, bent towards the control point (cx, cy) when it is given
(define (:double x1 y1 x2 y2 [cx (/ (+ x1 x2) 2)] [cy (/ (+ y1 y2) 2)])
  (define (normal ax ay bx by)
    (define l (sqrt (+ (sqr (- bx ax)) (sqr (- by ay)))))
    (list (/ (* 3.5 (- ay by)) l) (/ (* 3.5 (- bx ax)) l)))
  (define n1 (normal x1 y1 cx cy))
  (define nc (normal x1 y1 x2 y2))
  (define n2 (normal cx cy x2 y2))
  (define l (sqrt (+ (sqr (- x2 cx)) (sqr (- y2 cy)))))
  ;the lines stop a little before the tip
  (define tx (- x2 (* 5 (/ (- x2 cx) l))))
  (define ty (- y2 (* 5 (/ (- y2 cy) l))))
  (define (side s)
    (:path (format "M ~a ~a Q ~a ~a, ~a ~a"
                   (num (+ x1 (* s (car n1)))) (num (+ y1 (* s (cadr n1))))
                   (num (+ cx (* s (car nc)))) (num (+ cy (* s (cadr nc))))
                   (num (+ tx (* s (car n2)))) (num (+ ty (* s (cadr n2)))))))
  `(g () ,(side 1) ,(side -1) ,(:chev x2 y2 (- x2 cx) (- y2 cy) 17)))
;an activation: the upper cell is the pointer to code, the lower one the value
(define (:act x y w h1 h2 [value ""])
  `(g () ,(:rect x y w (+ h1 h2))
      ,(:seg x (+ y h1) (+ x w) (+ y h1))
      ,(:code (+ x (/ w 2)) (+ y h1 (/ h2 2)) value #:anchor "middle" #:size 21)))
;the bindings of x, y and z below an activation
(define (:bindings x y w h . value*)
  (define m (+ x (/ w 2)))
  `(g () ,(:rect x y w (* 3 h))
      ,(:seg m y m (+ y (* 3 h)))
      ,@(append*
         (for/list ((i (in-naturals)) (name '("x" "y" "z")) (value value*))
           (define y0 (+ y (* i h)))
           (list (if (= i 0) "" (:seg x y0 (+ x w) y0))
                 (:code (+ x (/ w 4)) (+ y0 (/ h 2)) name #:anchor "middle" #:size 21)
                 (:code (+ x (* 3 (/ w 4))) (+ y0 (/ h 2)) value #:anchor "middle" #:size 21))))))
;the theorem that appears in each snapshot; y* are the seven heights
(define (:theorem x . y*)
  `(g ()
      ,@(map (lambda (dx y str) (:c (+ x dx) y str))
             '(0 40 0 0 0 0)
             y*
             '("<CONSEQUENT [x y z]" "[SUBSET ?x ?z]" "<UNIQUE>"
               "<GOAL [SUBSET ?x ?y]>" "<GOAL [SUBSET .y ?z]>" "<ASSERT [SUBSET .x .z]>>"))))
(define fig:states
  (Fig
   (diagram
    600 510
    (:circ 290 185 #:r 180)
    (:label 290 105 "全局数据库" #:size 18)
    (:code 290 225 "[NOT [INVADE HITLER ENGLAND]]" #:anchor "middle")
    (:seg 212 347 201 389)
    (:seg 201 389 148 426)
    (:seg 148 426 143 438)
    (:dot 148 426 #:r 4)
    (:label 138 420 "状态S2" #:anchor "end")
    (:seg 201 389 237 434)
    (:seg 237 434 252 482)
    (:seg 252 482 258 495)
    (:dot 237 434 #:r 4)
    (:label 245 417 "状态S1" #:anchor "start")
    (:code 250 437 "<ERASE [NOT [INVADE HITLER ENGLAND]]>")
    (:code 262 463 "<ASSERT [INVADE HITLER ENGLAND]>")
    (:code 272 489 "<ASSERT [CRAZY HITLER]>"))
   (Q "假如Hitler当初入侵英国, 那他就是疯了")))
(define fig:snapshot1
  (Fig
   (scaled
    577 405 0.62 -115 -260
    ;goal
    (:act 234 273 82 27 26)
    (:curve '(285 288) '(510 285) '(742 290))
    (:c 750 292 "<GOAL [SUBSET a c]>")
    ;data base
    (:rect 742 325 300 575)
    (:label 892 358 "数据库" #:size 20)
    (:seg 742 391 1042 391 #:dashed? #t)
    (:theorem 750 430 485 538 594 648 704)
    (:c 770 757 "[SUBSET a b]")
    (:c 770 805 "[SUBSET a d]")
    (:c 770 857 "[SUBSET b c]")
    ;theorem
    (:act 232 381 82 28 25)
    (:bindings 232 434 82 41 "A" "-" "C")
    (:double 275 381 275 328)
    (:curve '(288 394) '(550 404) '(742 428))
    ;unique
    (:act 135 613 82 28 28 "TRUE")
    (:double 212 613 230 559)
    (:curve '(197 628) '(440 556) '(640 519) '(738 531))
    ;goal
    (:act 324 615 82 28 28)
    (:double 332 615 312 559)
    (:curve '(378 630) '(560 596) '(660 586) '(740 592)))
   "快照1"))
(define fig:snapshot2
  (Fig
   (scaled
    628 650 0.62 -190 -105
   (:squeeze
    '((291 330 16) (514 562 30) (932 977 30) (1190 1270 26))
    ;goal
    (:act 205 115 71 24 22)
    (:curve '(258 127) '(600 120) '(922 128))
    (:c 938 126 "<GOAL [SUBSET a c]>")
    ;data base
    (:rect 930 140 373 488)
    (:label 1078 151 "数据库" #:size 17)
    (:seg 930 164 1303 164 #:dashed? #t)
    (:theorem 938 178 222 265 314 360 405)
    (:c 962 531 "[SUBSET a b]")
    (:c 962 570 "[SUBSET a d]")
    (:c 962 603 "[SUBSET b c]")
    ;first activation of the theorem
    (:act 205 198 71 23 23)
    (:bindings 205 244 71 34 "a" "d" "c")
    (:double 239 198 239 162)
    (:curve '(260 209) '(530 175) '(800 158) '(922 173))
    (:act 220 384 71 23 23 "TRUE")
    (:double 256 384 256 347)
    (:curve '(280 394) '(500 285) '(700 258) '(918 263))
    (:act 330 384 184 24 32 "[SUBSET a d]")
    (:double 418 384 287 337)
    (:curve '(423 395) '(560 322) '(720 299) '(921 308))
    (:act 562 384 71 23 23 "FAIL")
    (:double 596 384 287 293)
    (:seg 562 394 524 394 #:dashed? #t)
    (:chev 516 394 -1 0)
    (:curve '(610 396) '(780 364) '(925 360))
    ;second activation
    (:act 654 451 71 24 25 "FAIL")
    (:bindings 654 500 71 34.7 "d" "-" "c")
    (:double 690 451 642 415)
    (:curve '(697 467) '(760 430) '(840 320) '(920 190))
    (:act 635 640 71 22 23 "TRUE")
    (:double 671 640 671 604)
    (:curve #:at '(3 4) '(674 653) '(760 600) '(810 500) '(842 413) '(870 330) '(917 276))
    (:act 745 640 71 22 23 "FAIL")
    (:double 788 640 733 588)
    (:curve #:at '(1 2) '(797 655) '(850 600) '(878 505) '(893 400) '(929 320))
    ;third activation
    (:act 745 720 71 23 24 "FAIL")
    (:bindings 745 767 71 34.3 "d" "-" "-")
    (:double 780 720 780 686)
    (:curve #:head? #f #:at '(2) '(805 736) '(870 710) '(900 660) '(905 610))
    (:curve '(817 857) '(865 770) '(862 660) '(810 585) '(726 551))
    (:act 763 907 71 22 23 "TRUE")
    (:double 798 907 798 870)
    (:curve #:head? #f #:at '(4) '(810 917) '(880 800) '(924 660) '(895 510) '(858 430) '(850 388))
    (:act 861 907 71 22 23 "FAIL")
    (:double 907 905 822 820)
    (:curve #:head? #f #:at '(3) '(912 922) '(905 790) '(864 670) '(859 620) '(862 572))
    ;fourth activation
    (:act 861 988 71 23 23 "FAIL")
    (:bindings 861 1034 71 34.3 "d" "-" "")
    (:double 896 988 896 954)
    (:curve #:at '(3 5) '(900 1001) '(987 880) '(960 740) '(914 636) '(905 610) '(879 574) '(830 480) '(806 330) '(908 182))
    (:curve '(915 1127) '(962 1050) '(965 870) '(915 815) '(820 808))
    (:act 977 988 70 23 24 "FAIL")
    (:double 977 1010 932 1010)
    (:curve '(1030 1001) '(1180 850) '(1278 480) '(1245 285) '(1068 263))))
   "快照2"))
(define fig:snapshot3
  (Fig
   (scaled
    622 330 0.535 -140 -255
   (:squeeze
    '((325 378 30) (553 608 32) (785 839 32) (1016 1053 24) (1055 1085 20))
    ;goal
    (:act 150 263 175 28 41 "[SUBSET a c]")
    (:curve '(290 276) '(650 274) '(1087 293))
    (:c 1097 296 "<GOAL [SUBSET a c]>")
    ;data base
    (:rect 1053 311 330 552)
    (:label 1213 325 "数据库" #:size 19)
    (:seg 1053 339 1383 339 #:dashed? #t)
    (:theorem 1097 353 402 458 515 572 624)
    (:c 1122 673 "[SUBSET a b]")
    (:c 1122 722 "[SUBSET a d]")
    (:c 1122 778 "[SUBSET b c]")
    (:c 1122 835 "[SUBSET a c]")
    ;theorem
    (:act 150 370 175 28 41 "[SUBSET a c]")
    (:bindings 150 439 175 41 "a" "b" "c")
    (:double 237 370 237 334)
    (:curve '(286 379) '(480 323) '(740 322) '(1085 348))
    ;unique
    (:act 150 603 175 27 40 "TRUE")
    (:double 280 603 280 564)
    (:curve '(293 609) '(560 484) '(780 437) '(1085 456))
    ;the three steps
    (:act 378 604 175 28 40 "[SUBSET a b]")
    (:double 473 604 348 505 428 544)
    (:curve '(508 612) '(720 524) '(900 486) '(1087 510))
    (:act 608 604 177 28 40 "[SUBSET b c]")
    (:double 695 604 357 420 575 480)
    (:curve '(709 618) '(840 560) '(960 541) '(1085 563))
    (:act 839 604 177 28 40 "[SUBSET a c]")
    (:double 934 604 436 414 810 435)
    (:curve '(974 625) '(1030 616) '(1089 619))
    (:seg 608 632 562 632 #:dashed? #t)
    (:chev 554 632 -1 0)
    (:seg 839 632 794 632 #:dashed? #t)
    (:chev 786 632 -1 0)))
   "快照3"))
(define planner_p10
  (list
   (SSec "5.2.2" "控制原语")
   (Proc "<SWITCH |new-state-path| |expression|>"
         "使用" (C "|new-state-path|") "从数据库进行检索, 对" (C "|expression|") "求值. "
         "在任意给定的时刻, PLANNER表达式都是在某个状态路径中被求值的. 一个顶层进程以主数据库作为其状态开始. "
         "它可以使用函数" (C "SWITCH") "切换到一个局部状态. 使用函数" (C "STATEPROG")
         "可以创建局部状态的树结构. 状态可以设想为对于数据库的变更的一个线性列表. "
         "因此, 可以同时考虑世界的数个互不相容的状态. 尽管局部状态的树结构可以设想为变更的一个线性列表, "
         "但它实际上是以更高效的方式实现的, 使得断言的检索时间本质上独立于局部状态的大小和数目. "
         "数据库中的断言带有标签, 指明它们处于哪些状态之中.")
   (Proc "<STATE>"
         "返回一个新的局部状态作为其值.")
   (Proc "<PRIMARY>"
         "是系统的主状态.")
   (Proc "<UPDATE |state1| |state2|>"
         "将" (C "|state1|") "更新到" (C "|state2|") "之中. 如果缺少第二个参数, 那么就假定是全局数据库.")
   (Proc "<GATE |x|>"
         "是" (C "|x|") "的值, 除非" (C "|x|") "简单地失败了, 在那种情况下它是" (C "<>") ". 表达式"
         (C "&|x|") "是" (C "<GATE |x|>") "的缩写."
         (Cb "
!%<block (<oblist gate!-> <oblist>)>
<define gate
  <function out ['x]
    <failpoint [] <>
      [message activation?]
      <cond
        [<not <or .message .activation?>>
         ;\"neither the message nor activation are on\"
         <.out <>>
         ;\"exit gate with false\"]>>
    <eval .x>
    ;\"the value of gate is the value of .x unless
      the evaluation of x fails\">>
!%<end-block>
")
         (P "{译注: 原文的最后一个注释漏掉了结尾的引号.}")
         (Evals
          ("<cond [¬\"else\" <fail>]>" "失败, 消息为" (C "<>") ".")
          ("<cond [<fail> 3] [¬\"else\" 7]>" "失败.")
          ("<cond [&<fail> 3] [¬\"else\" 7]>" "求值为" (C "7") ".")
          ("<cond [<> 3]>" "求值为" (C "<>") ".")
          ("<cond [<> 3] [¬\"else\" 4]>" "求值为" (C "4") ".")
          ("<cond [¬\"else\" <fail>] [¬\"else\" 5]>" "失败.")
          ("<cond [&¬\"else\" <fail>] [¬\"else\" 5]>" "求值为" (C "5") ".")))
   (Proc "<TEMPROG +checker+ +activation-name+ [-declarations-] -body->"
         "类似于函数" (C "PROG") ", 只是在函数" (C "TEMPROG") "的作用域之内所做的所有断言和擦除, 在函数"
         (C "TEMPROG") "返回时都会被撤销. 函数" (C "TEMPROG") "对于处理假设性的情况是有用的. 设我们想要用数学归纳来确立"
         (C "[all x [p x]]") "."
         (Cb "
<goal [p 0]>
;\"first try to prove [p 0]\"
<temprog [k <arbitrary <integer>>]
  ;\"let k be an arbitrary integer\"
  <assert [p .k]>
  ;\"assert that p holds for k\"
  <goal [p !'<+ .k 1>]>
  ;\"try to prove that p holds for k+1\">
"))
   (Proc "<SWITCH |state-path| |expression|>"
         "导致" (C "|expression|") "以" (C "|state-path|") "作为其当前的局部状态路径而被求值. " (C "PATH!-STATE")
         "的值是当前的状态路径. 局部状态对于处理反事实条件句, 以及对于同时操纵世界的互不一致的状态, 都是有用的. "
         "断言只影响这样的状态, 即对断言进行求值时所处的状态路径的第一个元素. 以下给标识符" (C "s1")
         "赋的值是一个局部状态路径, 在其中Hitler入侵了英国."
         (Cb "
<switch
  <_ :s1 [<state> !.path!-state]>
  <assert [invade Hitler England]>>
")
         (P "我们进一步假设Hitler是疯的. 这可以通过在" (C "s1") "之内进行断言, 并将结果赋给" (C "s2") "来表达:")
         (Cb "
<switch
  <_ :s2 [<state> !.s1]>
  <assert [crazy Hitler]>>
")
         (P "现在如果我们问Hitler在状态路径" (C "s1") "中是不是疯的, 回答是他不疯; 但在状态路径" (C "s2") "中他是疯的.")
         (Evals
          ("<switch .s1 <current [crazy Hitler]>>" "失败")
          ("<switch .s2 <current [crazy Hitler]>>" "为真")
          ("<switch .s2 <current [invade Hitler England]>>" "为真")
          ("<switch [<1 .s2>] <current [invade Hitler England]>>" "失败")
          ("<switch [<1 .s2>] <current [crazy Hitler]>>" "为真")
          ("<switch [<2 .s2> <1 .s2>] <current [crazy Hitler]>>" "为真"))
         (P "擦除影响的是对其进行求值时所处的状态路径的第一个局部状态. 在"
            (Cb "<switch .s1 <erase [invade Hitler England]>>")
            "之后我们有")
         (Evals
          ("<switch .s1 <current [invade Hitler England]>>" "失败")
          ("<switch .s2 <current [invade Hitler England]>>" "失败")))
   fig:states
   (P "如果我们知道一个形式为" (C "[or |x| |y|]") "的公式为真, 并且我们想要确立一个形式为" (C "|g|")
      "的目标, 那么我们可以写:")
   (Cb "
<PROG []
  <TEMPROG []
    <ASSERT |x|>
    <GOAL |g|>>
  <TEMPROG []
    <ASSERT y>
    <GOAL |g|>>
  <ASSERT |g|>>
")
   (P "以上形式的析取消去常常在" (C "y") "具有形式" (C "[NOT |x|]") "时使用. 形式为" (C "[or |x| |y|]")
      "的目标可以如下确立:")
   (Cb "
<PROG []
  <TEMPROG []
    <ASSERT [NOT |x|]>
    <GOAL y>>
  <ASSERT <CLAUSE [] |x| |y|>>>
")
   (SSec "5.2.2.1" "失败原语")
   (Proc "<UNIQUE>"
         "在当前目标于所有当前活跃的目标之中不唯一时失败.")
   (Proc "<UNIQUE <|p| -args-> |place|>"
         "在带有参数" (C "-args-") "的过程" (C "|p|") "于所有在" (C "|place|") "中活跃的过程之中不唯一时失败. "
         (C "|place|") "可以是一个进程, 也可以是" (C "[BETWEEN |name1| |name2|]") ", 在后一种情况下只检查"
         (C "|name1|") "和" (C "|name2|") "之间的过程.")
   (Proc "<RETRY |activation|>"
         "导致失败退回到" (C "|activation|") ", 它的作用域必须包含对" (C "RETRY")
         "的这个调用. 执行从被命名的块的开头恢复."
         (Cb "
<prog here [a]
  <_ _a 3>
  <prog there []
    <cond
      [<is? 4 .a>
       <.here .a>
       ;\"exit .here with .a\"]>
    <_ :a 4>
    <retry .there>>>
")
         (P "求值为" (C "4") "."))
   (SSec "5.2.2.2" "定局原语")
   (Proc "<FINALIZE +activation-name+>"
         "导致在块" (C "+activation-name+") "中已经采取的所有动作被定局, 然后返回" (C "+activation-name+")
         "的值. 因此, " (C "<<FINALIZE +activation-name+> -values->") "将把在" (C "+activation-name+")
         "的作用域之中已经采取的所有动作定局, 然后带着" (C "-values-") "退出" (C "+activation-name+")
         ". 已经定局的动作在失败回退时不会被撤销. 对于那些在失败时不应该自动复原的动作, 定局可以用来节省存储. "
         "例如, 机器人对于给定任务的思考常常分为两个阶段: 一个计划阶段和一个行动阶段. 在PLANNER中, "
         "典型的做法是让计划阶段返回一个" (C "PROCEDURE") "作为其值, 而它将在行动阶段中执行. 记录了"
         (Q "现实世界") "中所发生事件的断言, 应该在行动阶段中随着事件的发生而被定局.")
   (SSec "5.2.2.3" "重复原语")
   (Proc "
<FOR
  +checker+ +activation-name+ [-declarations-]
  [-for-specifications-
   [¬\"CURRENT\" |pattern| |state-path|]]
  -body->
"
         "是PLANNER的for语句. 对于数据库中每个匹配" (C "|pattern|") "的断言, " (C "-body-")
         "都会被执行. 例如, 以下的语句将" (C "brick1") "上的所有砖块都放进蓝色的盒子里."
         (Cb "
<for
  [[<brick> x]]
  [[¬\"current\" [on-top-of _x brick1]]]
  <pick-up .x>
  <place-in <' [blue box]>>>
"))
   (Proc "
<PERSIST
  +checker+ +activation-name+ [-declarations-]
  [[¬\"INITIAL\" -initial-action-]
   [¬\"TEST\" |test| -test-action-]
   [¬\"LIST\" |item| condition]
   [¬\"STEP\" -step-action-]
   [¬\"FINAL\" -final-]]
  -body->
"
         "其中" (C "+activation-name+") "和" (C "+checker+") "是可选的, 它等价于以下表达式:"
         (Cb "
<PROG +checker+ +activation-name+
  [-declarations-
   [COLLECTED ()]]
  ;\"initialize COLLECTED to []\"
  <FAILPOINT
    [MESSAGE ACTIVATION]
    <COND
      [<NOT? <OR? .MESSAGE .ACTIVATION>>
       -final-
       <.+activation-name+ .COLLECTED>
       ;\"exit .+activation-name+ with .collected\"]>>
  -body-
  <COND
    [|test|
     -test-action-
     <.+activation-name+ .COLLECTED>
     ;\"exit .+activation-name+ with .collected\"]>
  <COND
    [|condition|
     ;\"if the condition is met then add item
       to the end of COLLECTED\"
     <_ :COLLECTED (!.COLLECTED item)>]>
  -step-action-
  <FAIL>
  ;\"generate a simple failure\">
")
         (P "{译注: 原文的第一个注释漏掉了结尾的引号.}")
         (P (Q "box1中的所有积木都是绿色的吗?") "翻译为")
         (Cb "
<persist b1 [[<block> b]]
  [[¬\"final\" <.b1 t> ;\"exit .b1 with t\"]]
  <goal [in _b box1]>
  ;\"find a block in box1\"
  <cond
    [&<goal [green .b]>
     ;\"if the block is green then
       continue with the loop\"]
    [¬\"else\"
     <fail <> .b1>
     ;\"otherwise generate a failure out of
       the persist loop\"]>>
"))
   (Proc "
<FIND
  +activation-name+
  [-declarations-]
  [[¬\"QUANTITY\" |quantity|]
   [¬\"LESS\" |lower-bound| -fewer-]
   [¬\"GREATER\" |upper-bound| -more-]]
  |item|
  -body->
"
         "根据" (C "|body|") "构造由" (C "|lower|") "到" (C "|upper|") "个" (C "|item|")
         "构成的一个列表. {译注: 原文的" (C "¬\"QUANTITY\"") "漏掉了结尾的引号, " (C "-more-")
         "之后多出了一个竖线. 下面代码中的" (C "-less-") "应该就是这里的" (C "-fewer-")
         ".} 原语函数" (C "FIND") "等价于以下表达式:"
         (Cb "
<STRAIGHTEN
  <PROG +activation-name+
    [-declarations- [NUMBER 0] [COLLECTED ()]]
    <failpoint [] <>
      [M A]
      <COND
        [<NOT? <OR? .M .A>>
         <COND
           [<NOT? <IS? |quantity| ¬\"ALL\">>
            <FAIL>]>
         ;\"if the quantity sought is not all
           then backtrack\"
         <COND
           [<IS? <LESS |lower-bound|> .NUMBER>
            -less-]>
         <.+activation-name+ .COLLECTED>
         ;\"return with the items collected\"]>>
    -body-
    <_ :COLLECTED (!.COLLECTED |item|)>
    <INC!-PERSISTENT NUMBER>
    <COND
      [<IS? |quantity| .NUMBER>
       <.+activation-name+ .COLLECTED>
       ;\"if have found the quantity
         desired then return them\"]>
    <COND
      [<IS? <GREATER |upper-bound|> .NUMBER>
       -more-]>
    <FAIL>>>
")
         (P (Q "找出三个含有绿色积木的盒子.") "翻译为:")
         (Cb "
<find [[<box> x] [<block> b]] [[¬\"QUANTITY\" 3]] .x
  <goal [box _x]>
  <goal [contains .x _b]>
  <goal [green .b]>>
"))
   (SSec "5.2.2.4" "多进程原语")
   (P "在更复杂的情形之中, 我们发现能够拥有不止一个PLANNER进程是方便的.")
   (Proc "<FAIL |message| |place| |function|>"
         "产生一个带有" (C "|message|") "的失败, 它去往" (C "|place|") ", 位置是执行最后一次离开"
         (C "|place|") "的地方. 如果调用" (C "FAIL") "的进程之后带着参数被恢复, 那么它一开始就将"
         (C "|function|") "应用于这些参数.")
   (Proc "
<EXHAUST
  +checker+ +activation-name+ [-declarations-]
  [[¬\"INITIAL\" -initial-action-]
   [¬\"TEST\" |test| -test-action-]
   [¬\"ACTION\" -action-]
   [¬\"LIST\" |item| |condition|]
   [¬\"STEP\" -step-action-]
   [¬\"FINAL\" |final|]]
  -body->
"
         "尝试在每次" (C "-action-") "成功求值时都执行一次" (C "-body-") ". 每次执行了体之后, 函数"
         (C "EXHAUST") "都会向动作发送一个简单失败, 以查看它是否还有任何其他选择. " (C "EXHAUST")
         "循环非常类似于上面所定义的" (C "PERSIST") "循环. 这两种循环都由失败机制驱动. 主要的差别在于, 执行"
         (C "PERSIST") "循环的体的效果不会被保留, 因为在体能够再次执行之前, 失败必须传播穿过它. 而在"
         (C "EXHAUST") "循环中, 为动作创建了一个单独的进程, 于是执行体的效果就可以得到保留. 函数"
         (C "EXHAUST") "等价于以下表达式:"
         (Cb "
<PROG +checker+ +activation-name+
  [[COLLECTED ()]
   [<proc>
    [ACTION-PROCESS <PROCESS ,ACTION-FUNCTION>]
    [VAL-PROC <.ACTION-PROCESS <PROCESS>>]]]
  ;\"declare COLLECTED to be initialized to []\"
  ;\"ACTION-PROCESS is the name of the
    process which is to be exhausted by failure\"
  ;\"start the PLANNER process .ACTION-PROCESS in
    which the action is executed with the name of this process
    as an argument so that it can later resume this process\"
  ;\"we expect one value to be returned
    which we shall call VAL-PROC\"
  <REPEAT []
    <COND
      [<IS? EXHAUSTED .VAL-PROC>
       -final-
       <.b .COLLECTED>
       ;\"exit .b with .collected\"]
      [|test|
       -test-action-
       ;\"if the test is met
         then execute the test-action\"
       <.b .COLLECTED>]>
    -body-
    <COND
      [|condition|
       <_ :COLLECTED (!.COLLECTED |item|)>]>
    ;\"if the condition is met then add the item to the end
      of the list of collected items\"
    <FAIL
      <>
      .ACTION-PROCESS
      <FUNCTION [Y] <_ :VAL-PROC .Y>>>
    ;\"suspend execution of the current process
      and begin failing from the point within the action process
      where execution last left off\">>
")
         (P "定义以下函数是为了让我们能够启动动作进程的求值.")
         (Cb "
<DEFINE ACTION-FUNCTION
  [FUNCTION [[<proc> MAIN]]
    <FAILING? [<?> <.MAIN EXHAUSTED>]>
    ;\"when the action finally is exhausted
      resume the process .MAIN with the value EXHAUSTED and
      terminate the action process\"
    -action-
    <.MAIN SUCCESS>
    ;\"resume the main process with the value SUCCESS\"]>
")
         (P "设我们想要使用可能的反例来反驳一个命题" (C ".p") ". 此外, 我们想要在找到每个反例的时候就并行地处理它.")
         (Cb "
<exhaust disprove [c]
  <goal [likely-counter-example _c .p]>
  ¬|<cond
      [&<goal .c>
       <<temporize .disprove>
        ¬\"found-counter-example\">]>>
")
         (P "{译注: 原文的尖括号不配对, 此处参照" (C "<<FINALIZE +activation-name+> -values->") "的形式改正.}"))
   (Sec "5.3" "PLANNER中的子句")
   (P "我们想要探索使用PLANNER来控制一个基于归结的演绎系统的潜力. 既然一个给定的公式是否为定理这个问题是不可判定的, "
      "使用归结的一阶量词演算的完备证明过程在一般情况下必然是相当低效的. 事实上, 一阶量词演算的任何统一的证明过程, "
      "对于几乎所有的证明都可以得到加速, 加速的幅度可以是任意的递归函数. 关于完备证明过程必然低效的这个结果应该予以加强. "
      "为了在这个问题上取得任何实质性的进展, 必须发展新的理论工具. 归结作为一种问题求解技术的重要性, "
      "并不在于它看起来是已知最快的一阶逻辑的统一证明过程这一事实. 相反, 归结提供了处理析取和实例化的逻辑的一种技术. "
      "在尝试证明一个定理的计算之中, 大部分的指引必须由领域相关的过程来提供. 我们将引入新的演员来匹配子句:")
   (Proc "<CLAUSE -patterns- |rest-of-disjuncts|>"
         "匹配一个子句, 仅当它有匹配" (C "-patterns-") "的析取项, 并且其余的析取项匹配模式"
         (C "|rest-of-disjuncts|") "."
         (Cb "
<prog [y]
  <_
    <clause [subset a :y]>
    <clause [x] [subset ?x b]>>>
")
         (P (C "y") "得到值" (C "b") ", " (C "x") "得到值" (C "a") "."))
   (Proc "<CLAUSE-OF |pat| |disjuncts-that-match-pat| |rest-of-disjuncts|>"
         "匹配这样的子句, 由其中匹配" (C "|pat|") "的析取项构成的子句进而匹配模式" (C "|disjuncts-that-match-pat|")
         ", 并且由其余的析取项构成的子句匹配" (C "|rest-of-disjuncts|") ".")
   (P "以下函数用于操纵子句.")
   (Proc "<CLAUSE [-declarations-] -disjuncts->"
         "返回一个子句的副本, 其中的变量已被声明.")
   (Proc "<VARIABLES |clause|>"
         "返回子句中的变量.")
   (Proc "<INSTANTIATE |clause|>"
         "返回子句的一个副本, 其中所有的变量都已用适当类型的唯一常量实例化.")
   (Proc "<RESOLVE -clause-specifications->"
         "将子句说明所代表的子句归结在一起, 产生一个子句, 作为函数" (C "resolve")
         "的值返回. 一个子句说明是子句中将被合一的那个文字.")
   (Proc "
<FOR-RESOLVENT
  +checker+ +activation-name+ [-declarations-]
  [[¬\"CLAUSES\" -clause-specifications-]
   [¬\"RESOLVENT\" |resolvent|]
   -for-loop-specifications-]
  -body->
"
         "对满足子句说明的子句进行归结, 以产生匹配模式" (C "resolvent")
         "的子句, 并尝试对于每个这样的归结结果都执行一次for语句的体.")
   (P "在推导出空子句之前, PLANNER有可能就已经没有东西可以求值了. 可以调用一个完备的证明过程来尝试完成证明. "
      "如果在其运行过程中, 这个完备的过程产生了一个匹配某个定理的前件的子句, 那么就可以再次调用PLANNER. "
      "这个完备的过程可以与PLANNER并行运行. 因此, 使用PLANNER我们可以实现一个完备的证明过程. 关键在于, 在PLANNER中实现任何"
      (Q "合理") "的证明过程都应该是容易的. 然而, 我们不应该依赖一个统一的证明过程来为我们解决问题.")
   (Sec "5.4" "一个简单的例子")
   (SSec "5.4.1" "使用一个后件定理")
   (P "设我们知道" (C* "[subset a b]" "[subset a d]" "[subset b c]") "以及"
      (Cb "
[all
  [function <boole> [[<set> x] [<set> y] [<set> z]]
    [implies
      [and [subset ?x ?y] [subset ?y ?z]]
      [subset ?x ?z]]]]
")
      "为真. 我们怎样才能让PLANNER证明" (C "[subset a c]") "成立呢? 我们会给系统以下定理.")
   (P "给定:")
   (Cb "
[subset a b]
[subset a d]
[subset b c]

<assert
  <define backward
    <consequent [[<set> x y z]] [subset ?x ?z]
      <unique>
      ;\"the current goal must be unique\"
      <goal [subset ?x ?y]
            [¬\"use\" ¬\"current\" backward <?>]>
      <goal [subset .y ?z]
            [¬\"use\" ¬\"current\" backward]>
      <assert [subset .x .z] [¬\"try\" <?>]>>>>
")
   (P "现在如果我们要求PLANNER对" (C "<goal [subset a c]>") "求值, 那么我们就得到以下行动记录:")
   (Cb "
<goal [subset a c]>
  <current [subset a c]>
  fail
  <achieve [subset a c]>
  enter backward
  x becomes a
  z becomes c
  <unique>
  <goal [subset a ?y]>
    <current [subset a ?y]>
node 1,9
  y becomes d
  <goal [subset d c]>
    <current [subset d c]>
    fail
    <achieve [subset d c]>
    enter backward
    x becomes d
    z becomes c
    <unique>
    <goal [subset d ?y]>
      <current [subset d ?y]>
      fail
      <achieve [subset d ?y]>
      enter backward
      x becomes d
      z becomes ?y
      <unique>
      fail
    fail
node 1,9  ;note that this node appears above
  y becomes b
  <goal [subset b c]>
    <current [subset b c]>
  <assert [subset a c]>
  succeed
")
   (P "在求值之后, 数据库包含:")
   (Cb "
[subset a b]
[subset a d]
[subset b c]
[subset a c]
")
   (P "换言之, PLANNER所做的第一件事情是寻找一个它能够激活以处理这个目标的定理. 它找到了" (C "backward") ", 并将"
      (C "x") "绑定到" (C "a") ", 将" (C "z") "绑定到" (C "c") ". 然后它使" (C "[subset a ?y]")
      "成为一个子目标, 并推荐首先使用" (C "backward") "来尝试达成这个子目标. 系统注意到" (C "y") "可能是"
      (C "d") ", 于是它将" (C "y") "绑定到" (C "d") ". 接着, " (C "[subset d c]")
      "成为一个子目标, 并推荐只使用" (C "backward") "来尝试达成它. 因此, " (C "backward") "被递归地调用, "
      (C "x") "绑定到" (C "d") ", 而" (C "z") "绑定到" (C "c") ". 子目标" (C "[subset d ?y]")
      "得以建立, 导致" (C "backward") "再次被递归地调用, 其中" (C "x") "绑定到" (C "d") ", 而" (C "z")
      "则被确定为与" (C "y") "的旧值最终所成为的东西相同, 不论那是什么. 但是现在系统发现自己遇到了麻烦, 因为新的子目标"
      (C "[subset d ?y]") "与一个它已经在处理的子目标是相同的. 于是它断定, 从一开始就不该尝试去证明"
      (C "[subset d c]") ". 因此, " (C "y") "被绑定到" (C "b") "而不是" (C "d") ". 现在系统设立了子目标"
      (C "[subset b c]") ", 它立即得以确立. 我们使用以上的例子只是为了展示语言的规则在一个平凡的情形之中是如何运作的. "
      "如果我们真的有兴趣在PLANNER中证明关于集合的格的定理, 那么我们会构造一个有限的格作为模型, 并用它来指引我们寻找证明.")
   fig:snapshot1
   fig:snapshot2
   fig:snapshot3
   (P "{译注: 这三幅插图 (原题为SNAPSHOT NO. 1至3) 在原文中位于" (SecRef "5.4") "的标题之前. 图中双线箭头从一个活动指向调用它的活动, "
      "单线箭头从一个活动指向它所执行的代码, 每个活动的第二格是其值. 快照1中的"
      (C* "A" "C") "即" (C* "a" "c") ", 原图如此; 快照3的顶层目标原图写作" (C "<[GOAL SUBSET a c]>") ", "
      "断言写作" (C "<ASSERT [SUBSET .x z]>>") ", 应为笔误.}")
   (SSec "5.4.2" "使用一个前件定理")
   (P "设我们只给PLANNER以下定理.")
   (P "给定:")
   (Cb "
[subset a b]
[subset c d]

<assert
  <define forward-right
    <antecedent [[<set> x y z]] [subset _y _z]
      <goal [subset ?x .y]>
      <assert [subset .x .z]
              [¬\"try\" forward-right forward-left]>>>>

<assert
  <define forward-left
    <antecedent [[<set> x y z]] [subset _x _y]
      <goal [subset .y ?z]>
      <assert [subset .x .z]
              [¬\"try\" forward-right forward-left]>>>>
")
   (P "{译注: " (C "forward-left") "中的目标原文写作" (C "[subset ?y .z]") ", 应为笔误.}")
   (P "现在如果要求PLANNER对" (C "<assert [subset b c] [¬\"try\" <?>]>") "求值, 我们得到以下行动记录:")
   (Cb "
<assert [subset b c]>
  <draw [subset b c]>
  enter forward-right
  y becomes b
  z becomes c
  <goal [subset ?x b]>
    <current [subset ?x b]>
  x becomes a
  <assert [subset a c]>
    <draw [subset a c]>
    enter forward-right
    y becomes a
    z becomes c
    <goal [subset ?x a]>
      <current [subset ?x a]>
      fail
    enter forward-left
    x becomes a
    y becomes c
    <goal [subset c ?z]>
      <proved [subset c ?z]>
    z becomes d
    <assert [subset a d]>
      <draw [subset a d]>
      enter forward-right
      y becomes a
      z becomes d
      <goal [subset ?x a]>
        <current [subset ?x a]>
        fail
      enter forward-left
      x becomes a
      y becomes d
      <goal [subset d ?z]>
        <current [subset d ?z]>
        fail
      fail
    succeed
")
   (P "{译注: 第一次进入" (C "forward-left") "之后的" (C "y becomes c") ", 原文写作" (C "z becomes c") ", 应为笔误.}")
   (P "在求值之后, 数据库包含:")
   (Cb "
[subset a b]
[subset c d]
[subset a d]
[subset b c]
[subset a c]
")
   (P "PLANNER中的定理可以用与普通定理大致相同的方式来证明. 例如, 设我们有以下两个定理:")
   (Cb "
<assert
  <define th4
    <consequent [[<set> a c]] [subset ?a ?c]
      <goal [set ?a]>
      <temprog [[<object> [x <arbitrary <object>>]]]
        <assert [element .x .a] <?>>
        <goal [element .x ?c]>>
      <assert [subset .a .c] <?>>>>>
")
   (P "函数" (C "ARBITRARY") "产生一个具有其参数的类型的唯一符号. 在进入函数" (C "TEMPROG") "时, 标识符" (C "x")
      "被绑定到一个新创建的符号. 以上的定理是以下公式的一个构造性类似物:")
   (Cb "
[all
  [function <boole> [[<set> a] [<set> c]]
    [implies
      [all
        [function <boole> [[<object> x]]
          [implies [element ?x ?a] [element ?x ?c]]]]
      [subset ?a ?c]]]]
")
   (P "朝相反的方向, 我们有")
   (Cb "
<assert
  <define th4-5
    <antecedent [[<set> a b]] [subset a b]
      <assert
        <antecedent [[<element> x]] [element ?x ?a]
          <assert [element ?x ?b] <?>>
          a>>>>>

<assert
  <define th4-6
    <antecedent [[<set> a b]] [subset a b]
      <assert
        <consequent [[<element> x]] [element ?x ?b]
          <goal [element ?x ?a]>
          b>>>>>

<assert
  <define th3
    <consequent [[<object> x] [<set> r s]] [element ?x ?s]
      <goal [element ?x ?r]>
      <goal [subset ?r ?s]>
      <assert [element .x .s] <?>>>>>
")
   (P "以上的定理是以下公式的一个构造性类似物:")
   (Cb "
[all
  [function <boole> [[<object> x] [<set> s]]
    [implies
      [some
        [function <boole> [[<set> r]]
          [and [element ?x ?r] [subset ?r ?s]]]]
      [element ?x ?s]]]]
")
   (P "{译注: 在本节带有" (C "[all ...") "的前两个公式之中, 原文都有一个方括号放错了位置.}")
   (P "从" (C "th3") "和" (C "th4") "我们可以证明以下定理: {译注: 原文此处写作" (C "th3") "和" (C "th3") ", 应为笔误.}")
   (Cb "
<consequent [[<set> a b c]] [subset ?a ?c]
  <goal [subset ?a ?b]>
  <goal [subset .b ?c]>
  <assert [subset .a .c] <?>>>
")
   (P "以上的定理是以下公式的一个构造性类似物:")
   (Cb "
[all
  [function <boole> [[<set> a] [<set> b] [<set> c]]
    [implies
      [and [subset ?a ?b] [subset ?b ?c]]
      [subset ?a ?c]]]]
")
   (P "我们常常将一个定理的陈述简单地当作这个定理的证明的缩写.")
   (P "我们想要从基于归结的演绎系统的角度来考察前面的问题. 演员" (C "CLAUSE")
      "匹配子句. 它利用了析取是交换的和结合的这一事实. 我们有:")
   (Cb "
1. <clause [[<set> a b] [<object> x]]
     [not [subset ?a ?b]]
     [not [element ?x ?a]]
     [element ?x ?b]>

2. <clause [[<set> a b]]
     [element [element-of-difference ?a ?b] ?a]
     [subset ?a ?b]>

3. <clause [[<set> a b]]
     [not [element [element-of-difference ?a ?b] ?b]]
     [subset ?a ?b]>

<assert
  <define necessary
    <antecedent
      [literal1 literal2]
      <clause <all [subset {?}] _literal1> <?>>
      <_
        <clause <all [not [subset {?}]] _literal2> <?>>
        <clause [[<set> a b] [<object> x]]
          [not [subset .a .b]]
          [not [element ?x .a]]
          [element ?x .b]>>
      <assert <resolve .literal1 .literal2>>>>>
")
   (P "以上的定理说的是, 我们应该从子句中消除谓词" (C "subset") "的所有正实例. 它是" (C "theorem1")
      "的一个特殊情形, 已经被部分地编译了.")
   (Cb "
<assert
  <define sufficient
    <antecedent
      [[<set> a b] literal1]
      <clause <all [not [subset _a _b]] _literal1> <?>>
      <prog [literal2]
        <_
          <clause <all [subset {?}] _literal2> <?>>
          <clause [[<set> a b]]
            [subset .a .b]
            [element [element-of-difference .a .b] .a]>>
        <assert <resolve .literal1 .literal2>>>
      <prog [literal2]
        <_
          <clause <all [subset {?}] _literal2> <?>>
          <clause [[<set> a b]]
            [subset .a .b]
            [not [element [element-of-difference .a .b] .b]]>>
        <assert <resolve .literal1 .literal2>>>>>>
")
   (P "以上的定理说的是, 我们应该从子句中消除谓词" (C "subset") "的所有负实例.")
   (SSec "5.4.3" "使用归结")
   (P "我们将假定, 归结例程会在互相矛盾的子句对产生时自动检测到它们. 定理"
      (C "[implies [and [subset a b] [subset b c]] [subset a c]]") "可以如下证明:")
   (Cb "
<prog []
  <temprog [[<set>
             [a <arbitrary <set>>]
             [b <arbitrary <set>>]
             [c <arbitrary <set>>]]]
    <assert <clause [] [subset .a .b]> [¬\"try\" <?>]>
    <assert <clause [] [subset .b .c]> [¬\"try\" <?>]>
    <assert <clause [] [not [subset .a .c]]> [¬\"try\" <?>]>
    <goal <clause>>>
  <assert
    <clause [[<set> x y z]]
      [not [subset ?x ?y]]
      [not [subset ?y ?z]]
      [subset ?x ?z]>>>
")
   (P "证明为:")
   (CTable
    #:attr* '((style "margin: auto; border-spacing: 1em 0.3em"))
    (Row "4." (C "<clause [] [subset a b]>") "")
    (Row "5." (C "<clause [[<set> x]] [not [element ?x a]] [element ?x b]>") "由1和4")
    (Row "6." (C "<clause [] [subset b c]>") "")
    (Row "7." (C "<clause [[<set> x]] [not [element ?x b]] [element ?x c]>") "由1和6")
    (Row "8." (C "<clause [] [not [subset a c]]>") "")
    (Row "9." (C "<clause [] [element [element-of-difference a c] a]>") "由8和2")
    (Row "10." (C "<clause [] [not [element [element-of-difference a c] c]]>") "由8和3")
    (Row "11." (C "<clause [] [not [element [element-of-difference a c] b]]>") "由10和7")
    (Row "12." (C "<clause [] [element [element-of-difference a c] b]>") "由9和5")
    (Row "13." (C "<clause []>") "由12和11"))
   (P "{译注: 原文第10步写作" (C "[element [element-of-difference a c] b]") ", 第11步写作"
      (C "[not [element [element-of-difference a c] c]]") ", 第12步写作"
      (C "[not [element [element-of-difference a c] b]]") ", 第13步写作由12和10. 这三个子句错了位, 与所注明的归结来源不符, "
      "此处已改正.}")
   (Sec "5.5" "关于PLANNER的迷思")
   (SSec "5.5.1" "后件定理只用于反向推进")
   (P "我们想要给出一个例子来表明, PLANNER在执行定理时所定义的计算树不一定对应于正在考察的直觉性的解空间的树. "
      "我们使用的例子是农夫, 山羊, 卷心菜和狼的问题. 我们与Jeff Rulifson一起得出了以下的解答. "
      "问题开始的时候, 农夫在一条小河的岸边, 有一条船, 一只狼, 一只山羊和卷心菜. 农夫想要用船将它们全都运到河对岸. "
      "除了农夫之外, 船只能再容纳其中之一. 如果农夫不在场干预, 那么狼就会吃掉山羊, 而山羊就会吃掉卷心菜. "
      "农夫怎样才能将它们全都运过河呢? 我们以对" (C "<goal [from t t t t]>")
      "求值开始, 它的意思是设立一个目标, 从所有四个对象都在岸的同一侧的局面走出一步.")
   (Cb "
<assert
  <define make-move
    <consequent make [wolf goat cabbage farmer]
      [from ?wolf ?goat ?cabbage ?farmer]
      <goal [safe .wolf .goat .cabbage .farmer]>
      ;\"make sure the current situation is safe\"
      <cond
        [<and?
           <is? <> .wolf>
           <is? <> .goat>
           <is? <> .cabbage>
           <is? <> .farmer>>
         <.make t>
         ;\"exit .make with t\"]>
      ;\"if they are all safely on the other
        side of the river return t\"
      <cond
        [<current? [looked-at .wolf .goat .cabbage .farmer]>
         <.make <>>
         ;\"exit .make with <>\"]>
      ;\"if we have already looked at this situation
        return <> which is false\"
      <assert [looked-at .wolf .goat .cabbage .farmer]>
      <or
        &<cond
           [<is? .farmer .goat>
            ;\"if the farmer is on the same side as the goat,
              then he can carry the goat with
              him to the other side\"
            <goal [from .wolf <not? .goat> .cabbage <not? .farmer>]>]>
        &<goal [from .wolf .goat .cabbage <not? .farmer>]>
        &<cond
           [<is? .farmer .wolf>
            ;\"similarly if the farmer is on the same side
              as the wolf\"
            <goal [from <not? .wolf> .goat .cabbage <not? .farmer>]>]>
        &<cond
           [<is? .farmer .cabbage>
            <goal [from .wolf .goat <not? .cabbage> <not? .farmer>]>]>>
      ;\"the function OR tries the
        possibilities in order\">>>

<assert
  <define safety-check
    <consequent safety-check [wolf goat cabbage farmer]
      [safe ?wolf ?goat ?cabbage ?farmer]
      <cond
        [<or?
           <and?
             <is? .wolf <not? .farmer>>
             <is? .wolf .goat>>
           <and?
             <is? .goat <not? .farmer>>
             <is? .goat .cabbage>>>
         ;\"the situation is not safe if either
           the wolf is on the opposite side from the farmer
           but on the same side as the goat or
           the goat is on the opposite side from the
           farmer but on the same side as the cabbage\"
         <fail <> .safety-check>]>>>>
")
   (P "{译注: " (C "make-move") "的最后一个注释, 原文漏掉了结尾的引号.}")
   (P "求解的行动记录为:")
   (Cb "
<goal [from t t t t]>
  <goal [from t <> t <>]> goat
    <goal [from t t t t]> goat
    <goal [from t <> t t]> himself
      <goal [from t <> t <>]> himself
      <goal [from <> <> t <>]> wolf
        <goal [from <> t t t]> goat
          <goal [from <> <> t <>]> goat
          <goal [from <> t t <>]> himself
            <goal [from <> t t t]> himself
            <goal [from t t t t]> wolf
          <goal [from <> t <> <>]> cabbage
            <goal [from <> t <> t]> himself
              <goal [from <> <> <> <>]> goat
")
   (P "{译注: 每行末尾的词是农夫这一步所带的东西, " (C "himself") "表示他独自过河.}")
   (P "请注意, 以上的过程有几处毛病. 首先, 问题求解器应该同时正向和反向推进, 既尝试寻找解的充分条件, 也尝试寻找解的必要条件. "
      "这个过程寻找解的方式不是非常聪明. 这些弊病可以用各种方式来医治. 读者或许会发现考虑其中的一些可能性是有启发的.")
   (SSec "5.5.2" "PLANNER只做深度优先搜索")
   (P "PLANNER在一个回溯控制结构之下运行. 因为这种控制结构, 一个进程的执行树看起来像是深度优先的考察. "
      "然而, 通过创建更多的进程, 执行树的集合的生长可以是相当任意的. 作为例子, 我们可以将以上对于农夫, 山羊, "
      "卷心菜和狼的问题的解答转换为广度优先的考察, 只需在定理" (C "MAKE-MOVE") "中并行地而不是顺序地对"
      (C "OR") "的参数求值.")
   (SSec "5.5.3" "使用失败意味着低效的搜索")
   (P "PLANNER中的失败原语是一种转移控制的方法. 这个概念与诸如除以零这样的程序错误没有任何必然的关系. "
      "反证法的证明常常是这样完成的: 当检测到矛盾时, 产生一个失败, 带着像" (Q "happiness")
      "这样的消息退回到一个标号函数. 当这个消息传播回设立反证法的地方时, 它就被捕获了. "
      "这个失败的效果是清除掉在反证法之中产生的所有垃圾. 与此类似, 失败机制常常用作一种总结机制. "
      "在计算过程中的某些点上, 从考察的过程中得出了某些结论. 通过带着总结了所学到的东西的值失败退回, "
      "这些结论可以从用来得出它们的细节之中提取出来. 然后计算就可以以更加干净的状态继续进行. "
      "例如, 在一个国际象棋程序中, 对于可能走法的探索或许会揭示出, 我们的后被牵制在我们的王之前, 有丢后的危险. "
      "大意如此的信息会随着失败传递回来.")
   (SSec "5.5.4" "PLANNER只做它被告知的事情")
   (P "在严格的意义上, PLANNER只做它被告知要做的事情. 原语之中没有内建任何随机的成分或者独立的意识. "
      "然而, 由于这种形式系统面向目标的本质, 要预测一大批PLANNER定理会做什么是非常困难的. "
      "事实上, 可能发生的较为恼人的事情之一是, 某些定理找到了一种并不显然的方式来完成一个平凡的目标. "
      "通常这种情况的发生, 是因为达成这个目标的显然方式的代码里有错误.")))
