#lang racket
(provide planner_p15)
(require "planner_defs.rkt")
;local notation
(define $f_0 (_ $f $0))
(define $f_1 (_ $f $1))
(define $f_i (_ $f $i))
(define $f_n (_ $f $n))
(define $a_1 (_ $a $1))
(define $a_j (_ $a $j))
(define $a_q (_ $a $q))
(define $vdots (Mo "&vellip;"))
;(Call f x1 xn) is (f x1, ..., xn) in the thesis's prefix style
(define (Call f x1 xn)
  (@ (split2 f (&cm x1 $..h xn))))
;the same without commas
(define (Call0 f x1 xn)
  (@ (split2 f x1 $..h xn)))
(define (a^ k)
  (&cm (_^ $a $1 k) $..h (_^ $a $j k)))
(define (Call^ k)
  (Call $f_i (_^ $a $1 k) (_^ $a $j k)))
(define a*
  (&cm $a_1 $..h $a_j))
(define PLx (@ (split2 (Tt "P-length") $x)))
(define $sn^k (&i* $s (^ $n $k)))
(define (Expo f x*)
  (Indent (P (apply Cx (string-append "(" f " x y) = (I") (append x* (list " y)"))))))
;no line break inside towers of exponents
(define (NoWrap x)
  (Span #:attr* '((style "white-space: nowrap")) x))
;svg helpers
(define (:node x y)
  (:circ x y #:r 4))
(define (:edge x1 y1 x2 y2)
  (define d (sqrt (+ (sqr (- x2 x1)) (sqr (- y2 y1)))))
  (define ux (/ (- x2 x1) d))
  (define uy (/ (- y2 y1) d))
  (define (r2 x) (/ (round (* 100.0 x)) 100.0))
  (:seg (r2 (+ x1 (* 4 ux))) (r2 (+ y1 (* 4 uy)))
        (r2 (- x2 (* 6 ux))) (r2 (- y2 (* 6 uy)))
        #:arrow? #t))
(define (:ellipse x y rx ry)
  `(ellipse ((cx ,(n2s x)) (cy ,(n2s y)) (rx ,(n2s rx)) (ry ,(n2s ry)) (fill "none"))))
(define program-schemata-diagram
  (diagram
   460 430
   (:math 90 20 (_ $R $1))
   (:math 170 20 (_ $R $2))
   (:math 310 20 (_ $R $k))
   (:seg 192 20 290 20 #:dashed? #t)
   (:rect 70 35 40 40)
   (:rect 150 35 40 40)
   (:rect 290 35 40 40)
   (:seg 190 55 290 55 #:dashed? #t)
   (:math 200 98 #:w 400 $k "个寄存器, 每个可以存放一个不超过" $n "的整数")
   (:circ 200 250 #:r 100)
   (:node 160 210)
   (:node 240 210)
   (:node 160 290)
   (:node 240 290)
   (:edge 160 210 240 210)
   (:edge 160 210 240 290)
   (:edge 240 290 240 210)
   (:edge 240 210 160 290)
   (:math 315 250 #:w 120 #:anchor "start" $s "条语句")
   (:math 200 385 #:w 400 "至多有" $sn^k "个状态")))
;the upper half shared by the figures for recursive and backtrack schemata
(define (stack-and-registers)
  (list
   (:label 20 15 "寄存器的栈" #:anchor "start")
   (:rect 20 30 40 40)
   (:rect 20 70 40 40)
   (:rect 20 110 40 40)
   (:rect 20 150 40 40)
   (:seg 20 190 20 240 #:dashed? #t)
   (:seg 60 190 60 240 #:dashed? #t)
   (:math 255 105 #:w 160 $k "个寄存器")
   (:math 155 135 (_ $R $1))
   (:math 235 135 (_ $R $2))
   (:math 355 135 (_ $R $k))
   (:rect 135 150 40 40)
   (:rect 215 150 40 40)
   (:rect 335 150 40 40)
   (:seg 255 150 335 150 #:dashed? #t)
   (:seg 255 190 335 190 #:dashed? #t)
   (:math 20 270 #:w 400 #:anchor "start" "每个寄存器可以存放一个不超过" $n "的整数")
   (:ellipse 200 375 130 75)
   (:math 345 375 #:w 100 #:anchor "start" $s "条语句")))
(define J-body
  (&i* $sn^k (^ $n $sn^k)))
(define recursive-schemata-diagram
  (apply
   diagram
   460 500
   (append
    (stack-and-registers)
    (list
     (:node 160 335)
     (:node 240 335)
     (:node 200 375)
     (:node 160 415)
     (:node 240 415)
     (:edge 160 335 240 335)
     (:edge 160 335 160 415)
     (:edge 160 415 240 415)
     (:edge 240 415 240 335)
     (:edge 200 375 240 335)
     (:math 200 475 #:w 400 #:h 34 "至多有" J-body "个状态")))))
(define backtrack-schemata-diagram
  (apply
   diagram
   460 500
   (append
    (stack-and-registers)
    (list
     (:node 160 335)
     (:node 240 335)
     (:node 200 375)
     (:node 160 415)
     (:node 240 415)
     (:edge 160 335 160 415)
     (:edge 200 375 160 335)
     (:edge 200 375 240 335)
     (:edge 200 375 240 415)
     (:edge 240 335 240 415)
     (:edge 240 415 160 415)
     (:path "M 245 335 A 8 8 0 1 0 239 327" #:arrow? #t)
     (:math 200 475 #:w 440 #:h 34
            "至多有" (^ $J $J) "个状态, 其中" (&= $J J-body))))))
;the tree searched by g
(define s1 (Sup "1"))
(define s2 (Sup "2"))
(define s3 (Sup "3"))
(define s4 (Sup "4"))
;terms in the figure, without the background of code
(define (Fx . x*)
  (apply Span #:attr* '((style "font-family: monospace")) x*))
(define ((edge r) x1 y1 x2 y2)
  (define d (sqrt (+ (sqr (- x2 x1)) (sqr (- y2 y1)))))
  (define dx (* r (/ (- x2 x1) d)))
  (define dy (* r (/ (- y2 y1) d)))
  (:seg (+ x1 dx) (+ y1 dy) (- x2 dx) (- y2 dy) #:arrow? #t))
;an edge leading to no node: an arrow followed by a dashed line
(define ((stub r) x1 y1 x2 y2 x3 y3)
  (define d (sqrt (+ (sqr (- x2 x1)) (sqr (- y2 y1)))))
  `(g ()
      ,(:seg (+ x1 (* r (/ (- x2 x1) d))) (+ y1 (* r (/ (- y2 y1) d))) x2 y2 #:arrow? #t)
      ,(:seg x2 y2 x3 y3 #:dashed? #t)))
(define searched-tree
  (let* ((r 12) (e (edge r)) (s (stub r))
         (p* '((1 190 40) (2 162 128) (3 320 112) (4 134 216) (5 292 200) (6 450 184)
               (7 106 304) (8 264 288) (9 422 272) (10 580 256) (11 78 392) (12 236 376)
               (13 394 360)))
         (X (lambda (i) (cadr (assv i p*))))
         (Y (lambda (i) (caddr (assv i p*)))))
    (define (L i j)
      (list (e (X i) (Y i) (X j) (Y j))
            (:math (- (/ (+ (X i) (X j)) 2) 12) (/ (+ (Y i) (Y j)) 2) #:w 20 $L)))
    (define (R i j)
      (list (e (X i) (Y i) (X j) (Y j))
            (:math (+ (/ (+ (X i) (X j)) 2) 6) (- (/ (+ (Y i) (Y j)) 2) 13) #:w 20 $R)))
    (define (R-end i)
      (define x (X i))
      (define y (Y i))
      (list (s x y (+ x 80) (+ y 36.5) (+ x 125) (+ y 57))
            (:math (+ x 54) (+ y 10) #:w 20 $R)))
    (define (name i . x*)
      (:math (+ (X i) 12) (- (Y i) 20) #:w 120 #:anchor "start" #:size 13 (apply Fx x*)))
    (apply
     diagram #:scale 0.87 710 480
     `(,(:label 165 14 "输入")
       ,@(append*
          (for/list ((p p*))
            (list (:circ (cadr p) (caddr p) #:r r)
                  (:label (cadr p) (caddr p) (number->string (car p)) #:size 13))))
       ,@(append* (map L '(1 2 4 7) '(2 4 7 11)))
       ,@(append* (map R '(1 3 6 2 5 4 8 7) '(3 6 10 5 9 8 13 12)))
       ,@(append* (map R-end '(10 9 13 12 11)))
       ,(s 78 392 57 458 52 474)
       ,(:math 54 424 #:w 20 $L)
       ,(name 1 "x") ,(name 2 "(L x)") ,(name 3 "(R x)")
       ,(name 4 "(L" s2 " x)") ,(name 5 "(R (L x))") ,(name 6 "(R" s2 " x)")
       ,(name 7 "(L" s3 " x)") ,(name 8 "(R (L" s2 " x))") ,(name 9 "(R" s2 " (L x))")
       ,(name 10 "(R" s3 " x)") ,(name 11 "(L" s4 " x)") ,(name 12 "(R (L" s3 " x))")
       ,(name 13 "(R" s2 " (L" s2 " x))")))))
(define planner_p15
  (list
   (SSec "8.1.1.2" "带计数器的图式")
   (P "我们想要呈现另一个例子, 它是一个可以由递归图式计算, 却不能由任何程序图式计算的函数. 像单实例定理的证明中那样定义"
      (Cx "(F" (Sup "n") " x)") ". 因而" (Cx "((F" (Sup "n+1") ") x) = (F (F" (Sup "n") " x))")
      ". 设我们相继计算" (C "(F x)") ", " (C "(F (F x))") "等等. 在我们对于某个整数" $i "相继计算量"
      (Cx "(F" (Sup "i") " x)") "的时候, 我们将维持一个累计的计数, 即对于小于" $i "的" $j ", "
      (Cx "(P (F" (Sup "j") " x))") "为真的次数减去对于小于" $i "的" $j ", "
      (Cx "(P (F" (Sup "j") " x))") "为假的次数. 如果这个计数曾经变为负的, 那么我们将返回" (C "false")
      "作为函数" (C "(zero x)") "的值, 否则的话函数" (C "(zero x)") "将会永远运行下去.")
   (P (B "猜想 [程序图式的计数猜想].") " 下面定义的递归图式" (C "zero") "不图式等价于任何程序图式.")
   (Cb "
(zero x) =
  (repeat a ()
    (if (P x)
        then
          (x <- (positive (F x)))
          (if x
              then
                (again a)
              else
                (return false))
        else
          (return false))
  end)
")
   (P "图式" (C "zero") "使用图式" (C "positive") ", 以" (C "positive") "的递归深度来记住计数.")
   (Cb "
(positive x) =
  (repeat a ()
    (if (P x)
        then
          (x <- (positive (F x)))
          (if x
              then
                (again a)
              else
                (return false))
        else
          (return (F x)))
  end)
")
   (P "{译注: 原文以上两个图式的括号不配对, 此处按缩进改正.}")
   (P "使用循环消除的技术, 我们可以将上面的函数转换为纯粹的递归图式. 我们将定义一个等价于" (C "zero") "的图式"
      (C "zero1") ", 以及一个等价于" (C "positive") "的图式" (C "positive1") ".")
   (Cb "
(zero1 x) =
  (if (P x)
      then
        (if (positive1 (F x))
            then
              (zero1 (positive1 (F x)))
            else
              false)
      else
        false)

(positive1 x) =
  (if (P x)
      then
        (if (positive1 (F x))
            then
              (positive1 (positive1 (F x)))
            else
              false)
      else
        (F x))
")
   (P "{译注: 原文" (C "zero1") "中条件" (C "(positive1 (F x))") "之后多了一个右括号.}")
   (P "图式" (C "zero") "的行动记录树是")
   (Cb "
(if (P (F¬0 x))
    then
      (if (P (F¬1 x))
          then
            (if (P (F¬2 x))
                then
                  ...
                else
                  (if (P (F¬3 x))
                      then
                        ...
                      else
                        (if (P (F¬4 x))
                            then
                              ...
                            else
                              false)))
          else
            (if (P (F¬2 x))
                then
                  (if (P (F¬3 x))
                      then
                        ...
                      else
                        (if (P (F¬4 x))
                            then
                              ...
                            else
                              ...))
                else
                  false))
    else
      false)
")
   (P "{译注: 原文第一处" (C "F¬4") "写作" (C "f¬4") "; 后一半中的三处" (C "...")
      "在原文中是空白, 并缺少相应的右括号.}")
   (P "然而, 如果我们给程序图式一个计数器, 那么它就可以解决这个问题. 我们假设有函数" (C* "+" "-") "和" (C "zero?")
      ", 它们分别做加法, 做减法和测试是否为零. 以下程序图式图式等价于函数" (C "zero") ":")
   (Cb "
(zero1 x) = (block (n) (return (zero2 x)))

(zero2 x) =
  (repeat ()
    (if (P x)
        then
          (x <- (F x))
          (n <- n + 1)
        else
          (if (zero? n) then (return false))
          (x <- (F x))
          (n <- n-1)))
")
   (P "{译注: 原文" (C "else") "分支中漏掉了" (C "(x <- (F x))") ", 如此则" (C "x")
      "一旦使" (C "P") "为假就不再前进, 计数必然降到零而返回" (C "false") ", 与" (C "zero")
      "不等价. 另外, " (C "n") "的初值应该理解为" $0 ", 下同.}")
   (P "通过允许递归图式使用一个计数器, 我们可以构造出一个不等价于任何普通递归图式的函数" (C "reczero") ". 函数" (C "reczero")
      "计数的是沿着" (C "L") "-" (C "R") "树的底部具有性质" (C "P") "的节点的数目减去不具有性质" (C "P")
      "的节点的数目. 如果计数曾经变为负的, 那么该函数返回值" (C "false") ". 我们假定参数是从左到右求值的.")
   (P (B "猜想 [递归图式的计数猜想].") " 下面定义的(带计数器的)图式" (C "reczero") "不等价于任何普通的递归图式.")
   (Cb "
(reczero x) = (block (n) (return (reczero1 x)))

(reczero1 x) =
  (if (BOTTOM? x)
      then
        (if (P x)
            then
              (n <- n+1)
              true
            else
              (if (zero? n) then (return false))
              (n <- n-1)
              true)
      else
        (if (not (reczero1 (L x))) then (return false))
        (if (not (reczero1 (R x))) then (return false))
        (return true))
")
   (P (C "reczero") "不等价于任何递归图式的原因, 非常类似于没有递归图式能够并行地搜索" (C "L") "-" (C "R")
      "树的各个分支的原因. 如果一个递归图式等价于" (C "reczero") ", 那么它就受到约束, 必须以本质上与" (C "reczero")
      "搜索这棵树相同的顺序来搜索这棵树. 否则的话, 就可以使它在一个" (C "reczero")
      "收敛的解释之上陷入无限循环. 我们猜想, 受到这种约束的递归图式只有有限数目的状态可以用来尝试维持计数. "
      "这个递归图式不能成功, 其原因与我们猜想没有程序图式等价于上面定义的函数" (C "zero") "的原因相同.")
   (P (B "猜想.") " 以下函数不图式等价于任何纯粹图式的递归方程组. 函数" (C "even") "应该测试一棵" (C "L") "-" (C "R")
      "树的底部节点之中使谓词" (C "P") "为真的数目是否与使谓词" (C "P") "为假的数目相同. 图式" (C "even") "与图式"
      (C "reczero") "在一个关键的方面有所不同, 即" (C "even")
      "总是在得出任何结论之前查看所有的底部节点. 因而, 试图模仿图式" (C "even")
      "的递归图式有大得多的回旋余地. 我们猜想没有递归图式能够拥有足够多的内部状态以等价于下面定义的函数" (C "even") ".")
   (Cb "
(even x) =
  (block (n)
    (even1 x)
    (return (zero? n)))

(even1 x) =
  (if (BOTTOM? x)
      then
        (if (P x)
            then
              (n <- n+1)
              x
            else
              (n <- n-1)
              x)
      else
        (even1 (L x))
        (even1 (R x)))
")
   (P "{译注: 原文" (C "even1") "的最后两行写作" (C "(even (L x))") "和" (C "(even (R x))")
      ", 应为笔误, 否则每次递归都会绑定一个新的" (C "n") "; 第一个" (C "x") "之后还多了一个右括号.}")
   (SSec "8.1.1.3" "并行图式")
   (P "我们引入定界符" (Q (C "|(")) "和" (Q (C ")")) "来界定要并行计算的量. 每当一个进程执行像" (C "|(x)")
      "这样的表达式, 它就分裂为两个进程. 一个进程执行" (C "x") ", 而另一个进程试图继续正常的执行. 例如, 在表达式"
      (C "|(2+3)*(4*5)") "中, 积" (C "4*5") "与和" (C "2+3") "并行地计算. 因而, 表达式"
      (C "(block |(return x) (return y))") "被定义为" (C "x") "或者" (C "y")
      "的值, 取决于在某个特定但未指明的并行计算之中哪一个先求值完成. 进程可以通过锁来协调它们的行动. 任何表达式"
      (C "x") "都可以由" (C "(lock x)") "锁上, 前提是该表达式尚未被锁上. 如果" (C "x") "已经锁上了, 那么任何执行"
      (C "(lock x)") "的进程都将被阻塞, 直到" (C "x") "由原语" (C "(unlock x)") "解锁. 然而, 进程可以执行"
      (C "(locked? x)") ", 如果" (C "x") "是锁上的, 它将返回" (C "true") ", 但是如果" (C "x")
      "是未锁的, 它将锁上" (C "x") ". 由" (Q (C "|(")) "和" (Q (C ")"))
      "所界定的那种调用可以使用以下原语来实现:")
   (P (C "(create f)") "将会创建一个新的进程, 它将以对于" (C "f") "的调用开始执行, 并且将会返回所创建的进程的名字作为函数"
      (C "create") "的值.")
   (P (C "(resume (p send-args) f)") "将会挂起调用" (C "resume") "的进程的执行, 并且将以参数" (C "send-args")
      "恢复名为" (C "p") "的进程的执行. 如果进程" (C "p") "已经在运行, 那么调用" (C "resume") "的进程将被阻塞, 直到"
      (C "p") "被挂起. 如果调用" (C "resume") "的进程自身曾经被恢复, 那么它将以所收到的参数来调用" (C "f") ".")
   (P (C "(fork (p send-args))") "将会以参数" (C "send-args") "恢复进程" (C "p")
      "的执行, 并且并行地返回所分叉出去的进程的名字作为函数" (C "fork") "的值.")
   (P (C "(interrupt p x)") "将会中断进程" (C "p") "的执行, 然后" (Em "在进程" (C "p") "之中") "开始执行" (C "x") ".")
   (P (C "(step p)") "将会使进程" (C "p") "前进一步.")
   (P "通过添加以上原语, 我们得到了并行图式的类. 我们的论题是, 并行图式的类事实上对于所有能行图式的类而言是"
      (Em "通用的") ". 我们以此所指的是, 对于任何能行图式, 都存在一个时序副作用等价的并行图式. 两个自动机" $a "和" $b
      "被称为是时序副作用等价的, 如果对于" $a "的每个计算, 都存在" $b "的一个副作用等价的计算, 其中" $b
      "的控制原语的时序允许任意地调整, 反之亦然.")
   (P "我们使用并行处理定义以下函数:")
   (Cb "
(f x) =
  (if (P x)
      then x
      else
        begin
          |(return (f (L x)))
          (return (f (R x)))
        end)
")
   (P "在谓词" (C "P") "仅于一个节点上为真的无限二叉树上, 以上函数是确定的 (即它停机并且具有相同的值, 而与子进程运行的相对速度无关).")
   ((theorem) (B "[并行求值定理]") " 所定义的函数" $f "不等价于任何递归图式.")
   ((proof)
    "设一个递归方程的集合" (setE $f_0 $f_1 $..h $f_n) "图式等价于" $f ", 其中" $f_0 "等价于" $f
    ". 也就是说, 对于未解释的函数符号的所有解释, 图式" $f "和" $f_0 "都是相同的函数. 设我们在输入" $x "上启动" $f_0
    ", 并且在" $f_0 "一路计算下去的过程中, 使谓词" (C "P") "对于其所应用于的每个节点均为假. 如果计算收敛, 那么" $f_0
    "没有查看某个节点, 而这与" $f_0 "等价于" $f
    "的假设矛盾. 因此, 计算永远运行下去, 并且控制所经过的语句的序列最终是周期性的. 考虑当控制经过一个循环时, 其中一个函数 (称其为"
    $f_i ", 即" (Q "以" $i "为下标的" $f) ") 的参数的序列. 设" $f_i "是一个有" $j "个参数的函数: " a*
    ". 在控制经过一个循环之后, 将用来调用" $f_i "的参数是可以由" a* "定义的项. 让我们称其为" (a^ $1)
    ". 这种情况可以图示如下:"
    (MB (Tab "center left"
             (list $vdots "")
             (list (Call $f_i $a_1 $a_j) (Mtext "控制结构中循环的起点"))
             (list $vdots "")
             (list (Call^ $1) (Mtext "我们经过控制结构中循环的同一点"))
             #:attr* '((columnspacing "2em"))))
    "如果" (a^ $1) "中没有一个与" a* "中的某一个相同, 那么我们就完成了, 因为递归方程的参数正在沿着一棵指数增长的树向下追踪"
    $j "条路径, 而这意味着某个节点没有被查看. 如果我们设定解释使得" (C "P") "对于该节点为真, 那么我们就得到了矛盾. 我们得出结论, "
    (a^ $1) "中的某一个可能与" a* "中的某一个相同, 这个事实是一件麻烦事. 让我们将经过循环" $k "次之后" $f_i
    "的参数称为" (a^ $k) ". 观察到如果我们经过循环" (: $j (Mo "!")) "次, 那么将会存在某个" $i ", 使得" $i "小于"
    (: $j (Mo "!")) ", 并且" (a^ $i) "具有这样的性质, 即它是一个本轮. 我们以此所指的是, 某个" (_^ $a $q $i)
    "与" a* "中的某一个相同, 当且仅当它与" $a_q "相同. 所有这样的" $a_q
    "对于所检查的节点的数目都没有贡献, 因为它们是对于先前以完全相同的方式检查过的节点的重复. 这种情况可以图示如下:"
    (MB (Tab "center left"
             (list $vdots "")
             (list (Call $f_i $a_1 $a_j) "")
             (list $vdots "")
             (list (Call^ $1) "")
             (list $vdots "")
             (list (Call^ $k) (Mtext "控制结构中本轮的起点"))
             (list $vdots "")
             (list (Call^ (&i* $2 $k)) (Mtext "我们经过本轮中的同一点"))
             #:attr* '((columnspacing "2em"))))
    "因此, 我们可以通过将上面用于循环的论证应用于本轮来完成我们的证明.")
   (SSec "8.1.1.4" "定位符图式")
   ((theorem) (B "[定位符定理]") " 如果标识符的位置是一种允许的数据类型, 那么递归图式的控制结构可以计算任何部分递归函数.")
   ((proof)
    "令" (C "(at x)") "表示标识符" (C "x") "的位置. 此外, 设我们有一个单参数的函数" (C "in")
    ", 它将返回其参数的内容. 证明将以下推图式机器来表述. 我们可以使用一个寄存器来定义一个计数器如下:"
    (Cb "
(block ((c1 false))
  (initialize-counter1) =
    (block ((w false))
      (push (at w))
      (pop c1))
  (count-up1) =
    (block ((y false))
      (push c1)
      (pop y)
      (push (at y))
      (pop c1))
  (count-down1) =
    (block ()
      (push c1)
      (call 1 in)
      (pop c1))
  (zero-test1) =
    (block ()
      (push c1)
      (call 1 in)
      (iftrue (push \"t\") else (push false))))
")
    "{译注: 原文最后一行的" (C "(push \"t\")") "之后多了一个右括号. 照此写法, 计数器非零时压入" (C "\"t\"")
    ", 为零时压入" (C "false") ".} Marvin Minsky证明了两个计数器就是通用的.")
   (SSec "8.1.1.5" "带选择子和替换的图式")
   (P "我们可以采取的另一种方式是将数据类型施加于计算域之上. 栈外的存储可以通过假设一个构造子" (C "c") "以及选择子"
      (C "s1") "和" (C "s2") "来建立, 使得对于计算域中的所有" (C "x") "和" (C "y") ", 在解释域中我们有")
   (Cb "
(s1 (c x y)) = x
(s2 (c x y)) = y
")
   (P "按照经典的做法, 我们会假设对于构造子的每次调用都必须返回计算域的一个新元素.")
   (SSec "8.1.1.6" "带自由变量的图式")
   (Cb "
(c x y) =
  (block (z)
    (z <- (s1 free-storage-list))
    (free-storage-list <- (s2 free-storage-list))
    ;\"free-storage-list is free in c\"
    (return (CONSTRUCTOR x y z)))
")
   (P "{译注: 原文末尾缺少一个右括号.} 要点在于, 由于对自由变量" (C "free-storage-list") "使用了赋值, 一般而言"
      (C "(c x y)") "将不会与" (C "(c x y)") "相同. 除了这种相当平凡的方式之外, 这样的图式并没有为递归图式增添任何能力.")
   (SSec "8.1.1.7" "带相等的图式")
   (P "带相等的图式允许使用一个特殊的谓词" (C "(= x y)") ", 其解释是" (C "x") "和" (C "y")
      "是解释域的同一个元素. 带相等的图式的通用解释域是带有一个同余关系" $theta "的Herbrand全域, 满足:")
   (Ol (Li $theta "是一个等价关系;")
       (Li "如果" (split2 (_ $x $1) $theta (_ $y $1)) ", ..., 并且" (split2 (_ $x $n) $theta (_ $y $n))
           ", 那么对于每个未解释的函数" $f "和谓词" $p ", "
           (split2 (Call0 $f (_ $x $1) (_ $x $n)) $theta (Call0 $f (_ $y $1) (_ $y $n)))
           ", 并且" (Call0 $p (_ $x $1) (_ $x $n)) "当且仅当" (Call0 $p (_ $y $1) (_ $y $n)) "."))
   (P "换言之, 解释域的元素是" $theta "的等价类.")
   (SSec "8.1.1.8" "分层回溯图式")
   (P "PLANNER使用一种比递归函数调用更强大的控制结构. 它使用了" (Em "回溯控制结构")
      ", 这意味着一个进程在任何点上都可以失败, 而这将导致其退回到某个先前的状态然后继续. 原始函数" (C "(FAIL)")
      "将会产生一个简单失败. 原始函数" (C "(FAILPOINT try lose)") "将会对于表达式" (C "try")
      "求值. 如果求值成功, 那么函数" (C "FAILPOINT") "的值就是" (C "try") "的值. 否则的话, 函数" (C "FAILPOINT")
      "的值就是" (C "lose") "的值. 例如, ")
   (Cb "
(+ (failpoint (x <- 2) (x <- 3))
   (if x=2 then (fail) else 4))
")
   (P "的值是" $7 ", 因为" (C "x") "首先得到值" $2 ", 但是之后当一个失败退回到函数" (C "FAILPOINT") "时它被给予了值" $3 ".")
   (SSec "8.1.1.8.1" "与递归图式的比较")
   (P "我们将给出一个例子以表明回溯控制结构比递归控制结构更强大.")
   ((theorem) (B "[回溯图式比递归图式更强大]") " 下面定义的回溯图式" (C "g") "不等价于任何递归图式.")
   (P "图式" (C "g") "所做的事情是对于" (C "x") "搜索以下的树, 寻找一个使得" (C "P") "为真的节点:")
   (Cb "
x
  (L¬1 x)
    (L¬2 x)
      (L¬3 x)
        (L¬4 x)
        (R¬1 (L¬3 x))
      (R¬1 (L¬2 x))
    (R¬1 (L¬1 x))
      (R¬2 (L¬1 x))
  (R¬1 x)
    (R¬2 x)
      (R¬3 x)
")
   (P "{译注: 原文将" (C "(L¬4 x)") "及其下一行排在" (C "(R¬1 (L¬2 x))") "之后, 并且将" (C "(R¬1 (L¬3 x))") "写作"
      (C "(R¬1 (L¬4 x))") ", 此处依照树的结构以及下面的插图改正.}")
   (Fig searched-tree (C "g") "所搜索的树 (按照节点编号的次序) {译注: 原文将此图误插在"
        (SecRef "8.1.1.1") "中.}")
   (P "我们已经在关于并行图式的那一节里表明了没有递归图式能够进行这种搜索.")
   (Cb "
(g x) = (h (f x))

(h z) =
  (if z
      then
        \"true\"
      else
        (fail))

(f x) =
  (fail?
    (P x)
    (block (y)
      ;\"y is a new local\"
      (y <- x)
      (k (f (L x))
         (if (P y)
             then true
             else (y <- (R y)) false))))
")
   (P "{译注: 原文最后一行写作" (C "(y <- (R y) false)") ", 右括号的位置应为笔误.}")
   (P "我们将下面定义的函数" (C "k") "做成一个单独的函数, 其原因是这样" (Em "两个") "参数就都会被求值.")
   (Cb "
(k s t) =
  (if s
      then
        \"true\"
      else t)
")
   (P "{译注: 原文缺少" (C "if") "外侧的括号.}")
   ((proof)
    "证明类似于并行求值定理的证明. 设一个递归方程的集合" (setE $f_0 $f_1 $..h $f_n) "图式等价于" $f ", 其中" $f_0 "等价于"
    $f ". 设我们在输入" $x "上启动" $f_0 ", 并且在" $f_0 "一路计算下去的过程中, 使谓词" (C "P")
    "对于其所应用于的每个节点均为假. {译注: 原文此处写作" (Q "为真") ", 应为笔误, 参见并行求值定理的证明.} 如果计算收敛, 那么"
    $f_0 "没有查看某个节点, 而这与" $f_0 "等价于" $f
    "的假设矛盾. 因此, 计算永远运行下去, 并且控制所经过的语句的序列最终是周期性的.")
   (SSec "8.1.1.8.2" "与多进程图式的比较")
   (P "多进程图式能够用来模拟分层回溯图式的方法是繁琐但直接的.")
   (P "多进程图式比回溯图式更强大. 一个也许可以表明这一点的例子就是用来表明并行图式比递归图式更强大的那个例子. 不幸的是, "
      "我们尚未能够证明回溯图式不能搜索完整的" (C "L") "-" (C "R") "树. 所以我们将诉诸蛮力技术.")
   (P "我们想要将一个表达式" (C "x") "的" (C "P") "长度定义为在" (C "(P x)") "为真之前" (C "D") "可以应用于" (C "x")
      "的次数. 因而" (C "(P-length x) = (if (P x) then 0 else 1+(P-length (D x)))")
      ". 现在我们想要定义一个图式" (C "expt") "满足")
   (Expo "expt" (list (Sup "2" (Sup "(P-length x)"))))
   (P "设" (C "(P-length x) = 2") ". 那么"
      (Cx "(expt x y) = (I" (Sup "2" (Sup "2")) " y) = (I" (Sup "4") " y) = (I (I (I (I y))))") ".")
   (Cb "
(expt x y) =
  (if (P x)
      then
        (I y)
      else
        (expt (D x) (expt (D x) y)))
")
   (P "{译注: 原文最后一行写作" (C "(expt (D x) y (expt (D x) y))") ", 多了一个参数" (C "y") ", 应为笔误.}")
   (Fig program-schemata-diagram "程序图式")
   (P "现在我们断言, 没有程序图式等价于" (C "expt") ". 假设与之相反, 存在一个具有" $k "个寄存器和" $s "条语句的程序图式等价于"
      (C "expt") ". 这样的程序图式至多只有" (&d* $s (^ PLx $k)) "个状态的等价类. 因而, 如果它运行超过"
      (&d* $s (^ PLx $k)) "步, 那么它必然处于循环之中. 因此, 它不可能产生输出"
      (NoWrap (Cx "(I" (Sup "2" (Sup "(P-length x)")) " y)")) ", 因为对于大的" PLx "值, "
      (&d* $s (^ PLx $k)) "小于" (^ $2 PLx) ". 这是一个矛盾. {译注: 原文三处" (&d* $s (^ PLx $k)) "均写作"
      (&d* $s (^ $k PLx)) ", 应为笔误, 参见插图以及下文" $J "的定义.}")
   (P "以完全类似的方式, 我们可以证明不存在递归图式" (C "expt2") "满足")
   (Expo "expt2" (list (Sup "2" (Sup "2" (Sup "(P-length x)")))))
   (P "设存在一个具有" $k "个寄存器和" $s "条语句的递归图式等价于" (C "expt2") ". 这样的递归图式至多只有"
      (MB (&= $J (&d* $s (^ PLx $k) (^ PLx (&d* $s (^ PLx $k))))))
      "个状态的等价类. 同样的状态计数论证表明了矛盾. 以上论证由Robin Milner独立发现.")
   (Fig recursive-schemata-diagram "递归图式")
   ((theorem) "多进程图式比回溯图式更强大.")
   ((proof)
    "我们将应用我们的蛮力技术. 不存在回溯图式" (C "expt3") "满足"
    (Expo "expt3" (list (Sup "2" (Sup "2" (Sup "2" (Sup "(P-length x)"))))))
    "设存在一个具有" $k "个寄存器和" $s "条语句的回溯图式等价于" (C "expt3") ". 令" $J "如上定义. 该回溯图式至多有"
    (^ $J $J) "个状态的等价类. {译注: 原文此处写作" (Q "递归图式") ", 应为笔误.} 因而, 如果它运行超过" (^ $J $J)
    "步, 那么它必然处于循环之中. 因此, 它不可能产生输出"
    (NoWrap (Cx "(I" (Sup "2" (Sup "2" (Sup "2" (Sup "(P-length x)")))) " y)")) ", 因为对于大的" PLx "值, "
    (^ $J $J) "小于" (^ $2 (^ $2 (^ $2 PLx))) ". 这是一个矛盾.")
   (Fig backtrack-schemata-diagram "回溯图式")))
