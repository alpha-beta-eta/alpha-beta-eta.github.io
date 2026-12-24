#lang racket
(provide imp3_p5)
(require "imp3_defs.rkt")
(define $amp (Mo "&amp;"))
(define $undefined (Mi "#"))
(define $smc (Mo ";"))
;clauses of a meaning function: condition -> result
(define (To a . b*) (apply : a $-> b*))
(define $xi_ (F '(seq (_ x 1) ... (_ x n))))
(define $yi_ (F '(seq (_ y 1) ... (_ y n))))
(define (Mu x) (: $mu $af x))
(define (MuP . x*) (: $mu $af $lp0 (apply : x*) $rp0))
(define (ParF . x*) (: $lp0 (apply : x*) $rp0))
(define (Rho x) (ParF $rho $af x))
(define (Meaning lhs . clause*)
  (cons (list lhs $equiv (car clause*))
        (map (lambda (x) (list "" "" x)) (cdr clause*))))
(define (Meanings . m*)
  (MB (apply Tab "right center left" (append* m*))))
(define clause:atom (To (&in $x $A) $x $smc))
(define clause:seq
  (To (&= $x $xi_)
      (F `(seq (math ,(Mu (_ $x $1))) ... (math ,(Mu (_ $x $n))))) $smc))
(define $y:z (F '(@ y z)))
(define s-1 (F `(_ s (math ,(: (Mo "-" #:attr* '((form "prefix"))) $1)))))
(define s+1 (F `(_ s (math ,(: (Mo "+" #:attr* '((form "prefix"))) $1)))))
(define s^-1 (_^ $s (: (Mo "-" #:attr* '((form "prefix"))) $1) (Mo "&prime;")))
(define s^+1 (_^ $s (: (Mo "+" #:attr* '((form "prefix"))) $1) (Mo "&prime;")))
(define L (F `(str ... (math ,s-1))))
(define R (F `(str (math ,s+1) ...)))
(define $NUATE (F `(seq NUATE (seq (math ,L)) (seq (math ,R)))))
;reductions of examples
(define (Reductions . row*)
  (MB (apply Tab "left center left"
             (map (lambda (row) (list (F (car row)) $rArr (F (cadr row)))) row*))))
;a complete binary tree with 8 leaves; s* are the contents of the L-cells
(define (tree . s*)
  (define (leaf-x i) (+ 40 (* 60 i)))
  (define (x d i) (let ([k (expt 2 (- 3 d))])
                    (/ (+ (leaf-x (* i k)) (leaf-x (+ (* i k) k -1))) 2)))
  (define y* '#(30 120 195 255))
  (define (y d) (vector-ref y* d))
  (apply figure 500 290
         (append
          (for*/list ((d (in-range 3)) (i (in-range (expt 2 d))) (j '(0 1)))
            (:path (format "M ~a ~a L ~a ~a"
                           (exact->inexact (x d i)) (y d)
                           (exact->inexact (x (+ d 1) (+ (* 2 i) j))) (y (+ d 1)))))
          (for*/list ((d (in-range 3)) (i (in-range (expt 2 d))))
            (:circle (exact->inexact (x d i)) (y d) 15))
          (for/list ((i (in-range 8)))
            (:rect (- (leaf-x i) 15) 240 30 30))
          (for/list ((s (in-list s*)) (i (in-naturals)))
            (:math (leaf-x i) 255 #:w 30 #:h 30 (Tt s))))))
(define (NT s) (Span "&lang;" (I s) "&rang;"))
(define imp3_p5
  (list
   (Ch "5" "基于字符串的模型")
   (P "本章所提议的基于字符串的实现模型意在用于由Magó引入 " (Cites "Mag79" "Mag79a") ", 并由Magó及其他人改良 "
      (Cites "Mag80" "Mag84" "Mag85" "Dan83" "Dan83a" "Mid87")
      " 的FFP机器. FFP机器采用字符串归约, 通过一片一片地归约FFP程序的文本来对FFP中的表达式求值, "
      "直到每个可求值的表达式都被完全归约为止. 采用这里所描述的技术来为任何能够进行字符串归约的处理器设计Scheme实现都是可能的.")
   (P "这个模型最重要的特性之一是, 函数表达式和参数表达式的应用序求值得到了保持. "
      "也就是说, 函数的体直到它的每个参数表达式都已经被计算之后才被允许开始执行. 这有三个好处:"
      (Ol (Li "程序员可以强制某些表达式的顺序求值, 以保证副作用具有恰当的次序.")
          (Li "程序员可以强制某些表达式的顺序求值, 以抑制并行性; 为了避免计算资源的过度承诺, 这可能是必要的. (并行性也可以由条件表达式抑制 "
              (Cites "Pag81") ".)")
          (Li "系统不需要检测并中止不再有用的进程 " (Cites "Bak77" "Gri81" "Hud82") "."))
      "当然, 从函数体和参数表达式的并行求值中得到的好处就失去了; 这些好处类似于从惰性求值中得到的好处.")
   (P "本章所描述的基于字符串的模型的第一个版本支持Scheme的一个没有赋值和延续的子集. "
      "因为许多有用的Scheme程序都能够并且的确是在不使用这些特性的情况下编写的, 所以基于这个模型的实现会是有用的. "
      "此外, 在没有赋值和延续的情况下, Scheme满足Church-Rosser性质 (只要应用序被当作语言的特性, 而非实现的特性), "
      "从而对程序的子部分的并发求值并不影响程序的意义. 作为FFP的一种高层次的替代品, "
      "Scheme的这个子集对于FFP机器的用户来说或许特别有价值.")
   (P "这个模型要求设计一种新的FFP语言 {原注: 尽管本学位论文常常将FFP说成仿佛是单独一种良定义的语言, "
      "但是FFP也被用来指称具有某些性质的一类语言 " (Cites "Bac78")
      ".} 并在FFP机器上实现这种语言. 本质上, 新的FFP是为Scheme量身定做的一种汇编语言, "
      "而这种汇编语言以FFP机器的硬件或者微代码实现. 尽管FFP机器是这项工作的主要目标, "
      "但是这个模型可以充当任何能够对FFP程序求值 (或者采用字符串归约) 的机器上的Scheme实现的基础. "
      "既然FFP比Scheme要简单得多, 那么可以想象, 这个模型在其他地方也的确会是有价值的.")
   (P "支持赋值和延续的技术在本章后面的各节中讨论. 这些技术依赖于为FFP机器增加外部存储, "
      "以及在程序求值过程中的任何时候都能够获得程序快照的能力. 这些无法在FFP的框架之内表达, "
      "并且在以与FFP机器截然不同的方式对FFP求值的机器上可能是无法支持的.")
   (Sec "5.1" "FFP语言和FFP机器")
   (P "FFP语言由Backus在他1977年的ACM图灵奖演讲 " (Cites "Bac78")
      " 中引入. FFP语言是由Backus在同一篇论文中引入的FP语言的限制较少的变种. (FP代表Functional Programming (函数式编程), "
      "而FFP代表Formal Functional Programming (形式化的函数式编程).) 两类语言的特征都是基于函数和应用的一集简单的控制结构, "
      "以及没有充当中间值的名字 (或者说占位符) 的变量. Backus所描述的FP语言限制太多, 对于通用编程来说并不实用, "
      "并且两类语言都缺乏许多更高级语言的便利设施, 而这些便利设施是使它们成为实用的最终用户编程语言所需要的. "
      "然而, FFP特别适合于并行求值, 并且足够一般, 能够支持更高级语言中的大多数特性.")
   (SSec "5.1.1" "FFP句法")
   (P "FFP表达式完全由三种句法形式构成: " "原子, 序列和应用. "
      "就我们的目的而言, 原子是命名一个原始函数的符号, 表示一个 (用于序列元素的) 选择子"
      "的正整数, 或者空序列" (F '(seq)) ".")
   (P "符号写成由一个字母, 后面可能跟着一个或者更多个字母和数字构成的串, 而选择子写成由一个或者更多个数字构成的串. "
      "序列是表达式的有序列表, 即原子, 序列或者应用的有序列表, 写法是将各个元素依次列出, 以逗号分隔, 并由尖括号 ("
      $langle ", " $rangle ") 围住. 应用是表达式的序对, 序对的第一个表达式表示函数, 而第二个表示其参数. "
      "它们的写法是将两个表达式以冒号 (" $colon ") 分隔, 并由圆括号围住.")
   (P (FigRef "5.1") "给出了FFP句法的总结.")
   ((Fig "5.1" "FFP句法")
    (let ()
      (define (Prod lhs . rhs) (Tr (Td (NT lhs)) (Td $rarr) (Td (apply Span rhs))))
      (CTable
       (Prod "expression" (NT "atom") " | " (NT "sequence") " | " (NT "application"))
       (Prod "atom" (NT "symbol") " | " (NT "selector") " | " (F '(seq)))
       (Prod "sequence" "&lt; " (NT "exprlist") " &gt;")
       (Prod "exprlist" (NT "expression") " | " (NT "expression") " , " (NT "exprlist"))
       (Prod "application" "( " (NT "expression") " : " (NT "expression") " )"))))
   (SSec "5.1.2" "FFP语义")
   (P "Backus通过为所有的FFP表达式定义一个意义函数" $mu "来描述FFP的语义. 这个意义函数展示在" (FigRef "5.2") "中.")
   ((Fig "5.2" "Backus的FFP意义函数")
    (Meanings (let ()
          (define (Def r) (: (&in $y $A) $amp (&= (ParF $uarr $y $colon $D) r)))
          (Meaning (Mu $x)
                   clause:atom
                   clause:seq
                   (To (&= $x $y:z))
                   (Ind 2
                        (pare
                         (Lines
                          (To (Def $undefined) (MuP (Rho $y) $af (ParF (Mu $z))) $smc)
                          (To (Def $w) (Mu (F '(@ w z))) $smc)
                          (To (&= $y $yi_) (Mu (F '(@ (_ y 1) (seq y z)))) $smc
                              (Mu (F `(@ (math ,(Mu $y)) z))))))
                        $smc $bottom)))))
   (P "在" $mu "的定义之中, " $A "是原子的 (无穷) 集合, 而" $D "是用户定义的 (有限) 集合. " $mu
      "的定义的第一行将任何原子的意义定义为该原子本身. 第二行将表达式的序列的意义定义为这些表达式的意义的序列. "
      "第三行, 第四行和第五行定义了FFP应用的意义. 如果函数表达式" $y "是原子, 那么意义取决于该原子表示的是一个用户定义 (在"
      $D "中), 还是一个原始操作 (不在" $D "中). 在前一种情况下, 结果就只是将该定义的文本应用于参数" $z "的结果之意义, 即"
      (Mu (F '(@ w z))) ". 在后一种情况下, 结果是将原始操作" (: $rho $af $y) "应用于参数" $z
      "的意义的结果之意义. 函数" $rho "应用于一个原子的结果是该原子所指代的原始操作. 如果函数表达式既不是原子也不是序列, "
      "那么意义就是将函数表达式的意义应用于参数表达式的结果之意义. 如果函数表达式" $y "是序列, 那么意义就是将" $y
      "的第一个元素应用于一个序列的结果之意义, 该序列的第一个元素是" $y "而第二个元素是" $z ". 这就是" (Em "元复合规则")
      "; 这条规则的一些推论在下面讨论. 最后, 如果表达式" $x "不是原子, 序列或者应用, 那么意义是未定义的. 特殊符号"
      $bottom " (称为" (Em "底") ") 被用来表示未定义的意义.")
   (P "元复合规则允许结构化的对象, 即序列, 来表示函数. 因为元复合允许函数在其自身之上进行操作, "
      "所以可以使用元复合来将常量包括在程序之中, 或者定义自递归的函数. 元复合也允许任意新函数的构造以及随后的应用.")
   (P "底 (" $bottom ") 表示任何没有 (其他) 意义的表达式的意义. 也就是说, 每当对FFP表达式的求值会导致错误时, 其意义就被说成是"
      $bottom ". 此外, 每当对FFP表达式的求值不会终止时, 其意义也是" $bottom ". 所有的FFP原始操作都" (Em "保持底")
      "; 应用于" $bottom "的FFP原始操作返回" $bottom ". FFP意义函数" $mu "也是保持底的, 即如果由" $mu
      "执行的任何测试 (诸如" (&in $x $A) ") 在" $bottom "上进行操作, 那么" $mu "返回" $bottom ".")
   (P "定义可以使用与原始操作相同的机制来处理, 即包括一种特殊类型的原始操作来处理这种情形, 正如Danforth在他对FFP机器的描述 "
      (Cites "Dan83a") " 中所提及的. 这在某种程度上简化了意义函数, 如" (FigRef "5.3") "所示.")
   ((Fig "5.3" "没有定义的FFP的意义函数")
    (Meanings
     (Meaning (Mu $x)
                 clause:atom
                 clause:seq
                 (To (&= $x $y:z))
                 (Ind 2
                      (pare
                       (Lines
                        (To (&in $y $A) (MuP (Rho $y) $af (ParF (Mu $z))) $smc)
                        (To (&= $y $yi_) (Mu (F '(@ (_ y 1) (seq y z)))) $smc
                            (Mu (F `(@ (math ,(Mu $y)) z))))))
                      $smc $bottom))))
   (P "如果将其当作如何计算FFP程序的操作性规约, 那么这些" $mu "的定义暗示了对表达式求值的某种次序. 特别地, 当" $x
      "是具有形式" $y:z "的应用, 其中" $y "是序列" $yi_ "时, 看起来似乎直到元复合发生之后才可以对" $z
      "求值. 事情并非如此. 如果该应用具有意义 (不是" $bottom "), 那么" $y " (或者" $y "的任何部分) 和" $z
      "以何种次序求值并不重要. 此外, 如果" $y " (或者" $y "的任何部分) 或者" $z "产生了" $bottom ", 那么结果就会是"
      $bottom ". 出于这个原因, " (FigRef "5.4") "所展示的" $mu
      "的替代定义是等价的, 尽管 (如果当作操作性规约) 它暗示了" $y "和" $z "都在 (由" $alpha "进行的) 应用之前被 ("
      $mu ") 求值. 它也暗示了" $y "和" $z
      "可以被并发地求值的可能性. 因为FFP机器只对表达式的最内层应用求值, 并且并行地对它们求值, 所以这个定义更加准确地反映了其运作.")
   ((Fig "5.4" "FFP机器所采用的FFP意义函数")
    (Meanings
     (Meaning (Mu $x)
                 clause:atom
                 clause:seq
                 (: (To (&= $x $y:z) (MuP $alpha $af (ParF (Mu $y)) (ParF (Mu $z)))) $smc $bottom))
     (Meaning (: $alpha $af $y $z)
                 (To (&in $y $A) (ParF (Rho $y) $af $z) $smc)
                 (: (To (&= $y $yi_) $alpha $af (_ $y $1) (F '(seq y z))) $smc $bottom))))
   (P "顺带一提, 在他对FFP机器的描述中, Danforth通过展开上述意义函数的最后一种情形避免了元复合中的一个归约步骤. "
      "他的意义函数可以由" (FigRef "5.5") "中的定义给出. 当然, 这改变了定义FFP元复合原始操作的方式, "
      "因为它们现在必须既在应用表达式上, 也在原子和序列上进行操作. 尽管这显然更加高效, "
      "但是为了避免这种轻微的复杂性, 我们将假定FFP机器遵守的是" (FigRef "5.4") "的意义函数.")
   ((Fig "5.5" "Danforth所使用的FFP意义函数")
    (Meanings
     (Meaning (Mu $x)
                 clause:atom
                 clause:seq
                 (: (To (&= $x $y:z) (MuP $mu^ $af (ParF (Mu $y)) (ParF (Mu $z)))) $smc $bottom))
     (Meaning (: $mu^ $af $y $z)
                 (To (&in $y $A) (ParF (Rho $y) $af $z) $smc)
                 (To (&= $y $yi_))
                 (Ind 2
                      (pare
                       (Lines
                        (To (&in (_ $y $1) $A) (ParF (Rho (_ $y $1)) $af $y:z) $smc)
                        (: (To (&= (_ $y $1) (F `(seq (_ y 11) ... (_ y (math ,(: $1 $m))))))
                               $mu^ $af (_ $y $1) (F '(seq y z)))
                           $smc $bottom)))
                      $smc $bottom))))
   (SSec "5.1.3" "例子")
   (P "Backus所给出的最简单的FFP函数是恒等函数" (Code "ID") ", 其返回它的参数:"
      (Reductions '((@ ID (seq "a" "b" "c")) (seq "a" "b" "c"))))
   (P "Backus也为FFP规定了一集" (Em "选择子") "函数, 由从1开始的正整数表示. 它们返回序列的给定元素:"
      (Reductions '((@ 2 (seq "a" "b" "c")) "b"))
      "如果序列的元素少于选择子所要求的, 那么结果是" $bottom ":"
      (Reductions '((@ 4 (seq "a" "b" "c")) bot))
      "当然, 因为FFP函数是保持底的, 所以选择子对" $bottom "的应用也是" $bottom ".")
   (P "元复合函数" (Code "CONSTANT") "不论其参数为何都返回相同的值 (除非参数是" $bottom "):"
      (Reductions '((@ (seq CONSTANT "a") "b") "a")
                  '((@ (seq CONSTANT "a") "c") "a")
                  '((@ (seq CONSTANT "a") bot) bot))
      "应用元复合规则, 我们可以看到" (F '(@ (seq CONSTANT "a") "b")) "在归约到" (Tt "a") "之前先归约到"
      (F '(@ CONSTANT (seq (seq CONSTANT "a") "b")))
      ". {译注: 原文这句话中的两个" (F '(seq CONSTANT "a")) "都漏掉了逗号.} " (Code "CONSTANT") "的原始定义" (F '(rho CONSTANT))
      "可以给出如下 (对于所有" $x "和" $y ", " $y "不是" $bottom "):"
      (FRule1 (F '(@ (rho CONSTANT) (seq (seq CONSTANT x) y))) (F 'x)))
   (P "另一个方便的元复合函数是" (Code "COMPOSE") ", 其形成两个函数的复合:"
      (Reductions '((@ (seq COMPOSE 2 1) (seq (seq "a" "b") "c")) "b"))
      "在这个例子中, 选择子" (Code "1") "被应用于参数" (F '(seq (seq "a" "b") "c")) ", 而选择子" (Code "2")
      "被应用于其结果" (F '(seq "a" "b")) ", 产生" (Tt "b") ". " (Code "COMPOSE") "的原始定义可以给出为:"
      (FRule1 (F '(@ (rho COMPOSE) (seq (seq COMPOSE f g) x))) (F '(@ f (@ g x)))))
   (P "有趣的是, " (Code "CONSTANT") "不必是原始操作; 它可以转而用选择子" (Code "1") "和" (Code "2") "以及"
      (Code "COMPOSE") "元复合函数来定义:"
      (MB (: ((&split 8) (Mi "Def" #:attr* '((mathvariant "bold"))) (F 'CONSTANT)) $equiv (F '(seq COMPOSE 2 1))))
      "为了看出这个定义是有效的, 考虑表达式" (F '(@ (seq CONSTANT "a") "b")) ". 它归约到"
      (F '(@ CONSTANT (seq (seq CONSTANT "a") "b"))) ", 而根据我们的定义, 其归约到"
      (F '(@ (seq COMPOSE 2 1) (seq (seq CONSTANT "a") "b"))) ". 这将选择子" (Code "1") "应用于"
      (F '(seq (seq CONSTANT "a") "b")) ", 并将选择子" (Code "2") "应用于其结果" (F '(seq CONSTANT "a")) ", 产生" (Tt "a")
      ". 当然, " (Code "CONSTANT") "的这个定义需要额外的归约步骤, 因而会比直接取得输入的适当片段的"
      (Code "CONSTANT") "的原始定义低效.")
   (P "另一个有用的FFP元复合函数是" (Code "CONSTRUCT") ". " (Code "CONSTRUCT")
      "将任意 (但是有限) 数目的函数应用于其参数, 由所得到的结果创建一个序列:"
      (Reductions '((@ (seq CONSTRUCT 3 2 1) (seq "a" "b" "c")) (seq "c" "b" "a")))
      (Code "CONSTRUCT") "的原始定义可以给出为:"
      (FRule (F '(@ (rho CONSTRUCT) (seq (seq CONSTRUCT (_ f 1) ... (_ f n)) x)))
             (F '(seq (@ (_ f 1) x) ... (@ (_ f n) x)))))
   (P "最后一个元复合函数" (Code "COND") "值得在这里提及, 因为它牵涉条件归约, 并且因为它需要一个" (Q "辅助") "函数"
      (Code "COND1") ". " (Code "COND") "将一个测试函数应用于参数, 并根据这个应用的值, 将两个其他函数之一应用于该参数. "
      "它类似于Scheme的" (Code "if") "表达式, 只是" (Code "COND") "的" (Q "test") ", " (Q "then") "和" (Q "else")
      "部分是函数而非表达式; 这些函数被嵌入在" (Code "COND") "元复合函数之中, 就像" (Code "CONSTRUCT") "的子函数那样:"
      (Reductions '((@ (seq COND 1 2 3) (seq "t" "a" "b")) "a")
                  '((@ (seq COND 1 2 3) (seq "f" "a" "b")) "b"))
      "(这里, " (Tt "t") "表示真, 而" (Tt "f") "表示假.)")
   (P (Code "COND") "必须首先将测试函数应用于参数, 然后根据第一个应用的值选择两个其他函数之一. 它通过归约到辅助函数"
      (Code "COND1") "的一个应用来做到这一点, 将测试函数对参数的应用设置为传给" (Code "COND1") "的参数的一部分:"
      (FRules
      (Rl (F '(@ (rho COND) (seq (seq COND (_ f 1) (_ f 2) (_ f 3)) x)))
             (F '(@ (@ COND1 (seq (@ (_ f 1) x) (_ f 2) (_ f 3))) x)))
      (Rl (F '(@ (rho COND1) (seq b (_ f 2) (_ f 3))))
             (IfThenElse 'b '(_ f 2) '(_ f 3))))
      "{译注: 原文在" (Code "COND") "的这条规则以及下面的规则中, 将" $x "之前的逗号写作了冒号.} 我们可以略微不同地定义"
      (Code "COND") "和" (Code "COND1") ", 使得创建第二个应用的负担落在" (Code "COND1") "而非" (Code "COND") "之上:"
      (FRules
      (Rl (F '(@ (rho COND) (seq (seq COND (_ f 1) (_ f 2) (_ f 3)) x)))
             (F '(@ COND1 (seq (@ (_ f 1) x) (_ f 2) (_ f 3) x))))
      (Rl (F '(@ (rho COND1) (seq b (_ f 2) (_ f 3) x)))
             (IfThenElse 'b '(@ (_ f 2) x) '(@ (_ f 3) x))))
      "第一种定义看起来是更可取的, 原因有二. 首先, 与第二种定义相比, " (Code "COND1") "要简单得多, 而" (Code "COND")
      "并没有复杂多少, 所以第一种定义可能会产生更快的代码. 其次, " (Code "COND1")
      "的第一种定义就其自身而言可能更加有用, 即作为一个根据序列第一个成员的 (布尔) 值来选择第二个或者第三个成员的函数.")
   (SSec "5.1.4" "FFP机器")
   (P "FFP机器是一种细粒度多处理器, 意在拥有数千或者数百万个处理单元. 这些处理单元被安排成一个树状结构的通信网络. 树的叶结点称为"
      (Em "叶单元") " (leaf cell), 或者说" (Em "L单元") ", 而内部结点称为" (Em "树单元") " (tree cell), 或者说" (Em "T单元") ". "
      (FigRef "5.6") "包含了一台具有八个L单元的机器的一个简单的图; 圆表示T单元, 而方块表示L单元. 程序存储在L单元 (合称为"
      (Em "L阵列") ") 之中, 而T单元被用于通信和某些处理. 每个L单元是一个微处理器, 带有用于微代码的小型控制存储, "
      "一个简单的ALU, 少数几个寄存器, 以及与其上方的T单元的连接. T单元类似于L单元, 带有将其与下方的两个L单元或者T单元, "
      "以及上方的一个T单元链接起来的连接.")
   ((Fig "5.6" "具有八个L单元的FFP机器") (tree))
   (P "FFP机器经由" (Em "字符串归约") "直接解释FFP程序. 程序的符号被放置在L阵列的连续的L单元之中, 每个L单元一个符号. "
      "作为分隔符的冒号和逗号被略去以节省空间; FFP机器不需要它们来解析FFP表达式 (这是原子不能跨越单元边界这一事实的结果). "
      (FigRef "5.7") "展示了存储在L阵列中的一个FFP程序" (F '(@ 1 (seq "a" "b" "c"))) ".")
   ((Fig "5.7" "L阵列中的一个FFP程序") (tree "(" "1" "&lt;" "a" "b" "c" "&gt;" ")"))
   (P "机器扫描程序以寻找" (Em "最内层的应用") " (也称为" (Em "可归约应用") "或者" (Em "RA")
      "), 并行地归约它们, 然后再次扫描. 可能一个RA在下一次扫描之前没有被完全归约, 在这种情况下它再次被认为是一个RA.")
   (P "机器实际上以周期的方式运作, 每个周期由三个阶段构成:"
      (Ul (Li (Em "分割") ". 在这个阶段中, RA被定位并解析, 而适当的微代码片段从根结点被广播到包含每个RA的L单元. "
              "RA通过匹配左右圆括号来定位, 并根据包围在RA之内的左右尖括号来解析. "
              "在解析之后, 每个L单元都被告知它处于RA中的何处, 而它使用这个信息来确定它应该加载并执行从根广播来的微代码的哪个片段.")
          (Li (Em "执行") ". 在这个阶段中, 包含一个RA的每个L阵列片段与其上方的T单元一起充当单独一个虚拟处理器, 开始归约该RA. "
              "归约随着每个L单元执行其微代码片段而发生, 并在必要时通过它们上方的T单元与其他L单元通信. "
              "如果一个特定的RA的归约操作是复杂的, 那么在这个阶段结束之前, 归约可能只是部分地完成.")
          (Li (Em "存储管理") ". 对一个RA的归约可能会需要比它可用的更多的L单元, 或者可能会需要比它可用的更少的L单元. "
              "也就是说, 归约的结果可能会比原来的表达式更大或者更小. 为了满足需要更多L单元的归约的需求, "
              "存储管理阶段对L阵列中的程序进行移位, 以将空的L单元朝着这些L单元移动.")))
   (P "T单元的网络提供了一种简单的通信网络, 借此信息可以以与L阵列大小的对数成比例的时间从任何L单元传送到任何其他L单元. "
      "在实践中, 执行阶段中一个RA之内的局部通信可以快得多, 因为L阵列片段上方的树的高度常常小于整棵树的高度. "
      "此外, 一个RA之内的局部通信并不与其他RA之内的局部通信相互干扰, 除非T单元被不止一个RA共享 (任何T单元至多可以被两个RA共享).")
   (P "根T单元是特殊的, 因为它包含了通向外部存储的链接, 该外部存储存放着在分割阶段中送入的程序片段. "
      "它也是输入程序和返回结果所经过的结点. (FFP机器体系结构的实际实现可能会将更低层次的单元连接到外部存储, "
      "以避免使根单元成为瓶颈.)")
   (P "总共具有一百万个单元的FFP机器提供了大约五十万个L单元的可用" (Q "内存")
      ". 这些机器单元每个都能够处理相当大的数据片段, 包括固定精度的数, 符号, 以及短的字符串 (也许20个字符或者更少). "
      "所以总的存储容量可能是顺序计算机上五十万字节存储的数倍. 另一方面, 机器中总是会有重复的信息和内部碎片, 浪费着这个存储区域中的一部分.")
   (P "如今的大型编程系统常常需要数百万字节的内存来存放系统程序, 用户程序和数据. 既然大部分系统代码会被存储在外部内存区域之中, "
      "那么一台百万单元的机器对于许多计算来说已经足够大了. 然而, 会存在百万单元的机器所不能容纳的计算. "
      "此外, 并非所有建造出来的机器都很可能具有一百万个单元 (硬件技术可能在一段时间内不允许这样做, "
      "而即便硬件的进步允许了一百万个或者更多的单元, 很可能也会有" (Q "经济型") "的型号可供使用).")
   (P "合乎逻辑的解决方案与顺序机器的相同: 提供虚拟内存. 用于蜂窝计算机的虚拟内存系统正在研究之中 " (Cites "Fra79" "Fra84")
      ". 所提议的虚拟内存系统允许L单元的内容通过L阵列的两端移入和移出机器. "
      "这种迁移自然地发生在存储管理过程中, 而那时本来就已经在进行移位了.")
   (Sec "5.2" "用于Scheme的FFP")
   (P "将FFP看成是FFP机器的以微代码实现的汇编语言是合理的. 采取这种观点, "
      "在FFP机器上实现诸如Scheme这样的高级语言的最自然的方法就是将以高级语言写成的程序翻译到FFP. "
      "这个实现中的各个层次会类似于顺序机器上典型的高级语言实现:"
      (Ul (Li "高级语言 (Scheme), 其由以下层次支持:")
          (Li "汇编语言 (FFP), 其由以下层次支持:")
          (Li "固件 (L单元微代码), 其由以下层次支持:")
          (Li "物理硬件 (FFP机器).")))
   (P "当我们为顺序计算机实现一种新的语言时, 最常见的做法是以既有的汇编语言为目标, 而不去触动微代码和体系结构. "
      "然而, 因为实现Scheme (以及Lisp) 的特殊问题, 微代码支持常常被考虑, "
      "并且事实上在可微编程的计算机上已经有为Lisp设计和实现的全新的汇编语言 " (Cites "Who84")
      ". 此外, 人们已经建造了全新的计算机体系结构以高效地运行Scheme和Lisp " (Cites "Ste81" "Sym84")
      ". 这里所采取的方法是专门为Scheme设计一种新的FFP, 并描述这个FFP的意义, 从而它可以以FFP机器的微代码实现.")
   (P "本节的剩余部分描述了Scheme表达式在FFP中的表示, 一种为Scheme设计的FFP, 以及一个用于将Scheme程序转换为FFP的翻译器. "
      "赋值和延续最初不作处理, 因为它们需要FFP和FFP机器的既有框架之外的支持. "
      "{原注: 通过使用延续语义并维护一个显式的存储, 在FFP之内实现Scheme是可能的. "
      "然而, 这种机制会导致所有的Scheme程序都被顺序化, 所以看起来并不值得追求.} 支持赋值和延续的修改在"
      (SecRef "5.4") "和" (SecRef "5.5") "中给出.")
   (SSec "5.2.1" "表示")
   (P "在为Scheme设计FFP之前, 我们必须确立如何在FFP中表示Scheme程序. 作为第一步, 我们将考虑如何维护变量绑定.")
   (P "因为FFP程序必须在没有用于输入值和中间结果的变量的帮助之下编写, 所以可能在程序的不止一个部分中需要的输入值和中间结果, 必须 (以"
      (Code "CONSTRUCT") ") 显式地存储在序列之中, 以便之后 (以选择子) 取得. "
      "为了维护这些值, 有时需要程序员进行大量的序列操纵. 这些序列操纵类似于由基于堆的和基于栈的Scheme系统 (自动地) 执行的环境操纵. "
      "于是, 使用序列来充当绑定环境, 并将适当的序列操纵作为编译过程的一部分来生成, 看起来就是自然的.")
   (P "在环境由序列表示的情况下, 我们可以用FFP函数来表示Scheme表达式; 传给表示Scheme表达式的FFP函数的参数是当前环境, "
      "其包含了该表达式可能需要的词法变量的值. 将该FFP函数应用于一个环境, 对应于在那个环境中对原来的Scheme表达式求值.")
   (P "这些环境可以以类似于基于堆的系统中的环境的方式来维护. 每个函数闭包可以保持其词法环境的一个副本, "
      "并以传递给它的参数列表来扩充, 而这个环境可以通过类似于" (SecRef "3.5")
      "所描述的双索引查找的机制来访问. 然而, 为了避免不必要的复制, 更可取的是只存储该函数所需要的那些值, "
      "即实现前一章所引入的显示闭包. 当为了给予并行求值的表达式它们自己的环境而复制环境时, 这能够导致显著的节省. "
      (SecRef "5.3") "所讨论的环境修剪技术将这再推进一步, 在任何时候都维护可能的最小环境, 而不仅是在闭包之内.")
   (P "在基于堆的系统中, 当由旧的环境创建新的环境时, 内存位置被链接在一起成为图结构. "
      "FFP机器上的情况并非如此; 结构是被复制而非被链接的. 因此, 将两个序列拼接起来并不比将两个序列配对更加昂贵. "
      "也就是说, 对于序列" $xi_ "和" (F '(seq (_ y 1) ... (_ y m))) ", 创建"
      (MB (F '(seq (_ x 1) ... (_ x n) (_ y 1) ... (_ y m))))
      "所花费的空间或者时间并不比创建"
      (MB (F '(seq (seq (_ x 1) ... (_ x n)) (seq (_ y 1) ... (_ y m)))))
      "更多. 事实上, 如果机器使用一个L单元来存放每个序列括号, 那么后者在空间方面可能更加昂贵. "
      "因此, 将环境表示为扁平的序列, 而非基于堆的系统中所使用的更加结构化的表示, 是合理的. "
      "这将值的访问简化为以一个索引取代两个.")
   (SSec "5.2.2" "编译")
   (P "如同在前两章中那样, 对模型的描述牵涉于对于到一种虚拟机语言 (在这里, 是一种FFP) 的翻译的描述, "
      "以及对于该虚拟机语言 (FFP原始操作) 的求值的描述.")
   (P "编译器所引入的每个FFP原始操作都对应于一个Scheme句法形式, 正如前几章中的虚拟机指令 (大体上) 那样. "
      "编译器本质上生成五种不同的原始操作: 元复合函数" (Code "CONSTANT") " (用于" (Code "quote") "和常量表达式), " (Code "CLOSE")
      " (用于" (Code "lambda") "表达式), " (Code "TEST") " (用于" (Code "if") "表达式) 和" (Code "APPLY")
      " (用于函数应用), 以及用于变量查找的选择子. 这些原始操作在编译器的代码之后描述.")
   (P "这个编译器是对前几章所给出的编译器的相当直接的改编. 函数" (Code "compile-lookup")
      "比其先前的对应物更加简单, 因为它假定了扁平的环境结构. 有两个函数, " (Code "sequence") "和" (Code "application")
      ", 在代码中通篇使用, 但是从未定义. 我们假定这些函数以FFP机器或者某个其他FFP求值器所可能期望的任何表示来创建FFP序列或者应用. 此外, 在编译器之后所展示的函数"
      (Code "evaluate") "调用了函数" (Code "ffp-eval") ", 我们假定它启动FFP机器. 给出" (Code "evaluate")
      "主要是为了展示编译器最初是如何被调用的.")
   (P (Code "find-free") "的代码在这里没有展示. 来自" (SecRef "4.4") "的版本是适合的, 尽管它处理了在此刻的语言中并不出现的"
      (Code "call/cc") "表达式."
      (CodeB "(define compile
  (lambda (x e)
    (cond
      [(symbol? x) (compile-lookup x e)]
      [(pair? x)
       (record-case x
         [quote (obj) (sequence 'CONSTANT obj)]
         [lambda (vars body)
          (let ([free (find-free body vars)])
            (sequence
             'CLOSE
             (compile body (append free vars))
             (apply sequence
                    (map (lambda (x) (compile-lookup x e))
                         free))))]
         [if (test then else)
          (sequence
           'TEST
           (compile then e)
           (compile else e)
           (compile test e))]
         [else
          (sequence
           'APPLY
           (compile (car x) e)
           (apply sequence
                  (map (lambda (x) (compile x e))
                       (cdr x))))])]
      [else (sequence 'CONSTANT x)])))")
      (CodeB "(define compile-lookup
  (lambda (x e)
    (recur next ([e e] [n 1])
      (if (eq? x (car e))
          n
          (next (cdr e) (+ n 1))))))")
      "函数" (Code "evaluate") "构建编译后的参数对表示空环境的空序列的应用, 并将这个应用传递给FFP求值器. "
      "编译器以表达式和空的初始环境来调用:"
      (CodeB "(define evaluate
  (lambda (x)
    (ffp-eval (application (compile x '()) (sequence)))))"))
   (SSec "5.2.3" "求值")
   (P "为了完整地描述为Scheme求值而设计的专用FFP语言, 我们必须考虑其每个原始操作的结构和意义. "
      "原始操作的集合的一部分在先前已经枚举了, 而其中某些原始操作的结构从以上所展示的编译器所执行的翻译来看应该是显然的. "
      "下面引入了两个额外的原始操作" (Code "CLOSURE") "和" (Code "TEST1") ", 并与其他原始操作一起描述.")
   (P "这个新的FFP的最简单的原始操作之一是" (Code "CONSTANT") ". " (Code "CONSTANT")
      "本质上与先前所给出的同名原始操作相同; 它不论参数为何都返回一个特定的对象, 而在这种情况下参数是当前环境. 其定义是相同的:"
      (FRule1 (F '(@ (mu CONSTANT) (seq (seq CONSTANT x) e))) (F 'x))
      "{译注: 从这里开始, 原文将原始操作写作" (F '(mu CONSTANT)) "等, 而" (SecRef "5.1") "写作" (F '(rho CONSTANT))
      ". 按照意义函数的定义, 应该使用" $rho ".}")
   (P "环境从不会是" $bottom ", 所以没有必要以参数未定义时会发生什么来限定这个定义或者大多数其他定义.")
   (P "另一个简单的原始操作是为变量引用所生成的选择子:"
      (FRule1 (F '(@ (mu s) (seq (_ x 1) ... (_ x n)))) (F '(_ x s)))
      "该选择子表示访问 (扁平的) 环境中一个特定的值所需要的单个索引.")
   (P (Code "CLOSE") "原始操作多少要更加复杂:"
      (FRule (F '(@ (mu CLOSE) (seq (seq CLOSE x (seq (_ s 1) ... (_ s n))) e)))
             (F '(seq CLOSURE x (seq (@ (_ s 1) e) ... (@ (_ s n) e)))))
      (Code "CLOSE") "创建一个闭包对象, 其自身是一个名为" (Code "CLOSURE") "的元复合函数. 这个新函数携带着函数体" $x
      ", 以及环境的一个子序列. 这个子序列包含该函数的自由变量的值. 该子序列由" (Code "CLOSE") "函数之内的选择子序列"
      (F '(seq (_ s 1) ... (_ s n))) "确定.")
   (P "当" (Code "CLOSURE") "函数随后被应用于一个参数的序列时, 这些参数被拼接到所保存的值之上以形成新的环境. 体" $x "被应用于这个环境:"
      (FRule (F '(@ (mu CLOSURE) (seq (seq CLOSURE x (seq (_ x 1) ... (_ x n))) (seq (_ y 1) ... (_ y m)))))
             (F '(@ x (seq (_ x 1) ... (_ x n) (_ y 1) ... (_ y m)))))
      (Code "CLOSURE") "必须对" $bottom "敏感, 因为其参数是一个参数值的序列, 从而可能是" $bottom ".")
   (P "通过对选择子序列" (F '(seq (_ s 1) ... (_ s n))) "对环境" $e "的应用的微代码支持, "
      (Code "CLOSE") "操作或许可以更快, 其方式使得不再需要" $e "的多个副本. {译注: 原文此处写作" (Q "would be required")
      ", 从上下文来看应为不需要.} 那么, 原始操作" (Code "CLOSE") "可以更加简洁地定义为:"
      (FRule (F '(@ (mu CLOSE) (seq (seq CLOSE x (seq (_ s 1) ... (_ s n))) (seq (_ x 1) ... (_ x m)))))
             (F '(seq CLOSURE x (seq (_ x (_ s 1)) ... (_ x (_ s n))))))
      "在FFP机器上实现它的一种直接的方法是将选择子" (F '(_ s 1)) "到" (F '(_ s n)) "广播给元素" (F '(_ x 1)) "到"
      (F '(_ x m)) ", 而" (Em "没有") "被选择的元素会简单地擦除它们自己, 从而就地构造出环境.")
   (P (Code "TEST") "原始操作类似于先前所展示的" (Code "COND") "原始操作. 唯一的不同之处是子表达式的次序:"
      (FRule (F '(@ (mu TEST) (seq (seq TEST (_ x 1) (_ x 2) (_ x 3)) e)))
             (F '(@ (@ TEST1 (seq (_ x 1) (_ x 2) (@ (_ x 3) e))) e)))
      (Code "TEST") "原始操作的" (Em "测试") "部分出现在" (I "then") "和" (I "else") "部分的右边而非左边; 这最小化了" $e
      "必须移动的距离, 从而减少了存储管理的开销. " (Q "辅助") "原始操作" (Code "TEST1") "与先前所展示的" (Code "COND1")
      "几乎相同:"
      (FRule (F '(@ (mu TEST1) (seq (_ x 1) (_ x 2) b)))
             (IfThenElse 'b '(_ x 1) '(_ x 2))))
   (P "最后, " (Code "APPLY") "安排对函数表达式和参数表达式的求值, 以及随后函数值对参数值的应用. " (Code "APPLY")
      "也是引入并发的地方, 因为函数及其参数被允许并行地执行:"
      (FRule (F '(@ (mu APPLY) (seq (seq APPLY f (seq (_ x 1) ... (_ x n))) e)))
             (F '(@ (@ f e) (seq (@ (_ x 1) e) ... (@ (_ x n) e)))))
      (F 'f) "和" (F '(_ x i)) "对" $e "的应用是最内层的应用, 因而可以并行地进行. 然而, 应用序得到了保持, "
      "因为外层的应用 (函数对参数序列的应用) 直到函数及其所有参数都已经被完全归约之后才能进行. "
      "因此, 程序员可以依赖应用序来控制并行性.")
   (P "顺带一提, 尾调用在这里如其应当地那样得到了优化, 即一旦作出了应用, 字符串之中就不包含任何对于进一步的求值来说不必要的东西. "
      "这是复制环境以及归约机制的直接结果, 其允许我们完全避免创建栈帧.")
   (Sec "5.3" "环境修剪")
   (P "字符串归约机制的代价之一是, 环境或其内容的任何部分都不能被使用该环境的不同子表达式共享. "
      "也就是说, 在机器上执行的每个子表达式都必须拥有环境的它自己的副本. 这被并行求值的好处所抵消; "
      "拥有自己的副本使得每个表达式都可以在不受其他表达式干扰的情况下进行. 此外, 平均而言, 环境看起来相对较小, "
      "并且并不经常包含过大的元素. 不过, 某些环境可能足够大, 以至于复制它们并为它们用掉空间的开销可能会超过从并行求值中所获得的. "
      "本节通过引入一种允许发生最少可能的复制的技术来处理这个问题.")
   (P "值得注意的是, 通过使用显示闭包, 即只包含自由变量的值的闭包, 某些复制已经被避免了. "
      "这显然比像在基于堆的系统中所做的那样与闭包一起保持整个环境要好. "
      "然而, 每当以上的归约规则创建环境的多个副本时, 都有可能复制了比必要的更多的东西.")
   (P "例如, " (Code "APPLY") "的归约规则要求" $e "的" (&+ $n $1) "个副本, 其中" $n
      "是参数表达式的数目. 通常, 函数表达式和参数表达式中的每一个都只能使用存储在环境中的值的一个子集. "
      "如果每个表达式都能在只包含那些可能会被引用的值, 即该表达式的自由变量的值的环境中求值, 那会更好. "
      "从环境中移除不需要的元素的过程在这里被称为" (Em "修剪")
      "环境. 修剪发生在表示Scheme表达式的FFP函数被应用于环境之前, 从而该表达式会在可能的最小环境中求值. 一个新的FFP原始操作"
      (Code "TRIM") "执行这种修剪.")
   (SSec "5.3.1" "翻译")
   (P (Code "TRIM") "函数具有形式" (F '(seq TRIM x (seq (_ s 1) ... (_ s n)))) ". {译注: 原文此处写作"
      (F '(seq TRIM (seq (_ s 1) ... (_ s n)))) ", 漏掉了要在修剪后的环境中求值的" $x ".} 它以类似于" (Code "CLOSE")
      "操作的方式工作. 当然, 它并不创建闭包对象, 但是它的确由存储在它之内的选择子集合" (F '(_ s 1)) "到" (F '(_ s n))
      "来创建传递给它的当前环境的一个子序列. 在这种情况下, 选择子表示的是任意表达式的自由变量的集合, 而不仅仅是"
      (Code "lambda") "表达式的. 然而, 翻译出人意料地直接, 因为我们已经有了寻找自由变量并选择它们的值的机制.")
   (P "这个编译器并不只在编译" (Code "lambda") "表达式时确定自由变量, 而是确定" (Em "所有") "表达式的自由变量. "
      "除了之前的编译器所生成的函数之外, 它还由自由变量的集合为每个表达式生成一个" (Code "TRIM") "函数. 它仍然可以使用相同的"
      (Code "find-free") "定义, 该函数碰巧对于所有表达式都有定义, 而不仅仅是对于" (Code "lambda") "表达式.")
   (P "为了生成" (Code "TRIM") "函数而给编译器增加的复杂性, 在某种程度上由对变量和" (Code "lambda")
      "表达式的简化了的编译得到补偿. 对于任何变量, 该变量的自由变量的集合只包含该变量本身. 也就是说, 对于变量" $x ", "
      (app (Mi "free") $x) "是只包含" $x "的集合. 这意味着修剪为只包含自由变量的环境只包含一个元素, 即该变量的值. "
      "因此, 为所有的变量都生成选择子" (Code "1") ", 而编译时的查找是不必要的.")
   (P "对于" (Code "lambda") "表达式, 环境已经被外围的" (Code "TRIM") "函数修剪过了, 所以之前由" (Code "CLOSE")
      "函数执行的修剪不再是必要的.")
   (P "编译器的代码如下. {原注: 任何仔细查看为这个编译器所给出的代码的人, 就像对" (SecRef "4.4")
      "的编译器那样, 都会注意到编译算法对于程序的嵌套层次来说是二次的, 因为" (Code "find-free") "在每个层次上都被调用, 而"
      (Code "find-free") "自身从该层次开始遍历程序. 以两趟线性的遍历来进行编译是直接的: 一趟确定自由变量, 一趟生成代码. "
      "使用两趟的算法会使这里的呈现变得复杂, 因为更慢的一趟算法既更短也更简单.}"
      (CodeB "(define compile
  (lambda (x e)
    (let ([free (find-free x '())])
      (sequence
       'TRIM
       (cond
         [(symbol? x) 1]
         [(pair? x)
          (record-case x
            [quote (obj) (sequence 'CONSTANT obj)]
            [lambda (vars body)
             (sequence
              'CLOSE
              (compile body (append free vars)))]
            [if (test then else)
             (sequence
              'TEST
              (compile then free)
              (compile else free)
              (compile test free))]
            [else
             (sequence
              'APPLY
              (compile (car x) free)
              (apply sequence
                     (map (lambda (x) (compile x free))
                          (cdr x))))])]
         [else (sequence 'CONSTANT x)])
       (apply sequence
              (map (lambda (x) (compile-lookup x e))
                   free))))))"))
   (SSec "5.3.2" "求值")
   (P "唯一的新的原始操作" (Code "TRIM") "完成了前一节的" (Code "CLOSE") "操作的部分工作. 并且, 因为现在" (Code "TRIM")
      "做了这些工作, " (Code "CLOSE") "就不做了. 这两个原始操作的归约规则展示如下; 其他规则都没有改变 "
      "(只是用于变量求值的完整的选择子规则不再是需要的, 因为所生成的唯一的选择子是选择子" (Code "1") "):"
      (FRules
      (Rl (F '(@ (mu TRIM) (seq (seq TRIM x (seq (_ s 1) ... (_ s n))) e)))
             (F '(@ x (seq (@ (_ s 1) e) ... (@ (_ s n) e)))))
      (Rl1 (F '(@ (mu CLOSE) (seq (seq CLOSE x) e))) (F '(seq CLOSURE x e)))))
   (P "就像对于前一节的" (Code "CLOSE") "操作那样, FFP机器可以以专门的微代码支持更加高效地执行" (Code "TRIM") "操作. 因此, "
      (Code "TRIM") "可以定义为:"
      (FRule (F '(@ (mu TRIM) (seq (seq TRIM x (seq (_ s 1) ... (_ s n))) (seq (_ x 1) ... (_ x m)))))
             (F '(@ x (seq (_ x (_ s 1)) ... (_ x (_ s n)))))))
   (P "也应该注意到, 仍然发生了比严格必要的更多的复制, 因为" (Code "TRIM")
      "操作与其他操作分开执行, 并且是在某些复制已经完成之后执行的. 此外, 为每个表达式引入一个" (Code "TRIM")
      "函数实际上使得归约步骤的数目翻倍. 修剪可以转而由每个操作执行, 从而节省额外的归约步骤并减少复制的数量. 例如, "
      (Code "APPLY") "函数可以为每个子表达式纳入一个选择子的序列, 并使用这些序列来修剪它为这些子表达式所创建的环境:"
      (let ()
        (define (pair x p) `(seq ,x (seq (_^ s 1 ,x) ... (_^ s ,p ,x))))
        (define (sel x p) `(@ ,x (seq (_ y (_^ s 1 ,x)) ... (_ y (_^ s ,p ,x)))))
        (FRule (F `(@ (mu APPLY)
                      (seq (seq APPLY ,(pair 'f 'm)
                                (seq ,(pair '(_ x 1) '(_ p 1)) ... ,(pair '(_ x n) '(_ p n))))
                           (seq (_ y 1) ... (_ y q)))))
               (F `(@ ,(sel 'f 'm)
                      (seq ,(sel '(_ x 1) '(_ p 1)) ... ,(sel '(_ x n) '(_ p n)))))))
      "{译注: 原文在结果中漏掉了函数和参数序列之间的冒号.} 这在FFP机器上或许可以通过广播环境的元素来实现, "
      "正如要制作完整的副本那样. 为了修剪而插入的选择子序列会只选择并存储必要的元素. 这能够极大地改进性能, "
      "但是会使得每个原始操作的微代码变得复杂, 尽管不会超过以上的" (Code "APPLY") "原始操作.")
   (Sec "5.4" "赋值")
   (P "基于堆的系统中的赋值导致对于存储在堆中的环境结构的副作用. 基于栈的系统中的赋值导致对于存储在堆中的单单元盒子的副作用. "
      "在两种情况下, 策略都是改变一个由所有可能引用某个特定变量的代码所共享的结构. "
      "在FFP中, 没有办法执行副作用, 也没有办法 (或者需要) 指定一个对象必须被共享. 因为通信是一个RA局部的 (除了分割过程中), "
      "所以FFP机器不能直接支持结构共享或者对于共享结构的修改. 因此, 如果要支持结构共享, 对FFP机器和FFP的修改就是必要的.")
   (P "这里所提议的技术牵涉于使用一个附接到FFP机器的根T单元的外部存储, 并将这个外部存储用作堆. "
      "与该存储的通信会通过输入/输出通道进行, 而为了加载程序和返回结果, 这些通道本来就必须存在.")
   (SSec "5.4.1" "表示")
   (P "在FFP机器中, 序列的任何元素都能够以与任何其他元素一样快的速度访问, 假定该序列没有大到无法容纳在机器之内. "
      "许多其他操作也以常量时间发生, 诸如移除任何元素以及拼接两个序列. 这使得序列成为FFP机器上极其有用和高效的数据结构 "
      (Cites "Mag87") ". 序对, 列表和向量都可以容易地用序列表示, 只要不允许对这些对象的副作用. "
      "尽管Scheme系统通常的确允许对序对, 列表和向量的副作用, 但是副作用并不频繁. {译注: 原文此处将向量写作序列 ("
      (Q "sequences") ").} 如果系统的确允许对这些对象的副作用, 那么若不可变的版本能够得到更加高效的支持, "
      "就像它们在FFP机器上所能够的那样, 则包括不可变的版本就会是有价值的.")
   (P "FFP机器上的可变对象必须处于外部存储之中, 从而副作用是共享的. 每当该对象本来会出现在L阵列中时, "
      "它都被替换为指向外部存储的指针. 必须使得创建, 引用和改变外部存储中位置的操作可以为机器的微代码所用.")
   (P "特别地, 使用前一章的技术, 需要三种操作来支持赋值: 创建一个盒子 (" (Code "box") "), 解引用一个盒子 ("
      (Code "unbox") "), 以及改变一个盒子的内容 (" (Code "set-box!") "). 它们被用来实现新的FFP原始操作"
      (Code "BOX") ", " (Code "UNBOX") "和" (Code "SETBOX") ". {译注: 原文将最后一个操作交替地写作" (Code "set-box") ", "
      (Code "setbox") "和" (Code "set-box!") ", 这里统一为" (Code "set-box!") ".}")
   (SSec "5.4.2" "翻译")
   (P "翻译过程是" (SecRef "4.5") "和" (SecRef "5.3") "的翻译过程的直接合并. 最有趣的修改是由" (Code "make-boxes")
      "生成的, 将由" (Code "CLOSE") "原始操作存储在闭包之中的函数序列. 这个序列逐个元素地应用于闭包的参数, "
      "而每个元素要么是恒等函数" (Code "ID") ", 要么是创建盒子的函数" (Code "BOX")
      ". 这就是前一章中为特定的参数创建盒子的函数式等价物.")
   (P "支持赋值的编译器的代码如下. " (Code "find-free") "和" (Code "find-sets") "的代码在这里没有展示. " (SecRef "4.5")
      "中的版本是适合的, 尽管如同在" (SecRef "5.2") "中对" (Code "find-free") "所指出的那样, 这些版本处理了此刻并非语言的一部分的"
      (Code "call/cc") "表达式. {译注: 原文此处写作第5.3节的开头, 实际上这句话出现在" (SecRef "5.2.2") "中.}"
      (CodeB "(define compile
  (lambda (x e s)
    (let* ([free (find-free x '())]
           [sfree (set-intersect s free)])
      (sequence
       'TRIM
       (cond
         [(symbol? x)
          (if (set-member? x s)
              'UNBOX
              1)]
         [(pair? x)
          (record-case x
            [quote (obj) (sequence 'CONSTANT obj)]
            [lambda (vars body)
             (let ([sets (find-sets body vars)])
               (sequence
                'CLOSE
                (compile body
                         (append free vars)
                         (set-union
                          sets
                          sfree))
                (apply sequence
                       (make-boxes sets vars))))]
            [if (test then else)
             (sequence
              'TEST
              (compile then free sfree)
              (compile else free sfree)
              (compile test free sfree))]
            [set! (var x)
             (let ([n (compile-lookup var free)])
               (sequence
                'SETBOX
                n
                (compile x free sfree)))]
            [else
             (sequence
              'APPLY
              (compile (car x) free sfree)
              (apply sequence
                     (map (lambda (x) (compile x free sfree))
                          (cdr x))))])]
         [else (sequence 'CONSTANT x)])
       (apply sequence
              (map (lambda (x) (compile-lookup x e))
                   free))))))")
      (CodeB "(define make-boxes
  (lambda (sets vars)
    (map (lambda (x) (if (set-member? x sets) 'BOX 'ID))
         vars)))"))
   (P "函数" (Code "evaluate") "与之前所展示的略有不同, 即它向" (Code "compile")
      "传递一个额外的参数, 也就是被赋值的自由变量的集合:"
      (CodeB "(define evaluate
  (lambda (x)
    (ffp-eval (application (compile x '() '()) (sequence)))))"))
   (SSec "5.4.3" "求值")
   (P "以上的编译器生成了四种之前没有生成的原始操作: " (Code "ID") ", " (Code "BOX") ", " (Code "UNBOX") "和" (Code "SETBOX")
      ". 它们与修改过的" (Code "CLOSE") "和" (Code "CLOSURE") "原始操作, 以及" (Q "辅助") "原始操作" (Code "SETBOX1") "一起描述如下.")
   (P (Code "CLOSE") "现在携带着一个创建盒子的函数或者恒等函数的序列" (F 'b) ". 这个序列被直接放入由" (Code "CLOSE") "创建的"
      (Code "CLOSURE") "函数之中:"
      (FRule1 (F '(@ (mu CLOSE) (seq (seq CLOSE x b) e))) (F '(seq CLOSURE x e b)))
      (Code "CLOSURE") "在将参数序列拼接到所保存的绑定的序列末尾之前, 将这个创建盒子的函数或者恒等函数的序列应用于该参数序列:"
      (FRule (F '(@ (mu CLOSURE)
                    (seq (seq CLOSURE x (seq (_ x 1) ... (_ x n)) (seq (_ b 1) ... (_ b m)))
                         (seq (_ y 1) ... (_ y m)))))
             (F '(@ x (seq (_ x 1) ... (_ x n) (@ (_ b 1) (_ y 1)) ... (@ (_ b m) (_ y m))))))
      "{译注: 原文漏掉了" (F '(seq (_ x 1) ... (_ x n))) "之后的逗号.} 既然赋值是不频繁的, 一种值得进行的优化是, 每当每个函数都是恒等函数时, 避免生成创建盒子的函数或者恒等函数的序列" (F 'b)
      ". 也就是说, 每当" (Code "lambda") "表达式的形式参数都没有被赋值时, 就应该略去装盒/恒等函数的序列. "
      "这会需要增加不期望该序列存在的新的" (Code "CLOSE") "和" (Code "CLOSURE") "原始操作.")
   (P "原始操作" (Code "ID") "与" (SecRef "5.1") "所描述的相同: {译注: 原文此处写作第5.2节.}"
      (FRule1 (F '(@ (mu ID) x)) (F 'x)))
   (P (Code "BOX") ", " (Code "UNBOX") "和" (Code "SETBOX") "依赖于机器所支持的" (Code "box") ", " (Code "unbox") "和"
      (Code "set-box!") "操作. " (Code "SETBOX") "使用一个" (Q "辅助") "原始操作" (Code "SETBOX1")
      "以在执行赋值之前对其参数求值; 对" (Code "set-box!") "的微代码调用实际上发生在" (Code "SETBOX1") "之中:"
      (FRules
      (Rl1 (F '(@ (mu BOX) x)) (app (Tt "box") $x))
      (Rl1 (F '(@ (mu UNBOX) (seq b))) (app (Tt "unbox") $b))
      (Rl (F '(@ (mu SETBOX) (seq (seq SETBOX s x) e)))
             (F '(@ SETBOX1 (seq (@ s e) (@ x e)))))
      (Rl1 (F '(@ (mu SETBOX1) (seq b x))) (appl (Tt "set-box!") $b $x))))
   (Sec "5.5" "延续")
   (P "延续对象体现了程序执行过程中某一点处的" (Q "计算的剩余部分")
      ". 在基于堆的系统中, 计算的剩余部分由一个指向堆上分配的控制栈的链接完全指定. "
      "在基于栈的系统中, 计算的剩余部分由控制栈的一个副本完全指定. 在两种情况下, 栈都包含了充分的信息, "
      "以正确的环境或者变量绑定以及指定了接下来要做什么的正确的返回地址来继续计算. "
      "碰巧, 在FFP机器上的FFP的字符串归约实现中, 我们有一个具有同样信息的数据结构: L阵列.")
   (P "L阵列在任何时候都包含着一个表示当前程序的字符串. 当前程序与原来的程序相同, "
      "只是某些子表达式已经被求值, 或者说被归约到了等价的表达式. 换言之, 当前程序包含着" (Q "程序的剩余部分")
      ", 其隐式地指定了我们恰好需要的东西: " (Q "计算的剩余部分")
      ". 有鉴于此, 在抽象的意义上, 延续的实现是直接的. 延续对象就是表示当前程序的字符串的一个副本, 或者说快照. "
      "这完全类似于前一章为基于栈的系统所描述的快照延续.")
   (SSec "5.5.1" "翻译")
   (P (Code "call/cc") "的加入所要求的对编译器的修改是平凡的. 只生成了一个新的FFP原始操作, 即元复合函数" (Code "CALLCC") ". "
      (Code "CALLCC") "具有形式"
      (MB (F '(seq CALLCC x)) ",")
      "其中" $x "是传给" (Code "call/cc") "形式的参数的编译结果.")
   (P "函数" (Code "find-free") "和" (Code "find-sets") "没有在下面展示, 因为它们可以与" (SecRef "4.5") "中所定义的相同."
      (CodeB "(define compile
  (lambda (x e s)
    (let* ([free (find-free x '())]
           [sfree (set-intersect s free)])
      (sequence
       'TRIM
       (cond
         [(symbol? x)
          (if (set-member? x s)
              'UNBOX
              1)]
         [(pair? x)
          (record-case x
            [quote (obj) (sequence 'CONSTANT obj)]
            [lambda (vars body)
             (let ([sets (find-sets body vars)])
               (sequence
                'CLOSE
                (compile body
                         (append free vars)
                         (set-union
                          sets
                          sfree))
                (apply sequence
                       (make-boxes sets vars))))]
            [if (test then else)
             (sequence
              'TEST
              (compile then free sfree)
              (compile else free sfree)
              (compile test free sfree))]
            [set! (var x)
             (let ([n (compile-lookup var free)])
               (sequence
                'SETBOX
                n
                (compile x free sfree)))]
            [call/cc (exp)
             (sequence
              'CALLCC
              (compile exp free sfree))]
            [else
             (sequence
              'APPLY
              (compile (car x) free sfree)
              (apply sequence
                     (map (lambda (x) (compile x free sfree))
                          (cdr x))))])]
         [else (sequence 'CONSTANT x)])
       (apply sequence
              (map (lambda (x) (compile-lookup x e))
                   free))))))"))
   (SSec "5.5.2" "求值")
   (P "唯一的新的FFP原始操作" (Code "CALLCC") "的归约规则是:"
      (FRule1 (F '(@ (mu CALLCC) (seq (seq CALLCC x) e))) (F '(@ CONTI (@ x e)))))
   (P (Code "CALLCC") "引起对其参数的求值, 并引入一个新的原始操作" (Code "CONTI") ". 不幸的是, " (Code "CONTI")
      "不能像先前描述其他原始操作那样来描述. " (Code "CONTI")
      "需要来自FFP机器的特殊对待, 因为它不仅牵涉可归约应用中的符号, 而且牵涉表示当前程序的整个符号串. 这是因为"
      (Code "CONTI") "必须创建这个串的一个副本以存储在延续对象之中. 所以, 对于" (Code "CONTI") ", 我们必须考虑整个L阵列的内容.")
   (P "在" $x "对" $e "的应用完成之后, L阵列包含:"
      (MB (F `(str (math ,L) (@ CONTI v) (math ,R))) ",")
      "其中" L "是处于应用" (F '(@ CONTI v)) "左边的符号, 而" R "是处于该应用右边的符号. 这些就是从" (Code "call/cc")
      "表达式被求值的那一点处继续计算所需要的符号.")
   (P "该应用两边的符号都必须保存在延续对象之中, 从而它们可以在该延续对象之后被应用时恢复. "
      "一种可能性是将左边的符号收集到一个序列之中, 将右边的符号收集到另一个序列之中, 并创建一个包括这些序列的新的元复合函数"
      (Code "NUATE") ". 传给" (Code "CONTI") "的参数" $v "表示传递给" (Code "call/cc")
      "的函数参数, 所以它被应用于该延续. 在创建" (Code "NUATE") "函数并将" $v "应用于它之后, L阵列包含:"
      (MB (F `(str (math ,L) (@ v (math ,$NUATE)) (math ,R))))
      "{译注: 原文此处以及下面的" $NUATE "都没有逗号. 另外, 严格说来, 按照" (Code "CLOSURE") "的规则, 函数应该被应用于参数的序列, 所以这里的参数应为" (F `(seq (math ,$NUATE)))
      ".}")
   (P "现在, 当" (Code "NUATE") "函数在最内层的应用中被识别出来时, 就会发生相反的过程. 在这一点处, L阵列包含:"
      (MB (F `(str ... (math ,s^-1) (@ NUATE (seq (math ,$NUATE) (seq v))) (math ,s^+1) ...)))
      "通过删除围绕着" (Code "NUATE") "应用的符号, 与" (Code "NUATE") "函数存储在一起的符号被恢复到L阵列. 另外, 传递给"
      (Code "NUATE") "的参数" $v "被放置在两集符号" L "和" R "之间, 即原来的" (Code "CALLCC")
      "应用所处的位置. 在这样做之后, L阵列包含:"
      (MB (F `(str (math ,L) v (math ,R)))))
   (P "这个解决方案有一个主要的缺陷. 两集符号" L "和" R "包括了原子, 序列的尖括号以及应用的圆括号. 除非" (Code "CALLCC")
      "应用自身就是整个程序 (也就是说, 左边或者右边没有符号), 否则左边的某些左括号会与右边的右括号匹配. "
      "简单地拾取这些符号, 并将它们放入分开的序列之中, 会使得序列没有恰当地嵌套.")
   (P "对于这个问题的最简单的解决方案是在构建延续时将尖括号和圆括号转换为某种其他的符号, 并在调用延续时将它们转换回来. "
      "{译注: 这种转换需要能够嵌套. 当被捕获的字符串本身已经包含先前的延续时, 其中已经转换过的符号必须再转换一层, 而恢复时每次只去掉一层; "
      "否则, 恢复外层的延续会使内层延续所保存的括号也变回真正的括号, 而它们并不配对. 我们实现了这个模型, 对此进行了测试.}")
   (P "另一种解决方案是将符号的序列存储在外部存储之中, 也许就是用于可变对象的同一个存储. "
      "这个存储不需要赋予特定的符号任何意义, 因为它不会执行归约. 尽管这会需要大量的I/O, "
      "但是它会削减创建延续时的存储管理开销, 并且减少由延续对象所占据的存储的数量.")
   (P "顺带一提, 其值存储在外部存储中的被赋值的变量由这种解决方案正确地处理. 延续应该只包含控制信息, 而不包含绑定信息; "
      "在延续被创建之后但是在它被调用之前对变量作出的赋值, 不应该被对该延续的调用所撤销. 在基于堆的系统中, "
      "这由赋值改变的是堆上分配的环境这一事实来保证, 而在基于栈的系统中, 它们改变的是堆上分配的盒子. "
      "在这个系统中, 它们改变的是存储在机器之外的盒子, 而只有未被赋值的 (不可改变的) 值存储在字符串之中. "
      "所以, 当该字符串被恢复时, 它恢复的是没有改变的值, 而非可赋值的值.")))
