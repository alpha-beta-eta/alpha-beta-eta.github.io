#lang racket
(provide jgs_p3)
(require "jgs_defs.rkt")
(define (Prime x) (Msup x $prime))
(define :S^ (Prime :S))
(define :h^ (Prime :h))
(define :t1^ (Prime (Tt "t1")))
(define :t2^ (Prime (Tt "t2")))
(define :t3^ (Prime (Tt "t3")))
(define :exp (Tt "exp"))
(define :env (Tt "env"))
(define :eval (Tt "eval"))
(define :pgm (Tt "pgm"))
(define :inp (Tt "inp"))
(define $exp (It "exp"))
(define $Value (Rm "Value"))
(define $u_brace (Mo "&UnderBrace;" #:attr* '((stretchy "true"))))
(define (Progs L) (: L (Mtext "-程序")))
(define (Quo a b) (Munder (Munder a $u_brace) b))
;typewriter terms: \ is a lambda, => an arrow, f_n and x_1 are subscripted, ' is a prime
(define (Lt str)
  (define (sub s)
    (if (regexp-match? #rx"^[0-9]$" s) (Mn s) (It s)))
  (define (tt s) (Tt (string-replace s " " "&nbsp;")))
  (define (aux s)
    (cond ((string=? s "") '())
          ((regexp-match #px"^\\\\(.*)$" s)
           => (lambda (m) (cons $lambda (aux (cadr m)))))
          ((regexp-match #px"^\\s*=>\\s*(.*)$" s)
           => (lambda (m) (cons $=> (aux (cadr m)))))
          ((regexp-match #px"^([A-Za-z]+)_([a-z0-9])(.*)$" s)
           => (lambda (m) (cons (Msub (Tt (cadr m)) (sub (caddr m))) (aux (cadddr m)))))
          ((regexp-match #px"^((?:(?!\\s*=>)(?![A-Za-z]+_[a-z0-9])[^\\\\A-Za-z]|(?![A-Za-z]+_[a-z0-9])[A-Za-z]+)+)(.*)$" s)
           => (lambda (m) (cons (tt (cadr m)) (aux (caddr m)))))
          (else (error 'Lt "~s" s))))
  (apply : (aux str)))
(define-syntax-rule (Lts str ...) (Lines (Lt str) ...))
;reduction chains: first line, then lines starting with an arrow
(define (Chain x . x*)
  (apply Lines x (map (lambda (y) (: $=> (Lt y))) x*)))
(define (Sq . x*) (bra0 (apply &cm x*)))
(define (NT s) (ang0 (Rm s)))
(define (Alt . x*) (apply (&split 1) x*))
(define (Gram . row*)
  (MB (apply Tab #:attr* '((columnspacing "0.8em 0.8em 2em")) "left center left left"
             (map (lambda (r)
                    (list (car r) (cadr r) (caddr r)
                          (if (null? (cdddr r)) "" (Txt (cadddr r)))))
                  row*))))
(define-syntax-rule (Tvec x) (Oline x))
(define ~v (Oline :v))
(define (~v_ i) (Msub (Oline :v) i))
(define w_l (Msub $w $ell))
(define c_l (Msub $c $ell))
(define :bb (Tt "bb"))
(define bb_l (Msub :bb $ell))
(define (Ev e) (: :eval (&db0 e)))
(define (T a) (: $t (&db0 a)))
(define $i+1 (&+ $i $1))
(define (tm p . x*) (apply appl (Msub $t p) x*))
(define $d_1..n (&cm $d_1 $..h $d_n))
(define (Ty s) (It s))
(define (Items . x*) (apply Ul x*))
;labels in figures
(define (:lab x y #:anchor [a "middle"] . x*)
  (keyword-apply :math '(#:anchor #:w) (list a 220) x y x*))
;program p in S compiled by h' (left), result (right)
(define (boot S mid out)
  (diagram 640 104
           (:tee 170 6 :S^ :T :S)
           (:tee 310 6 :S^ :T :T)
           (:tee 240 34 S :T :T)
           (:lab 200 48 #:anchor "end" "高层编译器" :h^ "&nbsp;" $in)
           (:lab 270 76 #:anchor "end" "低层编译器" mid "&nbsp;" $in)
           (:lab 392 48 #:anchor "start" $ni "&nbsp;低层编译器" out)))
(define (one-tee S L . lab*)
  (diagram 400 72
           (:tee 200 6 S :T L)
           (apply :lab 190 20 #:anchor "end" lab*)))
(define jgs_p3
  (list
   (Ch "3" "编程语言与解释器")
   (Sec "3.1" "解释器, 编译器, 与运行时间")
   (P "给一门编程语言以语义, 就是系统地为该语言的每个程序指派一个含义.")
   (SSec "3.1.1" "操作语义")
   (P "这里我们通过给出一个" :S "-程序的" (Em "解释器") ", 即一个用来执行" :S "-程序的程序, "
      "来定义语言" :S "中程序的含义. 这提供了一种非常具体的, 面向计算机的语义. "
      "用解释器来定义语言已有多年历史, 例如Lisp " (Cites 181) ", lambda演算 " (Cites 162)
      ", 以及作为语言定义的一般形式系统 " (Cites 25) ".")
   (P "操作语义还有更抽象的版本, 著名的有Plotkin的" (Em "结构操作语义") " " (Cites 220)
      ", 以及Kahn的" (Em "自然语义") " " (Cites 142)
      ". 在这些系统中, 一个语言定义是一集足以执行程序的公理和推理规则. "
      "作为语言定义, 它们比解释器有一些优势: 它们更紧凑; 它们更少依赖于当前的计算机体系结构 "
      "(例如, 可以避免由大多数计算机的顺序本性引起的任意决定); 它们的数学性质更容易分析; "
      "而且它们看起来更适合描述并行进程之间的通信.")
   (P "另一方面, 如何在当前的计算机上高效地实现结构操作语义或自然语义仍不清楚, "
      "尽管最近已有进展 " (Cites 142 110) ". 公理语义和代数语义似乎不那么适合自动化, "
      "尽管二者都曾被用作编写正确编译器的指导原则.")
   (SSec "3.1.2" "编程语言")
   (P "令" (Progs :L) "表示语言" :L "中句法正确的程序的集合. 和" (SecRef "1")
      "一样, 我们定义程序" (&in :p (Progs :L)) "的含义为"
      (MB (&: (den :p :L) (&-> (Tt "input") (Tt "output"))) ".")
      "也就是说, 程序" :p "的含义是它所计算的输入-输出函数.")
   (SSec "3.1.3" "解释器")
   (P "令" :L "是一门(实现)语言, " :S "是一门(源)语言. 语言" :S "的一个解释器" (&in :int (Progs :L))
      "有两个输入: 要执行的" (Em "源程序") (&in :p (Progs :S)) ", 以及源程序的输入数据"
      (&in :d $D) ". 在" :L "-机器上以输入" :p "和" :d "运行该解释器, 产生的结果必须与在"
      :S "-机器上以输入" :d "运行" :p "相同.")
   (P "更确切地说, " :L "-程序" :int "是" :S "的一个" (Em "解释器") ", 如果对于每个"
      (&in :p (Progs :S)) "和每个" (&in :d $D) ","
      (MB (&= (Run1 :p :S :d) (Run :int :L :p :d)) ".")
      "我们用符号")
   (diagram 460 72
            (:ibox 20 8 :S :L)
            (:math 60 36 #:anchor "start" #:w 390
                   (: $= (setI :int (: $forall (&cm :p :d) $. (&= (Run1 :p :S :d) (Run :int :L :p :d)))))))
   (P "来表示用" :L "写成的" :S "的所有解释器的集合.")
   (SSec "3.1.4" "编译器")
   (P "现在令" :T "是一门(目标)语言. 从" :S "到" :T "的编译器" (&in :comp (Progs :L))
      "有一个输入: 要编译的" (Em "源程序") (&in :p (Progs :S)) ". 以输入" :p "运行该编译器 (在"
      :L "-机器上) 必须产生一个" :target ", 使得在" :T "-机器上运行" :target "的效果与在"
      :S "-机器上运行" :p "相同.")
   (P "更确切地说, " :L "-程序" :comp "是从" :S "到" :T "的一个" (Em "编译器") ", 如果对于每个"
      (&in :p (Progs :S)) "和每个" (&in :d $D) ","
      (MB (&= (Run1 :p :S :d) (Run1 (Run1 :comp :L :p) :T :d)) ".")
      "我们用符号")
   (diagram 560 72
            (:tee 20 8 :S :T :L)
            (:math 146 22 #:anchor "start" #:w 410
                   (: $= (setI :comp (: $forall (&cm :p :d) $. (&= (Run1 :p :S :d) (Run1 (Run1 :comp :L :p) :T :d)))))))
   (P "来表示用" :L "写成的从" :S "到" :T "的编译器的集合.")
   (SSec "3.1.5" "编译")
   (P "设给定了一集" :S "-程序, 其性质不加说明. 这个集合可以表示为")
   (diagram 60 64 (:progs 16 4 :S))
   (P "设我们还有一个用" :L "写成的, 从源语言" :S "到目标语言" :T "的编译器" :comp
      ". 那么我们就能进行翻译 (假定" (Progs :L) "可以执行). 这一情形可以用下图描述")
   (diagram 520 130
            (:progs 176 6 :S)
            (:tee 204 34 :S :T :L)
            (:progs 316 6 :T)
            (:lab 170 34 #:anchor "end" "源程序&nbsp;" $in)
            (:lab 350 34 #:anchor "start" $ni "&nbsp;目标程序")
            (:seg 260 108 260 94 #:arrow? #t)
            (:lab 260 118 "编译器"))
   (SSec "3.1.6" "解释的层次")
   (P "这样的图可以看作是在描述" (Q "计算机的运行") ". 例如, 设一个Lisp系统 (称为" :L
      ") 由一个用Sun RISC机器码 (称为" :M ") 写成的解释器以解释方式处理. 机器码本身由中央处理器 (称为"
      :C ") 处理, 因此涉及两层解释, 如下图所示:")
   (diagram 60 180 (:progs 16 4 :L) (:ibox 16 60 :L :M) (:ibox 16 116 :M :C))
   (P "以解释方式实现语言的主要问题在于, 被解释程序的" (Q "自然")
      "运行时间必须乘以解释器所用的基本周期时间. 为了拥有一门强大而富于表达力的语言, "
      "一层解释的这种代价很可能是可以接受的 (Lisp自诞生之初就是如此). "
      "另一方面, 如果使用若干层解释器, 每一层新的解释都会把时间乘上一个可观的常数因子, "
      "因而总时间可能会过长. 如果有太多的解释器, 每个解释下一个, 那么编译显然更可取.")
   (SSec "3.1.7" "程序的运行时间")
   (P "我们研究直接在机器上执行一个程序与借助解释器执行它之间的时间差别. 也就是说, 我们研究解释的代价.")
   (P "对于许多编程语言, 我们能以合理的精度预测在计算机上的实际运行时间. 例如, "
      "(执行程序所需的)基本操作的" (Em "数目") "就是对时间的一个良好估计.")
   (P "为使其更具体, 设算术表达式" :exp "包含" $c "个常量, " $v "个变量, 以及" $m
      "个加法或乘法. 求值" :exp "的时间的一种度量是" (&+ $c $v $m)
      ", 因为每个常量, 变量, 或运算符都需要访问一次. 按照这种度量, 求值" (Code "x+2*y")
      "需要5个时间单位.")
   (P "事实上, " (&+ $c $v $m) "大致正比于用机器码指令求值该表达式所需的时间. "
      "由于我们主要关心执行时间的增长率, 比方说时间" (&+ (&i* (Mn "10") $n) $5) "和"
      (&+ (&i* (Mn "10") $n) $8) "之间的差别是无关紧要的, 而" (&i* (Mn "10") $n) "和"
      (&i* (Mn "11") $n) "之间的差别则被认为是显著的.")
   (P "如果考虑一整个程序" :p "而不只是一个表达式, 我们就对所执行的每次变量访问, 函数调用, "
      "模式匹配, 算术运算, 逻辑运算各计一次.")
   ((Definition "3.1")
    "对于程序" :p "和输入" $d_1..n ", 令" (tm :p $d_1 $..h $d_n) "表示" :p "在" $d_1..n "上的"
    (Em "运行时间") ".")
   (SSec "3.1.8" "解释器的运行时间")
   (P "设给定了一门编程语言" :S ". 为了定义" :S "-程序执行的效果, 我们用某门已有的实现语言, 比方说"
      :L ", 为" :S "写一个解释器. 因而该解释器是一个" :L "-程序. 它的输入由" :S "-程序" :s
      " (通常以抽象句法树的形式) 连同" :s "的输入数据组成. "
      "我们现在用一门极其简单的表达式语言的一个(用ML写成的)解释器来举例说明.")
   (Hd "在上下文中求值表达式")
   (P "表达式" (&+ $x (&c* $2 $y)) "的值显然依赖于" $x "和" $y "的当前值. 更一般地说, 一个表达式" $e
      "只有在其中所有变量的当前值都已知时才能求值. 这些值可以用一个所谓的" (Em "环境")
      "来表示, 即一个函数" (&: :env (&-> (Ty "Variable") (Ty "Value"))) ". 例如, 如果"
      (&= (app :env $x) $5) "且" (&= (app :env $y) $7) ", 那么" (&+ $x (&c* $2 $y)) "在环境" :env "中的值就是"
      (&= (&+ $5 (&c* $2 $7)) (Mn "19")) ".")
   (P "因此, 带有变量的表达式的一个合适的求值函数具有类型"
      (MB (Tab "left center left"
               (list :eval $: (&-> (&c* (Ty "Expression") (Ty "Environment")) (Ty "Value")))
               (list :env $: (&= (Ty "Environment") (&-> (Ty "Variable") (Ty "Value"))))))
      "求值表达式的一种方法是" (Em "代入") ". 例如, 可以首先把每个变量代换为它在" :env
      "中绑定到的值, 然后应用" (SecRef "2.3") "的函数" (Code "neval")
      "来求值所得的常量表达式. 另一种做法是只在求值过程中需要时才做代入, 利用" :env
      "来得到变量的当前值. 这种方法见于以下ML程序, 其中" :eval "通过对表达式的句法递归来定义.")
   (CodeB "datatype exp =
    Num of int       (* Constant       *)
  | Var of string    (* Variable       *)
  | Add of exp * exp (* Addition       *)
  | Mul of exp * exp (* Multiplication *)

fun eval (Num n,       env) = n
  | eval (Var v,       env) = env(v)
  | eval (Add(e1, e2), env) = eval (e1, env) + eval (e2, env)
  | eval (Mul(e1, e2), env) = eval (e1, env) * eval (e2, env)")
   (P "例如, 如果" (&= :env (Sq (&\|-> $x $5) (&\|-> $y $7))) ", 那么" (&+ $x (&c* $2 $y)) "的求值如下进行:")
   (CodeB "eval(Add (Var \"x\", Mul (Num 2, Var \"y\")), env)
 = eval(Var \"x\", env) + eval(Mul (Num 2, Var \"y\"), env)
 = env(\"x\") + eval(Num 2, env) * eval(Var \"y\", env)
 = 5 + 2 * env(\"y\")
 = 5 + 2 * 7
 = 19")
   (Hd "解释器的运行时间")
   (P "现在考虑解释器" :eval "的运行时间. 由于" (Q "解释开销") ", 它超过了直接求值的运行时间"
      (&= (Msub $t :exp) (&+ $c $v $m)) ": 解释开销就是" :eval "把" :exp "分解为子表达式以及在" :env
      "中查找变量的值所需的额外的簿记时间.")
   (P "以" :p "和" $d_1..n "为输入时, 该解释器的运行时间近似为"
      (MB (&= (tm :int :p $d_1 $..h $d_n) (&d* $alpha (tm :p $d_1 $..h $d_n))) ",")
      "其中" $alpha "是一个只依赖于被解释的程序" :p "的因子.")
   (Hd "解释开销")
   (P "这样的开销对于各种各样的解释器来说是典型的. 我们将在下面看到, 对于上面的" :eval ", 因子" $alpha
      "介于3和5之间, 因而这就是" :eval "中" (Q "解释循环")
      "的开销. 对于现实的解释器, 解释开销可能大得多 (文献中报告过从3到200的因子), 取决于所实现的语言.")
   (Hd "详细的时间分析")
   (P "在解释器" :eval "中, 对源程序变量" :v "的访问是由应用" (Code "(env v)")
      "完成的. 略为乐观地假设这样一次应用需要1个时间单位. 那么, 一次源程序变量访问涉及一次调用, "
      "一次匹配, 一次对变量" :env "的访问, 一次对变量" :v "的访问, 以及一次应用, 总计5个时间单位.")
   (P "于是, 总时间对于常量是3 (一次调用, 一次匹配, 以及一次对变量" :n "的访问), 对于源程序变量是5 "
      "(一次调用, 一次匹配, 两次变量访问, 以及一次应用), 对于加法或乘法是5 (调用, 匹配, 两次变量访问, 以及"
      $+ "或" $c* "二者之一) 再加上求值参数的时间. 因此解释的总时间是:"
      (MB (&= (tm :int :exp) (&+ (&i* $3 $c) (&i* $5 $v) (&i* $5 $m))) ".")
      "因而我们可以把解释器的最大求值时间与" (Q "自然") "求值时间" (Msub $t :exp) "联系起来:"
      (MB (&<= (&c* $3 (Msub $t :exp)) (tm :int :exp) (&c* $5 (Msub $t :exp))) "."))
   (Sec "3.2" "无类型lambda演算: 句法与语义")
   (P "lambda记号由Alonzo Church " (Cites 47 48) " 在1930年代发展起来, "
      "既是书写表示函数的表达式的一种方式, 也是研究一个重要问题的媒介: 哪些函数可以由机械装置计算? "
      "(他的回答是: 能由lambda表达式说明的那些.) 从那时起, " (Em "lambda演算")
      "在数理逻辑领域内得到了广泛的研究. 它在计算机科学中也广为使用, 并且是Lisp, Scheme, "
      "以及大多数其他函数式编程语言 (包括ML, Miranda, 和Haskell) 的核心.")
   (SSec "3.2.1" "函数的lambda记号")
   (P "一个出发点是观察到单靠算术表达式不适合定义函数. 例如, 表达式" (: $n $!)
      "表示的究竟是阶乘函数本身 (类型为" (&: (: $n $!) (&-> $N:script $N:script)) "), 还是给定"
      $n "的当前值时它的值 (类型为" (&: (: $n $!) $N:script) "), 这并不清楚. 另一个问题是: 如果"
      (&+ $y^2 $x) "被视为一个二元函数, 那么" (app (par0 (&+ $y^2 $x)) (&cm $3 $4)) "的值应该是"
      (&= (Mn "13") (&+ (Msup $3 $2) $4)) "还是" (&= (Mn "19") (&+ (Msup $4 $2) $3)) "?")
   (P "这些问题可以通过使用记号" (: $lambda $x $. $exp) "表示一元函数来解决. " (Q $lambda) "是希腊字母"
      (Q "lambda") ", " $x "是" (Em "形式参数") ", " $exp "是函数的" (Em "体") ". 把这个函数应用于比方说值5, 即"
      (app (par0 (: $lambda $x $. $exp)) $5) ", 其求值方式是首先把" $exp "中" $x
      "的所有自由出现代换为5, 然后求值所得的表达式. " (Q "自由出现") "的定义见下一节.")
   (P "多元函数可以写成" (: $lambda (tu0 $x_1 $..h $x_n) $. $exp) "来定义. 使用这种记号, 我们可以把"
      (&+ $y^2 $x) "的两种不同解释定义为"
      (MB (eqn* ((app (par0 (: $lambda (tu0 $y $x) $. (&+ $y^2 $x))) (&cm $3 $4)) $= (Mn "13"))
                ((app (par0 (: $lambda (tu0 $x $y) $. (&+ $y^2 $x))) (&cm $3 $4)) $= (Mn "19"))))
      "这种记号可以扩充, 写成" (: $lambda (&: $x $A) $. $exp) "以给出" $x "的类型" $A ". 如果" $exp
      "具有类型" $B ", 那么" (: $lambda (&: $x $A) $. $exp) "就具有类型" (&-> $A $B) ". 多元函数可以写成"
      (MB (: $lambda (tu0 (&: $x_1 $A_1) $..h (&: $x_n $A_n)) $. $exp) ",")
      "它具有类型" (&-> (&c* $A_1 $..c $A_n) $B) ", 只要" $exp "具有类型" $B ".")
   (P "注意, 按照这些规则, " (: $lambda (tu0 (&: $x $A) (&: $y $B)) $. (&: $exp $C)) "具有类型"
      (&-> (par0 (&c* $A $B)) $C) ", 而表达式"
      (: $lambda (&: $x $A) $. $lambda (&: $y $B) $. (&: $exp $C)) "具有类型" (&-> $A (par0 (&-> $B $C)))
      ". 后者是前者的一个curry化的版本.")
   (P "从现在起我们只考虑无类型lambda演算, 因此不给表达式添加类型. 我们现在给出"
      (SecRef "2.2.1") "中的一些例子, 改写为lambda表达式:"
      (MB (Menclose #:attr* '((notation "box"))
                    (Lines
                     (&= (It "square") (: $lambda $x $. $x^2))
                     (&= $h (: $lambda (tu0 $m $n) $. (&+ $m $n)))
                     (&= $k (: $lambda (tu0 $m $n) $. (tu0 (&+ $m $n) (&- $m $n))))
                     (&= (It "twice") (: $lambda $f $. $lambda $x $. (app $f (app $f $x))))
                     (&= (It "add") (: $lambda $n $. $lambda $x $. (&+ $x $n)))))))
   (P "只包含变量, 抽象, 和应用的无类型纯lambda演算, 在数理逻辑中已由Church " (Cites 48) " 和Barendregt "
      (Cites 16) " 作了详尽的研究. 对于我们的迷你语言, 我们选择一种方言, 它扩充了数据值 "
      "(典型的是数或列表) 和条件表达式. 我们的论述有着不同的目标, 因而不如Church和Barendregt的那样形式化.")
   (SSec "3.2.2" "lambda演算的句法")
   (P "我们的无类型lambda演算变体的抽象句法由下面的文法定义. 为一般起见, 可能的常量值的集合" (NT "Constant")
      "以及其上的操作的集合" (NT "Op") "没有指明: 各种方言会有自己的数据域. 在我们的例子中, "
      (NT "Const") "将是自然数, " (NT "Op") "将是算术运算.")
   (Gram (list (NT "Lam") $::= (NT "Constant") "常量")
         (list "" $\| (NT "Var") "变量")
         (list "" $\| (Alt (NT "Lam") (NT "Lam")) "应用")
         (list "" $\| (: $lambda (NT "Var") $. (NT "Lam")) "抽象")
         (list "" $\| (Alt :if (NT "Lam") :then (NT "Lam") :else (NT "Lam")) "条件")
         (list "" $\| (Alt (NT "Op") (NT "Lam") $..h (NT "Lam")) "基本应用"))
   (Hd "例子")
   (P "和之前的讨论一样, 我们只在需要消除歧义时才加括号, 例如把" (Code "f(x)") "写成" (Code "f x")
      ", 把" (Code "(f(x))(y)") "写成" (Code "f x y") ". 注意, 像" (Code "+")
      "这样的运算符本身就是一个lambda表达式. 因此" (Code "(5+6)") "形式上应该写成" (Code "(+ 5 6)")
      ", 但是在能使例子更清楚的地方, 我们会使用通常的中缀记号. 在表达式" (Lt "---\\x.---") "中, "
      (Lt "\\x") "这一部分被理解为作用于" (Q "点") "右边的" (Em "最长") "的完整表达式."
      (MB (Tab #:attr* '((columnspacing "2em")) "left left"
               (list :x "")
               (list :5 "")
               (list (Lt "+ 5 x") (Txt "(即通常记号下的" (Lt "5 + x") ")"))
               (list (Lt "\\x.x + 1") "")
               (list (Lt "(\\y.(\\x.x/y)6)2") "")
               (list (Lt "if x=y then x+y else x-y") ""))))
   (SSec "3.2.3" "求值lambda表达式")
   (P "求值一个lambda表达式很简单: 表达式通过一系列" (Em "归约")
      "被反复重写, 直到得到最终答案为止 (如果能得到的话). 我们写" (&=> :M :P) "来表示lambda表达式" :M
      "可以归约 (或者说重写) 为lambda表达式" :P ".")
   (P "变量" :x "在一个lambda表达式中的一个" (Em "出现") "是" (Em "绑定") "的, 如果它在形如"
      (Lt "\\x. ...") "的子表达式之内. 例如, " :x "的出现在" (Lt "\\x.x") "中是绑定的, 但在" (Lt "\\y.x") "中不是.")
   (P "变量" :x "在一个lambda表达式中的一个" (Em "出现") "是" (Em "自由") "的, 如果它不是绑定的. 例如, "
      :x "的出现在" (Lt "\\y.x") "中是自由的, 但在" (Lt "\\x.x") "中不是.")
   (P "一个" (Em "变量") :x "在一个lambda表达式中是" (Em "自由") "的, 如果它有一个自由出现. 例如, "
      :x "在" (Lt "\\y.x(\\x.x)") "中是自由的, 但在" (Lt "\\y.\\x.x") "中不是.")
   (P "我们用一种特殊的记号表示" (Em "代换") ". 当" :N "和" :M "是lambda表达式时, " (Lt "[N/x]M")
      "是把" :M "中" :x "的所有自由出现代换为" :N "的结果.")
   (SSec "3.2.4" "lambda演算的归约规则")
   (Dl
    (Dt (Em $alpha "转换") ": " (Lt "\\x.M => \\y.[y/x]M"))
    (Dd (P "将绑定变量" :x "重命名为" :y ". 限制: " :y "不得在" :M "中自由."))
    (Dt (Em $beta "归约") ": " (Lt "(\\x.M)(N) => [N/x]M"))
    (Dd (P "函数应用. 函数" (Lt "\\x.M") "应用于参数" :N ", 其方式是把" :M "中" :x "的每个自由出现代换为" :N
           ". 限制: " :N "中的自由变量不得因为代换" (Lt "[N/x]M") "而变成绑定的. 这个问题可以通过首先重命名"
           :M "中的绑定变量来避免."))
    (Dt (Em $delta "归约") ": " (Lt "op a_1...a_n => b") ", 只要" :b "是将" :op "应用于常量"
        (Lt "a_1,...,a_n") "的结果")
    (Dd (P "对数据值的计算. 例如, " (Code "(+ 5 6)") "可以归约为" (Code "11") ". 限制: 参数"
           (Lt "a_1,...,a_n") "必须是数据常量."))
    (Dt (Em "条件归约") ":")
    (Dd (MB (Tab "left center left"
                 (list (Lt "if true then M else N") $=> :M)
                 (list (Lt "if false then M else N") $=> :N))))
    (Dt (Em "上下文中的归约") ": " (Lt "...M... => ...N...") ", 只要" (&=> :M :N))
    (Dd (P "一个lambda表达式的子表达式可以被归约, 而不改变表达式的其余部分."))
    (Dt (Em "重复归约") ": " (Lt "M_1 => M_3") ", 只要" (Lt "M_1 => M_2") "且" (Lt "M_2 => M_3"))
    (Dd (P "一个计算由一系列上述归约组成. 例如, 条件表达式" (Code "(if B then M else N)")
           "的归约可以首先将" :B "归约为一个原子值" :b "; 然后, 如果" :b "是" :true ", 那么条件表达式归约为"
           :M ", 否则, 如果" :b "是" :false ", 那么条件表达式归约为" :N ".")))
   (Hd "例子")
   (MB (apply Tab #:attr* '((columnspacing "0.5em 0.5em 2em")) "right center left left"
              (map (lambda (r) (list (Lt (car r)) $=> (Lt (cadr r)) (apply Txt (cddr r))))
                   `(("+ 5 6" "11" "根据" ,$delta "归约")
                     ("(5 + 6) = 11" "true" "根据两次" ,$delta "归约")
                     ("\\a.a + 5" "\\b.b + 5" "根据" ,$alpha "转换")
                     ("(\\a.a + 5)6" "6 + 5" "根据" ,$beta "归约")
                     ("(\\a.a + 5)6" "11" "根据重复归约")
                     ("(\\x.(\\y.x+y)6)7" "(\\x.x+6)7" "根据上下文中的归约")
                     ("if true then 13 else 14" "13" "根据条件归约")
                     ("if 5+6=11 then 13 else 14" "13" "根据" ,$delta "归约和条件归约")
                     ("(\\x.((\\x.x+x)5)+x+(\\x.x*x)3)4" "23" "根据重复归约")))))
   (P "一个" (Em "可归约式") " (redex) 是一个可以由" $beta "归约, " $delta "归约, 或条件归约来归约的表达式. 一个"
      (Em "顶层可归约式") "是一个不在lambda抽象之内的可归约式. 函数式编程语言将" $beta "归约, " $delta
      "归约, 和条件归约的使用限制于顶层可归约式.")
   (P "一个lambda表达式处于" (Em "弱头规范形式") " (或称" (Em "whnf") "), 如果它是一个常量, 例如"
      (Code "17") ", 或者一个函数" (Lt "\\x.M") ", 或者一个自由变量" :x ", 或者一个自由变量" :x "的应用"
      (Lt "x e_1 ... e_n") ", 其中" (&>= $n $1) ". 如果一个lambda表达式处于whnf, 那么它没有顶层可归约式.")
   (P "上面所有的表达式都能归约到whnf. 然而, 有些lambda表达式不能. 例如, " (Lt "(\\y.y y)(\\y.y y)")
      "可以" $beta "归约, 但它归约到自身, 而后者又可以" $beta "归约, 如此无限地进行下去:"
      (MB (Chain (Lt "(\\y.y y)(\\y.y y)") "(\\y.y y)(\\y.y y)" "(\\y.y y)(\\y.y y)" "...")))
   (Hd "对代换的一个限制")
   (P "在" $alpha "转换和" $beta "归约中, 代换" (Lt "[N/x]M") "只有在" :N
      "中没有自由变量因代换而变成绑定时才能进行. 变成绑定的自由变量被称为被" (Em "捕获") "了.")
   (P "例如, 令" :y "是下式中参数" :N "的一个自由变量:"
      (MB (: (Quo (Lt "(\\x.2+(\\y.x+y)5)") :M) (Quo (Lt "(y+1)") :N)) ".")
      "盲目地应用" $beta "归约和代换将会产生lambda表达式" (Lt "2+(\\y.(y+1)+y)5") ", 其中" :N
      "中的自由变量" :y "被捕获了: 它被" :M "中的lambda抽象" (Lt "\\y.") "绑定.")
   (P "这显然是错误的, 因为" :M "和" :N "的" :y "彼此毫无关系, 而幸运的是, 对代换的限制在这种情况下阻止了"
      $beta "归约. 然而, 如果我们首先用" $alpha "转换将" :M "的绑定变量" :y "重命名为" :z ", 那么"
      (Lt "(\\x.M)N") "总是可以归约的.")
   (Hd "函数式编程语言")
   (P "在被视为lambda演算的实现的函数式编程语言中, 不需要重命名. 这样的实现不允许" (Q "程序")
      " (最顶层的lambda表达式) 中有自由变量, 而且它们不在lambda抽象" (Lt "\\x.M")
      "的内部进行归约. 由于这些限制, 归约规则中所考虑的表达式没有自由变量. 特别地, 应用" (Lt "(\\x.M)N")
      "的参数" :N "中没有自由变量, 因此没有变量会被捕获.")
   (P "此外, 由于这些限制, 顶层的每个whnf都是一个常量或者一个函数.")
   (SSec "3.2.5" "按值调用与按名调用")
   (P "即使有这种限制, 对一个lambda表达式的归约也可以按许多不同的顺序进行. 例如, 我们可以立即对一个顶层应用"
      (Lt "(\\x.M)N") "进行" $beta "归约, " (Em "或者") "我们可以要求在对该应用进行" $beta "归约"
      (Em "之前") "先将参数" :N "求值到whnf. 这两种选择被称为按名调用归约和按值调用归约, "
      "或者正规序归约和应用序归约.")
   (P (Em "按名调用") "归约顺序不施加进一步的限制. 因此应用" (Lt "(\\x.M)N") "可以立即由" $beta "归约来归约.")
   (P (Em "按值调用") "归约顺序进一步将" $beta "归约的使用限制于顶层可归约式" (Lt "(\\x.M)P") ", 其中参数"
      :P "是一个whnf (也就是说, 一个常量或者一个函数). 因此在按值调用下, 一个(顶层)应用" (Lt "(\\x.M)N")
      "必须" (Em "首先") "将参数" :N "归约到一个whnf " :P "; 然后" (Lt "(\\x.M)P") "由" $beta "归约来归约.")
   (P "原则上, 按名调用比按值调用更可取, 因为它有" (Em "完全性") ": 即, 如果" :M "能够归约到一个常量" :c
      ", 那么按名调用归约顺序就会将" :M "归约到" :c ".")
   (P "换言之, 如果有" (Em "任何") "方式将一个表达式归约到一个常量, 那么按名调用就能做到. 对于按值调用, 这"
      (Em "不") "成立, 如下例所示:"
      (MB (Lt "(\\x.1+2) ((\\y.y y)(\\y.y y))") ".")
      "按名调用将这个表达式归约到" :3 ", 因为" :x "没有出现在体" (Code "1+2")
      "中. 然而, 按值调用试图将参数" (Lt "((\\y.y y)(\\y.y y))") "归约到whnf, 如上所示, 这是不可能的.")
   (P "一个显然的问题是: 不同的归约序列能否产生不同的最终的不可归约的答案 (以常量值的形式)? 答案是"
      (Q "不能") ", 这是" (Em "Church-Rosser定理") " " (Cites 115) " 的一个推论.")
   (SSec "3.2.6" "lambda演算中的递归")
   (P "纯lambda演算没有表达递归的显式方式. 一种常见的扩充是所谓的" (Em (It "Y") "常量") ", 它带有"
      $delta "归约规则"
      (MB (Txt "不动点归约: ") $quad (Lt "Y M => M(Y M)") ".")
      "显然, 这允许通过归约按需要将" :M "应用任意多次:"
      (MB (Lt "Y M => M(Y M) => M(M(Y M)) => M(M(M(Y M))) => ...") ".")
      "例如, 令" :M "是" (Lt "(\\f.\\n.if n=0 then 1 else n*f(n-1))") ". 然后将阶乘函数定义为:"
      (MB (Lt "fac = Y M") ".")
      "现在, 比方说" (: $3 $!) "可以如下计算:"
      (MB (Chain (Lt "fac(3) = Y(M)(3)")
                 "M(Y M)(3)"
                 "(\\n.if n=0 then 1 else n * (Y M)(n-1)) (3)"
                 "3*(Y M)(2)"
                 "3*M(Y M)(2)"
                 "3*(\\n.if n=0 then 1 else n * (Y M)(n-1))(2)"
                 "3*2*(Y M)(1)"
                 "3*2*M(Y M)(1)"
                 "3*2*(\\n.if n=0 then 1 else n * (Y M)(n-1))(1)"
                 "3*2*1*(Y M)(0)"
                 "3*2*1*M(Y M)(0)"
                 "3*2*1*(\\n.if n=0 then 1 else n * (Y M)(n-1))(0)"
                 "3*2*1*1"
                 "... => 6"))
      "这给出了递归的一种" (Em "句法") "观点; 不动点常量" :Y
      "通过按需要的次数展开一个公式以获得想要的结果, 从而阐明了递归. 这种观点类似于"
      (SecRef "2.3") "中所见的对递归类型方程的解释.")
   (P "令人惊讶的是, 不动点常量并不是真正必要的. 它可以在无类型lambda演算中用以下lambda表达式来表达, 这个表达式被称为"
      (Em (It "Y") "组合子") ":"
      (MB (Lt "Y_n = \\h.(\\x.h(x x))(\\x.h(x x))") ".")
      "为了看出这一点, 令" :M "是任意的lambda表达式. 那么我们有"
      (MB (Chain (Lt "Y_n M = (\\h.(\\x.h(x x))(\\x.h(x x)))M")
                 "(\\x.M(x x))(\\x.M(x x))"
                 "M((\\x.M(x x))(\\x.M(x x)))"))
      "将lambda表达式" (Lt "(\\x.M(x x))(\\x.M(x x))") "记为" :C ", 我们观察到" (Lt "Y_n M => C") ", 而且"
      (Lt "C => M C") ". 因此" :C "的行为和上面的" (Lt "Y M") "一样, 所以称为" (Lt "Y_n")
      "的lambda表达式忠实地模拟了" :Y "常量.")
   (Hd (It "Y") "组合子的一个按值调用版本")
   (P "称为" :C "的表达式不处于whnf, 对它进行" $beta "归约给出一个应用" (Lt "M C") ", 其参数是" :C
      ". 按值调用归约会首先试图将参数" :C "归约到whnf, 产生" (Lt "M(M C)") ", 然后是" (Lt "M(M(M C))")
      ", 如此等等. 这个过程不会终止. 因此在按值调用归约顺序下, " (Lt "Y_n") "是无用的.")
   (P "然而, 下面的lambda表达式" (Lt "Y_v") "编码了按值调用下的递归:"
      (MB (Lt "Y_v = \\h.(\\x.h(\\a.(x x)a))(\\x.h(\\a.(x x)a))") "."))
   (Sec "3.3" "三门迷你语言")
   (P "我们现在呈现三门简单的语言以及它们的解释器.")
   (P (SecRef "3.3.1") "呈现无类型按值调用lambda演算的一个解释器. 一个程序就是一个lambda表达式, "
      "所计算的值也是一个表达式. lambda演算特别有趣, 因为它简单, 具有很强的计算能力, "
      "并且与常规语言有显著的差别. 此外, 它在一个简单的背景下展示了一些基本概念:"
      (Items (Li "变量到值的绑定.")
             (Li "按名调用和按值调用的参数求值.")
             (Li "用闭包对函数进行一阶表示.")))
   (P (SecRef "3.3.2") "呈现一阶" (Em "递归方程") "的语言. 这也是一门函数式的, 面向表达式的语言. "
      "与lambda演算不同, " (Q "程序") "和" (Q "计算出的值")
      "这两个概念是分开的. 编程语言Lisp, Scheme, ML, 和Miranda (以及其他语言) 类似于lambda演算和递归方程的结合.")
   (P (SecRef "3.3.3") "呈现带有赋值和跳转的传统命令式流程图的语言, 并给出它的一个解释器. 此外, "
      (SecRef "3.3.4") "给出流程图的一种数学语义.")
   (P "在本书的后面部分, 我们将为这三门迷你语言中的每一门呈现部分求值器, "
      "展示处理各种特性所必需的一系列部分求值技术.")
   (SSec "3.3.1" "按值调用lambda演算的一个解释器")
   (P "我们现在开发无类型按值调用lambda表达式的一个解释器" -- "一个可执行的ML程序, 如" (FigRef "3.1") "所示.")
   ((Fig "3.1" "按值调用lambda演算的解释器.")
    (CodeB "datatype lambda =
    Int of int                          (* Constant         *)
  | Var of string                       (* Variable         *)
  | Abs of string * lambda              (* Abstraction      *)
  | Apply of lambda * lambda            (* Application      *)
  | Op of string * lambda list          (* Base application *)
  | If of lambda * lambda * lambda      (* Conditional      *)
and value =
    Numb of int
  | Closure of lambda * (string list * value list)

fun lookup (x, (n::ns, v::vs)) = if n = x then v
                                 else lookup(x, (ns, vs))

fun eval (Int n,            env) = Numb n
  | eval (Var x,            env) = lookup(x, env)
  | eval (Abs(x,e),         env) = Closure(Abs(x,e), env)
  | eval (Apply(e,f),       env) =
    let val f1 = eval(f, env)
        val Closure(Abs(x,e1), (ns, vs)) = eval(e, env)
    in  eval (e1, (x::ns, f1::vs)) end
  | eval (Op(\"+\",[e1, e2]), env) =
    let val Numb v1 = eval (e1, env)
        val Numb v2 = eval (e2, env)
    in  Numb (v1 + v2) end
  | eval (If (e,f,g),       env) =
    case eval(e, env) of
        (Numb 1) => eval(f, env)      (* 1 is true      *)
      | (Numb _) => eval(g, env)      (* non-1 is false *)

fun interpret e = eval (e, ([], []))"))
   (Hd "用环境表示延迟的代换")
   (P "一种显然的方法是直接在ML中编写归约规则和代换, 但这相当低效. 在每次" $beta "归约时通过将" :N "代入"
      :M "来计算" (Lt "[N/x]M") "是不切实际的, 因为反复复制" :N "可能会构造出极大的表达式.")
   (P "一个更好的选择是用一个" (Em "环境") "将表达式的自由变量映射到它们的值. 这相当于一种" (Q "延迟")
      "的代换: 我们不显式地计算" (Lt "[N/x]M") ", 而是用一个序对来表示它,"
      (MB (tu0 :M (: :env (bra0 (&\|-> :x :N)))) ",")
      "其中更新后的环境" (: :env (bra0 (&\|-> :x :N))) "记录了这样一个事实: 当" :x "被引用时, 它将被替换为"
      :N ". 这样的由一个表达式和一个环境组成的序对被称为" (Em "闭包")
      ", 它广泛应用于函数式语言的实际实现中. 注意, 代换实际上没有进行; 但是环境记住了当变量" :x "在" :M
      "中被使用时代换应当生效.")
   (P "因此, 该解释器将会操纵两种类型的值: 数和闭包. 每当要进行一次" $beta "归约" (Lt "(\\x.M)(N) => [N/x]M")
      "时, 求值器更新环境, 然后在新的环境中求值" :M ". " :M "之中对" :x "的所有引用都在环境中查找.")
   (P "环境由一个名字列表和一个值列表的序对来表示, 使得" (Lt "value_i") "是名为" (Lt "name_i") "的变量的值:"
      (MB (Lt "([name_1,...,name_n],[value_1,...,value_n])") ".")
      "用ML写成的解释器如" (FigRef "3.1") "所示. 在条件表达式中, 1用于表示" (Q "真") ", 所有其他的数用于表示"
      (Q "假") ". 该解释器执行lambda演算的按值调用归约; 即, 在" (Code "Apply") "分支中, ML在求值lambda的体"
      (Code "e1") (Em "之前") "先求值参数" (Code "f1") "的绑定" (Code "let val f1 = eval(f, env)") ".")
   (P "如果一个lambda表达式试图应用一个数, 或者将一个闭包与某物相加, 或者确定一个闭包的真值, "
      "那么该解释器会因错误而失败. 这是一种不太体面的动态类型检查. 此外, 如果引用了一个未绑定的变量, 它也会失败 (在"
      (Code "lookup") "中), 所以它只对" (Em "封闭") "的lambda表达式, 即没有自由变量的lambda表达式的程序有效.")
   (SSec "3.3.2" "一阶递归方程的一个解释器")
   (Hd "句法")
   (P "这里我们描述一门按值调用递归方程系统的语言. 由方程系统定义的函数是由第一个方程给出的那一个.")
   (Gram (list (NT "Program") $::= (&cm (NT "Equation") $..h (NT "Equation")) "函数定义")
         (list (NT "Equation") $::= (Alt (NT "FuncName") (par0 (NT "Varlist")) (Tt "=") (NT "Expr")))
         (list (NT "Varlist") $::= (&cm (NT "Var") $..h (NT "Var")) "形式参数")
         (list (NT "Expr") $::= (NT "Constant") "常量")
         (list "" $\| (NT "Var") "变量")
         (list "" $\| (Alt :if (NT "Expr") :then (NT "Expr") :else (NT "Expr")))
         (list "" $\| (Alt (NT "FuncName") (par0 (NT "Arglist"))) "函数应用")
         (list "" $\| (Alt (NT "Op") (NT "Expr") $..h (NT "Expr")) "基本应用")
         (list (NT "Arglist") $::= (&cm (NT "Expr") $..h (NT "Expr")) "参数表达式"))
   (P "和lambda演算中一样, 我们不指明可能的常量值的集合" (NT "Constant") "以及作用于它们的基本函数" (NT "Op")
      ". 然而, 注意" (FigRef "3.2") "中的解释器只实现了整数常量. 我们允许表达式使用惯常的优先级和结合规则, "
      "中缀记号等来书写.")
   ((Fig "3.2" "按值调用递归方程的解释器.")
    (CodeB "datatype expr =
    Int of int                  (* Constant             *)
  | Var of string               (* Variable             *)
  | If of expr * expr * expr    (* Conditional          *)
  | Call of string * expr list  (* Function call        *)
  | Op of string * expr list    (* Base application     *)

fun lookup (x, (n::ns, v::vs)) =
    if x = n then v else lookup(x, (ns, vs))

fun eval (Int n,           env, pgm) = n
  | eval (Var x,           env, pgm) = lookup(x, env)
  | eval (Call(f, exps),   env, pgm) =
    let val vals = evlist(exps,env,pgm)
        val (vars, exp) = lookup(f, pgm)
    in  eval(exp, (vars, vals), pgm) end
  | eval (Op(\"+\",[e1,e2]), env, pgm) =   (* similar for *,-,... *)
    eval(e1,env,pgm) + eval(e2,env,pgm)
  | eval (If(e,f,g),       env, pgm) =
    case eval(e, env, pgm) of
        1 => eval(f, env, pgm)          (* 1 is true      *)
      | _ => eval(g, env, pgm)          (* non-1 is false *)
and evlist ([],            _,   _)   = []
  | evlist (e::es,         env, pgm) =
    eval(e, env, pgm) :: evlist(es, env, pgm)

fun interpret (pgm, args) =
    let val (_, (vars, exp)::_) = pgm
    in  eval(exp, (vars, args), pgm) end"))
   (Hd "作用域")
   (P "在方程"
      (MB (Lt "f(x_1,...,x_n) = expression"))
      "中, " (Lt "x_1,...,x_n") "的" (Em "作用域") "是" (Code "expression") ". 这意味着绑定在左边的变量"
      (Lt "x_1,...,x_n") "只能在" (Code "expression") "内使用. 此外, 它们是仅有的能在" (Code "expression")
      "中使用的变量. 变量" (Lt "x_1,...,x_n") "必须全都不同.")
   (Hd "递归方程中的按名调用和按值调用")
   (P "按值调用与按名调用的区别 (见" (SecRef "3.2.5")
      ") 既适用于lambda表达式, 也适用于递归方程. 终止行为不同的一个例子是:"
      (MB (: (Lt "h(x,y) = if y ") $<= (Lt " 1 then y else h(h(x+1,y),y-2)")) ".")
      "使用按名调用, " (Code "h(1,2)") "求值为" :0 ", 但是使用按值调用, 它是未定义的.")
   (Hd "操作语义")
   (P (FigRef "3.2") "展示了递归方程的一个用ML写成的解释器. 一个程序表示为列表的一个序对. 第一个是函数名的列表"
      (Lt "[f_1,...,f_n]") ", 第二个是相应的序对"
      (let ((params (Sq (Msub :x (&i* $i $1)) $..h (Msub :x (&i* $i $a_i)))))
        (Span (tu0 params (Lt "body_i")) "的列表, 其中" params))
      "是函数" (Lt "f_i") "的参数, 而" (Lt "body_i") "是它的体.")
   (P "在ML中, 程序的类型可以描述为"
      (CodeB "type funcname = string
type var = string
type program = (funcname list) * ((var list * expr) list)")
      "该解释器以参数" :pgm "传递整个程序; 这使得能够找到被调用的函数的定义. 该解释器使用环境" :env
      ", 正如前一个解释器那样.")
   (Hd "评注")
   (Ol (Li "函数的参数以按值调用求值. 即, 在" (Code "Call") "分支中, ML在求值函数体" :exp (Em "之前")
           "先求值参数值的绑定" (Code "let val vals = evlist(exps,env,pgm)")
           ". 也可以定义一种按名调用语义, 方法是让环境将变量绑定到包含未求值的参数表达式的闭包; 这些闭包 (有时被称为"
           (Em "thunk") "或者" (Em "悬挂")
           ") 在需要时求值, 例如为了执行一次测试, 或者作为要求已求值参数的基本函数 (如加法) 的参数.")
       (Li "我们不允许函数作为表达式的值或者函数的参数, 但是使用闭包很容易容纳这一点, 如同"
           (SecRef "3.3.1") "中那样.")
       (Li "如果引用了未绑定的变量, 该解释器就会失败."))
   (SSec "3.3.3" "流程图程序的一个解释器")
   (P "流程图构成一门简单的命令式语言, 它比刚讨论过的函数式语言更接近于传统的机器体系结构. "
      "其本质特征是, 计算通过执行一系列命令而顺序地进行, 其中每个命令更新一个隐式的" (Em "程序状态")
      "的某个组成部分. 这个状态通常由某些寄存器 (累加器, 变址寄存器, 等等) 的值, 连同一个" (Em "存储") "或者"
      (Em "内存") "组成, 后者将变量或者它们相应的存储位置映射到当前存放于其中的值.")
   (Hd "句法")
   (P "以下是流程图程序的文法:")
   (Gram (list (NT "Program") $::= (Alt :read (: (&cm (NT "Var") $..h (NT "Var")) (Tt ";")) (Msup (NT "BasicBlock") (Mo "+"))))
         (list (NT "BasicBlock") $::= (Alt (: (NT "Label") (Tt ":")) (Msup (NT "Assignment") (Mo "*")) (NT "Jump")))
         (list (NT "Assignment") $::= (Alt (NT "Var") (Tt ":=") (: (NT "Expr") (Tt ";"))))
         (list (NT "Jump") $::= (Alt :goto (: (NT "Label") (Tt ";"))))
         (list "" $\| (Alt :if (NT "Expr") :goto (NT "Label") :else (: (NT "Label") (Tt ";"))))
         (list "" $\| (Alt :return (: (NT "Expr") (Tt ";"))))
         (list (NT "Expr") $::= (NT "Constant"))
         (list "" $\| (NT "Var"))
         (list "" $\| (Alt (NT "Op") (NT "Expr") $..h (NT "Expr")))
         (list (NT "Label") $::= (Mtext "任何标识符或数")))
   (P "{译注: 原文的文法漏掉了" (NT "Expr") "的产生式" (NT "Var") ", 但下面的例子和" (FigRef "3.3")
      "中的" (Code "Var") "都要用到它.} "
      "常量的集合" (NT "Constant") "和基本函数的集合" (NT "Op") "不加指明, 而且" (FigRef "3.3")
      "中的解释器同样只实现了整数常量. 在开头的" :read "语句中提及的变量的值由输入提供. "
      "所有其他(数值)变量的值最初为零.")
   (Hd "例子")
   (P "一个计算自然数" :x "和" :y "的最大公约数的程序:"
      (CodeB "read x, y;
1: if x = y goto 7 else 2
2: if x &lt; y goto 5 else 3
3: x := x - y
   goto 1
5: y := y - x
   goto 1
7: return x"))
   (Hd "操作语义")
   (P "和前两门语言一样, 我们通过一个用ML写成的解释器操作性地给出流程图程序的语义. 和之前一样, "
      "我们使用抽象的程序句法. 存储的行为很像前一个解释器中的环境, 但有一个区别: 还必须能够改变绑定到变量的值, "
      "即更新一个已有的存储. 与下一节给出的数学语义的等价性可以通过对计算的长度进行归纳来证明.")
   (P (FigRef "3.3") "中解释器的核心是命令执行函数" (Code "run")
      ", 它返回程序的最终答案, 只要程序终止. 第一个参数是当前的" (Q "控制点")
      ", 第二个参数是要执行的命令. 如果控制没有转移, 那么命令被执行, 存储被更新, 而指令计数器递增. "
      "在所有情况下, 函数" (Code "nth") "都用于找到下一个要执行的命令.")
   ((Fig "3.3" "流程图语言的解释器.")
    (CodeB "datatype expr =
    Int of int                  (* Integer constant     *)
  | Var of string               (* Variable             *)
  | Op of string * expr list    (* Base application     *)
and command =
    Goto of int                 (* Goto command         *)
  | Assign of string * expr     (* Assignment command   *)
  | If of expr * int * int      (* If-then-else command *)
  | Return of expr              (* Return command       *)
and program = Read of string list * command list

fun nth (c::cs, 1) = c
  | nth (c::cs, n) = nth(cs, n-1)

fun lookup (x, ([], []))       = 0     (* Initial value *)
  | lookup (x, (n::ns, v::vs)) =
    if x = n then v else lookup(x, (ns, vs))

fun update (([], []), x, w)       = ([x], [w])
  | update ((n::ns, v::vs), x, w) =
    if x = n then (n::ns, w::vs)
    else let val (ns1, vs1) = update((ns,vs), x, w)
         in (n::ns1, v::vs1) end

fun eval (Int n,           s) = n
  | eval (Var x,           s) = lookup(x, s)
  | eval (Op(\"+\",[e1,e2]), s) = eval(e1, s) + eval(e2, s)

fun run (l, Goto n,       s, p) = run(n, nth (p, n), s, p)
  | run (l, Assign(x, e), s, p) =
    let val s1 = update(s, x, eval(e, s))
    in  run(l+1, nth(p, l+1), s1, p) end
  | run (l, If(e,m,n),    s, p) =
    if eval(e, s) = 0
    then run(m, nth(p, m), s, p)
    else run(n, nth(p, n), s, p)
  | run (l, Return e,     s, p) = eval(e, s)

fun interpret (pgm, args) =
    let val Read (vars, cmds) = pgm
        val (c1 :: _)         = cmds
        val store             = (vars, args)
    in  run(1, c1, store, cmds) end"))
   (P "正如在函数" (Code "lookup") "中所见, 非输入变量的初始值是0. 如果试图跳转到未定义的地址, 该解释器就会失败.")
   (P "其意图是, " (Code "run(lab, cmd, s, program)") "的值是从标号为" (Code "lab") "的命令" (Code "cmd")
      "开始, 以存储" :s "执行" (Code "program") "所产生的最终输出.")
   (SSec "3.3.4" "流程图的数学语义")
   (P "设给定了一个流程图程序" :p ", 其输入变量为" (Lt "x_1 ... x_k") ". 它由一个" :read "语句"
      (Lt "read x_1 ... x_k;") "后跟一列带标号的基本块组成: "
      (Lt "l_0:bb_0 l_1:bb_1 ... l_n:bb_n") ". 如果该程序具有变量" (Lt "x_1,...,x_m") " (" (&>= $m $k)
      "), 那么一个" (Em "存储") ~v "可以由值的一个" $m "元组"
      (&= ~v (Lt "(v_1,...,v_m)")) "来表示.")
   (P "程序的存储 (内存) 是从变量到其当前值的一个映射. 程序" :p "的输入是一个值列表"
      (&= :d (Lt "(v_1 ... v_k)")) ", 最初绑定到" (Lt "x_1 ... x_k") ". 所有的非输入变量"
      (&cm (Msub :x (&+ $k $1)) $..h (Msub :x $m)) "都具有初始值0, 所以初始存储是元组: "
      (tu0 (Lt "v_1") $..h (Lt "v_k") $0 $..h $0) ".")
   (P "基本函数必须没有副作用. 赋值, 条件, 和跳转以通常的方式执行, 而" (Code "return exp") "终止执行, 产生"
      :exp "的值作为程序执行" (Run1 :p :L :d) "的值.")
   (P "每个基本块" bb_l "的含义是一个" (Em "存储变换器") (&: w_l (&-> (Msup $Value $m) (Msup $Value $m)))
      ", 它计算赋值对存储的效果. 如果" (&= bb_l (Lt "a_1; ...; a_n; &lt;Jump&gt;")) ", 那么存储变换器" w_l "定义为:"
      (MB (Tab "right center left"
               (list (app w_l ~v) $= (split2 (par0 (&compose (T (Lt "a_n")) $..h (T (Lt "a_1")))) ~v))
               (list (split2 (T (: (Msub :x $j) (Tt "&nbsp;:=&nbsp;e"))) ~v) $=
                     (tu0 (Lt "v_1") $..h (Msub :v (&- $j $1)) (: (Ev :e) ~v) (Msub :v (&+ $j $1)) $..h (Lt "v_m")))
               (list "" "" (Txt "其中" (&= ~v (Lt "(v_1,...,v_m)")))))))
   (P (Em "控制函数") (&: c_l (&-> (Msup $Value $m) (&union (setE (Lt "l_0") $..h (Lt "l_n")) $Value)))
      "或者返回在" bb_l "之后要执行的基本块的标号, 或者在执行了" :return "语句的情况下返回程序的最终结果. 函数"
      c_l "定义为:"
      (let ((If (lambda x* (: (Mtext "如果&nbsp;") bb_l $= (Tt "...;&nbsp;") (apply : x*))))
            (Cond (Lt "if e goto l_j else l_k"))
            (Test (app (Ev :e) (app w_l ~v))))
        (MB (Tab #:attr* '((columnspacing "0.5em 0.5em 1.5em")) "right center left left"
                 (list (app c_l ~v) $= Test (If (Lt "return e")))
                 (list "" $= (Lt "l_j") (If (Lt "goto l_j")))
                 (list "" $= (Lt "l_j") (If Cond))
                 (list "" "" "" (: (Mtext "且&nbsp;") (&= Test :true)))
                 (list "" $= (Lt "l_k") (If Cond))
                 (list "" "" "" (: (Mtext "且&nbsp;") (&= Test :false)))))))
   (let ((St (lambda (i) (tu0 (Msub :pp i) (~v_ i)))))
     (P "一个" (Em "(有限)计算") "是一个(有限)序列"
        (MB (&-> (St $0) (St $1) $..h (St $i) (St $i+1) ""))
        "其中" (~v_ $0) "存放输入变量" (Lt "x_1,...,x_k") "的值" :d ", 且" (&= (Msub :pp $0) (Lt "l_0"))
        ". 如果" (&= (Msub :pp $i) (Msub :l $ell)) ", 那么"
        (&= (~v_ $i+1) (app w_l (~v_ $i))) ", 且" (&= (Msub :pp $i+1) (app c_l (~v_ $i)))
        ". 有限计算结束于对某个" $t "有" (&in (Msub :pp $t) $Value) "."))
   (P "这就定义了流程图程序的标准求值. 如果它终止, 那么所计算的值是" (&= (Run1 :p :L :d) (Msub :pp $t))
      ", 否则" (&= (Run1 :p :L :d) $bottom) ".")
   (Sec "3.4" "编译编译器")
   (SSec "3.4.1" "编译器自举, 自应用的一个例子")
   (P "术语" (Em "自举") " (bootstrapping) 来自于短语" (Q "拽着自己的靴带把自己提起来")
      ", 指的是用编译器来编译它们自身. 这项技术在实践中广泛使用, 包括工业应用. 设我们已将一门已知的语言" :S
      "扩展为一门更大的语言, 称为" :S^ ", 使得" (&sube (Progs :S) (Progs :S^))
      ". 还设这个扩展是保守的, 所以每个" :S "程序在两门语言中具有相同的语义. 最后, 假定我们已经有了一个从源语言" :S
      "到目标语言" :T "的编译器, 而且这个编译器既有源形式" (&in :h (Progs :S)) ", 也有目标形式"
      (&in :t (Progs :T)) ":")
   (one-tee :S :S "高层编译器" :h "&nbsp;" $in)
   (one-tee :S :T "低层编译器" :t "&nbsp;" $in)
   (P "编译器的这两个版本必须一致, 也就是说, " (&= (den :h :S) (den :t :T)) ". 那么" :h "和" :t
      "可以用来创建一个从" :S^ "到" :T "的编译器, 如下所示:")
   (Ol (Li "将已有的编译器" :h "扩展为" :S^ "的一个编译器" (&in :h^ (Progs :S)) ". 这必须是" :h
           "的一个保守扩展, 使得对于所有的" (Progs :S) :p "有"
           (&= (den (Run1 :h :S :p) :T) (den (Run1 :h^ :S :p) :T)) ":"
           (one-tee :S^ :S "高层编译器" :h^ "&nbsp;" $in))
       (Li "现在将" :t "用于" :h^ ", 得到目标语言形式的" :S^ "编译器" :t1^ ":"
           (boot :S :t :t1^))
       (Li "使用" :t1^ ", 得到目标语言形式的" :S^ "编译器" :t2^ ":"
           (boot :S^ :t1^ :t2^))
       (Li "最后, 使用" :t2^ ", 得到目标语言形式的" :S^ "编译器" :t3^ ":"
           (boot :S^ :t2^ :t3^)))
   (P "这些运行可以用" (SecRef "1") "中引入的程序执行记号更简洁地写出:"
      (MB (eqn* (:t1^ $= (Run1 :t :T :h^))
                (:t2^ $= (Run1 :t1^ :T :h^))
                (:t3^ $= (Run1 :t2^ :T :h^))))
      "现在, " :t1^ "和" :t2^ " (以及" :t3^ ") 在语义上是等价的, 因为它们全都得自相同的源程序" :h^ "."
      (MB (Calc (list (den :t1^ :T) (den (Run1 :h :S :h^) :T) (Txt "根据" :t1^ "的定义"))
                (list #f (den (Run1 :h^ :S :h^) :T) (Txt "因为" :h^ "是" :h "的保守扩展"))
                (list #f (den (Run1 (Run1 :t :T :h^) :T :h^) :T) (Txt "因为" :t "是从" :S "到" :T "的编译器"))
                (list #f (den (Run1 :t1^ :T :h^) :T) (Txt "根据" :t1^ "的定义"))
                (list #f (den :t2^ :T) (Txt "根据" :t2^ "的定义")))))
   (P "注意, " :t1^ "和" :t2^ "可能不是" (Em "文本上") "相同的, 因为它们由两个不同的编译器" :t "和" :t1^
      "产生, 而且扩展了的语言" :S^ "很可能需要与" :S "不同的目标代码.")
   (P "然而, 应该清楚的是, " :t2^ "和" :t3^ (Em "确实是")
      "文本上相同的, 因为用来编译它们的编译器在语义上是等价的" -- "至少, 如果假定扩展了的编译器" :h^
      "是正确的. 如果它们在文本上不相同, 那么" :h^ " (或者, 可能性较小, " :t ") 必定是错的.")
   (P "注意, 自举涉及自应用, 其意义在于" :h^ " (的编译后的版本) 被用来编译" :h^
      "自身. 此外, 自应用是有用的: 它给出了一种证明" :h^ "有错的简单方法.")
   (SSec "3.4.2" "从解释器生成编译器")
   (P "在本书的后面部分, 我们将会看到, 通过部分求值将一个解释器转换为一个编译器是可能的:")
   (diagram 340 72
            (:ibox 30 8 :S :L)
            (:seg 100 36 150 36 #:arrow? #t)
            (:tee 200 8 :S :L :L))
   (P "正如在引论中已经论证的, 这是有趣的, 原因有以下几点:"
      (Items (Li "在实践中, 解释器比编译器更小, 更容易理解, 也更容易调试.")
             (Li "解释器是一种(低层形式的)操作语义, 因而可以用作一门编程语言的定义.")
             (Li "完全避开了编译器正确性的问题, 因为编译器总会忠实于生成它的那个解释器.")))
   (Sec "3.5" "编译的核心问题")
   (P "在上面我们已经看到了如何解释, 也就是求值, 三门相当不同的迷你语言的程序. "
      "本书的其余部分将展示如何特化, 也就是部分求值, 这些语言以及更复杂的语言的程序.")
   (P "将一个" (Em "解释器") "针对一个源程序进行特化就相当于" (Em "编译") ", 正如在" (SecRef "1")
      "中已经论证的. 尽管这是使编译自动化的一个非常有前景的方向, 但是部分求值尚未成功地完成传统的手写编译器所做的全部任务. "
      "那些已经相当成功地实现了的包括:"
      (Ol (Li "尽可能多地去除解释开销.")
          (Li "生成在运行时做尽可能少的计算的目标代码. 理想情况下, 我们希望在运行时只执行那些"
              (Q "程序员在写程序时所吩咐") "的计算.")
          (Li "从解释器的" (Em "通用实现机制") "过渡到专为执行" (Em "一个特定的源程序") "而定制的目标代码.")))
   (P "传统手写编译器的一些成就, 尽管一般来说已被很好地理解, 但尚未完全自动化. 以下是目前正在研究的一些挑战:"
      (Ol (Li "改变语言风格, 例如从非线性的, 面向值的" (Em "表达式") "到线性的, 面向命令的" (Em "机器码") ".")
          (Li "将自然地非顺序的过程顺序化, 例如设计一个栈来记住在按特定顺序求值算术表达式的各部分时所得的临时结果.")
          (Li "将抽象层次从源层次 (例如" (Q "高层语言")
              ") 降低到为该特定源代码定制的目标代码层次, 例如用于实现Pascal的P-code.")
          (Li "在机器码层次上设计适合于实现高层数据 (积, 和, 递归定义的数据, 作为值的函数, 等等) 的数据结构, "
              "全都在线性的存储空间中实现.")
          (Li "实现值的管理, 例如从隐式的后进先出的作用域规则过渡到包含环境绑定的堆叠的活动块.")))
   (Sec "3.6" "总结")
   (P "本章关注的是解释器: 以可直接执行的形式给出的编程语言的操作语义. 重要的主题包括:"
      (Items (Li "被解释的程序通常比直接执行的程序运行得更慢;")
             (Li "速度差别常常是一个在实践中显著的因子;")
             (Li "对于一个给定的被解释的源程序, 解释开销几乎是常数" -- "这个常数依赖于程序, 但不依赖于输入;")
             (Li "lambda演算是用于定义函数的一种有用的记号;")
             (Li "lambda演算中的计算可以由归约关系来定义;")
             (Li "函数式语言中使用的求值策略是对这些关系的限制;")
             (Li "按名调用求值比按值调用更经常终止.")))
   (P "我们还呈现了三门迷你语言的用ML写成的解释器: 按值调用lambda演算, 一阶递归方程, 以及一门简单的命令式流程图语言.")
   (P "最后, 我们总结了通过自动程序特化进行编译所取得的成就和尚未取得的成就.")
   (Sec "3.7" "练习")
   ((Ex "3.1")
    "指出以下lambda表达式中自由的和绑定的变量出现. 对于每个绑定的出现, 指出绑定它的lambda."
    (Ol (Li (Lt "(x (\\x.\\x.x x) x)"))
        (Li (Lt "(x (\\x.(\\x.x) x) x)"))
        (Li (Lt "\\h.(\\x.h (x x)) (\\x.h (x x))"))))
   ((Ex "3.2")
    "使用" $alpha "和" $beta "归约规则来归约以下lambda表达式:"
    (Ol (Li (Lt "x ((\\y.x) z)"))
        (Li (Lt "(\\x.x y) (\\z.z)"))
        (Li (Lt "(\\y.\\z.z y) (\\k.z)"))
        (Li (Lt "(\\x.(\\y.x y) x) (\\x.z)"))
        (Li (Lt "(\\f.\\g.\\x.f x (g x)) (\\x.\\y.x) (\\x.\\y.x) a"))))
   ((Ex "3.3")
    "找出两个" $lambda "表达式" :M "和" :N ", 使得"
    (Ol (Li :M "以按值调用求值比以按名调用求值更快")
        (Li :N "以按名调用求值比以按值调用求值更快")))
   ((Ex "3.4")
    "令" :M "是任意的lambda表达式. 证明存在一个lambda表达式" :D ", 使得在按值调用归约顺序下" (Lt "Y_v M => D")
    "且" (Lt "D => M(\\a.D a)") ":"
    (MB (Lt "Y_v = \\h.(\\x.h(\\a.(x x)a))(\\x.h(\\a.(x x)a))") ".")
    "{译注: 原文此处写作" (Lt "D => M(\\a.M D a)") ", 应为笔误.}")
   ((Ex "3.5")
    "当不能对任何子表达式应用" $beta "归约, " $delta "归约, 或条件归约时, 就说一个lambda表达式处于"
    (Em "规范形式") "."
    (P "找出一个没有自由变量的" $lambda "表达式" :P ", 使得将" :P "归约到规范形式需要用" $alpha "归约进行重命名."))
   ((Ex "3.6")
    "写出表达式" (Lt "Y_n(M)(1)") "的按名调用归约的每一步, 其中" (Lt "Y_n") "和" :M "定义如下:"
    (MB (Tab "left center left"
             (list (Lt "Y_n") (Tt "=") (Lt "\\h.(\\x.h(x x))(\\x.h(x x))"))
             (list :M (Tt "=") (Lt "\\f.\\n.if n=0 then 1 else n*f(n-1)"))))
    "使用按值调用和" (Lt "Y_v") "组合子重做此练习.")
   ((Ex "3.7")
    "以按名调用归约表达式" (Code "fib(4)") ", 其中" (Code "fib") "定义为:"
    (MB (&= (Tt "fib")
            (: (Lt "Y_n") (Quo (Lt "(\\f.\\n.if (n=1 or n=2) then 1 else f(n-1)+f(n-2))") :M)))
        ".")
    "使用按值调用和" (Lt "Y_v") "组合子重做此练习.")
   ((Ex "3.8") "* 写一个按名调用lambda演算的解释器.")
   ((Ex "3.9") "* 写一个按名调用递归方程的解释器.")
   ((Ex "3.10")
    "* 考虑一门微小的命令式语言. 一个程序只有一个变量" :X ", 其值是一个列表. 程序具有以下句法:"
    (let ((N Lt))
      (MB (apply Tab #:attr* '((columnspacing "0.8em 0.8em 2em")) "left center left left"
                 `((,(N "program") ,$::= ,(N "read X;") ,(Txt "由输入初始化" :X))
                   ("" "" ,(N "cmd;") ,(Txt "程序体"))
                   ("" "" ,(N "write X") ,(Txt "输出" :X))
                   (,(N "cmd") ,$::= ,(N "X := expr") ,(Txt "对" :X "赋值"))
                   ("" ,$\| ,(N "cmd ; cmd") ,(Txt "命令的序列"))
                   ("" ,$\| ,(N "while expr do cmd") ,(Txt "while循环"))
                   (,(N "expr") ,$::= ,(N "X") ,(Txt "变量" :X))
                   ("" ,$\| ,(N "hd expr") ,(Txt (Tt "expr") "的第一个元素"))
                   ("" ,$\| ,(N "tl expr") ,(Txt (Tt "expr") "的其余元素"))))))
    (P "非形式化的语义是直接的. 一个表达式" :e "求值为一个列表. 例如, " :X "求值为它的当前值. 如果" :e "求值为"
       (Code "[\"A\",\"B\",\"C\"]") ", 那么表达式" (Code "hd e") "求值为" (Code "[\"A\"]") ", 而" (Code "tl e")
       "求值为" (Code "[\"B\",\"C\"]") ".")
    (P "一个赋值" (Code "X := e") "求值" :e "以得到一个值" :v ", 然后使" :v "成为" :X "新的当前值. 一个顺序复合"
       (Code "c1;c2") "先执行" (Code "c1") ", 然后执行" (Code "c2") ". 一个while循环" (Code "while e do c")
       "首先将" :e "求值为一个值" :v ". 如果" :v "是" (Code "[\"nil\"]") ", 那么该循环没有进一步的效果; 否则, 它与"
       (Code "c; while e do c") "具有相同的效果.")
    (P "考虑示例程序" :pgm ":"
       (CodeB "read X;
while hd X do X := tl X;
write X")
       "这个程序输出其输入的以" (Code "\"nil\"") "开头的最长后缀, 如果有的话. 例如, 如果输入是"
       (Code "[\"A\",\"nil\",\"B\"]") ", 那么输出是" (Code "[\"nil\",\"B\"]") ".")
    (Ol (Li "程序" :p "在输入" :inp "上的运行时间" (tm :p :inp) "是" :p "以输入" :inp
            "执行时所进行的操作的数目. 所计数的操作是: 赋值, 测试 (在while循环中), " :hd ", " :tl
            ", 以及取" :X "的值. 例如,"
            (MB (&= (tm :pgm (Tt "[\"A\",\"nil\",\"B\"]")) (Mn "9")) ".")
            "假定" :pgm "的输入是一个列表" (Lt "inp = [A_1,...,A_n,\"nil\"]") ", 其中"
            (&!= (Lt "A_i") (Tt "\"nil\"")) ". 将运行时间" (tm :pgm :inp) "描述为" $n "的一个函数.")
        (Li "为这门微小的命令式语言写一个解释器" :int
            ". 该解释器应该用同一门语言写成, 可以按需要以常量和其他的列表操作以及/或者命令形式加以扩充. 然而, 它"
            (Em "不得") "使用递归的或者其他的函数调用." (Br)
            "提示: 使用一个" (Q "控制栈")
            ", 其顶部包含当前正在执行的表达式或命令, 其较低的元素可以包含稍后要执行的表达式或命令, 连同一些"
            (Q "标志") ", 每个标志描述当其上方的表达式或命令完成时要做什么.")
        (Li "解释器的运行时间" (tm :int :p :inp) "是" :int "在" :inp "上执行" :p "时所进行的操作的数目." (Br)
            (tm :int :pgm (Tt "[\"A\",\"nil\",\"B\"]")) "有多大?")
        (Li "再次假定输入是一个列表" (Lt "inp = [A_1,...,A_n,\"nil\"]") ", 其中"
            (&!= (Lt "A_i") (Tt "\"nil\"")) ". 将运行时间" (tm :int :pgm :inp) "描述为" $n "的一个函数.")
        (Li "对于大的" $n ", " (tm :int :pgm :inp) "与" (tm :pgm :inp) "之间的关系是什么?")))))
