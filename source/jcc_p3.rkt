#lang racket
(provide jcc_p3)
(require "jcc_defs.rkt")
(define $setminus (Mo "&setminus;"))
(define-infix*
  (&setminus $setminus))
(define $rng (Rm "rng"))
(define $halt (It "halt"))
(define $HALT (It "HALT"))
(define $Reduce (It "Reduce"))
(define (Reduce x) (app $Reduce x))
;convergence and divergence marks after an application
(define (Dn x) (: x (Mo "&darr;" #:attr* '((form "postfix") (stretchy "false") (lspace "0") (rspace "0")))))
(define (Up x) (: x (Mo "&uarr;" #:attr* '((form "postfix") (stretchy "false") (lspace "0") (rspace "0")))))
(define (map1 x v) (bra0 (&\|-> x v)))
(define (Pr x) (Msup x $prime))
(define-tt*
  (:u1var "u1var") (:Cd "Cd") (:St "St") (:Vl "Vl") (:Cr "Cr") (:Imp "Imp")
  (:L0 "L0") (:L1 "L1") (:L2 "L2") (:p1 "p1") (:p2 "p2") (:d0 "d0")
  (:in "in") (:out "out") (:input "input") (:compiler "compiler")
  (:sint "sint") (:statvalues "statvalues") (:RE "RE") (:operator "operator")
  (:E0 "E0") (:E1 "E1") (:E2 "E2") (:Ei "Ei") (:En "En") (:xi "xi"))
(define :S^ (Pr :S))
(define :h^ (Pr :h))
(define :t1^ (Pr (Tt "t1")))
(define :t2^ (Pr (Tt "t2")))
(define :t3^ (Pr (Tt "t3")))
(define :p_s (_ :p :s))
(define :int_p (_ :int :p))
(define :sint_p (_ :sint :p))
(define :int01 (Msubsup :int $0 $1))
(define :int12 (Msubsup :int $1 $2))
(define :int02 (Msubsup :int $0 $2))
(define :comp02 (Msubsup :comp $0 $2))
(define :g_sv (_ :g :statvalues))
(define $alpha_01 (_ $alpha (Mn "01")))
(define $alpha_12 (_ $alpha (Mn "12")))
(define (den2 p x L1 L2) (den (app (den p L1) x) L2))
(define (Und . x*)
  (keyword-apply Span '(#:attr*) '(((style "text-decoration: underline"))) x*))
(define (Boxed . x*)
  (keyword-apply Div '(#:attr*) '(((style "border: 1px solid; padding: 0 0.5em"))) x*))
;Q.E.D.-free proof steps headed by a bold label
(define (Step label . x*) (Div (B label) " " (apply Span x*)))
;the three-compiler diagram: h on the left, t below, the result on the right
(define (boot h-src h-name t-src t-name r-name)
  (diagram 620 96
           (:tee 164 8 h-src :T :S)
           (:tee 234 36 t-src :T :T)
           (:tee 304 8 :S^ :T :T)
           (:math 200 50 #:anchor "end" #:w 190 #:size 13 "高级编译器" h-name $in)
           (:math 270 78 #:anchor "end" #:w 190 #:size 13 "低级编译器" t-name $in)
           (:math 380 50 #:anchor "start" #:w 190 #:size 13 $ni "低级编译器" r-name)))
(define part-4
  (list
   (PartH "II" "可计算性导论")
   (Ch "4" "自解释: WHILE和I的通用程序")
   (P "我们的第一个通用程序的例子是一个用WHILE编写的WHILE解释器, 在" (SecRef "4.1") "中开发. "
      "然后, 在" (SecRef "4.2") "中, 我们再为一个称为I的子集开发一个用I自身编写的通用程序, "
      "I中的程序只有一个变量. 这两个自解释器在本书的剩余部分都会被广泛使用.")
   (Sec "4.1" "WHILE语言的通用程序")
   (P "我们首先用WHILE开发一个解释器, 它解释只使用单个变量的WHILE程序, 然后修改这个解释器, "
      "以解释完整的WHILE语言. 令"
      (MB (setE (Tt ":=") (Tt ";") :while :var :quote :cons :hd :tl :=? :nil))
      "表示" (ERef "定义" "3.2.1") "中提到的" $DD "的10个相异元素, 并令"
      (MB (setE (Tt "dohd") (Tt "dotl") (Tt "docons") (Tt "doasgn") (Tt "dowh") (Tt "do=?")))
      "表示" $DD "中另外的6个值, 它们与前10个元素不同, 彼此也不同.")
   (SSec "4.1.1" "用WHILE解释WHILE的一个子集")
   ((Proposition "4.1.1")
    "存在一个WHILE程序" :u1var "使得对于所有" (∈ :p (Progs :I)) "和所有" (∈ :d (Data :WHILE)) "有"
    (&= (app (den :u1var) (: :p pair-dot :d)) (app (den :p) :d)) ".")
   ((proof)
    "程序的整体结构由以下程序片段给出, 其中" (Code "STEP") "是" (FigRef "4.1")
    "中的命令序列 (在下面解释). " (ExRef "4.1") "是证明该算法的正确性."
    (CodeB "read PD;              (* Input (p.d)                         *)
 P  := hd PD;         (* P = ((var 1) C (var 1))             *)
 C  := hd (tl P)      (* C  = hd tl p     program code is C  *)
 Cd := cons C nil;    (* Cd = (c.nil), Code to execute is c  *)
 St := nil;           (* St = nil,     Stack empty           *)
 Vl := tl PD;         (* Vl = d        Initial value of var. *)
 while Cd do STEP;    (* do while there is code to execute   *)
write Vl;")
    (P "输入是一个具有" (ERef "定义" "3.2.1") "的抽象句法的程序. (输入和输出是通过第一个也是唯一一个变量进行的, "
       "因此有" (Code "(var 1)") ".) 这个程序使用三个变量: " (&cm :Cd :St :Vl) ". 第一个是" (Em "代码栈") :Cd
       ", 其保存着要被执行的代码. 初始时这是整个程序. 第二个是" (Em "值栈") :St ", 其保存着中间结果. "
       "最后, 第三个变量是" :Vl ", 即保存着单个程序变量的当前值的" (Em "存储") ". 初始时这是" :d ", 即程序" :p "的输入.")
    ((Fig "4.1" (Code "STEP") "宏.")
     (CodeB "   rewrite [Cd, St] by

[((quote D).Cr),            St  ]  &rArr; [Cr,           cons D St]
[((var 1).Cr),              St  ]  &rArr; [Cr,          cons Vl St]

[((hd E).Cr),               St  ]  &rArr; [cons* E dohd Cr,     St]
[(dohd.Cr),               (T.Sr)]  &rArr; [Cr,      cons (hd T) Sr]

[((tl E).Cr),               St  ]  &rArr; [cons* E dotl Cr,     St]
[(dotl.Cr),               (T.Sr)]  &rArr; [Cr,      cons (tl T) Sr]

[((cons E1 E2).Cr),         St  ]  &rArr; [cons* E1 E2 docons Cr, St]
[(docons.Cr),         (U.(T.Sr))]  &rArr; [Cr,    cons (cons T U) Sr]

[((=? E1 E2).Cr),           St  ]  &rArr; [cons* E1 E2 do=? Cr, St]
[(do=?.Cr),           (U.(T.Sr))]  &rArr; [Cr,    cons (=? T U) Sr]

[((; C1 C2).Cr),            St  ]  &rArr; [cons* C1 C2 Cr,      St]

[((:= (var 1) E).Cr),       St  ]  &rArr; [cons* E doasgn Cr,   St]
[(doasgn.Cr),             (W.Sr)]  &rArr; {Cd := Cr; St := Sr; Vl:= W;}

[((while E C).Cr),          St  ]  &rArr; [cons* E dowh (while E C) Cr, St]

[(dowh.((while E C).Cr)), (nil.Sr)]    &rArr; [Cr, Sr]

[(dowh.((while E C).Cr)), ((D.E).S)]   &rArr; [cons* C (while E C) Cr, S]

[nil, St]                          &rArr; [nil, St]"))
    (P "命令序列" (Code "STEP") "是用rewrite这一简写记号编写的, 其效果是测试" :Cd "中的下一条指令是什么, "
       "并相应地更新变量" (&cm :Cd :St :Vl) ". 回忆一下来自" (SecRef "2.1.7") "的" (Code "skip") "和" (Code "cons*") "记号.")
    (P "表达式求值和命令执行基于以下" (Em "不变量") ":"
       (MB (Tab #:attr* '((columnspacing "0.5em 0.5em 1em 1em")) "left center left center left"
                (list (Tt "[(E.Cd), St, d]") (Msup $rArr (Mo "*")) (Tt "[Cd, (e.St), d]")
                      (Mtext "当且仅当") (&= (: $EE (&db0 :E) (map1 :X :d)) :e))
                (list (Tt "[(C.Cd), St, d]") (Msup $rArr (Mo "*")) (Tt "[Cd, St, e]")
                      (Mtext "当且仅当") (: :C $vdash (&-> (map1 :X :d) (map1 :X :e)))))))
    (P "设在某一时刻, " :p "在存储" (map1 :X :d) "中将表达式" :E "求值为" :e ", 即"
       (&= (: $EE (&db0 :E) (map1 :X :d)) :e) ". 设" :u1var "中" (&cm :Cd :St :Vl) "的值初始时为"
       (&cm (Tt "(E.Cr)") :S :d) ", 即" :E "位于代码栈的顶部. 那么, 在" (Code "STEP") "的若干次迭代之后, 新的值将是"
       (&cm :Cr (Tt "(e.S)") :d) ", 即" :E "的代码将从代码栈中弹出, 而" :E "的值将被压入值栈. 存储保持不变.")
    (P "例如, 如果这三个值为" (&cm (Tt "((hd E).C)") :S) "和" :d ", 那么在" (Code "STEP") "的一次迭代之后, 值为"
       (&cm (Tt "(E.(dohd.C))") :S :d) ". 这意味着首先要对表达式" :E "求值, 之后必须取" :hd
       ". 根据不变量, 在" (Code "STEP") "的若干次迭代之后, 值为" (&cm (Tt "(dohd.C)") (Tt "(e.S)")) "和" :d
       ", 其中" :e "是" :E "在给定存储中的值. 假定" (&= :e (Tt "(e1.e2)")) ", 再过一次迭代, 值为"
       (&cm :C (Tt "(e1.S)") :d) ". 因此, 从原来的值" (&cm (Tt "((hd E).C)") :S :d) "开始, 总的效果是计算出"
       (Tt "hd E") "的值并将其压入值栈, 同时将该表达式从代码栈中弹出.")
    (P "命令执行基于类似的不变量. 设在某一时刻, " :p "在存储" (map1 :X :d) "中执行命令" :C ", 到达新的存储" (map1 :X :e)
       ", 即" (: :C $vdash (&-> (map1 :X :d) (map1 :X :e))) ". 假定" (&cm :Cd :St :Vl) "的值为"
       (&cm (Tt "(C.Cr)") :S :d) ", 即" :C "位于代码栈的顶部. 那么, 在" (Code "STEP") "的若干次迭代之后, 新的值将是"
       (&cm :Cr :S :e) ", 即" :C "的代码将从代码栈中弹出, 值栈不变, 而" :X "的新值将已保存在存储中."))
   (P "不难看出, 任何表达式的求值都会在固定数目的步骤内终止; 不终止的唯一可能来源是实现" :while
      "命令的规则. 这在" (ExRef "4.2") "中处理.")
   (SSec "4.1.2" "解释完整的WHILE语言")
   (P "现在我们说明如何扩展单变量程序的解释器" :u1var ", 以容纳使用若干变量的程序. 为此, 最好先备好某些技术, "
      "我们首先来开发它们. 构造是直接的, 并且使用了来自" (SecRef "3.4.2") "的lookup和update函数.")
   ((Theorem "4.1.2")
    "存在一个WHILE程序" :u "使得对于所有" (∈ :p (Progs :WHILE)) "和所有" (∈ :d (Data :WHILE)) ", 我们有"
    (&= (app (den :p) :d) (app (den :u) (: :p pair-dot :d))) ".")
   ((proof)
    "程序的整体结构由" (FigRef "4.2") "的程序片段给出, 其中" (Code "STEP") "与之前的命令序列类似."
    ((Fig "4.2" "通用程序" :u ".")
     (CodeB "read PD;                           (* Input (p.d)                 *)
 Pgm := hd PD;                     (* p = ((var i) c (var j))     *)
 D   := tl PD;                     (* D = d  (input value)        *)
 I   := hd (tl (hd Pgm))           (* I = i  (input variable)     *)
 J   := hd (tl (hd (tl (tl Pgm)))); (* J = j  (output variable)   *)
 C   := hd (tl Pgm))               (* C = c, program code         *)
 Vl  := update I D nil    (* (var i) initially d, others nil      *)
 Cd  := cons C nil;       (* Cd = (c.nil), Code to execute is c   *)
 St  := nil;              (* St = nil, computation Stack empty    *)
 while Cd do STEP;        (* do while there is code to execute    *)
 Out := lookup J Vl       (* Output is the value of (var j)       *)
write Out;"))
    (P "与前一版本中的" :Vl "不同, 现在" :Vl "是一个由" $k "个变量构成的列表. 初始时, 除了输入变量" (_ :V $i) "被绑定到输入" :d
       "以外, 它们都被绑定到" :nil ". 输出现在是执行结束时变量" (_ :V $j) "的值. 新版本的" (Code "STEP")
       "与之前的版本相同, 除了以下情形:"
       (CodeB "[((var J).Cr),         St ]  &rArr;  Cd := Cr; X := lookup J Vl;
                                  St:=cons X St;
[((:= (var K) E).Cr),  St ]  &rArr;  Cd := cons* E doasgn K Cr;
[(doasgn.(K.Cr)),  (T.Sr) ]  &rArr;  Cd := Cr; St := Sr;
                                  Vl := update K T Vl;")))
   (P "在编程语言理论中, 程序" :u "被称为一个" (Em "自解释器") ", 因为它所解释的语言与编写它的语言相同. 在可计算性理论中, "
      :u "被称为一个" (Em "通用程序") ", 因为它能够模拟任意的程序" :p ".")
   (Sec "4.2" "I语言的通用程序")
   (P "回忆一下" (SecRef "4.1.1") "中构造的单变量WHILE程序的解释器" :u1var ". 通过将" (SecRef "3.7") "的方法应用于" :u1var
      ", 我们得到I的一个通用程序.")
   (P "程序" :u1var "并非I的自解释器, 因为它自身使用了不止一个变量, 例如" :Cd "和" :St
      ". 我们现在利用" (SecRef "3.7") "的编译例子来描述如何构建一个单变量的通用程序.")
   (P "现在我们从" :u1var "构造I的一个真正的自解释器" :i ". 这很容易做到, 因为" (ERef "命题" "3.7.4") "的" (Q "打包")
      "技术将程序" :u1var "翻译为一个等价的单变量程序" :i ", 其满足"
      (&= (den :i :I) (den :i :WHILE) (den :u1var :WHILE)) ". 因此我们证明了")
   ((Theorem "4.2.1")
    "存在I的一个自解释器" :i ", 其使用先前定义的具体句法. {译注: 原文此处的定义编号缺失, 印作" (Q "Definition ??") ".}")
   (H3 "练习")
   ((Ex "4.1")
    "* 证明对于所有单变量的" (∈ :p (Progs :WHILE)) "和所有" (∈ :d $DD) "有"
    (&= (app (den :p) :d) (app (den :u1var) (: :p pair-dot :d)))
    ". 这可以通过对于程序执行的计算长度以及解释器执行的计算长度进行归纳完成.")
   ((Ex "4.2")
    "证明对于任何不含" :while "命令的WHILE程序" :p "和所有" (∈ :d $DD) ", 成立"
    (Dn (app (den :u1var) (: :p pair-dot :d))) ". 这可以通过对于" :p "的长度进行归纳完成.")
   ((Ex "4.3")
    "用一个构造" (Code "repeat C until E") "来扩展WHILE语言, 其具有类似于Pascal的语义. 非形式化地解释该语义, 例如, "
    :E "在何时被求值? 扩展" :u1var "以解释这个新的构造 (仍然针对只有一个变量的程序).")
   (H3 "参考文献")
   (P "通用程序最早出现于Turing的论文 " (Cites 170) " 中, 此后几乎出现在每一本已出版的可计算性书籍之中. I的通用程序与 "
      (Cites 85) " 中所勾勒的那个非常相似.")))
(define part-5
  (list
   (Ch "5" "可计算性理论基础")
   (P (SecRef "2") "建立了我们的计算模型WHILE {译注: 原文此处的章号缺失, 印作" (Q "Chapter ??") ".}, "
      (SecRef "3") "给出了一种将WHILE程序作为输入传递给其他WHILE程序的方法, 而" (SecRef "4") "表明了通用程序的存在性. "
      "现在我们可以陈述并证明可计算性理论的一些基本结果了, 其中包括那些在" (SecRef "1") "中已被非形式化地证明的结果.")
   (P (SecRef "5.1") "定义了可计算函数和可判定集合的概念, 以及两个相关的概念, 即半可判定集合和可枚举集合. "
      (SecRef "5.2") "呈现了一个WHILE程序的特化器. " (SecRef "5.3") "证明停机问题不可判定. "
      (SecRef "5.4") "证明所有只依赖于程序的输入-输出行为的WHILE程序性质都是不可判定的. "
      (SecRef "5.5") "证明可判定集合和半可判定集合的一些性质, 而" (SecRef "5.6") "说明停机问题是半可判定的. "
      (SecRef "5.7") "证明可枚举集合和半可判定集合的一些性质.")
   (Sec "5.1" "可计算性, 可判定性, 可枚举性")
   (P "如前所述, 此后称一个函数是" (Em "可计算的") ", 如果它可由某个WHILE程序计算:")
   ((Definition "5.1.1")
    "一个部分函数" (func $f $DD $DDb) "是WHILE" (Em "可计算的") ", 当且仅当存在一个WHILE程序" :p "使得"
    (&= $f (den :p)) ", 即对于所有" (∈ (&cm :d :e) $DD) ":"
    (Ol (Li "如果" (&= (app $f :d) $bottom) ", 那么" (&= (app (den :p) :d) $bottom) ".")
        (Li "如果" (&= (app $f :d) (∈ :e $DD)) ", 那么" (&= (app (den :p) :d) :e) ".")))
   (P "一个集合" $A "将被称为可判定的, 如果" $A "的成员资格问题可由一个" (Em "总是终止")
      "的程序回答. 如果这个程序可能会在" $A "以外的元素上循环, 那么该集合将被称为半可判定的.")
   (P "我们将证明半可判定性等价于" (Em "可枚举性") ", 其中一个集合" $A "被称为可枚举的, 如果存在某个程序, 其以某种顺序列出"
      $A "的所有元素, 并且" (Em "只") "列出" $A "的元素. 这允许重复, 并且不一定按照任何特定的顺序列出" $A
      "的元素, 例如, 顺序不必是递增的, 也不必没有重复.")
   ((Definition "5.1.2")
    (Ol (Li "一个集合" (&sube $A $DD) "是WHILE" (Em "可判定的") ", 当且仅当存在一个WHILE程序" :p "使得对于所有"
            (∈ :d $DD) "有" (Dn (app (den :p) :d)) ", 并且" (∈ :d $A) "当且仅当" (&= (app (den :p) :d) :true) ".")
        (Li "一个集合" (&sube $A $DD) "是WHILE" (Em "半可判定的") ", 当且仅当存在一个WHILE程序" :p "使得对于所有"
            (∈ :d $DD) ": " (∈ :d $A) "当且仅当" (&= (app (den :p) :d) :true) ".")
        (Li "一个集合" (&sube $A $DD) "是WHILE" (Em "可枚举的") ", 当且仅当" (&= $A $empty) "或者存在一个WHILE程序" :p
            "使得对于所有" (∈ :d $DD) "有" (Dn (app (den :p) :d)) ", 并且"
            (&= $A (setI (app (den :p) :d) (∈ :d $DD))) ".")))
   (Sec "5.2" "Kleene的" (Em "s-m-n") "定理")
   (P "回忆一下来自" (SecRef "3") "的特化器的概念. 现在我们证明, 存在一个用WHILE编写的从WHILE到WHILE的程序特化器.")
   ((Theorem "5.2.1")
    "存在一个WHILE程序" :spec "使得对于所有" (∈ :p (Progs :WHILE)) "和" (∈ :s (Data :WHILE)) ", "
    (∈ (app (den :spec) (: :p pair-dot :s)) (Progs :WHILE)) ", 并且对于所有" (∈ :d (Data :WHILE)) "有"
    (MB (&= (app (den (app (den :spec) (: :p pair-dot :s))) :d)
            (app (den :p) (: :s pair-dot :d))) "."))
   ((proof)
    "给定一个程序" :p ":"
    (CodeB "read X; C; write Y")
    "给定输入" :s ", 考虑以下程序" :p_s ":"
    (CodeB "read X; X := cons s X; C; write Y")
    "显然成立" (&= (app (den :p) (: :s pair-dot :d)) (app (den :p_s) :d)) ". 因此, 只需编写一个程序, 其将序对" (Pair :p :s)
    "变换为" :p_s ", 其中" :p_s "和" :p "都表达为" $DD "中的数据值. 程序" :p "表达为数据是:"
    (CodeB "((var i) " (Und "C") " (var j))")
    "其中" (Uline :C) "是" :C "的数据表示. 那么" :p_s "表达为数据是:"
    (CodeB "((var i) (; (:= (var i) (cons (quote s) (var i))) " (Und "C") ") (var j))")
    "从" :p "到" :p_s "的变换由以下程序" :spec "完成, 其使用了" (SecRef "2.1.7") "的" (Code "list") "记号. "
    (Code "ConsExp :=...") ", " (Code "NewC:=...") "和" (Code "AssignX:=...") "中的" (Code "\"cons\"") ", "
    (Code "\":=\"") "和" (Code "\";\"") "是" $DD "中相异的值, 如" (ERef "定义" "3.2.1") "那样."
    (CodeB "read PS;                      (* PS is (((var i) " (Und "C") " (var j)).s)   *)
 P       := hd PS;            (* P  is ((var i) " (Und "C") " (var j))       *)
 S       := tl PS;            (* S  is s                         *)
 Vari    := hd P;             (* Vari is (var i)                 *)
 C       := hd (tl P)         (* C is " (Und "C") "                          *)
 Varj    := hd (tl (tl P));   (* Varj is (var j)                 *)
 QuoteS  := list \"quote\" S;
 ConsExp := list \"cons\" QuoteS Vari;
 AssignX := list \":=\" Vari ConsExp;
 NewC    := list \";\" AssignX C ;
 NewP    := list Vari NewC Varj;
write NewP;"))
   (P "相同的想法可以推广, 以将接受" (&+ $m $n) "个参数的程序相对于其前" $m "个参数特化. 这在递归函数论中被称为Kleene的"
      (Em "s-m-n定理") ", 并在那里扮演着重要的角色.")
   (P "上面的特化器相当平凡, 因为它只是通过添加一个新的赋值来" (Q "冻结") :X "的值. 看起来, " :spec
      "有时能够更为广泛地利用其对于" :p "的第一个输入的了解, 办法是在特化时执行" :p "的所有只依赖于" :s
      "的计算. 这的确可以做到, 并且在编程语言界被称为" (Em "部分求值") ". 我们将在本书的下一部分回到这个主题.")
   (Sec "5.3" "停机问题的不可解性")
   (P "现在我们来说明, WHILE程序的停机问题的不可解性蕴涵着许多其他问题也是不可解的. 正如我们将在" (SecRef "10")
      "中看到的, 这也包括许多自然的问题.")
   ((Theorem "5.3.1")
    "全函数"
    (MB (&= (app $halt :a)
            (Choice0
             (:true (: (Mtext "如果&nbsp;") (&= :a (Pair :p :d)) (Mtext "&nbsp;且&nbsp;") (Dn (app (den :p) :d))))
             (:false (Mtext "否则")))))
    "不可由任何WHILE程序计算.")
   ((proof)
    (ERef "推论" "1.4.8") "的证明完全适用于WHILE程序. {译注: 原文此处写作" (Q "Proposition 1.4.4")
    ", 应为笔误.}")
   (P "以上的停机问题被表述为计算函数" $halt "的问题; 就此而言, 它是不可计算的. 我们也可以将相同的问题表述为判定以下"
      $DD "的子集的成员资格的问题:"
      (MB (&= $HALT
              (setI (Pair :p :d)
                    (&cm (∈ :p (Progs :WHILE)) (∈ :d (Data :WHILE)))
                    (Mtext "&nbsp;且&nbsp;") (Dn (app (den :p) :d)))))
      "容易看出这个集合是不可判定的. 如果它是WHILE可判定的, 那么很容易推出" $halt "是可计算的. 类似地, 如果" $halt
      "是WHILE可计算的, 那么立即可以推出" $HALT "是WHILE可判定的.")
   (Sec "5.4" "Rice定理")
   (P "Rice定理表明停机问题的不可解性远非一个独特的现象; 事实上, "
      (Em "所有非平凡的外延的程序性质都是不可判定的") ".")
   ((Definition "5.4.1")
    (Ol (Li "一个" (Em "程序性质") $A "是" (Progs :WHILE) "的一个子集.")
        (Li "一个程序性质" $A "是" (Em "非平凡的") ", 如果" (: (cur0 $) $!= $A $!= (Progs :WHILE)) ".")
        (Li "一个程序性质" $A "是" (Em "外延的") ", 如果对于所有满足" (&= (den :p) (den :q)) "的"
            (∈ (&cm :p :q) (Progs :WHILE)) ", 都有" (∈ :p $A) "当且仅当" (∈ :q $A) ".")))
   (P "换言之, 一个程序性质是通过将所有程序的世界划分为两部分来刻画的: 具有该性质的程序, 以及不具有该性质的程序. "
      "一个非平凡的程序性质是至少被一个程序满足, 但不被所有程序满足的性质. 一个外延的程序性质只依赖于程序的输入-输出行为, "
      "因而独立于其外观, 大小, 运行时间, 或其他所谓的" (Em "内涵") "特征.")
   (P "程序" :p "的性质的一个例子如下: 是否" (&= (app (den :p) :nil) :nil) "? 这是外延的, 因为" (&= (den :p) (den :q))
      "蕴涵着" (&= (app (den :p) :nil) :nil) "当且仅当" (&= (app (den :q) :nil) :nil)
      ". 另一方面, 以下程序性质是" (Em "非外延的") ": " :p "中变量的数目是否大于100? 这是显然的, 因为可以有两个不同的程序"
      (&cm :p :q) ", 它们计算相同的输入-输出函数" (&= (den :p) (func (den :q) $DD $DDb))
      ", 但是其中一个具有超过100个变量而另一个没有.")
   ((Theorem "5.4.2")
    "如果" $A "是一个外延且非平凡的程序性质, 那么" $A "是不可判定的.")
   ((proof)
    "假定非平凡的" $A "既是外延的, 又是可判定的. 我们将证明这蕴涵着停机问题是可判定的, 而它并不是. 令" :b
    "是一个计算处处未定义的函数的程序: 对于所有" (∈ :d $DD) "有" (&= (app (den :b) :d) $bottom) ", 例如"
    (CodeB "read X; while true do X := X; write Y")
    "首先假定" $A "包含" :b ". 根据外延性, " $A "必然也包含所有其他计算处处未定义的函数的程序. 根据" $A "的非平凡性, "
    (Progs :WHILE) "中必然存在一个不在" $A "中的程序" :c "."
    (P "现在我们说明, 如果有" $A "的一个判定过程, 那么停机问题 (是否" (&= (app (den :p) :e) $bottom)
       "?) 可以如何解决. 设我们给定了" (Progs :WHILE) "中的一个具有以下形式的程序:"
       (CodeB "p  =  read Y; C; write Result")
       "以及其输入的一个值" (∈ :e $DD) ", 我们想要判定是否" (&= (app (den :p) :e) $bottom) ". 不失一般性, 程序" :p "和" :c
       "没有公共的变量 (否则只需重命名" :p "中的变量). 构造以下程序" :q " (使用" (SecRef "2.1.7") "的宏记号):"
       (CodeB "read X;             (* Read X                                 *)
  Resultp := p e;   (* First, run program p on the constant e *)
  Resultc := c X;   (* Then run program c on input X          *)
write Resultc")
       "显然, 如果" (Up (app (den :p) :e)) ", 那么对于所有" (∈ :d $DD) "有" (Up (app (den :q) :d)) ". 另一方面, 如果"
       (Dn (app (den :p) :e)) ", 那么对于所有" (∈ :d $DD) "有" (&= (app (den :q) :d) (app (den :c) :d)) ". 因此"
       (MB (&= (den :q)
               (Choice0
                ((den :b) (: (Mtext "如果&nbsp;") (&= (app (den :p) :e) $bottom)))
                ((den :c) (: (Mtext "如果&nbsp;") (&!= (app (den :p) :e) $bottom)))))))
    (P "如果" :p "在" :e "上不停机, 那么" (&= (den :q) (den :b)) ", 于是外延性和" (∈ :b $A) "这一事实蕴涵" (∈ :q $A)
       ". 如果" :p "在" :e "上确实停机, 那么" (&= (den :q) (den :c)) ", 再次根据外延性, " (&!in :c $A) "蕴涵"
       (&!in :q $A) ". 因此, " :p "在" :e "上停机当且仅当" (&!in :q $A) ", 从而" $A
       "的可判定性蕴涵停机问题的可判定性.")
    (P "以上论证适用于" (∈ :b $A) "的情形. 如果" (&!in :b $A) ", 那么完全相同的论证可以应用于"
       (&= (Oline $A) (&setminus (Progs :WHILE) $A)) ". 两种情形都蕴涵停机问题的可判定性, 因此" $A
       "是可判定的这一假设必然为假."))
   (P "总而言之, 关于程序的输入-输出行为的所有非平凡问题都是不可判定的. 例如"
      (Ul (Li (app (den :p) :nil) "是否收敛?")
          (Li "集合" (setI :d (app (den :p) :d) (Mtext "&nbsp;收敛"))
              "是有限集合吗? 是无限集合吗? {译注: 原文将右花括号误置于" (Q "converges") "之前.}")
          (Li (den :p) "是全函数吗?"))
      "以及" (Em "许多") "其他问题.")
   (Sec "5.5" "可判定集合与半可判定集合的对比")
   (P "在本节中我们呈现一些关于WHILE可判定集合和半可判定集合的结果. 在其中一个结果里, 我们会遇到我们的解释器" :u "的第一个应用.")
   ((Theorem "5.5.1")
    (Ol (Li "任何有限集合" (&sube $A $DD) "都是可判定的.")
        (Li "如果" (&sube $A $DD) "是可判定的, 那么" (&setminus $DD $A) "也是.")
        (Li "任何可判定集合都是半可判定的.")
        (Li (&sube $A $DD) "是可判定的, 当且仅当" $A "和" (&setminus $DD $A) "都是半可判定的.")))
   ((proof)
    (Ol (Li "如果" (&sube (&= $A (setE (_ :d $1) $..h (_ :d $n))) $DD) ", 那么它可由以下程序判定:"
            (CodeB "read X;
  if (=? X d" (Sub "1") ") then X := true else
  if (=? X d" (Sub "2") ") then X := true else
    ...
  if (=? X d" (Sub (I "n")) ") then X := true else
    X := false;
write X"))
        (Li "令" (&= :p (Tt "read X; C; write R")) "判定" $A ". 那么" (&setminus $DD $A) "可由以下程序判定:"
            (CodeB "read X;
  C;
  R := not R;
write R;"))
        (Li "由" (ERef "定义" "5.1.2") "显然.")
        (Li (Q "仅当") "部分由3和2推出. 对于" (Q "当") "的部分, 我们使用一种叫做" (Em "交错执行")
            " (dovetailing) 的技术. 其想法是通过交错两个计算的步骤来同时模拟它们, 每次执行一步. {原注: 同时交错执行无界多个计算的技术将用于"
            (ExRef "13.5") "和" (SecRef "20") ".} 现在设" $A "由程序" :p "半判定:"
            (CodeB "read X1; C1; write R1")
            "并且" (&setminus $DD $A) "由程序" :q "半判定:"
            (CodeB "read X2; C2; write R2")
            "其中我们可以假定" (Code "C1") "和" (Code "C2") "没有公共的变量."
            (P "给定" (∈ :d $DD) ", 如果" (∈ :d $A) ", 那么" (&= (app (den :p) :d) :true) "; 如果"
               (∈ :d (&setminus $DD $A)) ", 那么" (&= (app (den :q) :d) :true) ". 因此, 要判定" $A
               "的成员资格, 可以交替运行" :p "和" :q ", 每次一步, 直到其中之一终止并输出" :true ".")
            (P "利用WHILE的通用程序, 这很容易完成; 细节作为练习留给读者."))))
   ((Theorem "5.5.2")
    (Ol (Li "如果" (&cm $A $B) "是可判定的, 那么" (&union $A $B) "和" (: $A (Mo "&cap;") $B) "都是可判定的.")
        (Li "如果" (&cm $A $B) "是半可判定的, 那么" (&union $A $B) "和" (: $A (Mo "&cap;") $B) "都是半可判定的.")))
   (Sec "5.6" "停机问题是半可判定的")
   (P (ERef "定理" "5.3.1") "确立了停机问题是不可判定的. 现在我们说明它是半可判定的.")
   ((Theorem "5.6.1")
    "WHILE程序的停机问题是半可判定的.")
   ((proof)
    "这可以通过WHILE的通用程序" :u "来证明:"
    (CodeB "read PD;
  Vl:= u PD;
write true;")
    "其中我们使用了宏记号" (Code "Vl := u PD") ". 给定输入" (Pair :p :d) ", " (Code "Vl := u PD")
    "的命令序列会终止, 当且仅当程序" :p "在输入" :d "上终止. 因此, 上面的程序写出" :true ", 当且仅当其输入在" $HALT "之中.")
   ((Corollary "5.6.2")
    (&setminus $DD $HALT) "既不是可判定的, 也不是半可判定的.")
   ((proof) "由" (ERef "定理" "5.5.1") "立得.")
   (Sec "5.7" "可枚举性与半可判定性的联系")
   (P "不难证明 (尽管不像对于" $NN "那样容易) " $DD "的元素可以按顺序逐个枚举:")
   ((Lemma "5.7.1")
    (Ol (Li "存在" $DD "的所有元素的一个枚举" (&cm (_ :d $0) (_ :d $1) $..h) ", 其满足" (&= (_ :d $0) :nil)
            ", 并且没有元素重复;")
        (Li "存在命令" (Code "start") "和" (Code "next") ", 其满足对于任何" (: $i (Mo "&ge;") $0) ", 在执行"
            (den (Tt "start; next; ...; next")) " (" (Code "next") "出现" $i "次) 之后, 变量" (Code "New") "的值为"
            (_ :d $i) ".")))
   ((Fig "5.1" "枚举" $DD ".")
    "程序" (Code "start") ":"
    (CodeB "L := ();
N := (nil);
New := hd N;")
    "程序" (Code "next") ":"
    (CodeB "N := tl N;
Old := L;
Tmp := cons (cons New New) nil;
while Old do
  Tmp := cons (cons New (hd Old)) Tmp;
  Tmp := cons (cons (hd Old) New) Tmp;
  Old := tl Old;
N := append N Tmp;
L := cons New L;
New := hd N;"))
   ((proof)
    (FigRef "5.1") "展示了" (Code "start") "和" (Code "next") "的WHILE代码. 解释: 它们遵循定义性的等式"
    (&= $DD (&union (setE :nil) (&c* $DD $DD))) ", 并使用了以下事实: 如果" (&sube $X $DD) "且" (&!in :d $X) ", 那么"
    (MB (&= (&c* (par0 (&union $X (setE :d))) (par0 (&union $X (setE :d))))
            (&union (&c* $X $X) (setE (Pair :d :d))
                    (setI (Pair :d :x) (∈ :x $X))
                    (setI (Pair :x :d) (∈ :x $X)))) ".")
    (P "创建的树被放在列表" :N "上. 一旦它们在创建更大的树时完成了使命, 就会被移动到列表" :L "上, 而" (Code "New") "总会是"
       :N "的第一个元素. 因此, 初始时" :N "包含单独一棵树" :nil ", 而" :L "为空. 每当执行" (Code "next") "时, 一棵树"
       (Code "New") "从列表" :N "中移除, 并与所有已在" :L "中的树以及其自身配对. 由此创建的树被添加到" :N ", 而" (Code "New")
       "本身被添加到" :L ".")
    (P "以下断言很容易验证:")
    (P "(1) 每次迭代都向" :L "添加单独一个元素.")
    (P "(2) " $DD "的每个元素最终都会被放到" :L "上."))
   (SSec "5.7.1" "可枚举性由半可判定性刻画")
   ((Theorem "5.7.2")
    "以下关于一个集合" (&sube $A $DD) "的陈述是等价的:"
    (Ol (Li $A "是WHILE可枚举的.")
        (Li $A "是WHILE半可判定的.")
        (Li $A "是一个WHILE可计算部分函数的值域, 于是对于某个" :p "有"
            (MB (&= $A (setI (app (den :p) :d) (∈ :d $DD) (Mtext "&nbsp;且&nbsp;") (&!= (app (den :p) :d) $bottom))) "."))
        (Li $A "是一个WHILE可计算部分函数的定义域, 于是对于某个" :p "有"
            (MB (&= $A (setI (∈ :d $DD) (&!= (app (den :p) :d) $bottom))) "."))))
   ((proof)
    "我们证明1蕴涵2, 2蕴涵3, 3蕴涵1, 并且2等价于4."
    (P (B "1 &rArr; 2. ") "如果" (&= $A $empty) ", 那么2平凡地成立, 于是假定存在一个WHILE程序" :p "使得对于所有" (∈ :d $DD)
       "有" (Dn (app (den :p) :d)) ", 并且" (&= $A (setI (app (den :p) :d) (∈ :d $DD))) ". 令"
       (&cm (_ :d $0) (_ :d $1) $..h) "如" (ERef "引理" "5.7.1") "的枚举中那样.")
    ((Fig "5.2" "1 &rArr; 2.")
     (CodeB "read D;
 start; GO := true
 while GO do
   Y := p New;
   if (=? Y D) then GO:=false;
   next;
write true"))
    (P (FigRef "5.2") "的程序, 给定输入" :d ", 计算" (&cm (app (den :p) (_ :d $0)) (app (den :p) (_ :d $1)) $..h)
       ", 并将" :d "与它们逐个比较. 如果对于某个" $i "有" (&= :d (app (den :p) (_ :d $i)))
       ", 那么该程序会在写出" :true "之后终止. 如果对于所有" $i "有" (&!= :d (app (den :p) (_ :d $i)))
       ", 那么该程序会无限循环, 这对于2而言是足够的. {译注: 原文此处写作" (&= :d (_ :d $i)) "和" (&!= :d (_ :d $i))
       ", 并称该程序为" :p ", 应为笔误.}")
    (P (B "2 &rArr; 3. ") "假定" $A "由形式为" (Code "read I; C; write R") "的程序" :p "半判定, 并构造" (FigRef "5.3")
       "的程序" :q ".")
    ((Fig "5.3" "2 &rArr; 3.")
     (CodeB "read I;
 Save := I;
 C;
 if R then SKIP else while true do SKIP;
write Save"))
    (P "显然, " (Dn (app (den :p) :d)) "和" (&= (app (den :p) :d) :true) "一起蕴涵" (&= (app (den :q) :d) :d)
       ". 另一方面, 如果" (Up (app (den :p) :d)) "或者" (&!= (app (den :p) :d) :true) ", 那么" (Up (app (den :q) :d))
       ". 因此, " (∈ :d $A) "当且仅当" (&= (app (den :q) :d) :d) ", 于是"
       (&= $A (setI (app (den :q) :e) (∈ :e $DD) (Mtext "&nbsp;且&nbsp;") (Dn (app (den :q) :e)))) ".")
    (P (B "3 &rArr; 1. ") "如果" (&= $A $empty) ", 那么1平凡地成立, 于是假定" $A "至少包含一个成员" :d0 ", 并且" $A
       "是部分函数" (den :p) "的值域, 其中" (&= :p (: (Tt "((var&nbsp;") (^ :nil $1) (Tt ")&nbsp;C&nbsp;(var&nbsp;") (^ :nil $1) (Tt "))")))
       ", 即" (&= $A (app $rng (den :p))) ". 定义" $f "满足" (&= (app $f :nil) :d0) ", 并且"
       (MB (&= (app $f (: :e pair-dot :d))
               (Choice0
                ((app (den :p) :d) (: (Mtext "如果&nbsp;") :p (Mtext "&nbsp;应用于&nbsp;") :d (Mtext "&nbsp;时在&nbsp;") (&abs :e) (Mtext "&nbsp;步之内停止")))
                (:d0 (Mtext "否则")))))
       $f "显然是全函数. " (Em "断言") ": " (&= $A (app $rng $f)) ". " $sube "的证明: 如果"
       (∈ :a (&= $A (app $rng (den :p)))) ", 那么对于某个" (∈ :d $DD) "有" (&= :a (app (den :p) :d))
       ". 因此, " :p "应用于" :d "时在某个数目的步骤之内终止, 将该数目称为" $m ". 那么显然"
       (MB (&= (app $f (: (^ :1 $m) pair-dot :d)) (app (den :p) :d) :a) ",")
       "于是" (∈ :a (app $rng $f)) ". " (Mo "&supe;") "的证明: " $f "的值域中的值要么具有" (app (den :p) :d)
       "的形式, 从而在" (den :p) "的值域中, 于是在" $A "中, 要么是" :d0 ", 其也在" $A "中. 最后, " (FigRef "5.4")
       "的程序" :q "计算" $f ", 其使用了来自通用程序" :u "的" (Code "STEP") "宏.")
    ((Fig "5.4" "3 &rArr; 1.")
     (CodeB "read TD;            (* Input (t.d)                        *)
  D  := tl TD;      (* D = d                              *)
  Vl := update nil D nil (* (var nil" (Sup "1") ") init'ly d, others nil *)
  Cd := cons C nil; (* Cd = (C.nil), Code to execute is C *)
  St := nil;        (* St = nil,     Stack empty          *)
  Time := hd TD;    (* Time = t,     Time bound is t      *)
  while Cd do       (* Run p for up to t steps on d       *)
    STEP; Time := tl Time;
    if (=? Time nil) then Cd := nil;  (* Abort if time out *)

if Time       (* Output d0 if time ran out, else nil" (Sup "1") " value *)
   then Out := lookup nil" (Sup "1") " Vl else Out := d0;
write Out;"))
    (P (B "2 &hArr; 4. ") "一个半判定" $A "的程序" :p "可以修改为除非其输出为" :true "否则无限循环, 因此2蕴涵4. 如果" :p
       "如4中那样, 那么将其" :write "命令替换为" (Code "write true") "就给出了一个半判定" $A "的程序."))
   (SSec "5.7.2" "递归集合和递归可枚举集合")
   (P "前面的定理为以下定义提供了正当性, 其定义了可计算性理论的两个核心概念. 尽管到目前为止我们只考虑了WHILE和I语言, "
      "但是由于" (SecRef "8") "的" (Q "健壮性") "结果, 我们将会看到, 这些概念相对于使用何种计算形式系统是不变的.")
   ((Definition "5.7.3")
    "一个集合" $A "是" (Em "递归的") " (也称为" (Em "可判定的") "), 当且仅当存在一个判定问题" (Q (∈ $x $A) "?") "的程序"
    (den :p) ". 一个集合" $A "是" (Em "递归可枚举的") " (或者简称为" (Em "r.e.") "), 当且仅当存在一个半判定问题"
    (Q (∈ $x $A) "?") "的程序" (den :p) ".")
   (H3 "练习")
   ((Ex "5.1")
    "考虑语言" (Code "WHILE-forloop") ", 其与WHILE一样, 只是没有" :while "命令, 取而代之的是一个命令"
    (CodeB "for X := alltails(E) do C")
    "其非形式化的语义为: 首先, " :E "被求值, 产生一个值" :d ". 如果" (&= :d (Tt "(d1.d2)")) ", 那么" :X "先被绑定到" :d
    ", 并且命令" :C "被执行一次. 然后, 将" :X "绑定到" (Code "d2") ", 重复相同的过程. 以这种方式, 命令" :C
    "被反复执行, 直到" :X "被绑定到原子" :nil " (这最终必然会发生). 此时" (Code "for") "命令终止, 控制转到下一条命令."
    (Ol (Li "用类似于WHILE语义的规则来定义" (Code "WHILE-forloop") "的语义, 以及语义函数" (den :p (Tt "FL")) ".")
        (Li "说明如何将" (Code "WHILE-forloop") "程序翻译为等价的WHILE程序.")
        (Li "使用WHILE的语义以及你在 (1) 中给出的" (Code "WHILE-forloop") "的语义, 证明你在 (2) 中的构造是正确的.")
        (Li (Code "WHILE-forloop") "程序的停机问题是可判定的吗?")
        (Li "所有可计算函数都能由" (Code "WHILE-forloop") "程序计算吗?")))
   ((Ex "5.2")
    "如下定义全函数" $g ": 对于任何" (Code "WHILE-forloop") "程序" :p ", "
    (&= (app $g :p) (split2 (Tt "not") (app (den :p (Tt "FL")) :p))) ". 证明" $g "不可由任何" (Code "WHILE-forloop")
    "程序计算; 并证明" $g (Em "可以") "由WHILE程序计算."
    (P "推论: " (Code "WHILE-forloop") "语言不能模拟WHILE语言."))
   ((Ex "5.3")
    "证明一个给定的程序是否计算一个全函数是不可判定的.")
   ((Ex "5.4")
    (Em "提示:") " 证明一个程序是否计算恒等函数是不可判定的, 并由此推出更一般的结果. {译注: 本条似乎是"
    (ExRef "5.3") "的提示, 原文误将其排为单独的练习.}")
   ((Ex "5.5")
    "使用Rice定理证明" (Em "不必要代码消除") "是不可判定的: 给定一个带有一个指定的" :while "命令的程序" :p
    (CodeB "read X; C1; while E do C; C2; write Y")
    "每次控制到达该命令时测试" :E "是否都为假是不可判定的.")
   ((Ex "5.6")
    "证明" (ERef "定理" "5.5.1") "的第4部分. 提示: 你将需要通用程序的两个副本.")
   ((Ex "5.7")
    "* 证明" (ERef "定理" "5.5.2") ". 提示: 对于可判定的" (&cm $A $B) "的结果是直接的, " (: $A (Mo "&cap;") $B)
    "的半可判定性也是如此. 对于" (&union $A $B) "的半可判定性, 使用" (ERef "定理" "5.7.2") ", 或者"
    (ERef "定理" "5.5.1") "第4部分的" (Q "交错执行") "技术.")
   ((Ex "5.8")
    "列出由" (ERef "引理" "5.7.1") "给出的" $DD "的前10个元素.")
   ((Ex "5.9")
    "使用归纳法证明" (ERef "引理" "5.7.1") "的证明中关于" $DD "的枚举的两个断言.")
   ((Ex "5.10")
    "* 列表" (Code "Tmp") "中的序对 (" (ERef "引理" "5.7.1") ") 由" (Code "append") "添加到列表" :N
    "的末尾. 说明将它们添加到" :N "的开头这一更简单的替代方案行不通. 如果做出这样的更改, 那么前面的" (ExRef "5.9")
    "的证明中什么地方会出错?")
   ((Ex "5.11")
    "设计替代的" (Code "start") "和" (Code "next") "命令, 使得调用" (Code "next") "时只花费" (app $O $n) "时间, 其中" $n
    "是列表" :L "的长度. 提示: 找到一种更快的方式来实现" (Code "append") "的效果. 如果方便的话, 可以使用更多变量.")
   ((Ex "5.12")
    "* 设计替代的" (Code "start") "和" (Code "next") "命令, 使得调用" (Code "next") "时只花费常数时间. 提示: 在每次"
    (Code "next") "调用时, 唯一必要的动作是将一个新的元素添加到" :L ". 找到一种方式来将元素添加到" :N
    "的操作推迟到需要之时. 一种方法见于 " (Cites 21) ".")
   ((Ex "5.13")
    "证明如果一个无限集合是WHILE可枚举的, 那么它可以无重复地WHILE枚举 (即它是一个一对一的有效全函数的值域).")
   ((Ex "5.14")
    "令" $DD "具有" (ERef "引理" "5.7.1") "中的序. 证明一个无限集合" $A
    "可以按递增的顺序枚举 (即它是一个严格递增函数的值域), 当且仅当它是可判定的.")
   ((Ex "5.15")
    "证明一个集合" (&!= $A $empty) "是可判定的, 如果它是"
    (Ul (Li "一个WHILE可计算的单调全函数的值域; 或者")
        (Li "一个大于恒等函数的WHILE可计算全函数的值域.")))
   ((Ex "5.16")
    "* 证明任何无限的WHILE可枚举集合必然包含一个无限的WHILE可判定子集. " (Em "提示:") " 使用" (ExRef "5.14") "的结果.")
   ((Ex "5.17")
    "证明存在一个" (Em "固定的") "程序" (_ :p $0) ", 使得确定对于给定的" (∈ :d $DD) ", " (app (den (_ :p $0)) :d)
    "是否终止是不可判定的.")
   (H3 "参考文献")
   (P "本章证明的大多数结果都出现在可计算性理论先驱们的经典论文中. " (Em "s-m-n") "定理由Kleene在论文 " (Cites 98)
      " 中证明, 并且也出现在他的书 " (Cites 100) " 中. 停机问题首先由Kleene " (Cites 98) ", Turing " (Cites 170) " 和Church "
      (Cites 22 23) " 研究. Rice " (Cites 151) " 发展了一种证明集合不可判定的一般技术. 通用程序最早出现于Turing的论文 "
      (Cites 170) ". 递归可判定集合和可枚举集合的性质以及它们之间的关系由Kleene " (Cites 99) " 和Post " (Cites 142 143)
      " 研究.")))
(define part-6a
  (list
   (Ch "6" "元编程, 自应用, 和编译器生成")
   (P "在本章中, 我们研究可计算性的一些与" (Em "运行时间") "有关的方面, 即计算所花费的步骤数目. 有两个方面受到特别的关注: "
      (Em "元程序的执行") ", 即编译器, 解释器和特化器的执行, 以及" (Em "自应用")
      ", 例如将一个程序应用于其自身, 特别是将一个特化器应用于其自身.")
   (P "本章的主要目的不是证明可计算性理论中的新结果 (尽管Futamura投影对于某些理论家来说可能是新的). "
      "相反, 我们的主要目标是将本书直至" (SecRef "5") "的材料的或许有些枯燥的框架和结果与日常的计算实践联系起来.")
   (P "这涉及将编译和解释的时间使用联系起来; 多层解释的有害影响; 在编译实践中使用" (Q "自举")
      " (自应用的一种形式) 来获得灵活性和速度. 最后但同样重要的是, Futamura投影说明了如何使用一个特化器和一个解释器来"
      (Em "编译") ", " (Em "生成编译器") ", 甚至" (Em "生成一个编译器生成器")
      ", 后者再次是通过自应用. 有趣的是, Futamura投影不仅在理论上可行, 在实践中也效果良好, 尽管其实际应用不是本书的主题 (见 "
      (Cites 89) ").")
   (P (SecRef "6.1") "首先将运行时间引入编程语言的概念, 得到" (Em "计时") "编程语言. " (SecRef "6.2") "关心的是解释. "
      (SecRef "6.3") "描述编译器的自应用, 而" (SecRef "6.4") "引入" (Em "部分求值")
      ", 即将程序特化用于自动程序优化的成熟实践. " (SecRef "6.5")
      "说明如何将其应用于编译和编译器生成, 并讨论一些效率问题, 表明自应用实际上可以带来加速而非减速.")
   (P "最后两节 (更关注理论问题的读者或许希望跳过) 包括: " (SecRef "6.6") ", 关于在实际应用中特化器所应具有的合意性质; 以及"
      (SecRef "6.7") ", 其勾勒了一个用于部分求值的离线算法.")
   (Sec "6.1" "计时编程语言")
   ((Definition "6.1.1")
    "一个" (Em "计时编程语言") :L "由以下资料构成:"
    (Ol (Li "两个集合, " (Progs :L) "和" (Data :L) ";")
        (Li "一个函数" (func (den $bull :L) (Progs :L) (par0 (&-> (Data :L) (Datab :L)))) "; 以及")
        (Li "一个函数" (func (^ $time :L) (Progs :L) (par0 (&-> (Data :L) $NNb))) ", 其满足对于任何" (∈ :p (Progs :L)) "和"
            (∈ :d (Data :L)) ", " (&= (app (den :p :L) :d) $bottom) "当且仅当" (&= (app (Time :p :L) :d) $bottom) "."))
    "2中的函数是" :L "的" (Em "语义函数") ", 其将每个" (∈ :p (Progs :L)) "与一个相应的从" (Data :L) "到" (Data :L)
    "的部分输入-输出函数联系起来. 3中的函数是" :L "的" (Em "运行时间函数")
    ", 其将每个程序和输入与该程序应用于该输入的计算所花费的步骤数目联系起来.")
   (P "关于程序运行时间, 本书的复杂度理论部分还有更多的内容要讲. 在本章中, 我们只是非形式化地讨论解释, 特化等的时间方面, "
      "依赖于读者的经验和直觉.")
   (Sec "6.2" "解释开销")
   (P "在第一小节里, 我们讨论实践中的开销, 即对于现有解释器的开销, 第二小节则关心解释器的自应用. 我们将会看到, "
      "解释开销可以相当可观, 并且当一个解释器被用来解释另一个解释器时, 开销必须相乘.")
   (P (SecRef "6.4") "将说明, 只要有一个高效的程序特化器, 就可以 (自动地) 去除这一开销.")
   (SSec "6.2.1" "实践中的解释开销")
   (P "在本小节和下一小节里, 我们关心实践中的解释器, 因此要处理这样的问题: 一个解释器能有多快, 即实际的解释器的运行时间的"
      (Em "下") "界是什么. 设我们有一个用语言" :L "编写的" :S "-解释器" :int ", 即"
      (diagram 130 62 (:math 88 31 #:anchor "end" #:w 80 :int $in) (:ibox 92 3 :S :L)))
   (P "在实践中, 假定人们手头既有一台" :L "-机器, 又有一台" :S "-机器, 那么解释往往比直接执行" :S "-程序要慢得多. 如果没有"
      :S "-机器可用, 往往更可取的是一个从" :S "到" :L "的编译器, 因为编译为" :L
      " (或者某个更低级的语言) 的程序的运行时间要快于以解释方式执行的" :S "-程序的运行时间.")
   (P "在实践中, 一个典型的解释器" :int "在输入" :p "和" :d "上的运行时间通常满足关系"
      (MB (&<= (&cdot (_ $alpha :p) (app (Time :p :S) :d)) (app (Time :int :L) (: :p pair-dot :d))))
      "对于所有" :d ". 这里" (_ $alpha :p) "是一个独立于" :d "的" (Q "常数") ", 但它可能依赖于源程序" :p ". 往往有"
      (&= (_ $alpha :p) (&+ $c (app $f :p))) ", 其中常数" $c "代表" (Q "根据句法分派") "所花费的时间, 而" (app $f :p)
      "代表变量存取的时间. 在实验中, 对于在小型源程序上运行的简单解释器, " $c "往往在10左右, 对于更复杂的解释器则更大. "
      "巧妙地使用诸如散列表, 二叉树等数据结构, 可以使" (_ $alpha :p) "作为" :p "的大小的函数缓慢地增长.")
   (SSec "6.2.2" "编译(通常)比解释执行得更快")
   (P "如果目的是执行" :S "-程序, 那么编译几乎总是优于解释. 一个极端的情形是: 如果" (&= :S :L)
      ", 那么恒等函数就是一个正确的编译函数, 并且令" (&= :q (app (den :comp) :p) :p) ", 我们有"
      (&= (app (Time :p :S) :d) (app (Time :q :L) :d)) ": 由于没有" (_ $alpha :p)
      ", 这比上面要快得多. 不那么平凡的情形是, 即便" (&!= :S :L) ", 一个编译后的" :S
      "-程序的执行也几乎总是比以解释方式运行相同的程序要快得多.")
   (SSec "6.2.3" "多层解释")
   (P "设一个Lisp系统 (称为" :L2 ") 由一个用Sun RISC机器代码 (将其称为" :L1 ") 编写的解释器以解释方式处理. 机器代码本身由中央处理器 (将其称为"
      :L0 ") 处理, 因此涉及了两层解释, 如" (FigRef "6.1") "中的解释器图所描述的那样.")
   (P "以解释方式实现语言的主要问题在于, 被解释程序的运行时间要乘以解释器的基本周期中产生的开销. 一层解释的这种代价很可能是为了拥有一个强大的, "
      "富有表达力的语言而值得付出的 (Lisp从一开始就是如此). 另一方面, 如果使用若干层解释器, "
      "那么每个新的解释层都会将时间乘以一个显著的常数因子, 因此总的解释开销可能会过大 (在实践中也可以见到). "
      "显然, 比起使用若干个解释器, 每个解释下一个, 编译更为可取.")
   ((Fig "6.1" "解释开销.")
    (diagram 560 230
             (:dot 40 160 #:r 5) (:dot 130 92 #:r 5) (:dot 218 26 #:r 5)
             (:seg 40 160 122 98 #:arrow? #t) (:seg 130 92 210 32 #:arrow? #t)
             (:math 40 178 :L2) (:math 134 110 :L1) (:math 222 44 :L0)
             (:math 72 112 (_^ :int :L1 :L2)) (:math 160 44 (_^ :int :L0 :L1))
             (:math 110 205 #:w 160 "两个解释层")
             (:seg 300 175 300 20 #:arrow? #t #:dashed? #t)
             (:math 300 205 #:w 120 "时间消耗")
             (:progs 440 6 :L2) (:ibox 440 62 :L2 :L1) (:ibox 440 118 :L1 :L0)
             (:math 454 205 #:w 180 "嵌套的解释器应用")))
   (P "的确, 现在设我们给定了"
      (Ul (Li "一个用" :L0 "编写的实现语言" :L1 "的解释器" :int01 "; 以及")
          (Li "一个用" :L1 "编写的实现语言" :L2 "的解释器" :int12 "."))
      "其中" (&cm :L0 :L1) "和" :L2 "都具有配对和具体句法, 并且都具有相同的数据语言. 根据解释器的定义,"
      (MB (&= (app (den :p2 :L2) :d) (app (den :int12 :L1) (: :p2 pair-dot :d))
              (app (den :int01 :L0) (: :int12 pair-dot (Pair :p2 :d)))) "."))
   (P "可以预期, 对于适当的常数" (&cm $alpha_01 $alpha_12) "以及任何" :L1 "-程序" :p1 ", " :L2 "-程序" :p2 "和数据" :d ", 有"
      (MB (&<= (&cdot $alpha_01 (app (Time :p1 :L1) :d)) (app (Time :int01 :L0) (: :p1 pair-dot :d))))
      "以及"
      (MB (&<= (&cdot $alpha_12 (app (Time :p2 :L2) :d)) (app (Time :int12 :L1) (: :p2 pair-dot :d))) ",")
      "其中" (&cm $alpha_01 $alpha_12) "是代表两个解释器的开销的常数 (往往相当大, 如前一节所提到的).")
   (P "因此, 将第一个不等式中的" :p1 "替换为" :int12 ", " :d "替换为" (: :p2 pair-dot :d) ", 并将第二个不等式乘以" $alpha_01
      ", 我们得到"
      (MB (&<= (&cdot $alpha_01 (app (Time :int12 :L1) (: :p2 pair-dot :d)))
               (app (Time :int01 :L0) (: :int12 pair-dot (Pair :p2 :d)))))
      (MB (&<= (&cdot $alpha_01 $alpha_12 (app (Time :p2 :L2) :d))
               (&cdot $alpha_01 (app (Time :int12 :L1) (: :p2 pair-dot :d)))) "."))
   (P "因此"
      (MB (&<= (&cdot $alpha_01 $alpha_12 (app (Time :p2 :L2) :d))
               (app (Time :int01 :L0) (: :int12 pair-dot (Pair :p2 :d)))) ",")
      "这证实了解释开销的相乘.")
   (Sec "6.3" "编译器自举: 自应用的一个例子")
   (P "术语" (Q "自举") " (bootstrapping) 来自短语" (Q "to pull oneself up by one's bootstraps")
      " (拽着自己的靴带把自己提起来), 指的是使用编译器来编译其自身. 这种技术在实践中被广泛使用, 包括在工业应用中. "
      "例子不胜枚举. 我们选择一个常见的例子, 即扩展语言" :S "的现有编译器以接受一个更大的语言" :S^ ", 其基于以下假设:"
      (Ol (Li "新的语言" :S^ "是" :S "的一个" (Em "保守扩张") ". 根据定义, 这意味着每个" :S "-程序" :p "也是一个" :S^
              "-程序 (因此" (&sube (Progs :S) (Progs :S^)) "), 并且在两个语言中具有相同的语义 (因此"
              (&= (den :p :S) (den :p :S^)) ").")
          (Li "我们有一个从源语言" :S "到目标语言" :T "的编译器" (∈ :h (Progs :S)) ", 其以源形式给出. 根据编译器的定义, 对于任何"
              :S "-程序" :p "有" (&= (den :p :S) (den2 :h :p :S :T)) ".")
          (Li "此外, 我们假定有一个等价的程序" (∈ :t (Progs :T)) "以目标形式给出, 因此" (&= (den :h :S) (den :t :T)) "."))
      (diagram 620 70
               (:math 170 22 #:anchor "end" #:w 165 #:size 13 "高级编译器" :h $in) (:tee 174 8 :S :T :S)
               (:math 450 22 #:anchor "end" #:w 155 #:size 13 "低级编译器" :t $in) (:tee 454 8 :S :T :T)))
   (P "现在, " :h "和" :t "可以用来创建一个从" :S^ "到" :T "的编译器, 方式如下:"
      (Ol (Li "重写现有的编译器" :h ", 对其进行扩展, 以制作一个" :S^ "的编译器" (∈ :h^ (Progs :S)) ", 其" (Em "只使用已在") :S
              (Em "中可用的特性") ":"
              (diagram 400 70 (:math 170 22 #:anchor "end" #:w 165 #:size 13 "高级编译器" :h^ $in) (:tee 174 8 :S^ :T :S))
              "在旧的源语言" :S "上, 其必须等价于" :h ", 因此对于所有" :S "-程序" :p "我们有"
              (&= (den2 :h :p :S :T) (den2 :h^ :p :S :T)) ". {原注: 注意, 这并不要求" :h "和" :h^
              "产生相同的目标代码, 只要求目标代码在运行时具有完全相同的效果.}")
          (Li "现在将" :t "应用于" :h^ ", 以得到一个目标语言形式的" :S^ "编译器" :t1^ ":"
              (boot :S^ :h^ :S :t :t1^)))
      "现在我们得到了所期望的扩展了的编译器" (&= :t1^ (app (den :t :T) :h^)) ". 容易看出它是一个等价于" :h^ "的目标程序, 因为:"
      (MB (Calc (list (den :t1^ :T) (den2 :t :h^ :T :T) "(等量替换)")
                (list #f (den2 :h :h^ :S :T) (Txt "因为&nbsp;" :t "&nbsp;和&nbsp;" :h "&nbsp;等价"))
                (list #f (den :h^ :S) (Txt :h "&nbsp;将源程序&nbsp;" :h^ "&nbsp;从&nbsp;" :S "&nbsp;编译到&nbsp;" :T)))))
   (P "如果我们继续这个游戏, 会发生什么呢?"
      (Ol (Li "使用" :t1^ "来得到一个目标语言形式的" :S^ "编译器" :t2^ ":"
              (boot :S^ :h^ :S^ :t1^ :t2^))
          (Li "使用" :t2^ "来得到一个目标语言形式的" :S^ "编译器" :t3^ ":"
              (boot :S^ :h^ :S^ :t2^ :t3^))))
   (P "将这些运行组合起来, 我们得到一个复合图, 就像 " (Cites 3) " 中所见的那些:"
      (diagram 500 178
               (:tee 170 34 :S^ :T :S) (:tee 310 34 :S^ :T :T)
               (:tee 100 62 :S^ :T :S) (:tee 240 62 :S^ :T :T)
               (:tee 30 90 :S^ :T :S) (:tee 170 90 :S^ :T :T)
               (:tee 100 118 :S :T :T)
               (:math 226 20 :h^ $darr) (:math 366 20 :t3^ $darr)
               (:math 94 76 #:anchor "end" :h^ $->)
               (:math 66 132 #:anchor "end" :h^ $->)
               (:math 136 160 #:anchor "end" :t $->)
               (:math 316 104 #:anchor "start" (Mo "&larr;") :t2^)
               (:math 246 132 #:anchor "start" (Mo "&larr;") :t1^)))
   (P "这些运行可以更简洁地写成如下形式:"
      (MB (Calc (list :t1^ (app (den :t :T) :h^))
                (list :t2^ (app (den :t1^ :T) :h^))
                (list :t3^ (app (den :t2^ :T) :h^)))))
   (P "现在, " :t1^ "和" :t2^ " (以及" :t3^ ") 是" (Em "语义上等价的")
      ", 因为它们都是由正确的编译器从相同的源程序" :h^ "得到的:"
      (MB (Calc (list (den :t1^ :T) (den2 :t :h^ :T :T) (Txt "根据&nbsp;" :t1^ "&nbsp;的定义"))
                (list #f (den2 :h :h^ :S :T) (Txt "因为&nbsp;" :t "&nbsp;和&nbsp;" :h "&nbsp;等价"))
                (list #f (den2 :h^ :h^ :S :T) (Txt "因为&nbsp;" :h^ "&nbsp;是&nbsp;" :h "&nbsp;的保守扩张"))
                (list #f (den (app (den2 :t :h^ :T :T) :h^) :T) (Txt "因为&nbsp;" :t "&nbsp;是从&nbsp;" :S "&nbsp;到&nbsp;" :T "&nbsp;的编译器"))
                (list #f (den2 :t1^ :h^ :T :T) (Txt "根据&nbsp;" :t1^ "&nbsp;的定义"))
                (list #f (den :t2^ :T) (Txt "根据&nbsp;" :t2^ "&nbsp;的定义")))))
   (P "注意, " :t1^ "和" :t2^ "可能不是" (Em "文本上") "相同的, 因为它们是由两个不同的编译器" :t "和" :t1^
      "产生的, 而扩展的语言" :S^ "很可能需要与" :S "不同的目标代码.")
   (P "然而, 容易看出" :t2^ "和" :t3^ (Em "是") "文本上相同的, 因为用来编译它们的编译器是语义上等价的:"
      (MB (Calc (list :t2^ (app (den :t1^ :T) :h^) (Txt "根据&nbsp;" :t2^ "&nbsp;的定义"))
                (list #f (app (den :t2^ :T) :h^) (Txt "因为&nbsp;" :t1^ "&nbsp;和&nbsp;" :t2^ "&nbsp;等价:&nbsp;" (&= (den :t1^ :T) (den :t2^ :T))))
                (list #f :t3^ (Txt "根据&nbsp;" :t3^ "&nbsp;的定义")))))
   (P "所产生的编译器的语义上相同和句法上相同之间的差别源于我们起初所用的编译器之间的关系: " :t "和" :h
      "是在以下意义上等价的, 即给定相同的输入程序, 它们产生句法上相同的输出程序. 然而, " :h "和" :h^ "在" :S
      "程序上只是在以下意义上等价的, 即给定相同的程序, 它们产生的两个输出程序是" (Em "语义上")
      "等价的 (这很自然: 当修订一个编译器时, 旧的目标代码可能需要修改).")
   (P "注意, 自举涉及自应用, 这是在 (编译后的版本的) " :h^ "被用来编译" :h^
      "自身的意义上说的. 也请注意, 自应用是有用的, 因为它使得以下任务变得更加容易: 将一个编译器从一个语言转移到另一个语言, "
      "扩展一个编译器, 或者产生以其他方式修改的版本.")
   (Sec "6.4" "部分求值: 高效的程序特化")
   (P "部分求值的目标是用完全自动的方法特化一般的程序, 以便从中生成" (Em "高效") "的程序. 总的来说, "
      "比起部分求值器所产生的特化版本, 一般的程序会更加通用, 或许也更加简单, 但效率更低. 一个生动的口号是"
      (Em "绑定时间工程") -- "通过改变子计算进行的时机来使计算更快 (见" (FigRef "3.4") ").")
   (P (SecRef "5.2") "的程序特化器非常简单, 它输出的程序比派生出这些程序的程序稍慢. 另一方面, "
      "程序特化可以用远非如此平凡的方式来做, 以便产生" (Em "高效") "的特化程序. 这被称为" (Em "部分求值")
      ", 是一个处于编程语言理论与实践的交界处的领域.")
   (P "例如, 考虑以下程序, 其读入一对数字并返回乘积. 数据被假定为" (Q "一进制")
      "记号, 加法是通过反复加1 (下面的" (Code "succ") ") 完成的, 而乘法是通过反复的加法完成的."
      (CodeB "read XY;                (* Input is a pair  XY = (x.y)      *)
  X := hd XY;           (* Unary notation:  X  = nil" (Sup "x") "       *)
  Y := tl XY;
  P := 0;               (* P will be the product            *)
  while Y do            (* Add X to P for Y times           *)
    Y := pred Y;
    T := X;
    while T do          (* Add 1 to P for X times           *)
       T := pred T;
       P := succ P;
write P;"))
   (P "设我们想要将这个程序特化, 使得" :X "为" (&= $3 (^ :nil $3)) ". 那么我们可以得到以下程序:"
      (CodeB "read Y;
  P := 0;
  while Y do
    Y := pred Y;
    P := succ P;
    P := succ P;
    P := succ P;
write P;"))
   (P "与其以形式为" (Pair $3 :d) "的参数来调用第一个程序, 使用第二个更高效的程序显然更好. 一个典型的部分求值器, "
      "即特化器, 将能够把前者变换为后者.")
   (SSec "6.4.1" "一个稍微复杂一些的例子: Ackermann函数")
   (P "考虑Ackermann函数, 其程序为:"
      (CodeB "a(m,n) = if m =? 0 then n+1 else
         if n =? 0 then a(m-1,1)
         else a(m-1,a(m,n-1))"))
   (P "计算" (Code "a(2,n)") "涉及对于" (&= :m (&cm $0 $1)) "和" $2 "以及" :n "的各种值递归地求值" (Code "a(m,n)")
      ". 部分求值器可以对表达式" (Code "m=?0") "和" (Code "m-1") "求值, 并且形式为" (Code "a(m-1,...)")
      "的函数调用可以被展开. 现在我们可以将函数" :a "特化到" :m "的值, 产生一个不那么一般的程序, 其速度大约是原来的两倍:"
      (CodeB "a2(n) = if n =? 0 then 3 else a1(a2(n-1))
a1(n) = if n =? 0 then 2 else a1(n-1)+1"))))
(define part-6b
  (list
   (Sec "6.5" "通过特化来编译和生成编译器")
   (P "本节展示部分求值在生成程序生成器方面有时令人惊讶的能力. 我们将会看到, 如果给定一个解释器和一个用被解释语言编写的源程序, "
      "就可以使用程序特化来编译; 可以通过特化特化器自身来将一个解释器转换为一个编译器:"
      (diagram 260 66 (:ibox 20 4 :S :L) (:math 84 32 $rArr) (:tee 128 4 :S :T :T))
      "甚至可以生成一个编译器生成器. 出于若干实际原因, 这是有趣的:"
      (Ul (Li "比起编译器, 解释器通常更小, 更容易理解, 也更容易调试.")
          (Li "一个解释器是一个操作语义 (的低级形式), 因此可以充当一个编程语言的定义, 前提是" :L "的语义已被牢固地理解.")
          (Li "编译器正确性的问题被完全避免了, 因为编译器总是会忠实于生成它的解释器.")))
   (P "这些结果被称为" (Em "Futamura投影") ", 因为它们是由Yoshihiko Futamura于1971年发现的 " (Cites 48)
      ". 简单起见, 我们只考虑不改变数据表示的特化. 也就是说, 我们假定以下所有语言都具有具体句法和配对, 并且所有的数据语言都是相同的. "
      "设我们给定了"
      (Ul (Li "一个用实现语言" :Imp "编写的从" :L "到" :T "的特化器" :spec ".")
          (Li "一个用语言" :L "编写的" :S "-程序的解释器" :int "; 以及")
          (Li "一个任意的" :S "-程序" :source ".")))
   (SSec "6.5.1" "第一Futamura投影")
   (P "以下说明, 给定一个从" :L "到" :T "的特化器, 一个用" :L "编写的" :S "解释器, 以及一个" :S "-程序" :source
      ", 我们可以得到一个等价于" :source "的" :T "程序" :target ". 具体来说, "
      (MB (&= :target (app (den :spec :Imp) (: :int pair-dot :source))))
      "是一个等价于" :S "-程序" :source "的" :T "-程序, 即我们可以通过部分求值来编译. (这是" (ExRef "3.1") "的一个解答.)")
   (P "这个等式常被称为" (Em "第一Futamura投影") " " (Cites 48) ", 可以如下验证, 其中" :in "和" :out "是" :source
      "的输入和输出数据."
      (CTable
       (Row :out $= (app (den :source :S) :in) "假设")
       (Row "" $= (app (den :int :L) (: :source pair-dot :in)) (Span "解释器的" (ERef "定义" "3.4.1")))
       (Row "" $= (app (den2 :spec (: :int pair-dot :source) :Imp :T) :in) (Span "特化器的" (ERef "定义" "3.6.1")))
       (Row "" $= (app (den :target :T) :in) (Span :target "的定义"))))
   (P "换言之, 我们可以将一个新的语言" :S (Em "编译") "到特化器的输出语言, 前提是" :S
      "的一个解释器是用特化器的输入语言给出的. 假定部分求值器是正确的, 那么这总是会产生相对于解释器而言正确的目标程序. "
      "这种方法已在实践中证明了其价值. 关于一些具体的加速因子 (往往要快3到10倍), 见 " (Cites 11 90 89) ".")
   (P "Lisp和Prolog社区所使用的一个常见特殊情形是" (&= :Imp :T :L) ", 因此可以通过用" :L "编写一个" :S
      "-解释器来将一个新的语言" :S "编译到" :L ".")
   (P (B "特化带来的加速. ") "如前所述, 编译后的程序几乎总是比被解释的程序运行得更快, 对于第一Futamura投影输出的程序也是如此. "
      "不过, 为了给出更完整的图景, 我们需要讨论两组运行时间:"
      (Ol (Li "解释与执行的对比:"
              (MB (split8 (app (Time :int) (: :p pair-dot :d)) (Mtext "对比") (app (Time :int_p) :d))))
          (Li "解释与特化加执行的对比:"
              (MB (split8 (app (Time :int) (: :p pair-dot :d)) (Mtext "对比")
                          (&+ (app (Time :spec) (: :int pair-dot :p)) (app (Time :int_p) :d)))))))
   (P "如果程序" :p "只运行一次, 那么比较2是最公平的, 因为它计入了相当于某种形式的" (Q "编译时间")
      "的部分. 然而, 如果特化的程序" :int_p "要经常运行 (例如在典型的编译场合), 那么比较1更公平, 因为从长远来看, 即便" :int_p "只比" :int
      "快一点点, 运行" :int_p "而不是" :int "所节省的时间也会超过特化时间.")
   (SSec "6.5.2" "由第二Futamura投影生成编译器")
   (P "第二个等式表明, 我们可以" (Em "生成") "一个用" :T "编写的" (Em "从") :S (Em "到") :T (Em "的编译器")
      ", 前提是给定了一个用" :L "编写的" :S "-解释器, 并且" (&= :Imp :L) ": 特化器是用其自身的输入语言编写的. 具体来说, 我们看到"
      (MB (&= :compiler (app (den :spec :L) (: :spec pair-dot :int))))
      "是一个独立的编译器: 一个" :L "-程序, 其应用于单个输入" :source "时产生" :target ". 因此, 它是一个用" :L "编写的从" :S "到" :L
      "的编译器. 验证是直接的, 如下:"
      (CTable
       (Row :target $= (app (den :spec :L) (: :int pair-dot :source)) "第一Futamura投影")
       (Row "" $= (app (den2 :spec (: :spec pair-dot :int) :L :T) :source) (Span "特化器的" (ERef "定义" "3.6.1")))
       (Row "" $= (app (den :compiler :T) :source) (Span :compiler "的定义")))
      "{译注: 最后一行的" :compiler "原文写作" :comp ", 应为笔误.}")
   (P "等式" (&= :compiler (app (den :spec :L) (: :spec pair-dot :int))) "被称为第二Futamura投影. 该编译器生成解释器" :int
      "的特化版本. 从操作上看, 以这种方式构造编译器是难以理解的, 因为它涉及自应用" -- "使用" :spec
      "来特化其自身. 但是它在实践中给出了良好的结果, 并且比起第一Futamura投影, 编译得更快.")
   (SSec "6.5.3" "由第三Futamura投影生成编译器生成器")
   (P "最后, 我们说明 (仍然假定" (&= :Imp :L) ")"
      (MB (&= :cogen (app (den :spec :L) (: :spec pair-dot :spec))))
      "是一个" (Em "编译器生成器") ": 一个将解释器变换为编译器的程序. 验证再次是直接的:"
      (CTable
       (Row :compiler $= (app (den :spec :L) (: :spec pair-dot :int)) "第二Futamura投影")
       (Row "" $= (app (den2 :spec (: :spec pair-dot :spec) :L :T) :int) (Span "特化器的" (ERef "定义" "3.6.1")))
       (Row "" $= (app (den :cogen :T) :int) (Span :cogen "的定义")))
      "{译注: 最后一行的" :cogen "原文写作" :compiler ", 应为笔误.}")
   (P "如此产生的编译器是" :spec "自身的版本, 特化到各种解释器. 直觉上, 这个投影比第二投影更难理解, 但是在实践中也给出了良好的结果.")
   (P "以下更一般的等式也很容易从" (ERef "定义" "3.6.1") "得到验证, 其概括了" :cogen "的本质性质 (简单起见, 我们省略了语言" :L "):"
      (MB (: (app (den :p) (: :s pair-dot :d)) $=
             (app (den (app (den :spec) (: :p pair-dot :s))) :d)
             $= $..h $=
             (app (den (app (den (app (den :cogen) :p)) :s)) :d))))
   (P "此外, " :cogen "可以产生其自身作为输出 (" (ExRef "6.9") ").")
   (P "尽管以上通过等式推理进行的验证是直接的, 但其实际后果却远不清楚. 对于这些问题的回答构成了书 " (Cites 89) " 的主体.")
   (SSec "6.5.4" "自应用带来的加速")
   (P "人们已经构造了各种各样的生成高效特化程序的部分求值器. 从特化器, 解释器和编译器的定义出发进行简单的等式推理, "
      "就可以揭示程序执行, 编译, 编译器生成, 以及编译器生成器的生成每个都可以用两种不同的方式完成:"
      (MB (Tab #:attr* '((columnspacing "0.5em")) "left center left center left"
               (list :out $= (app (den :int) (: :source pair-dot :input)) $= (app (den :target) :input))
               (list :target $= (app (den :spec) (: :int pair-dot :source)) $= (app (den :compiler) :source))
               (list :compiler $= (app (den :spec) (: :spec pair-dot :int)) $= (app (den :cogen) :int))
               (list :cogen $= (app (den :spec) (: :spec pair-dot :spec)) $= (app (den :cogen) :spec)))))
   (P "精确的时间随" :spec "和" :int "的设计以及实现语言" :L "而变化. 我们在实际的计算机实验 " (Cites 90 89) " 中经常观察到, 每个等式的"
      (Em "最右边的运行大约比最左边的快10倍") ". 寓意: 自应用可以生成运行得更快的程序!")
   (SSec "6.5.5" "不损失数量级效率的元编程")
   (P (FigRef "6.2") "的右侧以图形方式说明, 部分求值可以显著地降低" (SecRef "6.2.3") "中提到的多层解释的代价.")
   (P "对于" (FigRef "6.2") "按字面的解读会涉及编写两个部分求值器, 一个针对" :L1 ", 一个针对" :L0
      ". 幸运的是, 还有另一种方法, 其只使用" (Em "一个") "部分求值器, 针对" :L0 ". 具体起见, 令" :p2 "是一个" :L2 "-程序, 并令"
      (&cm :in :out) "是代表性的输入和输出数据. 那么"
      (MB (&= :out (app (den :int01 :L0) (: :int12 pair-dot (Pair :p2 :in)))) "."))
   ((Fig "6.2" "开销的引入和消除.")
    (diagram 600 220
             (:dot 40 150 #:r 5) (:dot 130 82 #:r 5) (:dot 218 18 #:r 5)
             (:seg 40 150 122 88 #:arrow? #t) (:seg 130 82 210 24 #:arrow? #t)
             (:math 40 168 :L2) (:math 134 100 :L1) (:math 222 36 :L0)
             (:math 74 104 :int12) (:math 164 36 :int01)
             (:math 80 200 #:w 160 "两层解释")
             (:dot 280 150 #:r 5) (:dot 370 82 #:r 5) (:dot 370 150 #:r 5) (:dot 460 82 #:r 5) (:dot 460 150 #:r 5)
             (:seg 280 150 362 88 #:arrow? #t) (:seg 370 150 452 88 #:arrow? #t)
             (:seg 370 82 370 141 #:arrow? #t) (:seg 460 82 460 141 #:arrow? #t)
             (:math 312 104 :int12) (:math 398 104 :int01)
             (:math 350 122 #:w 40 :spec) (:math 440 134 #:w 40 :spec)
             (:math 280 175 #:w 80 "语言" :L2) (:math 370 175 #:w 80 "语言" :L1) (:math 460 175 #:w 80 "语言" :L0)
             (:seg 545 160 545 12 #:arrow? #t #:dashed? #t)
             (:math 545 180 #:w 90 (Em "时间消耗"))))
   (P "我们可以如下构造一个用" :L0 "编写的" :L2 "的解释器:"
      (MB (&:= :int02 (app (den :spec :L0) (: :int01 pair-dot :int12))))
      "其满足"
      (MB (&= :out (app (den :int02 :L0) (: :p2 pair-dot :in))) "."))
   (P "通过对" :int02 "的部分求值, 任何" :L2 "-程序都可以被编译为一个等价的" :L0 "-程序. 更好的是, 我们可以通过"
      (MB (&:= :comp02 (app (^ :cogen :L0) :int02)))
      "构造一个从" :L2 "到" :L0 "的编译器.")
   (P "最终的效果是, 可以使用元编程而不损失数量级的效率. 上面的开发虽然在概念上是复杂的, 但实际上已经由部分求值在实践中实现, "
      "并且产生了可观的效率收益.")
   (Sec "6.6" "特化器的合意性质")
   (P (B "全性"))
   (P "显然, 我们希望特化函数" (den :spec) "是全函数, 这样" (Em "每个") "程序" :p "和部分输入" :s "都会导致一个有定义的输出"
      (&= :p_s (app (den :spec) (: :p pair-dot :s))) ".")
   (P (B "计算完全性"))
   (P "上面例子中看到的显著加速自然地引出了另一个要求: 给定程序" :p "和部分数据" :s ", " :p "的" (Em "所有") "只依赖于其部分输入" :s
      "的计算都将被执行.")
   (P "不幸的是, 这与希望" (den :spec) "是全函数的愿望相冲突. 例如, 设程序" :p "的计算独立于其第二个输入" :d ", 并且" (den :p)
      "是一个部分函数. 那么计算完全性会要求" (app (den :spec) (: :p pair-dot :s)) "进行" :p "在" :s "上的" (Em "所有")
      "计算, 因此每当" (&= (app (den :p) (: :s pair-dot :d)) $bottom)
      "时, 它也会无法终止. 这是一个问题, 因为没有人喜欢有时会无限循环的编译器或者其他程序变换器!")
   (P "以下程序片段展示了一个典型的例子, 很难对其进行非平凡的特化而不使特化器无法终止:"
      (CodeB "if     complex-but-always-true-condition-with-unavailable-input-d
then   X := nil
else   while true do S := cons S S;"))
   (P "我们不能合理地期望特化器确定该条件是否总是为真. 一个以计算完全性为目标, 从而不像" (SecRef "5.2")
      "的特化器那样平凡的特化器, 很可能会试图特化" :if "语句的两个分支, 从而导致在特化时不终止.")
   (P "一个诱人的出路是, 在" (&= (app (den :p) (: :s pair-dot :d)) $bottom) "的情况下, 允许" :p_s "特化得不那么彻底, 例如产生如"
      (SecRef "5.2") "那样的平凡特化. 然而, 这在完全一般的情形下是不可能的, 因为它需要解决停机问题.")
   (P "一些实际的特化器使用运行时的不终止检查, 其监视正在执行的静态计算, 每当似乎有不终止的风险时, 就强制进行不那么彻底的特化. "
      "这样的策略, 如果能够检测出所有的不终止, 那么在某些情形下必然是过度保守的; 因为如果是完美的, 它们就已经解决了停机问题.")
   (P (B "最优性"))
   (P "当特化器用于编译时, 我们希望它是" (Q "最优的") ", 意思是" :spec "去除了" (Em "所有的解释开销")
      ". 给定一个自解释器" :sint ", 这可以在某种程度上变得更加精确:"
      (diagram 140 62 (:math 94 31 #:anchor "end" #:w 90 :sint $in) (:ibox 98 3 :L :L)))
   (P "根据解释器和特化的定义 (或者根据第一Futamura投影), 对于每个" (∈ :d $DD) "有"
      (MB (&= (app (den :p) :d) (app (den :sint_p) :d)) ",")
      "其中" (&= :sint_p (app (den :spec) (: :sint pair-dot :p))) ". 因此, 程序" :sint_p "语义上等价于" :p ".")
   (P "可以合理地说, 特化器去除了" (Em "所有的解释开销") ", 如果" :sint_p "至少与" :p "一样高效. 我们将此提升为一个定义:")
   ((Definition "6.6.1")
    "程序特化器" :spec "对于一个自解释器" :sint "是" (Em "最优的") ", 如果对于每个程序" :p "和数据" :d ", 若"
    (&= :sint_p (app (den :spec) (: :sint pair-dot :p))) ", 则"
    (MB (&<= (app (Time :sint_p) :d) (app (Time :p) :d)) "."))
   (P "这个" (Q "最优性") "的定义已被证明在构造实际的求值器时非常有用 " (Cites 89) ". 对于其中的若干求值器, 特化的程序" :sint_p
      "与源程序" :p (Em "相同") ", " (Em "至多相差变量的重命名") ". 此外, 达到这个意义上的最优性已经表明, "
      "它是通向由自应用来成功且令人满意地生成编译器的一块极好的垫脚石.")
   (P (B "一个开放问题. ") "不幸的是, 这里有一处美中不足. 刚刚提出的条件是一个" (Em "相对于某个特定的自解释器") :sint
      "的定义. 因此, 通过让" :spec "具有以下结构, 就可以对其" (Q "作弊") ":"
      (CodeB "read   Program, S;
if     Program = sint
then   Result := S
else   Result := the trivial specialization of Program to S;
write  Result"))
   (P "另一方面, 要求" :spec "对" (Em "所有可能的") "自解释器都产生最优的特化就过分了. 结论: " (Q "最优性")
      "的概念在实用上是一个好的概念, 但从数学上讲是不令人满意的. 这个问题在写作本书时尚未解决, 因此可以成为本书读者的一个研究课题.")
   (Sec "6.7" "特化可以如何进行")
   ((Fig "6.3" "Ackermann函数的程序的特化.")
    (P "具有两个输入的程序" :p ":")
    (Boxed (CodeB "a(m," (Und "n") ") = if m = 0 then " (Und "n+1") " else
         " (Und "if n = 0 then a(") "m-1," (Und "1)") " " (Und "else") "
         " (Und "a(") "m-1," (Und "a(") "m," (Und "n-1))")))
    (P "程序" :p "特化到静态输入" (&= :m $2) ", 得到" (_ :p $2) ":")
    (Boxed (CodeB "a2(n) = if n=0 then a1(1) else a1(a2(n-1))
a1(n) = if n=0 then a0(1) else a0(a1(n-1))
a0(n) = n+1")))
   (P "设程序" :p "期望输入" (Pair :s :d) ", 并且我们知道" :s "将是什么, 但不知道" :d "将是什么. 直觉上, 特化是通过执行" :p "的那些只依赖于"
      :s "的计算, 并为那些依赖于尚不可用的输入" :d "的计算生成代码来完成的. 因此, 部分求值器将执行和代码生成这两种动作混合在一起"
      -- "这就是Ershov将该过程称为" (Q "混合计算") " " (Cites 45) " 的原因, 也因此, 部分求值器的通用名称是" (Code "mix")
      " (在" (SecRef "3") "中称为" :spec "). 其输出常被称为" (Em "残余程序")
      ", 这个术语表明它是由那些无法在特化期间执行的操作构成的.")
   (P "作为一个简单但富有启发性的例子, 我们将说明Ackermann函数 (之前见于" (SecRef "6.4.1")
      ") 可以如何自动地特化到其第一个参数的各种值. Ackermann函数对于实际计算而言是没有用的, "
      "但却是一个极好的工具, 可以相当简单地阐明主要的部分求值技术. 一个例子见" (FigRef "6.3")
      ". (现在应当忽略下划线.) 注意, 特化的程序使用的算术运算的数目" (Em "不到原来的一半") ".")
   (P "计算" (Code "a(2,n)") "涉及对于" (&= :m (&cm $0 $1)) "和" $2 "以及" :n "的各种值递归地求值" (Code "a(m,n)")
      ". 部分求值器可以对于所需的" :m "的值求值表达式" (Code "m=0") "和" (Code "m-1") ", 并且形式为" (Code "a(m-1,...)")
      "的函数调用可以被展开 (即在适当的替换之后, 由上面的递归定义的右侧替换).")
   (P "更一般地说, 有三种主要的部分求值技术在程序变换领域广为人知: " (Em "符号计算") ", " (Em "展开函数调用") ", 以及"
      (Em "程序点特化") ". 在Ackermann的例子里, 程序点特化被用来创建函数" :a "的特化版本" (&cm (Tt "a0") (Tt "a1") (Tt "a2")) ".")
   (P (B "在线特化和离线特化. ") (FigRef "6.3") "阐明了" (Em "离线") "特化, 这种方法利用了程序" (Em "注解")
      ", 其在那里由下划线表示. 另一种选择被称为" (Em "在线") "特化: 尽可能早地计算程序的各个部分, 只使用 (并使用所有) 可用的信息来"
      (Q "即时") "作出决定.")
   (P "这些方法有时比离线方法效果更好. " (FigRef "6.3") "中的程序" (_ :p $2)
      "相较于未特化的程序是一个明显的改进, 但显然还可以改进得更多; 少许在线归约会给出:"
      (CodeB "a2(n) = if n=0 then 3 else a1(a2(n-1))
a1(n) = if n=0 then 2 else a1(n-1)+1"))
   (P "特别地, 在线方法往往在部分静态而部分动态的结构化数据上效果良好. 另一方面, "
      "它们引入了新的问题, 以及对于关乎特化器终止性的新技术的需要. 关于每种方法的优点的更深入讨论, 见 " (Cites 89) ".")
   (SSec "6.7.1" "带注解的程序和一个离线部分求值器的草图")
   (P (FigRef "6.3") "中下划线的解释极其简单:"
      (Ol (Li "对所有未带下划线的表达式" (Em "求值") ";")
          (Li "为所有带下划线的表达式" (Em "生成残余代码") ";")
          (Li (Em "在特化时展开") "所有未带下划线的函数调用; 以及")
          (Li "为所有带下划线的函数调用" (Em "生成残余函数调用") ".")))
   (P (B "离线部分求值器的草图. ") "我们假定给定了:"
      (Ol (Li "一个具有以下形式的一阶函数式程序" :p ":"
              (CodeB "f1(s,d)    =  expression1  (* resp. static &amp; dynamic inputs *)
g(u,v,...) =  expression2
...
h(r,s,...) =  expressionm"))
          (Li (B "注解") ", 其将每个函数参数, 操作, 测试, 和函数调用标记为" (Em "可消除的")
              ": 在特化期间执行/计算/展开, 或者" (Em "残余的") ": 生成要出现在特化的程序中的程序文本.")))
   (P "特别地, 函数" :f "的任何定义的参数都可以划分为" (Em "静态") "的参数和其余的" (Em "动态") "的参数. 例如, 在Ackermann的例子里, "
      :m "是静态的, 而" :n "是动态的.")
   (P "特化的程序将具有与原程序相同的形式, 但它将由" (Em "特化的函数") :g_sv
      " (程序点) 的定义构成, 每个对应于一个序对" (Code "(g, statvalues)") ", 其中" :g "在原程序中定义, 而" :statvalues
      "是由" :g "的所有静态参数的一些值构成的元组. 特化的程序中函数" :g_sv "的参数将是" :g "的剩余的, 动态的参数.")
   (P (B "一个特化算法"))
   (P "假设:"
      (Ol (Li "输入程序" :p "如上, 其定义性的函数由" (Code "f1(s,d) = expression1") "给出, 具有静态的" :s "和动态的" :d ".")
          (Li :p "的每个部分都被注解为可消除的 (无下划线) 或残余的 (带下划线).")
          (Li "给定了" :s "的值.")))
   (P "在以下内容中, 变量" (Code "Seenbefore") "和" (Code "Pending") "都取值于特化的函数" :g_sv "的集合. 变量" (Code "Target")
      "总会是一个 (残余) 函数定义的列表."
      (Ol (Li "读入" (Code "Program") "和" :S ". (程序" :p "和静态输入值" :s ".)")
          (Li (&:= (Tt "Pending") (setE (_ (Tt "f1") :S))) "; " (&:= (Tt "Seenbefore") (cur0 $)) ";")
          (Li "当" (Code "Pending") "非空时, 执行以下步骤:")
          (Li "从" (Code "Pending") "中选择并移除一个序对" :g_sv ", 并将其添加到" (Code "Seenbefore") ", 如果它还不在那里.")
          (Li "找到" :g "的定义" (Code "g(x1,x2,...) = g-expression") ".")
          (Li (Ul (Li "令" (Code "D1,...,Dm") "是其参数中由动态参数构成的子集.")
                  (Li "令" (&= (&cm (_ :s $1) $..h (_ :s $n)) :statvalues) "是其当前静态参数值的列表.")))
          (Li "生成定义并将其附加到" (Code "Target") ":"
              (MB (&= (app :g_sv (Tt "D1,...,Dm")) (Reduce :E)) ";")
              "其中" :E "是将" (_ :s $i) "替换" (Code "g-expression") "中出现的每个静态" :g "-参数" :xi "的结果, 而"
              $Reduce "化简结果" :E ".")))
   (P "给定" :g "的所有静态参数的值的列表" :statvalues ", 一个表达式" :E "到其残余等价物" (&= :RE (Reduce :E)) "的归约定义如下:"
      (Ol (Li "如果" :E "是常量或者" :g "的一个动态参数, 那么" (&= :RE :E) ".")
          (Li "如果" :E "是" :g "的一个静态参数, 那么" :RE $= "其值, 从列表" :statvalues "中提取.")
          (Li "如果" :E "未带下划线, 并且形式为" (Code "operator(E1,..., En)") ", 那么计算"
              (&cm (Reduce :E1) $..h (Reduce :En)) "的值" (&cm (_ $v $1) $..h (_ $v $n)) ". (这些必须可以完全由" :g
              "的静态参数值计算出来, 否则注解是错误的.) 然后置"
              (MB (Txt :RE $= "&nbsp;" :operator "&nbsp;应用于&nbsp;" (&cm (_ $v $1) $..h (_ $v $n)) "&nbsp;的值.")))
          (Li "如果" :E "是" (Code (Und "operator") "(E1,...,En)") ", 那么计算"
              (&cm (&= (Pr :E1) (Reduce :E1)) $..h (&= (Pr :En) (Reduce :En))) "."
              (MB (Txt :RE $= "&nbsp;表达式&nbsp;" (: :operator (tu0 (Pr :E1) $..h (Pr :En))) ".")))
          (Li "如果" :E "未带下划线, 并且形式为" (Code "if E0 then E1 else E2") ", 那么计算" (Reduce :E0)
              ". 这必须是常量, 否则注解是错误的. 如果" (Reduce :E0) "等于" :true ", 那么" (&= :RE (Reduce :E1)) ", 否则"
              (&= :RE (Reduce :E2)) ".")
          (Li "如果" :E "是" (Code (Und "if E0 then E1 else E2")) ", 并且每个" (Pr :Ei) "等于" (Reduce :Ei) ", 那么"
              (MB (Txt :RE $= "&nbsp;表达式&nbsp;" (split4 :if (Pr :E0) :then (Pr :E1) :else (Pr :E2)) ".")))
          (Li "设" :E "是" (Code "f(E1, E2,...,En)") ", 并且" (Code "Program") "包含定义"
              (CodeB "f(x1 ... xn) = f-expression")
              "既然" :E "未带下划线, 该调用要被展开. 那么" (&= :RE (Reduce (Pr :E))) ", 其中" (Pr :E) "是将" (Reduce :Ei)
              "替换" (Code "f-expression") "中出现的每个静态" :f "-参数" :xi "的结果.")
          (Li "如果" :E "是" (Code (Und "f(E1,E2,...,En)")) ", 那么"
              (Ol #:attr* '((type "a"))
                  (Li "通过在每个静态参数上调用" $Reduce ", 计算" :f "的静态参数的元组" (Pr :statvalues)
                      ". 这将是一个常量值的元组 (如果不是, 那么注解是不正确的).")
                  (Li "通过调用" $Reduce ", 计算" :f "的动态参数的元组" (Code "Dynvalues") "; 这将是一个表达式的列表.")
                  (Li "那么" :RE $= "调用" (Q (app (_ :f (Pr :statvalues)) (Tt "Dynvalues"))) ".")
                  (Li "一个副作用: 如果" (_ :f (Pr :statvalues)) "既不在" (Code "Seenbefore") "中, 也不在" (Code "Pending")
                      "中, 那么将其添加到" (Code "Pending") ".")))))
   (SSec "6.7.2" "同余, 绑定时间分析, 和有限性")
   (P "上面的算法所使用的注解来自何处? 其首要来源是关于在程序被特化时哪些输入将是已知的知识, 例如在Ackermann的例子里, 已知" :m
      "而非" :n ". 要使上面的算法成功, 还有两个进一步的要求.")
   (P "首先, 程序的内部各部分必须被恰当地注解 (见诸如" (Q "如果...那么注解是不正确的")
      "这样的评论). 要点在于, 如果任何参数或操作被标记为可消除的, 那么就需要保证在进行特化时, 对于"
      (Em "任何可能的静态程序输入") ", 它都确实如此. 例如, 一个被标记为可消除的" :if
      "必须具有一个总是求值为常量的测试部分. 这个要求 (恰当地形式化之后) 在 " (Cites 89) " 中被称为" (Em "同余") "条件.")
   (P "第二个条件是" (Em "终止性")
      ": 无论静态输入的值是什么, 特化器都既不应试图产生无限多个残余函数, 也不应试图产生一个无限大的残余表达式.")
   (P "确保这些条件得到满足是" (Em "绑定时间分析")
      "的任务. 给定一个未标记的程序以及将其输入划分为静态 (在特化开始时将是已知的) 和动态的划分, 绑定时间分析器着手注解整个程序. "
      "若干这样的技术在 " (Cites 89) " 中有所描述. 这个问题是复杂的, 原因如下:"
      (Ol (Li "特化器必须考虑所有可能的运行时动作, 但只知道静态数据的值. 因此, 它考虑的是未来一步的后果.")
          (Li "绑定时间分析器必须考虑所有可能的运行时动作, 但只知道" (Em "哪些输入值将是静态的")
              ", 而不知道它们的值是什么. 因此, 它考虑的是未来两步的计算后果.")))
   (P "目前的技术水平是, 同余性肯定已经达到, 而能够保证终止性的绑定时间分析才刚刚开始被构造.")
   (H3 "练习")
   ((Ex "6.1")
    (SecRef "6.3") "假定人们已经有了语言" :S "的编译器, 既有源形式" :h ", 也有目标形式" :t
    ". 然而在实践中, 编写目标代码既复杂又容易出错, 因此只编写" :h ", 然后通过某种形式的自举得到满足"
    (&= (den :h :S) (den :t :T)) "的" :t ", 会远为可取."
    (P "解释这可以如何完成, 假定只有一个以源形式" :h "给出的语言" :S "的编译器. 首先, 用某个现有的方便的可执行语言" :L "编写" :S
       "的一个解释器" :int "."))
   ((Ex "6.2")
    "找到另一种方式来达到相同的目的.")
   ((Ex "6.3")
    "另一个适合用自举解决的实际问题是" (Em "交叉编译") ": 给定一个用" :S "编写的从" :S "到" :T "的编译器" :h
    ", 以及一个用可用的目标语言" :T "编写的可执行目标版本" :t ", 问题在于得到一个用新的目标语言" (Code "T1")
    "编写的可执行目标版本" (Code "t1") "."
    (P "解释这可以如何完成. 一种方式是, 作为第一步, 修改" :h "的" (Q "代码生成") "部分, 以得到从" :S "到" (Code "T1")
       "的编译器" (Code "h1") "."))
   ((Ex "6.4")
    "找到另一种方式来达到相同的目的.")
   ((Ex "6.5")
    "非形式化地解释" (SecRef "6.5.4") "中所声称的结果, 例如, 为什么由" (&= :target (app (den :compiler :T) :source))
    "进行的编译应当比由" (&= :target (app (den :spec :L) (: :int pair-dot :source))) "进行的编译更快.")
   ((Ex "6.6")
    "证明" (&= (app (den :p) (: :s pair-dot :d)) (app (den (app (den (app (den :cogen) :p)) :s)) :d)) ".")
   ((Ex "6.7")
    "* 将" (SecRef "6.7.1") "中勾勒的算法应用于" (FigRef "6.3") "的程序, 静态输入为" (&= :m $2) ".")
   ((Ex "6.8")
    "为" (SecRef "6.4") "中特化的乘法程序找到一组适当的注解 (下划线).")
   ((Ex "6.9")
    "证明" (&= :cogen (app (den :cogen) :spec)) ".")
   (H3 "参考文献")
   (P "如前所述, 部分求值在原则上的可能性包含于Kleene的20世纪30年代的" (Em "s-m-n") "定理 " (Cites 100)
      " 之中. 将部分求值用作" (Em "编程工具")
      "的想法可以追溯到始于20世纪60年代末的工作, 其由Lombardi和Raphael " (Cites 112 111) ", Dixon " (Cites 39) ", Chang和Lee "
      (Cites 20) ", 以及Sandewall的团队 " (Cites 9) " 完成.")
   (P "Futamura在1971年的一篇论文 " (Cites 48) " 中展示了如今被称为Futamura投影的令人惊讶的等式. 本质上相同的发现由A.P. Ershov "
      (Cites 43 44 45) " 和V.F. Turchin " (Cites 168 169) " 于20世纪70年代独立作出. Gl&uuml;ck和其他人描述了组合解释器, 编译器和特化器的其他方式, 例如见 "
      (Cites 53) ". 可自应用的部分求值器的第一个实现于1984年在哥本哈根完成 " (Cites 90) ". 本章中的许多材料来源于 " (Cites 89) ".")
   (P "在20世纪80年代和90年代, 部分求值成为了一个独立的研究领域, 第一次会议于1988年举行 " (Cites 12)
      ". 更多的历史信息和文献, 见 " (Cites 49 46 89 86) ".")))
(define jcc_p3
  (append part-4 part-5 part-6a part-6b))
