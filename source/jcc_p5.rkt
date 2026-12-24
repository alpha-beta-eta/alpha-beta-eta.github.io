#lang racket
(provide jcc_p5)
(require "jcc_defs.rkt")
;upright capital greek
(define $Sig Σ)
(define $Sig* (^ $Sig $*))
(define $Lam Λ)
(define $Dlt Δ)
(define $Omg Ω)
(define $eps (Mi "&epsi;"))
(define $PP^ (^ $P $prime))
(define $hash (Mi "#" #:attr* '((mathvariant "normal"))))
(define $blt (Mi "&#8226;" #:attr* '((mathvariant "normal"))))
(define $lb1 (Mi "[" #:attr* '((mathvariant "normal"))))
(define $rb1 (Mi "]" #:attr* '((mathvariant "normal"))))
(define :F+ (Tt "F+"))
(define (Z s) (^ (Tt s) $prime))
(define $EE:fun (Mi "&Escr;"))
(define $CC:fun (Mi "&Cscr;"))
(define $PP:fun (Mi "&Pscr;"))
;semantic function applied to a program phrase, then juxtaposed arguments
(define (Sem f e . x*) (apply : f (&db0 e) x*))
(define (EB s [x :v]) (Sem $EE:fun (if (string? s) (Tt s) s) :B x))
(define (GRow lhs rhs [side ""]) (list lhs $= rhs side))
(define (GTab . row*)
  (apply Tab #:attr* '((columnspacing "0.5em 0.5em 2em")) "left center left left" row*))
;grammar rows
(define (Gram . row*)
  (apply Tab #:attr* '((columnspacing "0.5em 0.5em 0.5em")) "left center left center left"
         (map (lambda (r)
                (if (= (length r) 1)
                    (list "" "" "" $lv (car r))
                    (list (car r) $ni (cadr r) $::= (caddr r))))
              row*)))
;string rewriting productions
(define (Prod l r) (: l $::= r))
(define (&lerec a b) (: a (Munder $<= (It "rec")) b))
(define $=>* (Msup $=> $*))
(define ($=>^ n) (Msup $=> n))
(define $DERIV (Rm "DERIV"))
(define $PCP (Rm "PCP"))
(define $RPCP (Rm "RPCP"))
(define $HALT2 (It "HALT-2CM"))
;index sequences
(define (Vec x) (Mover x (Mo "&rarr;" #:attr* '((stretchy "false")))))
(define $iv (Vec (Mi "&imath;")))
(define $jv (Vec (Mi "&jmath;")))
(define $kv (Vec $k))
(define $u1i (_ $u (: $1 $iv)))
(define $v1i (_ $v (: $1 $iv)))
(define $uk (_ $u $kv))
(define $vk (_ $v $kv))
;u_{i_1} u_{i_2} ... u_{i_m}
(define (Us u [i $i] [m $m]) (: (_ u (_ i $1)) (_ u (_ i $2)) $..h (_ u (_ i m))))
(define $Is (: $i_m $..h (_ $i $2) $i_1))
(define (Pr a b) (tu0 a b))
(define (PrN n) (Pr (_ $u n) (_ $v n)))
(define $U1n (&cm (PrN $1) (PrN $2) $..h (PrN $n)))
;lambda terms
(define $dot (Mo "." #:attr* '((lspace "0") (rspace "0.15em"))))
(define (Lam x . body) (: $lambda x $dot (apply split2 body)))
(define (Ap . x*) (apply split2 x*))
(define (Pa . x*) (par0 (apply split2 x*)))
(define $->b (_ $-> $beta))
(define $->b* (_^ $-> $beta $*))
(define ($Subst a x b) (: a (bra0 (: x $:= b))))
(define $xcht (: $x $c $h $t))
(define $xsw (: $x $s $w))
(define $ab (: $a $b))
(define $htab (: $h $t $a $b))
(define $htw (: $h $t $w))
(define $lceil (Mo "&lceil;" #:attr* '((stretchy "false"))))
(define $rceil (Mo "&rceil;" #:attr* '((stretchy "false"))))
(define $lflr (Mo "&lfloor;" #:attr* '((stretchy "false"))))
(define $rflr (Mo "&rfloor;" #:attr* '((stretchy "false"))))
(define (Cl x s) (^ (: $lceil x $rceil) s))
(define (Fl x) (^ (: $lflr x $rflr) $E))
(define (ClD x) (Cl x $DD))
(define (Bar s f) (^ (Oline (Tt s)) f))
(define :eval (Tt "eval"))
(define :nilD (ClD :nil))
(define $cx0 (Pa $c $x_0))
(define $cx (Pa $c $x))
(define $wx (Pa (Lam $w $x)))
(define $wx0 (Pa (Lam $w $x_0)))
(define $htwx (Pa (Lam $htw $w $w $cx)))
(define $htwx0 (Pa (Lam $htw $w $w $cx0)))
;labels
(define (Lbl i) (_ :L i))
(define $l+1 (&+ $ell $1))
(define $m+1 (&+ $m $1))
;bordered tables of figures
(define (BTable #:rules [rules "groups"] . row*)
  (apply CTable #:attr* `((border "1") (cellpadding "4") (rules ,rules)) row*))
(define (RSem e . x*) (apply : $R (&db0 e) x*))
(define part-9
  (list
   (Ch "9" "函数式语言的可计算性")
   (P (Em "(部分由T. Æ. Mogensen撰写)"))
   (Sec "9.1" "一个一阶函数式语言")
   (P "WHILE语言是" (Em "命令式") "的. 这意味着WHILE程序拥有一个全局的" (Em "存储")
      ", 并通过赋值来" (Em "更新") "它. 与此相对, " (Em "函数式") "语言没有存储. "
      "它们在" (Em "调用") "中将值传递给其他函数, 并在这些函数返回结果时接收值. "
      "这个差异反映在程序的句法中: 函数式语言通常有一个表达式的句法范畴, "
      "但是不像WHILE, 没有命令的句法范畴.")
   (SSec "9.1.1" "语言" :F)
   (P "语言" :F "是一个简单的类似于Lisp的一阶函数式语言, 其程序拥有"
      (Em "一个递归定义的函数") ", 该函数有" (Em "一个变量") ". 它与" (SecRef "4.2") "的语言" :I
      "相似的地方在于, 数据由" :cons "从单一的原子" :nil "构造而来.")
   ((Definition "9.1.1")
    "令" (&= (Data :F) $DD) ". 我们使用约定" (∈ :d :e :f $..h $DD) ". 令" :X
    "是一个变量. 程序的非形式句法由以下文法给出:"
    (MB (Gram
         (list (Tt "Program") $P (Tt "E whererec f(X) = B"))
         (list (Tt "Expression") (&cm :E :B) :X)
         (list :nil)
         (list (Tt "hd E"))
         (list (Tt "tl E"))
         (list (Tt "cons E1 E2"))
         (list (Tt "if E then E1 else E2"))
         (list (Tt "f E"))))
    (Code "E whererec f(X)=B") "的语义在" (FigRef "9.1") "中由以下函数定义:"
    (MB (Tab #:attr* '((columnspacing "0.3em")) "right center left"
             (list $PP:fun (Mo ":") (&-> (Tt "Program") (par0 (&-> $DD $DDb))))
             (list $EE:fun (Mo ":")
                   (&-> (Tt "Expression")
                        (par0 (&-> (Tt "Expression") (par0 (&-> $DD $DDb)))))))))
   ((Fig "9.1" :F "程序的意义, 其中"
         (&: $EE:fun (&-> (Tt "Expression") (Tt "Expression") $DD $DDb)))
    (let* ((d1 (_ :d $1)) (d2 (_ :d $2)) (dd (Pair d1 d2))
           (If (lambda x* (apply Txt "若&nbsp;" x*))))
      (MB (GTab
           (GRow (EB "X") :v)
           (GRow (EB "nil") :nil)
           (GRow (EB "cons E1 E2") dd (If (&cm (&= (EB "E1") d1) (&= (EB "E2") d2))))
           (GRow (EB "hd E") d1 (If (&= (EB "E") dd)))
           (GRow (EB "hd E") :nil (If (∈ (EB "E") $A)))
           (GRow (EB "tl E") d2 (If (&= (EB "E") dd)))
           (GRow (EB "tl E") :nil (If (∈ (EB "E") $A)))
           (GRow (EB "if E then E1 else E2") :d
                 (If (EB "E") "既非" $bottom "也非" :nil ", " (&= (EB "E1") :d)))
           (GRow (EB "if E then E1 else E2") :d
                 (If (&cm (&= (EB "E") :nil) (&= (EB "E2") :d))))
           (GRow (EB "f E") :w (If (&= (EB "E") :u) "且" (&= (EB "B" :u) :w)))
           (GRow (Sem $PP:fun (Tt "E0 whererec f(X) = B") :v) (EB "E0"))))))
   (P "函数" (Sem $EE:fun :E :B :v) "给出了对表达式" :E "求值的结果, 其中假定变量" :X "的值为" :v
      ", 并且" :E "出现在一个形式为" (Code "E whererec f(X) = B") "的递归程序中. 如果对于给定的值" :v
      ", 表达式永不终止 (由于无尽的递归), 那么" (EB "E") "没有定义.")
   ((Example "9.1.2")
    "表达式" (Code "append (cons (a1...am) (b1...bm))") "返回列表" (Code "(a1...am b1...bm)") "."
    (CodeB "append Z whererec append(Z) =
   if (hd Z) then cons (hd hd Z)  (append (cons (tl hd Z) (tl Z)))
             else (tl Z)"))
   ((Example "9.1.3")
    "以下是" :F "中" (Code "reverse") "程序的一个" (Q "尾递归") "版本, 本质上就是" (ERef "例子" "2.1.4")
    "的命令式程序, 只是以函数式风格写成. 表达式" (Code "rev (cons X nil)") "返回反转后的列表" :X
    ". 程序的做法是将对应的WHILE程序中的两个变量" :X "和" :Y "打包在一起, 放在单一的" :F
    "变量中, 这里称为" :Z ". WHILE中对于一个变量的更新由" :F "中的一次函数调用来模拟."
    (CodeB "rev (cons Z nil) whererec rev(Z) =
  if (hd Z)
  then rev (cons (tl (hd Z)) (cons (hd (hd Z)) (tl Z)) )
  else (tl Z)")
    "{译注: 原文的正文和程序的递归调用中写作" (Code "reverse") ", 但所定义的函数名为" (Code "rev")
    ", 应为笔误.}")
   (SSec "9.1.2" "语言" :F+)
   (P "一个" :F+ "程序拥有若干个多参数的函数, 它们由相互递归定义:"
      (CodeB "E whererec f1(X1...Xk)=E1, ..., fn(Y1,...,Ym)=En")
      (ExRef "9.1") "的任务是以类似于上面对于" :F "所用的方式定义其语义. {译注: 原文此处的练习编号缺失, "
      "显示为" (Q "??") ", 似应指" (ExRef "9.1") ".} " (ExRef "9.3") "的目的是表明, " :F
      "语言的这个更丰富的版本并不比上面所见的简单版本更加强大.")
   (Sec "9.2" "由" :F "解释" :I "以及反过来")
   (P "本节我们关心的是在WHILE或者" :I "中编写" :F "的解释器的问题, 以及反过来的问题. 其中一半留作练习:")
   ((Proposition "9.2.1")
    "存在一个由" :F "写成的" :I "的解释器" (Code "intIF") ".")
   ((proof) "见" (ExRef "9.4") ".")
   ((Proposition "9.2.2")
    "存在一个由" :I "写成的" :F "的解释器" (Code "intFI") ".")
   ((Fig "9.2" :F "程序作为数据值")
    (let ((u (lambda (s) (Uline (Tt s)))))
      (MB (GTab
           (GRow (u "E whererec f(X)=B") (Pair (u "E") (u "B")))
           (GRow (u "X") (par0 (Z "var")))
           (GRow (u "d") (Lst (Z "quote") :d))
           (GRow (u "cons E F") (Lst (Z "cons") (u "E") (u "F")))
           (GRow (u "hd E") (Lst (Z "hd") (u "E")))
           (GRow (u "tl E") (Lst (Z "tl") (u "E")))
           (GRow (u "if E F G") (Lst (Z "if") (u "E") (u "F") (u "G")))
           (GRow (u "f(E)") (Lst (Z "call") (u "E")))))))
   ((proof)
    "首先我们需要一种将" :F "程序表达为数据值的方式. 这在" (FigRef "9.2") "中完成, 其中"
    (&cm (Z "var") (Z "quote") $..h (Z "doif")) "被选为" $DD "的元素, 全都相异."
    (P "由WHILE写成的" :F "的解释器" (Code "intFWHILE") "可以通过修改" (SecRef "4.1")
       "的WHILE通用程序的表达式求值部分而得到, 其中一部分修改是添加新变量" :B
       ", 其用法与定义" :F "的语义方程中的一样. 由此得到的解释器见" (FigRef "9.3") ".")
    (P (Code "STEP") "命令类似于由WHILE写成的" (^ (Rm "WHILE") (It "1var"))
       "解释器中的那一个, 但有两点例外: 与命令有关的规则已被移除, 并添加了三个新的转移以处理函数调用.")
    (P "它们的工作方式如下: 调用将调用的参数赋给" :X ". 在参数被求值并置于计算栈上之后 (变量" :w
       "), 操作" (Z "docall") "通过将" :X "的当前值" :v "压入计算栈来保存它. {译注: 原文此处写作代码栈, 但是根据"
       (FigRef "9.3") ", " :v "被压入计算栈" (Code "St") ", 应为笔误.} 新的代码栈顶成为外围程序的主体" :B
       ", 从而启动了递归调用. 一旦其完成, 结果" :u "位于计算栈的顶部, 操作" (Z "return") "就将" :X
       "恢复为先前的值.")
    (P "尽管解释器" (Code "intFWHILE") "只使用原子" :nil ", 它却有若干个变量. 如" (SecRef "3.7.1")
       "那样, 这些变量可以压缩为一个, 从而产生所要的解释器" (Code "intFI") "."))
   ((Fig "9.3" "由WHILE解释" :F)
    (CodeB "read X;           (* X will be ((E.B).D) where D input *)
  Cd := cons (hd hd X) nil ;
                (* Cd top = Expression to be evaluated *)
  B  := tl hd X;  (* Body of function definition       *)
  Vl := tl X;     (* Initial value of simulated X      *)
  St := nil;      (* Computation stack                 *)
  while Cd do STEP;
  X := hd St;
write X")
    (P "其中" (Code "STEP") "是:")
    (CodeB "rewrite [Cd, St] by
 [((quote&prime; D).Cr),            St ]  &rArr;  [ Cr, cons D St ]
 [((var&prime;).Cr),                St ]  &rArr;  [ Cr, cons Vl St ]
 [((hd&prime; E).Cr),               St ]  &rArr;  [ cons* E dohd&prime; Cr, St ]
 [(dohd&prime;.Cr),             (T.Sr) ]  &rArr;  [ Cr, cons (hd T) Sr]
 [((tl&prime; E).Cr),               St ]  &rArr;  [ cons* E dotl&prime; Cr, St ]
 [(dotl&prime;.Cr),             (T.Sr) ]  &rArr;  [ Cr, cons (tl T) Sr ]
 [((cons&prime; E1 E2).Cr),         St ]  &rArr;  [ cons* E1 E2 docons&prime; Cr, St]
 [(docons&prime;.Cr),       (U.(T.Sr)) ]  &rArr;  [ Cr, cons (cons T U) Sr ]
 [((call&prime; E).Cr),             St ]  &rArr;  [ cons* E docall&prime; Cr, St ]
 [(docall&prime;.Cr),           (W.Sr) ]  &rArr;  { Cd := cons* B return&prime; Cr;
                                       St := cons Vl Sr; Vl := W }
 [(return&prime;.Cr),       (U.(V.Sr)) ]  &rArr;  { Cd := Cr;
                                       St :=cons U Sr; Vl:= V }
 [((if&prime; E F G).Cr),           St ]  &rArr;  [ cons* E doif&prime; F G Cr, St ]
 [(doif&prime;.(F.(G.Cr))),   (nil.Sr) ]  &rArr;  [ cons G Cr, Sr ]
 [(doif&prime;.(F.(G.Cr))),     (D.Sr) ]  &rArr;  [ cons F Cr, Sr ]"))
   (Sec "9.3" "一个高阶函数式语言LAMBDA")
   (P "一个常用的计算模型是" $lambda "演算 " (Cites 8 24)
      ". {译注: 原文此处的两个引用编号缺失, 显示为" (Q "[?], [?]") ", 这里根据本章末尾的参考文献补上.} "
      "然而, 它在复杂度的教科书中很少使用, 因为其计算代价的概念并不清楚. 这既是因为归约步数严重依赖于所用的归约策略, "
      "也是因为" $lambda "演算中的基本归约步骤" -- $beta "归约" --
      "被认为太过复杂, 不能算是一个原子计算步骤. 我们不会在这里研究这些问题, 因为我们的首要目标是表明"
      $lambda "演算具有与" :I "语言相同的计算能力, 因而也与WHILE相同.")
   (P $lambda "演算中的表达式是变量, " $lambda "抽象, 或者应用:"
      (MB (Tab #:attr* '((columnspacing "0.5em")) "right center left"
               (list $Lam $::= (: $x_1 $lv (_ $x $2) $lv $..c))
               (list "" $lv (Lam $x_i $Lam))
               (list "" $lv (Ap $Lam $Lam))))
      "为了可读性, 我们经常使用 (可能带下标的) 单字母名字来代替" $x_i ". 在表达式" (Lam $x $E) "中, 变量" $x "由"
      $lambda "绑定, 其作用域是表达式" $E ". 我们使用通常的缩写:"
      (MB (Calc
           (list (: $lambda $a $b $..h $c $dot $A)
                 (: $lambda $a $dot $lambda $b $dot $..c $lambda $c $dot $A))
           (list (: $A $B $..h $C) (par0 (: (par0 (: $A $B)) $..h $C)))))
      "其中" (&cm $a $b $c) "是任意的变量, 而" (&cm $A $B $C) "是任意的" $lambda "表达式. 如果一个"
      $lambda "表达式没有自由的 (未绑定的) 变量, 我们就称其是" (Em "封闭的") ".")
   (P "抽象" (Lam $x $E) "的直觉含义是一个函数, 它接受变量" $x "的一个值, 然后在给定该值的情况下计算表达式" $E
      " (其可能包含" $x ") 的值. 应用" (Ap $F $B) "对应于将函数" $F "应用于值" $B ". 这由" $lambda
      "演算中的基本计算步骤, 即" $beta (Em "归约") ", 来建模:")
   ((Definition "9.3.1")
    "一个" $beta "可约式 (或者就说可约式) 是一个形式为" (Ap (Pa (Lam $x $A)) $B) "的表达式. "
    $beta "归约由以下规则完成:"
    (MB (: (Ap (Pa (Lam $x $A)) $B) $->b ($Subst $A $x $B)) ".")
    "其中替换" ($Subst $A $x $B) "将" $x "的自由出现替换为" $B ", 并重命名" $A "中的绑定变量以避免与" $B
    "中的自由变量冲突:"
    (MB (GTab
         (GRow ($Subst $x $x $A) $A)
         (GRow ($Subst $y $x $A) $y (Txt "若&nbsp;" (&!= $x $y)))
         (GRow ($Subst (Pa $B $C) $x $A)
               (Ap (par0 ($Subst $B $x $A)) (par0 ($Subst $C $x $A))))
         (GRow ($Subst (Pa (Lam $y $B)) $x $A)
               (Lam $z (par0 ($Subst (par0 ($Subst $B $y $z)) $x $A)))
               (Txt "其中" $z "是一个新鲜变量")))))
   (P $beta "归约可以在" $lambda "表达式中的任何地方执行, 我们提升记号" (: $A $->b $B) ", 令其表示" $A
      "可以通过在项" $A "中任何地方的单一" $beta "归约而归约为" $B ". " $->b "的自反传递闭包记作" $->b* ".")
   (P "一个项被称为处于(完全)规范形式, 如果它不包含" $beta "可约式. 一个" $lambda "演算项" $A
      "的规范形式是一个规范形式项" $B ", 它可以由" $A "通过反复的" $beta "归约得到 (" (Em "即")
      (: $A $->b* $B) "). 并非所有项都有规范形式.")
   (P "Church-Rosser定理 " (Cites 8) " 表明归约的顺序在某种意义上无关紧要: 如果从相同的" $lambda
      "表达式开始的两个归约序列都导向规范形式 (不能执行" $beta "归约的" $lambda
      "表达式), 那么两个归约序列将到达相同的规范形式. 因此, 谈论一个项的" (Em "那个")
      "规范形式是有意义的, 如果其存在的话.")
   ((Theorem "9.3.2")
    "如果" (: $A $->b* $B) "且" (: $A $->b* $C) ", 那么存在一个项" $D "使得"
    (: $B $->b* $D) "且" (: $C $->b* $D) ".")
   (P "这个定理实际上证明的不止是规范形式的唯一性: 如果从一个" $lambda "项" $A
      "开始, 你执行两个不同的归约序列并得到项" $B "和" $C " (它们不必处于规范形式), 那么存在一个项" $D
      " (同样不必处于规范形式) 使得" $B "和" $C "都归约为" $D " (使用不同的归约序列). 图示如下:")
   (diagram 220 180
            (:math 110 16 $A) (:math 40 84 $B) (:math 180 84 $C) (:math 110 156 $D)
            (:seg 100 26 50 74 #:arrow? #t) (:seg 120 26 170 74 #:arrow? #t)
            (:seg 50 94 100 144 #:arrow? #t #:dashed? #t) (:seg 170 94 120 144 #:arrow? #t #:dashed? #t)
            (:math 88 56 $beta) (:math 132 56 $beta) (:math 60 124 $beta) (:math 160 124 $beta)
            (:math 46 64 $*) (:math 174 64 $*) (:math 101 130 $*) (:math 119 130 $*))
   ((Theorem "9.3.3")
    "如果" $lambda "表达式" $M "有规范形式, 那么它可以通过反复地寻找并归约最左最外的可约式"
    (Ap (Pa (Lam $x $A)) $B) "而得到. {译注: 原文此处写作" (Q "leftmost innermost")
    " (最左最内), 应为笔误: 最左最内策略并不总能到达规范形式.}")
   (P (B "关于效率的评注. ") "这个策略似乎不是特别高效, 因为它需要反复扫描当前的" $lambda
      "表达式以搜索可约式. 而且, 归约的顺序可能对到达规范形式所需的归约次数有显著影响, "
      "甚至影响到是否能到达任何规范形式. (归约可能无限地继续下去而不终止.)")
   (P "基于" $lambda "演算的函数式语言的实际实现采用以下两种策略之一来代替上述策略:")
   ((Definition "9.3.4")
    (Em "按值调用") "归约策略以如下方式归约一个应用" (: $M $N) ":"
    (Ol (Li "首先, 将运算符" $M "归约为规范形式. 如果它的形式不是" (Lam $x $P) ", 就停止.")
        (Li "其次, 将操作数" $N "归约为规范形式, 称为" (^ $N $prime) ".")
        (Li "然后对" (: (par0 (Lam $x $P)) (^ $N $prime)) "进行" $beta "归约.")))
   ((Definition "9.3.5")
    (Em "按名调用") "归约策略以如下方式归约一个应用" (: $M $N) ":"
    (Ol (Li "首先, 将运算符" $M "归约为规范形式. 如果它的形式不是" (Lam $x $P) ", 就停止.")
        (Li "然后对" (: (par0 (Lam $x $P)) $N) "进行" $beta "归约.")))
   (P "LISP, SCHEME和ML等语言使用按值调用. HASKELL语言使用按名调用的一个变种, 称为" (Em "按需调用")
      ", 或者" (Em "惰性求值") ".")
   (P (B "评注. ") "如果表达式归约在按值调用下终止, 那么它在按名调用归约下也终止.")
   (P "关于在" $lambda "演算中什么被视为" (Em "值") ", 人们使用过各种不同的概念. "
      "因为我们想要表示任意的树结构, 所以我们选择令值为规范形式的" $lambda
      "表达式. 关于其他选择的讨论, 包括弱头规范形式和头规范形式, 以及这些选择所蕴涵的计算的数学模型, 见 "
      (Cites 8) ". 那里也讨论了归约顺序的不同策略的性质.")
   (P "我们定义语言LAMBDA以封闭的" $lambda "演算表达式作为程序. 输入和输出中的值是规范形式的" $lambda
      "演算表达式. 以输入" (&cm (_ $X $1) $..h (_ $X $n)) "运行程序" $P "的方式是, 构造应用"
      (Ap $P (_ $X $1) $..h (_ $X $n)) "并将其归约为规范形式. 程序的输出就是这样得到的规范形式.")
   (Sec "9.4" "LAMBDA与其他模型的等价性")
   (P "我们将首先通过在LAMBDA中编写" :I "的解释器来表明LAMBDA与" :I "一样强大. "
      "然后我们将在简单的函数式语言" :F "的一个扩展版本中编写LAMBDA的解释器. 因为" :F "和" :I
      "能力相同这一点已经在" (SecRef "9.2") "确立, 这就完成了我们的论证.")
   (SSec "9.4.1" "在" $lambda "演算中实现" :I)
   (P "现在我们将在LAMBDA中编写" :I "的解释器. 为此, 我们必须首先决定如何表示" :I "程序的句法以及域"
      $DD "中的值.")
   (P "值在" $lambda "演算中可以有多种表示方式. 我们选择了 " (Cites 133) " 和 " (Cites 132) " 的表示策略. "
      $DD "中的值由一个表示函数" (&: (Cl (Mi "&nbsp;") $DD) (&-> $DD $Lam)) "来表示, 其定义如下:"
      (MB (Calc
           (list :nilD (Lam $ab $a))
           (list (ClD (Pair $v $w)) (Lam $ab $b (ClD $v) (ClD $w)))))
      "我们可以对一个" (Em "序对") "值" :v "进行情况分析, 方法是将其 (或者更确切地说, 其表示) 应用于两个LAMBDA表达式"
      :N "和" :P ". 如果" :v "是" :nil ", 那么" (Ap (ClD :v) :N :P) "归约为" :N ". 如果" :v "是一个序对"
      (Pair :a :b) ", 那么" (Ap (ClD :v) :N :P) "归约为" (Ap :P (ClD :a) (ClD :b)) ". 因此, 通过令"
      (&= :P (Lam (: $h $t) $h)) ", 我们可以取" :v "的头, 而通过令" (&= :P (Lam (: $h $t) $t))
      ", 我们可以取尾.")
   (P "我们回忆一下" :I "的句法:"
      (MB (Gram
           (list (Tt "Program") :P (Tt "read X; C; write X"))
           (list (Tt "Command") (&cm :C :D) (Tt "X := E"))
           (list (Tt "C ; D"))
           (list (Tt "while E do C"))
           (list (Tt "Expression") (&cm :E :F) :X)
           (list :nil)
           (list (Tt "cons E F"))
           (list (Tt "hd E"))
           (list (Tt "tl E"))))
      "首先我们想要表示表达式. 我们使用的表示策略与值的有所不同. 我们令表达式" :E "的表示" (Cl :E $EE:fun) "为"
      (Lam $xcht (Bar "E" $EE:fun)) ", 其中" (^ (Oline (Mi "&nbsp;")) $EE:fun) "定义为"
      (MB (Calc
           (list (Bar "X" $EE:fun) $x)
           (list (Bar "nil" $EE:fun) :nilD)
           (list (Bar "cons E F" $EE:fun) (Ap $c (Bar "E" $EE:fun) (Bar "F" $EE:fun)))
           (list (Bar "hd E" $EE:fun) (Ap $h (Bar "E" $EE:fun)))
           (list (Bar "tl E" $EE:fun) (Ap $t (Bar "E" $EE:fun)))))
      "注意" (Bar "E" $EE:fun) "使用了变量" (&cm $x $c $h) "和" $t ", 它们由"
      (Lam $xcht (Bar "E" $EE:fun)) "中的" $lambda "绑定. 这些变量以表达式的种类为表达式加上"
      (Q "标签") " (" $x "对应于" :X ", " $c "对应于" :cons ", " $h "对应于" :hd ", " $t "对应于" :tl
      "). 注意" :nil "没有标签. 我们以类似的方式表示命令: " (&= (Cl :C $CC:fun) (Lam $xsw (Bar "C" $CC:fun)))
      ", 其中" (Bar "C" $CC:fun) "定义为"
      (MB (Calc
           (list (Bar "X := E" $CC:fun) (Ap $x (Cl :E $EE:fun)))
           (list (Bar "C ; D" $CC:fun) (Ap $s (Bar "C" $CC:fun) (Bar "D" $CC:fun)))
           (list (Bar "while E do C" $CC:fun) (Ap $w (Cl :E $EE:fun) (Bar "C" $CC:fun)))))
      "{译注: 原文此处将" (Bar "C" $CC:fun) "写作" (Bar "C" $EE:fun) ", 应为笔误.} 最后, 我们将程序表示为"
      (MB (&= (Cl (Tt "read X; C; write X") $PP:fun) (Cl :C $CC:fun)) ".")
      "也就是说, 我们用程序所包含的命令来表示程序. " (FigRef "9.4") "展示了一个" :I
      "程序以及其作为LAMBDA项的编码.")
   ((Fig "9.4" "一个" :I "程序及其编码")
    (CodeB "read X;
X := cons X nil;
while hd X do
    X := cons (tl (hd X)) (cons (hd (hd X)) (tl X));
X := tl X;
write X")
    (P "上面: 一个用于反转列表的" :I "程序. 下面: 该反转程序的编码.")
    (MB (Lines
         (: $lambda $xsw $dot)
         (Ap $s (Pa $x (Pa (Lam $xcht $c $x (Pa (Lam $ab $a))))))
         (Ind 1
              (pare (Lines
                     (Ap $s
                         (pare (Lines
                                (Ap $w (Pa (Lam $xcht $h $x)))
                                (Ind 1 (Pa $x (Pa (Lam $xcht $c
                                                       (Pa $t (Pa $h $x))
                                                       (Pa $c (Pa $h (Pa $h $x)) (Pa $t $x)))))))))
                     (Ind 1 (Pa $x (Pa (Lam $xcht $t $x)))))))))
    (P "编码的布局反映了" :I "程序的布局. {译注: 原文最后一行的" (Ap $x (Pa (Lam $xcht $t $x)))
       "漏掉了外层括号, 应为笔误.}"))
   (SSec "9.4.2" "实现" :I "的语义")
   (P "我们将首先构造一个LAMBDA表达式" :eval ", 它接受一个表达式的表示和" :X "的值, 并返回该表达式的值. "
      "使用它, 我们将构造一个LAMBDA表达式" :do ", 它接受一个命令的表示和" :X "的值, 并返回命令执行之后" :X
      "的值. 这就是我们在LAMBDA中对于" :I "的解释器.")
   (P "以输入" :v "运行" :I "程序" :P "的方式是, 以输入" (Cl :P $PP:fun) "和" (ClD :v) "运行LAMBDA程序" :do
      ". 这将产生一个规范形式" (ClD :w) ", 当且仅当给定输入" :v "时" :P "产生输出" :w ".")
   (P (B "表达式的求值. ") "现在我们定义用于对表达式求值的LAMBDA表达式" :eval ":"
      (MB (&= :eval
              (: $lambda :E $x $dot
                 (Lines (Ap :E $x)
                        (Pa (Lam $htab $b $h $t))
                        (Pa (Lam $d $d $d (Pa (Lam (: $h $t) $h))))
                        (Pa (Lam $d $d $d (Pa (Lam (: $h $t) $t))))))))
      "其想法在于, 当对一个表达式求值时, 表达式的表示中" (Q "标签") " (变量) " $x "的每次出现都将被替换为"
      :X "的当前值, 每个" (Q "标签") $c "被替换为一个能够对两个参数进行" :cons "的函数"
      (Lam $htab $b $h $t) ", 每个" $h "被替换为一个取序对的头的函数 (如果以" :nil "为参数则返回" :nil
      "), 而每个" $t "被替换为一个类似的返回序对的尾的函数. 注意, 因为常量" :nil
      "在表达式的表示中没有标签, 所以它由" :eval "原样返回.")
   (P (B "命令的执行. ") "对于" :do "函数, 我们使用类似的想法. 不过, " :while
      "命令的递归本性有点复杂. 我们先呈现" :do ", 然后解释细节."
      (MB (&= :do
              (: $lambda :C $dot
                 (Lines (Ap :C :eval)
                        (Pa (Lam (: $c $d $x) $d $cx))
                        (Pa (Lam (: :E $c) :W :W))))))
      "其中"
      (MB (&= :W (Lam (: $w $x) :eval :E $x $wx $htwx $w)) ".")
      :eval "和" :W "的出现代表的是, 这些名字所表示的整个表达式应该被插入到名字的位置. "
      "这不过是文本的替换. 这意味着" :W "中使用的变量" :E "和" $c "由" :do "的定义的最后一行 (使用" :W
      "的那一行) 中的" $lambda "绑定.")
   (P "与之前类似, 对命令" :C "的解释将把" :C "的表示中的标签变量" (&cm $x $s) "和" $w "的出现替换为对命令"
      (Q "做正确的事") "的函数. 对于赋值命令" (Code "X := E") ", 该函数是" :eval ", 它对" :E
      "求值并返回其值, 这就成为" :X "的新值. 对于复合命令" (Code "C ; D") ", 函数"
      (Lam (: $c $d $x) $d $cx) "将首先执行" :C " (通过其执行函数" $c "), 然后将" :X "的新值传递给" :D
      "的执行函数" $d ", 后者随即产生" :X "的最终值.")
   (P :while "语句的执行则更加棘手. 函数" (Lam (: :E $c) :W :W) "接受" :while "命令"
      (Code "while E do C") "的条件表达式" :E "和主体" :C "的执行函数" $c ", 然后将" :W "应用于自身. 这产生"
      (MB (Lam $x :eval :E $x $wx $htwx :W) ".")
      "当给予其" :X "的一个值" $x_0 "时, " (Ap :eval :E $x_0) "就此值对" :E "求值. 如果求值的结果是" :nil
      ", 那么情况变为"
      (MB (Ap (Pa (Lam $ab $a)) $wx0 $htwx0 :W))
      "因为" (&= :nilD (Pa (Lam $ab $a))) ". 这归约为"
      (MB (Ap $wx0 :W))
      "最终归约为" $x_0 ". 这是正确的, 因为" :nil "条件终止了" :while "循环, 并原样返回" :X
      "的值. 如果条件反而求值为一个序对" (Pair :p :q) ", 我们就得到"
      (MB (Ap (Pa (Lam $ab $b (ClD :p) (ClD :q))) $wx0 $htwx0 :W))
      "因为" (&= (ClD (Pair :p :q)) (Lam $ab $b (ClD :p) (ClD :q))) ". 这归约为"
      (MB (Ap $htwx0 (ClD :p) (ClD :q) :W))
      "{译注: 原文此处在" (ClD :q) "之后多了一个右括号, 应为笔误.} 然后归约为"
      (MB (Ap :W :W $cx0))
      "最后 (回忆" :W "的定义) 归约为"
      (MB (Ap (Pa (Lam $x :eval :E $x $wx $htwx :W)) $cx0) ".")
      "这与我们开始执行" :while "循环之前是相同的, 只是" :X "的值" $x_0 "已经被循环主体" :C "的执行函数" $c
      "修改. 因此, 整个" :while "命令使用" :X "的新值重做一遍.")
   (P (B "终止性和时间复杂度. ") "熟悉" $lambda "演算的读者可能会好奇我们为什么没有使用不动点算子来建模" :while
      "循环. 原因在于目前的方法对于归约顺序的改变更加健壮: 如果一个" :I "程序" $P "对于某个输入" $v
      "终止, 那么" (Pa :do (Cl $P $PP:fun) (ClD $v)) "总是终止, 不管归约" $lambda
      "表达式时所用的归约顺序是什么. 对于特定的归约策略 (包括按值调用), 到达规范形式所需的" $beta
      "归约次数正比于运行" $P " (作为" :I "程序) 时所执行的原始操作的数目.")
   (SSec "9.4.3" "在" :F+ "中解释" $lambda "演算")
   (P "在我们对于" $lambda "演算的解释中, 我们感兴趣的是归约到规范形式. 这意味着我们不能使用将" $lambda
      "项归约为弱头规范形式 (WHNF) 的简单抽象机器. 我们将转而开发一个抽象机器, 它执行一步平行归约 (归约所有可约式, 甚至包括"
      $lambda "之下的), 并迭代这个过程直到没有剩余的可约式. 带有对绑定变量的系统化重命名的平行归约可以由函数"
      (&: (RSem (Mi "_")) (&-> $Lam (It "Env") $NN $Lam)) "来表达, 其中"
      (&: (∈ $rho (It "Env")) (&-> (It "Var") $Lam))
      "是一个从变量到LAMBDA项的映射. 数" (∈ $n $NN) "用于重命名变量: 嵌套层级为" $n "的" $lambda "将使用名字" $x_n
      ". 为了得到规范形式, 必须反复应用" (RSem (Mi "&nbsp;")) "直到没有剩余的可约式, " (Em "即")
      "第二条规则在项中的任何地方都没有被使用."
      (let ((e1 (_ $e $1)) (e2 (_ $e $2)))
        (MB (GTab
             (GRow (RSem $x $rho $n) (Ap $rho $x))
             (GRow (RSem (Ap (Pa (Lam $x e1)) e2) $rho $n)
                   (: (RSem e1 $rho) (bra0 (: $x $:= (RSem e2 $rho $n))) $n))
             (GRow (RSem (Ap e1 e2) $rho $n)
                   (Ap (par0 (RSem e1 $rho $n)) (par0 (RSem e2 $rho $n)))
                   (Txt "若&nbsp;" (&!= e1 (Lam $x (^ $e $prime)))))
             (GRow (RSem (Lam $x $e) $rho $n)
                   (Lam $x_n
                        (par0 (: (RSem $e $rho) (bra0 (: $x $:= $x_n)) (par0 (&+ $n $1)))))))))
      "记号" (Ap (par0 (RSem (_ $e $1) $rho $n)) (par0 (RSem (_ $e $2) $rho $n)))
      "表明一个应用表达式由分量" (RSem (_ $e $1) $rho $n) "和" (RSem (_ $e $2) $rho $n) "构造而来. 类似地, "
      (Lam $x_n (par0 (: (RSem $e $rho) (bra0 (: $x $:= $x_n)) (par0 (&+ $n $1)))))
      "表明了一个抽象表达式的构造. " (Em "不") "应将这些与指称语义中使用的语义应用和语义抽象混淆.")
   (P "有了句法, 数字和环境的合适表示, 我们就可以在语言" :F+ "中实现" (RSem (Mi "&nbsp;")) ". " :F+
      "是函数式语言" :F "的扩展, 如" (ExRef "9.3") "所建议的那样带有多个函数和多个参数, 并带有一个" (Code "rewrite")
      "命令, 其类似于" :while "语言中所用的那一个. {译注: 原文此处的练习编号缺失, 显示为" (Q "??")
      ".} 这些扩展并没有增加语言的能力, 这可以通过提供一个从" :F+ "到" :F
      "的翻译来表明. 不过, 我们不会在这里这么做.")
   (P "我们将按照" (SecRef "2.1.6") "所描述的方式表示数字, {译注: 原文此处的小节编号缺失, 显示为" (Q "??")
      ".} 因此" (Code "0 = nil") ", " (Code "1 = (nil.nil)") ", " (Code "2 = (nil.(nil.nil))")
      ", 诸如此类. 我们以数" $i "来表示变量" $x_i ". 我们以标签 (数字) 和项的分量的序对来表示项:"
      (MB (Calc
           (list (Fl $x_i) (Pair $0 $i))
           (list (Fl (: $E $F)) (Pair $1 (Pair (Fl $E) (Fl $F))))
           (list (Fl (Lam $x_i $E)) (Pair $2 (Pair $i (Fl $E))))))
      "环境" $rho "被表示为" (Pair (It "name") (It "value")) "序对的列表. 现在我们已经准备好编写LAMBDA解释器了:"
      (CodeB "normalize P whererec

  normalize(P) =
    normalize2(r(P,nil,0))

  normalize2(Q) =
    if tl Q then normalize(hd Q) else hd Q

  r(E,R,N) =
    rewrite [ E ] by
     [ (0.X)       ] => [ cons lookup(X,R) 0 ]
     [ (1.((2.(X.E1)).E2)) ]
              => [ cons (hd r(E1,cons (cons X (hd r(E2,R,N))) R,N)) 1 ]
     [ (1.(E1.E2)) ] => [ aux1(r(E1,R,N), r(E2,R,N)) ]
     [ (2.(X.E1))  ] => [ aux2(r(E1,cons (cons X N) R,cons nil N), N) ]

  aux1(v,w) = cons (cons 1 (cons (hd v) (hd w)))
                   (if tl v then 1 else tl w)

  aux2(v,N) = cons (cons 2 (cons N (hd v))) (tl v)

  lookup(X,R) =
    if equal(X,hd (hd R)) then tl (hd R) else lookup(X,tl R)")
      "{译注: 原文中" (Code "rewrite") "的第三种情况末尾的" (Code "]") "误作" (Code "[") ". 另外, 第四种情况将" (Code "X") "绑定到了数" (Code "N")
      ", 但是按照" (RSem (Mi "&nbsp;")) "的第四个方程和变量的表示, 似应绑定到项" (Code "(0.N)") ".}")
   (P "函数" (Code "normalize") "和" (Code "normalize2") "构成了解释器的" (Q "主循环") ", 它调用" :r
      "直到不再有归约. " :r "实现了函数" (RSem (Mi "&nbsp;")) ". 除了返回归约后的项, " :r
      "还返回是否有任何归约发生的指示. 其做法是将归约后的项与一个数配对, 如果执行了任何归约就是" $1
      ", 如果没有归约发生就是" $0 ". 一些辅助函数用于传播这个信息. " (Code "case") "表达式中的四种情况对应于"
      (RSem (Mi "&nbsp;")) "的四个方程. " (Code "lookup") "取得环境中一个变量的值.")
   (P (B "时间复杂度. ") "尽管如果一个LAMBDA表达式存在规范形式, 这个解释器保证找到该规范形式 (的表示), "
      "但是我们不能对其复杂度说太多: 在每次" $beta
      "归约之间, 解释器中可能会执行任意数量的工作, 因为我们可能需要遍历一个很大的项以找到单一的" $beta
      "可约式. 而且, 仅仅计数" $beta "归约并不是对于归约" $lambda "项的复杂度的非常精确的度量, 因为"
      (ERef "定义" "9.3.1") "中所定义的替换可能花费与项的大小成正比的时间. 不基于" $beta "归约次数的" $lambda
      "演算的代价度量在 " (Cites 103) " 和 " (Cites 134) " 中讨论.")
   (H3 "练习")
   ((Ex "9.1")
    "考虑语言" :F "的一个扩展版本" (^ :F $prime) ", 其中程序包含若干个函数, 每个都带有单一的参数. 因此, 程序的句法应该是"
    (CodeB "E whererec f1(X) = E1,..., fn(X) = En")
    "注意任何函数都可以调用任何其他函数, 或者其自身."
    (P "给出类似于" (FigRef "9.1") "的语义."))
   ((Ex "9.2")
    "表明任何" (^ :F $prime) "程序如何能够被翻译为一个等价的" :F "程序.")
   ((Ex "9.3")
    "定义语言" :F "的一个版本" :F+ ", 其中程序包含若干个函数, 每个都有若干个参数. 也就是说, 程序的句法应该是"
    (CodeB "E whererec f1(X1...Xk) = E1,..., fn(Y1,...,Ym) = En")
    "表明任何" :F+ "程序如何能够被翻译为一个等价的" :F "程序.")
   ((Ex "9.4")
    "* 证明" (ERef "命题" "9.2.1") ". 提示: " (SecRef "4.2")
    "使用的模式将使其变得更加容易: 首先, 使用为方便起见所需的任意多的函数和变量来构造所需的解释器. 然后, 使用"
    (ExRef "9.3") "的结果. {译注: 原文此处的练习编号缺失, 显示为" (Q "??") ".}")
   ((Ex "9.5")
    "找出一个" $lambda "项" $Omg "使得" (: $Omg $->b $Omg) ", " (Em "即") "它一步归约为其自身.")
   ((Ex "9.6")
    "找出一族" $lambda "项" (_ $Omg $i) ", " (∈ $i $NN) ", 使得" (: (_ $Omg $i) $->b (_ $Omg (&+ $i $1)))
    "并且" (&=> (&= (_ $Omg $i) (_ $Omg $j)) (&= $i $j)) ", " (Em "即") "它们全都不同.")
   ((Ex "9.7")
    "* 一个" $lambda "项被称为" (Em "线性的")
    ", 如果项中的每个变量都恰好出现两次: 一次在其被绑定之处, 一次在该绑定的作用域之内. 表明所有线性的"
    $lambda "项都有规范形式. 提示: 表明一次" $beta "归约严格地减小一个线性项的大小.")
   (H3 "参考文献")
   (P "语言" :F "由 " (Cites 85) " 引入. 它非常类似于一阶的LISP或者Scheme, 例如见 " (Cites 41) ". "
      $lambda "演算长久以来一直作为纯粹数学的一个分支得到研究, 如今由于其在函数式编程中的诸多应用而正在经历一场复兴. "
      "这方面的重要著作包括Barendregt " (Cites 8) ", Church " (Cites 24) " 和Turing " (Cites 170) " 的著作.")))
(define part-10a
  (list
   (Ch "10" "一些自然的不可解问题")
   (P "先前我们已经看到, 存在不能由WHILE或者我们考虑过的任何其他计算模型中的程序解决的问题. "
      "根据Church-Turing论题, 在" (Em "任何") "有效过程的概念之下, 这些问题都根本不能解决.")
   (P "到目前为止, 我们考虑过的不可解问题都是关于程序性质的: 首先是忙碌海狸问题和停机问题, 随后在Rice定理中扩展为"
      (Em "所有非平凡的外延") "程序性质. 本章我们证明其他一些问题的不可解性: Post对应问题, "
      "以及若干关于上下文无关文法的问题 (交的空性, 歧义性, 穷尽性). 在引论之后, 剩余的每一节各致力于其中一个问题.")
   (Sec "10.1" "是否存在自然的不可解问题?")
   (P "我们已经论证了 (希望是令人信服的) 两点, 一个是形式的, 一个是非形式的:"
      (Ol (Li "WHILE程序的停机问题不能由任何WHILE程序判定.")
          (Li "由" (Em "任何") "直觉上有效的计算设备对集合" $A "的成员资格的可判定性, 恰等价于由WHILE程序对"
              $A "的成员资格的可判定性."))
      "第1点类似于古典的不可能性证明, 例如使用由直尺和圆规构成的工具不能化圆为方. "
      "它断言一个特定的问题, 即停机问题, 不能通过一类强大的工具 (WHILE程序) 中的任何一个来解决.")
   (P "第2点是Church-Turing论题的一个版本. 它不能被证明, 因为它将一个直觉性的概念与一个形式的概念等同起来. "
      "另一方面, 它被广泛相信, 而我们也已经通过表明各种不同的计算引擎彼此等价, 为它给出了证据.")
   (P "如果我们假定第2点的有效性, 那么第1点就具有大得多的意义. 特别地, 它意味着WHILE程序的停机问题不能由"
      (Em "任何直觉上有效的计算设备") "判定.")
   (P "停机问题在计算机科学中并非完全不自然, 因为操作系统的设计者可能会非常想知道将要执行的程序是否有不终止的风险. "
      "唉, 要获得这种关于一般的程序行为的知识注定会失败, 因为停机问题是不可判定的, 又有Rice定理 (见"
      (ERef "定理" "5.4.2") "和" (ExRef "5.5") ").")
   (P "用于证明第1点的论证只使用了被接受的数学推理方法 (即便论证是微妙的). 尽管如此, WHILE程序的停机问题并不是一个"
      (Em "自然的") "问题, 因为如果一个人不是在操作系统或者可计算性理论方面工作的计算机科学家, "
      "很难想象在什么样的日常数学情境中会想要解决它.")
   (P "这个讨论激发了我们去探寻是否也存在" (Em "自然但不可判定的问题") "的愿望. 本章我们将呈现一些简单的问题, "
      "它们表面上似乎与Turing机器或者WHILE程序毫无关系, 但却是不可判定的, 因为"
      (Em "如果它们是可判定的, 那么人们也可以判定停机问题") ". 更一般地说, 这种技巧被称为" (Em "归约")
      "; 以集合成员资格问题表述的一个常见定义见下.")
   (P "在第III部分, 我们将呈现又一个不可判定的问题, 它关于丢番图方程 (一个多项式方程是否具有整数根), "
      "是Hilbert于1900年提出的问题清单中的一个. 它最终被证明是不可判定的, 但是直到1970年才实现, 历经了许多数学家多年的努力.")
   ((Definition "10.1.1")
    "设给定了" (&sube $A $X) "和" (&sube $B $Y) ". 定义" $A (Em "可归约") "到" $B
    " {原注: 更确切地说: 由一个从" $A "到" $B "的" (Em "多一递归归约")
    "可归约. (存在其他的问题归约, 例如之后的章节中使用的多项式时间归约.)}, 如果存在一个全可计算函数"
    (func $f $X $Y) "使得对于所有" (∈ $x $X) ", 我们有" (∈ $x $A) "当且仅当" (∈ (app $f $x) $B) "."
    (P "在符号上, 我们将这个关系写作" (&lerec $A $B) "."))
   ((Theorem "10.1.2")
    "如果" (&lerec $A $B) "且" $B "是可判定的, 那么" $A "也是可判定的. 逆否地, 如果" (&lerec $A $B) "且" $A
    "是不可判定的, 那么" $B "也是不可判定的.")
   ((proof)
    "证明是直接的, 因为人们可以间接地回答任何问题" (Q (∈ $x $A) "?") ", 方法是构造" (app $f $x) ", 然后测试是否"
    (∈ (app $f $x) $B) ". 因为" $f "是一个全可计算函数而" $B "是可判定的, 所以这描述了一个有效的终止过程.")
   ((Fig "10.1" (&lerec $A $B) ", 如果问题" (∈ $x $A) "? 可以归约为问题" (∈ (app $f $x) $B) "?")
    (diagram 420 180
             (:rect 40 36 124 130 #:rx 28) (:rect 266 36 124 130 #:rx 28)
             (:circ 104 84 #:r 28) (:circ 336 94 #:r 30)
             (:math 150 18 $X) (:math 290 18 $Y)
             (:seg 162 18 276 18 #:arrow? #t) (:math 219 8 #:h 18 $f)
             (:math 72 60 $A) (:math 312 54 $B)
             (:math 92 90 $x) (:dot 104 90) (:seg 110 90 306 90 #:arrow? #t) (:math 212 78 #:h 18 $f)
             (:dot 316 90) (:math 340 90 (app $f $x))
             (:math 88 140 (^ $x $prime)) (:dot 104 140) (:seg 110 140 306 140 #:arrow? #t)
             (:math 212 128 #:h 18 $f)
             (:dot 316 140) (:math 342 140 (app $f (^ $x $prime)))))
   (Sec "10.2" "字符串重写中的一个不可判定问题")
   (SSec "10.2.1" "字符串重写中的一个不可判定问题")
   (P "字母表" $Sig "上的一个" (Em "字符串重写") " (或" (Em "半Thue")
      " {原注: 以挪威数学家Axel Thue命名.}) 系统是" (&c* $Sig* $Sig*) "的一个有限子集, 即一个由字符串的序对构成的有限集合"
      (&= $R (setE (Pr $u_1 $v_1) $..h (Pr (_ $u $m) (_ $v $m)))) ", 其中每个" (∈ (_ $u $i) (_ $v $i) $Sig*)
      ". 一个序对" (∈ (Pr $u $v) $R) "被称为一条" (Em "重写规则") "或者" (Em "产生式") ". 我们经常写"
      (Prod $u $v) "而不是" (∈ (Pr $u $v) $R) ". 一个" (&= $Sig (setE $A :a :b :c)) "的例子是:"
      (MB (&= $R (setE (Pr $A (: :a $A :a)) (Pr $A (: :b $A :b)) (Pr $A :c) (Pr $A (Tt "aca")))))
      "或者等价地, "
      (MB (&= $R (setE (Prod $A (: :a $A :a)) (Prod $A (: :b $A :b)) (Prod $A :c) (Prod $A (Tt "aca")))) ".")
      "对于" $Sig "上的字符串重写系统" $R ", " $Sig* "中的字符串之间的" (Em "一步重写关系") $=> "定义为:"
      (MB (&=> (: $r $u $s) (: $r $v $s))
          (Side "当且仅当&nbsp;" (∈ (Prod $u $v) $R) "且" (∈ $r $s $Sig*) "."))
      "例如, 在我们的例子中, "
      (MB (Tab #:attr* '((columnspacing "0.8em")) "left center left"
               (list $A $=> (: :a $A :a))
               (list (: :a $A :a) $=> (: (Tt "aa") $A (Tt "aa")))
               (list (: (Tt "aa") $A (Tt "aa")) $=> (Tt "aacaa")))))
   (P (Em "多步重写关系") "或者" (Em "推导关系") $=>* "是" $=> "的传递自反闭包, 对于所有" (∈ $r $g $h $Sig*) "定义为:"
      (Ol (Li "如果" (&=> $g $h) ", 那么" (: $g $=>* $h) ".")
          (Li "对于任何" $g ", " (: $g $=>* $g) ".")
          (Li "如果" (: $g $=>* $r) "且" (: $r $=>* $h) ", 那么" (: $g $=>* $h) "."))
      "例如, 在我们的例子中, "
      (MB (Tab #:attr* '((columnspacing "0.8em")) "left center left"
               (list $A $=>* $A)
               (list $A $=>* (: :a $A :a))
               (list $A $=>* (Tt "aacaa")))))
   (SSec "10.2.2" "字符串重写: 可推导性的不可判定性")
   ((Theorem "10.2.1")
    "以下问题" $DERIV "是不可判定的: 给定一个字母表" $Sig "上的字符串重写 (或半Thue) 系统" $R "以及两个字符串"
    (∈ $r $s $Sig*) ", 判定是否" (: $r $=>* $s) ".")
   ((proof)
    "这通过从双计数器机器的停机问题归约来证明: " (&lerec $HALT2 $DERIV)
    ". 回忆一下, 双计数器机器程序的指令必然在以下集合之中:"
    (CodeB "{X := X+1, X := X-1, Y := Y+1, Y := Y-1,
 if X=0 goto " $ell " else " $ell^ ", if Y=0 goto " $ell " else " $ell^ "}")
    "为了记号上的方便, 我们写出了显式的指令标号. 作为贯穿始终的例子, 我们使用将其输入" $x "翻倍的程序" :p ", 其中" :F "是"
    (Q "执行结束") "标号:"
    (CodeB "A: if X=0 goto F else B;
B: X := X-1;
C: Y := Y+1;
D: Y := Y+1;
E: if X=0 goto F else B")
    "我们使用归约, 表明如果可推导性问题是可判定的, 那么双计数器机器的停机问题也将是可判定的."
    (P "设给定了一个双计数器程序" (: :p $= (Lbl $1) (Mo ":") (_ :I $1) $..c (Lbl $m) (Mo ":") (_ :I $m))
       ", 其具有变量" :X " (用于输入) 和" :Y " (初始为零), 以及作为输入的自然数" $x ". 首先, 根据程序" :p "和输入" $x
       ", 构造" (FigRef "10.2") "的字符串重写系统" $R ".")
    (P "我们将表明" (∈ (Pr :p $x) $HALT2) "当且仅当" (∈ $R $DERIV) ".")
    (P $R "以如下字母表构造:"
       (MB (&= $Sig (&union (setE $hash :1) (setI (Lbl $ell) (_ :I $ell) (Txt "是一条指令")))) ".")
       "记号: 一个存储" (tu0 $ell $u $v) "包含控制点" (Lbl $ell) "以及变量" (&cm :X :Y) "的值" (&cm $u $v)
       ", 其将由" $Sig* "中形式为" (&= :C (: (^ :1 $u) (Lbl $ell) (^ :1 $v))) "的" (Em "格局字符串") "表示.")
    (P "以下可由简单的归纳表明. " (Em "断言") ": 对于任何" $m ", 存在一个计算"
       (: :p $vdash (_ :C $1) $-> $..h $-> (_ :C $m)) "当且仅当"
       (MB (: $hash (_ :C $1) $hash ($=>^ (&- $m $1)) $hash (_ :C $m) $hash) ".")
       "{译注: 原文此处写作" (: $hash (^ :1 $x) (_ :C $1) $hash ($=>^ $m) $hash (_ :C $m) $hash) ", 但是"
       (_ :C $1) "已经包含了" (^ :1 $x) ", 而" $m "个格局之间只有" (&- $m $1) "步, 应为笔误.}")
    (P "因此, 对于某个" (&cm $u $v) "有" (: $S $=>* $hash (^ :1 $u) (Lbl $m+1) (^ :1 $v) $hash) "当且仅当" :p
       "对于输入" $x "终止. 这意味着" (: $S $=>* $eps) "当且仅当" :p "对于输入" $x
       "终止, 所以如果可推导性问题可以被解决, 人们也就可以解决停机问题, 而我们知道后者是不可解的."))
   (P (FigRef "10.3") "展示了在我们贯穿始终的例子中的效果, 其输入为" (&= $x $2) ".")
   ((Fig "10.2" "模拟双计数器程序的字符串重写系统的构造")
    (let* ((L (Lbl $ell)) (L+ (Lbl $l+1)) (L^ (Lbl $ell^)) (L^^ (Lbl $ell^^)) (Lm (Lbl $m+1))
           (R (lambda (l r i c)
                (Tr (Td (Prod l r))
                    (Td L " = " i)
                    (Td c))))
           (ifX (lambda (x) (Span (Code "if " x "=0 goto ") $ell^ (Code " else ") $ell^^)))
           (=0 (lambda (x) (&= x $0)))
           (!=0 (lambda (x) (&!= x $0))))
      (BTable
       (Tbody
        (Tr (Th "产生式") (Th "指令" L "的形式") (Th "情况")))
       (Tbody
        (R L (: :1 L+) (Code "X:=X+1") "")
        (R (: $hash L) (: $hash L+) (Code "X:=X-1") (=0 :X))
        (R (: :1 L) L+ (Code "X:=X-1") (!=0 :X))
        (R (: $hash L) (: $hash L^) (ifX "X") (=0 :X))
        (R (: :1 L) (: :1 L^^) (ifX "X") (!=0 :X))
        (R L (: L+ :1) (Code "Y:=Y+1") "")
        (R (: L $hash) (: L+ $hash) (Code "Y:=Y-1") (=0 :Y))
        (R (: L :1) L+ (Code "Y:=Y-1") (!=0 :Y))
        (R (: L $hash) (: L^ $hash) (ifX "Y") (=0 :Y))
        (R (: L :1) (: L^^ :1) (ifX "Y") (!=0 :Y)))
       (Tbody
        (Tr (Th "") (Th #:attr* '((colspan "2")) "公共重写规则")))
       (Tbody
        (Tr (Td (Prod $S (: $hash (^ :1 $x) (Lbl $1) $hash)))
            (Td #:attr* '((colspan "2")) $x "是程序输入, " (Lbl $1) "是第一条指令"))
        (Tr (Td (Prod (: $hash Lm $hash) $eps))
            (Td #:attr* '((colspan "2")) (Lbl $m) "是最后一条指令, " $eps "是空字符串"))
        (Tr (Td (Prod (: :1 Lm) Lm)) (Td #:attr* '((colspan "2")) ""))
        (Tr (Td (Prod (: Lm :1) Lm)) (Td #:attr* '((colspan "2")) ""))))))
   ((Fig "10.3" "模拟双计数器程序的重写规则的例子")
    (let ((T (lambda (l r) (Td (Prod (Tt l) (if (string? r) (Tt r) r))))))
      (BTable
       (Tbody
        (Tr (Th "公共规则") (Th #:attr* '((colspan "2")) "指令的规则")))
       (Tbody
        (Tr (T "S" "#11A#") (T "1A" "1B") (T "C" "D1"))
        (Tr (T "F1" "F") (T "#A" "#F") (T "D" "E1"))
        (Tr (T "1F" "F") (T "1B" "C") (T "1E" "1B"))
        (Tr (T "#F#" $eps) (T "#B" "#C") (T "#E" "#F")))))
    (P "{译注: 第一条规则的右边原文写作" (Tt "#11A") ", 根据" (FigRef "10.2") "应为" (Tt "#11A#") ".}"))))
(define part-10b
  (list
   (Sec "10.3" "Post对应问题")
   ((Definition "10.3.1")
    (Em "Post对应问题") $PCP "定义如下. 给定一个有限字母表" $Sig "上的非空字符串的序对的序列"
    (&= $P $U1n) ", 问题在于确定是否存在一个索引序列" (&cm $i_1 $..h $i_m) "使得"
    (MB (&= (Us $u) (Us $v)) "."))
   (P "例如, 序对序列" (&cm (Pr :a (Tt "ab")) (Pr :b (Tt "ca")) (Pr (Tt "ca") :a) (Pr (Tt "abc") :c))
      "具有解序列" (&cm $1 $2 $3 $1 $4) ", 上面的两边都产生"
      (let ((s (lambda (u) (apply : (map (lambda (n) (_ u n)) (list $1 $2 $3 $1 $4)))))
            (c (lambda x* (apply : (map (lambda (x) (par0 (Tt x))) x*)))))
        (MB (Tab #:attr* '((columnspacing "0.5em")) "right center left center left"
                 (list (s $u) $= (c "a" "b" "ca" "a" "abc") $= (Tt "abcaaabc"))
                 (list "" $= (c "ab" "ca" "a" "ab" "c") $= (s $v)))))
      "另一方面, 可以验证由"
      (&cm (Pr :a (Tt "ab")) (Pr :b (Tt "ca")) (Pr (Tt "ca") :a) (Pr (Tt "ab") (Tt "cc")))
      "给出的序列根本没有解序列.")
   (P (Em "一个记号上的便利") ": 我们将以" $iv "代替索引序列" (&cm $i_1 $..h $i_m) ", 以" (_ $u $iv) "和"
      (_ $v $iv) "分别代替" (Us $u) "和" (Us $v) ". 有了这个, " $PCP "可以简单地重新表述为: 是否对于某个" $iv "有"
      (&= (_ $u $iv) (_ $v $iv)) "?")
   (P "如果" (&= (: (_ $u $iv) $z) (_ $v $iv)) ", 那么我们称" $z "是" (_ $v $iv) "相对于" (_ $u $iv) "的"
      (Em "余部") ".")
   ((Theorem "10.3.2") "Post对应问题是不可判定的.")
   (P "我们首先将字符串重写系统" $R "的可推导性问题" (: $r $=>* $s) "归约到" $PCP "的一个受限版本" $RPCP ". 因此"
      (&lerec $DERIV $RPCP) ", 故" $RPCP "是不可判定的. 然后, 我们表明" (&lerec $DERIV $PCP) ", 因而一般的" $PCP
      "也是不可判定的.")
   (P "尽管所涉及的构造是简单的, 但是要证明它们的行为如我们所愿, 仍需要仔细的推理.")
   ((Fig "10.4" "模拟字符串重写系统的" $RPCP "的例子")
    (let ((aAa (: :a $A :a)) (bAb (: :b $A :b)) (s (: (Tt "abcba") $hash $hash)))
      (BTable #:rules "all"
       (Tbody (Tr (Th "索引" $i) (Th $u_i) (Th $v_i) (Th "索引" $i) (Th $u_i) (Th $v_i)))
       (Tbody
        (Row "1" $hash (: $hash $A $hash) "6" $A $A)
        (Row "2" s $hash "7" :a :a)
        (Row "3" $A aAa "8" :b :b)
        (Row "4" $A bAb "9" :c :c)
        (Row "5" $A :c "10" $hash $hash)))))
   ((Lemma "10.3.3")
    (Em "有根的Post对应问题") $RPCP "是不可判定的: 给定" (∈ (&= $P $U1n) $Sig*) ", 是否存在一个索引序列"
    (&cm $i_1 $..h $i_m) "使得" (&= $i_1 $1) "且" (&= (Us $u) (Us $v)) "?")
   (P (ERef "引理" "10.3.3") "的" (Em "构造") ", 用以建立" (&lerec $DERIV $RPCP) ".")
   (P "设给定了一个字符串重写系统" (&= $R (setE (Pr $u $v) (Pr (^ $u $prime) (^ $v $prime)) $..h))
      ", 其由字符串的序对构成, 每个" (∈ $u $v $Sig*) ", 以及" $Sig* "中的字符串" (&cm $r $s)
      ". 其可推导性问题在于判定是否" (: $r $=>* $s) ".")
   (P "在字母表" (&union $Sig (setE $hash)) "上构造以下" $RPCP "问题" $P ", 其中" $hash "是一个不在" $Sig
      "中的新符号; 并且" (&= (PrN $1) (Pr $hash (: $hash $r $hash))) ", "
      (&= (PrN $2) (Pr (: $s $hash $hash) $hash)) ":"
      (let ((ub (lambda (x n) (Munder (Munder x (Mo "&UnderBrace;" #:attr* '((stretchy "true")))) (&= $i n)))))
        (MB (&= $P
                (&union (curb (&cm (ub (Pr $hash (: $hash $r $hash)) $1)
                                   (ub (Pr (: $s $hash $hash) $hash) $2)))
                        $R
                        (setI (Pr $a $a) (∈ $a $Sig) (Txt "或") (&= $a $hash)))) "."))
      "为了区分两个序对的集合" $R "和" $P ", 我们将对" $R "使用产生式记号" (Prod $u $v) "而不是写"
      (∈ (Pr $u $v) $R) ". " (FigRef "10.4") "展示了将这个构造应用于以下重写系统的结果: "
      (&= $Sig (setE $A :a :b :c)) ", " (&= $r $A) ", " (&= $s (Tt "abcba")) ", 重写规则集合为"
      (MB (&= $R (setE (Prod $A (: :a $A :a)) (Prod $A (: :b $A :b)) (Prod $A :c))) ".")
      "推导" (&=> $A (: :a $A :a) (: (Tt "ab") $A (Tt "ba")) (Tt "abcba")) "在" (FigRef "10.4") "中由序对的序列"
      (apply &cm (map Mn '("1" "3" "10" "7" "4" "7" "10" "7" "8" "5" "8" "7" "10" "2"))) "建模, 其中"
      (let* ((n* (map Mn '("1" "3" "10" "7" "4" "7" "10" "7" "8" "5" "8" "7" "10" "2")))
             (us (lambda (u) (map (lambda (n) (_ u n)) n*)))
             (h $hash))
        (MB (apply Tab #:attr* '((columnspacing "0.35em")) "center"
                   (map (lambda (l e) (append l (list e)))
                        (list (us $u)
                              (list h $A h :a $A :a h :a :b $A :b :a h (: (Tt "abcba") h h))
                              (list (: h $A h) (: :a $A :a) h :a (: :b $A :b) :a h :a :b :c :b :a h h)
                              (us $v))
                        (list $= $= $= ""))))))
   (P "此后, 一个不包含" $1 "或" $2 "的索引序列" $iv "将被称为" (Em "内部的") ".")
   ((Lemma "10.3.4")
    "对于任何" (∈ $t $Sig*) ", 以下是等价的."
    (MB (Tab #:attr* '((columnspacing "1em 1.5em")) "right center left"
             (list (Mtext "I.") (: $r $=>* $t) (Txt "由字符串重写系统" $R))
             (list (Mtext "II.") (&= (: $u1i $t $hash) $v1i) (Txt "对于某个内部的" $iv))
             (list (Mtext "III.") (&= (: $u1i (_ $t $2) $hash $t_1) $v1i)
                   (Txt "对于某个满足" (&= $t (: $t_1 (_ $t $2))) "的" (&cm $t_1 (_ $t $2))
                        "和某个内部的" $iv)))))
   ((proof)
    (P (B "I蕴涵II. ") "我们通过对" $m "进行归纳来表明, " (: $r ($=>^ $m) $t) "意味着对于某个内部的" $iv "有"
       (&= (: $u1i $t $hash) $v1i) ". 基础情形" (&= $m $0) "是" (: $r $=>* $r) ", 其由" (&= $iv $eps) "立即可得, 因为"
       (&= (PrN $1) (Pr $hash (: $hash $r $hash))) ".")
    (P "现在假设" (: $r ($=>^ $m+1) $t) ", 因此" (: $r ($=>^ $m) (: $x $g $y)) "且"
       (&= (&=> (: $x $g $y) (: $x $h $y)) $t) ", 对于某个" (∈ (Prod $g $h) $R) ". 根据归纳, 对于某个内部的" $iv "有"
       (&= (: $u1i $x $g $y $hash) $v1i) ". 令" (&= $x (: (_ $a $1) $..h (_ $a $d))) ", "
       (&= $y (: (_ $b $1) $..h (_ $b $e))) ", 其中每个" (∈ (_ $a $j) (_ $b $k) $Sig) ".")
    (P $v1i "相对于" $u1i "的余部是" (: $x $g $y $hash) "; 因此, 为了扩展这个部分解, 必须添加至少足够多的来自" $P "的序对"
       (Pr $u $v) ", 以便将" $u1i "扩展" (: $x $g $y) ". 容易看出"
       (MB (&= (: (_ $u (: $1 $jv)) $x $h $y $hash)
               (: $u1i $x $g $y $hash $x $h $y $hash)
               (: $v1i $x $h $y $hash)
               (_ $v (: $1 $jv))))
       "由一个扩展" $u "和" $v "字符串的合适的索引序列给出:"
       (MB (&= $jv (: $iv (_ $j $1) $..h (_ $j $d) $p (_ $k $1) $..h (_ $k $e) $q)) ".")
       "其中索引" (: (_ $j $1) $..h (_ $j $d)) "添加序对" (Pr $a $a) ", 实际上复制了" $x "; " (Pr $g $h) "的索引" $p
       "将" $g "添加到" $u "字符串, 将" $h "添加到" $v "字符串; 索引" (: (_ $k $1) $..h (_ $k $e)) "通过添加序对"
       (Pr $b $b) "来复制" $y "; 而序对" (Pr $hash $hash) "的索引" $q "将最后的" $hash
       "添加到两边. {译注: 原文此处将" (_ $k $e) "写作" (_ $k $q) ", 应为笔误.}")
    (P (B "II蕴涵III. ") "这是直接的, 取" (&= (_ $t $2) $t) "和" (&= $t_1 $eps) ".")
    (P (B "III蕴涵I") "由归纳证明, 其归纳假设为" (app (It "IH") $iv) ": 对于任何" (∈ $t_1 (_ $t $2) $Sig*)
       ", 如果" (&= (: $u1i (_ $t $2) $hash $t_1) $v1i) ", 那么" (: $r $=>* $t_1 (_ $t $2)) ". 显然, 这和"
       (&= $t (: $t_1 (_ $t $2))) "蕴涵I. 基础情形是" (&= $iv $eps) ", 因此我们必须表明"
       (&= (: $u_1 (_ $t $2) $hash $t_1) $v_1) "意味着" (: $r $=>* $t_1 (_ $t $2)) ". 但是"
       (MB (&= (: $hash (_ $t $2) $hash $t_1) (: $u_1 (_ $t $2) $hash $t_1) $v_1 (: $hash $r $hash)))
       "只有当" (&= (_ $t $2) $r) "且" (&= $t_1 $eps) "时才能成立. 因此" (&= $t (: $t_1 (_ $t $2)) $r) ", 故"
       (: $r $=>* $t) "平凡地为真.")
    (P "归纳地, 设" (app (It "IH") $iv) "成立. 考虑内部的索引序列" (: $iv $j) ". 我们根据序对"
       (∈ (PrN $j) $P) "进行情况分析.")
    (let ((t2 (_ $t $2)) (uij (_ $u (: $1 $iv $j))) (vij (_ $v (: $1 $iv $j))) (h $hash))
      (Div
       (P "情况1: " (&= (PrN $j) (Pr $f $g)) ", 其中" (∈ (Prod $f $g) $R) ". 那么"
          (MB (&= (: uij t2 h $t_1) (: $u1i $f t2 h $t_1) vij (: $v1i $g)) ".")
          "现在" (∈ $g $Sig*) ", 因此对于某个" $w "有" (&= $t_1 (: $w $g)) ", 这意味着"
          (&= (: $u1i $f t2 h $w $g) (: $v1i $g)) ". 从两边移除" $g ": " (&= (: $u1i $f t2 h $w) $v1i) ".")
       (P "根据" (app (It "IH") $iv) " (以" $w "和" (: $f t2) "代替" $t_1 "和" t2 "), 我们得到" (: $r $=>* $w $f t2)
          ". 因此"
          (MB (&= (: $r $=>* $w $f t2 $=> $w $g t2) (: $t_1 t2)))
          "正如所愿.")
       (P "情况2: " (&= (PrN $j) (Pr $c $c)) ", 其中" (∈ $c $Sig) ". 那么"
          (MB (&= (: uij t2 h $t_1) (: $u1i $c t2 h $t_1) vij (: $v1i $c)) ".")
          "现在" (∈ $c $Sig) ", 因此对于某个" $w "有" (&= $t_1 (: $w $c)) ", 这意味着"
          (&= (: $u1i $c t2 h $w $c) (: $v1i $c)) ", 因而" (&= (: $u1i $c t2 h $w) $v1i) ". 根据"
          (app (It "IH") $iv) ", 以" $w "和" (: $c t2) "代替" $t_1 "和" t2 ", 我们得到"
          (&= (: $r $=>* $w $c t2) (: $t_1 t2)) ", 正如所愿.")
       (P "情况3: " (&= (PrN $j) (Pr h h)) ". 那么"
          (MB (&= (: uij t2 h $t_1) (: $u1i h t2 h $t_1) vij (: $v1i h)) ".")
          "这只有当" (&= $t_1 $eps) "时才能成立, 因而意味着" (&= (: $u1i h t2) $v1i) ". 根据归纳, 这意味着"
          (&= (: $r $=>* t2) (: $t_1 t2) $t) ", 正如所需."))))
   ((proof)
    "(" (ERef "引理" "10.3.3") ") 设" $RPCP "如上构造, 给定字符串重写系统" $R "及其可推导性问题: 判定是否"
       (: $r $=>* $s) ". 根据" (ERef "引理" "10.3.4") ", " (: $r $=>* $s) "当且仅当对于某个内部的" $iv "有"
       (&= (: $u1i $s $hash) $v1i) ". 显然, 如果" (: $r $=>* $s) ", 那么" $RPCP "具有解" (: $1 $iv $2) ", 因为"
       (&= (PrN $2) (Pr (: $s $hash $hash) $hash)) ", 故"
       (MB (&= (_ $u (: $1 $iv $2)) (: $u1i $s $hash $hash) (: $v1i $hash) (_ $v (: $1 $iv $2))) ".")
    (P "反过来, 设" $RPCP "问题" $P "具有一个解, 考虑其中最短的一个解" $iv ". {原注: 如果一个" $RPCP " (就此而言, 或者" $PCP
       ") 有一个解, 那么它有无限多个解, 可以通过连接任意多的较短的解来得到.} 第一个索引必然是" $1 " (因为这是一个" $RPCP
       "). 而且, 对于" $iv "的每个不包含" $2 "的真前缀" $kv ", 符号" $hash "在" $vk "中的出现恰好比在" $uk
       "中的出现多一次, 因此" $iv "必然包含" $2 ". 令" (&= $iv (: $kv $2 $jv)) ". 那么"
       (MB (&= (_ $u $iv) (: $uk $s $hash $hash (_ $u $jv)) (: $vk $hash (_ $v $jv)) (_ $v $iv)))
       "意味着" (&= (: $uk $s $hash $hash) (: $vk $hash)) " (且" (&= (_ $u $jv) (_ $v $jv)) "). 因此"
       (&= (: $uk $s $hash) $vk) ", 根据" (ERef "引理" "10.3.4") ", 这意味着" (: $r $=>* $s) "."))
   ((Fig "10.5" "模拟字符串重写系统的" $PCP "的例子")
    (let ((b $blt) (h $hash))
      (BTable #:rules "all"
       (Tbody (Tr (Th "索引" $i) (Th $u_i) (Th $v_i)))
       (Tbody
        (Row "1" (: $lb1 b h) (: $lb1 b h b $A b h b))
        (Row "2" (: :a b :b b :c b :b b :a b h b h b $rb1) (: h b $rb1))
        (Row "3" (: b $A) (: :a b $A b :a b))
        (Row "4" (: b $A) (: :b b $A b :b b))
        (Row "5" (: b $A) (: :c b))
        (Row "6" (: b $A) (: $A b))
        (Row "7" (: b :a) (: :a b))
        (Row "8" (: b :b) (: :b b))
        (Row "9" (: b :c) (: :c b))
        (Row "10" (: b h) (: h b))))))
   (let ((b $blt) (h $hash)
         (r-> (lambda (x) (^ x $->)))
         (<-l (lambda (x) (Mmultiscripts x (Mprescripts) (Mrow) (Mo "&larr;")))))
     ((proof)
      "(" (ERef "定理" "10.3.2") ") 实际上, 我们通过修改" (ERef "引理" "10.3.3") "的构造来表明"
         (&lerec $DERIV $PCP) ". 设给定了一个字母表" $Sig "上的字符串重写系统" $R "以及" (∈ $r $s $Sig*) "."
      (P "令" (&cm b $lb1 $rb1) "是新的不在" $Sig "中的" (Q "填充") "和" (Q "分组") "字符. 对于任何"
         (&= $x (: (_ $a $1) (_ $a $2) $..h (_ $a $n))) ", 其中每个" (∈ (_ $a $i) $Sig) ", 定义"
         (MB (&= (r-> $x) (: (_ $a $1) b (_ $a $2) b $..h (_ $a $n) b))
             (Side "且") $quad
             (&= (<-l $x) (: b (_ $a $1) b (_ $a $2) $..h b (_ $a $n))) ".")
         "按照以下方式构造" $PCP "问题" $PP^ ", 其类似于为" (ERef "引理" "10.3.3") "构造的" $P "."
         (MB (Tab #:attr* '((columnspacing "0.4em")) "right center left"
                  (list $PP^ $= (setE (Pr (: $lb1 b h) (: $lb1 b h (<-l $r) b h b))))
                  (list "" $union (setE (Pr (: (r-> $s) h b h b $rb1) (: h b $rb1))))
                  (list "" $union
                        (setI (Pr (<-l $f) (r-> $g))
                              (∈ (Pr $f $g)
                                 (&union $R (setI (Pr $a $a) (∈ $a $Sig) (Txt "或") (&= $a h))))))))
         "{译注: 第一个序对的第二分量原文写作" (: $lb1 (<-l $r) b) ", 与" (FigRef "10.5") "不符, 应为笔误.}")
      (P "对" (FigRef "10.4") "的例子的效果见" (FigRef "10.5") ". 一般而言, " $P "具有有根的" $PCP "解当且仅当" $PP^
         "具有不受限制的" $PCP "解, 其证明留作练习.")))
   (Sec "10.4" "关于上下文无关文法的一些问题")
   ((Theorem "10.4.1")
    "以下问题是不可判定的: 给定两个上下文无关文法"
    (&= (_ $G $i) (tu0 (_ $N $i) (_ $T $i) (_ $P $i) (_ $S $i))) ", " (&= $i (&cm $1 $2)) ", 判定是否"
    (&= (&cap (app $L (_ $G $1)) (app $L (_ $G $2))) $empty) ".")
   (let* ((alt (lambda (E u) (: $1 E (_ u $1) $lv $2 E (_ u $2) $lv $..h $lv $n E (_ u $n))))
          (Dalt (lambda (E u) (: $Dlt $lv (alt E u))))
          (S1 (_ $S $1)) (S2 (_ $S $2)) (LG (lambda (i) (app $L (_ $G i))))
          (cap12 (&cap (LG $1) (LG $2))))
     (Div
      ((proof)
       "这通过从" $PCP "归约来证明. 假定给定了" (&c* $Sig* $Sig*) "中的序对的集合" $U1n
       ". 假定所有涉及的符号和字母表是不相交的 {原注: 如有必要, 这可以通过重命名来保证.}, 我们由此构造两个文法, 其中"
       (&= (_ $N $1) (setE S1 $E)) ", " (&= (_ $N $2) (setE S2 $F)) ", "
       (&= (_ $T $1) (_ $T $2) (&union $Sig (setE $1 $2 $..h $n $Dlt))) ", 产生式集合为"
       (MB (&= (_ $P $1) (&union (setE (Prod S1 (alt $E $u))) (setE (Prod $E (Dalt $E $u))))))
       (MB (&= (_ $P $2) (&union (setE (Prod S2 (alt $F $v))) (setE (Prod $F (Dalt $F $v))))) ".")
       "显然" S1 "生成所有形式为" (: $Is $Dlt (Us $u)) "的字符串, 而" S2 "生成所有形式为" (: $Is $Dlt (Us $v))
       "的字符串. 因此" (&!= cap12 $empty) "当且仅当存在一个索引序列" (&cm $i_1 $..h $i_m) "使得" (&= (Us $u) (Us $v))
       ". 如果可以判定" cap12 "的空性, 我们就也可以判定" $PCP
       ", 因而也可以判定双计数器机器的停机问题. 但是, 正如我们所知, 这是不可判定的.")
      ((Theorem "10.4.2")
       "以下问题" (Rm "CFAMB") "是不可判定的: 给定一个上下文无关文法" (&= $G (tu0 $N $T $P $S)) ", 判定" $G
       "是否是歧义的 {原注: 如果不熟悉, 其定义见" (SecRef "A") ".}.")
      ((proof)
       "这通过从" $PCP "归约来证明. 给定字母表" $Sig "上的一集对应序对" (&cm (PrN $1) $..h (PrN $n))
       ", 由此构造文法" (&= $G (tu0 $N $Sig $P $S)) ", 其中" (&= $N (setE $S S1 $E S2 $F)) ", 产生式集合" $P "如下:"
       (MB (Tab #:attr* '((columnspacing "0.8em")) "left center left"
                (list $S $::= (: S1 $lv S2))
                (list S1 $::= (alt $E $u))
                (list $E $::= (Dalt $E $u))
                (list S2 $::= (alt $F $v))
                (list $F $::= (Dalt $F $v))))
       "显然" (&cm S1 S2) "恰推导出它们在" (_ $G $1) "和" (_ $G $2) "中推导出的那些字符串. 因此" (&!= cap12 $empty)
       "当且仅当同一个字符串既可以由" S1 "推导出, 也可以由" S2 "推导出. 但是, 这为真当且仅当" $G
       "是歧义的 (所有的推导都必然是最左的, 因为至多涉及一个非终结符). 因此, 歧义性的可判定性将意味着上下文无关的交的可判定性, "
       "这与前面的定理相冲突.")))
   (let* ((Tn (^ $T $*)) (GU (_ $G $U)) (GV (_ $G $V)) (G0 (_ $G $0))
          (form (lambda (x) (: $Is $Dlt x)))
          (L (lambda (g) (app $L g)))
          (minus (lambda (a b) (: a (Mo "&setminus;") b)))
          (LL (&union (L GU) (L GV) (L G0))))
     (Div
      ((Lemma "10.4.3")
       "给定字母表" $Sig "上的一个字符串序列" (&= $U (tu0 $u_1 (_ $u $2) $..h (_ $u $n)))
       ", 以下集合由某个上下文无关文法" (&= GU (tu0 (_ $N $U) $T (_ $P $U) (_ $S $U))) "生成, 其中"
       (&= $T (&union (setE $1 $2 $..h $n $Dlt) $Sig)) ":"
       (MB (setI (form $u) (&!= $u (Us $u))) "."))
      ((Theorem "10.4.4")
       "以下问题" (Rm "CFALL") "是不可判定的: 给定一个上下文无关文法" (&= $G (tu0 $N $T $P $S)) ", 判定是否"
       (&= (L $G) Tn) ".")
      ((proof)
       "我们再次从" $PCP "开始. 给定字母表" $Sig "上的一个序对序列" (&cm (PrN $1) $..h (PrN $n))
       ", 由此构造三个上下文无关文法"
       (Ol (Li GU ", 根据前面的引理, 其中" (&= $U (tu0 $u_1 (_ $u $2) $..h (_ $u $n))) ".")
           (Li GV ", 根据前面的引理, 其中" (&= $V (tu0 $v_1 (_ $v $2) $..h (_ $v $n))) ".")
           (Li G0 ", 其满足"
               (&= (L G0) (setI (∈ $x Tn) $x (Txt "的形式不是" (form (Us $u $j $k))))) "."))
       "容易看出 (且是一个练习) " G0 "存在, 并且事实上可以是一个正则文法. 由这些文法构造一个单一的上下文无关文法"
       (&= $G (tu0 $N $T $P $S)) "也是容易的, 其满足" (&= (L $G) LL) "."
       (P (Em "断言") ": " (&!= (L $G) Tn) "当且仅当" $PCP "有解. 为了看出这点, 设" (∈ $x Tn) "但是"
          (&= (&!in $x (L $G)) LL) ". 那么, " (∈ $x (minus Tn (L G0))) "意味着" $x "具有形式"
          (&= $x (form (Us $u $j $k))) ". 而且, " (∈ $x (minus Tn (L GU))) "意味着" (&= $x (form (Us $u))) ", "
          (∈ $x (minus Tn (L GV))) "意味着" (&= $x (form (Us $v))) ". 因此" (&= (Us $u) (Us $v)) ", 故" $PCP
          "有解. 类似地, 如果" $PCP "具有索引序列" (&cm $i_1 $..h $i_m) "作为解, 那么"
          (MB (&!in (&= $x (form (Us $v))) (L $G)) "."))
       (P "因此" (&!= (L $G) Tn) "当且仅当" $PCP "有解, 而这是不可判定的."))))
   (H3 "练习")
   ((Ex "10.1") "证明" (ERef "定理" "10.2.1") "的" (Q "断言") ".")
   ((Ex "10.2")
    "具有序对"
    (&cm (Pr (Tt "10") (Tt "101")) (Pr (Tt "10") (Tt "011")) (Pr (Tt "011") (Tt "11")) (Pr (Tt "101") (Tt "011")))
    "的" $PCP "有解吗?")
   ((Ex "10.3")
    "证明以下问题是" (Em "可判定的") ": 给定有限字母表" $Sig "上的非空字符串的序对的序列"
    (&cm (PrN $1) (PrN $2) $..h (PrN $k)) ", 问题在于确定是否存在两个索引序列" (&cm $i_1 $..h $i_m) "和"
    (&cm (_ $j $1) $..h (_ $j $n)) "使得"
    (MB (&= (Us $u) (Us $v $j $n)) ".")
    "提示: 所有左边构成的集合和所有右边构成的集合都可由正则表达式描述.")
   ((Ex "10.4")
    "* 完成" (ERef "定理" "10.3.2") "的证明, 方法是表明" $P "有一个有根的解当且仅当" $PP^ "有一个不受限制的解. "
    (Q "当") "和" (Q "仅当") "两个部分都要证明.")
   ((Ex "10.5")
    "证明" (ERef "引理" "10.4.3") ": 构造所需的上下文无关文法" (_ $G $U) ".")
   ((Ex "10.6")
    "完成" (ERef "定理" "10.4.4") "的证明 (例如, 通过表明所涉及的集合可由有限自动机识别).")
   ((Ex "10.7")
    "证明以下问题是不可判定的: 给定两个上下文无关文法" (&cm $G (^ $G $prime)) ", 确定是否"
    (&sube (app $L $G) (app $L (^ $G $prime))) ".")
   (H3 "参考文献")
   (P "Post对应问题最初由 " (Cites 144) " 提出并证明是不可解的. 上下文无关歧义性和一些相关的问题在 " (Cites 7)
      " 中被证明是不可判定的. Lewis和Papadimitriou的书, 以及Rozenberg和Salomaa的书, 包含了自然的不可判定问题的广泛选集 "
      (Cites 108 156) ".")))
(define jcc_p5
  (append part-9 part-10a part-10b))
