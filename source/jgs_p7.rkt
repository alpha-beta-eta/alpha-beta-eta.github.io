#lang racket
(provide jgs_p7)
(require "jgs_defs.rkt")
;semantic functions applied to a term and an environment
(define split1 (&split 1))
(define ((sem f) te . env*) (apply : f (&db0 te) env*))
(define $sT $T:script)
(define $sE $E:script)
(define $sR $R:script)
(define $sH $H:script)
(define ST (sem $sT))
(define SE (sem $sE))
(define SV (sem $V:script))
(define SO (sem $O:script))
;ST and SE in parentheses
(define (@ST te env) (par0 (ST te env)))
(define (@SE te env) (par0 (SE te env)))
;tagging and untagging
(define tight-attr* '((lspace "0") (rspace "0") (stretchy "false")))
(define $up (Mo "&uarr;" #:attr* tight-attr*))
(define $dn (Mo "&darr;" #:attr* tight-attr*))
(define (Up x D) (: x $up D))
(define (Dn x D) (: x $dn D))
(define $Const (It "Const"))
(define $Funval (It "Funval"))
(define $Val (It "Val"))
(define $Var (It "Var"))
(define $Env (It "Env"))
(define $Code (It "Code"))
(define $Exp (It "Exp"))
(define $Expression (It "Expression"))
(define $Type (It "Type"))
(define $2Val (It "2Val"))
(define $2Funval (It "2Funval"))
(define $2Env (It "2Env"))
(define $2Exp (It "2Exp"))
(define $2Expression (It "2Expression"))
(define $value (It "value"))
(define $fix (It "fix"))
(define $newname (It "newname"))
(define (Build x) (It (string-append "build-" x)))
(define $build-lam (Build "&lambda;"))
(define $ct (It "ct"))
(define $cd (It "cd"))
(define $d2 (It "d2"))
(define $FreeVars (Rm "FreeVars"))
(define (FV x) (app $FreeVars x))
(define $VarSet (Rm "VarSet"))
(define $Sol (Rm "Sol"))
(define $BS (It "BS"))
;terms
(define Ap split1)
(define $tdot (Mo "." #:attr* '((mathvariant "monospace") (lspace "0") (rspace "0"))))
(define (Lam x e) (: $lambda x $tdot e))
(define (ULam x e) (: $ulam x $tdot e))
(define (UAt a b) (Ap a $u@ b))
(define (If a b c) (Ap :if a :then b :else c))
(define (UIf a b c) (Ap (UTt "if") a (UTt "then") b (UTt "else") c))
(define :id (Tt "id"))
(define :var (Tt "var"))
(define :nvar (Tt "nvar"))
(define :bomb (Tt "bomb"))
(define :xnew (Tt "xnew"))
(define :p-ann (Tt "p-ann"))
(define :power-ann (Tt "power-ann"))
(define :power (Tt "power"))
(define $u* (UTt "*"))
(define $uop (UTt "op"))
(define :e_1 (_ :e $1))
(define :e_2 (_ :e $2))
(define :e_3 (_ :e $3))
(define :e_n (_ :e $n))
(define :te_1 (_ :te $1))
(define :te_2 (_ :te $2))
(define :te_3 (_ :te $3))
(define :te_i (_ :te $i))
(define :te_n (_ :te $n))
(define :te^ (^ :te $prime))
(define :te_bot (_ :te (: $t $bottom)))
(define :x_new (_ :x (It "new")))
(define $rho_s^ (_^ $rho $s $prime))
(define $rho_d^ (_^ $rho $d $prime))
(define $t^^ (^ $t (Mo "&Prime;")))
(define $alpha^^ (^ $alpha (Mo "&Prime;")))
(define $C^^ (^ $C (Mo "&Prime;")))
(define $C_nf (_ $C (It "nf")))
(define $C_tau (_ $C $tau))
(define (Ctau e) (app $C_tau e))
(define (Map x v) (&\|-> x v))
(define (Maps . x*) (bra0 (apply &cm x*)))
(define (Upd s x v) (: s (bra0 (Map x v))))
(define (Rel te . x*) (apply appl $sR te x*))
(define (R0 te t) (Rel te $rho_s $rho_d $rho t))
(define (R1 te t) (Rel te $rho_s^ $rho_d $rho^ t))
(define (Ty te t) (&: te t))
(define (Jd env te t) (: env $vdash (Ty te t)))
(define $and (Mtext "&nbsp;且&nbsp;"))
;inference rules with narrower gaps between premises
(define (Infer . j*)
  (define-values (p* c) (split-at-right j* 1))
  (Rule #f (apply split4 p*) (car c)))
;constraints
(define $<=b (_ $<= $b))
(define $<=f (_ $<= $f))
(define $<b (_ $< $b))
(define $<f (_ $< $f))
(define $dep (Mo "&#8883;"))
(define-infix*
  (&<=b $<=b)
  (&<=f $<=f)
  (&dep $dep))
(define (al x) (_ $alpha x))
(define (alb x) (_ (Mover $alpha (Mo "&macr;")) x))
(define $a_x (al $x))
(define $a_e (al $e))
(define $a_e1 (al (_ $e $1)))
(define $a_e2 (al (_ $e $2)))
(define $a_e3 (al (_ $e $3)))
(define $b_e (alb $e))
(define $b_e1 (alb (_ $e $1)))
(define $b_e2 (alb (_ $e $2)))
(define $b_e3 (alb (_ $e $3)))
(define (Set . x*) (cur0 (apply &cm x*)))
(define (C+ . x*) (&union $C (apply Set x*)))
(define (=>V V) (Mover $rArr V))
(define (=>+ V) (^ (Mover $rArr V) (Mo "+")))
(define (Red a b) (: a $rArr b))
(define (RedV a V b) (: a (=>V V) b))
(define (Red+ a V b) (: a (=>+ V) b))
;tables
(define (Nt s) (ang0 (Mtext s)))
(define $bar (Mo "|"))
(define gram-attr* '((columnspacing "0.8em 0.8em 2em")))
(define (Grammar . row*)
  (apply Tab #:attr* gram-attr* "right center left left" row*))
(define (Eqs . row*)
  (apply Tab #:attr* '((columnspacing "0.4em 0.4em")) "left center left"
         (map (lambda (r) (list (car r) $= (cadr r))) row*)))
(define (Steps . row*)
  (apply Tab #:attr* '((columnspacing "0.6em")) "center left" row*))
(define (OlA . li*) (keyword-apply Ol '(#:attr*) '(((type "a"))) li*))
(define (HTab . row*)
  (apply Tab #:attr* '((columnspacing "2em") (rowspacing "0.6em") (rowlines "solid none"))
         "center center" row*))
(define :power-code "(fix λp.λn'.λx'.
   if (= n' 0)
   then 1
   else (* x' (p (- n' 1) x'))) n x")
(define (Side0 s) (Mtext s "&nbsp;"))
(define $t1..tnS (&-> $t_1 $..h $t_n $S))
(define $t1..tnD (&-> $t_1 $..h $t_n $D))
(define (All-i Rl)
  (: $forall :te_1 $cm $..h $cm :te_n $:
     (par0 (: $forall :i $in (bra0 (Mtext "1..n")) $: (Jd $tau :te_i $t_i) $and Rl))))
(define jgs_p7
  (list
   (PartH "III" "更强语言的部分求值")
   (Ch "8" "lambda演算的部分求值")
   (P "本章描述lambda演算 (" (SecRef "3.2") ") 的部分求值, 其中lambda演算扩充了一个显式的不动点算子. "
      "这里使用的技术不同于" (SecRef "4") "和" (SecRef "5") "所使用的, 因为它们并非基于对" (Em "命名的")
      "程序点的特化. 该算法本质上让一些算子 (应用, lambda等) 保持原样, 而像标准求值那样归约其他算子. "
      "这个简单的方案能够处理严重依赖高阶设施的程序. 对于绑定时间分析的要求经由一个类型系统表述, "
      "并且我们概述了一种经由约束求解的高效绑定时间分析. 我们还证明了这个部分求值器的正确性.")
   (Hd "历史与近期发展")
   (P "可自应用的部分求值于1984年首次对于一个简单的一阶函数式语言实现. 这个充满希望的结果并没有立即扩展到高阶语言, "
      "原因在于, 给定不完全的输入数据, 特化器实际上会追踪所有可能的程序控制流路径, 并计算尽可能多的静态值. "
      "这看起来很难做到, 因为对于将函数作为数据值操纵的程序进行流分析并不平凡.")
   (P "1989年, Bondorf (当时在Dortmund) 以及Gomard和Jones (Copenhagen) 独立地取得了突破. 后者被称为" (Em "Lambdamix")
      ", 是本章的主题, 其在概念上更简单, 由理论推动, 并且已被证明是正确的. Bondorf的工作则更加面向实用, "
      "导致了现在广泛分发的系统Similix, 是" (SecRef "10") "的主题.")
   (P "和前面各章的部分求值器一样, Lambdamix将程序的具体句法表示为常量 (事实上使用的是Lisp的S-表达式, 尽管这并非必要). "
      "在没有常量的经典" (Em "纯") "lambda演算中部分求值是否有意义且可能, 这个自然的问题最近得到了肯定的回答.")
   (P "简而言之: Mogensen为纯lambda演算设计了一个相当高效的自解释器, 其使用" (Q "高阶抽象句法")
      "将lambda表达式编码为规范形式的lambda表达式. 这些表达式解释起来并不困难, 甚至特化起来也不困难, "
      "尽管人类要破译它们相当费劲. 这些想法后来被扩展, 从而给出了同一语言的一个可自应用的部分求值器, "
      "其本质上使用了本章将要看到的双层类型系统. 这个部分求值器得到了实现, 自应用给出了通常的加速, "
      "并且此后Wand使用" (Q "逻辑关系") "技术证明了它的正确性 " (Cites 191 279) ".")
   (Sec "8.1" "lambda演算与自解释")
   (P "这里使用经典的lambda演算 (扩展以常量, 条件和一个不动点算子) 是为了简单, 也是为了允许比更大更实用的语言所可能的更为完整的处理.")
   (P "一个lambda演算程序是一个" (Em "表达式") :e ", 连带着一个初始" (Em "环境") $rho
      ", 其是一个从标识符到值的函数. 程序通过其自由变量获取输入. 以下给出的表达式句法与" (SecRef "3.2")
      "中的句法的不同之处在于, 我们引入了一个显式的不动点算子."
      (MB (Grammar
           (list (Nt "Lam") $::= (Nt "Constant") (Txt "常量"))
           (list "" $bar (Nt "Var") (Txt "变量"))
           (list "" $bar (Lam (Nt "Var") (Nt "Lam")) (Txt "抽象"))
           (list "" $bar (Ap (Nt "Lam") (Nt "Lam")) (Txt "应用"))
           (list "" $bar (Ap :fix (Nt "Lam")) (Txt "不动点算子"))
           (list "" $bar (If (Nt "Lam") (Nt "Lam") (Nt "Lam")) (Txt "条件"))
           (list "" $bar (Ap (Nt "Op") (Nt "Lam") $..h (Nt "Lam")) (Txt "基本应用"))
           (list (Nt "Var") $::= (Txt "任意标识符") "")))
      "相关的基本函数的例子包括" (Code "=") ", " (Code "*") ", " (Code "cons") "等. 不动点算子" (Code "fix")
      "计算其参数的最小不动点, 并被用来定义递归函数. 例如, 一个计算" (^ $x $n) "的程序可以由"
      (CodeB :power-code)
      "定义. 注意到" (Code "fix λf.e") "等价于Scheme构造" (Code "(rec f e)") "和" (Code "(letrec ((f e)) f)")
      ". 为什么要引入一个显式的不动点算子, 而不是使用写成lambda表达式的Y组合子 (" (SecRef "3.2.6")
      ") 来表达递归呢? 这是因为显式的" (Code "fix") "允许更简单的绑定时间分析.")
   (P "作为迈向部分求值的第一步, 我们在" (FigRef "8.1") "中展示lambda演算的一个自解释器. 以下我们解释"
      (FigRef "8.1") "和本章余下部分所使用的记号.")
   ((Fig "8.1" "lambda演算的自解释器.")
    (P "值domain")
    (MB (Eqs
         (list (&: $v $Val) (&+ $Const $Funval))
         (list $Funval (&-> $Val $Val))
         (list (&: $rho $Env) (&-> $Var $Val))))
    (MB (&: $sE (&-> $Expression $Env $Val)))
    (MB (Eqs
         (list (SE :c $rho) (Up (SV :c) $Const))
         (list (SE :var $rho) (app $rho :var))
         (list (SE (Lam :var :e) $rho)
               (Up (par0 (: $lambda $value $tdot (par0 (SE :e (Upd $rho :var $value))))) $Funval))
         (list (SE (Ap :e_1 :e_2) $rho)
               (Ap (par0 (Dn (SE :e_1 $rho) $Funval)) (@SE :e_2 $rho)))
         (list (SE (Ap :fix :e) $rho) (Ap $fix (par0 (Dn (SE :e $rho) $Funval))))
         (list (SE (If :e_1 :e_2 :e_3) $rho)
               (: (par0 (Dn (SE :e_1 $rho) $Const)) $-> (&cm (SE :e_2 $rho) (SE :e_3 $rho))))
         (list (SE (Ap :op :e_1 $..h :e_n) $rho)
               (Up (par0 (Ap (SO :op) (par0 (Dn (SE :e_1 $rho) $Const)) $..h
                             (par0 (Dn (SE :e_n $rho) $Const))))
                   $Const))))
    (P "{译注: 原文最后一条规则的左边漏掉了环境" $rho ".}"))
   (Hd "记号")
   (P $Const "是一个" (Q "平坦的") "常量domain, 其足够大, 以包含lambda表达式的具体句法表示 (作为" (Code "mix")
      "的输入和输出) 以及用于条件的布尔值. 和前面各章 (以及我们的实现) 一样, 一个合适的选择是Lisp的S-表达式的集合. "
      "此外, 我们假定有足够的基本函数来测试相等性, 以及组合和分解抽象句法.")
   (P "domain " $Const "和" $Funval "的分离和写作" (&= $Val (&+ $Const $Funval)) ". 给定一个元素" (&in $b $Const) ", "
      (: $v $= (Up $b $Const) $in $Val) "被标记为来源于" $Const ". 在SML或Miranda中, 这会写成"
      (&= $v (Ap $Const $b)) ". 我们引入了记号" $up ", 以与" (Dn $v $Const) "对称. 后者剥去标签, 如果" $v
      "被标记为来源于" $Const ", 则产生" $Const "中的一个元素. 如果" $v "带有任何其他标签, 那么" (Dn $v $Const)
      "产生一个错误.")
   (P "我们假定所有操作对于错误值都是严格的, 但省略细节. domain " (&= $Funval (&-> $Val $Val)) "包含从" $Val "到" $Val
      "的部分函数. 函数" $V:script "计算一个 (" $Exp "中的) 常量表达式的 (" $Const "中的) 值. 函数" $O:script
      "将名字关联到基本函数. 和" (SecRef "2.1") "一样, 记号" (Upd $rho :var $value) "是"
      (Lam :x (If (par0 (: :x (Tt "=") :var)) $value (par0 (Ap $rho :x))))
      "的简记, 用来更新环境. 表达式" (: $v_1 $-> (&cm $v_2 $v_3)) "当" $v_1 "等于" (It "true") "时具有值" $v_2 ", 当" $v_1
      "等于" (It "false") "时具有值" $v_3 ", 否则为错误值.")
   (P "既然我们既将lambda演算用作对象层次的编程语言, 又将其用作元语言, 为了清晰起见我们在记号上区分二者. "
      "对象层次的lambda表达式以" (Code "打字机") "字体书写: " (Ap :e :e) ", " (Lam :var :e) ", " (Ap :fix :e)
      "等, 而元语言则以" (Em "斜体") "书写: " (Ap $e $e) ", " (Lam (It "var") $e) ", " (Ap $fix $e) "等.")
   (Hd "自解释器")
   (P "这个自解释器的结构与" (SecRef "3.3.1") "中给出的以ML编写的lambda演算解释器并无多大不同. 一阶结构在两处被函数替代:"
      (Ul
       (Li "环境由一个从变量到值的" (Em "函数") "实现. 因此, 查找一个变量" :var "的值相当于应用环境" $rho
           ". 这替代了前面各章的解释器中所见的平行的名字列表和值列表.")
       (Li "抽象" (Lam :var :e) "的值是一个" (Em "函数") ", 当其应用于一个参数值时, 在将" :var
           "绑定到该值的扩展环境中求值" :e ". 应用" (Ap :e_1 :e_2) "的值通过将" :e_1 "的值 (其必须是一个函数) 应用于"
           :e_2 "的值得到. 这个机制替代了显式闭包的使用.")))
   (P "应该清楚的是, 尽管大量使用了句法糖, " (FigRef "8.1") "的确定义了一个自解释器, 因为函数" $sE
      "可以轻易地变换为一个lambda表达式: "
      (Ap :fix (Lam $sE (Lam :e (Lam $rho (Ap :if $..h))))) ".")
   (Sec "8.2" "使用双层lambda演算的部分求值")
   (P "和前面各章一样, 我们将部分求值的任务分为两个阶段: " (Em "首先") "我们应用绑定时间分析, 其产生一个适当注解的程序, "
      (Em "然后") "归约静态的部分, 盲目地服从注解. 一个注解程序是一个双层lambda表达式. 双层lambda演算对于以下每个构造都有两个不同的版本: "
      "应用, 抽象, 条件, 不动点, 以及基本函数应用. 一个版本是" (Em "动态的") ", 另一个是" (Em "静态的")
      ". 静态算子是标准lambda演算的那些算子: " :if ", " :fix ", " $lambda "等, 而动态算子带有下划线: "
      (UTt "if") ", " (UTt "fix") ", " $ulam ", " $u@ ". (" $u@ "表示一个动态应用.) 双层表达式的抽象句法由"
      (FigRef "8.2") "给出.")
   (P "直觉上, 部分求值器对待所有静态算子" $lambda ", " (Tt "@") ", " $..h "就如自解释器对待它们一样. 求值一个动态算子 ("
      $ulam ", " $u@ ", " $..h ") 的结果是产生一段在运行时执行的" (Em "代码") -- "一个常量, "
      "即一个剩余的单层lambda表达式的具体句法表示, 其可能带有自由变量.")
   (P "算子" (Code "lift") "也构建代码" -- "一个与" (Code "lift") "的参数具有相同值的常量表达式. 算子" (Code "lift")
      "应用于动态表达式的静态子表达式.")
   (P "一个双层" (Em "程序") "是一个双层表达式" :te "连带着一个初始环境" $rho_s ", 其将" :te
      "的自由变量映射到常量, 函数, 或者代码片段. 我们将假定自由动态变量被映射到互异的新变量名. 于是"
      $sT "规则 (" (FigRef "8.3") ") 确保这些新变量成为剩余程序的自由变量.")
   ((Fig "8.2" "双层lambda演算的句法.")
    (MB (let ([L (Nt "2Lam")] [V (Nt "Var")] [O (Nt "Op")])
          (Grammar
           (list L $::= (Nt "Constant") (Txt "常量"))
           (list "" $bar V (Txt "变量"))
           (list "" $bar (Ap :lift L) (Txt "提升"))
           (list "" $bar (Lam V L) (Txt "抽象"))
           (list "" $bar (Ap L L) (Txt "应用"))
           (list "" $bar (Ap :fix L) (Txt "不动点"))
           (list "" $bar (If L L L) (Txt "条件"))
           (list "" $bar (Ap O L $..h L) (Txt "基本应用"))
           (list "" $bar (ULam V L) (Txt "动态抽象"))
           (list "" $bar (UAt L L) (Txt "动态应用"))
           (list "" $bar (Ap (UTt "fix") L) (Txt "动态不动点"))
           (list "" $bar (UIf L L L) (Txt "动态条件"))
           (list "" $bar (Ap (Uline O) L $..h L) (Txt "动态基本应用"))))))
   (P "由" $ulam "绑定的变量也会 (最终) 在剩余程序中生成新鲜变量名, 而由" $lambda
      "绑定的变量在特化时可以绑定到所有种类的值: 常量, 函数, 或者代码片段.")
   (P "动态应用的" $sT "规则是"
      (MB (&= (ST (UAt :te_1 :te_2) $rho)
              (Up (appl (Build "@") (Dn (ST :te_1 $rho) $Code) (Dn (ST :te_2 $rho) $Code)) $Code)) ".")
      "递归调用" (ST :te_1 $rho) "和" (ST :te_2 $rho) "产生剩余的算子和算元表达式的代码, 而函数" (Build "@")
      "将其" (Q "粘合") "在一起以形成一个出现在剩余程序中的应用 (具体来说, 一个具有形式"
      (par0 (Ap (^ :te_1 $prime) (^ :te_2 $prime))) "的表达式). 所有的" (Build "") "函数都是严格的.")
   (P "投影 (" (: $dn $Code) ") 检查算子和算元都归约为代码片段, 以避免将特化时的操作 (例如布尔测试) 应用于剩余程序片段. "
      "最后, 新组合成的表达式被标记 (" (: $up $Code) ") 为一段代码.")
   (P "变量的" $sT "规则是"
      (MB (&= (ST :var $rho) (app $rho :var)) ".")
      "环境" $rho "应该持有所有变量的值, 而不管它们是预定义的常量, 函数, 还是代码片段. 在静态" $lambda
      "的规则中, 环境以通常的方式更新; 而在" $ulam
      "的规则中, 形式参数被绑定到一个尚未使用的变量名, 我们假定需要时总有这样的变量名可用:"
      (MB (Eqs
           (list (ST (ULam :var :te) $rho)
                 (Lines (: (Side0 "let") (&= :nvar (app $newname :var)))
                        (: (Side0 "in")
                           (Up (appl $build-lam :nvar (Dn (ST :te (Upd $rho :var :nvar)) $Code)) $Code)))))))
   ((Fig "8.3" "双层lambda演算的解释器.")
    (P "双层值domain")
    (MB (Eqs
         (list $2Val (&+ $Const $2Funval $Code))
         (list $2Funval (&-> $2Val $2Val))
         (list $Code $Expression)
         (list $2Env (&-> $Var $2Val))))
    (MB (&: $sT (&-> $2Expression $2Env $2Val)))
    (MB (Eqs
         (list (ST :c $rho) (Up (SV :c) $Const))
         (list (ST :var $rho) (app $rho :var))
         (list (ST (Ap :lift :te) $rho)
               (Up (app (Build "const") (Dn (ST :te $rho) $Const)) $Code))
         (list (ST (Lam :var :te) $rho)
               (Up (par0 (: $lambda $value $tdot (par0 (ST :te (Upd $rho :var $value))))) $2Funval))
         (list (ST (Ap :te_1 :te_2) $rho)
               (Ap (Dn (ST :te_1 $rho) $2Funval) (@ST :te_2 $rho)))
         (list (ST (Ap :fix :te) $rho) (Ap $fix (par0 (Dn (ST :te $rho) $2Funval))))
         (list (ST (If :te_1 :te_2 :te_3) $rho)
               (: (Dn (ST :te_1 $rho) $Const) $-> (&cm (ST :te_2 $rho) (ST :te_3 $rho))))
         (list (ST (Ap :op :te_1 $..h :te_n) $rho)
               (Up (par0 (Ap (SO :op) (par0 (Dn (ST :te_1 $rho) $Const)) $..h
                             (par0 (Dn (ST :te_n $rho) $Const))))
                   $Const))
         (list (ST (ULam :var :te) $rho)
               (Lines (: (Side0 "let") (&= :nvar (app $newname :var)))
                      (: (Side0 "in")
                         (Up (appl $build-lam :nvar (Dn (ST :te (Upd $rho :var :nvar)) $Code)) $Code))))
         (list (ST (UAt :te_1 :te_2) $rho)
               (Up (appl (Build "@") (Dn (ST :te_1 $rho) $Code) (Dn (ST :te_2 $rho) $Code)) $Code))
         (list (ST (Ap (UTt "fix") :te) $rho)
               (Up (app (Build "fix") (Dn (ST :te $rho) $Code)) $Code))
         (list (ST (UIf :te_1 :te_2 :te_3) $rho)
               (Up (appl (Build "if") (Dn (ST :te_1 $rho) $Code) (Dn (ST :te_2 $rho) $Code)
                         (Dn (ST :te_3 $rho) $Code))
                   $Code))
         (list (ST (Ap $uop :te_1 $..h :te_n) $rho)
               (Up (app (Build "op")
                        (Ap (par0 (Dn (ST :te_1 $rho) $Code)) $..h (par0 (Dn (ST :te_n $rho) $Code))))
                   $Code))))
    (P "{译注: 原文两条关于" :op "的规则中" :te_i "写作" (_ :e $i) ", 动态版本的左边还漏掉了环境" $rho
       ", 动态条件规则的第一个参数之后漏掉了逗号.}"))
   (P "于是, " :te "中" :var "的每个出现都将在" (Upd $rho :var :nvar) "中查找, 导致" :var "被新鲜变量" :nvar
      "替换. 既然" (ULam :var :te) "可能会被复制, 从而成为剩余程序中诸多" $lambda "抽象的" (Q "父亲")
      ", 这种重命名对于避免剩余程序中的名字混淆是必要的. 任何自由动态变量都必须在初始静态环境" $rho_s
      "中绑定到其新名字. 新变量名的生成依赖于对一个全局状态 (一个名字计数器) 的副作用. 原则上这可以通过给" $sT
      "增加一个额外的参数来避免, 但为了记号上的简单, 我们使用了一种不那么形式化的解决方案.")
   (P "双层lambda演算程序的赋值函数由" (FigRef "8.3") "给出. 这些规则包含以" $up "和" $dn "进行的显式的标记和去标记; "
      (SecRef "8.3") "将讨论避免执行它们的充分条件.")
   ((Example "8.1")
    "再次考虑幂程序:"
    (CodeB :power-code)
    "并设" (Code "n") "已知而" (Code "x") "未知. 一个适当注解的幂程序" (Code "power-ann") "会是:"
    (CodeB "(fix λp.λn'.λx'.
   if (= n' 0)
   then (lift 1)
   else (" (U "*") " x' (p (- n' 1) x'))) n x")
    "在环境" (&= $rho_s (Maps (Map :n (Up $2 $Const)) (Map :x (Up :xnew $Code)))) "中部分求值" (Code "power")
    " (即双层求值" (Code "power-ann") ") 产生:"
    (MB (Steps
         (list "" (ST :power-ann $rho_s))
         (list $= (ST (Ap (par0 (Ap :fix (Lam :p (Lam (Tt "n'") (Lam (Tt "x'") (Ap :if $..h)))))) :n :x) $rho_s))
         (list $= (Ap (Tt "*") :xnew (par0 (Ap (Tt "*") :xnew :1))))))
    (P "在幂程序这个例子中, 相当清楚的是, 对于所有" $d2 ", " (&= $rho (Maps (Map :n $2) (Map :x $d2))) ", "
       (&= $rho_s (Maps (Map :n $2) (Map :x :xnew))) ", " (&= $rho_d (Maps (Map :xnew $d2)))
       " (为简短起见省略注入), 成立"
       (MB (&= (SE :power $rho) (SE (ST :power-ann $rho_s) $rho_d)) ".")
       "这是lambda演算的mix方程 (见" (SecRef "4.2.2") "). " (SecRef "8.8")
       "包含双层求值的一个一般的正确性定理."))
   (Sec "8.3" "注解的同余性和一致性")
   (P (FigRef "8.3") "的语义规则显式地检查子表达式的值处于值domain的恰当的被加项之中, 这和动态类型语言的一个进行类型检查的解释器所做的一样. "
      "即时的类型检查显然是必要的, 以防止部分求值自身在一个注解不良的程序上犯类型错误.")
   (P "出于实用的原因, 即时地进行类型检查不是很令人满意. mix理应是一个通用且自动的程序生成工具, "
      "出于显然的原因, 人们希望自动生成的编译器不可能带着一条错误消息崩溃.")
   (P "注意到原则上有可能" -- "但是在实践中低效得不可接受" --
      "通过将主体程序中的所有算子都注解为动态来避免部分求值时的错误. 这会将所有值都置于代码被加项之中, 因而所有类型检查都会成功; "
      "但是剩余程序将总是同构于源程序, 故其根本不会得到优化.")
   (P "本节的目标在于开发一种更高效的策略, 在特化开始之前就确保部分求值器" (Em "不能") "犯类型错误. 我们在"
      (SecRef "4") "和" (SecRef "5") "中见过这种策略. 现在的主要区别在于, 在高阶语言中, 同余性" (Em "是什么")
      "以及" (Em "如何") "确保它就不那么显然了.")
   ((Fig "8.4" "检查良注解性的类型规则.")
    (MB (let ([X (Upd $tau :x $t_2)] [XD (Upd $tau :x $D)] [L (lambda (s) (Txt (string-append "(" s ")")))])
          (Tab #:attr* '((columnspacing "4em") (rowspacing "1.2em")) "left center"
               (list (L "Const") (Jd $tau :c $S))
               (list (L "Var") (Jd (Upd $tau :x $t) :x $t))
               (list (L "Lift") (Infer (Jd $tau :te $S) (Jd $tau (Ap :lift :te) $D)))
               (list (L "Abstr") (Infer (Jd X :te $t_1) (Jd $tau (Lam :x :te) (&-> $t_2 $t_1))))
               (list (L "Apply") (Infer (Jd $tau :te_1 (&-> $t_2 $t_1)) (Jd $tau :te_2 $t_2)
                                       (Jd $tau (Ap :te_1 :te_2) $t_1)))
               (list (L "Fix") (Infer (Jd $tau :te (&-> (par0 (&-> $t_1 $t_2)) (par0 (&-> $t_1 $t_2))))
                                     (Jd $tau (Ap :fix :te) (&-> $t_1 $t_2))))
               (list (L "If") (Infer (Jd $tau :te_1 $S) (Jd $tau :te_2 $t) (Jd $tau :te_3 $t)
                                    (Jd $tau (If :te_1 :te_2 :te_3) $t)))
               (list (L "Op") (Infer (Jd $tau :te_1 $S) $..h (Jd $tau :te_n $S)
                                    (Jd $tau (Ap :op :te_1 $..h :te_n) $S)))
               (list (L "Abstr-dyn") (Infer (Jd XD :te $D) (Jd $tau (ULam :x :te) $D)))
               (list (L "Apply-dyn") (Infer (Jd $tau :te_1 $D) (Jd $tau :te_2 $D)
                                           (Jd $tau (UAt :te_1 :te_2) $D)))
               (list (L "Fix-dyn") (Infer (Jd $tau :te $D) (Jd $tau (Ap (UTt "fix") :te) $D)))
               (list (L "If-dyn") (Infer (Jd $tau :te_1 $D) (Jd $tau :te_2 $D) (Jd $tau :te_3 $D)
                                        (Jd $tau (UIf :te_1 :te_2 :te_3) $D)))
               (list (L "Op-dyn") (Infer (Jd $tau :te_1 $D) $..h (Jd $tau :te_n $D)
                                        (Jd $tau (Ap $uop :te_1 $..h :te_n) $D)))))))
   (SSec "8.3.1" "良注解的表达式")
   (P "排除类型检查错误的一种简单而传统的方式是设计一个类型系统. 在有类型的函数式语言中, 诸如算法W这样的类型推断算法在程序执行之前检查程序是良类型的 "
      (Cites 184) ". 如果是这样的话, 那么运行时就不需要被加项标签或检查. 类型检查已被理解得相当透彻, "
      "可以用来得到绑定时间分析所要解决的问题的一种漂亮的表述 " (Cites 104 202) ".")
   (P "我们在" (SecRef "5.7") "中看到类型规则可以用来检查良注解性, 现在我们将类似的推理应用于lambda演算.")
   ((Definition "8.1")
    (Em "双层类型") $t "如下, 其中" $alpha "取遍类型变量:"
    (MB $t $::= (split1 $alpha $bar $S $bar $D $bar (&-> $t $t)) ".")
    "一个" (Em "类型环境") $tau "是一个从程序变量到类型的映射.")
   ((Definition "8.2")
    "令" $tau "是一个将双层表达式" :te "的自由变量映射到其类型的类型环境. 那么" :te "是" (Em "良注解的")
    ", 如果对于某个类型" $t ", " (Jd $tau :te $t) "可由" (FigRef "8.4") "中的推理规则推导出来.")
   (P "例如, " (ERef "例子" "8.1") "的双层表达式" (Code "power-ann") "在类型环境"
      (&= $tau (Maps (Map :n $S) (Map :x $D))) "中是良注解的. 整个表达式具有类型" $D ", 而部分"
      (Code "(fix λp ...)") "具有类型" (&-> $S $D $D) ". {译注: 原文此处写作" (Code "(fix p ...)") ", 漏掉了" $lambda ".}")
   (P "我们的lambda演算基本上是无类型的, 但是良注解性确保了所有在部分求值时求值的程序部分都将是良类型的, 因而保证特化不犯类型错误. "
      "然而, 良注解性这一判准对于双层表达式的运行时部分是完全宽容的. 因此, 一个没有静态算子的lambda表达式平凡地是良类型的" --
      (Em "在部分求值时") ".")
   (P "类型为" $S "的双层表达式 (完全地) 求值为" (Em "一阶") "常量, 而类型为" (&-> $t_1 $t_2)
      "的表达式求值为一个" (Em "仅在部分求值时") "可应用的函数. 一个类型为" $D "的双层表达式" :te "由" $sT
      "得到的值是一个单层表达式" :e ". 对于部分求值, 我们只对具有类型" $D "的完全注解的程序" :p-ann
      "感兴趣. 在那种情况下, " (ST :p-ann $rho_s) " (如果有定义) 将是一段代码, 即剩余程序.")
   (P "在我们的上下文中, 关于良类型程序没有错误的结果可以表述如下. 证明省略, 因为这个结果是众所周知的.")
   ((Definition "8.3")
    "令" $t "是一个双层类型, " $v "是一个双层值. 我们说" $t (Em "适合") $v ", 当且仅当以下之一成立:"
    (Ol (Li (&= $t $S) "且" (&= $v (Up $ct $Const)) ", 对于某个" (&in $ct $Const) ".")
        (Li (&= $t $D) "且" (&= $v (Up $cd $Code)) ", 对于某个" (&in $cd $Code) ".")
        (Li (OlA (Li (&= $t (&-> $t_1 $t_2)) ", " (&= $v (Up $f $2Funval)) ", 对于某个" (&in $f $2Funval) ", 并且")
                 (Li (: $forall (&in $v $2Val)) ": " $t_1 "适合" $v "推出" $t_2 "适合" (app $f $v) "."))))
    "一个类型环境" $tau "适合一个环境" $rho ", 如果对于所有被" $rho "绑定的变量" :x ", " (app $tau :x) "适合"
    (app $rho :x) ".")
   (P "以下是一个标准结果 " (Cites 184) " 的非标准应用.")
   ((Proposition "8.1")
    "(" (Q "良注解的程序不会出错") ") 如果" (Jd $tau :te $t) "且" $tau "适合" $rho_s ", 那么" (ST :te $rho_s)
    "不会产生投影错误.")
   (P "当然, 除了犯类型错误之外, " $sT "还可以其他方式" (Q "出错") ". 归约可能会无限进行 (因而" (ST :p-ann $rho_s)
      "没有定义), 或者剩余代码可能会重复. 我们不会在这里讨论这些问题.")
   (Sec "8.4" "绑定时间分析")
   ((Definition "8.4")
    (Em "注解遗忘函数") (&: $phi (&-> $2Exp $Exp)) "应用于一个双层表达式" :te "时, 返回一个单层表达式" :e ", 其与" :te
    "的不同之处仅在于所有的注解 (下划线) 和" (Code "lift") "算子都被移除了.")
   ((Definition "8.5")
    "给定双层表达式" :te "和" :te_1 ", 定义" (&sqsube :te :te_1) "为"
    (Ol (Li (&= (app $phi :te) (app $phi :te_1)))
        (Li :te "中所有带下划线的算子在" :te_1 "中也带有下划线")))
   (P "因此, " $sqsube "是双层表达式集合上的一个预序. 给定一个" $lambda "表达式" :e ", 令" :e "的一个"
      (Em "绑定时间假设") "是一个将" :e "的每个自由变量映射到" $S "或者" $D "的类型环境" $tau ".")
   ((Definition "8.6")
    "给定一个表达式" :e "和一个绑定时间假设" $tau ", " :e "对于" $tau "的一个" (Em "补全") "是一个双层表达式" :te_1
    ", 其满足" (&= (app $phi :te_1) :e) ", 且对于某个类型" $t "有" (Jd $tau :te_1 $t) ". 一个" (Em "极小补全")
    "是一个表达式" :te_2 ", 其是" :e "的一个补全, 并对于" :e "的所有补全" :te_1 "满足" (&sqsube :te_2 :te_1)
    ". {译注: 原文此处写作" (Q :te_2 "是" :te "的一个补全") ", 应为笔误.}")
   (P "极小补全一般并不唯一. 假设" (&= $tau (Maps (Map :y $D))) ", " :e "为" (Code "(λx.x+y) 4") ". 存在两个极小补全, "
      :te_1 "为" (Code "(λx.x" (U "+") "y) (lift 4)") ", " :te_2 "为" (Code "(λx.(lift x)" (U "+") "y) 4")
      ", 它们在部分求值时产生相同的剩余程序. " $sqsube "的定义不区分仅在" (Code "lift")
      "点的选择上有所不同的 (极小) 补全. 如果" (&sqsube :te_1 :te_2) "且" (&sqsube :te_2 :te_1) ", 那么补全" :te_1 "和" :te_2
      "的剩余程序是相同的, 而不同的选择对于部分求值过程本身的效率的影响无关紧要.")
   (P "要求" $tau "是一个绑定时间假设, 这推出所有的自由变量都是一阶的. 这确保了补全的存在性. 注意到一个" $lambda "绑定的变量" :x
      "在补全中可以得到任何类型, 特别是函数类型. 可能的冲突可以通过对迫使" :x "具有函数类型的 (诸) 抽象和 (诸) 应用进行注解来解决.")
   (P $lambda "演算中绑定时间分析的任务可以简要陈述为: 给定一个表达式" :e "和一个绑定时间假设" $tau ", 找到" :e "对于" $tau
      "的一个极小补全. 在" (SecRef "8.6") "中我们以例子表明这可以通过类型推断来完成, 而在" (SecRef "8.7")
      "中我们展示如何以高效得多的方式来完成它.")
   ((Proposition "8.2")
    "给定一个表达式" :e "和一个绑定时间假设" $tau ", 存在" :e "对于" $tau "的 (诸) 极小补全.")
   ((proof) "由" (SecRef "8.7") "中基于约束的绑定时间分析算法的性质得出.")
   (Sec "8.5" "Lambdamix中简单性与能力的权衡")
   (P "一个类型为" (&!= $t $D) "的值只能通过应用一个类型为" (&-> $t $t^)
      "的函数来绑定到一个变量. 这样一个静态执行的应用在部分求值时的结果通过求值函数体得到, 而不管参数或结果的类型是什么. 这与即时展开"
      (Em "所有的") "静态函数调用 (见" (SecRef "5.5") ") 密切对应.")
   (P "Lambdamix并不执行" (Em "命名的") "程序点的特化. 相反, 一个源表达式的多个变体的生成可以作为展开一个" (Code "fix")
      "算子的隐式结果来完成, 因为静态变量在不同的展开中可以绑定到不同的值.")
   (P "防止一个函数调用被展开的唯一方式是将该函数注解为动态的: " $ulam ". 该函数的所有应用因而也都必须注解为动态的. 动态函数"
      (: $ulam $..h) "只能具有动态参数 (" (FigRef "8.4") "). 注意到这个限制在" (SecRef "5")
      "中并不存在, 因为那里特化的是命名的函数. 作为一个例子, 考虑拼接函数" (Code "app") ", 其写成一个lambda表达式:"
      (CodeB "(fix λapp.λxs.λys.
      if   (null? xs)
      then ys
      else (cons (car xs) (app (cdr xs) ys))) xs0 ys0")
      "以" (Code "xs0") "=" (Code "'(a b)") "和动态的" (Code "ys0") "进行部分求值产生"
      (Code "(cons 'a (cons 'b ys0))") ", 这个结果类似于由" (SecRef "5")
      "的Scheme0特化器 (以任何合理的展开策略) 产生的结果. Lambdamix很好地处理了这个例子, 因为对于" (Code "app")
      "的递归调用应该被展开以产生最优的剩余程序. 展开这些调用使得Lambdamix可以利用静态参数" (Code "(cdr xs)") ".")
   (P "现在假设" (Code "xs0") "是动态的, 而" (Code "ys0") "是静态的, 具有值" (Code "'(c d)") ". 当应用于相应的问题时, "
      (SecRef "5") "的技术会产生剩余的Scheme0程序"
      (CodeB "(define (app-cd xs)
  (if (null? xs)
      '(c d)
      (cons (car xs) (app-cd (cdr xs)))))")
      "其中对于" (Code "app-cd") "的递归调用没有被展开. 现在在Lambdamix框架中考虑这个问题. 对于动态的" (Code "xs0")
      ", 拼接程序的一个极小补全是:"
      (CodeB "(fix λapp.λxs.λys.
      " (U "if") "   (" (U "null?") " xs)
      " (U "then") " (lift ys)
      " (U "else") " (" (U "cons") " (" (U "car") " xs) (app (" (U "cdr") " xs) ys))) xs0 ys0")
      "{译注: 原文此处写作" (Q "对于动态的" (Code "ys0")) ", 应为笔误.}")
   (P "注意到即便" (Code "xs0") "和" (Code "xs") "是动态的, 函数" (Code "λxs.λys....")
      "在极小补全中仍然是静态的. Lambdamix将因展开" (Code "app")
      "的递归应用而无限循环. 为了避免无限展开, 递归应用" (Code "(app (" (U "cdr") " xs) ys)")
      "必须注解为动态的, 这又迫使整个表达式" (Code "fix λapp....") "注解为动态的. 这意味着会终止的部分求值做不了任何计算.")
   (P "在这个特定的例子中, 命名函数" (Code "app") "相对于一阶数据" (Code "ys0") "=" (Code "'(c d)")
      "的特化可以由简单的方法得到, 但要得到这类问题的一般解决方案, 我们还必须考虑相对于高阶值 (即函数) 的特化. 我们将在"
      (SecRef "10") "中回到这个问题.")
   (SSec "8.5.1" "Lambdamix的最优性")
   (P "Lambdamix已经在数个从指称性语言定义导出的解释器上进行了测试 " (Cites 106)
      ". 这样的解释器对于程序参数是组合性的, 这意味着当解释器相对于一个具体的源程序特化时, 解释器中的递归调用可以安全地展开. "
      "Lambdamix在满足组合性的解释器上往往表现良好, 并且经常能够将诸如句法分派, 环境查找等解释开销特化掉.")
   (P "一个令人信服的例子: 当" (FigRef "8.1") "的自解释器 (在移除所有标记和去标记操作之后) 相对于一个lambda表达式" :e
      "特化时, 剩余程序是一个表达式" (^ :e $prime) ", 其在忽略变量重命名和基本函数应用的无关紧要的编码的情况下与" :e (Em "相同")
      ". 因此, 就" (SecRef "6") "中的定义而言, Lambdamix几乎是最优的. (一个小的差异: 调用"
      (par0 (Ap (Tt "+") :e_1 :e_2)) "被变换为" (par0 (Ap (Tt "apply") (Tt "'+") :e_1 :e_2))
      ", 等等. 这个问题可以通过将基本函数视为在初始环境中绑定的自由变量来完全消除 " (Cites 106) ", 或者通过一个像"
      (SecRef "11") "中那样的简单的后处理来完全消除.)")
   (Sec "8.6" "使用类型推断的绑定时间分析")
   (P "对于lambda演算的绑定时间分析, 一种直觉上自然的方法是使用多态类型推断的经典算法W的一个变体 " (Cites 106 185 202)
      ". 指导原则是, 一个注解程序的静态部分必须是良类型的. 这自然导致了一个算法, 其试图在给定的类型环境中为给定的程序指派类型.")
   (P "如果成功了, 那么一切都好, 特化可以进行. 如果类型推断失败, 那么导致类型冲突的用户定义函数或基本函数的应用就被变成动态的 "
      "(即添加一条下划线), 然后重复这个过程. 最终, 将添加足够多的下划线, 使得整体是良类型的, 从而适合特化.")
   (P "为简短起见, 我们只给出一个例子, 因为下一节包含一个高效得多的算法. 回忆" (ERef "例子" "8.1") "的幂程序:"
      (CodeB "(fix λp.λn'.λx'.
   if (= n' 0) then 1
   else (* x' (p (- n' 1) x'))) n x")
      "其初始类型环境为" (&= $tau (Maps (Map :n $S) (Map :x $D))) ". 在" (Code "if") "处, 算法W以类型环境"
      (MB (Maps (Map :p (par0 (&-> $S $D $alpha))) (Map (^ :n $prime) $S) (Map (^ :x $prime) $D) (Map :n $S) (Map :x $D)))
      "工作, 其中" $alpha "是一个尚未绑定的类型变量. 因此, 表达式" (Code "(p (- n' 1) x')") "具有类型" $alpha
      ", 这没有问题. 然而, 这导致表达式" (Code "(* x' (p (- n' 1) x'))") "中的一个类型冲突, 因为静态算子" (Code "*")
      "具有类型" (&-> (&c* $S $S) $S) ", 与具有类型" $D "的" (Code "x'") "相冲突.")
   (P "这个问题可以通过将" (Code "*") "改为具有类型" (&-> (&c* $D $D) $D) "的" (Code (U "*")) "来解决. 这迫使"
      (&= $alpha $D) ", 因而" (Code "else") "表达式具有类型" $D ". 剩下的唯一冲突, 即" (Code "1") "具有类型" (&!= $S $D)
      ", 可以轻易地通过将" (Code "1") "改为" (Code "lift 1") "或者为其加下划线来解决. 第一种解决方案导致了"
      (ERef "例子" "8.1") "的注解.")
   (Sec "8.7" "通过求解约束进行BTA")
   (P "在本节中我们将展示lambda演算的绑定时间分析问题的一个优雅而高效的解决方案. 关键的观察在于, 双层表达式是良注解的这一要求可以表述为"
      "各个子表达式的类型上的一个约束的集合. 这些约束可以高效地归约为一个规范形式, 而从其出发极小补全就很容易计算. "
      "这里的描述改编自Fritz Henglein的一篇论文 " (Cites 114) ". 那篇论文还给出了高效的约束归约的细节以及所陈述的命题的证明.")
   (P "补全的定义对于" (Code "lift") "的插入没有施加任何限制 (除了表达式必须是良注解的这一显然的要求). 为了简化阐述, 我们暂且假定"
      (Em "不") "允许" (Code "lift") ". 一旦处理了基本概念, 我们就呈现考虑" (Code "lift") "插入所需要的修改 ("
      (SecRef "8.7.3") ").")
   (SSec "8.7.1" "组合静态和动态的类型规则")
   (P "考虑" $lambda "和" $ulam "的类型规则:"
      (MB (Tab #:attr* '((columnspacing "2em") (rowspacing "1em")) "left center"
               (list (Txt "(Abstr)")
                     (Infer (Jd (Upd $tau :x $t_2) :te $t_1) (Jd $tau (Lam :x :te) (&-> $t_2 $t_1))))
               (list (Txt "(Abstr-dyn)")
                     (Infer (Jd (Upd $tau :x $D) :te $D) (Jd $tau (ULam :x :te) $D)))))
      "将这些规则与一个组合规则相比较, 我们称其为Abstr-comb:"
      (MB (split4 (Txt "(Abstr-comb)")
                    (Infer (Jd (Upd $tau :x $t_2) :e $t_1)
                          (par0 (&disj (&= (par0 (&-> $t_2 $t_1)) $t) (&= $t $t_1 $t_2 $D)))
                          (Jd $tau (Lam :x :e) $t)))))
   (P "规则(Abstr-comb)的一次应用恰好对应于(Abstr)或者(Abstr-dyn)的一次应用, 取决于"
      (par0 (&disj (&= (&-> $t_2 $t_1) $t) (&= $t $t_1 $t_2 $D)))
      "中的哪些析取支成立. 通过为其他具有静态和动态版本的算子制作组合规则, 我们得到了一个类型系统TypeComb, 其中一个表达式" :e
      "可类型化当且仅当" :e "具有补全. 给定" :e "的所有子表达式在TypeComb中的类型, 我们立即就有了" :e
      "的相应补全. 例如, 如果一个形式为" (Lam :x :e_1) "的子表达式具有类型" $D ", 那么在相应的补全中这个lambda将被注解为" $ulam
      ". 我们通过寻找表达式" :e "在TypeComb中的类型指派来寻找" :e "的补全.")
   (SSec "8.7.2" "表达式类型上的约束")
   (P "令" :e "是一个" $lambda "表达式, " $tau "是" :e "的一个绑定时间环境. 我们将一个唯一的类型变量" $a_x "与" :e
      "中出现的每个" $lambda "绑定的变量" :x "相关联, 并将一个唯一的类型变量" $a_e1 "与" :e "中的每个子表达式" :e_1
      "相关联. 我们假定所有" $lambda "绑定的变量都是互异的.")
   (P "作为一个非形式化的例子, 考虑表达式" (Code "(λx.x y) z") "并假定绑定时间环境" (&= $tau (Maps (Map :y $D) (Map :z $D)))
      ". 令" $alpha "是与" (Code "(λx.x y)") "相关联的类型变量. 所有其他表达式必须具有类型" $D ", 但" (&= $alpha $D) "和"
      (&= $alpha (&-> $D $D)) "都会给出正确的类型指派. 相应的补全分别是"
      (Code "(" (U "λ") "x.x " (U "@") " y) " (U "@") " z") "和" (Code "(λx.x " (U "@") " y) z") ".")
   (P "我们的策略是将系统TypeComb的推理规则翻译为与给定的待分析的" :e "的子表达式和绑定变量相关联的类型变量" $alpha
      "上的约束. 下一步是找到满足所有约束的以类型项替换类型变量的最一般的替换. 这个替换刻画了" :e "的所有可能的补全, 而我们在其中选择一个极小补全.")
   (P "我们定义" $<=b "和" $<=f "为类型项上的" (Q "平坦") "偏序, 其仅有的严格不等式是"
      (MB (Tab #:attr* '((columnspacing "0.4em")) "right center left"
               (list $S $<b $D)
               (list (&-> $D $D) $<f $D)))
      "注意到" (&<=> (par0 (&disj (&= (&-> $t_2 $t_1) $t) (&= $t $t_1 $t_2 $D))) (&<=f (&-> $t_2 $t_1) $t)) ".")
   (P "一个" (Em "约束系统") $C "是一个由约束构成的多重集 "
      (Fn "使用" (Em "多重集") "而非" (Em "集合") "导致约束变换规则更简单的表述和更快的实现.")
      ", 约束具有形式"
      (Ul (Li (&<=f (&-> $alpha^ $alpha^^) $alpha) ",")
          (Li (&<=b $beta $alpha) ",")
          (Li (&= $alpha $alpha^) ", 以及")
          (Li (&dep $alpha $alpha^) "."))
      "其中" $alpha ", " $alpha^ ", " $alpha^^ ", " $beta "是类型变量或者类型常量" $S "或" $D ". 一个 (以基类型表达式替换类型变量的) 替换"
      $V "是" $C "的一个" (Em "解") ", 如果满足以下两个条件:"
      (Ol (Li "对于每个形式为左列的约束, " $V "满足右列:"
              (MB (HTab
                   (list (Txt "约束的形式") (Txt $V "满足"))
                   (list (&<=f (&-> $alpha^ $alpha^^) $alpha) (&<=f (app $V (&-> $alpha^ $alpha^^)) (app $V $alpha)))
                   (list (&<=b $beta $alpha) (&<=b (app $V $beta) (app $V $alpha)))
                   (list (&= $alpha $alpha^) (&= (app $V $alpha) (app $V $alpha^)))
                   (list (&dep $alpha $alpha^) (&rArr (&= (app $V $alpha) $D) (&= (app $V $alpha^) $D))))))
          (Li "对于每个不在" $C "中出现的类型变量" $alpha ", 我们有" (&= (app $V $alpha) $alpha) ". "
              (Fn "这个条件保证了, 只要解" $V "和" $V^ "限制在" $C "中出现的变量上时相等, 它们就相等."))))
   (P "我们将" $C "的所有解的集合写作" (app $Sol $C) ".")
   (P "我们归纳定义约束系统" (Ctau :e) "如下."
      (MB (HTab
           (list (Txt :e "的形式") (: (Ctau :e) $=))
           (list (Lam :x :e_1) (&union (Set (&<=f (&-> $a_x $a_e1) $a_e)) (Ctau :e_1)))
           (list (Ap :e_1 :e_2) (&union (Set (&<=f (&-> $a_e2 $a_e) $a_e1)) (Ctau :e_1) (Ctau :e_2)))
           (list (Ap :fix :e_1) (&union (Set (&<=f (&-> $a_e $a_e) $a_e1)) (Ctau :e_1)))
           (list (If :e_1 :e_2 :e_3)
                 (Tab "center"
                      (list (Set (&<=b $S $a_e1) (&= $a_e $a_e2) (&= $a_e $a_e3) (&dep $a_e1 $a_e)))
                      (list (: $union (&union (Ctau :e_1) (Ctau :e_2) (Ctau :e_3))))))
           (list :c (Set (&= $S $a_e)))
           (list (Ap :op :e_1 :e_2)
                 (&union (Set (&<=b $S $a_e1) (&= $a_e1 $a_e2) (&= $a_e2 $a_e)) (Ctau :e_1) (Ctau :e_2)))
           (list (Txt $lambda "绑定的变量" :x) (Set (&= $a_x $a_e)))
           (list (Txt "自由的" :x ", 其中" (&= (app $tau :x) $t)) (Set (&= $t $a_e))))))
   (P "一个" $lambda "表达式" :e "的每个类型推导都唯一地对应于" :e "的句法树的一个" (Em "类型标记") "; 也就是说, 对应于一个从" :e
      "中 (" $lambda "表达式的) 出现到类型表达式的映射. 然而, 以这种方式产生自一个类型推导的类型标记, 同样可以视为从上面与" :e
      "中的出现相关联的典范类型变量到类型表达式的一个映射. 因此, 一个" $lambda "表达式" :e
      "的每个 (隐式) 类型推导通过将其他每个类型变量映射到自身而唯一地决定了这些类型变量上的一个" (Em "替换") ". 通过对" $lambda
      "表达式" :e "的句法进行归纳, 可以证明这样一个替换是约束系统" (Ctau :e) "的一个解, 反之亦然" -- (Ctau :e)
      "的每个解都是由" :e "的一个类型推导决定的替换. 既然" :e "的每个隐式类型推导都对应于" :e "的一个唯一的补全, 我们有以下命题.")
   ((Proposition "8.3")
    "对于每个" $lambda "表达式" :e "以及" :e "的绑定时间假设" $tau ", " :e "的补全和" (Ctau :e) "的解之间存在一一对应.")
   (SSec "8.7.3" "插入提升表达式")
   (P "补全的定义允许任何类型为" $S "的子表达式" :e "被类型为" $D "的" (Ap :lift :e) "替换. 当给定一个未注解的表达式" :e "时, 没有显然的"
      (Em "先验") "方法来决定在何处插入" (Code "lift") "以得到补全. 我们的解决方案是将" (Em "两个") "类型变量" $a_e1 (Em "和") $b_e1
      "与" :e "的每个子表达式" :e_1 "相关联. 和上面一样, " $a_e1 "代表" :e_1 "的" (Q "直接") "类型, 而" $b_e1
      "代表其可能提升之后的类型. 给定一个解" $V ", 这两个变量之间的关系必须是" (&<=b (app $V $a_e1) (app $V $b_e1))
      ", 其中相等意味着" (Q "没有插入" (Code "lift")) ", 而" $<b "表明插入了一个" (Code "lift") ". 以下是" (Ctau :e) "的修订后的定义.")
   (P "可以主张, 在概念上更干净的做法是引入一个单独的约束类别, 比如说" (_ $<= $l) ", 来控制提升的插入, 而不是使用为其他目的引入的" $<=b
      ". 冒着造成不必要的混淆的风险, 我们还是选择使用" $<=b ", 因为它的性质也刻画了提升的插入. 省去单独的" (_ $<= $l) "使得呈现更短."
      (MB (HTab
           (list (Txt :e "的形式") (: (Ctau :e) $=))
           (list (Lam :x :e_1) (&union (Set (&<=f (&-> $a_x $b_e1) $a_e) (&<=b $a_e $b_e)) (Ctau :e_1)))
           (list (Ap :e_1 :e_2)
                 (&union (Set (&<=f (&-> $b_e2 $a_e) $b_e1) (&<=b $a_e $b_e)) (Ctau :e_1) (Ctau :e_2)))
           (list (Ap :fix :e_1) (&union (Set (&<=f (&-> $a_e $a_e) $b_e1) (&<=b $a_e $b_e)) (Ctau :e_1)))
           (list (If :e_1 :e_2 :e_3)
                 (Tab "center"
                      (list (Set (&<=b $S $b_e1) (&= $a_e $b_e2) (&= $a_e $b_e3) (&dep $b_e1 $a_e) (&<=b $a_e $b_e)))
                      (list (: $union (&union (Ctau :e_1) (Ctau :e_2) (Ctau :e_3))))))
           (list :c (Set (&= $S $a_e) (&<=b $a_e $b_e)))
           (list (Ap :op :e_1 :e_2)
                 (Tab "center"
                      (list (Set (&<=b $S $b_e1) (&= $b_e1 $b_e2) (&= $b_e2 $a_e) (&<=b $a_e $b_e)))
                      (list (: $union (&union (Ctau :e_1) (Ctau :e_2))))))
           (list (Txt $lambda "绑定的变量" :x) (Set (&<=b $a_x $b_e)))
           (list (Txt "自由的" :x ", 其中" (&= (app $tau :x) $t)) (Set (&= $t $a_e) (&<=b $a_e $b_e))))))
   (P "注意到一个抽象" (Lam :x :e) "永远不会得到类型" $S ", 因而永远不会被提升. 这一洞察可以对上面生成的约束集合产生一个小小的"
      (Q "优化") ".")
   (SSec "8.7.4" "类型约束的规范化")
   (P "在" (SecRef "8.7.2") "中我们已经看到, 一个" $lambda "表达式" :e "在绑定时间假设" $tau "下的类型推导" --
      "因而其补全" -- "可以由约束系统" (Ctau :e) "的解刻画. 在本节中我们呈现保持这样一个约束系统的解集的变换. "
      "一个相对于这些变换处于规范形式 (即不能再被变换) 的约束系统将具有如下性质: 其直接定义了一个极小解.")
   (P "我们的变换规则定义了一个带标签的归约关系" (RedV $C $V $C^) ", 其中" $C "和" $C^ "是约束系统, 而" $V
      "是一个替换. 如果这个替换是恒等替换, 我们就简单地写" (Red $C $C^) ". 对于替换" $V "和约束系统" $C ", 将" $V "应用于" $C
      "中的所有类型表达式的结果写作" (app $V $C) ". 令" (app $G $C) "是有向图, 其结点是约束系统" $C "中出现的变量, 而边"
      (tu0 $alpha $beta) "被包含当且仅当" $C "中存在一个形式为" (&<=f (&-> $alpha $alpha^) $beta) "或者"
      (&<=f (&-> $alpha^ $alpha) $beta) "的不等式约束. 如果" (app $G $C) "包含一个环, 我们说" $C "是" (Em "有环的")
      "; 否则是" (Em "无环的") ". "
      (Fn "形式为" (&= $alpha $alpha^) "和" (&<=b $alpha $alpha^)
          "的约束不需要在有环性的定义中考虑, 因为我们的变换规则消去所有的等式约束, 而规范形式的约束系统中剩下的" $<=b "不等式约束是无关的.")
      " 变换规则由" (FigRef "8.5") "给出. 前两条不等式约束规则展示了如何消去具有" (Em "相同") "右边的不等式约束: 如果左边具有" (Em "相同的")
      "类型构造子, 那么这些左边在" (Q "归约后的") "系统中被等同 (规则1a); 如果左边具有" (Em "不同的")
      "类型构造子, 那么右边被等同于" $D " (规则1b), 而这些不等式最终由规则1g和1h消去.")
   (P "变换规则的传递闭包定义如下: " (Red+ $C $V $C^) ", 如果" (RedV $C $V $C^) "; "
      (Red+ $C (&compose $V^ $V) $C^) ", 如果对于某个" $C^^ "有" (Red+ $C $V $C^^) "且" (Red+ $C^^ $V^ $C^)
      ", 其中" (&compose $V^ $V) "表示" $V^ "和" $V "的复合. {译注: 原文将中间的约束系统" $C^^ "也写作" $C^ ", 应为笔误.} 我们说" $C
      "是一个" (Em "规范形式的") " (或者" (Em "规范化的") ") 约束系统, 如果不存在" $C^ "使得对于任何" $V "有" (RedV $C $V $C^)
      ". 我们说" $C (Em "具有") "规范形式, 如果存在一个规范形式" $C^ "使得对于某个替换" $V "有" (Red+ $C $V $C^)
      ". 这些变换的正确性由以下命题刻画, 其很容易通过对变换序列的长度进行归纳, 并使用" $<=b ", " $<=f
      "的初等性质对各条规则进行分情况分析来证明.")
   ((Fig "8.5" "约束系统的变换规则.")
    (let ([aa (&-> $alpha $alpha^)] [bb (&-> $beta $beta^)] [tv "是类型变量"])
      (define (Two l r . side) (Li l (Br) $rArr r (apply Span side)))
      (Ol
       (Li "(不等式约束规则)"
           (OlA
            (Two (C+ (&<=f aa $gamma) (&<=f bb $gamma))
                 (C+ (&<=f aa $gamma) (&= $alpha $beta) (&= $alpha^ $beta^)) ", 如果" $gamma tv)
            (Two (C+ (&<=f aa $gamma) (&<=b $S $gamma))
                 (C+ (&<=f aa $gamma) (&<=b $S $gamma) (&= $gamma $D)) ", 如果" $gamma tv)
            (Two (C+ (&<=f aa $beta) (&<=b $beta $beta^))
                 (C+ (&<=f aa $beta) (&= $beta $beta^)))
            (Two (C+ (&<=b $S $alpha) (&<=b $alpha $alpha^))
                 (C+ (&<=b $S $alpha) (&<=b $S $alpha^) (&dep $alpha $alpha^)) ", 如果" $alpha ", " $alpha^ tv)
            (Two (C+ (&<=b $S $alpha^) (&<=b $alpha $alpha^))
                 (C+ (&<=b $S $alpha) (&<=b $S $alpha^) (&dep $alpha $alpha^)) ", 如果" $alpha ", " $alpha^ tv)
            (Li (Red (C+ (&<=b $S $alpha) (&<=b $S $alpha)) (C+ (&<=b $S $alpha))))
            (Li (Red (C+ (&<=f aa $D)) (C+ (&= $alpha $D) (&= $alpha^ $D))))
            (Li (Red (C+ (&<=b $S $D)) $C))
            (Li (Red (C+ (&<=b $S $S)) $C))
            (Li (Red (C+ (&<=b $D $alpha)) (C+ (&= $D $alpha))))
            (Li (Red (C+ (&<=b $alpha $D)) (C+ (&<=b $S $alpha))) ", 如果" $alpha tv)))
       (Li "(等式约束规则)"
           (OlA
            (Li (Red (C+ (&= $alpha $alpha)) $C))
            (Li (RedV (C+ (&= $alpha $alpha^)) $V (app $V $C)) ", 如果" $alpha tv "且" (&= $V (Set (Map $alpha $alpha^))))
            (Li (RedV (C+ (&= $alpha^ $alpha)) $V (app $V $C)) ", 如果" $alpha tv "且" (&= $V (Set (Map $alpha $alpha^))))))
       (Li "(依赖约束规则)"
           (OlA
            (Li (Red (C+ (&dep $alpha $D)) $C))
            (Li (Red (C+ (&dep $S $alpha)) $C))
            (Li (Red (C+ (&dep $D $alpha)) (C+ (&= $alpha $D))))))
       (Li "(出现检查规则)"
           (OlA
            (Li (Red $C (C+ (&= $alpha $D))) ", 如果" $C "是有环的且" $alpha "在" (app $G $C) "中的一个环上."))))))
   ((Proposition "8.4")
    "(变换的可靠性和完备性) 令" (Red+ $C $V $C^) ". 那么"
    (&= (app $Sol $C) (setI (par0 (&compose $V^ $V)) (&in $V^ (app $Sol $C^)))) ".")
   (P "这些变换可以用来基于以下命题导出一个规范化约束系统的算法.")
   ((Proposition "8.5")
    "(约束系统的规范化)"
    (Ol
     (Li (FigRef "8.5") "的变换是弱规范化的; 也就是说, 每个" $C "都具有规范形式.")
     (Li "如果" $C^ "是一个规范形式的约束系统, 那么"
         (OlA
          (Li "其没有等式约束;")
          (Li "其是无环的;")
          (Li "其约束具有形式" (&<=f (&-> $beta $beta^) $alpha) ", " (&<=b $gamma $alpha) "或者" (&dep $alpha $alpha^)
              ", 其中" $alpha ", " $alpha^ "是类型变量; " $beta "是一个类型变量或者类型常量" $D "; 而" $gamma "是一个类型变量或者类型常量" $S ".")
          (Li "对于每个形式为" (&<=f (&-> $beta $beta^) $alpha) "的不等式约束, 类型变量" $alpha "不出现在其他" $<=f
              "不等式的右边, 也不出现在" $<=b "不等式的左边;")
          (Li "对于每个形式为" (&<=b $S $alpha) "的不等式约束, 类型变量" $alpha "不出现在" $<=f "不等式的右边, 也不出现在" $<=b
              "不等式的任何一边.")))
     (Li "如果" $C "不包含形式为" (&<=b $alpha $alpha^) "的约束 (其中" $alpha "是一个类型变量), 并且" (Red+ $C $S $C^) ", 那么" $C^
         "也不包含那种形式的约束.")))
   ((proof)
    (Ol
     (Li "定义一个" (Em "巨步") "如下: 应用任何可应用的规则, 然后穷尽地应用等式约束变换规则. 容易看出每个巨步都终止, "
         "并且在其终止之后所有等式约束都已被消去. 令" $c "是约束的数目; " $n "是其中出现的变量的数目; 而" $v
         "是左边为变量的不等式约束的数目. 容易检查每个巨步都使得和" (&+ $c $n (&i* $2 $v)) "至少减少一. 因此每个巨步序列都终止.")
     (Li "根据规范形式的定义.")
     (Li "没有规则会引入左边为变量的" $<=b "不等式.")))
   (P "从一个规范形式的约束系统" $C "出发, 我们可以找到一个刻画原表达式" :e "的一个极小补全的解. 考虑两个补全" :te_1 "和" :te_2
      ". 如果一个算子在" :te_1 "中是静态的而在" :te_2 "中是动态的, 那么在" :te_2 "中将至少有一个类型为" $D "的子表达式, 而"
      :te_1 "中的相应子表达式具有类型" (&!= $t $D) ".")
   (P "现在令" $C "是一个规范形式的约束系统. 规范化过程可能已经迫使一些子表达式具有类型" $D ", 但是这些子表达式在" (Em "所有")
      "补全中都必须是动态的 (参见" (ERef "命题" "8.4") "). 为了确保没有其他子表达式得到类型" $D ", 我们将" $C
      "中的所有不等式解释为等式. 既然" $C "是一个规范形式的约束系统, 根据" (ERef "命题" "8.5") "第2部分, 这些等式具有一个最一般的合一子"
      $U " " (Cites 163) ". 令" $BS "是将" (app $U $C) "中出现的每个类型变量映射到" $S "的替换. 既然" $U "和" $BS "都不以" $D
      "替换任何类型变量, " $C "中的所有依赖约束都平凡地得到满足.")
   (P "注意到可能存在选择极小补全的其他方式, 因为" (Em "某些") "以" $D "对类型变量的替换对应于移动一个" (Code "lift")
      "表达式 (见" (SecRef "8.4") "). 只要可能就避免类型" $D "是选择" (Em "一个") "极小补全的简单方式.")
   (SSec "8.7.5" "绑定时间分析算法")
   (P "给定一个表达式" :e "和一个绑定时间假设" $tau ", 执行以下操作:"
      (Ol
       (Li "生成约束系统" (&= $C (Ctau :e)) " (" (SecRef "8.7.3") ").")
       (Li "计算规范形式的约束系统" $C_nf "使得" (Red+ $C $V $C_nf) " (" (SecRef "8.7.4") ").")
       (Li "以最一般的合一子" $U "按等式求解" $C_nf ", 并以替换" $BS "将" (Q "剩余的") "类型变量映射到" $S " ("
           (SecRef "8.7.4") ").")
       (Li "替换" (&compose $BS $U $V) "是一个从用来装饰" :e "的类型变量" (al (^ $e $prime)) "和" (alb (^ $e $prime))
           "到基类型的映射. " (&compose $BS $U $V) "刻画了一个极小补全.")))
   (Sec "8.8" "Lambdamix的正确性")
   (P "本节致力于Lambdamix的正确性定理的表述和证明. 正确性定理的存在保证了由特化器生成的目标程序, 编译器等都忠实于其规范. "
      "为了可读性, 我们假定良注解性, 因而在本节中省略domain的注入和投影. (没有它们, 这些等式就已经够难读的了.)")
   (P "对于对技术细节不感兴趣的读者, 在形式化地陈述并证明" (Q "真正的") "定理之前, 我们先概述正确性结果. 设给定了"
      (Ol
       (Li "一个双层表达式" :te ";")
       (Li "一个将" :te "的自由变量映射到值的环境" $rho ";")
       (Li "一个将" :te "的自由变量映射到其特化时值 (常量, 函数, 或新鲜变量名) 的环境" $rho_s ";")
       (Li "一个将这些新鲜变量映射到值的环境" $rho_d ";")
       (Li "只要" $tau "适合" $rho_s ", 就有" (Jd $tau :te $D) ".")))
   (P "此外, 设对于类型为" $S "的变量" :x "有" (&= (app $rho_s :x) (app $rho :x)) ", 对于类型为" $D "的变量" :y "有"
      (&= (app $rho_d (app $rho_s :y)) (app $rho :y)) ", 并且在环境中绑定的基本函数和高阶值都得到了" (Q "正确的") "处理 (其形式化见"
      (ERef "定义" "8.7") "和" (ERef "定义" "8.8") "). 那么成立: 如果" (SE (ST :te $rho_s) $rho_d) "和"
      (SE (app $phi :te) $rho) "都有定义, 则"
      (MB (&= (SE (ST :te $rho_s) $rho_d) (SE (app $phi :te) $rho)) ".")
      "{译注: 原文在第一个表达式中将" $rho_s "和" $rho_d "写反了.} 因此, 我们所证明的是我们的部分求值器满足mix方程.")
   (SSec "8.8.1" "正确性与终止性质")
   (P "非平凡的部分求值器往往在部分求值器自身的终止性质或所生成的剩余程序的终止性质上存在问题. 这个部分求值器也不例外. 再次考虑等式"
      (MB (&= (SE (ST :te $rho_s) $rho_d) (SE (app $phi :te) $rho)) ".")
      "一边有定义而另一边没有定义, 可能有两个原因."
      (Ol
       (Li (P "如果使用按值调用策略, 那么右边可能没有定义而左边有定义. 这是因为展开可能会丢弃不终止的表达式 ("
              (SecRef "5.5.2") "). 设我们有"
              (MB (Ap (par0 (Lam :x :2)) :bomb))
              "其中" :bomb "是一个" (Em "被变成剩余的") "不终止的表达式, 因而" (Em "在部分求值时")
              "平凡地终止. 部分求值会丢弃这个炸弹, 但" (app $phi (Ap (par0 (Lam :x :2)) :bomb))
              "的求值在按值调用下将会循环. 本章其他地方所说的都不依赖于任何特定的求值策略, 但是正确性结果的确依赖于我们的lambda演算是非严格的. "
              "对于严格的语言, 一个较弱的结果成立: " (Em "如果") "两边都有定义, 那么它们相等."))
       (Li (P "正如经常提到的那样, 对于像Lambdamix这样的非平凡的部分求值器, 很难保证终止性, 并且很容易构造一个例子, 其中" $sT "在" :te
              "上循环而" (app $phi :te) "的正常求值会终止. 在证明" (&= (SE (ST :te $rho_s) $rho_d) (SE (app $phi :te) $rho))
              "时, 我们将假定" $sT "在" :te "的所有子表达式上都是良定义的. 为了得到更流畅的证明, 我们将做出一个甚至更强的假定, "
              "即绑定时间分析确保" $sT "是" (Em "完全的") ". (给定任何一个要部分求值的具体程序, 这两个假定是相同的.) "
              "如果我们解除这个限制, 那么我们的正确性结果将弱化为: " (Em "如果") "两边都有定义, 那么它们相等. "
              "要得到这样一个确保Lambdamix终止的非平凡的绑定时间分析, " (SecRef "14") "的技术必须推广到高阶语言, 而这尚未完成."))))
   (P "本节的其余部分致力于上面概述的正确性结果的形式化和证明. 不感兴趣的读者可以直接转到下一节, 而不失连贯性.")
   (SSec "8.8.2" "正确性定理")
   (P "下面将要定义的关系" $sR " (" (ERef "定义" "8.7") ") 是正确性证明的核心. 直觉上, 关系" $sR "表达了函数" $sT
      "正确地处理了一个给定的双层表达式" :te ". 对于类型为" $S "的表达式, 令初始环境" $rho "分裂为特化时部分" $rho_s "和运行时部分"
      $rho_d ". 关系" $sR "推出部分求值的结果必须是正确的答案:"
      (MB (&= (ST :te $rho_s) (SE (app $phi :te) $rho)) ",")
      "其表达了如果" :te "具有类型" $S ", 那么对未注解的表达式的正常求值与对注解的表达式的部分求值产生相同的结果. 对于类型为" $D
      "的表达式, 关系" $sR "推出部分求值的结果必须是一个表达式, 即剩余程序, 其在求值时产生正确的答案:"
      (MB (&= (SE (ST :te $rho_s) $rho_d) (SE (app $phi :te) $rho)) ".")
      "对于函数类型的表达式, " $sR "表达了将函数应用于恰当的参数的结果产生恰当的答案.")
   ((Definition "8.7")
    "关系" $sR "对于" (&in (tu0 :te $rho_s $rho_d $rho $t) (&c* $2Exp $2Env $Env $Env $Type)) "成立, 当且仅当"
    (Ol
     (Li (Jd $tau :te $t) ", 如果" $tau "适合" $rho_s ",")
     (Li "以下之一成立"
         (OlA
          (Li :te "具有类型" $S "且" (&= (ST :te $rho_s) (SE (app $phi :te) $rho)))
          (Li :te "具有类型" $D "且" (&= (SE (ST :te $rho_s) $rho_d) (SE (app $phi :te) $rho)))
          (Li :te "具有类型" (&= $t (&-> $t_1 $t_2)) ", 且对于所有" :te_1 ", " (R0 :te_1 $t_1) "推出"
              (R0 (Ap :te :te_1) $t_2))))))
   (P "注意到" $sR "的递归定义具有有限的深度, 因为在" (R0 :te $t) "的定义中, " $sR "的递归应用涉及元组"
      (tu0 :te^ $rho_s^ $rho_d^ $rho^ $t^) ", 其中" $t^ "比" $t "具有更少的类型构造子.")
   (P "既然一个表达式可以具有自由变量, 所涉及的环境" $rho_s ", " $rho_d ", " $rho
      "必须在某种意义上行为良好. 事实证明, 环境上的条件也可以用" $sR "来表述.")
   ((Definition "8.8")
    "给定一个标识符的集合" $VarSet ", 三个环境" $rho ", " $rho_s ", " $rho_d ", 以及一个适合" $rho_s "的类型环境" $tau ", 我们说"
    $rho_s ", " $rho_d ", " $rho "在" $VarSet "上" (Em "相合") ", 当且仅当对于所有" (&in :var $VarSet) ": "
    (R0 :var (app $tau :var)) ".")
   (P "设" $rho_s ", " $rho_d ", " $rho "在" $VarSet "上" (Em "相合") ". 那么对于类型为" $S "的所有变量" :x "有"
      (&= (app $rho_s :x) (app $rho :x)) ", 而对于类型为" $D "的变量" :y "有" (&= (app $rho_d (app $rho_s :y)) (app $rho :y))
      ". 一个高阶的例子: 设" $rho_s "将标识符" :f "映射到一个类型为" (&-> $S $S) "的函数. 通过展开" (Q "相合") "和" $sR
      "的定义, 我们发现" (: $forall :te_1) ": " (&= (ST :te_1 $rho_s) (SE :te_1 $rho)) "推出"
      (&= (ST (Ap :f :te_1) $rho_s) (SE (Ap :f :te_1) $rho)) ".")
   ((Theorem "8.1")
    "(主正确性定理) 假定绑定时间分析确保" $sT "在其所应用于的所有参数上都有定义, 则以下成立:"
    (P "对于所有" $rho_s ", " $rho_d ", " $rho ", " $tau ", 同时满足以下三个条件"
       (Ol (Li $tau "适合" $rho_s ",")
           (Li $rho_s ", " $rho_d ", " $rho "在" (FV :te) "上相合,")
           (Li "对于某个类型" $t "有" (Jd $tau :te $t) ","))
       "推出" (R0 :te $t) "也成立."))
   ((proof) "证明通过对" :te "的结构进行归纳来进行. 最有趣的情形的证明见下. 其余情形在别处证明 " (Cites 105) ".")
   ((Corollary "8.1")
    "假定给定" :te ", " $rho_s ", " $rho_d ", " $rho ", " $tau "使得" $tau "适合" $rho_s ", 并且" $rho_s ", " $rho_d ", " $rho
    "在" (FV :te) "上相合."
    (Ol (Li "如果" (Jd $tau :te $S) ", 那么" (&= (ST :te $rho_s) (SE (app $phi :te) $rho)))
        (Li "如果" (Jd $tau :te $D) ", 那么" (&= (SE (ST :te $rho_s) $rho_d) (SE (app $phi :te) $rho)))))
   (P "我们现在为" (ERef "定理" "8.1") "所表达的性质引入一个名字" $sH ". " $sH "也被用作证明中的归纳假设. " $sH
      "表达了如果环境在一个良注解的双层表达式的自由变量上相合, 那么关系" $sR "对于该表达式, 这些环境和该类型成立.")
   ((Definition "8.9")
    "给定一个双层表达式" :te ", " (app $sH :te) "成立, 如果" (: $forall (&cm $rho_s $rho_d $rho $tau)) ", 以下三个条件"
    (Ol (Li $tau "适合" $rho_s ",")
        (Li $rho_s ", " $rho_d ", " $rho "在" (FV :te) "上相合,")
        (Li "对于某个类型" $t "有" (Jd $tau :te $t) ","))
    "推出" (R0 :te $t) "也成立.")
   (P "不同情形的证明都以相同的方式进行. 假定给定" :te ", " $rho_s ", " $rho_d ", " $rho ", " $tau "使得" (ERef "定义" "8.9")
      "的三个条件得到满足. 归纳假定给出对于" :te "的子表达式有" (app $sH :te^) ". 除了抽象的情形之外, " :te "的自由变量恰好是" :te
      "的最大真子表达式的那些自由变量. 因此, " $rho_s ", " $rho_d ", " $rho "在这些表达式的自由变量上也相合 (在抽象的情形下我们必须构造一些新环境"
      $rho_s^ ", " $rho_d^ ", " $rho^ "). 根据" :te "的良注解性, 子表达式也是良注解的, 而" (FigRef "8.4")
      "的推理规则给了我们子表达式的类型. 这给了我们一些形式为" (R0 (Tt "sub-texp") $t^) "的事实, 其然后 (或多或少费些周折) 导向目标: "
      (R0 :te $t) ".")
   (P (B "情形: ") (Lam :x :te))
   ((proof)
    "假定给定" $rho_s ", " $rho_d ", " $rho ", " $tau "满足" (ERef "定义" "8.9") "中的条件. 因此成立" (Jd $tau (Lam :x :te) $t^^)
    ", 其中" $t^^ "必须具有形式" (&-> $t^ $t) ". 此外, 假定给定" :te^ "使得" (R0 :te^ $t^) ". 通过对" (Lam :x :te)
    "进行alpha转换, 我们可以不失一般性地假定" :x "不出现在" (Lam :x :te) "的子表达式之外的任何表达式中."
    (P "定义"
       (MB (Eqs (list $rho_s^ (Upd $rho_s :x (ST :te^ $rho_s)))
                (list $rho^ (Upd $rho :x (SE (app $phi :te^) $rho)))
                (list $tau^ (Upd $tau :x $t^))))
       "并观察到" (: $forall (&in :id (FV :te))) ": " (R1 :id (app $tau^ :id)) ", 因为"
       (: $forall (&in :id (FV (Lam :x :te)))) ": " (R0 :id (app $tau :id)) "且" (R1 :x $t^) ", 其中" (R1 :x $t^) "由假定"
       (R0 :te^ $t^) "得出. 我们现在有" $rho_s^ ", " $rho_d ", " $rho^ "在" (FV :te) "上相合, " $tau^ "适合" $rho_s^
       " (显然), 并且" (Jd $tau^ :te $t) ". 因此, 根据归纳假设, " (R1 :te $t) ".")
    (P "我们现在接近于想要的结论: " (R0 (Ap (par0 (Lam :x :te)) :te^) $t) ". 最后一步是" (ERef "引理" "8.1") "."))
   (let* ([redex (par0 (Lam :x :te))]
          [app0 (Ap redex :te^)]
          [appn (Ap redex :te^ :te_1 $..h :te_n)])
     ((Lemma "8.1")
      "在上述定义和假定下, 假定" (R1 :te $t) "成立. 那么" (R0 app0 $t) "也成立."
      ((proof)
       "类型" $t "必须要么具有形式" $t1..tnS ", 要么具有形式" $t1..tnD ". 我们假定" (&= $t $t1..tnS)
       ". (相反的假定导致非常相似的推演.) 现在" (R1 :te $t) "可以写成:"
       (MB (All-i (R1 :te_i $t_i)))
       "推出"
       (MB (Steps (list "" (SE (app $phi (Ap :te :te_1 $..h :te_n)) $rho^))
                  (list $= (ST (Ap :te :te_1 $..h :te_n) $rho_s^))))
       "其中的等式可以重写为"
       (MB (Steps (list "" (Ap (@SE (app $phi :te) $rho^) (@SE (app $phi :te_1) $rho^) $..h (@SE (app $phi :te_n) $rho^)))
                  (list $= (Ap (@ST :te $rho_s^) (@ST :te_1 $rho_s^) $..h (@ST :te_n $rho_s^)))))
       "既然" :x "在" :te_i "中不自由, 我们可以再次重写以得到"
       (MB (Steps (list "" (Ap (@SE (app $phi :te) $rho^) (@SE (app $phi :te_1) $rho) $..h (@SE (app $phi :te_n) $rho)))
                  (list $= (Ap (@ST :te $rho_s^) (@ST :te_1 $rho_s) $..h (@ST :te_n $rho_s)))))
       "现在使用" $rho_s^ "和" $rho^ "的定义以及" $sT "和" $sE "的应用规则, 得到"
       (MB (Steps (list "" (Ap (@SE (app $phi app0) $rho) (@SE (app $phi :te_1) $rho) $..h (@SE (app $phi :te_n) $rho)))
                  (list $= (Ap (@ST app0 $rho_s) (@ST :te_1 $rho_s) $..h (@ST :te_n $rho_s)))))
       "更多次地使用应用规则产生"
       (MB (Steps (list "" (SE (app $phi appn) $rho))
                  (list $= (ST appn $rho_s))))
       "{译注: 原文在这个等式以及下面的等式中将" $rho "和" $rho_s "写反了.}"
       (P "现在退后一步, 可以看到我们想要确立的性质" (R0 app0 $t) "可以写成:"
          (MB (All-i (R0 :te_i $t_i)))
          "推出"
          (MB (Steps (list "" (SE (app $phi appn) $rho))
                     (list $= (ST appn $rho_s))))
          "既然" :x "不在" :te_i "中自由出现, " (R0 :te_i $t_i) "等价于" (R1 :te_i $t_i) ", 而断言由以上推演得出."))))
   (P (B "情形: ") (ULam :x :te))
   (let ([S (Upd $rho_s :x :x_new)] [D (lambda (v) (Upd $rho_d :x_new v))] [R (lambda (v) (Upd $rho :x v))]
         [T (Upd $tau :x $D)])
     ((proof)
      "令" $rho_s ", " $rho_d ", " $rho ", " $tau "给定, 并假定它们满足" (ERef "定义" "8.9") "中的条件. 那么成立"
      (Jd $tau (ULam :x :te) $D) ", 并且根据推理规则也成立" (Jd T :te $D) "."
      (P "我们将假定手头有一个由先前未曾使用过的变量名构成的无穷列表, 而当我们写" :x_new "时, 我们指的是这个列表中的一个任意变量.")
      ((Lemma "8.2")
       "对于所有" (&in $w $Val) ", 成立"
       (MB (: $forall (&in :id (FV :te))) $: (Rel :id S (D $w) (R $w) (app T :id)))
       "因为" (: $forall (&in :id (FV (ULam :x :te)))) ": " (R0 :id (app $tau :id)) "且" (Rel :x S (D $w) (R $w) $D) ".")
      (P "既然" T "显然适合" S "且" (Jd T :te $D) ", 我们可以从" (ERef "引理" "8.2") "和归纳假设得出结论: "
         (: $forall (&in $w $Val)) ": " (Rel :te S (D $w) (R $w) $D) ". 为了完成这个情形的证明, 我们必须表明"
         (MB (&= (SE (ST (ULam :x :te) $rho_s) $rho_d) (SE (app $phi (ULam :x :te)) $rho)) ".")
         "我们重写等式的左边:"
         (MB (Steps (list "" (SE (ST (ULam :x :te) $rho_s) $rho_d))
                    (list $= (SE (Lam :x_new (@ST :te S)) $rho_d))
                    (list $= (Lam $v (SE (ST :te S) (D $v))))))
         "以及右边:"
         (MB (Steps (list "" (SE (app $phi (ULam :x :te)) $rho))
                    (list $= (SE (Lam :x (app $phi :te)) $rho))
                    (list $= (Lam $v (SE (app $phi :te) (R $v))))))
         "现在剩下要表明的是"
         (MB (&= (Lam $v (SE (ST :te S) (D $v))) (Lam $v (SE (app $phi :te) (R $v)))) ".")
         "当两个函数应用于同一个 (任意的)" (&in $w $Val) "时, 要表明的等式是"
         (MB (&= (SE (ST :te S) (D $w)) (SE (app $phi :te) (R $w))) ",")
         "其直接由" (: $forall (&in $w $Val)) ": " (Rel :te S (D $w) (R $w) $D) "得出.")))
   (P (B "情形: ") (Ap :fix :te))
   (let* ([F (Ap :fix :te)]
          [Fn* (Ap (par0 F) :te_1 $..h :te_n)]
          [it (Ap :te (par0 (Ap :te (par0 (Ap $..h :te_bot)))))]
          [itn (Ap (par0 it) :te_1 $..h :te_n)]
          [phi (lambda (x) (app $phi x))])
     ((proof)
      "证明是通过不动点归纳进行的. 基本的想法是使用结构归纳假设" (app $sH :te) "来表明不动点归纳中的归纳步骤."
      (P "假定给定" $rho_s ", " $rho_d ", " $rho ", " $tau "满足" (ERef "定义" "8.9") "中的条件. 因此成立" (Jd $tau F $t) "和"
         (Jd $tau :te (&-> $t $t)) ". 既然" (&= (FV F) (FV :te)) ", 由归纳假设得出" (R0 :te (&-> $t $t)) ".")
      (P "根据" (FigRef "8.4") "的推理规则, " $t "具有形式" $t1..tnS ", " (: $n $> $0) ", 或者形式" $t1..tnD ", " (: $n $> $0)
         ". 目前我们将假定" (&= $t $t1..tnS) ".")
      (P "我们将取" :te_bot "为一个类型为" $t "的 (任意的) 封闭双层表达式, 使得"
         (MB (&= (ST :te_bot $rho_s) (: (Lam $x_1 $..h) (Lam $x_n $bottom)) (SE (phi :te_bot) $rho)) ".")
         "因此" (R0 :te_bot $t1..tnS) "成立. 通过对" $m "进行归纳, 反复使用" (R0 :te (&-> $t $t)) ", 我们看到"
         (R0 it $t) " (其中有" $m "个" :te "的应用) 对于任何" $m "都成立.")
      (P "既然" $t "具有形式" $t1..tnS ", " (R0 F $t) "也可以写成: " (All-i (R0 :te_i $t_i)) "推出"
         (MB (Steps (list "" (ST Fn* $rho_s))
                    (list $= (SE (phi Fn*) $rho))))
         "这个等式由以下推导表明:"
         (MB (Steps
              (list "" (ST Fn* $rho_s))
              (list $= (Ap (@ST F $rho_s) (@ST :te_1 $rho_s) $..h (@ST :te_n $rho_s)))
              (list $= (Ap (: $sqcup
                              (Munder
                               (Munder (Ap (@ST :te $rho_s)
                                           (par0 (Ap (@ST :te $rho_s) $..h (@ST :te_bot $rho_s))))
                                       (Mo "&UnderBrace;" #:attr* '((stretchy "true"))))
                               (Txt $m "个" :te)))
                           (@ST :te_1 $rho_s) $..h (@ST :te_n $rho_s)))
              (list "" (Txt "将应用分配于" $sqcup "之上, 并使用" $sT "的应用规则"))
              (list $= (: $sqcup (@ST itn $rho_s)))
              (list "" (Txt "使用对于所有" $m "有" (R0 (Ap it :te_1 $..h :te_n) $S)))
              (list $= (: $sqcup (@SE (phi itn) $rho)))
              (list $= (: $sqcup (Ap (@SE (phi :te) $rho)
                                     (par0 (Ap (@SE (phi :te) $rho) $..h (@SE (phi :te_bot) $rho)))
                                     (@SE (phi :te_1) $rho) $..h (@SE (phi :te_n) $rho))))
              (list $= (Ap (@SE (phi F) $rho) (@SE (phi :te_1) $rho) $..h (@SE (phi :te_n) $rho)))
              (list $= (SE (phi Fn*) $rho))))
         "{译注: 原文中" $sR "的最后一个参数写作" $t ", 但应用于" :te_1 ", " $..h ", " :te_n "之后的类型应为" $S ".}")
      (P "如果" $t "具有形式" $t1..tnD ", 证明以非常相似的方式进行, 我们省略计算.")))
   (Sec "8.9" "练习")
   (P "一些练习涉及寻找极小补全. 做这件事的形式算法面向高效的实现, 并不适合手工执行 (除了非常小的例子). "
      "所以, 如无另外说明, 就使用你的良好判断力来寻找极小补全.")
   ((Ex "8.1")
    "给定绑定时间假设" (&= $tau (Maps (Map (Tt "m0") $S) (Map (Tt "n0") $D)))
    ", 为以下列出的lambda表达式寻找一个极小补全. 相对于" (Code "m0 = 42") "特化这个程序."
    (CodeB "(λm.λn.+ m n) m0 n0"))
   ((Ex "8.2")
    "给定绑定时间假设" (&= $tau (Maps (Map (Tt "x0") $S) (Map (Tt "xs0") $S) (Map (Tt "vs0") $D)))
    ", 为以下列出的lambda表达式寻找一个极小补全. 相对于" (Code "x0 = c") "和" (Code "xs0 = (a b c d)") "特化这个程序."
    (CodeB "(fix λlookup.λx.λxs.λvs.
  if (null? xs)
  then 'error
  else if (equal? x (car xs))
       then (car vs)
       else (lookup x (cdr xs) (cdr vs))) x0 xs0 vs0"))
   ((Ex "8.3")
    "在前面各章中, 一个自解释器" :sint "由"
    (MB (&= (Run1 :sint :L :p :d) (Run1 :p :L :d)))
    "定义. 定义" :sint ", 例如基于" $sE ", 使得这个等式对于lambda演算成立.")
   (let ([e^ (^ :e $prime)])
     ((Ex "8.4")
      (Ol
       (Li "通过将函数" $sE "变换为一个带有自由变量" e^ "和" $rho^ "的lambda表达式"
           (Ap :fix (Lam $sE (Lam :e (Lam $rho (Ap :if $..h)))) e^ $rho^) ", 为lambda演算编写一个自解释器" :sint ".")
       (Li "给定绑定时间假设" (&= $tau (Maps (Map e^ $S) (Map $rho^ $D))) ", 为" :sint "寻找一个极小补全.")
       (Li "给定绑定时间假设" (&= $tau (Maps (Map e^ $S) (Map $rho^ (par0 (&-> $S $D))))) ", 为" :sint
           "寻找一个极小补全. {译注: 原文在第2和第3小题的绑定时间假设中将" e^ "写作" (Code "env'") ", 应为笔误.}")
       (Li "相对于" (SecRef "8.1") "中的幂程序特化" :sint ". " :sint "的自由变量" e^ "和" $rho^ "应具有以下静态值: " e^ "="
           (Code "((fix λp.λn'.λx'....) n x)") ", " (&= $rho^ (Maps (Map :n :n) (Map :x :x))) "."))))
   ((Ex "8.5") "以你自己选择的编程语言实现" (FigRef "8.3") "的部分求值器.")
   ((Ex "8.6")
    "* 在lambda演算中实现" (FigRef "8.3") "的部分求值器. 首先实现自解释器, 然后将其扩展以处理双层表达式, 这或许是个好主意. "
    "使用这个部分求值器相对于各种lambda表达式特化" :sint ". 这个部分求值器是最优的吗? 尝试部分求值器的自应用.")
   ((Ex "8.7")
    "给定表达式" (Code "(λx.x) y") ", 其中" (&= (app $tau :y) $S)
    ", 生成约束, 规范化约束集合, 然后给出该表达式的一个极小补全. 对于相同的表达式, 但以" (&= (app $tau :y) $D) "重复这个过程.")
   ((Ex "8.8")
    "* 如" (SecRef "8.7") "所描述的那样, 通过约束求解实现lambda演算的绑定时间分析. 规范化约束集合的" (Q "大锤")
    "方法完全适合于原型实现. 只需注意到其可以在几乎线性的时间" (app $O (: $n $i* (appl $alpha $n $n))) "内完成, 其中" $alpha
    "是Ackermann函数的一个逆 " (Cites 114) ".")
   ((Ex "8.9")
    (Ol
     (Li (SecRef "8.1") "的末尾列出了" (SecRef "3.3.1") "的lambda演算解释器是如何修订以得到" (FigRef "8.1")
         "中的解释器的. 这些修订如何影响由这些解释器的部分求值产生的剩余程序? {译注: 原文此处写作第3.1节, 应为笔误.}")
     (Li "要达到最优性, 还需要哪些进一步的修订?")))
   ((Ex "8.10")
    "假定有一个自解释器" (Code "op-sint") "可用, 其具有如下性质: 当在" (ERef "定义" "6.4")
    "中使用这个特定的自解释器时, Lambdamix被判定为最优的. 当" $sE "被用作lambda表达式的典范语义时, 由这个最优性性质和"
    (ERef "定理" "8.1") "能否得出" (Code "op-sint") "是一个正确的自解释器?")
   ((Ex "8.11")
    "通过证明静态和动态应用, 静态和动态条件, 以及动态不动点算子的情形, 详细阐述" (ERef "定理" "8.1") "的证明.")
   ((Ex "8.12")
    "证明如果" (&sqsube :te_1 :te_2) "且" (&sqsube :te_2 :te_1) ", 那么补全" :te_1 "和" :te_2
    "的剩余程序是相同的. 讨论不同的选择对于部分求值过程本身的效率的影响.")
   ))
