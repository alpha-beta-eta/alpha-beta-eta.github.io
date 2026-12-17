#lang racket
(provide definitional_interpreters.html)
(require SMathML)
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...)
     (Table
      (Tr (Td x) ...)
      ...))))
(define (CTable #:attr* [attr* '()] . html*)
  (keyword-apply Table '(#:attr*) `(((style "margin: auto") . ,attr*)) html*))
(define (Row . x*) (apply Tr (map Td x*)))
(define (cite-link n) (A (number->string n) #:attr* `((href ,(format "#ref~a" n)))))
(define (Cites . n*)
  (apply Span
         (append (list "[")
                 (add-between (map cite-link n*) ", ")
                 (list "]"))))
(define (Bib . bib*)
  (apply Ol
         (for/list ((bib (in-list bib*))
                    (i (in-naturals 1)))
           (keyword-apply Li '(#:attr*) `(((id ,(format "ref~a" i)))) bib))))
(define (Txt . x*)
  (apply : (map (lambda (x) (if (string? x) (Mtext x) x)) x*)))
(define (Tab #:attr* [attr* '()] align . row*)
  (keyword-apply
   Mtable '(#:attr*) `(((columnalign ,align) . ,attr*))
   (map (lambda (row) (apply Mtr (map Mtd row))) row*)))
(define (Lines . x*)
  (apply Tab "left" (map list x*)))
(define (Ind k . x*)
  (apply : (Mspace #:attr* `((width ,(format "~aem" k)))) x*))
(define Sp (&split 1))
;notation of the defining language
(define (It s) (Mi s #:attr* '((mathvariant "italic"))))
(define (Kw s) (Mi s #:attr* '((mathvariant "bold"))))
(define (St s) (Mi s #:attr* '((mathvariant "normal"))))
(define-syntax-rule (define-it* (id s) ...)
  (begin (define id (It s)) ...))
(define-syntax-rule (define-kw* (id s) ...)
  (begin (define id (Kw s)) ...))
(define-syntax-rule (define-st* (id s) ...)
  (begin (define id (St s)) ...))
(define-kw*
  ($if:kw "if") ($then:kw "then") ($else:kw "else")
  ($let:kw "let") ($letrec:kw "letrec") ($and:kw "and") ($in:kw "in")
  ($true:kw "true") ($false:kw "false") ($error:kw "error")
  ($escape:kw "escape") ($begin:kw "begin") ($end:kw "end") ($goto:kw "goto"))
(define-it*
  ($eval "eval") ($evcon "evcon") ($evlambda "evlambda") ($ext "ext")
  ($interpret "interpret") ($initenv "initenv") ($apply "apply") ($get "get")
  ($cont "cont")
  ($const? "const?") ($var? "var?") ($appl? "appl?") ($lambda? "lambda?")
  ($cond? "cond?") ($letrec? "letrec?") ($escp? "escp?")
  ($opr "opr") ($opnd "opnd") ($fp "fp") ($body "body") ($prem "prem")
  ($conc "conc") ($altr "altr") ($dvar "dvar") ($dexp "dexp") ($escv "escv")
  ($succ "succ") ($equal "equal")
  ($mk-appl "mk-appl") ($mk-closr "mk-closr") ($mk-sc "mk-sc") ($mk-eq1 "mk-eq1")
  ($mk-eq2 "mk-eq2") ($mk-init "mk-init") ($mk-simp "mk-simp") ($mk-rec "mk-rec")
  ($mk-fin "mk-fin") ($mk-evopn "mk-evopn") ($mk-apfun "mk-apfun")
  ($mk-branch "mk-branch") ($mk-escf "mk-escf") ($mk-mem "mk-mem") ($mk-ref "mk-ref")
  ($closr? "closr?") ($sc? "sc?") ($eq1? "eq1?") ($eq2? "eq2?")
  ($init? "init?") ($simp? "simp?") ($rec? "rec?")
  ($fin? "fin?") ($evopn? "evopn?") ($apfun? "apfun?") ($branch? "branch?")
  ($escf? "escf?")
  ($lam "lam") ($en "en") ($arg1 "arg1") ($bvar "bvar") ($bval "bval")
  ($old "old") ($new "new") ($letx "letx") ($ap "ap") ($fun "fun")
  ($next "next") ($cn "cn")
  ($initmem "initmem") ($nextref "nextref") ($augment "augment")
  ($update "update") ($lookup "lookup") ($count "count") ($possess "possess")
  ($number "number") ($ref "ref") ($set "set") ($val "val") ($rf "rf"))
(define-st*
  ($EXP "EXP") ($CONST "CONST") ($VAR "VAR") ($APPL "APPL") ($LAMBDA "LAMBDA")
  ($COND "COND") ($LETREC "LETREC") ($ESCP "ESCP")
  ($VAL "VAL") ($INTEGER "INTEGER") ($BOOLEAN "BOOLEAN") ($FUNVAL "FUNVAL")
  ($ENV "ENV") ($CONT "CONT") ($MEM "MEM") ($REF "REF")
  ($CLOSR "CLOSR") ($SC "SC") ($EQ1 "EQ1") ($EQ2 "EQ2") ($ESCF "ESCF")
  ($INIT "INIT") ($SIMP "SIMP") ($REC "REC")
  ($FIN "FIN") ($EVOPN "EVOPN") ($APFUN "APFUN") ($BRANCH "BRANCH"))
(define $ell (Mi "&ell;"))
(define $ell_1 (_ $ell $1))
(define $ell_2 (_ $ell $2))
(define $ell_i (_ $ell $i))
(define $ell_n (_ $ell $n))
(define $m^^ (&Prime $m))
(define $r_p1 (_ $r (: $p $1)))
(define $r_p2 (_ $r (: $p $2)))
(define $r_pn (_ $r (: $p $n)))
(define $r_c1 (_ $r (: $c $1)))
(define $r_c2 (_ $r (: $c $2)))
(define $r_cn (_ $r (: $c $n)))
(define (New x) (_ x (It "new")))
(define (Old x) (_ x (It "old")))
(define $f_new (New $f))
(define $f_old (Old $f))
(define $e_new (New $e))
(define $e_old (Old $e))
(define $c_new (New $c))
(define $c_old (Old $c))
(define $colon (Mo ":" #:attr* '((lspace "0"))))
(define (Str s) (Mtext (string-append "&ldquo;" s "&rdquo;")))
(define (Seq a b) (&cm a $..h b))
(define (Stmts a b) (: a $\; $..c $\; b))
(define (Lam0 p) (: $lambda p $.))
(define (Lam p . b*) (Sp (Lam0 p) (apply : b*)))
(define (Arm p . e*) (: p $-> (apply : e*)))
(define (If p a b) (Sp $if:kw p $then:kw a $else:kw b))
(define (And . d*) (apply Sp (add-between d* $and:kw)))
(define (Fld a S) (: a $colon S))
(define (Rcd . f*) (bra0 (apply &cm f*)))
(define (Fn . x*)
  (define-values (arg* r) (split-at-right x* 1))
  (: (apply &cm arg*) $-> (car r)))
(define (Lb l s) (: l $colon s))
;underlining of lambda expressions
(define (Uline . x*)
  (Mrow #:attr* '((style "border-bottom: 1px solid; padding-bottom: 2px")) (apply : x*)))
(define (Dline . x*)
  (Mrow #:attr* '((style "border-bottom: 1px dashed; padding-bottom: 2px")) (apply : x*)))
;programs with line labels
(define (Pad x) (Mpadded #:attr* '((height "1em") (depth "0.45em")) x))
(define (Ln code [label ""]) (list (Pad code) (Pad (Mtext label))))
(define (LnTall code . label*)
  (list code (apply Tab "right" (map (lambda (l) (list (Pad (Mtext l)))) label*))))
(define (Blk k #:post [post #f] . row*)
  (list (Ind k (pare (apply Tab "left" (map (lambda (r) (list (car r))) row*)))
             (or post $))
        (apply Tab "right" (map (lambda (r) (list (cadr r))) row*))))
(define (Prog . row*)
  (keyword-apply Tab '(#:attr*) '(((columnspacing "4em"))) "left right" row*))
(define (ApML f . line*)
  (ap f (pare (apply Tab "left" (map (lambda (l) (list (Pad l))) line*)))))
(define (ApNest f . line*)
  (ap f (pare (apply Lines line*))))
;frequent pieces
(define (Ev . x*) (apply appl $eval x*))
(define $opr_r (app $opr $r))
(define $opnd_r (app $opnd $r))
(define $prem_r (app $prem $r))
(define $conc_r (app $conc $r))
(define $altr_r (app $altr $r))
(define $body_r (app $body $r))
(define $dvar_r (app $dvar $r))
(define $dexp_r (app $dexp $r))
(define $x=succ (&= $x (Str "succ")))
(define $x=equal (&= $x (Str "equal")))
(define $lam_f (app $lam $f))
(define $closure-body
  (Ev (app $body $lam_f) (appl $mk-simp (app $fp $lam_f) $a (app $en $f))))
(define $letx_e (app $letx $e))
(define (get-rows lab-get lab-init lab-simp lab-rec*)
  (list
   (Ln (&= $get (Lam0 (tu0 $e $x))) lab-get)
   (Blk 1 #:post $.
        (Ln (: (Arm (app $init? $e)
                    (tu0 (Arm $x=succ (app $mk-sc)) (Arm $x=equal (app $mk-eq1))))
               $cm)
            lab-init)
        (Ln (: (Arm (app $simp? $e)
                    (If (&= $x (app $bvar $e)) (app $bval $e) (appl $get (app $old $e) $x)))
               $cm)
            lab-simp)
        (Ln (Arm (app $rec? $e) (Sp $if:kw (&= $x (app $dvar $letx_e)))) (car lab-rec*))
        (Ln (Ind 2 (Sp $then:kw (appl $mk-closr (app $dexp $letx_e) $e)
                       $else:kw (appl $get (app $old $e) $x)))
            (cadr lab-rec*)))))
(define definitional_interpreters.html
  (TnTmPrelude
   #:title "高阶编程语言的定义性解释器"
   #:css "styles.css"
   (H1. "高阶编程语言的定义性解释器")
   (P "John C. Reynolds (Systems and Information Science, Syracuse University). 原文标题为"
      (Q "Definitional Interpreters for Higher-Order Programming Languages")
      ", 载于Higher-Order and Symbolic Computation, 11, 363-397 (1998).")
   (P "{原注: 本工作得到Rome Air Force Development Center合同No. 30602-72-C-0281和ARPA合同"
      "No. DAHC04-72-C-0003的资助. 本文最初发表于Proceedings of the ACM National Conference, "
      "volume 2, 1972年8月, ACM, New York, 第717-740页.} "
      "{原注: 现地址: Department of Computer Science, Carnegie Mellon University, "
      "Pittsburgh, PA 15213, USA.}")
   (H2 "翻译术语对照")
   (set-attr*
    (SimpleTable
     ("英文" "中文")
     ("definitional interpreter" "定义性解释器")
     ("defined language / defining language" "被定义语言 / 定义语言")
     ("applicative / imperative" "应用式 / 命令式")
     ("order of application" "应用顺序")
     ("call by value / call by name" "传值调用 / 传名调用")
     ("meta-circular" "元循环")
     ("defunctionalize" "去函数化")
     ("continuation" "延续")
     ("serious / trivial (function, expression)" "严肃 / 平凡 (函数, 表达式)")
     ("operator / operand" "运算符 / 操作数")
     ("premiss / conclusion / alternative" "前提 / 结论 / 备选项")
     ("declared variable / declaring expression" "被声明变量 / 声明表达式")
     ("error stop" "错误停机")
     ("record / union / function equation" "记录方程 / 并方程 / 函数方程")
     ("selector / classifier / constructor function" "选择函数 / 分类函数 / 构造函数")
     ("predefined variable / basic function" "预定义变量 / 基本函数")
     ("state-transition machine" "状态迁移机")
     ("escape expression / variable / function" "逃逸表达式 / 变量 / 函数")
     ("memory / reference" "存储 / 引用")
     ("possess" "持有")
     ("L-value" "左值")
     ("block (ALGOL)" "分程序")
     ("statement sequencing" "语句定序")
     ("dummy value" "哑值"))
    'align "center")
   (H2 "摘要")
   (P "高阶编程语言 (即过程或标签可以作为值出现的语言) 通常是用解释器来定义的, "
      "而这些解释器本身是用一种基于" $lambda "演算的编程语言 (即像纯LISP那样的应用式语言) 写成的. "
      "例子包括McCarthy对LISP的定义, Landin的SECD机, PL/I的Vienna定义, Reynolds对GEDANKEN的定义, "
      "以及L. Morris和C. Wadsworth最近未发表的工作. 这类定义可以按照以下两点来分类: "
      "解释器是否包含高阶函数, 以及被定义语言中的应用顺序 (即传值调用与传名调用) "
      "是否依赖于定义语言中的应用顺序. 作为例子, 我们考虑用一个以相似的语言写成的解释器"
      "来定义一个简单的应用式编程语言. 上述每一类中的定义都通过非形式但构造性的方法相互导出. "
      "我们还讨论了跳转和赋值等命令式特性的处理.")
   (P (B "关键词: ") "编程语言, 语言定义, 解释器, " $lambda "演算, 应用式语言, 高阶函数, 闭包, "
      "应用顺序, 延续, LISP, GEDANKEN, PAL, SECD机, J算子, 引用.")
   (H2. "引言")
   (P "定义一个编程语言的一种重要且常用的方法, 是给出该语言的一个解释器, "
      "这个解释器用第二个语言写成, 而我们希望第二个语言被理解得更好. "
      "(我们将这两个语言分别称为被定义语言和定义语言.) 在本文中, "
      "我们将描述几类这样的解释器并加以分类, 并展示如何通过非形式但构造性的方法从一类导出另一类. "
      "尽管我们的" (Q "构造性分类") "方法是原创的, 但本文基本上是对该领域先前工作的回顾和系统化的尝试, "
      "我们也力图让不熟悉这些先前工作的读者能够读懂.")
   (P "(当然, 解释既可以提供定义, 也可以提供实现, 但这两种用法之间存在很大的实际差别. "
      "定义性解释器常常通过牺牲一切效率的外表来换取清晰.)")
   (P "我们首先指出编程语言本身的一些显著特点. 这些语言的特性可以有效地分成两类: "
      "应用式特性, 例如表达式求值以及函数的定义和应用; 命令式特性, 例如语句定序, 标签, 跳转, "
      "赋值, 以及过程的副作用. 大多数面向用户的语言都提供这两类特性. "
      "尽管机器语言通常是纯命令式的, 但纯命令式的" (Q "高级") "语言却很少. (IPL/V可能是一个例子.) "
      "另一方面, 至少有一个广为人知的纯应用式语言的例子: LISP (即McCarthy的原始论文 " (Cites 1)
      " 所定义的语言; 大多数LISP实现提供的是包含命令式特性的扩展语言). "
      "还有几个较新的, 相当理论性的语言 (ISWIM " (Cites 2) ", PAL " (Cites 3) " 和GEDANKEN "
      (Cites 4) "), 它们的设计方式是从一个应用式语言出发, 再加上命令式的扩展.")
   (P "纯应用式语言常被说成是基于一个称为" $lambda "演算的逻辑系统 " (Cites 5 6)
      ", 甚至被说成是" $lambda "演算的" (Q "句法加糖") "版本. 特别地, Landin " (Cites 7)
      " 已经证明, 通过把每种表达式视为" $lambda "演算中某个表达式的缩写, 这样的语言可以归约为"
      $lambda "演算. 的确, 这种可归约性可以当作" (Q "纯应用式") "这一概念的精确定义. "
      "然而, 我们将会看到, 尽管一个不加糖的应用式语言在句法上等价于" $lambda
      "演算, 两者之间却存在一个微妙的语义差别. 本质上, " (Q "真正的") $lambda "演算的语义所蕴含的"
      (Q "应用顺序") " (即正规序求值) 与大多数应用式编程语言不同.")
   (P "第二个有用的刻画是高阶编程语言的概念. 与数理逻辑相类比, 如果过程或标签可以作为数据出现, "
      "即如果这些实体可以用作过程的参数, 函数的结果, 或者可赋值变量的值, "
      "我们就说这个编程语言是高阶的. 不是高阶的语言称为一阶语言.")
   (P "在ALGOL及其各种后代中, 过程和标签可以用作过程参数; 在PL/I和ALGOL 68等较新的语言中, "
      "它们还可以用作函数结果和可赋值的值, 但要受到某些" (Q "作用域")
      "限制 (施加这些限制是为了在函数和标签的表示的存储分配上维持栈的规范). "
      "然而, 只有少数几种为了通用性而牺牲效率的语言允许不受限制地把过程和标签当作数据使用: "
      "LISP (在它的大多数解释性实现中), ISWIM, PAL, GEDANKEN, 以及 (大致上) POP-2.")
   (P "就目前的语言定义技术而言, 一阶语言和高阶语言之间存在相当大的差距. 由于Floyd " (Cites 8)
      ", Manna " (Cites 9) ", Hoare " (Cites 10) " 等人的工作, 一阶语言的大多数方面都可以用逻辑的方式定义, "
      "即可以给出一个有效的方法, 把被定义语言中的程序变换为关于其输入与输出之间关系的逻辑陈述. "
      "然而, 至今还不能把这种方法应用于高阶语言. (尽管Scott " (Cites 12 13 14 15) " 和Milner "
      (Cites 16) " 最近的工作代表了朝这个方向迈出的重要一步.)")
   (P "高阶语言几乎无一例外地是用本文所讨论的方法定义的, 即给出本身用某个编程语言写成的解释器. "
      "(一个明显的例外是Burstall " (Cites 17)
      " 给出的ALGOL定义, 但它可以被刻画为一个高阶语言的一阶解释器的逻辑定义.) "
      "此外, 即使被定义语言包含命令式特性, 定义语言通常也是纯应用式的 "
      "(这大概是因为应用式语言非常适合于符号表达式的计算). 例子包括McCarthy对LISP的定义 "
      (Cites 1) ", Landin的SECD机 " (Cites 7) ", PL/I的Vienna定义 " (Cites 18)
      ", Reynolds对GEDANKEN的定义 " (Cites 19) ", 以及L. Morris " (Cites 20)
      " 和C. Wadsworth最近未发表的工作.")
   (P "(有少数定义性解释器的实例落在本文所发展的概念框架之外. de Bakker " (Cites 21)
      " 给出了对该领域更广泛的回顾.)")
   (P "这些例子表现出相当大的多样性, 从非常简洁而抽象的解释器, 到复杂得多, 更像机器的解释器. "
      "为了得到更精确的分类, 我们引入两个标准. 首先, 我们问定义语言是否是高阶的, 或者更精确地说, "
      "构成解释器的函数中是否有任何一个接受或产生本身是函数的值.")
   (P "第二个标准涉及" (Em "应用顺序") "的概念. 在设计任何允许使用过程或函数的语言时, "
      "必须在两种应用顺序之间作出选择, 它们 (沿用ALGOL的术语) 称为" (Em "传值调用") "和"
      (Em "传名调用") ". 即使语言是纯应用式的, 这一选择也会影响用该语言写成的一部分 (但不是全部) "
      "程序的意义. 记住解释器是一个具体的程序, 我们就得到了第二个标准: "
      "解释器的意义是否依赖于为定义语言所选择的应用顺序?")
   (P "这两个标准确定了四种可能的解释器类别, 每一类都包含前面所举例子中的一个或多个:"
      (CTable
       (Tr (Td "依赖于应用顺序:")
           (Td "使用高阶函数: 是")
           (Td "使用高阶函数: 否"))
       (Row "是" "GEDANKEN的直接解释器" "McCarthy对LISP的定义")
       (Row "否" "Morris-Wadsworth方法" "SECD机, Vienna定义")))
   (P "本文的主要目标是阐明这几类定义性解释器并把它们联系起来. 在下一章中, "
      "我们将引入一个简单的应用式语言, 我们将把它用作定义语言, 并且 (加上若干限制) 也用作被定义语言. "
      "然后我们将给出一个使用高阶函数且依赖于应用顺序的简单解释器, "
      "并把这个解释器变换为其余三类的例子. 最后, 我们将考虑向被定义语言添加命令式特性的问题 "
      "(同时保持定义语言为纯应用式的).")
   (H2. "一个简单的应用式语言")
   (P "在应用式语言中, 程序中有意义的短语称为" (Em "表达式") ", 执行或解释这些表达式的过程称为"
      (Em "求值") ", 而对表达式求值的结果称为" (Em "值") ". 然而, 从" (&+ $x $y)
      "这样简单的算术表达式就可以看出, 对同一个表达式的不同求值可以产生不同的值, "
      "所以求值过程必须依赖于比被求值的表达式更多的东西. 显然, 这个" (Q "更多的东西")
      "必须为可能在表达式中出现 (更精确地说, 自由出现) 的每个变量指定一个值. 我们将这样的指定称为"
      (Em "环境") ", 并说它把变量" (Em "绑定") "到值.")
   (P "同样显然的是, 求值过程可能涉及从旧环境创建新环境. 假设" (Seq $x_1 $x_n) "是变量, "
      (Seq $v_1 $v_n) "是值, " $e "和" $e^ "是环境. 如果" $e^ "为每个" $x_i "指定值" $v_i
      ", 并且对所有其他变量的行为都与" $e "相同, 那么我们就说" $e^ "是" $e "的把这些" $x_i
      "绑定到这些" $v_i "的" (Em "扩展") ".")
   (P "我们的应用式语言中最简单的表达式是常量和变量. 常量的求值总是给出同一个值, 与环境无关. "
      "我们不精确地规定常量的集合, 但假设它包含整数以及布尔常量" $true:kw "和" $false:kw
      ". 变量的求值只是产生环境绑定到该变量的值. 在本文的程序中, 我们将用字母数字串表示变量, "
      "偶尔带有上标和下标.")
   (P "如果我们的语言要涉及函数, 那么我们就必须有一种表达式, 它的求值会引起函数对其参数的应用. 如果"
      (&cm $r_0 $r_1 $..h $r_n) "是表达式, 那么" (ap $r_0 (tu0 $r_1 $..h $r_n)) "是一个"
      (Em "应用表达式") ", 它的" (Em "运算符") "是" $r_0 ", " (Em "操作数") "是" (Seq $r_1 $r_n)
      ". 应用表达式在一个环境中的求值按如下方式进行:"
      (Ol (Li "子表达式" (&cm $r_0 $r_1 $..h $r_n) "在同一个环境中求值, 得到值"
              (&cm $f $a_1 $..h $a_n) ".")
          (Li "如果" $f "不是一个" $n "元函数, 那么发生错误停机.")
          (Li "否则, 函数" $f "被应用于参数" (Seq $a_1 $a_n)
              ", 如果这一应用产生了结果, 那么该结果就是应用表达式的值.")))
   (P "这段描述背后隐藏着若干需要明确说出的假设:"
      (Ol (Li "一个" (Q $n "元函数") "是一种值, 它可以经受被" (Q "应用") "于一个由" $n "个称为"
              (Q "参数") "的值组成的序列的过程.")
          (Li "对于某些函数和参数, 应用过程可能永远不产生结果, 这或者是因为过程不终止 "
              "(即它永远运行下去), 或者是因为它引起错误停机. 类似地, 对于某些表达式和环境, "
              "求值过程可能永远不产生值.")
          (Li "在纯应用式语言中, 把同一个函数应用于同一个参数序列总是具有相同的效果, "
              "即产生的结果, 以及先于此的是否产生结果这一问题, 都只依赖于函数及其参数. "
              "类似地, 在同一个环境中对同一个表达式求值总是具有相同的效果.")
          (Li "在应用表达式的求值过程中, 应用过程要到运算符及其所有操作数都已求值之后才开始. "
              "这就是引言中提到的传值调用的应用顺序. 在另一种称为传名调用的应用顺序中, "
              "应用过程一旦运算符求值完毕就会开始, 而每个操作数只有在 (并且如果) "
              "被应用的函数确实依赖于它的值时才被求值. 这一区别将在下面加以阐明.")
          (Li "尽管我们已经规定所有子表达式" (Seq $r_0 $r_n)
              "都要在应用过程开始之前求值, 但我们没有规定这些子表达式求值的相对顺序. "
              "在纯应用式语言中, 这一选择没有影响. (如果一个子表达式的求值永不终止, "
              "而另一个子表达式的求值给出错误停机, 那么就出现一个小小的例外.) "
              "然而, 当我们开始向被定义语言添加命令式特性时, 这一选择就会变得重要. "
              "为了预先准备这一扩展, 我们假设子表达式是从左到右依次求值的.")))
   (P "接下来, 我们必须有一种表达式, 它的求值会产生一个函数. 如果" (Seq $x_1 $x_n) "是变量, "
      $r "是表达式, 那么" (Lam (tu0 $x_1 $..h $x_n) $r) "是一个" (Em $lambda "表达式") ", 它的"
      (Em "形式参数") "是" (Seq $x_1 $x_n) ", " (Em "体") "是" $r ". (如果只有一个形式参数, 括号可以省略.) "
      "有" $n "个形式参数的" $lambda "表达式的求值总是终止, 并且总是产生一个" $n "元函数. "
      "为了描述这个函数, 我们必须规定当它被应用于其参数时会发生什么.")
   (P "假设" $f "是在环境" $e "中对" (Lam (tu0 $x_1 $..h $x_n) $r) "求值所得到的函数. 那么把" $f
      "应用于参数" (Seq $a_1 $a_n) "会引起体" $r "在这样一个环境中的求值: 它是" $e "的把每个" $x_i
      "绑定到相应的" $a_i "的扩展. 如果这一求值产生一个值, 那么这个值就成为" $f "的应用的结果.")
   (P "关键之处在于, 应用时用来对体求值的环境, 是较早的那个对" $lambda
      "表达式求值时所在的环境的扩展 (而不是应用发生时所在的较近的环境的扩展). 因此, 如果一个"
      $lambda "表达式包含全局变量 (即不是形式参数的变量), 那么它在不同环境中的求值可以产生不同的函数. "
      "例如, " $lambda "表达式" (Lam $x (&+ $x $y)) "在把" $y "分别绑定到值" $1 ", " $0 "或" $-1
      "的环境中求值时, 可以产生一个递增函数, 一个 (整数上的) 恒等函数, 或者一个递减函数.")
   (P "如今人们普遍认为, " $lambda "表达式和环境的这种行为是设计良好的高阶语言的一个基本特征. "
      "它的重要性在于它允许函数式数据依赖于程序的部分结果.")
   (P "介绍了应用表达式和" $lambda "表达式之后, 我们现在可以阐明传值调用与传名调用的区别. "
      "考虑应用表达式" (ap $r_0 (tu0 $r_1 $..h $r_n)) "在环境" $e_a "中的求值, 并假设运算符" $r_0
      "的值是一个函数" $f ", 它最初是在环境" $e "中对" $lambda "表达式" (Lam (tu0 $x_1 $..h $x_n) $r)
      "求值而创建的. (这个" $lambda "表达式可能就是" $r_0 "本身, 但更一般地, " $r_0 "可以是一个非"
      $lambda "表达式, 其函数值是在计算中较早时创建的.) 使用传值调用时, "
      "在应用表达式的求值过程中会发生以下步骤:"
      (Ol (Li $r_0 "在环境" $e_a "中求值, 得到函数值" $f ".")
          (Li (Seq $r_1 $r_n) "在环境" $e_a "中求值, 得到参数" (Seq $a_1 $a_n) ".")
          (Li $r "在" $e "的把每个" $x_i "绑定到相应的" $a_i "的扩展中求值, 得到应用表达式的值.")))
   (P "使用传名调用时, 同样的表达式在同样的环境中求值. 但操作数" (Seq $r_1 $r_n)
      "的求值将在较晚的时候发生, 并且发生的次数可能不同. 具体来说, 每个操作数" $r_i
      "不是在步骤 (3) 之前求值, 而是在步骤 (3) 期间每当它的值" $a_i
      "被实际使用时 (作为要应用的函数, 决定分支的布尔值, 或者原始运算的参数) 都被重复求值.")
   (P "乍看起来, 由于在同一个环境中对同一个表达式求值总是产生相同的效果, "
      "纯应用式语言中程序的结果似乎应当不受应用顺序改变的影响 "
      "(尽管显然, 传名调用中出现的操作数的重复求值可能极其低效). 但这忽视了" (Q "重复")
      "可能意味着" (Q "从不") "的可能性. 在" (ap $r_0 (tu0 $r_1 $..h $r_n)) "的求值的步骤 (3) 中, "
      "可能发生某些参数" $a_i "从未被使用的情况, 于是在传名调用之下相应的操作数" $r_i
      "将永远不会被求值. 现在假设这些" $r_i "中某一个的求值永不终止 (或者给出错误停机). "
      "那么原来的应用表达式的求值在传名调用之下会终止, 而在传值调用之下不会. 简而言之, "
      "当被应用的函数不依赖于它的某些参数, 而相应的操作数又是不终止的时候, "
      "改变应用顺序就可能影响应用表达式的值.")
   (P "(在ALGOL中, 传值调用与传名调用的区别还涉及" (Q "强制约定")
      "的变化. 然而, 在没有赋值的情况下, 这一变化是无关紧要的.)")
   (P "在被定义语言中, 我们将只考虑使用传值调用, 但在定义语言中, 我们将考虑两种应用顺序. "
      "特别地, 我们将探究上述情形是否会在我们的解释器中出现, "
      "从而使得改变定义语言中的应用顺序可能影响被定义语言的意义.")
   (P "我们现在引入一些其他种类的表达式. 如果" (&cm $r_p $r_c $r_a) "是表达式, 那么"
      (If $r_p $r_c $r_a) "是一个" (Em "简单条件表达式") ", 它的" (Em "前提") "是" $r_p ", "
      (Em "结论") "是" $r_c ", " (Em "备选项") "是" $r_a ". 条件表达式在环境" $e
      "中的求值从在同一个环境中对它的前提" $r_p "求值开始. 然后, 根据前提的值是" $true:kw
      "还是" $false:kw ", 条件表达式的值通过在" $e "中对结论" $r_c "或备选项" $r_a
      "求值而得到. 前提的任何其他值都会引起错误停机.")
   (P "使用一种类似LISP的记号来表示" (Q "多重") "条件表达式也很方便. 如果" (Seq $r_p1 $r_pn) "和"
      (Seq $r_c1 $r_cn) "是表达式, 那么"
      (MB (tu0 (Arm $r_p1 $r_c1) (Arm $r_p2 $r_c2) $..h (Arm $r_pn $r_cn)))
      "{译注: 原文此处在" $r_p2 "之后多了一个逗号, 应为笔误.} 是一个" (Em "多重条件表达式")
      ", 它与下面的简单条件表达式序列意义相同:"
      (MB (: (Sp $if:kw $r_p1 $then:kw $r_c1 $else:kw $if:kw $r_p2 $then:kw $r_c2 $else:kw $..c
                 $if:kw $r_pn $then:kw $r_cn $else:kw $error:kw)
             $.)))
   (P "接下来, 我们引入一种 (源于Landin " (Cites 7) " 的) 表达式, 它类似于ALGOL中的分程序. 如果"
      (Seq $x_1 $x_n) "是变量, " (Seq $r_1 $r_n) "和" $r_b "是表达式, 那么"
      (MB (Sp $let:kw (&= $x_1 $r_1) $and:kw $..c $and:kw (&= $x_n $r_n) $in:kw $r_b))
      "是一个" (Em $let:kw "表达式") ", 它的" (Em "被声明变量") "是" (Seq $x_1 $x_n) ", "
      (Em "声明表达式") "是" (Seq $r_1 $r_n) ", " (Em "体") "是" $r_b ". (我们将每一对"
      (&= $x_i $r_i) "称为一个" (Em "声明") ".) " $let:kw "表达式在环境" $e
      "中的求值从在同一个环境中对它的声明表达式" $r_i "求值开始. 然后, " $let:kw
      "表达式的值通过在这样的环境中对它的体" $r_b "求值而得到: 该环境是" $e
      "的把每个被声明变量" $x_i "绑定到相应声明表达式" $r_i "的值的扩展.")
   (P "应当注意, 扩展后的环境只影响体的求值, 不影响声明表达式的求值. 例如, 在一个把" $x
      "绑定到" $4 "的环境中, " (Sp $let:kw (&= $x (&+ $x $1)) $and:kw (&= $y (&- $x $1)) $in:kw
                                  (: $x $c* $y))
      "的值是" (Mn "15") ". 因此, " $let:kw "表达式不能 (至少不能直接) 用来定义递归函数. 例如, 人们可能期望"
      (MB (Sp $let:kw (&= $f (Lam $x (If (&= $x $0) $1 (: $x $c* (app $f (&- $x $1)))))) $in:kw $..c))
      "会创建一个扩展环境, 在其中" $f "被绑定到一个 (计算阶乘的) 递归函数. 但实际上, 声明表达式内部"
      $f "的出现不会" (Q "感受到") $f "到声明表达式的值的绑定, 所以得到的函数不会递归地调用自己.")
   (P "为了克服这个问题, 我们引入第二种类似分程序的表达式. 如果" (Seq $x_1 $x_n) "是变量, "
      (Seq $ell_1 $ell_n) "是" $lambda "表达式, " $r_b "是表达式, 那么"
      (MB (Sp $letrec:kw (&= $x_1 $ell_1) $and:kw $..c $and:kw (&= $x_n $ell_n) $in:kw $r_b))
      "是一个" (Em "递归" $let:kw "表达式") ", 它的" (Em "被声明变量") "是" (Seq $x_1 $x_n) ", "
      (Em "声明表达式") "是" (Seq $ell_1 $ell_n) ", " (Em "体") "是" $r_b ". 递归" $let:kw
      "表达式在环境" $e "中的值, 通过在满足以下性质的环境" $e^ "中对它的体求值而得到: " $e^ "是" $e
      "的扩展, 它把每个被声明变量" $x_i "绑定到在环境" $e^ "中对相应的声明" $lambda "表达式" $ell_i
      "求值所得到的函数.")
   (P "性质" (Q $e^ "是" $..h "在环境" $e^ "中") "中存在一种循环, 这是递归的特征, 它妨碍这一性质成为"
      $e^ "的显式定义. 为了严格起见, 我们必须证明确实存在满足这一性质的环境, "
      "并且还要处理这个环境可能不唯一的可能性. 达到这种严格性所需的数学技术超出了本文的范围 "
      (Cites 22 12 13 14 15) ". 然而, 我们最终将导出一个更显式地定义递归" $let:kw "表达式的解释器.")
   (P "(可以通过允许任意的声明表达式来推广递归" $let:kw "表达式. 我们选择不这样做, "
      "因为这种推广会使某些定义性解释器复杂得多, 而且这种推广也不是唯一的.)")
   (P "为了保持一般性, 我们避免了规定可以作为表达式求值结果出现的数据的集合 "
      "(只断言了这个集合应当包含函数以及布尔值" $true:kw "和" $false:kw
      "). 然而, 显然我们的语言必须包含用于操纵这些数据的基本 (即内建的) 运算和测试. 例如, "
      "如果整数要作为数据出现, 我们至少需要一个递增运算和一个整数相等的测试. "
      "更可能的是, 我们会想要所有常用的算术运算和测试. 如果要使用某种形式的结构化数据, "
      "我们就需要构造和分析这些结构的运算, 以及对它们分类的测试.")
   (P "无论数据的具体性质如何, 有三种方式可以把基本运算和测试引入我们的应用式语言:"
      (Ol (Li "我们可以引入表示基本函数的常量 (这些函数的应用将执行基本运算和测试).")
          (Li "我们可以引入表示基本函数的预定义变量. 这些变量与常量的区别在于, "
              "程序员可以用他自己的声明重新定义它们. 它们是通过引入一个初始环境来规定的, "
              "这个初始环境用于整个程序的求值, 它把预定义变量绑定到它们的函数值.")
          (Li "我们可以引入特殊的表达式, 它们的求值将执行基本运算和测试. "
              "由于大多数编程语言 (以及数学记号) 都使用这种方式, "
              "我们将经常不加解释地使用算术表达式和布尔表达式的常见形式.")))
   (H2. "被定义语言")
   (P "尽管我们的定义语言将使用上一章描述的所有特性, 以及适当的基本运算和测试, "
      "但被定义语言将受到相当多的限制, 以避免在一篇入门性的论文中显得不合适的复杂情况. 具体来说:"
      (Ol (Li "函数将限于单个参数. 因此所有应用表达式都只有一个操作数, 所有" $lambda
              "表达式都只有一个形式参数.")
          (Li "只使用传值调用.")
          (Li "只使用简单条件表达式.")
          (Li "排除非递归的" $let:kw "表达式.")
          (Li "所有递归" $let:kw "表达式都只包含一个声明.")
          (Li "值将是整数, 布尔值和函数. 仅有的基本运算和测试是对整数递增以及测试整数相等的函数, "
              "分别由预定义变量" $succ "和" $equal "表示.")))
   (P "读者可以相信这样的保证: 这些限制将消除各种繁琐的复杂情况, 而不会回避任何在智识上重要的问题. "
      "的确, 除了少数例外, 被排除的特性都可以视为句法糖, 即它们可以定义为受限语言中表达式的缩写 "
      (Cites 7 4) ".")
   (H2. "抽象句法")
   (P "我们现在把注意力转向定义语言. 为了能够编写解释器, 定义语言中使用的值必须包括被定义语言的表达式. "
      "乍看起来, 这提示我们应当使用字符串作为表示表达式的值, 但这种方法会使我们陷入文法和句法分析的问题, "
      "这些问题超出了本文的范围. (文献 " (Cites 23) " 包含了对这些问题的出色综述.)")
   (P "相反, 我们使用最初由McCarthy " (Cites 24) " 提出的" (Em "抽象句法")
      "方法. 在这种方法中, 我们假设程序" (Q "实际上") "是抽象的, 层次结构化的数据对象, "
      "而人们实际读入计算机的字符串只是这些抽象对象的表示 (与数字串是整数的表示是同一个意义上的). "
      "因此文法和句法分析的问题可以作为" (Q "输入编辑") "搁置一旁. (当然, 这并没有消除这些问题, "
      "但它把这些问题与语义考虑清楚地分开了. 例如, 参见Wozencraft和Evans " (Cites 25) ".)")
   (P "剩下的是两个密切相关的问题: 如何定义抽象表达式 (以及解释器要使用的其他结构化数据) 的集合, "
      "以及如何定义构造, 分析和分类这些对象的基本函数. 这两个问题都通过引入三种形式的抽象句法方程来解决. "
      "(更复杂的被定义语言将需要对抽象句法作更复杂的处理, 例如文献 " (Cites 18)
      " 中给出的那样.) 在这些方程中, 大写字母串表示集合, 小写字母串表示基本函数.")
   (P "令" (&cm $S_0 $S_1 $..h $S_n) "是大写字母串, " (Seq $a_1 $a_n) "是小写字母串. 那么形如"
      (MB (&= $S_0 (Rcd (Fld $a_1 $S_1) $..h (Fld $a_n $S_n))))
      "的" (Em "记录方程") "蕴含:"
      (Ol (Li $S_0 "是一个集合, 与任何其他由记录方程定义的集合不相交, 它的成员是有" $n
              "个字段的记录, 其中第" $i "个字段的值属于集合" $S_i ". (在数学上, " $S_0
              "是一个与笛卡儿积" (: $S_1 $c* $..c $c* $S_n) "一一对应的不相交集合.)")
          (Li "每个" $a_i " (是一个预定义变量, 它) 表示一个" (Em "选择函数") ", 该函数接受" $S_0
              "的一个成员并产生它的第" $i "个字段值.")
          (Li "令" $s_0 "是把" $S_0 "的每个字符都变为小写所得到的字符串. 那么" (: $s_0 (It "?"))
              "表示" (Em "分类函数") ", 它测试其参数是否属于" $S_0 ", 而" (: (It "mk-") $s_0)
              "表示有" $n "个参数 (分别属于集合" (Seq $S_1 $S_n) ") 的" (Em "构造函数")
              ", 它由字段值创建" $S_0 "中的一个记录.")))
   (P "例如, 记录方程"
      (MB (&= $APPL (Rcd (Fld $opr $EXP) (Fld $opnd $EXP))))
      "蕴含: 应用表达式 (即APPL的一个成员) 是一个两字段的记录, 它的两个字段值都是表达式 (即EXP的成员). "
      "它还蕴含: " $opr "和" $opnd "是选择函数, 分别产生应用表达式的第一个和第二个字段值; "
      $appl? "是一个分类函数, 它测试一个值是否是应用表达式; 而" $mk-appl
      "是一个二元构造函数, 它由字段值构造一个应用表达式. 显然, 如果" $r_1 "和" $r_2 "是表达式, 那么"
      (MB (Tab "right center left"
               (list (app $opr (appl $mk-appl $r_1 $r_2)) $= $r_1)
               (list (app $opnd (appl $mk-appl $r_1 $r_2)) $= (: $r_2 $cm))))
      "并且如果" (app $appl? $r) "为" $true:kw ", 那么"
      (MB (: (&= (appl $mk-appl (app $opr $r) (app $opnd $r)) $r) $.)))
   (P "其余两种形式的抽象句法方程是" (Em "并方程") ":"
      (MB (: (&= $S_0 (&cup $S_1 $..c $S_n)) $cm))
      "它蕴含" $S_0 "是集合" (Seq $S_1 $S_n) "的并; 以及" (Em "函数方程") ":"
      (MB (: (&= $S_0 (Fn $S_1 $..h $S_n $S_r)) $cm))
      "它蕴含" $S_0 "是接受" (Seq $S_1 $S_n) "中的参数并产生" $S_r "中的结果的" $n
      "元函数的集合. (更精确地说, " $S_0 "是具有如下性质的" $n "元函数" $f "的集合: 如果" $f
      "被应用于集合" (Seq $S_1 $S_n) "中的参数, 并且" $f "终止而没有错误停机, 那么" $f
      "的结果属于" $S_r ".)")
   (P "我们现在可以用这几种形式的抽象句法方程来定义我们的解释器所使用的主要数据集合, "
      "即被定义语言的表达式的集合EXP:"
      (MB (Lines (&= $EXP (&cup $CONST $VAR $APPL $LAMBDA $COND $LETREC))
                 (&= $APPL (Rcd (Fld $opr $EXP) (Fld $opnd $EXP)))
                 (&= $LAMBDA (Rcd (Fld $fp $VAR) (Fld $body $EXP)))
                 (&= $COND (Rcd (Fld $prem $EXP) (Fld $conc $EXP) (Fld $altr $EXP)))
                 (: (&= $LETREC (Rcd (Fld $dvar $VAR) (Fld $dexp $LAMBDA) (Fld $body $EXP))) $.)))
      "用自然语言来说 (繁琐但相当准确), 一个表达式 (即EXP的成员) 是以下之一:"
      (Ol (Li "一个常量 (CONST的成员),")
          (Li "一个变量 (VAR的成员),")
          (Li "一个应用表达式 (APPL的成员), 它由一个称为它的运算符的表达式 (由基本函数" $opr
              "选出) 和一个称为它的操作数的表达式 (由" $opnd "选出) 组成,")
          (Li "一个" $lambda "表达式 (LAMBDA的成员), 它由一个称为它的形式参数的变量 (由" $fp
              "选出) 和一个称为它的体的表达式 (由" $body "选出) 组成,")
          (Li "一个条件表达式 (COND的成员), 它由一个称为它的前提的表达式 (由" $prem
              "选出), 一个称为它的结论的表达式 (由" $conc "选出) 和一个称为它的备选项的表达式 (由"
              $altr "选出) 组成,")
          (Li "一个递归" $let:kw "表达式 (LETREC的成员), 它由一个称为它的被声明变量的变量 (由"
              $dvar "选出), 一个称为它的声明表达式的" $lambda "表达式 (由" $dexp
              "选出), 以及一个称为它的体的表达式 (由" $body "选出) 组成.")))
   (P "我们有意没有规定集合CONST和VAR. 对于CONST, 我们只假设存在一个基本函数" $const?
      ", 它测试其参数是否是常量, 以及一个基本函数" $evcon ", 它把每个常量映射到它所表示的值. "
      "对于VAR, 我们假设存在一个基本函数" $var? ", 它测试其参数是否是变量, "
      "变量之间可以测试相等 (是变量本身的相等, 而不是它们的值的相等), "
      "并且有两个特定的变量由带引号的字符串" (Str "succ") "和" (Str "equal") "表示.")
   (P "我们还必须定义解释器将要使用的另外两个数据集合的抽象句法. 第一个是被定义语言的值的集合VAL:"
      (MB (Lines (&= $VAL (&cup $INTEGER $BOOLEAN $FUNVAL))
                 (: (&= $FUNVAL (Fn $VAL $VAL)) $.)))
      "必须小心, 不要混淆被定义语言和定义语言中的值. 严格地说, VAL是定义语言的值的一个子集, 其成员"
      (Em "表示") "被定义语言的值. 然而, 由于定义语言所提供的值的种类比被定义语言丰富, "
      "我们得以用同一个定义语言的值来表示每个被定义语言的值. 在我们后面的解释器中, 这种情况将会改变, "
      "那时就会更明显地看出VAL是一个值的表示的集合.")
   (P "最后, 我们必须定义环境的集合ENV. 由于环境的用途是规定绑定到每个变量的值, "
      "最简单的方法是假设环境是一个从变量到值的函数, 即"
      (MB (: (&= $ENV (Fn $VAR $VAL)) $.)))
   (P "在我们将要给出的各个解释器中, 每个变量都将取值于某个由抽象句法方程定义的集合. "
      "为了清楚起见, 我们将对不同的集合使用不同的变量, 总结在下表中:"
      (CTable
       (Row "变量" "取值范围" "变量" "取值范围")
       (Row $r "EXP" (Span $e " " $e^) "ENV")
       (Row (Span $x " " $z) "VAR" (Span $c " " $c^) "CONT")
       (Row $ell "LAMBDA" (Span $m " " $m^ " " $m^^) "MEM")
       (Row (Span $a " " $b) "VAL" $rf "REF")
       (Row $f "FUNVAL" $n "INTEGER"))
      "(集合CONT, MEM和REF将在后面定义.)")
   (H2. "一个元循环解释器")
   (P "我们的第一个解释器是对我们已经给出的非形式语言定义的直接转写. 它的核心组成部分是一个函数"
      $eval ", 它产生表达式" $r "在环境" $e "中的值:"
      (MB (Prog
           (Ln (&= $eval (Lam0 (tu0 $r $e))) "I.1")
           (Blk 1
                (Ln (: (Arm (app $const? $r) (app $evcon $r)) $cm) "I.2")
                (Ln (: (Arm (app $var? $r) (app $e $r)) $cm) "I.3")
                (Ln (: (Arm (app $appl? $r) (ap (@ (Ev $opr_r $e)) (@ (Ev $opnd_r $e)))) $cm) "I.4")
                (Ln (: (Arm (app $lambda? $r) (appl $evlambda $r $e)) $cm) "I.5")
                (Ln (Arm (app $cond? $r) (Sp $if:kw (Ev $prem_r $e))) "I.6")
                (Ln (Ind 2 (Sp $then:kw (Ev $conc_r $e) $else:kw (: (Ev $altr_r $e) $cm))) "I.7")
                (Ln (Arm (app $letrec? $r) (Sp $letrec:kw (: $e^ $=))) "I.8")
                (Ln (Ind 4 (Dline (Lam $x (If (&= $x $dvar_r) (appl $evlambda $dexp_r $e^) (app $e $x)))))
                    "I.9")
                (Ln (Ind 2 (Sp $in:kw (Ev $body_r $e^))) "I.10"))
           (Ln (&= $evlambda (Sp (Lam0 (tu0 $ell $e))
                                 (Uline (Lam $a (Ev (app $body $ell) (appl $ext (app $fp $ell) $a $e))))))
               "I.11")
           (Ln (&= $ext (Sp (Lam0 (tu0 $z $a $e)) (: (Dline (Lam $x (If (&= $x $z) $a (app $e $x)))) $.)))
               "I.12"))))
   (P "辅助函数" $evlambda "产生" $lambda "表达式" $ell "在环境" $e
      "中的值. (我们把它提取为一个单独的函数, 是因为它在第I.5行和第I.9行两处被调用.) 辅助函数" $ext
      "产生环境" $e "的把变量" $z "绑定到值" $a "的扩展. 应当注意, 在递归" $let:kw
      "表达式的求值中 (第I.8行到第I.10行), 扩展环境" $e^ "的定义中的循环是通过把" $e^
      "做成一个递归函数来处理的. (然而, 这是一个相当不寻常的递归函数, 它不调用自己, 而是调用另一个函数"
      $evlambda ", 并把自己作为参数提供给后者.)")
   (P "函数" $eval "没有定义预定义变量的意义. 为此, 我们引入" (Q "主") "函数" $interpret
      ", 它使一个完整的程序" $r "在初始环境" $initenv
      "中求值, 该初始环境把每个预定义变量映射到相应的基本函数:"
      (MB (Prog
           (Ln (&= $interpret (Lam $r (Ev $r $initenv))) "I.13")
           (Ln (&= $initenv (Dline (Lam0 $x))))
           (Blk 1 #:post $.
                (Ln (: (Dline $x=succ $->) (Uline (Lam $a (app $succ $a))) $cm (Dline $..h)) "I.14")
                (Ln (: (Dline $..h $x=equal $->) (Uline (Lam $a (Uline (Lam $b (appl $equal $a $b))))))
                    "I.15")))))
   (P "在最后一行中, 我们使用了一个称为柯里化 (以逻辑学家H. Curry命名) 的技巧, "
      "来解决在一个所有函数都必须接受单个参数的语言中引入二元运算的问题. (审稿人评论说, 尽管"
      (Q "柯里化") "更可口 {译注: Currying与咖喱 (curry) 同音.}, 但" (Q "Sch&ouml;nfinkel化")
      "可能更准确.) 在被定义语言中, " $equal "是一个函数, 它接受单个参数" $a
      "并返回另一个函数, 后者又接受单个参数" $b "并根据是否" (&= $a $b) "返回" $true:kw "或"
      $false:kw ". 因此在被定义语言中, 人们会写" (ap (@ (app $equal $a)) (@ $b)) "而不是"
      (appl $equal $a $b) ".")
   (P "(我们的每个解释器都由一系列函数声明组成. 我们假设这些声明隐式地嵌入在一个递归" $let:kw
      "表达式中, 其体为" (app $interpret $R) ", 其中" $R "是要解释的程序.)")
   (P "我们造了" (Q "元循环") "这个词来表示这个解释器的基本特征: "
      "它用定义语言的相应特性来定义被定义语言的每个特性. 例如, 当" $eval
      "被应用于被定义语言的一个应用表达式 (" $lambda "表达式, 条件表达式, 递归" $let:kw
      "表达式) 时, 它对定义语言中的一个应用表达式 (" $lambda "表达式, 条件表达式, 递归" $let:kw
      "表达式) 求值. 类似地, 初始环境用定义语言中相同的函数来定义被定义语言的基本函数.")
   (P "在某种意义上, 这种情况并非不可取. 对于已经透彻而正确地理解了定义语言的读者来说, "
      "元循环定义将提供对被定义语言的简洁而完整的描述. "
      "(当然, 当被定义语言是定义语言的一个子集时, 这是一个相当空洞的成就.) "
      "问题在于, 对定义语言的任何误解都可能原封不动地带到被定义语言中. 例如, "
      "如果我们假设在定义语言中函数" $succ "把整数减一, 或者条件表达式在前提的值为非布尔值时与为"
      $false:kw "时给出相同的结果, 那么上面的解释器将使我们对被定义语言作出同样的假设.")
   (P "这些特定的困难很容易克服; 我们可以用初等数学来定义" $succ
      "这样的函数, 并且可以插入对错误值的显式测试. 但对元循环有三点严重得多的反对意见:"
      (Ol (Li "元循环解释器没有对高阶函数的本质给出多少启示. 为此, "
              "我们更希望有一个用一阶定义语言写成的高阶被定义语言的解释器.")
          (Li "改变定义语言中使用的应用顺序会引起被定义语言中的类似改变. 为了看清这一点, 假设"
              $eval "被应用于被定义语言的一个应用表达式" (app $r_0 $r_1) ". 那么" $eval
              "的结果将通过在定义语言中对应用表达式 (第I.4行)"
              (MB (ap (@ (Ev $r_0 $e)) (@ (Ev $r_1 $e))))
              "求值而得到. 如果定义语言中使用传值调用, 那么" (Ev $r_1 $e) "将在" (Ev $r_0 $e)
              "的函数值被应用之前求值. 但对" (Ev $r_1 $e) "求值解释的是" $r_1 "的求值, 而应用"
              (Ev $r_0 $e) "的值解释的是" $r_0 "的值的应用. 因此就被定义语言而言, " $r_1 "将在" $r_0
              "的值被应用之前求值, 即被定义语言中将使用传值调用."
              (P "另一方面, 如果定义语言中使用传名调用, 那么" (Ev $r_0 $e)
                 "一经求值, 其函数值的应用就会开始, 而操作数" (Ev $r_1 $e)
                 "只有在 (并且如果) 被应用的函数依赖于它的值时才会被求值. 就被定义语言而言, " $r_0
                 "一经求值, " $r_0 "的值的应用就会开始, 而操作数" $r_1
                 "只有在 (并且如果) 被应用的函数依赖于它的值时才会被求值, 即被定义语言中将使用传名调用."))
          (Li "假设我们希望通过引入标签和跳转 (包括跳出分程序) 这些命令式特性来扩展被定义语言. "
              "就目前所知, 不可能直接扩展元循环定义来容纳这些特性 (除非在定义语言中引入类似的特性).")))
   (P "在下面几章中, 我们将发展元循环解释器的若干变换, 它们将解决这些反对意见中的前两点. "
      "然后我们会发现, 为解决第二点反对意见而设计的变换也解决了第三点.")
   (P "应当强调, 尽管这些变换的动机来自它们在解释器上的应用, "
      "但它们实际上适用于用定义语言写成的任何程序, 并且它们的有效性完全取决于定义语言的性质.")
   (H2. "高阶函数的消除")
   (P "我们的第一个任务是修改元循环解释器, 使得构成这个解释器的函数都不接受函数作为参数, "
      "也不产生函数作为结果. 考察抽象句法可以看出, 如果我们能把FUNVAL和ENV这两个集合替换为非函数的值的集合, "
      "这一目标就能达到. 具体来说, 这些集合的新成员将是" (Em "表示") "函数的记录.")
   (P "我们首先考虑集合FUNVAL. 由于这个集合的新成员将是记录而不是函数, "
      "我们不能再把这些成员直接应用于参数. 相反, 我们将引入一个新函数" $apply ", 它将"
      (Q "解释") "FUNVAL的新成员. 具体来说, 如果" $f_new "是FUNVAL中表示函数" $f_old
      "的一个记录, 并且" $a "是VAL的任意成员, 那么" (appl $apply $f_new $a) "将产生与"
      (app $f_old $a) "相同的结果. 暂时假设我们能够定义" $apply ", 我们必须把FUNVAL的成员 (对参数"
      $a ") 的每次应用替换为" $apply " (对FUNVAL的该成员和参数" $a ") 的应用. "
      "事实上, 唯一这样的应用出现在第I.4行, 它必须变为"
      (MB (Prog (Ln (: (Arm (app $appl? $r) (appl $apply (Ev $opr_r $e) (Ev $opnd_r $e))) $.)
                    "I.4&prime;"))))
   (P "为了决定FUNVAL的新成员的形式, 我们回想: 每当一个函数是通过对" $lambda
      "表达式求值而得到的, 这个函数就由两项信息决定: (1) " $lambda "表达式本身, 以及 (2) "
      "在对它求值时绑定到该" $lambda "表达式的全局变量的值. 显然这两项信息足以表示这个函数. "
      "这提示我们, 新的集合FUNVAL应当是若干不相交的记录集合的并, 每个其值属于旧FUNVAL的" $lambda
      "表达式对应一个集合, 并且每个记录的字段应当包含相应" $lambda "表达式的全局变量的值.")
   (P "事实上, 元循环解释器包含四个产生FUNVAL成员的" $lambda
      "表达式 (用实线下划线标出). 下表给出了它们的位置和全局变量, 以及定义表示它们的值的新记录集合的方程. "
      "(我们所选择的集合名和选择函数名的含义, 将在我们讨论这些实体在被定义语言的解释中的作用时变得明显.)"
      (CTable
       (Row "位置" "全局变量" "新的记录方程")
       (Row "I.11" (Span $ell " " $e) (&= $CLOSR (Rcd (Fld $lam $LAMBDA) (Fld $en $ENV))))
       (Row "I.14" "无" (&= $SC (Rcd)))
       (Row "I.15 (外层)" "无" (&= $EQ1 (Rcd)))
       (Row "I.15 (内层)" $a (&= $EQ2 (Rcd (Fld $arg1 $VAL)))))
      "因此新的集合FUNVAL将是"
      (MB (: (&= $FUNVAL (&cup $CLOSR $SC $EQ1 $EQ2)) $cm))
      "而" $apply "的整体结构将是:"
      (MB (Prog
           (Ln (&= $apply (Lam0 (tu0 $f $a))))
           (Blk 1 #:post $.
                (Ln (: (Arm (app $closr? $f) $..c) $cm))
                (Ln (: (Arm (app $sc? $f) $..c) $cm))
                (Ln (: (Arm (app $eq1? $f) $..c) $cm))
                (Ln (Arm (app $eq2? $f) $..c))))))
   (P "我们剩下的任务是把这四个用实线下划线标出的" $lambda
      "表达式中的每一个替换为适当的记录创建运算, 并在" $apply
      "的各分支中插入解释相应记录的表达式. 第I.11行中的" $lambda
      "表达式必须替换为一个表达式, 它创建一个包含全局变量" $ell "和" $e "的值的CLOSR记录:"
      (MB (Prog (Ln (&= $evlambda (Sp (Lam0 (tu0 $ell $e)) (: (appl $mk-closr $ell $e) $.)))
                    "I.11&prime;"))))
   (P "现在" (appl $apply $f $a) "必须产生把" $f "所表示的函数应用于参数" $a "的结果. 当" $f
      "是一个CLOSR记录时, 这个结果可以通过在适当的环境中对被替换的" $lambda "表达式的体"
      (MB (Ev (app $body $ell) (appl $ext (app $fp $ell) $a $e)))
      "求值而得到. 这个环境必须把被替换的" $lambda "表达式的形式参数" $a "绑定到" $a
      "的值, 并且必须把该" $lambda "表达式的全局变量" $ell "和" $e "绑定到与创建CLOSR记录" $f
      "时所在的环境相同的值. 由于后者的值存储在" $f "的字段中, 我们有:"
      (MB (Prog
           (Ln (&= $apply (Lam0 (tu0 $f $a))))
           (Blk 1 #:post $.
                (Ln (Arm (app $closr? $f)
                         (Sp $let:kw (And (&= $a $a) (&= $ell (app $lam $f)) (&= $e (app $en $f))))))
                (Ln (Ind 2 (Sp $in:kw (: (Ev (app $body $ell) (appl $ext (app $fp $ell) $a $e)) $cm))))
                (Ln $..h)))))
   (P "(在这一特殊情形中, 但不是一般情形, 声明" (&= $a $a) "是不必要的, 因为被替换的" $lambda
      "表达式的形式参数和" $apply "的第二个形式参数是同一个变量. 从现在起, 我们将省略这种空洞的声明.)")
   (P "对第I.14行中的" $lambda "表达式以及第I.15行中外层的" $lambda
      "表达式作类似的处理 (由于没有全局变量而有所简化), 得到:"
      (MB (Prog
           (Ln (&= $initenv (Dline (Lam0 $x))))
           (Blk 1
                (Ln (: (Dline $x=succ $-> (app $mk-sc)) $cm (Dline $..h)) "I.14&prime;")
                (Ln (Dline $..h $x=equal $-> (app $mk-eq1)) "I.15&prime;"))))
      "和"
      (MB (Prog
           (Ln (&= $apply (Lam0 (tu0 $f $a))))
           (Blk 1 #:post $.
                (Ln (Arm (app $closr? $f)
                         (Sp $let:kw (And (&= $ell (app $lam $f)) (&= $e (app $en $f))))))
                (Ln (Ind 2 (Sp $in:kw (: (Ev (app $body $ell) (appl $ext (app $fp $ell) $a $e)) $cm))))
                (Ln (: (Arm (app $sc? $f) (app $succ $a)) $cm))
                (Ln (: (Arm (app $eq1? $f) (Uline (Lam $b (appl $equal $a $b)))) $cm))
                (Ln (Arm (app $eq2? $f) $..c))))))
   (P "最后, 我们必须替换原来作为第I.15行中内层表达式出现的" $lambda "表达式. 尽管我们已经把这个表达式移到了"
      $apply "的体中 (因为它是一个先前被替换的" $lambda
      "表达式的体), 但同样的基本处理可以应用于这个新的出现, 得到:"
      (MB (Prog
           (Ln (&= $apply (Lam0 (tu0 $f $a))))
           (Blk 1 #:post $.
                (Ln (Arm (app $closr? $f)
                         (Sp $let:kw (And (&= $ell (app $lam $f)) (&= $e (app $en $f))))))
                (Ln (Ind 2 (Sp $in:kw (: (Ev (app $body $ell) (appl $ext (app $fp $ell) $a $e)) $cm))))
                (Ln (: (Arm (app $sc? $f) (app $succ $a)) $cm))
                (Ln (: (Arm (app $eq1? $f) (app $mk-eq2 $a)) $cm))
                (Ln (Arm (app $eq2? $f)
                         (Sp $let:kw (And (&= $b $a) (&= $a (app $arg1 $f))) $in:kw (appl $equal $a $b)))))))
      "(注意, 在这种情形中, 关联形式参数的声明不是空洞的.)")
   (P "把FUNVAL从函数的集合转换为记录的集合的整个变换, 是通过诉诸对定义语言的理解而非形式地论证的, "
      "并不考虑被变换的特定程序的意义或用途. 但现在, 从FUNVAL中不同种类的记录在被定义语言的解释中"
      "所起的作用来考察它们, 是很有启发性的. 集合CLOSR中的记录表示通过对被定义语言程序中出现的" $lambda
      "表达式求值而产生的函数值. 它们等价于LISP中称为" (Em "FUNARG三元组") "的对象和Landin "
      (Cites 7) " 的工作中的" (Em "闭包") ". 单元素集合SC和EQ1中的唯一记录表示基本函数" $succ "和"
      $equal ". 最后, EQ2中的记录表示把" $equal "应用于一个参数所创建的函数.")
   (P "可以用类似的变换来" (Q "去函数化") "环境的集合ENV. 为了解释ENV的新成员, 我们将引入一个解释性函数"
      $get ", 它具有如下性质: 如果" $e_new "表示环境" $e_old ", 并且" $x "是VAR的成员, 那么"
      (&= (appl $get $e_new $x) (app $e_old $x)) ". " $get
      "的应用必须插入到解释器中把环境应用于变量的三个位置 (在第I.3行, 第I.9行和第I.12行):"
      (MB (Prog
           (Ln (Ind 2 (: (Arm (app $var? $r) (appl $get $e $r)) $cm)) "I.3&prime;")
           (Ln (Ind 4 $..v))
           (Ln (Ind 4 (Dline (Lam $x (If (&= $x $dvar_r) (appl $evlambda $dexp_r $e^) (appl $get $e $x)))))
               "I.9&prime;")
           (Ln (Ind 4 $..v))
           (Ln (&= $ext (Sp (Lam0 (tu0 $z $a $e))
                            (: (Dline (Lam $x (If (&= $x $z) $a (appl $get $e $x)))) $.)))
               "I.12&prime;"))))
   (P "接下来, 有三个产生环境的" $lambda
      "表达式; 它们用虚线下划线标出, 我们在先前的变换中小心地保留了这些下划线. "
      "下表给出了它们的位置和全局变量, 以及定义表示它们的值的新记录集合的方程:"
      (CTable
       (Row "位置" "全局变量" "新的记录方程")
       (Row "I.14&prime;-15&prime;" "无" (&= $INIT (Rcd)))
       (Row "I.12&prime;" (Span $z " " $a " " $e) (&= $SIMP (Rcd (Fld $bvar $VAR) (Fld $bval $VAL) (Fld $old $ENV))))
       (Row "I.9&prime;" (Span $r " " $e " " $e^)
            (&= $REC (Rcd (Fld $letx $LETREC) (Fld $old $ENV) (Fld $new $ENV)))))
      "因此新的环境表示的集合是:"
      (MB (: (&= $ENV (&cup $INIT $SIMP $REC)) $.))
      "替换这三个产生环境的" $lambda "表达式, 得到:"
      (MB (Prog
           (Ln (Ind 2 (Arm (app $letrec? $r) (Sp $letrec:kw (&= $e^ (appl $mk-rec $r $e $e^)) $..c)))
               "I.8-9&Prime;")
           (Ln (Ind 4 $..v))
           (Ln (&= $ext (Sp (Lam0 (tu0 $z $a $e)) (appl $mk-simp $z $a $e))) "I.12&Prime;")
           (Ln (Ind 4 $..v))
           (Ln (: (&= $initenv (app $mk-init)) $cm) "I.14&Prime;-15&Prime;")))
      "而解释环境的函数是:"
      (MB (Prog
           (Ln (&= $get (Lam0 (tu0 $e $x))))
           (Blk 1 #:post $.
                (Ln (: (Arm (app $init? $e)
                            (tu0 (Arm $x=succ (app $mk-sc)) (Arm $x=equal (app $mk-eq1))))
                       $cm))
                (Ln (Arm (app $simp? $e)
                         (Sp $let:kw (And (&= $z (app $bvar $e)) (&= $a (app $bval $e)) (&= $e (app $old $e))))))
                (Ln (Ind 2 (Sp $in:kw (: (If (&= $x $z) $a (appl $get $e $x)) $cm))))
                (Ln (Arm (app $rec? $e)
                         (Sp $let:kw (And (&= $r (app $letx $e)) (&= $e (app $old $e)) (&= $e^ (app $new $e))))))
                (Ln (Ind 2 (Sp $in:kw (If (&= $x $dvar_r) (appl $evlambda $dexp_r $e^) (appl $get $e $x)))))))))
   (P "但现在我们面临一个新的问题. 通过消除第I.9&prime;行中的" $lambda "表达式, 我们创建了一个递归"
      $let:kw "表达式"
      (MB (Sp $letrec:kw (&= $e^ (appl $mk-rec $r $e $e^)) $..c))
      "它违反了定义语言的结构, 因为它的声明子表达式不再是一个" $lambda
      "表达式. 然而, 这个不合法的构造仍然有一个明显的直觉性解释: 它把" $e^ "绑定到一个" (Q "循环")
      "记录, 该记录的最后一个字段是 (指向) 这个记录本身 (的指针).")
   (P "如果我们接受这一解释, 那么每当" $e "是REC的成员时, 我们都有" (&= (app $new $e) $e)
      ". 这使我们可以把" (app $new $e) "的唯一出现替换为" $e ", 于是" $get "的倒数第二行变为:"
      (MB (: (Arm (app $rec? $e)
                  (Sp $let:kw (And (&= $r (app $letx $e)) (&= $e (app $old $e)) (&= $e^ $e)) $..c))
             $.))
      "但现在我们的程序不再包含对循环的" $new "字段的任何引用, 所以这些字段可以从REC中的记录里删除. "
      "于是REC的记录方程化简为:"
      (MB (: (&= $REC (Rcd (Fld $letx $LETREC) (Fld $old $ENV))) $cm))
      "而那个冒犯性的递归" $let:kw "表达式变为:"
      (MB (Prog (Ln (: (Arm (app $letrec? $r) (Sp $let:kw (&= $e^ (appl $mk-rec $r $e)) $..c)) $.)
                    "I.8&prime;-9&tprime;"))))
   (P "此时, 一旦我们把各个变换产生的零碎部分收集起来, 我们就会得到一个不再包含任何高阶函数的解释器. "
      "然而, 作一些简化是方便的:"
      (Ol (Li $let:kw "表达式可以通过把声明表达式代入体中相应被声明变量的每次出现来消除.")
          (Li "第I.11&prime;行可以通过把" $evlambda "的出现替换为" $mk-closr "来消除.")
          (Li "第I.12&Prime;行可以通过把" $ext "的出现替换为" $mk-simp "来消除.")
          (Li "第I.14&Prime;-15&Prime;行可以通过把" $initenv "的出现替换为" (app $mk-init) "来消除."))
      "于是我们得到了第二个解释器:"
      (MB (Lines (&= $FUNVAL (&cup $CLOSR $SC $EQ1 $EQ2))
                 (&= $CLOSR (Rcd (Fld $lam $LAMBDA) (Fld $en $ENV)))
                 (&= $SC (Rcd))
                 (&= $EQ1 (Rcd))
                 (&= $EQ2 (Rcd (Fld $arg1 $VAL)))
                 (&= $ENV (&cup $INIT $SIMP $REC))
                 (&= $INIT (Rcd))
                 (&= $SIMP (Rcd (Fld $bvar $VAR) (Fld $bval $VAL) (Fld $old $ENV)))
                 (&= $REC (Rcd (Fld $letx $LETREC) (Fld $old $ENV)))))
      (MB (apply
           Prog
           (Ln (&= $interpret (Lam $r (Ev $r (app $mk-init)))) "II.1")
           (Ln (&= $eval (Lam0 (tu0 $r $e))) "II.2")
           (Blk 1
                (Ln (: (Arm (app $const? $r) (app $evcon $r)) $cm) "II.3")
                (Ln (: (Arm (app $var? $r) (appl $get $e $r)) $cm) "II.4")
                (Ln (: (Arm (app $appl? $r) (appl $apply (Ev $opr_r $e) (Ev $opnd_r $e))) $cm) "II.5")
                (Ln (: (Arm (app $lambda? $r) (appl $mk-closr $r $e)) $cm) "II.6")
                (Ln (Arm (app $cond? $r) (Sp $if:kw (Ev $prem_r $e))) "II.7")
                (Ln (Ind 2 (Sp $then:kw (Ev $conc_r $e) $else:kw (: (Ev $altr_r $e) $cm))) "II.8")
                (Ln (Arm (app $letrec? $r) (Ev $body_r (appl $mk-rec $r $e))) "II.9"))
           (Ln (&= $apply (Lam0 (tu0 $f $a))) "II.10")
           (Blk 1
                (Ln (Arm (app $closr? $f)) "II.11")
                (Ln (Ind 2 (: $closure-body $cm)) "II.12")
                (Ln (: (Arm (app $sc? $f) (app $succ $a)) $cm) "II.13")
                (Ln (: (Arm (app $eq1? $f) (app $mk-eq2 $a)) $cm) "II.14")
                (Ln (Arm (app $eq2? $f) (appl $equal (app $arg1 $f) $a)) "II.15"))
           (get-rows "II.16" "II.17" "II.18" '("II.19" "II.20")))))
   (P "正如对FUNVAL那样, 我们可以考察ENV中不同种类的记录在被定义语言的解释中所起的作用. "
      "INIT中的唯一记录没有子字段, 而SIMP和REC中的记录各有一个字段 (由" $old
      "选出) 是ENV的另一个成员. 因此, 我们的第二个解释器中的环境是线性表 "
      "(其中每个元素规定单个变量的绑定), 而INIT中的唯一记录充当空表.")
   (P "容易看出, " (appl $get $e $x) "在这样的表中查找变量" $x "的绑定. 当" $get
      "遇到SIMP中的记录时, 它把" $x "与" $bvar "字段比较, 如果匹配, 它就返回存储在" $bval
      "字段中的值. 当" $get "遇到REC中的记录时, 它把" $x "与" (app $dvar $letx_e) " (创建该绑定的递归"
      $let:kw "表达式的被声明变量) 比较, 如果匹配, 它就返回在环境" $e "中对" (app $dexp $letx_e)
      " (同一个递归" $let:kw "表达式的声明子表达式) 求值所得到的值. " $e "包含正在被" (Q "查找")
      "的这个绑定本身, 这一事实反映了递归的本质特征: 声明子表达式应当" (Q "感受到")
      "它所嵌入的声明的效果. 当" $get "遇到空表时, 它把" $x
      "与每个预定义变量比较, 如果找到匹配, 就返回适当的值.")
   (P $get "的定义揭示了我们通过要求递归" $let:kw "表达式的声明子表达式必须是" $lambda
      "表达式来限制它们的后果. 由于这一限制, 声明子表达式总是通过形成闭包这一平凡运算来求值. "
      "因此函数" $get "总是终止, 因为它从不调用任何其他递归函数, "
      "并且调用自身的次数永远不会超过它所查找的表的长度. (另一方面, 如果我们允许任意的声明子表达式, "
      "那么第II.20行将包含" (Ev (app $dexp $letx_e) $e) "而不是" (appl $mk-closr (app $dexp $letx_e) $e)
      ". 这个看似微小的修改会把" $get "变成一个可能永远运行下去的函数, 例如在由被定义语言构造"
      (Sp $letrec:kw (&= $k (&+ $k $1)) $in:kw $..c) "创建的环境中查找变量" $k "时.)")
   (P "第二个解释器在风格上, 以及在许多细节上, 都类似于McCarthy对LISP的定义 " (Cites 1)
      ". 主要的差别源于我们坚持FUNARG绑定, 使用递归" $let:kw "表达式而不是label表达式, "
      "以及使用预定义变量而不是带有标记的属性表的变量.")
   (H2. "延续")
   (P "从元循环解释器到我们的第二个解释器的转变并没有消除对应用顺序的依赖. "
      "容易看出, 改变定义语言表达式 (在第II.5行中)"
      (MB (appl $apply (Ev $opr_r $e) (Ev $opnd_r $e)))
      "所使用的应用顺序, 将对被定义语言的所有应用表达式引起类似的改变.")
   (P "为了消除这种依赖, 我们必须首先确定定义语言中的任意程序在什么情况下会受到应用顺序的影响. "
      "从传值调用切换到传名调用的本质效果是推迟应用表达式的操作数 (以及" $let:kw
      "表达式的声明子表达式) 的求值, 并改变这些操作数被求值的次数. 我们已经看到, 在纯应用式语言中, "
      "这一改变能够影响程序意义的唯一方式是避免对一个不终止的操作数求值. 现在假设, "
      "如果一个表达式的求值有可能不终止, 我们就称它是" (Em "严肃的")
      ". 那么独立于应用顺序的一个充分条件是: 程序不包含严肃的操作数或声明表达式.")
   (P "接下来, 假设我们能把程序可能应用的函数分为" (Em "严肃函数") " (其应用有时可能永远运行下去) 和"
      (Em "平凡函数") " (其应用总是终止). (当然, 众所周知, 人们不能有效地判定一个任意的函数是否总是终止, "
      "但人们仍然可以以一种" (Q "故障安全") "的方式建立这种分类, "
      "即除非能证明一个函数对所有参数都终止, 否则就把它归为严肃的.) "
      "那么一个表达式只有在它的求值可能引起严肃函数的应用时才是严肃的, "
      "而如果没有任何操作数或声明表达式能引起这样的应用, 程序就独立于应用顺序.")
   (P "乍看起来, 这个条件似乎过于严格, 以至于在非平凡的程序中无法满足. 稍加思考就可以看出, "
      "这个条件蕴含: 每当某个函数调用一个严肃函数时, 调用函数必须返回与被调用函数相同的结果, "
      "而不进行任何进一步的计算. 但任何调用严肃函数的函数本身必定是严肃的. 因此由归纳法, "
      "一旦任何严肃函数返回一个结果, 每个函数都必须立即返回相同的结果, 因而这个结果必定是整个程序的最终结果.")
   (P "尽管如此, 存在一种方法, 可以把任意程序变换为满足我们这个看似严格的条件的程序. "
      "其基本思想已经在多种场合中出现过 " (Cites 26 27 28) ", 但它在定义性解释器上的应用要归功于L. Morris "
      (Cites 20) " 和Wadsworth. 基本上, 人们把每个严肃函数" $f_old " (主程序除外) 替换为一个新的严肃函数"
      $f_new ", 后者接受一个称为" (Em "延续") "的额外参数" $c ". 延续本身将是一个函数, 而" $f_new
      "应当计算与" $f_old "相同的结果, 把延续应用于这个结果, 然后返回延续的结果, 即"
      (MB (: (&= (appl $f_new $x_1 $..h $x_n $c) (app $c (appl $f_old $x_1 $..h $x_n))) $.)))
   (P "延续的引入提供了一个额外的" (Q "自由度") ", 可以用来满足独立于应用顺序的条件. 本质上, "
      "人们不是在严肃函数返回之后执行进一步的动作, 而是把这些进一步的动作嵌入到传给严肃函数的延续中.")
   (P "为了变换我们的第二个解释器, 我们必须首先对它的函数分类. "
      "由于被定义语言包含其求值和应用可能永不终止的表达式和函数, 定义语言的函数" $eval "和" $apply
      "是严肃的, 必须修改为接受延续. 另一方面, 由于我们已经看到" $get
      "总是终止, 它是平凡的, 不会被修改. (注意, 如果被定义语言允许带有任意声明子表达式的递归" $let:kw
      "表达式, 这种情况就会改变.)")
   (P $eval "和" $apply "都产生集合VAL中的结果, 所以延续的参数将属于这个集合. "
      "延续的结果总是被解释的整个程序的值, 它也属于集合VAL. 因此延续的集合是:"
      (MB (: (&= $CONT (Fn $VAL $VAL)) $.))
      "(在一个更复杂的解释器中, 如果不同的严肃函数产生不同种类的结果, 我们就会引入不同种类的延续.)")
   (P "我们变换后的解释器的整体形式将是:"
      (MB (Prog
           (Ln (&= $interpret (Lam $r (Ev $r (app $mk-init) (Lam $a $a)))) "II.1&prime;")
           (Ln (&= $eval (Sp (Lam0 (tu0 $r $e $c)) $..c)) "II.2&prime;")
           (Ln (&= $apply (Sp (Lam0 (tu0 $f $a $c)) $..c)) "II.10&prime;")
           (Ln (&= $get (Txt "同解释器II.")) "II.16&ndash;20")))
      "注意, " $interpret "对" $eval "的" (Q "主层次") "调用提供一个恒等函数作为初始延续.")
   (P "我们现在必须修改" $eval "和" $apply "的每个分支, 把延续" $c
      "应用于这些函数以前的结果. 在第II.3, 4, 6, 13, 14和15行中, 各分支求值的是不严肃的表达式, "
      "因而它们是允许的操作数. 因此在这些情形中, 我们可以直接把延续" $c "应用于每个表达式:"
      (MB (Prog
           (Ln (&= $eval (Lam0 (tu0 $r $e $c))) "II.2&prime;")
           (Blk 1
                (Ln (: (Arm (app $const? $r) (app $c (app $evcon $r))) $cm) "II.3&prime;")
                (Ln (: (Arm (app $var? $r) (app $c (appl $get $e $r))) $cm) "II.4&prime;")
                (Ln (Ind 2 $..v))
                (Ln (: (Arm (app $lambda? $r) (app $c (appl $mk-closr $r $e))) $cm $..h) "II.6&prime;"))
           (Ln (&= $apply (Lam0 (tu0 $f $a $c))) "II.10&prime;")
           (Blk 1 #:post $.
                (Ln (: $..h $cm))
                (Ln (: (Arm (app $sc? $f) (app $c (app $succ $a))) $cm) "II.13&prime;")
                (Ln (: (Arm (app $eq1? $f) (app $c (app $mk-eq2 $a))) $cm) "II.14&prime;")
                (Ln (Arm (app $eq2? $f) (app $c (appl $equal (app $arg1 $f) $a))) "II.15&prime;")))))
   (P "在第II.9行和第II.12行中, 各分支求值的表达式本身是严肃的, 但不包含严肃的操作数. "
      "这些表达式本身是允许的, 但它们不能用作延续的应用中的操作数. 解决办法是直接的; "
      "我们不把延续" $c "应用于" $eval "的结果, 而是把" $c "作为参数传给" $eval ", 即我们"
      (Q "指示") $eval "在返回结果之前应用" $c ":"
      (MB (Prog
           (Ln (Arm (app $letrec? $r) (Ev $body_r (appl $mk-rec $r $e) $c)) "II.9&prime;")
           (Ln (Ind 2 $..v))
           (Ln (Arm (app $closr? $f)) "II.11&prime;")
           (Ln (Ind 2 (: (Ev (app $body $lam_f) (appl $mk-simp (app $fp $lam_f) $a (app $en $f)) $c) $.))
               "II.12&prime;"))))
   (P "我们的变换中最复杂的部分出现在第II.5行中对应用表达式求值的" $eval
      "分支. 这里我们必须执行四个严肃运算:"
      (Ol (Li "对运算符求值.")
          (Li "对操作数求值.")
          (Li "把运算符的值应用于操作数的值.")
          (Li "把延续" $c "应用于 (3) 的结果."))
      "此外, 我们必须明确规定这些运算要按上述顺序进行. 这将保证被定义语言使用传值调用, "
      "并且应用表达式的子表达式从左到右求值 (运算符先于操作数).")
   (P "解决办法是调用" $eval "来执行运算 (1), 给这次" $eval "调用一个延续, 该延续将调用" $eval
      "来执行运算 (2), 给第二次" $eval "调用一个延续, 该延续将调用" $apply "来执行 (3), 并给" $apply
      "一个将执行 (4) 的延续 (原来的延续" $c "). 于是我们有:"
      (MB (Prog (Ln (: (Arm (app $appl? $r)
                            (Ev $opr_r $e (Lam $f (Ev $opnd_r $e (Lam $a (appl $apply $f $a $c))))))
                       $.)
                    "II.5&prime;"))))
   (P "类似的方法可以处理第II.7行和第II.8行中对条件表达式求值的分支. 这里有三个严肃运算要依次执行:"
      (Ol (Li "对前提求值.")
          (Li "根据 (1) 的结果, 对结论或备选项求值.")
          (Li "把延续" $c "应用于 (2) 的结果."))
      "变换后的分支是:"
      (MB (Prog (LnTall (: (Arm (app $cond? $r)
                             (ApML $eval (: $prem_r $cm $e $cm)
                                   (Lam $b (If $b (Ev $conc_r $e $c) (Ev $altr_r $e $c)))))
                        $.)
                     "II.7&prime;" "II.8&prime;"))))
   (P "把我们变换后的解释器的零散部分组合起来, 我们有:"
      (MB (Prog
           (Ln (&= $interpret (Lam $r (Ev $r (app $mk-init) (Uline (Lam $a $a))))) "II.1&prime;")
           (Ln (&= $eval (Lam0 (tu0 $r $e $c))) "II.2&prime;")
           (Blk 1
                (Ln (: (Arm (app $const? $r) (app $c (app $evcon $r))) $cm) "II.3&prime;")
                (Ln (: (Arm (app $var? $r) (app $c (appl $get $e $r))) $cm) "II.4&prime;")
                (Ln (: (Arm (app $appl? $r)
                            (Ev $opr_r $e (Uline (Lam $f (Ev $opnd_r $e (Uline (Lam $a (appl $apply $f $a $c))))))))
                       $cm)
                    "II.5&prime;")
                (Ln (: (Arm (app $lambda? $r) (app $c (appl $mk-closr $r $e))) $cm) "II.6&prime;")
                (LnTall (: (Arm (app $cond? $r)
                             (ApML $eval (: $prem_r $cm $e $cm)
                                   (Uline (Lam $b (If $b (Ev $conc_r $e $c) (Ev $altr_r $e $c))))))
                        $cm)
                     "II.7&prime;" "II.8&prime;")
                (Ln (Arm (app $letrec? $r) (Ev $body_r (appl $mk-rec $r $e) $c)) "II.9&prime;"))
           (Ln (&= $apply (Lam0 (tu0 $f $a $c))) "II.10&prime;")
           (Blk 1
                (Ln (Arm (app $closr? $f)) "II.11&prime;")
                (Ln (Ind 2 (: (Ev (app $body $lam_f) (appl $mk-simp (app $fp $lam_f) $a (app $en $f)) $c) $cm))
                    "II.12&prime;")
                (Ln (: (Arm (app $sc? $f) (app $c (app $succ $a))) $cm) "II.13&prime;")
                (Ln (: (Arm (app $eq1? $f) (app $c (app $mk-eq2 $a))) $cm) "II.14&prime;")
                (Ln (Arm (app $eq2? $f) (app $c (appl $equal (app $arg1 $f) $a))) "II.15&prime;"))
           (Ln (&= $get (Txt "同解释器II.")) "II.16&ndash;20"))))
   (P "在这个阶段, 由于延续是函数式参数, 我们以重新引入高阶函数为代价实现了独立于应用顺序. "
      "幸运的是, 我们现在可以用与FUNVAL和ENV相同的方式来" (Q "去函数化")
      "集合CONT. 为了解释CONT的新成员, 我们引入一个函数" $cont ", 使得如果" $c_new "表示延续" $c_old
      ", 并且" $a "是VAL的成员, 那么" (&= (appl $cont $c_new $a) (app $c_old $a)) ". 在" $eval "和"
      $apply "中延续被应用于值的每个位置, 即第II.3&prime;, 4&prime;, 6&prime;, 13&prime;, 14&prime;和15&prime;行, "
      "都必须引入" $cont "的应用.")
   (P "有四个创建延续的" $lambda "表达式, 用实线下划线标出. "
      "下表给出了它们的位置和全局变量, 以及定义表示它们的值的新记录集合的方程:"
      (CTable
       (Row "位置" "全局变量" "新的记录方程")
       (Row "II.1&prime;" "无" (&= $FIN (Rcd)))
       (Row "II.5&prime; (外层)" (Span $r " " $e " " $c)
            (&= $EVOPN (Rcd (Fld $ap $APPL) (Fld $en $ENV) (Fld $next $CONT))))
       (Row "II.5&prime; (内层)" (Span $f " " $c) (&= $APFUN (Rcd (Fld $fun $VAL) (Fld $next $CONT))))
       (Row "II.8&prime;" (Span $r " " $e " " $c)
            (&= $BRANCH (Rcd (Fld $cn $COND) (Fld $en $ENV) (Fld $next $CONT)))))
      "通过把这些" $lambda "表达式替换为记录创建运算, 并把它们的体移到新函数" $cont "中 (放在适当地"
      "重新绑定它们的形式参数和全局变量的" $let:kw "表达式之内), 我们得到了第三个解释器, "
      "它独立于应用顺序, 并且不使用高阶函数:"
      (MB (Lines (&= $CONT (&cup $FIN $EVOPN $APFUN $BRANCH))
                 (&= $FIN (Rcd))
                 (&= $EVOPN (Rcd (Fld $ap $APPL) (Fld $en $ENV) (Fld $next $CONT)))
                 (&= $APFUN (Rcd (Fld $fun $VAL) (Fld $next $CONT)))
                 (&= $BRANCH (Rcd (Fld $cn $COND) (Fld $en $ENV) (Fld $next $CONT)))
                 (Txt "FUNVAL, ENV等" $= "同解释器II.")))
      (MB (Prog
           (Ln (&= $interpret (Lam $r (Ev $r (app $mk-init) (app $mk-fin)))))
           (Ln (&= $eval (Lam0 (tu0 $r $e $c))))
           (Blk 1
                (Ln (: (Arm (app $const? $r) (appl $cont $c (app $evcon $r))) $cm))
                (Ln (: (Arm (app $var? $r) (appl $cont $c (appl $get $e $r))) $cm))
                (Ln (: (Arm (app $appl? $r) (Ev $opr_r $e (appl $mk-evopn $r $e $c))) $cm))
                (Ln (: (Arm (app $lambda? $r) (appl $cont $c (appl $mk-closr $r $e))) $cm))
                (Ln (: (Arm (app $cond? $r) (Ev $prem_r $e (appl $mk-branch $r $e $c))) $cm))
                (Ln (Arm (app $letrec? $r) (Ev $body_r (appl $mk-rec $r $e) $c)) "III"))
           (Ln (&= $apply (Lam0 (tu0 $f $a $c))))
           (Blk 1
                (Ln (Arm (app $closr? $f)))
                (Ln (Ind 2 (: (Ev (app $body $lam_f) (appl $mk-simp (app $fp $lam_f) $a (app $en $f)) $c) $cm)))
                (Ln (: (Arm (app $sc? $f) (appl $cont $c (app $succ $a))) $cm))
                (Ln (: (Arm (app $eq1? $f) (appl $cont $c (app $mk-eq2 $a))) $cm))
                (Ln (Arm (app $eq2? $f) (appl $cont $c (appl $equal (app $arg1 $f) $a)))))
           (Ln (&= $cont (Lam0 (tu0 $c $a))))
           (Blk 1
                (Ln (: (Arm (app $fin? $c) $a) $cm))
                (Ln (Arm (app $evopn? $c)
                         (Sp $let:kw (And (&= $f $a) (&= $r (app $ap $c)) (&= $e (app $en $c))
                                          (&= $c (app $next $c))))))
                (Ln (Ind 2 (Sp $in:kw (: (Ev $opnd_r $e (appl $mk-apfun $f $c)) $cm))))
                (Ln (: (Arm (app $apfun? $c)
                            (Sp $let:kw (And (&= $f (app $fun $c)) (&= $c (app $next $c)))
                                $in:kw (appl $apply $f $a $c)))
                       $cm))
                (Ln (Arm (app $branch? $c)
                         (Sp $let:kw (And (&= $b $a) (&= $r (app $cn $c)) (&= $e (app $en $c))
                                          (&= $c (app $next $c))))))
                (Ln (Ind 2 (Sp $in:kw (If $b (Ev $conc_r $e $c) (Ev $altr_r $e $c))))))
           (Ln (&= $get (Txt "同解释器II."))))))
   (P "从抽象句法显然可以看出, 我们的第三个解释器中的延续是线性表, FIN中的唯一记录充当空表, "
      "其他记录中的" $next "字段充当链接字段. 实际上, 延续是一个由函数" $cont
      "解释的指令表. 每条指令接受一个" (Q "当前值") " (" $cont
      "的第二个参数), 并产生一个新值, 交给下一条指令. 下面的列表给出了每种指令的大致含义:"
      (Ul (Li (B "FIN: ") "当前值是程序的最终值. 停机.")
          (Li (B "EVOPN: ") "当前值是一个运算符的值. 使用" $en "字段中的环境, 对" $ap
              "字段中的应用表达式的操作数求值. 然后通过把当前值应用于操作数的值得到一个新值.")
          (Li (B "APFUN: ") "当前值是一个操作数的值. 通过把存储在" $fun
              "字段中的函数应用于当前值得到一个新值.")
          (Li (B "BRANCH: ") "当前值是一个前提的值. 如果它是" $true:kw " (" $false:kw "), 则使用" $en
              "字段中的环境, 对存储在" $cn "字段中的条件表达式的结论 (备选项) 求值, 得到一个新值.")))
   (P "三个严肃函数" $eval ", " $apply "和" $cont
      "中的每一个, 都对它的第一个参数的形式作分支, 执行字段选择, 记录创建和环境查找等平凡运算, "
      "然后调用另一个严肃函数. 因此我们的第三个解释器实际上是一个状态迁移机, "
      "它的每个状态由一个严肃函数的名字加上它的参数列表组成.")
   (P "这个解释器在风格上类似于Landin的SECD机 " (Cites 7)
      ", 尽管在具体机制上有相当大的差别. (非常粗略地说, 可以通过把Landin的栈和控制合并, "
      "并把这个合并后的栈与转储连接起来, 来构造延续.)")
   (H2. "带有高阶函数的延续")
   (P "在把解释器I变换为解释器III的过程中, 我们从一个简洁, 抽象的定义转到了一个更复杂的类似机器的定义. "
      "如果清晰在于避免定义语言的微妙特征, 那么解释器III当然比解释器I更清晰. "
      "但如果清晰在于简洁和没有不必要的复杂性, 那么情况恰好相反. 解释器III的机器式特征包括各种相当任意的"
      (Q "齿轮与轮子") ", 即人们可以容易地构造出具有不同齿轮与轮子的等价解释器 (例如SECD机).")
   (P "事实上, 这些" (Q "齿轮与轮子") "是在我们去函数化集合FUNVAL, ENV和CONT时引入的, "
      "因为我们用正确但不唯一的表示替换了这些集合中的函数. 如果我们选择了不同的表示, "
      "我们就会得到一个等价但相当不同的解释器.")
   (P "这提示我们最好保留对高阶函数的使用, 只要能给这些实体一个与任何具体表示无关的数学上严格的定义. "
      "幸运的是, D. Scott新的计算理论 " (Cites 12 13 14 15)
      " 最近提供了这样一个定义, 该理论基于格论和拓扑学的概念. "
      "(Scott解决的核心技术问题是定义不仅是高阶的, 而且是无类型的函数, "
      "使得任何函数都可以被应用于任何其他函数, 包括它自己.) 尽管对这项工作的描述超出了本文的范围, "
      "我们可以概括它对定义性解释器的主要含义: Scott发展了" $lambda
      "演算的一个数学模型, 因而它也是一个纯应用式高阶定义语言的模型. "
      "但Scott所建模的定义语言使用的是传名调用而不是传值调用. (就" $lambda
      "演算而言, 它使用正规序求值.) 因此, 为了把Scott的工作应用于使用传值调用的被定义语言, "
      "我们需要一个保留高阶函数但独立于应用顺序的定义性解释器.")
   (P "达到这一目标的一个明显的方法是直接把延续引入元循环解释器. 乍看起来, 这似乎是直接的. "
      "回顾解释器I, 我们看到函数" $eval "显然是严肃的, 而" $evlambda ", " $ext "和" $initenv
      "是平凡的. (" $evlambda "是平凡的, 因为" $lambda "表达式的求值总是终止.) 表面上看, " $eval
      "是唯一必须接受延续的函数.")
   (P "但是当我们变换" $eval "中对应用表达式求值的分支时, 上一章描述的构造似乎给出:"
      (MB (: (Arm (app $appl? $r) (Ev $opr_r $e (Lam $f (Ev $opnd_r $e (Lam $a (app $c (app $f $a)))))))
             $.))
      "不幸的是, 子表达式" (app $c (app $f $a)) "并不独立于应用顺序, 因为操作数" (app $f $a)
      "的求值可能永不终止, 而函数" $c "可能不依赖于它的参数.")
   (P "困难在于, 严肃函数的类必须包括在解释器执行期间可能被应用的每一个潜在不终止的函数; 除了"
      $eval "之外, 这个类还包含被定义语言函数值的集合FUNVAL的成员. 因此我们必须修改FUNVAL中的函数, "
      "使之接受延续:"
      (MB (: (&= $FUNVAL (Fn $VAL $CONT $VAL)) $cm))
      "把每个函数" $f_old "替换为一个" $f_new ", 使得" (&= (appl $f_new $a $c) (app $c (app $f_old $a)))
      ". 这使我们可以把依赖于顺序的表达式" (app $c (app $f $a)) "替换为独立于顺序的表达式"
      (appl $f $a $c) ". 当然, 我们必须为每个创建FUNVAL成员的" $lambda "表达式添加延续作为额外的形式参数.")
   (P "(对ENV中的函数作类似的修改是不必要的, 因为可以证明这个集合中的函数总是终止. 正如对" $get
      "那样, 这依赖于排除了带有任意声明子表达式的递归" $let:kw "表达式.)")
   (P "一旦认识到修改FUNVAL的必要性, 解释器I的变换就沿着上一章描述的基本路线进行. "
      "我们省略细节, 陈述最终结果:"
      (MB (Lines (&= $VAL (&cup $INTEGER $BOOLEAN $FUNVAL))
                 (&= $FUNVAL (Fn $VAL $CONT $VAL))
                 (&= $ENV (Fn $VAR $VAL))
                 (&= $CONT (Fn $VAL $VAL))))
      (MB (Prog
           (Ln (&= $interpret (Lam $r (Ev $r $initenv (Lam $a $a)))))
           (Ln (&= $eval (Lam0 (tu0 $r $e $c))))
           (Blk 1
                (Ln (: (Arm (app $const? $r) (app $c (app $evcon $r))) $cm))
                (Ln (: (Arm (app $var? $r) (app $c (app $e $r))) $cm))
                (Ln (: (Arm (app $appl? $r) (Ev $opr_r $e (Lam $f (Ev $opnd_r $e (Lam $a (appl $f $a $c))))))
                       $cm))
                (Ln (: (Arm (app $lambda? $r) (app $c (appl $evlambda $r $e))) $cm) "IV")
                (LnTall (: (Arm (app $cond? $r)
                             (ApML $eval (: $prem_r $cm $e $cm)
                                   (Lam $b (If $b (Ev $conc_r $e $c) (Ev $altr_r $e $c)))))
                        $cm)
                     "" "")
                (Ln (Arm (app $letrec? $r) (Sp $letrec:kw (: $e^ $=))))
                (Ln (Ind 4 (Lam $x (If (&= $x $dvar_r) (appl $evlambda $dexp_r $e^) (app $e $x)))))
                (Ln (Ind 2 (Sp $in:kw (Ev $body_r $e^ $c)))))
           (Ln (&= $evlambda (Sp (Lam0 (tu0 $ell $e))
                                 (Lam (tu0 $a $c) (Ev (app $body $ell) (appl $ext (app $fp $ell) $a $e) $c)))))
           (Ln (&= $ext (Sp (Lam0 (tu0 $z $a $e)) (Lam $x (If (&= $x $z) $a (app $e $x))))))
           (Ln (&= $initenv (Lam0 $x)))
           (Blk 1 #:post $.
                (Ln (: (Arm $x=succ (Lam (tu0 $a $c) (app $c (app $succ $a)))) $cm))
                (Ln (Arm $x=equal
                         (Lam (tu0 $a $c) (app $c (Lam (tu0 $b $c^) (app $c^ (appl $equal $a $b)))))))))))
   (P "这基本上就是L. Morris " (Cites 20) " 和Wadsworth所设计的那种形式的解释器. "
      "它几乎与元循环解释器一样简洁, 却具有独立于应用顺序的优点, 并且 (我们将在下一章看到) "
      "可以扩展以容纳命令式控制特性.")
   (P "(热心的读者可能希望验证去函数化与引入延续是可交换的, 即通过把FUNVAL, ENV和CONT"
      "替换为适当的非函数式表示, 可以把解释器IV变换为解释器III.)")
   (H2. "逃逸表达式")
   (P "我们现在转向向被定义语言添加命令式特性的问题 (同时保持定义语言为纯应用式的). "
      "这些特性可以分为两类:"
      (Ol (Li "命令式控制机制, 例如语句定序, 标签和跳转.")
          (Li "赋值."))
      "我们将首先引入控制机制, 然后考虑赋值.")
   (P "乍看起来, 这种讲述顺序似乎是在开玩笑. 在没有赋值的语言中, 跳转到一个标签似乎毫无意义, "
      "因为跳转之前的那部分计算没有什么重要的方式能影响之后的部分. 然而, 在文献 " (Cites 29)
      " 中, Landin引入了一种比标签和跳转更一般的命令式控制机制, 它显著增强了没有赋值的语言的能力. "
      "他引入的具体机制称为J算子, 但在本文中, 我们将发展一种稍微简单一些的机制, 称为逃逸表达式.")
   (P "如果 (在被定义语言中) " $x "是一个变量, " $r "是一个表达式, 那么"
      (MB (Sp $escape:kw $x $in:kw $r))
      "是一个" (Em "逃逸表达式") ", 它的" (Em "逃逸变量") "是" $x ", " (Em "体") "是" $r
      ". 逃逸表达式在环境" $e "中的求值按如下方式进行:"
      (Ol (Li "体" $r "在这样的环境中求值: 它是" $e "的把" $x "绑定到一个称为" (Em "逃逸函数")
              "的函数的扩展.")
          (Li "如果在" $r "的求值过程中逃逸函数从未被应用, 那么" $r "的值成为逃逸表达式的值.")
          (Li "如果逃逸函数被应用于参数" $a ", 那么体" $r "的求值被中止, 而" $a "立即成为逃逸表达式的值."))
      "本质上, 逃逸函数是一种标签, 而它的应用是一种跳转. 更大的一般性在于跳转时能够传递参数.")
   (P "(Landin的J算子可以用逃逸表达式来定义, 办法是把" (Sp $let:kw (&= $g (Sp $J (Lam $x $r_1))) $in:kw $r_0)
      "视为" (Sp $escape:kw $h $in:kw $let:kw (&= $g (Lam $x (app $h $r_1))) $in:kw $r_0) "的缩写, 其中" $h
      "是一个不在" $r_0 "或" $r_1 "中出现的新变量. 反过来, 可以把" (Sp $escape:kw $g $in:kw $r) "视为"
      (Sp $let:kw (&= $g (Sp $J (Lam $x $x))) $in:kw $r) "的缩写.)")
   (P "为了扩展我们的解释器以处理逃逸表达式, 我们首先适当地扩展表达式的抽象句法:"
      (MB (Lines (&= $EXP (&cup $..h $ESCP))
                 (: (&= $ESCP (Rcd (Fld $escv $VAR) (Fld $body $EXP))) $.)))
      "显然, 在每个解释器中, 我们都必须给" $eval "添加一个分支, 对这种新的表达式求值.")
   (P "首先考虑解释器IV. 由于逃逸表达式是通过在一个把逃逸变量绑定到逃逸函数的扩展环境中对它的体求值来求值的, "
      "而逃逸函数必须由集合" (&= $FUNVAL (Fn $VAL $CONT $VAL)) "的一个成员表示, 所以我们有"
      (MB (Prog
           (Ln (&= $eval (Lam0 (tu0 $r $e $c))))
           (Blk 1 #:post $cm
                (Ln (: $..h $cm))
                (Ln (Arm (app $escp? $r)
                         (Ev $body_r (appl $ext (app $escv $r) (Lam (tu0 $a $c^) $..h) $e) $c))))))
      "其中" (Lam (tu0 $a $c^) $..h) "的值必须是表示逃逸函数的FUNVAL成员.")
   (P "由于" $eval "是一个严肃函数, 它的结果 (通过把延续" $c
      "应用于逃逸表达式的值而得到) 必须是被解释的整个程序的最终结果. 这意味着" $c
      "本身必须是这样一个函数: 它接受逃逸表达式的值, 并完成程序其余部分的解释. "
      "但表示逃逸函数的FUNVAL成员也是严肃的, 因此也必须产生整个程序的最终结果. 因此, "
      "为了中止体的求值并把参数" $a "当作逃逸表达式的值, 逃逸函数只需忽略它自己的延续" $c^
      ", 并把更高层次的延续" $c "应用于" $a ". 于是我们有:"
      (MB (Prog
           (Ln (&= $eval (Lam0 (tu0 $r $e $c))))
           (Blk 1 #:post $.
                (Ln (: $..h $cm))
                (Ln (Arm (app $escp? $r)
                         (Ev $body_r (appl $ext (app $escv $r) (Lam (tu0 $a $c^) (app $c $a)) $e) $c)))))))
   (P "解释器III的扩展本质上是类似的. 在这种情形中, 我们必须向集合FUNVAL添加一种新的记录, 用来表示逃逸函数:"
      (MB (Lines (&= $FUNVAL (&cup $..h $ESCF))
                 (: (&= $ESCF (Rcd (Fld $cn $CONT))) $.)))
      "这些记录在" $eval "的新分支中创建:"
      (MB (Prog
           (Ln (&= $eval (Lam0 (tu0 $r $e $c))))
           (Blk 1 #:post $cm
                (Ln (: $..h $cm))
                (Ln (Arm (app $escp? $r)
                         (Ev $body_r (appl $mk-simp (app $escv $r) (app $mk-escf $c) $e) $c))))))
      "并由" $apply "的一个新分支解释:"
      (MB (Prog
           (Ln (&= $apply (Lam0 (tu0 $f $a $c))))
           (Blk 1 #:post $.
                (Ln (: $..h $cm))
                (Ln (Arm (app $escf? $f) (appl $cont (app $cn $f) $a)))))))
   (P "从这个解释器的观点来看, 显然逃逸表达式是被定义语言的一个重要扩展, "
      "因为它引入了把延续嵌入值中的可能性.")
   (P "(应当提醒读者, 上面两个解释器中的任何一个都比事先给出的非形式的文字描述更精确地定义了逃逸表达式. "
      "例如, 有可能逃逸表达式的体的求值并不引起逃逸函数的应用, 而是产生逃逸函数 "
      "(或者某个能调用逃逸函数的函数) 作为它的值. 从我们的非形式描述很难推断出这种情况的后果, "
      "但它被两个解释器中的任何一个精确地定义了. 事实上, 逃逸函数可能传播到创建它的表达式之外, "
      "这种可能性是一种强大的能力, 可以用来构造协程和非确定性算法等控制流机制.)")
   (P "当我们考虑解释器I和II时, 我们发现了一种完全不同的情况. 通过切换延续来" (Q "跳转")
      "的能力不复存在. 逃逸函数仍然必须由FUNVAL的成员表示, 但现在这意味着, "
      "如果该函数终止而没有错误停机, 那么它的结果必须成为应用该函数的那个应用表达式的值. "
      "就目前所知, 没有办法通过向解释器I或II添加分支来定义逃逸表达式 (除非使用向定义语言添加命令式控制机制这一"
      (Q "作弊") "手段, 如文献 " (Cites 19) " 中那样). 本质的问题在于, "
      "在解释器III和IV中显式地存在于延续中的信息, 在解释器I和II中隐含在递归结构中, "
      "而以这种形式, 它无法被足够灵活地操纵.")
   (P "我们已经断言, 逃逸机制涵盖了标签和跳转等不那么一般的控制机制. "
      "下面的描述概述了如何用逃逸表达式来表达这些更特殊的运算. (文献 " (Cites 29) " 给出了更详细的阐述.)"
      (Ol (Li "在下一章中, 我们将以这样一种方式引入赋值: 赋值可以在表达式的求值过程中执行. "
              "在这种情况下, 没有必要在语义上区分表达式和语句; "
              "任何语句都可以被视为一个其求值产生一个哑值的表达式.")
          (Li "一个没有标签的语句序列" (Stmts $s_1 $s_n) "可以被视为表达式"
              (MB (: (@ $..c (@ (ap (@ (Sp (Lam0 $x_1) $..h (Lam $x_n $x_n))) (@ $s_1))) $..c (@ $s_n)) $.))
              "的缩写. 其效果是从左到右依次对语句求值, 除最后一个之外忽略所有语句的值.")
          (Li "如果" (Seq $s_0 $s_n) "是没有标签的语句序列, " (Seq $ell_1 $ell_n) "是标签, 那么形如"
              (MB (Sp $begin:kw (: $s_0 $cm (Lb $ell_1 $s_1) $\; $..c $\; (Lb $ell_n $s_n)) $end:kw))
              "的分程序可以被视为"
              (MB (Lines (Sp $escape:kw $g $in:kw $letrec:kw (&= $ell_1 (Lam $x (app $g (Stmts $s_1 $s_n))))
                             $and:kw (&= $ell_2 (Lam $x (app $g (Stmts $s_2 $s_n)))))
                         (Ind 2 (Sp $and:kw $..c $and:kw (&= $ell_n (Lam $x (app $g $s_n)))
                                    $in:kw (@ (Stmts $s_0 $s_n))))))
              "的缩写 (其中" $g "和" $x "是不在原分程序中出现的新变量). 其效果是, "
              "每个标签都表示一个函数, 它忽略自己的参数, 对适当的语句序列求值, 然后逃逸出外围的分程序.")
          (Li "形如" (Sp $goto:kw $r) "的表达式可以被视为" (app $r $0)
              "的缩写, 即跳转到一个标签变成把该标签所表示的函数应用于一个哑参数.")))
   (H2. "赋值")
   (P "尽管任何称职的程序员都很好地理解了赋值的基本概念, "
      "但要把这个概念与我们先前讨论过的语言特性结合起来, 需要令人惊讶的细心. 直觉上, "
      "赋值的概念预设了程序求值过程中执行的运算将以确定的时间顺序发生. 这些运算中有一些将把值"
      (Em "赋") "给" (Q "变量") ". 其他运算可能受到这些赋值的影响; 具体来说, "
      "一个运算可能依赖于最近赋给每个" (Q "变量") "的值, 我们将称之为该" (Q "变量") "当前"
      (Em "持有") "的值.")
   (P "这提示我们, 对于程序执行期间的每个时刻, 应当有一个实体, 它规定存在哪些" (Q "变量")
      "以及它们当前持有的值. 我们将称这样的实体为一个" (Em "存储") ", 并用MEM表示可能的存储的集合.")
   (P "主要的微妙之处在于认识到, 这里讨论的" (Q "变量") "与前面几章中使用的" (Em "变量")
      "是不同的. 这是由以下事实所必需的: 大多数编程语言都允许这样的情形 (例如可能由于使用"
      (Q "传地址调用") "而出现), 其中几个" (Em "变量") "表示同一个" (Q "变量")
      ", 意思是对其中一个的赋值会改变它们全体所持有的值. 这提示我们, " (Q "变量")
      "实际上是一种新的对象, " (Em "变量") "可以被绑定到它. 从此以后, 我们将把这些新对象称为"
      (Em "引用") ", 而不是" (Q "变量") ". (文献中常用的其他术语是" (Em "左值") "和" (Em "名字")
      ".) 我们将用REF表示引用的集合.")
   (P "抽象地说, 引用和存储的本质可以通过规定一个初始存储和四个函数来刻画:"
      (Ul (Li $initmem ": 不包含任何引用.")
          (Li (app $nextref $m) ": 产生一个不包含在存储" $m "中的引用.")
          (Li (appl $augment $m $a) ": 产生一个存储, 它包含新引用" (app $nextref $m) "以及" $m
              "中已有的引用. 新引用持有值" $a ", 而其余引用持有与在" $m "中相同的值.")
          (Li (appl $update $m $rf $a) ": 产生一个与" $m "包含相同引用的存储. 引用" $rf
              " (假设它存在) 持有值" $a ", 而其余引用持有与在" $m "中相同的值.")
          (Li (appl $lookup $m $rf) ": 产生引用" $rf "在存储" $m "中持有的值."))
      "按创建顺序给引用编号, 可以得到一个简单的" (Q "实现") " " (Cites 25) ":"
      (MB (Lines (&= $REF (Rcd (Fld $number $INTEGER)))
                 (&= $MEM (Rcd (Fld $count $INTEGER) (Fld $possess (Fn $INTEGER $VAL))))
                 (&= $initmem (appl $mk-mem $0 (Lam $n $0)))
                 (&= $nextref (Lam $m (app $mk-ref (&+ (app $count $m) $1))))
                 (&= $augment (Sp (Lam0 (tu0 $m $a))
                                  (ApML $mk-mem (: (&+ (app $count $m) $1) $cm)
                                        (Lam $n (If (&= $n (&+ (app $count $m) $1)) $a
                                                    (ap (@ (app $possess $m)) (@ $n)))))))
                 (&= $update (Sp (Lam0 (tu0 $m $rf $a))
                                 (ApML $mk-mem (: (app $count $m) $cm)
                                       (Lam $n (If (&= $n (app $number $rf)) $a
                                                   (ap (@ (app $possess $m)) (@ $n)))))))
                 (&= $lookup (Sp (Lam0 (tu0 $m $rf))
                                 (: (ap (@ (app $possess $m)) (@ (app $number $rf))) $.))))))
   (P "我们的下一个任务是把存储引入我们的解释器. 尽管我们的任何一个解释器都可以如此扩展, "
      "但我们将只考虑解释器IV.")
   (P "显然, 对被定义语言表达式求值的运算现在将依赖于一个存储" $m ", 并将产生一个 (可能) 改变了的存储"
      $m^ ". 因此函数" $eval "将接受" $m "作为额外的参数. 然而, 由于使用了延续, " $m^ "将不是" $eval
      "的结果的一部分. 相反, " $m^ "将作为额外的参数传给" $eval "为执行程序的其余部分而应用的延续.")
   (P "类似地, 被定义语言函数的应用将依赖于并产生存储. 因此集合FUNVAL中的每个函数都将接受一个存储作为额外的参数, "
      "并且也将把一个存储传给它的延续.")
   (P "另一方面, 有一些特定种类的表达式, 即常量, 变量和" $lambda "表达式, 它们的求值不会引起赋值. "
      "由于这个原因, 函数" $evcon "和" $evlambda ", 以及集合ENV中的函数, 将不接受也不产生存储.")
   (P "这些考虑引出了下面的解释器, 在其中存储以一种正确反映执行的时间顺序的方式在各种运算中传播:"
      (MB (Lines (&= $VAL (&cup $INTEGER $BOOLEAN $FUNVAL))
                 (&= $FUNVAL (Fn $VAL $MEM $CONT $VAL))
                 (&= $ENV (Fn $VAR $VAL))
                 (&= $CONT (Fn $MEM $VAL $VAL))))
      (MB (Prog
           (Ln (&= $interpret (Lam $r (Ev $r $initenv $initmem (Lam (tu0 $m $a) $a)))))
           (Ln (&= $eval (Lam0 (tu0 $r $e $m $c))))
           (Blk 1
                (Ln (: (Arm (app $const? $r) (appl $c $m (app $evcon $r))) $cm))
                (Ln (: (Arm (app $var? $r) (appl $c $m (app $e $r))) $cm))
                (list (: (Arm (app $appl? $r)
                              (ApNest $eval
                                     (Pad (: $opr_r $cm $e $cm $m $cm))
                                     (Sp (Lam0 (tu0 $m^ $f))
                                         (ApML $eval (: $opnd_r $cm $e $cm $m^ $cm)
                                               (Lam (tu0 $m^^ $a) (appl $f $a $m^^ $c))))))
                         $cm)
                      (Mtext ""))
                (Ln (: (Arm (app $lambda? $r) (appl $c $m (appl $evlambda $r $e))) $cm))
                (list (: (Arm (app $cond? $r)
                              (ApML $eval (: $prem_r $cm $e $cm $m $cm)
                                    (Lam (tu0 $m^ $b) (If $b (Ev $conc_r $e $m^ $c) (Ev $altr_r $e $m^ $c)))))
                         $cm)
                      (Mtext ""))
                (Ln (Arm (app $letrec? $r) (Sp $letrec:kw (: $e^ $=))))
                (Ln (Ind 4 (Lam $x (If (&= $x $dvar_r) (appl $evlambda $dexp_r $e^) (app $e $x)))))
                (Ln (Ind 2 (Sp $in:kw (: (Ev $body_r $e^ $m $c) $cm))))
                (Ln (Arm (app $escp? $r)
                         (Ev $body_r (appl $ext (app $escv $r) (Lam (tu0 $a $m^ $c^) (appl $c $m^ $a)) $e) $m $c))))
           (Ln (&= $evlambda (Sp (Lam0 (tu0 $ell $e))
                                 (Lam (tu0 $a $m $c) (Ev (app $body $ell) (appl $ext (app $fp $ell) $a $e) $m $c)))))
           (Ln (&= $ext (Sp (Lam0 (tu0 $z $a $e)) (Lam $x (If (&= $x $z) $a (app $e $x))))))
           (Ln (&= $initenv (Lam0 $x)))
           (Blk 1 #:post $.
                (Ln (: (Arm $x=succ (Lam (tu0 $a $m $c) (appl $c $m (app $succ $a)))) $cm))
                (Ln (Arm $x=equal
                         (Lam (tu0 $a $m $c)
                              (appl $c $m (Lam (tu0 $b $m^ $c^) (appl $c^ $m^ (appl $equal $a $b)))))))))))
   (P "在这个阶段, 尽管我们已经让存储" (Q "穿过") "了我们解释器的各个运算, "
      "但我们还没有引入引用, 也没有引入任何改变或依赖于存储的运算. 然而, 为了进一步推进, "
      "我们必须区分两种赋值方法, 每一种都刻画了某些编程语言.")
   (P "在" (Q "左值") "方法中, 在求值过程中每个本应出现值的上下文里, 出现的都是一个持有该值的引用 (即左值). "
      "因此, 例如, 表达式求值为引用, 函数的参数和结果是引用, 环境把变量绑定到引用. "
      "(在更丰富的语言中, 引用还会在其他一些上下文中代替值出现, 例如数组元素.) 这种方法用于PAL "
      (Cites 3) " 和ISWIM " (Cites 2) " 等语言, 并以某种修改过的形式 "
      "(即引用总是出现在某些种类的上下文中, 而值总是出现在另一些上下文中) 用于FORTRAN, ALGOL 60和PL/I等语言. "
      "它的形式化要归功于Strachey " (Cites 30) ", 并在PL/I的Vienna定义 " (Cites 18) " 中被广泛使用.")
   (P "在" (Q "引用") "方法中, 引用被作为一种新的值引入, 使得引用或" (Q "普通")
      "值都可以出现在任何有意义的上下文中. 这种方法用于ALGOL 68 " (Cites 31) ", BASIL " (Cites 32)
      " 和GEDANKEN " (Cites 4) ".")
   (P "文献 " (Cites 4) " 简要讨论了这两种方法的相对优点. 尽管本文讨论的各种风格的解释器都可以容纳任一种方法, "
      "但我们将只把引用方法结合进上面对解释器IV的扩展中. 我们首先适当地扩充值的集合:"
      (MB (: (&= $VAL (&cup $INTEGER $BOOLEAN $FUNVAL $REF)) $.)))
   (P "接下来我们引入创建引用, 对引用赋值以及对引用求值的基本运算. 为简单起见, "
      "我们将把这些运算做成基本函数, 由预定义变量" $ref ", " $set "和" $val "表示. 下面是非形式的描述:"
      (Ul (Li (app $ref $a) ": 接受一个值" $a ", 返回一个初始化为持有" $a "的新引用.")
          (Li (ap (@ (app $set $rf)) (@ $a)) ": 接受一个引用" $rf "和一个值" $a ". 值" $a "被赋给" $rf
              ", 并且也作为结果返回. (由于我们限制为单参数函数, 这个函数是柯里化的, 即" $set "接受" $rf
              "并返回一个接受" $a "的函数.)")
          (Li (app $val $rf) ": 接受一个引用" $rf ", 返回它当前持有的值."))
      "为了把这些新函数引入我们的解释器, 我们如下扩展初始环境:"
      (MB (Prog
           (Ln (&= $initenv (Lam0 $x)))
           (Blk 1 #:post $.
                (Ln $..c)
                (Ln (: (Arm (&= $x (Str "ref"))
                            (Lam (tu0 $a $m $c) (appl $c (appl $augment $m $a) (app $nextref $m))))
                       $cm))
                (Ln (: (Arm (&= $x (Str "set"))
                            (Lam (tu0 $rf $m $c)
                                 (appl $c $m (Lam (tu0 $a $m^ $c^) (appl $c^ (appl $update $m^ $rf $a) $a)))))
                       $cm))
                (Ln (Arm (&= $x (Str "val")) (Lam (tu0 $rf $m $c) (appl $c $m (appl $lookup $m $rf)))))))))
   (P "引用方法的主要缺点是不断需要使用函数" $val ". 这个问题可以通过引入" (Em "强制")
      "约定来缓解, 如文献 " (Cites 4) " 中所讨论的那样, 这些约定使引用在适当的上下文中被替换为它们所持有的值. "
      "然而, 由于这些约定可以被当作缩写来处理, 它们不影响定义性解释器的基本结构.")
   (H2. "未来研究的方向")
   (P "在本文中, 我们试图对定义性解释器的当前技术水平给出一个系统的, 自成一体的, 相当完整的描述. "
      "我们以一个简短 (而充满希望) 的可能的未来发展的列表作结:"
      (Ol (Li "能够以逻辑的方式而不是解释的方式来定义高阶语言, 仍然是非常可取的, "
              "特别是如果这样一种方法能够导致程序的实用的正确性证明. R. Milner " (Cites 16)
              " 基于Scott " (Cites 12 13 14 15) " 的工作, 朝这个方向迈出了重要的一步. "
              "然而, Milner的工作本质上处理的是一个使用传名调用而不是传值调用的语言.")
          (Li "应当有可能处理具有多处理特性的语言, 或者其他涉及" (Q "受控的歧义性")
              "的特性. 一个初步的步骤是IBM Vienna实验室 " (Cites 18) " 的工作, 它使用了一个非确定性的状态迁移机.")
          (Li "也应当有可能定义像ALGOL 68 " (Cites 31) " 那样具有高度精细的句法类型结构的语言. "
              "理想情况下, 这样的处理应当是元循环的, 意思是被定义语言中使用的类型结构应当足以用于定义语言.")
          (Li "定义性解释器的简洁性使它们成为语言设计的有力工具, "
              "特别是当人们希望以最小的复杂性增加为语言添加新能力的时候. "
              "(至少对作者来说) 特别有趣的问题是设计更好的类型系统以及推广赋值 "
              "(例如, 通过允许把存储嵌入值中).")))
   (H2 "参考文献")
   (Bib
    (list "McCarthy, John. Recursive functions of symbolic expressions and their computation by machine, part I. "
          (I "Communications of the ACM") ", 3(4):184-195, 1960年4月.")
    (list "Landin, Peter J. The next 700 programming languages. "
          (I "Communications of the ACM") ", 9(3):157-166, 1966年3月.")
    (list "Evans, Jr., Arthur. PAL - A language designed for teaching programming linguistics. In "
          (I "Proceedings of 23rd National ACM Conference")
          ", pages 395-403. Brandin/Systems Press, Princeton, New Jersey, 1968.")
    (list "Reynolds, John C. GEDANKEN - A simple typeless language based on the principle of completeness "
          "and the reference concept. " (I "Communications of the ACM") ", 13(5):308-319, 1970年5月.")
    (list "Church, Alonzo. " (I "The Calculi of Lambda-Conversion")
          ", volume 6 of Annals of Mathematics Studies. Princeton University Press, Princeton, New Jersey, 1941.")
    (list "Curry, Haskell Brookes and Feys, Robert. " (I "Combinatory Logic, Volume 1")
          ". Studies in Logic and the Foundations of Mathematics. North-Holland, Amsterdam, 1958. "
          "Second printing 1968.")
    (list "Landin, Peter J. A " $lambda "-calculus approach. In Leslie Fox, editor, "
          (I "Advances in Programming and Non-Numerical Computation: Proceedings of A Summer School")
          ", pages 97-141. Oxford University Computing Laboratory and Delegacy for Extra-Mural Studies, "
          "Pergamon Press, Oxford, England, 1966.")
    (list "Floyd, Robert W. Assigning meanings to programs. In J. T. Schwartz, editor, "
          (I "Mathematical Aspects of Computer Science")
          ", volume 19 of Proceedings of Symposia in Applied Mathematics, pages 19-32, New York City, "
          "1966年4月5-7日. American Mathematical Society, Providence, Rhode Island, 1967.")
    (list "Manna, Zohar. The correctness of programs. " (I "Journal of Computer and System Sciences")
          ", 3(2):119-127, 1969年5月.")
    (list "Hoare, C. A. R. An axiomatic basis for computer programming. " (I "Communications of the ACM")
          ", 12(10):576-580 and 583, 1969年10月. Reprinted in " (Cites 11) ".")
    (list "Gries, David, editor. " (I "Programming Methodology") ". Springer-Verlag, New York, 1978.")
    (list "Scott, Dana S. Outline of a mathematical theory of computation. Technical Monograph PRG-2, "
          "Programming Research Group, Oxford University Computing Laboratory, Oxford, England, 1970年11月. "
          "A preliminary version appeared in "
          (I "Proceedings of the Fourth Annual Princeton Conference on Information Sciences and Systems")
          " (1970), 169-176.")
    (list "Scott, Dana S. Lattice theory, data types and semantics. In Randell Rustin, editor, "
          (I "Formal Semantics of Programming Languages: Courant Computer Science Symposium 2")
          ", pages 65-106, New York University, New York, 1970年9月14-16日. Prentice-Hall, "
          "Englewood Cliffs, New Jersey, 1972.")
    (list "Scott, Dana S. Models for various type-free calculi. In Patrick Suppes, Leon Henkin, "
          "Athanase Joja, and Gr. C. Moisil, editors, "
          (I "Logic, Methodology and Philosophy of Science IV: Proceedings of the Fourth International Congress")
          ", volume 74 of Studies in Logic and the Foundations of Mathematics, pages 157-187, Bucharest, "
          "Romania, 1971年8月29日-9月4日. North-Holland, Amsterdam, 1973.")
    (list "Scott, Dana S. Continuous lattices. In F. William Lawvere, editor, "
          (I "Toposes, Algebraic Geometry and Logic")
          ", volume 274 of Lecture Notes in Mathematics, Dalhousie University, Halifax, Nova Scotia, "
          "1971年1月16-19日. Springer-Verlag, Berlin, 1972.")
    (list "Milner, Robin. Implementation and applications of Scott's logic for computable functions. In "
          (I "Proceedings of an ACM Conference on Proving Assertions about Programs")
          ", pages 1-6, Las Cruces, New Mexico, 1972年1月6-7日. ACM, New York. "
          "SIGPLAN Notices Volume 7, Number 1 and SIGACT News, Number 14.")
    (list "Burstall, Rodney M. Formal description of program structure and semantics in first order logic. "
          "In Bernard Meltzer and Donald Michie, editors, " (I "Machine Intelligence 5")
          ", pages 79-98. Edinburgh University Press, Edinburgh, Scotland, 1969.")
    (list "Lucas, Peter, Lauer, Peter E., and Stigleitner, H. Method and notation for the formal definition "
          "of programming languages. Technical Report TR 25.087, IBM Laboratory Vienna, 1968年6月28日. "
          "Revised 1970年7月1日.")
    (list "Reynolds, John C. GEDANKEN - a simple typeless language which permits functional data structures "
          "and coroutines. Report ANL-7621, Applied Mathematics Division, Argonne National Laboratory, "
          "Argonne, Illinois, 1969年9月.")
    (list "Morris, F. Lockwood. The next 700 formal language descriptions. "
          (I "Lisp and Symbolic Computation") ", 6(3-4):249-257, 1993年11月. Original manuscript dated 1970年11月.")
    (list "de Bakker, Jaco W. Semantics of programming languages. In Julius T. Tou, editor, "
          (I "Advances in Information Systems Science")
          ", volume 2, chapter 3, pages 173-227. Plenum Press, New York, 1969.")
    (list "Park, David M. R. Fixpoint induction and proofs of program properties. In Bernard Meltzer and "
          "Donald Michie, editors, " (I "Machine Intelligence 5")
          ", pages 59-78. Edinburgh University Press, Edinburgh, 1969.")
    (list "Feldman, Jerome and Gries, David. Translator writing systems. " (I "Communications of the ACM")
          ", 11(2):77-113, 1968年2月.")
    (list "McCarthy, John. Towards a mathematical science of computation. In Cicely M. Popplewell, editor, "
          (I "Information Processing 62: Proceedings of IFIP Congress 1962")
          ", pages 21-28, Munich, 1962年8月27日-9月1日. North-Holland, Amsterdam, 1963.")
    (list "Wozencraft, John M. and Evans, Jr., Arthur. Notes on programming linguistics. Technical report, "
          "Department of Electrical Engineering, Massachusetts Institute of Technology, Cambridge, "
          "Massachusetts, 1971年2月.")
    (list "van Wijngaarden, Adriaan. Recursive definition of syntax and semantics. In T. B. Steel, Jr., editor, "
          (I "Formal Language Description Languages for Computer Programming: Proceedings of the IFIP Working "
             "Conference on Formal Language Description Languages")
          ", pages 13-24, Baden bei Wien, Austria, 1964年9月15-18日. North-Holland, Amsterdam, 1966.")
    (list "Morris, Jr., James H. A bonus from van Wijngaarden's device. " (I "Communications of the ACM")
          ", 15(8):773, 1972年8月.")
    (list "Fischer, Michael J. Lambda calculus schemata. In "
          (I "Proceedings of an ACM Conference on Proving Assertions about Programs")
          ", pages 104-109, Las Cruces, New Mexico, 1972年1月6-7日. ACM, New York.")
    (list "Landin, Peter J. A correspondence between ALGOL 60 and Church's lambda-notation. "
          (I "Communications of the ACM") ", 8(2-3):89-101, 158-165, 1965年2-3月.")
    (list "Barron, D.W., Buxton, John N., Hartley, D.F., Nixon, E., and Strachey, Christopher. "
          "The main features of CPL. " (I "The Computer Journal") ", 6:134-143, 1963年7月.")
    (list "van Wijngaarden, Adriaan, Mailloux, B.J., Peck, J.E.L., and Koster, C.H.A. Report on the "
          "algorithmic language ALGOL 68. " (I "Numerische Mathematik") ", 14(2):79-218, 1969.")
    (list "Cheatham, Jr., T.E., Fischer, Alice, and Jorrand, P. On the basis for ELF - an extensible "
          "language facility. In " (I "1968 Fall Joint Computer Conference")
          ", volume 33, Part Two of AFIPS Conference Proceedings, pages 937-948, San Francisco, "
          "1968年12月9-11日. Thompson Book Company, Washington, D.C."))
   ))
