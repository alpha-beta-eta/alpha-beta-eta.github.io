#lang racket
(provide thunk:cbn_cbv.html)
(require SMathML)
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...)
     (Table
      (Tr (Td x) ...)
      ...))))
(define (Href url . html*)
  (keyword-apply A '(#:attr*) `(((href ,url))) html*))
(define (Cites . x*)
  (define (link n) (Href (format "#ref~a" n) (number->string n)))
  (define (item x)
    (if (pair? x)
        (list (link (car x)) ", " (cadr x))
        (list (link x))))
  (apply Span
         (append (list "[")
                 (apply append (add-between (map item x*) (list ", ")))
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
(define split4 (&split 4))
(define $quad (Mspace #:attr* '((width "1em"))))
(define (Side . x*) (: $quad (apply Txt x*)))
(define (Case . x*) (apply Em x*))
;primes and indices
(define $M^^ (&Prime $M))
(define $N^^ (&Prime $N))
(define $E^^ (&Prime $E))
(define $D^^ (&Prime $D))
(define $L^^ (&Prime $L))
(define $t^^ (&Prime $t))
;terms
(define (Lam x M) (: $lambda x M))
(define (Abs x M) (par0 (Lam x M)))
(define (Comb M N) (par0 (: M N)))
(define (Subst N x M) (: (bra0 (&/ N x)) M))
(define $=a (_ $= $alpha))
(define $=def (_ $= (Mi "def")))
(define-infix*
  (&=a $=a)
  (&=def $=def))
(define $FV (Mi "FV"))
(define $BV (Mi "BV"))
(define (FV x) (app $FV x))
(define (BV x) (app $BV x))
(define $setminus (Mo "&setminus;"))
(define $notin (Mo "&notin;"))
(define-infix*
  (&setminus $setminus)
  (&notin $notin))
;partial functions and relations
(define $->P (^^ $-> (Mi "P")))
(define-infix*
  (&->P $->P))
(define $Dom (Mi "Dom"))
(define (Dom x) (app $Dom x))
(define (Pow r n) (^^ r n))
(define $star (Mo "*"))
(define $hy (Mtext "-"))
;ISWIM
(define $Programs (Mi "Programs"))
(define $Constants (Mi "Constants"))
(define $ClosedValues (Mi "Closed Values"))
(define $ClosedTerms (Mi "Closed Terms"))
(define $FConstants (: $F:script $hy (Mi "Constants")))
(define $BConstants (: $B:script $hy (Mi "Constants")))
(define $Eval_V (_ (Mi "Eval") $V))
(define $eval_V (_ (Mi "eval") $V))
(define (Eval_V M) (app $Eval_V M))
(define (eval_V M) (app $eval_V M))
(define $Constapply (Mi "Constapply"))
(define (Constapply a b) (appl $Constapply a b))
(define $Succ (Mi "Succ"))
(define $Pred (Mi "Pred"))
(define $Zero (Mi "Zero"))
(define (Δ_ n) (_ Δ n))
(define $Dumps (Mi "Dumps"))
(define $Closures (Mi "Closures"))
(define $Environments (Mi "Environments"))
(define $Controlstrings (Mi "Controlstrings"))
(define $Stacks (Mi "Stacks"))
(define $Terms (Mi "Terms"))
(define $Load (Mi "Load"))
(define $Unload (Mi "Unload"))
(define (Load M) (app $Load M))
(define (Unload D) (app $Unload D))
(define $Real (Mi "Real"))
(define (Real x) (app $Real x))
(define $Cl (Mi "Cl"))
(define $Cl_i (_ $Cl $i))
(define $nil (Mi "nil"))
(define $ap (Mi "ap"))
(define (Clo M E) (ang0 (&cm M E)))
(define (Tup . x*) (ang0 (apply &cm x*)))
(define $col (Mo ":"))
(define (Cn . x*) (apply : (add-between x* $col)))
(define (Upd E Cl x) (: E (cur0 (&/ Cl x))))
(define (=>^ t) (^^ $=> t))
(define $=>* (=>^ $star))
(define $!=> (Mo "&nrArr;"))
(define (&=>^ t . x*) (apply (make-infix (=>^ t) '&=>^) x*))
(define-infix*
  (&=>* $=>*)
  (&!=> $!=>))
(define (Trans . row*)
  (apply Tab "right center left" row*))
(define $M^_1 (_prime $M $1))
(define $M^_2 (_prime $M $2))
(define $M^_3 (_prime $M $3))
(define $E^_1 (_prime $E $1))
(define $E^_2 (_prime $E $2))
(define $E^_3 (_prime $E $3))
(define $t^_1 (_prime $t $1))
(define $t^_2 (_prime $t $2))
(define $t^_3 (_prime $t $3))
(define $M^^_1 (_Prime $M $1))
(define $M^^_2 (_Prime $M $2))
;lambda_V
(define $lambda^_V (_prime $lambda $V))
(define (Vd_V j) (&vdash $lambda_V j))
(define $>=1 (_ $>= $1))
(define $->V (__ $-> $V))
(define-infix*
  (&>=1 $>=1)
  (&->V $->V))
(define $p_M1 (_ $p $M_1))
(define $p_M2 (_ $p $M_2))
(define (nn x M) (appl $n x M))
(define (->V^ x) (__^^ $-> $V x))
(define $->V+ (->V^ $+))
(define $->V* (->V^ $star))
(define-infix*
  (&->V+ $->V+)
  (&->V* $->V*))
(define $K_n0 (_ $K $n_0))
(define $K^_n0 (_prime $K $n_0))
(define $L_n0 (_ $L $n_0))
(define $L_n1 (_ $L $n_1))
(define $K^_1 (_prime $K $1))
(define $K^_2 (_prime $K $2))
(define (Ctx x) (: $C (bra0 x)))
(define $hole (Mspace #:attr* '((width "0.4em"))))
(define $succ (Mi "succ"))
(define $~V (_ (Mo "&approx;") $V))
(define-infix*
  (&~V $~V))
;lambda_N
(define (Vd_N j) (&vdash $lambda_N j))
(define $Eval_N (_ (Mi "Eval") $N))
(define (Eval_N M) (app $Eval_N M))
(define (->N^ x) (__^^ $-> $N x))
(define $->N (__ $-> $N))
(define $->N* (->N^ $star))
(define $~N (_ (Mo "&approx;") $N))
(define-infix*
  (&->N $->N)
  (&->N* $->N*)
  (&~N $~N))
;simulations
(define $ϰ (Mi "&varkappa;"))
(define (Dtx x) (: $D (bra0 x)))
(define $Lang $L:script)
(define $Lang^ (&prime $L:script))
(define $Lang^^ (&Prime $L:script))
(define $!~ (Mo "&#8777;"))
(define $!~V (_ $!~ $V))
(define $!~N (_ $!~ $N))
(define $->+ (^^ $-> $+))
(define $->* (^^ $-> $star))
(define $->N+ (->N^ $+))
(define $!->V (__ (Mo "&nrarr;") $V))
(define $!->N (__ (Mo "&nrarr;") $N))
(define-infix*
  (&!~V $!~V)
  (&!~N $!~N)
  (&->+ $->+)
  (&->N+ $->N+)
  (&!->V $!->V)
  (&!->N $!->N))
(define $Sticks (Mi "Sticks"))
(define $Sticks_V (_ $Sticks $V))
(define $Sticks_N (_ $Sticks $N))
;simulation of call-by-name
(define (Tl x)
  (Munder #:attr* '((accentunder "true")) x (Mo "&#732;" #:attr* '((stretchy "true")))))
(define (VdL s L j) (&vdash (_^ $lambda s L) j))
(define $nvdash (Mo "&nvdash;"))
(define-infix*
  (&vdash $vdash)
  (&nvdash $nvdash))
(define $simr (Mo "&sim;"))
(define $simo (Mover #:attr* '((accent "true")) (Mo "&sim;") (Mo "&#8728;")))
(define-infix*
  (&simr $simr)
  (&simo $simo))
(define (Bar0 M N) (: M (Mo "|") N))
(define (Bar M N) (par0 (Bar0 M N)))
(define (Semi0 M N) (: M (Mo ";") N))
(define (Semi M N) (par0 (Semi0 M N)))
(define $L^_1 (_prime $L $1))
(define (Rules . row*)
  (MB (apply Tab #:attr* '((rowspacing "0.8em")) "left left left" row*)))
(define (thunk:cbn_cbv.html)
  (parameterize ([separate-class? #t])
  (TnTmPrelude
   #:title "按名调用, 按值调用与λ演算"
   #:css "styles.css"
   (H1. "按名调用, 按值调用与" $lambda "演算")
   (P "G. D. Plotkin (University of Edinburgh人工智能学院机器智能系). 原文标题为"
      (Q "Call-by-name, call-by-value and the λ-calculus")
      ", 载于Theoretical Computer Science 1 (1975) 125-159, "
      "由R. Milner推荐, 1974年8月1日收稿.")
   (H2 "翻译术语对照")
   (set-attr*
    (SimpleTable
     ("英文" "中文")
     ("call-by-value / call-by-name" "按值调用 / 按名调用")
     ("standardisation theorem" "标准化定理")
     ("operational equality / contextual equality" "操作相等性 / 上下文相等性")
     ("simulation" "模拟")
     ("continuation" "延续")
     ("improper symbol" "非固有符号")
     ("abstraction / combination" "抽象 / 组合")
     ("substitution prefix" "代换前缀")
     ("alphabetic equivalence" "字母等价")
     ("lexicographic induction" "字典序归纳")
     ("closure / value closure" "闭包 / 值闭包")
     ("environment / control string / stack / dump" "环境 / 控制串 / 栈 / 转储")
     ("error state" "错误状态")
     ("normal order reduction" "正规序归约"))
    'align "center")
   (H2 "摘要")
   (P "本文通过按值调用与按名调用的区分, 考察ISWIM与" $lambda "演算之间的关系这一老问题. "
      "我们认为这一关系应当以一个标准化定理为中介. 由于这会导致一些困难, "
      "我们引入一个新的" $lambda "演算, 它的标准化定理与由SECD机器给出的 (但不带"
      (Em "letrec") "特性的) ISWIM有良好的对应. 接着我们引入ISWIM的一个按名调用变体, "
      "它与通常的" $lambda "演算有类似的对应. 然后我们通过给出每个语言在另一个语言中的模拟, "
      "以及每个演算在另一个演算中的解释, 来研究按值调用与按名调用之间的关系. "
      "这些是作为延续技术的又一应用而得到的. 全文都比较强调操作相等性 "
      "(或者说上下文相等性) 的概念. 如果项在一个演算中可以被证明相等, "
      "那么它们在对应的语言中就是操作相等的. 不幸的是, 两个模拟都不保持操作相等性.")
   (H2. "引论")
   (P "我们的意图是在" $lambda "演算的框架中研究按值调用与按名调用, "
      "这一框架最初由Landin用来阐明程序设计语言的特性 " (Cites 5 6 7)
      ". 为此, 对于每种调用机制, 我们建立一个程序设计语言和一个形式演算, "
      "然后表明二者如何相互确定. 之后, 我们给出按值调用程序设计语言在按名调用语言中的模拟, "
      "以及反方向的模拟" -- "这也给出了每个演算在另一个演算中的解释.")
   (P "如果把" $lambda "演算的项 (我们目前想的是" (: $lambda $K $hy $beta)
      "演算) 看作规则, 用一个归约关系表明它们如何被执行, "
      "并且确实用一个正规序归约序列以确定性的方式捕获所有可能的规范形式, "
      "那么我们就已经相当好地确定了一个程序设计语言.")
   (P "另一方面, 语言可以被看作给出了程序 (即演算的项) 之间的真等式. "
      "非形式地说, 如果一个程序可以在所有上下文中替换另一个程序而不"
      (Q "改变结果") " (参见 " (Cites 9 17) "), 那么从操作上说这两个程序相等. "
      "从这个角度看, 一个演算可以相对于程序设计语言是正确的.")
   (P "作为基于" $lambda "演算的程序设计语言的首要例子, 我们考虑ISWIM " (Cites 5 7)
      ", 不带递归算子, 也不带任何语法糖. 它有一个由SECD机器给出的操作语义. "
      "作为演算的首要例子, 我们取" (: $lambda $K $hy $beta $delta) "演算 " (Cites 2)
      " (" $delta "规则使比较更为容易). ")
   (P "不幸的是, 两者很难一致.")
   (P "(1) 有时SECD机器停机了, 而根据正规序归约, 它要么应当继续下去给出一个规范形式, "
      "要么不应当终止. 这是因为ISWIM不化简过程体.")
   (P "(2) 有时SECD机器永不停机, 而根据正规序归约, 它应当停机. "
      "这是因为ISWIM按值调用它的参数.")
   (P "所以人们不得不寻找别的程序设计语言/演算对. Wegner " (Cites 18)
      " {译注: 原文此处写作[19], 应为笔误.} 给出了一个机器, 它给出一个与" (: $lambda $K $hy $beta)
      "演算的正规序归约相对应的语言, 把 (1) 和 (2) 都看作SECD机器的缺点. "
      "McGowan " (Cites 8) " 给出了一个按值调用的机器和一个相应的修改过的正规序归约序列 "
      "(其中值 = 规范形式); 这就把 (1) 看作SECD机器的缺点, 但接受了 (2). "
      "然而他并没有给出一个按值调用的演算.")
   (P "我们的意图是研究程序设计机制, 因此我们接受SECD机器, 并寻找与之对应的演算"
      -- "在正文中称为" (_ $lambda $V) ". 值的概念被改为由SECD机器所诱导的那一个, "
      "并且我们给出一个正规序归约序列定理, 它在" (_ $lambda $V)
      "与ISWIM之间建立了良好的对应. 我们希望以此表明, ISWIM不只是某个平淡无奇的归约序列的规约. "
      "相反, 它不仅在计算上是自然的, 还产生了一个有趣的演算. "
      "它与这个演算的对应表明, 它对归约顺序的依赖比它的定义所显示的要小.")
   (P "为了研究按名调用, 我们定义一个按名调用的ISWIM, 它对应于SECD机器的某种修改, 而这种修改"
      (Em "保持") "上述值的概念不变; 并且我们表明, 通常的" (: $lambda $K $hy $beta $delta)
      "演算可以被看作按名调用的演算. 这为一种民间说法提供了依据.")
   (P "在这两种情形下, 从程序设计语言的角度看, 演算都是正确的.")
   (P "最后, 如上所述, 我们给出按值调用在按名调用中的模拟, 以及反方向的模拟. "
      "它们使用了在 " (Cites 3 10 12 15) " 中发展起来的延续技术. "
      "事实证明, 这些模拟也给出了每个形式系统在另一个形式系统中的解释, "
      "但不幸的是, 它们不保持操作相等性.")
   (P "从实用的角度看, 人们可以借助" (_ $lambda $V) ", 像 " (Cites 17)
      " 中那样寻找最优的或者改进的求值机制. 关于McCarthy递归定义系统的类似工作, 另见 "
      (Cites 16) ".")
   (P "在以后的一篇论文中, 我们将讨论这里所考虑的求值机制与某种Scott和Strachey "
      (Cites 14) " 风格的指称语义之间的关系.")
   (H2. "技术预备")
   (P $lambda "演算的项的集合由一个" (Em "变量") $x ", " $y ", " $z ", " $..h
      "的集合, 一个与之不交的" (Em "常量") $a ", " $b ", " $..h "的集合以及"
      (Em "非固有符号") $lambda ", " (Mo "(") ", " (Mo ")") "所决定.")
   (P "它由以下规则归纳地定义:")
   (P "(1) 任何变量都是项.")
   (P "(2) 任何常量都是项.")
   (P "(3) 若" $x "是变量且" $M "是项, 则" (Abs $x $M) "是项.")
   (P "(4) 若" $M "和" $N "是项, 则" (Comb $M $N) "也是项.")
   (P "形如" (Abs $x $M) "的项是一个" (Em "抽象") "; 形如" (Comb $M $N)
      "的项是一个组合. 一个项是一个" (Em "值") ", 当且仅当它不是组合. "
      "一般来说变量的集合是无穷的, 尽管常量的集合不必如此. 变量的集合记为Variables. "
      "全文都使用类似的约定. 我们也会用变量和常量分别作为取值于变量和常量的元变量. "
      (&= $M $N) "的意思是" $M "和" $N "是同一个项. 我们说" (_ $M $i) "在"
      (Comb $M_1 $M_2) "中处于" (Em "位置") $i " (" (&= $i (&cm $1 $2)) ").")
   (P "若" $M "是一个项, 它有一个自由变量的集合" (FV $M) "和一个约束变量的集合"
      (BV $M) ". 它们由以下规则归纳地定义:")
   (P "(1) " (&= (FV $x) (setE $x)) "; "
      (&= (FV (Comb $M $N)) (&cup (FV $M) (FV $N))) "; "
      (&= (FV (Abs $x $M)) (&setminus (FV $M) (setE $x))) ".")
   (P "(2) " (&= (BV $x) $empty) "; "
      (&= (BV (Comb $M $N)) (&cup (BV $M) (BV $N))) "; "
      (&= (BV (Abs $x $M)) (&cup (BV $M) (setE $x))) ".")
   (P "一个项是" (Em "闭的") ", 当且仅当" (&= (FV $M) $empty) ", 否则它是"
      (Em "开的") ". 项的" (Em "大小") (&abs $M) "由以下规则归纳地定义:"
      (MB (&= (&abs $x) (&abs $a) $1) "; "
          (&= (&abs (Abs $x $M)) (&+ (&abs $M) $1)) "; "
          (&= (&abs (Comb $M $N)) (&+ (&abs $M) (&abs $N))) "."))
   (P "给定一个由互不相同的变量组成的无穷列表" (&cm $x_1 $..h)
      ", 代换前缀由以下规则归纳地定义:"
      (MB (Lines
           (: (&= (Subst $M $x $x) $M) "; "
              (&= (Subst $M $x $y) $y) (Side "(若" (&!= $x $y) ")") ";")
           (: (&= (Subst $M $x $a) $a) ";")
           (: (&= (Subst $M $x (Comb $N $N^)) (Comb (Subst $M $x $N) (Subst $M $x $N^))) ";")
           (: (&= (Subst $M $x (Abs $x $N)) (Abs $x $N)) "; "
              (&= (Subst $M $x (Abs $y $N)) (Lam $z (Subst $M $x (Subst $z $y $N))))
              (Side "若" (&!= $x $y) ","))))
      "其中" $z "是由以下规则定义的变量:")
   (P "(1) 若" (&notin $x (FV $N)) "或" (&notin $y (FV $M)) ", 则" (&= $z $y) ".")
   (P "(2) 否则, " $z "是列表" (&cm $x_1 $x_2 $..h) "中第一个满足"
      (&notin $z (&cup (FV $N) (FV $M))) "的变量.")
   (P "这是一个良好的定义, 这一点在 " (Cites 2) " 中得到了证明, 在那里还可以找到代换前缀的其他性质.")
   (P "字母等价关系" $=a "由以下规则归纳地定义:")
   (P "(1) " (&=a $x $x) "且" (&=a $a $a) ".")
   (P "(2) 若" (&=a $M $M^) "且" (&=a $N $N^) ", 则" (&=a (Comb $M $N) (Comb $M^ $N^)) ".")
   (P "(3) 若" (&=a $M (Subst $x $y $M^)) ", 其中" (&= $x $y) "或" (&notin $x (FV $M^))
      ", 则" (&=a (Abs $x $M) (Abs $y $M^)) ".")
   (P "一般来说我们只关心证明项是字母等价的. 因此, 定义项时用的是哪个变量的集合, "
      "或者定义代换前缀时用的是哪个列表, 都是无关紧要的. 不过, 偶尔更完整地指定它们并证明语法上的相等"
      "会比较方便; 这不会导致任何一般性的损失.")
   (P "在第3节中, " $nil "将用于表示空序列, " $col "用于表示连接. 给定集合" $X ", "
      (^ $X $star) "是由" $X "的成员组成的序列的集合.")
   (P "给定集合" $X "和" $Y ", " (par0 (&->P $X $Y)) "是从" $X "到" $Y "的部分函数的集合. 若"
      (&in $f (par0 (&->P $X $Y))) ", " (Dom $f) "是它的定义域, 即"
      (&= (Dom $f) (setI (&in $x $X) (: (&in (Tup $x $y) $f) (Side "对某个" (&in $y $Y)))))
      ". 使用部分函数的表达式有定义, 当且仅当其中的函数在所示的参数处有定义. "
      "两个这样的表达式相等 (" $= "), 当且仅当它们都无定义, 或者都有定义且值相同. "
      "在类似的条件下, 它们字母等价 (" $=a ").")
   (P "给定一个关系" $-> " (通常使用中缀记号), " (Pow $-> $n) "是它的" $n "次幂 ("
      (&>= $n $0) "), " (Pow $-> $+) "是它的传递闭包, " (Pow $-> $star) "是它的自反传递闭包.")
   (P "偶尔我们会在比如说一对整数下标" (Tup $m $n) "上用" (Q "字典序归纳")
      "来证明一些东西. 所用的序" $<= "是这样的: " (&<= (Tup $m $n) (Tup $m^ $n^))
      "当且仅当" (&< $m $m^) ", 或者" (&= $m $m^) "且" (&<= $n $n^)
      ". 这样的证明可以用嵌套的普通归纳代替.")
   (H2. "ISWIM")
   (P "我们将要定义的ISWIM不带letrec, 不带任何语法糖, 也不带任何命令式特性. "
      "抽象语法也将被忽略. 给定某个无穷的变量集合和一个常量集合, 它的" (Em "程序")
      "的集合就是第2节中定义的闭项的集合.")
   ((example #:n "")
    "常量是" (Δ_ $n) " (" (&>= $n $0) "), " $Succ ", " $Pred "和" $Zero
    ". 变量是, 比如说, " (&cm $x_1 $x_2 $..h) ".")
   (P "为了完成程序设计语言的定义, 我们将指定求值函数"
      (&: $Eval_V (&->P $Programs $Programs))
      ". 它是相对于常量的一个解释而定义的, 这个解释由如下函数给出:"
      (MB (&: $Constapply (&->P (&c* $Constants $Constants) $ClosedValues)) "."))
   (P $Constapply "将给出" (_ $lambda $V) "的" $delta "规则. 正是由于这个原因, 我们不像Landin那样取"
      (&in $Constapply (&->P (&c* $Constants $ClosedValues) $ClosedValues))
      ", 因为那不会导致Curry " (Cites 2) " 意义下的" $delta
      "规则. 从实用的角度看, 这似乎没有失去多少可能性. 稍作修改, 我们就可以让"
      $Constapply "的值域为闭项 (Closed Terms).")
   (P "一个重要的特殊情形是, 常量集合是函数常量 (" $FConstants
      ") 与基本常量 (" $BConstants ") 的不交并, 并且" $Constapply "可以看作属于"
      (&->P (&c* $FConstants $BConstants) $ClosedValues) ".")
   ((example #:n "(续)")
    "常量和变量同上, 令"
    (&= $FConstants (setE $Succ $Pred $Zero)) "且"
    (&= $BConstants (setI (Δ_ $n) (&>= $n $0)))
    ", 并如下定义" $Constapply ":"
    (MB (Lines
         (: (&= (Constapply $Succ (Δ_ $n)) (Δ_ (&+ $n $1))) ",")
         (: (&= (Constapply $Pred (Δ_ (&+ $n $1))) (Δ_ $n)) ",")
         (: (&= (Constapply $Zero (Δ_ $0)) (Abs $x (Abs $y $x))) "且")
         (: (&= (Constapply $Zero (Δ_ (&+ $n $1))) (Abs $x (Abs $y $y)))
            (Side "(" (&>= $n $0) ")") ".")))
    )
   (P $Eval_V "的正式定义现在需要SECD机器. 应当指出, 直接用它来工作太过繁琐, "
      "所以我们将紧接着给出" $Eval_V "的一个等价定义, 证明它们等价, 并从此只使用较简单的那一个.")
   (P "SECD机器由一个状态的集合" $Dumps "和一个转移函数" $=> "给出. "
      (Eval_V $M) "是这样得到的: 用函数" (&: $Load (&-> $Programs $Dumps))
      "装入" $M ", 运行机器直到它停机, 然后用部分函数"
      (&: $Unload (&->P $Dumps $Programs)) "把它卸出.")
   (P $Dumps "是通过以下集合的定义来指定的: " $Closures ", " $Environments ", "
      $Controlstrings "和" $Stacks ".")
   (P $Closures "和" $Environments "由以下规则归纳地定义:")
   (P "(1) 若" (&cm $x_1 $..h $x_n) "是互不相同的变量, 且" $Cl_i " (" (&= $i (&cm $1 $n))
      ") 是闭包, 则" (setI (Tup (_ $x $i) $Cl_i) (&= $i (&cm $1 $n))) "属于"
      $Environments " (" (&>= $n $0) ").")
   (P "(2) 若" $E "是一个环境, 且" $M "是一个满足" (&sube (FV $M) (Dom $E))
      "的项, 则" (Clo $M $E) "是一个闭包.")
   (P "我们的定义在若干方面与Landin的不同. 主要的区别在于, 在 (2) 中我们允许" $M
      "是任何项, 而不只是" $lambda "表达式; 形如" (Clo $a $empty)
      "的闭包将为我们完成Landin那里相应的常量所完成的功能, 而其他的可能性则允许SECD机器的按名调用版本.")
   (P (Upd $E $Cl $x) "是唯一满足以下条件的环境" $E^ ": 若" (&!= $y $x) "则"
      (&= (app $E^ $y) (app $E $y)) ", 并且" (&= (app $E^ $x) $Cl) " ("
      (&in $Cl $Closures) ").")
   (P "函数" (&: $Real (&-> $Closures $Terms)) "由以下规则归纳地定义:"
      (MB (&= (Real (Clo $M $E))
              (: (Subst (Real (app $E $x_1)) $x_1 $..h)
                 (Subst (Real (app $E $x_n)) $x_n $M))) ",")
      "其中"
      (MB (&= (FV $M) (setE $x_1 $..h $x_n)) "."))
   (P "它给出一个闭包所" (Q "表示") "的项, 并将用于定义" $Unload ".")
   (P "现在, " (&= $Controlstrings (^ (par0 (&cup $Terms (setE $ap))) $star))
      ", 其中" (&notin $ap $Terms) ", 并且" (&= $Stacks (^ $Closures $star)) ".")
   (P "函数" $FV "被扩展到" $Controlstrings "上:"
      (MB (split4 (: (&= (FV $ap) $empty) ";")
                  (: (&= (FV (Cn $C_1 $..h $C_n))
                         (: (__^^ $Union (&= $i $1) $n) (FV (_ $C $i))))
                     (Side "(" (&>= $n $0) ").")))))
   (P "最后, " $Dumps "由以下规则归纳地定义:")
   (P "(1) " $nil "是一个转储.")
   (P "(2) 若" $S "是一个栈, " $E "是一个环境, " $C "是一个满足" (&sube (FV $C) (Dom $E))
      "的控制串, 并且" $D "是一个转储, 则" (Tup $S $E $C $D) "是一个转储.")
   (P "转移函数" (&in $=> (par0 (&->P $Dumps $Dumps))) "由以下规则定义:"
      (MB (Lines
           (: "(1) " (&=> (Tup (Cn $Cl $S) $E $nil (Tup $S^ $E^ $C^ $D^))
                          (Tup (Cn $Cl $S^) $E^ $C^ $D^)) ",")
           (: "(2) " (&=> (Tup $S $E (Cn $x $C) $D) (Tup (Cn (app $E $x) $S) $E $C $D)) ",")
           (: "(3) " (&=> (Tup $S $E (Cn $a $C) $D) (Tup (Cn (Clo $a $empty) $S) $E $C $D)) ",")
           (: "(4) " (&=> (Tup $S $E (Cn (Abs $x $M) $C) $D)
                          (Tup (Cn (Clo (Abs $x $M) $E) $S) $E $C $D)) ",")
           (: "(5) " (&=> (Tup (Cn (Clo (Abs $x $M) $E^) $Cl $S) $E (Cn $ap $C) $D)
                          (Tup $nil (Upd $E^ $Cl $x) $M (Tup $S $E $C $D))) ",")
           (: "(6) " (&=> (Tup (Cn (Clo $a $E^) (Clo $b $E^^) $S) $E (Cn $ap $C) $D)
                          (Tup (Cn (Clo (Constapply $a $b) $empty) $S) $E $C $D)) ",")
           (: "(7) " (&=> (Tup $S $E (Cn (Comb $M $N) $C) $D)
                          (Tup $S $E (Cn $N $M $ap $C) $D)) "."))))
   (P "现在" $Load "和" $Unload "由以下规则定义:"
      (MB (Lines
           (&= (Load $M) (Tup $nil $empty $M $nil))
           (&= (Unload (Tup $Cl $empty $nil $nil)) (Real $Cl)))))
   (P "求值函数现在可以定义为:"
      (MB (&= (Eval_V $M) $N)
          (Side "当且仅当对某个转储" $D ", " (&=>* (Load $M) $D)
                "且" (&= $N (Unload $D)) ".")))
   ((example #:n "(续)")
    "现在可以容易地定义所有部分递归函数. 作为递归算子, 不应当使用"
    (&= $Y (Lam $f (par0 (: (Abs $x (: $f (Comb $x $x))) (Abs $x (: $f (Comb $x $x)))))))
    ", 而应当使用"
    (&= $Z (Lam $f (par0 (: (Abs $x (: $f (Abs $z (: $x $x $z))))
                            (Abs $x (: $f (Abs $z (: $x $x $z))))))))
    " " (Cites 11 19) ". 要点在于" (Eval_V (Comb $Y $M)) "总是无定义的"
    -- "这可以用" (Ref "iswim-thm1") "表明" -- "而" $Z
    "的设计正是为了避免这一困难, 读者如果试着用它来定义, 比如说, 加法, 就会发现这一点.")
   (P "鉴于第6节, 带letrec的ISWIM看起来很有可能可以翻译成不带letrec的ISWIM.")
   (P "如上所述, " $Eval_V "的这一定义直接用起来实在太笨拙, 我们宁愿使用一个具有简单递归定义的函数"
      (&: $eval_V (&->P $Programs $Programs)) ", 它使用代换而不是闭包. 它的非形式定义是:"
      (MB (Lines
           (split4 (: (&= (eval_V $a) $a) ";") (&= (eval_V (Lam $x $M)) (Lam $x $M)))
           (&= (eval_V (: $M $N))
               (choice0 (list (list (eval_V (Subst $N^ $x $M^))
                                    (Txt "(若" (&= (eval_V $M) (Abs $x $M^)) "且"
                                         (&= (eval_V $N) $N^) ")"))
                              (list (Constapply $a $b)
                                    (Txt "(若" (&= (eval_V $M) $a) "且"
                                         (&= (eval_V $N) $b) ")"))))))))
   (P "形式地, 对于闭项" $M "和" $N ", 我们通过对" $t "归纳来定义谓词"
      (Q $M "在时刻" $t "具有值" $N) ".")
   (P "(1) " $a "在时刻1具有值" $a "; " (Abs $x $M) "在时刻1具有值" (Abs $x $M) ".")
   (P "(2) 若" $M "在时刻" $t "具有值" (Abs $x $M^) ", " $N "在时刻" $t^ "具有值" $N^
      ", 并且" (Subst $N^ $x $M^) "在时刻" $t^^ "具有值" $L ", 则" (Comb $M $N) "在时刻"
      (&+ $t $t^ $t^^ $1) "具有值" $L ".")
   (P "(3) 若" $M "在时刻" $t "具有值" $a ", 且" $N "在时刻" $t^ "具有值" $b
      ", 那么如果" (Constapply $a $b) "有定义, " (Comb $M $N) "在时刻" (&+ $t $t^ $1)
      "具有值" (Constapply $a $b) ".")
   (P "于是可以看出, 若" $M "在时刻" $t ", " $t^ "分别具有值" $N ", " $N^ ", 则"
      (&= $N $N^) "且" (&= $t $t^) ". 因此下面是一个部分函数的良好定义:"
      (MB (&= (eval_V $M) $N) (Side "当且仅当" $M "在某个时刻具有值" $N ".")))
   (P "上述定义中的" $t "为归纳证明提供了一个很好的抓手. 显然, 若" (&=a $M $M^)
      ", 则" (eval_V $M) "在时刻" $t "具有值" $N ", 当且仅当对某个" (&=a $N^ $N) ", "
      $M^ "在时刻" $t "具有值" $N^ ".")
   (P "从这个定义也可以清楚地看出, 如果" (eval_V $M) "存在, 那么它是一个闭的值; "
      "鉴于把开的值也纳入值的集合是很自然的, 这就为我们关于值的术语提供了依据.")
   (P "下一个定理表明, 在字母等价的意义下, " $eval_V "和" $Eval_V "是同一个函数.")
   ((Theorem #:id "iswim-thm1")
    "对于任何程序" $M ", " (&=a (Eval_V $M) (eval_V $M)) ".")
   (P "这个定理证明了 (在我们证明了它之后) 我们在数学上方便的决定是合理的: 取" $eval_V
      "的定义同时作为" $Eval_V "的定义, 而不是通过SECD机器的那个定义. "
      "之后对这个定义所断言的结果, 在字母等价的意义下, 对于使用SECD机器的那个定义也将成立, "
      "而这才是真正要紧的.")
   (P (Ref "iswim-thm1") "的证明需要三个引理.")
   (P "值闭包和值环境的概念由以下规则归纳地定义:")
   (P "(1) 闭包" (Clo $M $E) "是一个" (Em "值") "闭包, 当且仅当" $M "是一个抽象或常量, 并且"
      $E "是一个值环境.")
   (P "(2) 环境" $E "是一个" (Em "值") "环境, 当且仅当对" (Dom $E) "中的每个变量" $x ", "
      (app $E $x) "是一个值闭包.")
   (P "值闭包与Landin的闭包相当接近地对应.")
   ((Lemma #:id "iswim-lem1")
    "设" (Clo (Lam $y $M) $E) "和" (Clo $N $E^) "是值闭包, "
    (&=a (Real (Clo (Lam $y $M) $E)) (Abs $x $M^)) "且" (&=a (Real (Clo $N $E^)) $N^)
    ". 则" (&=a (Real (Clo $M (Upd $E (Clo $N $E^) $y))) (Subst $N^ $x $M^)) ".")
   (P "我们略去这个引理的直接证明.")
   ((Lemma #:id "iswim-lem2")
    "设" $E "是一个值环境, " (Clo $M $E) "是一个闭包, 并且" $M^^ "是" (Real (Clo $M $E))
    "在时刻" $t "的值. 则对于所有满足" (&sube (FV $C) (Dom $E)) "的" $S ", " $E ", " $C
    "和" $D ", 以及某个" (&>= $t^ $t) ", "
    (&=>^ $t^ (Tup $S $E (Cn $M $C) $D) (Tup (Cn (Clo $M^ $E^) $S) $E $C $D))
    ", 其中" (Clo $M^ $E^) "是一个值闭包, 且" (&=a (Real (Clo $M^ $E^)) $M^^) ".")
   ((proof)
    "对" $t "归纳."
    (P (Case "情形1.") " " $M "是一个常量. 这时"
       (MB (&= (Real (Clo $M $E)) $M $M^^) (Side "且") $quad (&= $t $1) "."))
    (P "由于"
       (MB (&=> (Tup $S $E (Cn $M $C) $D) (Tup (Cn (Clo $M $empty) $S) $E $C $D)) ",")
       "我们可以取" (&= (Clo $M^ $E^) (Clo $M $empty)) "以及" (&= $t^ $1) ".")
    (P (Case "情形2.") " " $M "是一个抽象. 这时"
       (MB (&= $M^^ (Real (Clo $M $E))) (Side "且") $quad (&= $t $1) "."))
    (P "由于"
       (MB (&=> (Tup $S $E (Cn $M $C) $D) (Tup (Cn (Clo $M $E) $S) $E $C $D)) ",")
       "我们可以取" (&= (Clo $M^ $E^) (Clo $M $E)) "以及" (&= $t^ $1) ".")
    (P (Case "情形3.") " " $M "是一个变量. 这时"
       (MB (&= $M^^ (Real (app $E $M))) (Side "且") $quad (&= $t $1) "."))
    (P "由于"
       (MB (&=> (Tup $S $E (Cn $M $C) $D) (Tup (Cn (app $E $M) $S) $E $C $D)) ",")
       "我们可以取" (&= (Clo $M^ $E^) (app $E $M)) "以及" (&= $t^ $1) ".")
    (P (Case "情形4.") " " (&= $M (Comb $M_1 $M_2)) "是一个组合. 那么"
       (MB (&= (Real (Clo $M $E)) (: (Real (Clo $M_1 $E)) (Real (Clo $M_2 $E))) (: $N_1 $N_2))
           (Side "(不妨这样记).")))
    (P (Case "子情形1.") " " (Abs $x $N_3) "是" $N_1 "在时刻" $t_1 "的值, " $N_4 "是" $N_2
       "在时刻" $t_2 "的值, " $M^^ "是" (Subst $N_4 $x $N_3) "在时刻" $t_3 "的值, 并且"
       (&= $t (&+ $t_1 $t_2 $t_3 $1)) ".")
    (P "那么由归纳假设, 存在" (&>= (_prime $t $i) (_ $t $i)) " (" (&= $i (&cm $1 $2))
       ") 使得"
       (MB (Trans
            (list (Tup $S $E (Cn (Comb $M_1 $M_2) $C) $D) $=>
                  (Tup $S $E (Cn $M_2 $M_1 $ap $C) $D))
            (list "" (=>^ $t^_2) (Tup (Cn (Clo $M^_2 $E^_2) $S) $E (Cn $M_1 $ap $C) $D))
            (list "" (=>^ $t^_1) (: (Tup (Cn (Clo $M^_1 $E^_1) (Clo $M^_2 $E^_2) $S) $E
                                           (Cn $ap $C) $D) ","))))
       "其中"
       (MB (&=a (Real (Clo $M^_1 $E^_1)) (Lam $x $N_3)) (Side "且")
           (&=a (Real (Clo $M^_2 $E^_2)) $N_4) ",")
       "并且" (Clo (_prime $M $i) (_prime $E $i)) "都是值闭包.")
    (P "这里对某个" $M^_3 "有" (&= $M^_1 (Lam $y $M^_3)) ", 并且"
       (MB (&=a (Real (Clo $M^_3 (Upd $E^_1 (Clo $M^_2 $E^_2) $y))) (Subst $N_4 $x $N_3)))
       "(" (Ref "iswim-lem1") ").")
    (P "现在,"
       (MB (Trans
            (list (Tup (Cn (Clo $M^_1 $E^_1) (Clo $M^_2 $E^_2) $S) $E (Cn $ap $C) $D) $=>
                  (Tup $nil (Upd $E^_1 (Clo $M^_2 $E^_2) $y) $M^_3 (Tup $S $E $C $D)))
            (list "" (=>^ $t^_3)
                  (Tup (Clo $M^ $E^) (Upd $E^_1 (Clo $M^_2 $E^_2) $y) $nil (Tup $S $E $C $D)))
            (list "" $=> (: (Tup (Cn (Clo $M^ $E^) $S) $E $C $D) ","))))
       "{译注: 原文第二行的环境写作" (Upd $E^_1 (Clo $M^_2 $E^_2) $x) ", 应为笔误.} "
       "其中, 由归纳假设, " (Real (Clo $M^ $E^)) "在字母等价的意义下是"
       (Real (Clo $M^_3 (Upd $E^_1 (Clo $M^_2 $E^_2) $y))) "在时刻" (&<= $t_3 $t^_3)
       "的值, 并且" (Clo $M^ $E^) "是一个值闭包. 取" (&= $t^ (&+ $t^_1 $t^_2 $t^_3 $3))
       "就完成了这个子情形.")
    (P (Case "子情形2.") " " $a "是" $N_1 "在时刻" $t_1 "的值, " $b "是" $N_2 "在时刻" $t_2
       "的值, 并且" (&= (Constapply $a $b) $M^^) "且" (&= $t (&+ $t_1 $t_2 $1)) ".")
    (P "由归纳假设, 存在" (&>= (_prime $t $i) (_ $t $i)) " (" (&= $i (&cm $1 $2)) ") 以及值环境"
       (_prime $E $i) " (" (&= $i (&cm $1 $2)) ") 使得"
       (MB (Trans
            (list (Tup $S $E (Cn (Comb $M_1 $M_2) $C) $D) $=>
                  (Tup $S $E (Cn $M_2 $M_1 $ap $C) $D))
            (list "" (=>^ $t^_2) (Tup (Cn (Clo $b $E^_2) $S) $E (Cn $M_1 $ap $C) $D))
            (list "" (=>^ $t^_1) (Tup (Cn (Clo $a $E^_1) (Clo $b $E^_2) $S) $E (Cn $ap $C) $D))
            (list "" $=> (Tup (Cn (Clo $M^^ $empty) $S) $E $C $D))))
       "取" (&= $t^ (&+ $t^_1 $t^_2 $2)) "以及" (&= (Clo $M^ $E^) (Clo $M^^ $empty))
       "就完成了证明."))
   (P "如果" (&=>^ $t $D $D^) ", 其中" $D^ "不具有" (Tup $Cl $empty $nil $nil)
      "的形式, 并且对任何" $D^^ "都没有" (&!=> $D^ $D^^) ", 那么就说" $D
      (Em "陷入了一个错误状态") " (即" $D^ ").")
   ((Lemma #:id "iswim-lem3")
    "设" $E "是一个值环境, " (Clo $M $E) "是一个闭包. 如果" (Real (Clo $M $E))
    "在任何时刻" (&<= $t^ $t) "都没有值, 那么对于所有满足" (&sube (FV $C) (Dom $E))
    "的" $S ", " $C ", " $D ", 要么" (Tup $S $E (Cn $M $C) $D) "陷入一个错误状态, 要么对某个"
    $D^ "有" (&=>^ $t (Tup $S $E (Cn $M $C) $D) $D^) ". (" (&>= $t $1) ").")
   ((proof)
    "对" $t "归纳. 对于" (&= $t $1) ", 结果是显然的. 否则, " (Real (Clo $M $E))
    ", 从而" $M ", 必定是一个组合, 不妨记为" (Comb $M_1 $M_2) ". 那么"
    (MB (&=> (Tup $S $E (Cn (Comb $M_1 $M_2) $C) $D) (Tup $S $E (Cn $M_2 $M_1 $ap $C) $D)) ".")
    (P "如果" (Real (Clo $M_2 $E)) "在任何时刻" (: $<= (par0 (&- $t $1))) "都没有值, "
       "那么把归纳假设应用于" (Clo $M_2 $E) "就得到结果.")
    (P "否则, 设" $M^^_2 "是" (Real (Clo $M_2 $E)) "在时刻" (&<= $t_2 (par0 (&- $t $1)))
       "的值. 由" (Ref "iswim-lem2") ", "
       "{译注: 原文此处写作" (Q "由引理1") ", 应为笔误.} "
       (MB (&=>^ $t^_2 (Tup $S $E (Cn $M_2 $M_1 $ap $C) $D)
              (Tup (Cn (Clo $M^_2 $E^_2) $S) $E (Cn $M_1 $ap $C) $D)) ",")
       "其中" (&>= $t^_2 $t_2) ", " (Clo $M^_2 $E^_2) "是一个值闭包, 且"
       (&=a (Real (Clo $M^_2 $E^_2)) $M^^_2) ". 如果" (&>= $t^_2 (par0 (&- $t $1)))
       ", 我们就完成了, 所以可以假设" (&< $t^_2 (par0 (&- $t $1))) ".")
    (P "如果" (Real (Clo $M_1 $E)) "在任何时刻" (: $<= (par0 (&- $t $1 $t^_2)))
       "都没有值, 那么把归纳假设应用于" (Clo $M_1 $E) "就得到结果.")
    (P "否则, 设" $M^^_1 "是" (Real (Clo $M_1 $E)) "在时刻" (&<= $t_1 (par0 (&- $t $1 $t^_2)))
       "的值. 由" (Ref "iswim-lem2") ", "
       (MB (&=>^ $t^_1 (Tup (Cn (Clo $M^_2 $E^_2) $S) $E (Cn $M_1 $ap $C) $D)
              (Tup (Cn (Clo $M^_1 $E^_1) (Clo $M^_2 $E^_2) $S) $E (Cn $ap $C) $D)) ",")
       "其中" (&>= $t^_1 $t_1) ", " (Clo $M^_1 $E^_1) "是一个值闭包, 且"
       (&=a (Real (Clo $M^_1 $E^_1)) $M^^_1) ". 如果" (&>= $t^_1 (par0 (&- $t $1 $t^_2)))
       ", 我们就完成了, 所以可以假设" (&< $t^_1 (par0 (&- $t $1 $t^_2)))
       ". 现在论证分成三种情形.")
    (P (Case "情形1.") " " (&= $M^_1 (Abs $x $M_3)) ". 现在,"
       (MB (&=> (Tup (Cn (Clo (Lam $x $M_3) $E^_1) (Clo $M^_2 $E^_2) $S) $E (Cn $ap $C) $D)
                (Tup $nil (Upd $E^_1 (Clo $M^_2 $E^_2) $x) $M_3 (Tup $S $E $C $D))) "."))
    (P "如果" (&= $t (par0 (&+ $t^_1 $t^_2 $2))) ", 我们就完成了. 否则, 令"
       (&= $E^_3 (Upd $E^_1 (Clo $M^_2 $E^_2) $x)) ", 如果" (Real (Clo $M_3 $E^_3))
       "在任何时刻" (: $<= (par0 (&- $t $t^_1 $t^_2 $2))) "都没有值, "
       "那么结果由归纳假设得出. 否则, 如果它在这样的某个时刻有值, 那么这个值在字母等价的意义下必定是"
       (Real (Clo $M $E)) "的值 (如同" (Ref "iswim-lem2") "的证明中那样), 因而后者在时刻"
       (&<= (&+ $t_2 $t_1 $t_3 $2) (&+ $t^_2 $t^_1 (par0 (&- $t $t^_1 $t^_2 $2)) $2) $t)
       "有值, 这与最初的假设矛盾.")
    (P (Case "情形2.") " " $M^_1 "和" $M^_2 "是常量, 并且" (Constapply $M^_1 $M^_2)
       "有定义. 这时" (Real (Clo $M $E)) "在时刻"
       (&<= (&+ $t_1 $t_2 $2) (par0 (&+ $t^_1 $t^_2 $2)) $t) "有值, 这与最初的假设矛盾.")
    (P (Case "情形3.") " 对于" $M^_1 "和" $M^_2 "的所有其他可能性, 都会发生错误停机."))
   (P (B "定理" (Ref "iswim-thm1") "的证明.") " 设" (&= (eval_V $M) $M^^) ". 那么在某个时刻"
      $t ", " $M^^ "是" $M "在时刻" $t "的值. 由" (Ref "iswim-lem2") ","
      (MB (&=>^ $+ (Tup $nil $empty $M $nil) (Tup (Clo $M^ $E^) $empty $nil $nil)) ",")
      "其中" (&=a (Real (Clo $M^ $E^)) $M^^) ". 所以" (&=a (Eval_V $M) $M^^) ".")
   (P "另一方面, 设" $M "在任何时刻都没有值. 那么由" (Ref "iswim-lem3") ", 要么"
      (Tup $nil $empty $M $nil) "陷入一个错误状态, 要么对每个" $t "都有一个" $D "使得"
      (&=>^ $t (Tup $nil $empty $M $nil) $D) ". 无论哪种情形, " (Eval_V $M)
      "也都没有定义, 这就完成了证明.")
   (H2. $lambda_V "演算")
   (P "一个合适的" $lambda_V "演算可以这样得到: 简单地限制由" $Constapply "所诱导的"
      (: $lambda $K $hy $beta $delta) "演算中的" $beta "规则. 明确地说, " $lambda_V
      "演算的公式具有" (&= $M $N) "的形式, 其中" $M "和" $N "是项. 给定一个函数" $Constapply
      ", 它的规则如下:"
      (Rules
       (list (Txt "I1.") (&= (Abs $x $M) (: (Lam $y (Subst $y $x $M))))
             (Txt "(" (&notin $y (FV $M)) "). (" $alpha "规则)"))
       (list (Txt "2.") (&= (: (Abs $x $M) $N) (Subst $N $x $M))
             (Txt "(若" $N "是一个值). (" $beta "规则)"))
       (list (Txt "3.") (&= (Comb $a $b) (Constapply $a $b))
             (Txt "(若它有定义). (" $delta "规则)"))
       (list (Txt "II1.") (&= $M $M) "")
       (list (Txt "2.") (&rule (&= $M $N) (&= $N $L) (&= $M $L)) "")
       (list (Txt "3.") (&rule (&= $M $N) (&= $N $M)) "")
       (list (Txt "III1.") (: (&rule (&= $M $N) (&= (: $M $Z) (: $N $Z))) ", "
                              (&rule (&= $M $N) (&= (: $Z $M) (: $Z $N)))) "")
       (list (Txt "2.") (&rule (&= $M $N) (&= (Lam $x $M) (Lam $x $N))) "")))
   (P (Vd_V (&= $M $N)) "的意思是, " (&= $M $N) "可以由上述规则证明.")
   (P (Vd_V (&>= $M $N)) "的意思是, " (&= $M $N) "可以不使用II3而由上述规则证明.")
   (P "在 " (Cites 4) " 中, Goodman发展了看起来是与之对应的按值调用组合子逻辑.")
   (P "首先我们为" $lambda_V "演算发展一些初等理论.")
   ((Theorem #:id "v-thm1")
    "若" (Vd_V (&= $M $N)) "且" $L "是一个值, 则" (Vd_V (&= (Subst $L $x $M) (Subst $L $x $N))) ".")
   ((proof)
    "对" (&= $M $N) "的证明的步数归纳. 证明按照" (&= $M $N)
    "的证明中所用的最后一条规则分成若干情形, 与 " (Cites 2) " §3.E中定理3的证明类似.")
   (P $L "是一个值的这个假设是必要的. 例如, 若"
      (&= $L (: (Abs $x (: $x $x $x)) (Abs $x (: $x $x $x)))) ", "
      (&= $M (: (Abs $x (Abs $x $x)) (par0 $x))) "且" (&= $N (Abs $x $x))
      ", 那么通过一次" $beta "归约有" (Vd_V (&= $M $N)) ", 但并非"
      (Vd_V (&= (Subst $L $x $M) (Subst $L $x $N))) ", 这一点可以从 (待证的) Church-Rosser定理看出: "
      (Subst $L $x $M) "只能归约到一个" $alpha "等价的项, 而" (&= (Subst $L $x $N) $N)
      "是" $lambda_V "规范形式 (即没有按值调用的" $beta "可约式或" $delta
      "可约式 (见下文)), 并且与" (Subst $L $x $M) "不是" $alpha
      "等价的. 所以自由变量应当被看作取值于值而非任意的项; "
      "在一个模型中, 人们会期望它们被解释为在一个受限的论域上全称量化.")
   ((Theorem #:id "v-thm2")
    "(Church-Rosser定理). 若" (Vd_V (&>= $M_1 (_ $M $i))) " (" (&= $i (&cm $2 $3))
    "), 则对某个" $M_4 ", " (Vd_V (&>= (_ $M $i) $M_4)) " (" (&= $i (&cm $2 $3)) ").")
   ((proof)
    "主要的工具是下面定义的平行归约关系" $>=1 ". 容易证明, " (Vd_V (&>= $M $N))
    "当且仅当存在" (&cm $N_1 $..h $N_n) "使得" (&= $M $N_1) ", "
    (&vdash $lambda^_V (&>=1 (_ $N $i) (_ $N (&+ $i $1))))
    " (" (&<= $1 $i (par0 (&- $n $1))) ") 并且" (&=a (_ $N $n) $N)
    ". 然后利用" (Ref "v-lem5") ", 一个直接的情形分析就证明了: 若"
    (&>=1 $M_1 (_ $M $i)) " (" (&= $i (&cm $2 $3)) "), 则对某些" $M_4 ", " $M_5 ", "
    (&>=1 $M_2 $M_4) ", " (&>=1 $M_3 $M_5) "且" (&=a $M_4 $M_5)
    ". {译注: 原文此处写作" (&= $i (&cm $1 $2)) ", 应为笔误.} "
    "于是定理由一个简单的归纳得出. 这是Tait的方法 " (Cites 1) ". 细节既是常规的, 也被略去了.")
   (P "和通常一样, 这个定理的推论是: " (Vd_V (&= $M $N)) "当且仅当存在一个" $Z "使得"
      (Vd_V (&>= $M $Z)) "且" (Vd_V (&>= $N $Z)) ". 一个按值调用的规范形式是一个既没有按值调用的"
      $beta "可约式也没有" $delta "可约式的项, 其中这样的" $beta "可约式是形如"
      (: (Abs $x $M) $N) "的项, " $N "是一个值, 而" $delta "可约式是形如" (Comb $a $b)
      "且" (Constapply $a $b) "有定义的项. 容易看出, 若" (Vd_V (&>= $M $N)) "且" $M
      "是按值调用的规范形式, 则" (&=a $M $N) ".")
   (P "对" $lambda_V "的修改一般会导致Church-Rosser定理不成立. 例如, 如果把值的定义改为通常的"
      (: $lambda $K $hy $beta $delta)
      "意义下的规范形式, 就会发生这种情况, 而这对于McGowan " (Cites 8)
      " 所使用的那种归约序列来说是很自然的. 这时与下面" (Ref "v-lem5")
      "类似的引理就不成立了, 因为具有规范形式这一性质在代换下不保持. "
      "作为Church-Rosser定理的反例, 取"
      (&= $M_1 (: (Abs $x (: (Abs $y $z) (par0 (: $x (Abs $x (: $x $x $x))))))
                  (par0 (Lam $x (: $x $x $x)))))
      ", " (&= $M_2 $z) "以及"
      (&= $M_3 (: (Abs $y $z) (par0 (: (Abs $x (: $x $x $x)) (Abs $x (: $x $x $x)))))) ".")
   (P "类似地, 如果加入一条" $eta "规则, 定理就会不成立, 因为这条规则不保持是一个值这一性质, "
      "因此" (Ref "v-lem5") "的相应版本不成立. 取"
      (&= $M_1 (: (Abs $x $y) (par0 (Lam $x (: (par0 (: (Abs $x (: $x $x $x)) (Abs $x (: $x $x $x)))) $x)))))
      ", " (&= $M_2 $y) "以及"
      (&= $M_3 (: (Abs $x $y) (par0 (: (Abs $x (: $x $x $x)) (Abs $x (: $x $x $x))))))
      ", 就给出了Church-Rosser定理的一个反例.")
   (P "接下来是我们对Curry标准化定理的类比. 它给出一个正规序归约序列, 并与" $Eval_V
      "联系起来. 为此, 我们需要左归约, 平行归约和标准归约序列 (s.r.序列) 的定义. "
      "我们的证明将避免明确地提到可约式.")
   (P "左归约" $->V "是项之间满足以下条件的最小关系:")
   (P "1. " (&->V (: (Abs $x $M) $N) (Subst $N $x $M)) " (当" $N "是一个值时).")
   (P "2. " (&->V (Comb $a $b) (Constapply $a $b)) " (当它有定义时).")
   (P "3. 若" (&->V $M $M^) ", 则" (&->V (Comb $M $N) (Comb $M^ $N)) ".")
   (P "4. 若" (&->V $M $M^) ", 则" (&->V (Comb $N $M) (Comb $N $M^)) ", 当" $N "是一个值时.")
   (P "注意" $->V "是一个部分函数, 并且若" (&->V $M $N) ", 则" $M "不是一个值. 非形式地说, 若"
      (&->V $M $N) ", 则" $N "是通过归约" $M "中最左边的, 不在某个" $lambda
      "的辖域之内的可约式而得到的.")
   ((Lemma #:id "v-lem1")
    "若" (&=a $M (&->V $M^ $N^)) ", 则存在一个" $N "使得" (&->V $M (&=a $N $N^)) ".")
   (P "我们略去这个证明, 它相当直接.")
   (P "为了定义平行归约, 我们使用一个小的形式系统, 它的公式具有" (&>=1 $M $N)
      "的形式, 其中" $M "和" $N "是项, 它的规则是:"
      (Rules
       (list (Txt "I1.") (&rule (&>=1 $M $M^) (&>=1 $N $N^) (&>=1 (: (Abs $x $M) $N) (Subst $N^ $x $M^)))
             (Txt "(若" $N "是一个值)"))
       (list (Txt "2.") (&>=1 (Comb $a $b) (Constapply $a $b)) (Txt "(当它有定义时)"))
       (list (Txt "II1.") (&>=1 $M $M) "")
       (list (Txt "2.") (&rule (&>=1 $M $M^) (&>=1 (Abs $x $M) (Abs $x $M^))) "")
       (list (Txt "3.") (&rule (&>=1 $M $M^) (&>=1 $N $N^) (&>=1 (Comb $M $N) (Comb $M^ $N^))) "")))
   (P (&vdash $lambda^_V (&>=1 $M $N)) "的意思是" (&>=1 $M $N)
      "可以用上述规则证明; 在不引起混淆时, 我们就直接写" (&>=1 $M $N) ".")
   (P "我们在证明上引入一个大小度量, 它对应于" $beta "归约和" $delta "归约的"
      (Q "隐含") "次数. 定义是对显然的" (Q "证明步数") "度量进行归纳, "
      "并按照所应用的最后一条规则分成若干情形. 令" (appl $n $x $M) "为" $x "在" $M
      "中自由出现的次数.")
   (P "I1. 若" (&>=1 $M $M^) "的证明的归约大小为" $p_M ", " (&>=1 $N $N^) "的证明的归约大小为"
      $p_N ", 则该证明的归约大小为" (&+ $p_M (: (nn $x $M^) $p_N) $1) ".")
   (P "I2. 该证明的归约大小为1.")
   (P "II1. 该证明的归约大小为0.")
   (P "II2. 该证明的归约大小与" (&>=1 $M $M^) "的证明相同.")
   (P "II3. 若" (&>=1 $M $M^) "的证明的归约大小为" $p_M ", " (&>=1 $N $N^)
      "的证明的归约大小为" $p_N ", 则该证明的归约大小为" (&+ $p_M $p_N) ".")
   (P "注意, 若" (&>=1 $M $N) "的一个证明的归约大小为0, 则" (&= $M $N) ".")
   ((Lemma #:id "v-lem2")
    "若" (&=a $M (&>=1 $M^ $N^)) ", 则存在一个" $N "使得" (&>=1 $M (&=a $N $N^)) ".")
   ((Lemma #:id "v-lem3")
    (Vd_V (&>= $M $N)) "当且仅当存在" (&cm $M_1 $..h $M_k) "使得"
    (&= $M (&>=1 $M_1 $..h (&=a $M_k $N))) ".")
   (P "我们略去这些引理的相当直接的证明.")
   (P "标准归约序列 (s.r.序列) 由以下规则归纳地定义:")
   (P "1. 任何变量" $x "或常量" $a "都是一个s.r.序列.")
   (P "2. 若" (&cm $N_2 $..h $N_k) "是一个s.r.序列, 并且" (&->V $N_1 $N_2) ", 则"
      (&cm $N_1 $..h $N_k) "是一个s.r.序列.")
   (P "3. 若" (&cm $N_1 $..h $N_k) "是一个s.r.序列, 则" (&cm (Abs $x $N_1) $..h (Abs $x $N_k))
      "也是.")
   (P "4. 若" (&cm $M_1 $..h $M_j) "和" (&cm $N_1 $..h $N_k) "是s.r.序列, 则"
      (&cm (Comb $M_1 $N_1) $..h (Comb $M_j $N_1) $..h (Comb $M_j $N_k)) "也是.")
   ((Lemma #:id "v-lem4")
    "若" (&cm $N_1 $..h $N_k) "是一个s.r.序列, 并且" (&=a $M_1 $N_1) ", 则存在一个s.r.序列"
    (&cm $M_1 $..h $M_k) "使得" (&=a $M_k $N_k) ".")
   (P "同样, 证明既直接又被略去了.")
   (P "我们的目标是证明:")
   ((Theorem #:id "v-thm3")
    "(标准化定理). " (Vd_V (&>= $M $N)) "当且仅当存在一个s.r.序列" (&cm $N_1 $..h $N_k)
    "使得" (&= $M $N_1) "且" (&=a $N_k $N) ".")
   ((Lemma #:id "v-lem5")
    "若存在" (&>=1 $M $M^) "的一个归约大小为" $p_M "的证明, 以及" (&>=1 $N $N^)
    "的一个归约大小为" $p_N "的证明, 其中" $N "是一个值, 那么存在"
    (&>=1 (Subst $N $x $M) $L) "的一个证明, 其中" (&=a $L (Subst $N^ $x $M^))
    ", 其归约大小" (: $<= (&+ $p_M (: (nn $x $M^) $p_N))) ".")
   ((proof)
    "对" $M "的大小归纳, 并按照证明中所应用的最后一条规则分情形."
    (P "I1. 这里" (&= $M (: (Abs $y $M_1) $M_2)) ", 有" (&>=1 $M_1 $M^_1) "的一个归约大小为"
       $p_M1 "的证明, " (&>=1 $M_2 $M^_2) "的一个归约大小为" $p_M2 "的证明, "
       (&= $p_M (&+ $p_M1 (: (nn $y $M^_1) $p_M2) $1)) ", 并且" (&= $M^ (Subst $M^_2 $y $M^_1)) ".")
    (P (Case "子情形1.") " " (&= $x $y) ". 由归纳假设, 存在" (&>=1 (Subst $N $x $M_2) $L_2)
       "的一个归约大小" (: $<= (&+ $p_M2 (: (nn $x $M^_2) $p_N))) "的证明, 其中"
       (&=a $L_2 (Subst $N^ $x $M^_2)) ".")
    (P "因此存在" (&>=1 (Subst $N $x $M) (Subst $L_2 $x $M^_1)) "的一个证明, 其归约大小"
       (MB (deriv0 (: $<= (&+ $p_M1 (: (nn $x $M^_1) (par0 (&+ $p_M2 (: (nn $x $M^_2) $p_N)))) $1))
                   $=
                   (&+ $p_M (: (nn $x $M^_1) (nn $x $M^_2) $p_N))
                   $= (&+ $p_M (: (nn $x (Subst $M^_2 $x $M^_1)) $p_N))
                   $= (: (&+ $p_M (: (nn $x $M^) $p_N)) "."))))
    (P "最后,"
       (MB (deriv0 (Subst $N^ $x $M^) $= (Subst $N^ $x (Subst $M^_2 $x $M^_1))
                   $=a (Subst (Subst $N^ $x $M^_2) $x $M^_1)
                   $=a (: (Subst $L_2 $x $M^_1) ",")))
       "所以我们可以取" (&= $L (Subst $L_2 $x $M^_1)) ".")
    (P (Case "子情形2.") " " (&!= $x $y) ". 令" $z "为这样的变量: 若"
       (&notin $y (FV $N)) ", 则" (&= $z $y) "; 否则, 若" (&notin $x (FV $M_1)) ", 则"
       (&= $z $y) "; 否则, " $z "是列表" (&cm $x_1 $x_2 $..h) "中第一个满足"
       (&notin $z (&cup (FV $N) (FV $M_1))) "的变量. 由归纳假设容易看出, 对某个" $L_0 ", "
       (&>=1 (Subst $z $y $M_1) $L_0) "有一个归约大小为" $p_M1 "的证明, 其中"
       (&=a $L_0 (Subst $z $y $M^_1)) ". 因此, 再次应用归纳假设, 对某个" $L_1 ", "
       (&>=1 (Subst $N $x (Subst $z $y $M_1)) $L_1) "有一个归约大小"
       (: $<= (&+ $p_M1 (: (nn $x $L_0) $p_N))) "的证明, 其中"
       (&=a $L_1 (Subst $N^ $x (Subst $z $y $M^_1))) ".")
    (P "接着, 由归纳假设, 对某个" $L_2 "存在" (&>=1 (Subst $N $x $M_2) $L_2) "的一个归约大小"
       (: $<= (&+ $p_M2 (: (nn $x $M^_2) $p_N))) "的证明, 其中"
       (&=a $L_2 (Subst $N^ $x $M^_2)) ".")
    (P "把这些放在一起, 我们发现"
       (&>=1 (: (Abs $z (Subst $N $x (Subst $z $y $M_1))) (par0 (Subst $N $x $M_2))) (Subst $L_2 $z $L_1))
       "有一个归约大小为"
       (MB (&<= $p (&+ (par0 (&+ $p_M1 (: (nn $x $L_0) $p_N)))
                       (: (nn $z $L_1) (par0 (&+ $p_M2 (: (nn $x $M^_2) $p_N))))
                       $1)))
       "的证明. 但是"
       (MB (Lines
            (: (&= (Subst $N $x $M) (: (Abs $z (Subst $N $x (Subst $z $y $M_1))) (par0 (Subst $N $x $M_2)))) ",")
            (deriv0 (Subst $L_2 $z $L_1) $=a
                    (Subst (Subst $N^ $x $M^_2) $z (Subst $N^ $x (Subst $z $y $M^_1)))
                    $=a (Subst $N^ $x (Subst $M^_2 $z (Subst $z $y $M^_1)))
                    $=a (Subst $N^ $x (Subst $M^_2 $y $M^_1))
                    $=a (: (Subst $N^ $x $M^) "."))))
       "{译注: 原文第三行写作" (Subst $N^ $x (Subst $M^_2 $z (Subst $z $y $M_1))) ", 应为笔误.} 并且"
       (MB (Tab "right left"
                (list "" (&+ $p_M1 (: (nn $x $L_0) $p_N)
                             (: (nn $z $L_1) (par0 (&+ $p_M2 (: (nn $x $M^_2) $p_N)))) $1))
                (list $= (&+ (par0 (&+ $p_M1 (: (nn $z $L_1) $p_M2) $1))
                             (: (par0 (&+ (nn $x $L_0) (: (nn $z $L_1) (nn $x $M^_2)))) $p_N)))
                (list $= (&+ (par0 (&+ $p_M1 (: (nn $z (Subst $N^ $x (Subst $z $y $M^_1))) $p_M2) $1))
                             (: (par0 (&+ (nn $x (Subst $z $y $M^_1)) (: (nn $z $L_1) (nn $x $M^_2)))) $p_N)))
                (list $= (&+ (par0 (&+ $p_M1 (: (nn $z (Subst $z $y $M^_1)) $p_M2) $1))
                             (: (par0 (&+ (nn $x $M^_1) (: (nn $z $L_1) (nn $x $M^_2)))) $p_N)))
                (list $= (&+ (par0 (&+ $p_M1 (: (nn $y $M^_1) $p_M2) $1))
                             (: (par0 (&+ (nn $x $M^_1) (: (nn $y $M^_1) (nn $x $M^_2)))) $p_N)))
                (list $= (&+ $p_M (: (nn $x (Subst $M^_2 $y $M^_1)) $p_N)))
                (list $= (: (&+ $p_M (: (nn $x $M^) $p_N)) "."))))
       "{译注: 原文倒数第三行的两个括号之间漏掉了加号.} "
       "取" (&= $L (Subst $L_2 $z $L_1)) ", 这个子情形就完成了.")
    (P "I2. 这里" (&= $M (Comb $a $b)) ", " (&= $M^ (Constapply $a $b)) ", 并且由于"
       (&= (FV $M^) $empty) ", 结论是直接的.")
    (P "II1. 这里" (&= $M^ $M) "且" (&= $p_M $0) ". 我们对" $M^ "的结构进行归纳.")
    (P (Case "子情形1.") " " (&!= $M $x) "且" $M "是一个变量或常量. 直接可得.")
    (P (Case "子情形2.") " " (&= $M $x) ". 取" (&= $L $N^ (Subst $N^ $x $x)) "即可直接得到, 因为这时"
       (&= (nn $x $M) $1) ".")
    (P (Case "子情形3.") " " (&= $M (Comb $M_1 $M_2)) ". 由归纳假设, 对某些" (_ $L $i) ", 存在"
       (MB (&>=1 (Subst $N $x (_ $M $i)) (&=a (_ $L $i) (Subst $N^ $x (_ $M $i)))))
       "的证明, 其归约大小为"
       (MB (: $<= (: (nn $x (_ $M $i)) $p_N)) (Side "对" (&= $i (&cm $1 $2)) "."))
       "取" (&= $L (Comb $L_1 $L_2)) ", 结论是直接的.")
    (P (Case "子情形4.") " " (&= $M (Abs $y $M_1)) ". 若" (&= $y $x) ", 结论是直接的. 否则, 取"
       $z "如情形I1子情形2中那样, 由归纳假设, 对某个" $L_1 "存在"
       (MB (&>=1 (Subst $N $x (Subst $z $y $M_1)) (&=a $L_1 (Subst $N^ $x (Subst $z $y $M_1)))))
       "{译注: 原文这里写作" (Subst $N $x (Subst $y $z $M_1)) ", 应为笔误.} "
       "的一个证明, 其归约大小为"
       (MB (: $<= (&= (: (nn $x $M^_1) $p_N) (: (nn $x $M) $p_N))) ".")
       "取" (&= $L (Abs $z $L_1)) ", 结论成立.")
    (P "II2. 这里" (&= $M (Abs $y $M_1)) ", " (&= $M^ (Abs $y $M^_1)) ", 并且"
       (&>=1 $M_1 $M^_1) "有一个归约大小为" $p_M "的证明. 若" (&= $y $x)
       ", 结论是直接的. 否则证明与II1的子情形4类似.")
    (P "II3. 这里" (&= $M (Comb $M_1 $M_2)) ", " (&= $M^ (Comb $M^_1 $M^_2)) ", 并且"
       (&>= (_ $M $i) (_prime $M $i)) "有一个归约大小为" (_ $p (_ $M $i)) "的证明, "
       (&= $i (&cm $1 $2)) ". 所以, 由归纳假设, 对某些" (_ $L $i) ", 存在"
       (MB (&>=1 (Subst $N $x (_ $M $i)) (&=a (_ $L $i) (Subst $N^ $x (_prime $M $i)))))
       "的证明, 其归约大小为"
       (MB (: $<= (&+ (_ $p (_ $M $i)) (: (nn $x (_prime $M $i)) $p_N))) (Side "(" (&= $i (&cm $1 $2)) ")."))
       "取" (&= $L (Comb $L_1 $L_2)) ", 我们就找到了"
       (MB (&>=1 (Subst $N $x $M) (&=a $L (Subst $N^ $x $M^))))
       "的一个证明, 其归约大小为"
       (MB (: $<= (&= (&+ (par0 (&+ $p_M1 (: (nn $x $M^_1) $p_N)))
                         (par0 (&+ $p_M2 (: (nn $x $M^_2) $p_N))))
                      (&+ $p_M (: (nn $x $M^) $p_N)))) ".")
       "这就完成了证明."))
   ((Lemma #:id "v-lem6")
    "若" (&>=1 $M $N) ", 其中" $M "是一个组合, 而" $N "是一个常量或变量, 则" (&->V+ $M $N) ".")
   ((proof)
    "对" (&>=1 $M $N) "的证明的归约大小" $p_M "归纳. 如果证明中所应用的最后一条规则是I2, "
    "结果是直接的, 否则它必定是I1, 所以" (&= $M (: (Abs $x $M_1) $M_2)) ", "
    (&>=1 (_ $M $i) (_prime $M $i)) "有一个归约大小为" (_ $p (_ $M $i)) "的证明 ("
    (&= $i (&cm $1 $2)) "), " (&= $N (Subst $M^_2 $x $M^_1)) "并且"
    (&= $p_M (&+ $p_M1 (: (nn $x $M^_1) $p_M2) $1)) "."
    (P "由" (Ref "v-lem5") ", {译注: 原文此处写作" (Q "由引理4") ", 应为笔误.} 对某个" $L
       ", 存在" (&>=1 (Subst $M_2 $x $M_1) $L) "的一个证明, 其归约大小"
       (MB (: $<= (&< (&+ $p_M1 (: (nn $x $M^_1) $p_M2)) $p_M)) ",")
       "其中" (&=a $L (Subst $M^_2 $x $M^_1) $N) " (从而" (&= $L $N) "). 因此"
       (MB (&->V+ (&->V $M (Subst $M_2 $x $M_1)) $N) (Side "(由归纳假设),"))
       "如果" (Subst $M_2 $x $M_1) "是一个组合的话; 否则" (&= (Subst $M_2 $x $M_1) $N)
       ", 这时结果是直接的."))
   ((Lemma #:id "v-lem7")
    "若" (&>=1 $M $M^) "有一个归约大小为" $p_M "的证明, 其中" $M "是一个组合, 而" $M^
    "是一个抽象, 那么对于某些抽象" $L ", " $L^ ", " (&->V+ $M $L) ", 并且" (&>=1 $L $L^)
    "有一个归约大小" (: $< $p_M) "的证明, 且" (&=a $L^ $M^) ".")
   ((proof)
    "对" (&>=1 $M $M^) "的证明的归约大小" $p_M "归纳. 如果这个证明中所应用的最后一条规则是I2, "
    "我们就完成了, 否则它必定是I1, 那么与" (Ref "v-lem5") "的证明中非常类似地, 我们找到"
    $N ", " $L^^ "使得" (&->V $M $N) ", " (&>=1 $N $L^^) "有一个归约大小" (: $< $p_M)
    "的证明, 并且" (&=a $L^^ $M^) ". 如果" $N "是一个抽象, 我们就完成了. 否则, 由归纳假设, 存在"
    $L ", " $L^ "使得" (&->V+ $N $L) ", " (&>=1 $L $L^) "有一个归约大小" (: $< $p_M)
    "的证明, 并且" (&=a $L^ $L^^ $M^) ", 这就完成了证明.")
   ((Lemma #:id "v-lem8")
    "若" (&->V (&>=1 $M $M^) $M^^) ", 则存在" $K ", " $K^ "使得"
    (&=a (&>=1 (&->V+ $M $K) $K^) $M^^) ".")
   ((proof)
    "对" (Tup $p_M (&abs $M)) "进行字典序归纳, 其中" $p_M "是" (&>=1 $M $M^)
    "的证明的归约大小, 并按照该证明中所用的最后一条规则分情形."
    (P "I1. 这个情形是直接的, 并且与" (Ref "v-lem6") "的情形十分相似.")
    (P "I2. 这个情形是不可能的.")
    (P "II1. 这个情形是平凡的.")
    (P "II2. 这个情形是不可能的.")
    (P "II3. 这里" (&= $M (Comb $M_1 $M_2)) ", " (&= $M^ (Comb $M^_1 $M^_2)) ", "
       (&>=1 (_ $M $i) (_prime $M $i)) "有一个归约大小为" (_ $p (_ $M $i)) "的证明, "
       (&= $i (&cm $1 $2)) ", 并且" (&= $p_M (&+ $p_M1 $p_M2))
       ". 证明按照" (&->V $M^ $M^^) "的原因分成若干情形.")
    (P "1. 这里" (&= $M^ (: (Abs $x $M^_3) $M^_2)) ", " (&= $M^^ (Subst $M^_2 $x $M^_3))
       ", 并且" $M^_2 "是一个值.")
    (P "由于" (&>=1 $M_1 (Abs $x $M^_3)) ", 利用" (Ref "v-lem7")
       ", 我们在所有情形下都找到抽象" $N "和" $N^ "使得" (&=a (&>=1 (&->V* $M_1 $N) $N^) $M^_1) ".")
    (P "由于" (&>=1 $M_2 $M^_2) ", 而" $M^_2 "是一个值, 利用" (Ref "v-lem6") "和" (Ref "v-lem7")
       ", 我们在所有情形下都找到值" $L "和" $L^ "使得" (&=a (&>=1 (&->V* $M_2 $L) $L^) $M^_2)
       ". 可以看出, 令" (&= $N (Lam $y $N_1)) ", 对某个" $K^ "有"
       (&=a (&>=1 (&->V (: $N $L) (Subst $L $y $N_1)) $K^) $M^^) ". 因此, 取"
       (&= (Subst $L $y $N_1) $K) ","
       (MB (: (&=a (&>=1 (&->V (&->V* (&->V* (Comb $M_1 $M_2) (Comb $N $M_2)) (Comb $N $L)) $K) $K^) $M^^) ","))
       "这正是所要求的.")
    (P "2. 这里对某些常量" $a "和" $b ", " (&= $M^_1 $a) "且" (&= $M^_2 $b) ". 所以由"
       (Ref "v-lem6") ","
       (MB (: (&->V (&->V* (&->V* (Comb $M_1 $M_2) (Comb $a $M_2)) (Comb $a $b)) (Constapply $a $b)) ","))
       "我们可以取" (&= $K $K^ $M^^) ".")
    (P "3. 这里" (&->V $M^_1 $M^^_1) "且" (&= $M^^ (Comb $M^^_1 $M^_2))
       ". {译注: 原文此处写作" (Comb $M^^_1 $M_2) ", 应为笔误.} "
       "由归纳假设, 存在" $K_1 ", " $K^_1 "使得"
       (MB (: (&=a (&>=1 (&->V+ $M_1 $K_1) $K^_1) $M^^_1) "."))
       "因此" (&=a (&>=1 (&->V+ (Comb $M_1 $M_2) (Comb $K_1 $M_2)) (Comb $K^_1 $M^_2)) $M^^)
       ", 取" (&= $K (Comb $K_1 $M_2)) ", " (&= $K^ (Comb $K^_1 $M^_2)) "就完成了这一情形.")
    (P "4. 这里" $M^_1 "是一个值, " (&->V $M^_2 $M^^_2) "且" (&= $M^^ (Comb $M^_1 $M^^_2))
       ". 由" (Ref "v-lem6") "和" (Ref "v-lem7") ", 存在值" $L ", " $L^ "使得"
       (MB (: (&=a (&>=1 (&->V* $M_1 $L) $L^) $M^_1) "."))
       "由归纳假设, 存在" $K_2 ", " $K^_2 "使得"
       (MB (: (&=a (&>=1 (&->V+ $M_2 $K_2) $K^_2) $M^^_2) "."))
       "因此,"
       (MB (: (&=a (&>=1 (&->V+ (&->V* (Comb $M_1 $M_2) (Comb $L $M_2)) (Comb $L $K_2))
                         (Comb $L^ $K^_2)) $M^^) ","))
       "取" (&= $K (Comb $L $K_2)) "以及" (&= $K^ (Comb $L^ $K^_2)) "就完成了证明."))
   ((Lemma #:id "v-lem9")
    "若" (&cm $M_1 $..h $M_j) "是一个归约序列, 并且" (&>=1 $M $M_1) ", 则存在一个s.r.序列"
    (&cm $N_1 $..h $N_k) "使得" (&= $M $N_1) "且" (&=a $N_k $M_j) ".")
   ((proof)
    "对" (Tup $j $p_M (&abs $M)) "进行字典序归纳 (其中" $p_M "是" (&>=1 $M $M_1)
    "的证明的归约大小), 并按照证明中所用的最后一条规则分情形."
    (P "I1. 这里" (&= $M (: (Abs $x $K_1) $K_2)) ", " (&>=1 (_ $K $i) (_prime $K $i))
       "有一个归约大小为" (_ $p (_ $M $i)) "的证明, " (&= $i (&cm $1 $2)) ", "
       (&= $M_1 (Subst $K^_2 $x $K^_1)) "并且" (&= $p_M (&+ $p_M1 (: (nn $x $K^_1) $p_M2) $1)) ".")
    (P "现在对某个" $L ", " (&>=1 (Subst $K_2 $x $K_1) $L) "有一个归约大小"
       (&< (: $<= (&+ $p_M1 (: (nn $x $K^_1) $p_M2))) $p_M) "的证明, 并且" (&=a $L $M_1)
       ". {译注: 原文此处写作" (nn $x $K^_2) ", 应为笔误.} ")
    (P "由" (Ref "v-lem4") ", 存在一个归约序列" (&cm $L_1 $..h $L_j) "使得" (&= $L $L_1)
       "且" (&=a $L_j $M_j) ". 由归纳假设, 存在一个s.r.序列" (&cm $N_2 $..h $N_k) "使得"
       (&= $N_2 (Subst $K_2 $x $K_1)) "且" (&=a $N_k $L_j $M_j) ". 取" (&= $N_1 $M)
       ", 结果立即得出.")
    (P "I2. 这里取" (&= $N_1 $M) ", " (&= (_ $N $i) (_ $M (&- $i $1))) " ("
       (&= $i (&cm $2 (&+ $j $1))) ") 以及" (&= $k (&+ $j $1)) ".")
    (P "II1. 取" (&= $j $k) "以及" (&= (_ $N $i) (_ $M $i)) ".")
    (P "II2. 这里存在一个s.r.序列" (&cm $M^_1 $..h (_prime $M $j)) ", 使得"
       (&= (_ $M $i) (Abs $x (_prime $M $i))) " (对于" (&= $i (&cm $1 $j))
       "), 并且对某个" $M^ ", " (&= $M (Lam $x $M^)) "且" (&>=1 $M^ $M^_1)
       ". 由归纳假设, 存在一个s.r.序列" (&cm (_prime $N $1) $..h (_prime $N $k)) "使得"
       (&= $M^ (_prime $N $1)) "且" (&=a (_prime $N $k) (_prime $M $j)) ". 取"
       (&= (_ $N $i) (Abs $x (_prime $N $i))) " (" (&= $i (&cm $1 $k)) "), 结果就成立.")
    (P "II3. 有两个子情形: 要么" (&cm $M_2 $..h $M_j) "是一个s.r.序列并且" (&->V $M_1 $M_2)
       ", 要么存在s.r.序列" (&cm $K_1 $..h $K_k) ", " (&cm $L_1 $..h (_ $L $l))
       ", 使得" (&cm $M_1 $..h $M_j) "就是"
       (&cm (Comb $L_1 $K_1) $..h (Comb (_ $L $l) $K_1) $..h (Comb (_ $L $l) $K_k))
       ". 在第一个子情形中, 证明与情形I1类似, 先用" (Ref "v-lem8") ", 再用" (Ref "v-lem4")
       "和归纳假设. 在第二个子情形中, 证明与情形II2类似, 但要使用两次归纳假设."))
   (P (B (Ref "v-thm3") "的证明.") " 显然, 如果存在一个s.r.序列" (&cm $N_1 $..h $N_k)
      "使得" (&= $M $N_1) "且" (&=a $N_k $N) ", 那么" (Vd_V (&>= $M $N)) ". 反过来, 设"
      (Vd_V (&>= $M $N)) ", 那么由" (Ref "v-lem3") ", 存在" (&cm $L_1 $..h (_ $L $l))
      "使得" (&= $M (&>=1 $L_1 $..h (&=a (_ $L $l) $N))) ". 我们对" $l "进行归纳.")
   (P "如果" (&= $l $1) ", 我们就完成了. 否则, 存在一个s.r.序列" (&cm $K_1 $..h $K_k)
      "使得" (&= $L_2 $K_1) "且" (&=a $K_k (_ $L $l) $N) ". 由于" (&>=1 $M $K_1)
      ", 结果立即由" (Ref "v-lem9") "得出. {译注: 原文此处把这个s.r.序列写作"
      (&cm $K_2 $..h $K_k) ", 应为笔误.}")
   (P "现在我们可以定义一个正规序归约序列, 并像在 " (Cites 2)
      " 中那样表明, 它达到一个 (按值调用的) 规范形式, 当且仅当这样的规范形式存在. "
      "不过, 指出下面这个推论更为切题:")
   ((Corollary #:id "v-cor1")
    "对于任何项" $M ", 对于某个值" $N "有" (Vd_V (&>= $M $N)) ", 当且仅当对于某个值" $N^ "有"
    (&->V* $M $N^) ".")
   ((proof)
    "显然, 如果对于某个值" $N^ "有" (&->V* $M $N^) ", 那么" (Vd_V (&>= $M $N^))
    ". 在另一个方向上, 设对于一个值" $N "有" (Vd_V (&>= $M $N)) ". 由标准化定理, 存在一个s.r.序列"
    (&cm $N_1 $..h $N_k) "使得" (&= $M $N_1) "且" (&=a $N_k $N)
    ". {译注: 原文此处写作" (&= $N_k $N^) ", 应为笔误.} 令" $N^
    "为这个序列中的第一个值. 那么" (&->V* $M $N^) ", 这正是所要求的.")
   (P "下一个定理把" $Eval_V "与" $->V "联系在一起, 它使我们能够看到" $lambda_V "与"
      $Eval_V "之间的联系.")
   ((Theorem #:id "v-thm4")
    (&= (Eval_V $M) $N) "当且仅当" (&->V* $M $N) " (对于闭的" $M "和值" $N ").")
   ((proof)
    "首先, 设" $M "在时刻" $t "具有值" $N ". 如果" $M "是一个常量或抽象, 结果是直接的. 否则, "
    (&= $M (Comb $M_1 $M_2)) ", 并且要么" $M_1 "和" $M_2 "分别在时刻" $t_1 "和" $t_2
    "具有值" $a "和" $b ", " (&= $N (Constapply $a $b)) "且" (&= $t (&+ $t_1 $t_2 $1))
    "; 要么" $M_1 "在时刻" $t_1 "具有值" (Abs $x $M^_1) ", " $M_2 "在时刻" $t_2 "具有值"
    $M^_2 ", " (Subst $M^_2 $x $M^_1) "在时刻" $t_3 "具有值" $N ", 并且"
    (&= $t (&+ $t_1 $t_2 $t_3 $1)) ". 在第一种情形中, 由归纳假设, " (&->V* $M_1 $a) ", "
    (&->V* $M_2 $b) ", 所以" (&->V (&->V* (&->V* $M (Comb $a $M_2)) (Comb $a $b)) $N)
    ". 在第二种情形中, 由归纳假设,"
    (MB (split4 (: (&->V* $M_1 (Abs $x $M^_1)) ",") (: (&->V* $M_2 $M^_2) ",")
                (&->V* (Subst $M^_2 $x $M^_1) $N)))
    "所以" (&->V* (&->V (&->V* $M (: (Abs $x $M^_1) $M^_2)) (Subst $M^_2 $x $M^_1)) $N) "."
    (P "其次, 设" (&->V* $M $N) ". 我们对满足" ((make-infix (->V^ $n) (quote ->V^n)) $M $N) "的 (唯一的) " $n
       "进行归纳. " (&= $n $0) "的情形是容易的; 所以设" (&> $n $0) ", 并且有一个序列"
       (&cm (Comb $K_1 $L_1) $..h (Comb $K_n $L_n) $N) ", 其中" (&= $M (Comb $K_1 $L_1)) ", "
       (&->V (Comb (_ $K $i) (_ $L $i)) (Comb (_ $K (&+ $i $1)) (_ $L (&+ $i $1))))
       " (对于" (&= $i (&cm $1 $n)) ") 并且" (&->V (Comb $K_n $L_n) $N) ". 令" $K_n0
       "为序列" (&cm $K_1 $..h $K_n) "中的第一个值" -- "一定存在这样的值, 因为" $N
       "是一个值, 所以" $K_n "也必定是一个值. 那么" (&= (_ $L $i) $L_1) " (若"
       (&<= $1 $i $n_0) "), 并且" (&->V* $K_1 $K_n0) ". 接着, 令" $L_n1 "为序列"
       (&cm $L_n0 $..h $L_n) "中的第一个值" -- "当然" $L_n "是一个值, 所以" $L_n1
       "存在. 那么" (&->V* $L_n0 $L_n1) ".")
    (P "如果" (&= $K_n0 (Abs $x $K^_n0)) ", 那么若" (&<= $n_0 $i $n_1) ", 则"
       (&= (_ $K $i) $K_n0) ", 并且进一步有" (&->V* (Subst $L_n1 $x $K^_n0) $N)
       ". 于是由归纳假设,"
       (MB (split4 (: (&= (Eval_V $K_1) (Abs $x $K^_n0)) ",") (&= (Eval_V $L_n0) $L_n1))
           (Side "且") $quad (&= (Eval_V (Subst $L_n1 $x $K^_n0)) $N) ".")
       "因此,"
       (MB (&= (Eval_V $M) $N) "."))
    (P "另一方面, 如果" $K_n0 "是一个常量, 那么" $L_n1 "也是, " (&= $n $n_1) ", 并且"
       (&= $N (Constapply $K_n $L_n)) ". 于是, 由归纳假设,"
       (MB (split4 (: (&= (Eval_V $K_1) $K_n) ",") (&= (Eval_V $L_1) $L_n))
           (Side "所以") $quad (&= (Eval_V $M) $N) ",")
       "这就完成了证明."))
   (P "因此, 我们的程序设计语言ISWIM的删减版本确实是由一个标准归约序列所决定的, 正如引论中所概述的那样. "
      "作为一个推论, 我们将给出" $lambda_V "与ISWIM之间一些较弱的, 不涉及s.r.序列概念的关系.")
   ((Corollary #:id "v-cor2")
    (P "1. 对于闭的" $M ", 存在一个值" $N "使得" (Vd_V (&= $M $N)) ", 当且仅当" (Eval_V $M) "有定义.")
    (P "2. 设如前所述" (&= $Constants (&cup $FConstants $BConstants))
       ". 对于每个闭的" $M ", 我们可以给它关联两个 (比如说) 二元的部分函数" $f_M "和" $g_M
       ", 它们属于" (&->P (^ $BConstants $2) $BConstants) ", 定义为:"
       (MB (Tab "left left"
                (list (&= (appl $f_M $a $b) $c)
                      (Txt "当且仅当" (&= (Eval_V (: $M $a $b)) $c) ", 对任何" $BConstants $c ","))
                (list (&= (appl $g_M $a $b) $c)
                      (Txt "当且仅当" (Vd_V (&= (: $M $a $b) $c)) ", 对任何" $BConstants $c "."))))
       "那么" (&= $f_M $g_M) "."))
   ((proof)
    (P "1. 由" (Ref "v-thm4") ", 当" (Eval_V $M) "有定义时, " (Vd_V (&= $M (Eval_V $M)))
       ". 反过来, 设对某个值" $N "有" (Vd_V (&= $M $N)) ". 那么由Church-Rosser定理, 存在一个项"
       $L "使得" (Vd_V (&>= $M $L)) "且" (Vd_V (&>= $N $L)) ". 由于" $N "是一个值, " $L
       "也必定是. 所以由" (Ref "v-cor1") ", 对于某个值" $K "有" (&->V* $M $K) ", 因而由"
       (Ref "v-thm4") ", " (Eval_V $M) "有定义.")
    (P "2. 首先注意, 由Church-Rosser定理可以得出, " $g_M "是一个良定义的部分函数. 利用"
       (Ref "v-thm4") ", 我们看到"
       (MB (&= (appl $f_M $a $b) $c) (Side "蕴涵") $quad (&= (Eval_V (: $M $a $b)) $c)
           (Side "蕴涵") $quad (Vd_V (&= (: $M $a $b) $c)) "."))
    (P "反过来, 利用Church-Rosser定理, " (Ref "v-cor1") "和" (Ref "v-thm4") ", 我们看到"
       (MB (&= (appl $g_M $a $b) $c) (Side "蕴涵") $quad (Vd_V (&= (: $M $a $b) $c))
           (Side "蕴涵") $quad (Vd_V (&>= (: $M $a $b) $c))
           (Side "蕴涵") $quad (&= (Eval_V (: $M $a $b)) $c) ",")
       "这就完成了证明."))
   (P "这个推论的第二部分说的是, " $lambda_V "和" $Eval_V
      "给闭项指派的基本常量的函数 (从基本常量到基本常量) 是相同的. 如果像看起来合理的那样, "
      "把ISWIM看作由这样的指派而不是由" $Eval_V "所给出, 那么我们看到, 它完全由" $lambda_V
      "所决定, 而无须提及s.r.序列.")
   (P "接下来我们考虑, 在什么意义上, 那些在" $lambda_V "中可证的等式是 (对" $Eval_V
      ") 真的. 我们假设常量被分为基本常量和函数常量.")
   (P "显然, 如果" (&= $M $N) "是真的, 那么" $M "和" $N "在任何上下文中都相等, 也就是说, "
      "用一个显然的记号, 对于任何上下文" (Ctx $hole) ", " (&= (Ctx $M) (Ctx $N))
      "是真的. 此外, 如果" (&= $M $N) "是真的, 并且" $M "和" $N "都是闭的, 那么要么"
      (Eval_V $M) "和" (Eval_V $N) "都无定义, 要么它们都有定义, 并且一个是某个给定的基本常量当且仅当另一个也是.")
   (P "我们将把这些必要条件也当作充分条件; 对基本常量的强调看起来是恰当的, 因为人们会希望, 比如说, "
      (Abs $x (: $succ $x)) "等于" $succ ". 上下文的概念可以放心地保持非形式的: " (Ctx $hole)
      "可以看作一个带有一个" (Q "洞") "的项, " (Ctx $N) "是用" $N "填充这个洞所得到的项. 注意"
      (Vd_V (&= $M $N)) "蕴涵" (Vd_V (&= (Ctx $M) (Ctx $N))) ".")
   ((Definition #:id "v-def-approx")
    (&~V $M $N) "当且仅当对于任何使得" (Ctx $M) "和" (Ctx $N) "都是闭的上下文" (Ctx $hole) ", "
    (Eval_V (Ctx $M)) "和" (Eval_V (Ctx $N))
    "要么都无定义, 要么都有定义, 并且一个是某个给定的基本常量当且仅当另一个也是.")
   (P "可以验证, " $~V "确实是满足上述条件的最大关系, 并且是一个等价关系. 进一步, 对于闭项"
      $M "和" $N ", 如果" (&~V $M $N) ", 那么用" (Ref "v-cor2") "第2部分的记号, "
      (&= $f_M $f_N) ". {译注: 原文此处写作" (&= $f_M $g_N) ", 应为笔误.}")
   ((Theorem #:id "v-thm5")
    "若" (Vd_V (&= $M $N)) ", 则" (&~V $M $N) ".")
   ((proof)
    "设" (Vd_V (&= $M $N)) ", 并且" (Ctx $M) "和" (Ctx $N) "是闭的."
    (P "如果, 比如说, " (Eval_V (Ctx $M)) "有定义, 从而是一个值, 那么"
       (MB (: (Vd_V (&= (Ctx $N) (Ctx $M) (Eval_V (Ctx $M)))) ","))
       "所以由" (Ref "v-cor2") "第1部分, " (Eval_V (Ctx $N)) "有定义.")
    (P "设" (Eval_V (Ctx $M)) "和" (Eval_V (Ctx $N)) "都有定义, 并且, 比如说, 前者是一个基本常量. 由于"
       (Vd_V (&= (Eval_V (Ctx $M)) (Eval_V (Ctx $N)))) ", 结果由Church-Rosser定理得出, "
       "这就完成了证明."))
   (P "所以我们可以认为" $lambda_V "是一致的. 然而, 它不是完全的. 我们说" $M
      (Em "阶为零") ", 如果它是闭的并且没有 (按值调用的) 值. 那么若" $M "和" $N "的阶都为零, 则"
      (&~V $M $N) ". 我们概述一下证明. 我们说项" $M "和" $M^ (Em "相对应")
      ", 当且仅当除了在同源位置上出现的阶为零的项之外, 它们是相同的. 那么, 如果" $M "和" $M^
      "相对应并且" (&->V $M^ $N^) ", 则要么" $M "和" $N^ "相对应, 要么对某个" $N ", "
      (&->V $M $N) "并且" $N "和" $N^ "相对应. 于是结果是直接的.")
   (P "以类似的方式, 可以证明" (&~V (Lam $x (: $x (Abs $y (: $x $y)))) (Lam $x (: $x $x)))
      ". 这是" $eta "归约的一种有效的受限形式的实例, 把它加入" $lambda_V "会是很有意思的.")
   (H2. "按名调用")
   (P "在本节中, 我们以相当快的速度过一遍按名调用的结果, 它们与上一节的结果十分类似.")
   (P "我们的按名调用演算的语言就是ISWIM的语言. 由于简单的基于lambda演算的程序设计语言, "
      "如PAL " (Cites 19) ", GEDANKEN " (Cites 11) " 等, 都使用按值调用, 我们觉得可以类比于"
      $Eval_V "的递归定义, 直接定义" $Eval_N ". 定义SECD机器的一个合适版本, "
      "并证明与" (Ref "iswim-thm1") "类似的结果, 是一个有趣的练习.")
   (P "假定给定了一个" $Constapply ", " $Eval_N "具有如下的非形式定义:"
      (MB (Lines
           (split4 (: (&= (Eval_N $a) $a) ";") (: (&= (Eval_N (Lam $x $M)) (Abs $x $M)) "."))
           (: (&= (Eval_N (: $M $N)) (Eval_N (Subst $N $x $M^)))
              (Side "(若" (&= (Eval_N $M) (Abs $x $M^)) ")."))
           (: (&= (Eval_N (: $M $N)) (Constapply $a $b))
              (Side "(若" (&= (Eval_N $M) $a) "且" (&= (Eval_N $N) $b) ").")))))
   (P "我们把通过" (Q $M "在时刻" $t "具有 (按名调用的) 值" $N) "的定义来形式地定义" $Eval_N
      "留给读者. 显然, 若" (Eval_N $M) "存在, 它是一个值.")
   (P "我们的" $lambda_N "演算恰好就是相应的" (: $lambda $K $hy $beta $delta)
      "演算. 明确地说, 它的公式具有" (&= $M $N) "的形式, 其中" $M "和" $N "是项. 它的规则是:"
      (Rules
       (list (Txt "I1.") (&= (Abs $x $M) (: (Lam $y (Subst $y $x $M))))
             (Txt "(" (&notin $y (FV $M)) ") (" $alpha "归约)."))
       (list (Txt "2.") (&= (: (Abs $x $M) $N) (Subst $N $x $M))
             (Txt "(" $beta "归约)."))
       (list (Txt "3.") (&= (Comb $a $b) (Constapply $a $b))
             (Txt "(若它有定义) (" $delta "归约)."))
       (list (Txt "II1.") (&= $M $M) "")
       (list (Txt "2.") (&rule (&= $M $N) (&= $N $L) (&= $M $L)) "")
       (list (Txt "3.") (&rule (&= $M $N) (&= $N $M)) "")
       (list (Txt "III1.") (: (&rule (&= $M $N) (&= (Comb $M $Z) (Comb $N $Z))) ", "
                              (&rule (&= $M $N) (&= (Comb $Z $M) (Comb $Z $N)))) "")
       (list (Txt "2.") (&rule (&= $M $N) (&= (Abs $x $M) (Abs $x $N))) "")))
   (P (Vd_N (&= $M $N)) "的意思是, " (&= $M $N) "可以由上述规则证明.")
   (P (Vd_N (&>= $M $N)) "的意思是, " (&= $M $N) "可以使用上述除II3之外的任何规则证明.")
   (P "由 " (Cites 2) " 我们知道, 若" (Vd_N (&= $M $N)) ", 则对任何项" $L "都有"
      (Vd_N (&= (Subst $L $x $M) (Subst $L $x $N))) ", 所以自由变量可以被解释为全称量化的; "
      "我们也知道Church-Rosser定理成立. 接下来我们给出标准化定理的一个表述, 同样不提及任何可约式.")
   (P "左归约关系" $->N "是满足以下条件的最小关系:")
   (P "(1) " (&->N (: (Abs $x $M) $N) (Subst $N $x $M)))
   (P "(2) " (&->N (Comb $a $b) (Constapply $a $b)) " (当它有定义时)")
   (P "(3) 若" (&->N $M $M^) ", 则" (&->N (Comb $M $N) (Comb $M^ $N)))
   (P "(4) 若" $M "是一个常量或变量, 并且" (&->N $N $N^) ", 则" (&->N (Comb $M $N) (Comb $M $N^)) ".")
   (P "显然左归约是一个部分函数. 若" (&->N $M $N) ", 则" $M "不是一个值.")
   (P "标准归约序列 (s.r.序列) 由以下规则归纳地定义:")
   (P "1. 一个变量或一个常量是一个s.r.序列.")
   (P "2. 若" (&cm $N_2 $..h $N_k) "是一个s.r.序列, 并且" (&->N $N_1 $N_2) ", 则"
      (&cm $N_1 $..h $N_k) "是一个s.r.序列.")
   (P "3. 若" (&cm $N_1 $..h $N_k) "是一个s.r.序列, 则" (&cm (Abs $x $N_1) $..h (Abs $x $N_k))
      "也是.")
   (P "4. 若" (&cm $M_1 $..h $M_j) "和" (&cm $N_1 $..h $N_k) "是s.r.序列, 则"
      (&cm (Comb $M_1 $N_1) $..h (Comb $M_j $N_1) $..h (Comb $M_j $N_k)) "也是.")
   ((Theorem #:id "n-thm1")
    "(标准化定理). " (Vd_N (&>= $M $N)) "当且仅当存在一个s.r.序列" (&cm $N_1 $..h $N_k)
    "使得" (&= $M $N_1) "且" (&=a $N_k $N) ".")
   (P "我们略去证明. 正如Morris " (Cites 9) " 所指出的, 可以通过修改Curry " (Cites 2)
      " 中的证明, 使之也考虑" $delta "规则, 来得到它. 它也可以类比于我们对" $lambda_V
      "所用的方法而得到.")
   (P "以下所有定理和评注的证明都略去了. 它们与上一节中相应的证明类似.")
   ((Corollary #:id "n-cor1")
    "对于任何项" $M ", 对于某个值" $N "有" (Vd_N (&>= $M $N)) ", 当且仅当对于某个值" $N^ "有"
    (&->N* $M $N^) ".")
   ((Theorem #:id "n-thm2")
    (&= (Eval_N $M) $N) "当且仅当" (&->N* $M $N) ", 对于闭的" $M ".")
   ((Corollary #:id "n-cor2")
    (P "1. 存在一个值" $N "使得" (Vd_N (&>= $M $N)) ", 当且仅当" (Eval_N $M) "有定义.")
    (P "2. 如果常量被分为基本常量和函数常量, 并且我们按如下方式为闭项" $M
       "关联 (比如说) 二元的部分函数" $f_M "和" $g_M ":"
       (MB (Tab "left left"
                (list (&= (appl $f_M $a $b) $c)
                      (Txt "当且仅当" (&= (Eval_N (: $M $a $b)) $c) ", 对任何基本常量" $c ","))
                (list (&= (appl $g_M $a $b) $c)
                      (Txt "当且仅当" (Vd_N (&= (: $M $a $b) $c)) ", 对任何基本常量" $c ","))))
       "那么" (&= $f_M $g_M) "."))
   (P "现在假设常量被分为基本常量和函数常量.")
   ((Definition #:id "n-def-approx")
    (&~N $M $N) "当且仅当对于每个使得" (Ctx $M) "和" (Ctx $N) "都是闭的上下文" (Ctx $hole) ", "
    (Eval_N (Ctx $M)) "和" (Eval_N (Ctx $N))
    "要么都有定义, 要么都无定义, 并且在前一种情形下, 要么二者是同一个" $B "常量, 要么二者都不是"
    $B "常量. {译注: 原文此处把" (Eval_N (Ctx $N)) "写作" (app (_ (Mi "Eval") $M) (Ctx $N))
    ", 应为笔误.}")
   ((Theorem #:id "n-thm3")
    "若" (Vd_N (&= $M $N)) ", 则" (&~N $M $N) ".")
   (P "同样, 尽管" $lambda_N "是一致的, 它也远远不是完全的. 如果我们说一个闭项" $M
      "阶为零当且仅当它没有按名调用的值, 那么若" $M "和" $N "是阶为零的项, 则" (&~N $M $N)
      ". 同样成立的还有" (&~N (Lam $x (: $x (Abs $y (: $x $y)))) (Lam $x (: $x $x)))
      ", 而且" $eta "归约的一个更一般的形式是有效的.")
   (H2. "模拟与翻译")
   (P "我们这里的目标是表明, 按值调用可以被按名调用模拟, 反之亦然. 已知按名调用的某些方面可以相当容易地被按值调用模拟; "
      "例如, 按名调用的条件式可以被按值调用的条件式模拟 " (Cites 7) ", 而前面提到的项" $Z
      "提供了一个良好的递归算子 " (Cites 19) ". 然而, 这些" (Q "用一个" $lambda "来保护")
      "的技巧看起来不能推广为一个完整的模拟, 幸运的是, 我们有延续技术可用. 延续已被用来为具有按值调用的语言提供指称语义 "
      (Cites 15) ", 用来给出定义性解释器, 使得被定义的语言独立于定义语言的求值顺序 " (Cites 10 12)
      ", 以及用来表明一种删除实现策略不会减少可能的函数 " (Cites 3)
      ". 事实证明, 这些工作很容易就为我们提供了按值调用在按名调用中的模拟. "
      "对于另一个方向上的模拟, 需要作一些修改, 它基于一个上述那种, 针对按名调用语言的定义性解释器 "
      (Cites 13) ".")
   (P "我们从按值调用在按名调用中的模拟开始. 给定一个按值调用的语言及其" (_ $Constapply $V) ", "
      $Eval_V "和" $lambda_V ", 我们考虑这样一个按名调用的语言: 它的变量是给定语言的变量再加上另外三个, 比如说"
      $ϰ ", " $alpha "和" $beta ", 并且它用于代换前缀的变量列表就是给定语言的变量列表. "
      "它的" $Constapply "稍后给出. 首先, 把按值调用语言中的项送到按名调用语言中的项的模拟映射"
      (&\|-> $M (OverBar $M)) "由如下递归定义给出:"
      (MB (Tab "right center left"
               (list (OverBar $a) $= (Lam $ϰ (Comb $ϰ $a)))
               (list (OverBar $x) $= (Lam $ϰ (Comb $ϰ $x)))
               (list (OverBar (Lam $x $M)) $= (Lam $ϰ (par0 (: $ϰ (Abs $x (OverBar $M))))))
               (list (OverBar (: $M $N)) $= (: (Lam $ϰ (par0 (: (OverBar $M) (Abs $alpha (: (OverBar $N) (Abs $beta (: $alpha $beta $ϰ))))))) ".")))))
   (P (_ $Constapply $N) "由下式给出:"
      (MB (&= (appl (_ $Constapply $N) $a $b) (OverBar (appl (_ $Constapply $V) $a $b)))))
   (P "令" $Lang "为所考虑的按值调用语言, " $Lang^ "为按名调用语言, " $Lang^^
      "为这样一个按值调用语言: 它的常量, 变量, 变量列表和" $Constapply "都是" $Lang^
      "的. 有时把这些" $Lang "用作上标或前缀可以避免歧义.")
   (P "一个把值送到值的辅助函数" Ψ "定义为:"
      (MB (split4 (: (&= (app Ψ $a) $a) ";") (: (&= (app Ψ $x) $x) ";")
                  (: (&= (app Ψ (Lam $x $M)) (Abs $x (OverBar $M))) "."))))
   (P "我们打算证明以下三个定理:")
   ((Theorem #:id "s-thm1")
    "(无关性). " (&= (Eval_N (: (OverBar $M) (Abs $x $x))) (Eval_V (: (OverBar $M) (Abs $x $x))))
    ", 对于任何程序" $M ".")
   ((Theorem #:id "s-thm2")
    "(模拟). " (&= (app Ψ (Eval_V $M)) (Eval_N (: (OverBar $M) (Abs $x $x)))) ", 对于任何程序" $M ".")
   ((Theorem #:id "s-thm3")
    "(翻译). 若" (VdL $V $Lang (&= $M $N)) ", 则"
    (VdL $V $Lang^^ (&= (OverBar $M) (OverBar $N))) ", 进而" (Vd_N (&= (OverBar $M) (OverBar $N)))
    ". 第二个蕴涵是可逆的, 但第一个不是.")
   (P "注意, 在" (Ref "s-thm2") "中用于程序, 即闭项的模拟映射, 与一般的项所用的模拟映射是不同的.")
   (P "第一个定理只是对" (Q "与定义语言的求值顺序无关") "的定义性解释器的重新加工. "
      "第二个定理本质上归功于Fischer, 经过了" (Ref "s-thm1") "的一次应用的修改. "
      "下面的推论表明, " $Eval_V "所给出的所有 (基本常量上的) 函数, " $Eval_N "也都给出.")
   ((Corollary #:id "s-cor1")
    "若" (_^ $f $M $Lang) "是如" (Ref "v-cor2") "第2部分那样指派给闭项" $M "的函数, 而"
    (_^ $f $N $Lang^) "是如" (Ref "n-cor2") "第2部分那样指派给"
    (&= $N (Lam $x (Lam $y (: (OverBar (: $M $x $y)) (Abs $x $x))))) "的函数, 那么"
    (&= (_^ $f $M $Lang) (_^ $f $N $Lang^)) ". (假定常量被分为基本常量和函数常量.)")
   ((proof)
    (MB (Tab "left left"
             (list (&= (appl (_^ $f $N $Lang^) $a $b) $c)
                   (Txt "当且仅当" (&= (Eval_N (: $N $a $b)) $c)))
             (list "" (Txt "当且仅当" (&= (Eval_N (: (OverBar (: $M $a $b)) (Abs $x $x))) $c)
                           " (由下面的引理6.1)"))
             (list "" (Txt "当且仅当" (&= (app Ψ (Eval_V (: $M $a $b))) $c)
                           " (由定理6.2)"))
             (list "" (Txt "当且仅当" (&= (appl (_^ $f $M $Lang) $a $b) $c) ".")))))
   (P "注意, 由于" (&!= (_ $Constapply $N) (_ $Constapply $V)) ", 我们的模拟不是与解释无关的. "
      "找出关于" (_ $Constapply $V) "的一般条件, 使得可以有一个与解释无关的模拟, 会是很有意思的.")
   (P "不幸的是, 尽管操作上的不相等性得以保持, 相等性却不然:")
   ((Corollary #:id "s-cor2")
    (P "1. 对于任何项" $M ", " $N ", 若" (&~N (OverBar $M) (OverBar $N)) ", 则" (&~V $M $N) ".")
    (P "2. 对于任何闭项" $M ", " $N ", 若" (&~N (: (OverBar $M) $I) (: (OverBar $N) $I)) ", 则"
       (&~V $M $N) ", 其中" (&= $I (Abs $x $x)) ".")
    (P "3. 1和2的逆命题都不成立."))
   ((proof)
    (P "1. 设" (&!~V $M $N) ". 那么存在闭项" (Ctx $M) "和" (Ctx $N) ", 使得要么"
       (Eval_V (Ctx $M)) ", " (Eval_V (Ctx $N)) "中一个有定义而另一个没有, "
       "要么二者都有定义, 一个是基本常量而另一个不是, 要么二者都有定义但是不同的基本常量. "
       "现在存在一个上下文" (Dtx $hole) "使得" (&= (: (OverBar (Ctx $M)) $I) (Dtx (OverBar $M))) "且"
       (&= (: (OverBar (Ctx $N)) $I) (Dtx (OverBar $N))) ", 其中" (&= $I (Abs $x $x))
       ". 于是, 把" (Ref "s-thm2") "应用于项" (Ctx $M) "和" (Ctx $N) ", 就得出"
       (&!~N (OverBar $M) (OverBar $N)) ".")
    (P "2. 设" (&!~V $M $N) ". 如果" (Eval_V $M) ", " (Eval_V $N)
       "中一个有定义而另一个没有, 那么由" (Ref "s-thm2") ", 同样的情况适用于"
       (Eval_N (: (OverBar $M) $I)) "和" (Eval_N (: (OverBar $N) $I)) ", 于是"
       (&!~N (: (OverBar $M) $I) (: (OverBar $N) $I)) "; 否则二者都有定义, 并且由于我们有"
       (&~N (Lam $ϰ (: $ϰ (par0 (: (OverBar $M) $I)))) (OverBar $M)) ", 对" $N "也类似, 我们不能有"
       (&~N (: (OverBar $M) $I) (: (OverBar $N) $I)) ", 否则我们就会有" (&~N (OverBar $M) (OverBar $N))
       ", 与1矛盾.")
    (P "3. 取" (&= $M (Lam $y (Lam $x (: $x (Comb $y $x))))) ", "
       (&= $N (Lam $y (Lam $x (: $x (par0 (: $y (Abs $z (: $x $z))))))))
       ". {译注: 原文中" $N "里的" (Abs $z (: $x $z)) "印作" (Abs $x (: $x $z))
       ", 按上下文应为笔误.} 那么" (&~V $M $N) ", 但是"
       (&!~N (: (OverBar $M) $I) (: (OverBar $N) $I)) ", 所以我们也有" (&!~N (OverBar $M) (OverBar $N))
       ", 这就完成了证明."))
   (P "如果读者考察一些程序" $M_0 "以及序列" (&->V $M_0 $M_1 $..h) "和"
      (&-> (&->N (&= (: (OverBar $M_0) $I) $N_0) $N_1) $..h) ", 就会发现, 这些" $->N
      "由一串" (Q "管理性") "归约, 接着一个对应于一个" $->V "的" (Q "真正")
      "归约, 再接着更多的管理性归约, 如此等等组成. 直到到达一个对应于某个是值的" (_ $M $m) "的"
      (_ $N $n) "之前, 项" $I "都不出现在任何归约之中. 所以我们将定义一个中缀运算" $col
      ", 使得" (Cn $M $K) "是对" (: (OverBar $M) $K) "执行所有管理性归约的结果, 于是如下面"
      (Ref "s-lem2") "所表明的, " (&->N+ (: (OverBar $M) $K) (Cn $M $K)) ". 借助" (Ref "s-lem1")
      "可以看出, 与" (&->V $M_0 $M_1) "相对应的真正归约" (&->N (Cn (_ (OverBar $M) $j) $I) $N_j)
      "的结果" $N_j "本身是对" (: (OverBar $M_1) $I) "进行某些管理性归约的结果, 所以一般地, 我们会期望, 若"
      (&->V $M $M^) ", 则" (&->N+ (Cn $M $K) (Cn $M^ $K)) ", 如下面" (Ref "s-lem3")
      "所表明的. 现在我们就从" (&-> (&->V $M_0 $M_1) $..h) "的角度对序列"
      (&-> (&->N $N_0 $N_1) $..h) "有了一个很好的图景, 这与下面" (Ref "s-lem4")
      "给出的一些关于错误停机的信息一起, 给出了" (Ref "s-thm2") "的一个证明. 由于所有的"
      $->N "也都是" $->V ", 我们也得到了" (Ref "s-thm1") "的一个证明.")
   ((Lemma #:id "s-lem1")
    (&= (Subst (app Ψ $N) $x (OverBar $M)) (OverBar (Subst $N $x $M))) " (若" $N "是一个值并且"
    (&notin $x (setE $ϰ $alpha $beta)) ").")
   ((proof)
    "对" $M "的大小归纳."
    (P (Case "情形1.") " 若" $M "是一个常量" $a ", 则"
       (MB (&= (Subst (app Ψ $N) $x (OverBar $a)) (Subst (app Ψ $N) $x (Abs $ϰ (: $ϰ $a)))
               (Abs $ϰ (: $ϰ $a)) (OverBar (Subst $N $x $a))) "."))
    (P (Case "情形2.") " " (&= $M $x) "."
       (MB (Tab "right center left"
                (list (Txt "左边") $= (: (Subst (app Ψ $N) $x (Lam $ϰ (: $ϰ $x)))))
                (list "" $= (: (Lam $ϰ (: $ϰ (app Ψ $N))) (Side "(" (&notin $ϰ (FV $N)) ")")))
                (list "" $= (: (&= (OverBar $N) (OverBar (Subst $N $x $x))) "."))))
       (&= $M $y) ". 平凡.")
    (P (Case "情形3.") " " $M "是一个组合" (Comb $M_1 $M_2) "."
       (MB (Tab "right center left"
                (list (Txt "左边") $= (: (Subst (app Ψ $N) $x
                                          (par0 (Lam $ϰ (: (OverBar $M_1) (par0 (Lam $alpha (: (OverBar $M_2) (par0 (Lam $beta (: $alpha $beta $ϰ))))))))))))
                (list "" $= (: (par0 (Lam $ϰ (: (Subst (app Ψ $N) $x (OverBar $M_1))
                                                (par0 (Lam $alpha (: (Subst (app Ψ $N) $x (OverBar $M_2)) (par0 (Lam $beta (: $alpha $beta $ϰ)))))))))
                               (Side "(因为" (&notin $x (setE $ϰ $alpha $beta)) "且"
                                     (&notin (&cm $alpha $ϰ) (FV (app Ψ $N))) "),")))
                (list "" $= (: (par0 (Lam $ϰ (: (OverBar (Subst $N $x $M_1))
                                                (par0 (Lam $alpha (: (OverBar (Subst $N $x $M_2)) (par0 (Lam $beta (: $alpha $beta $ϰ)))))))))
                               (Side "(由归纳假设),")))
                (list "" $= (OverBar (: (Subst $N $x $M_1) (Subst $N $x $M_2))))
                (list "" $= (: (Txt "右边") ".")))))
    (P (Case "情形4.") " " $M "是一个抽象" (Abs $y $M_1) ". 当" (&= $y $x)
       "时, 结果是直接的. 否则,"
       (MB (Tab "right center left left"
                (list (Txt "左边") $= (Subst (app Ψ $N) $x (Abs $ϰ (: $ϰ (Abs $y (OverBar $M_1))))) "")
                (list "" $= (Lam $ϰ (par0 (: $ϰ (Lam $z (par0 (Subst (app Ψ $N) $x (Subst $z $y (OverBar $M_1))))))))
                      (Txt "(" (&!= $x $ϰ) ", " (&notin $ϰ (FV $N)) ", 并且对" $z "有通常的条件)"))
                (list "" $= (Lam $ϰ (par0 (: $ϰ (Lam $z (par0 (Subst (app Ψ $N) $x (OverBar (Subst $z $y $M_1))))))))
                      (Txt "(由归纳假设)"))
                (list "" $= (Lam $ϰ (par0 (: $ϰ (Lam $z (OverBar (Subst $N $x (Subst $z $y $M_1)))))))
                      (Txt "(由归纳假设)"))
                (list "" $= (OverBar (Lam $z (Subst $N $x (Subst $z $y $M_1)))) "")
                (list "" $= (: (OverBar (: (bra0 (&/ $N $x)) (Lam $y $M_1))) ",") (Txt "这就完成了证明."))))
       "{译注: 原文倒数第二行写作" (OverBar (Lam $z (Subst $N $z (Subst $z $y $M_1)))) ", 应为笔误.}"))
   (P "接下来我们定义方便的中缀运算" $col ", 它属于"
      (&-> (&c* (: $Lang $hy $ClosedTerms) (: $Lang^ $hy $Terms)) (: $Lang^ $hy $Terms))
      ":"
      (MB (Tab "right center left left"
               (list (Cn $N $K) $= (: $K (app Ψ $N)) (Txt "(" $N "是一个闭的值)"))
               (list (Cn (: $M $N) $K) $= (Cn $M (Abs $alpha (: (OverBar $N) (Abs $beta (: $alpha $beta $K)))))
                     (Txt "(" $M "不是一个值)"))
               (list (Cn (: $M $N) $K) $= (Cn $N (Abs $beta (: (app Ψ $M) $beta $K)))
                     (Txt "(" $M "是一个值, 而" $N "不是)"))
               (list (Cn (: $M $N) $K) $= (: (app Ψ $M) (app Ψ $N) $K)
                     (Txt "(" $M "和" $N "都是值)")))))
   (P "在下文中, 对" $-> "断言的结果, 意在对" $->V "和" $->N "都成立. 在前一种情形下, 我们指的是" $Lang^^ ".")
   ((Lemma #:id "s-lem2")
    "若" $K "是一个闭的值, 则对任何项" $M ", " (&->+ (: (OverBar $M) $K) (Cn $M $K)) ", ("
    (&notin (&cm $alpha $beta $ϰ) (FV $K)) ").")
   ((proof)
    "对" $M "的大小归纳, 并按照" $col "的定义分情形."
    (P "1. " $M "是一个值."
       (MB (Tab "right center left"
                (list (: (OverBar $M) $K) $= (: (Abs $ϰ (: $ϰ (app Ψ $M))) $K))
                (list "" $-> (: $K (app Ψ $M)))
                (list "" $= (: (Cn $M $K) ".")))))
    (P "2. " (&= $M (Comb $M_1 $M_2)) ".")
    (P (Case "子情形1.") " " $M_1 "不是一个值."
       (MB (Tab "right center left left"
                (list (: (OverBar $M) $K) $= (: (Abs $ϰ (: (OverBar $M_1) (Abs $alpha (: (OverBar $M_2) (Abs $beta (: $alpha $beta $ϰ)))))) $K) "")
                (list "" $-> (: (OverBar $M_1) (Abs $alpha (: (OverBar $M_2) (Abs $beta (: $alpha $beta $K))))) "")
                (list "" $->+ (Cn $M_1 (Abs $alpha (: (OverBar $M_2) (Abs $beta (: $alpha $beta $K))))) (Txt "(由归纳假设)"))
                (list "" $= (Cn $M $K) ""))))
    (P (Case "子情形2.") " " $M_1 "是一个值而" $M_2 "不是."
       (MB (Tab "right center left left"
                (list (: (OverBar $M) $K) $->+ (&= (Cn $M_1 (Abs $alpha (: (OverBar $M_2) (Abs $beta (: $alpha $beta $K)))))
                                             (: (Abs $alpha (: (OverBar $M_2) (Abs $beta (: $alpha $beta $K)))) (app Ψ $M_1))) "")
                (list "" $-> (: (OverBar $M_2) (Abs $beta (: (app Ψ $M_1) $beta $K)) $->* (Cn $M $K))
                      (Txt "(由归纳假设).")))))
    (P (Case "子情形3.") " " $M_1 "和" $M_2 "都是值."
       (MB (Tab "right center left left"
                (list (: (OverBar $M) $K) $->+ (Cn $M_2 (Abs $beta (: (app Ψ $M_1) $beta $K))) (Txt "(同子情形2)"))
                (list "" $->+ (: (app Ψ $M_1) (app Ψ $M_2) $K "") "")))))
   ((Lemma #:id "s-lem3")
    "若" (&->V $M $N) ", 则" (&->+ (Cn $M $K) (Cn $N $K)) " (若" $K "是一个闭的值, 并且" $M
    "和" $N "是项).")
   ((proof)
    "对" $M "的大小归纳, 并按照" $->V "的定义分情形."
    (P "1. " (&= $M (Comb $a $b)) "且" (&= $N (Constapply $a $b))
       (MB (Tab "right center left left"
                (list (Cn $M $K) $= (: $a $b $K) "")
                (list "" $-> (&= (: (appl (_ $Constapply $N) $a $b) $K) (: (OverBar $N) $K)) "")
                (list "" $->+ (Cn $N $K) (Txt "(由引理6.2).")))))
    (P "2. " (&= $M (: (Abs $x $M_1) $M_2)) "且" (&= $N (Subst $M_2 $x $M_1)) ", 并且" $M_2 "是一个值."
       (MB (Tab "right center left left"
                (list (Cn $M $K) $= (&= (: (app Ψ (Lam $x $M_1)) (app Ψ $M_2) $K)
                                        (: (Abs $x (OverBar $M_1)) (app Ψ $M_2) $K)) "")
                (list "" $-> (: (Subst (app Ψ $M_2) $x (OverBar $M_1)) $K) "")
                (list "" $= (&= (: (OverBar (Subst $M_2 $x $M_1)) $K) (: (OverBar $N) $K)) "")
                (list "" $->+ (Cn $N $K) (Txt "(由引理6.1).")))))
    (P "3. " (&= $M (: $M_1 $M_2)) ", " $M_1 "是一个值, " (&->V $M_2 $N_2) "且"
       (&= $N (Comb $M_1 $N_2)) "."
       (MB (Tab "right center left left"
                (list (Cn $M $K) $= (Cn $M_2 (Abs $beta (: (app Ψ $M_1) $beta $K))) "")
                (list "" $-> (Cn $N_2 (Abs $beta (: (app Ψ $M_1) $beta $K))) (Txt "(由归纳假设)"))
                (list "" $= (: $L (Side "(不妨这样记).")) "")))
       "如果" $N_2 "不是一个值, 那么" (&= $L (Cn $N $K)) ". 否则,"
       (MB (Tab "right center left"
                (list $L $= (: (Abs $beta (: (app Ψ $M_1) $beta $K)) (app Ψ $N_2)))
                (list "" $-> (: (Cn $N $K) ".")))))
    (P "4. " (&= $M (: $M_1 $M_2)) ", " (&->V $M_1 $N_1) "且" (&= $N (Comb $N_1 $M_2)) "."
       (MB (Tab "right center left"
                (list (Cn $M $K) $= (Cn $M_1 (Abs $alpha (: (OverBar $M_2) (Abs $beta (: $alpha $beta $K))))))
                (list "" $->+ (Cn $N_1 (Abs $alpha (: (OverBar $M_2) (Abs $beta (: $alpha $beta $K))))))
                (list "" $= (: $L (Side "(不妨这样记).")))))
       "如果" $N_1 "不是一个值, 那么" (&= $L (Cn $N $K)) ". 否则,"
       (MB (&= (&->+ $L (: (OverBar $M_2) (Abs $beta (: (app Ψ $N_1) $beta $K)))) $L^)
           (Side "(不妨这样记)."))
       "如果" $M_2 "不是一个值, 那么" (&= $L (Cn $N $K))
       ". 否则,"
       (MB (&->+ $L^ (&= (: (app Ψ $N_1) (app Ψ $M_2) $K) (Cn $N $K))) ",")
       "这就完成了证明."))
   (P "可以看出, 在任何按值调用的语言中, 如果对于任何项" $N "都有" (&!->V $M $N) ", 并且" $M
      "不是一个值, 而且" $M "是闭的, 那么" $M "属于由以下规则归纳地定义的集合" $Sticks_V ":")
   (P "1. 若" (Constapply $a $b) "无定义, 则" (&in (Comb $a $b) $Sticks_V) ".")
   (P "2. 对于任何项" $N ", " (&in (par0 (: $a (Abs $x $N))) $Sticks_V) ".")
   (P "3. 若" (&in $N $Sticks_V) ", 则对于任何项" $M ", " (&in (par0 (: (Abs $x $M) $N)) $Sticks_V) ".")
   (P "4. 若" (&in $M $Sticks_V) ", 则对于任何项" $N ", " (&in (Comb $M $N) $Sticks_V) ".")
   (P "类似地, 在任何按名调用的语言中, 如果对于任何项" $N "都有" (&!->N $M $N) ", " $M
      "不是一个值, 并且" $M "是闭的, 那么" $M "属于由以下规则归纳地定义的集合" $Sticks_N ":")
   (P "1. 若" (Constapply $a $b) "无定义, 则" (&in (Comb $a $b) $Sticks_N) ".")
   (P "2. 对于任何项" $N ", " (&in (par0 (: $a (Abs $x $N))) $Sticks_N) ".")
   (P "3. 若" (&in $M $Sticks_N) ", 则对于任何项" $N ", " (&in (Comb $M $N) $Sticks_N) ".")
   (P "4. 若" (&in $N $Sticks_N) ", 则" (&in (: $a $N) $Sticks_N) ".")
   (P "显然, 如果两个语言具有相同的常量, 变量和" $Constapply ", 那么" (&sube $Sticks_N $Sticks_V) ".")
   ((Lemma #:id "s-lem4")
    "若" (&in $M $Sticks_V) ", 则" (&in (Cn $M $K) (&sube (_^ $Sticks $N $Lang^) (_^ $Sticks $V $Lang^^))) ".")
   ((proof)
    "对" $M "的大小归纳, 并按照" $Sticks_V "的定义分情形."
    (P "1. " (&in (&= (Cn (Comb $a $b) $K) (: $a $b $K)) $Sticks_N)
       " (" (appl (_ $Constapply $V) $a $b) "无定义).")
    (P "2. 与情形1类似.")
    (P "3. " (&in $M_2 (_^ $Sticks $V $Lang)) ", "
       (&in (&= (Cn (: (Abs $x $M_1) $M_2) $K) (Cn $M_2 (Abs $beta (: (app Ψ $M_1) $beta $K)))) $Sticks_N)
       " (由归纳假设).")
    (P "4. " (&in $M_1 (_^ $Sticks $V $Lang)) ", "
       (&in (&= (Cn (Comb $M_1 $M_2) $K) (Cn $M_1 (Abs $alpha (: (OverBar $M_2) (Abs $beta (: $alpha $beta $K)))))) $Sticks_N)
       " (由归纳假设)."))
   (P (B (Ref "s-thm1") "和" (Ref "s-thm2") "的证明."))
   (P "1. " (app (_^ (Mi "Eval") $V $Lang) $M) "有定义, 比如说是" $N ". 由" (Ref "v-thm4") ", "
      (&->V* $M $N) ". 所以由" (Ref "s-lem2") "和" (Ref "s-lem3") ","
      (MB (Tab "right center left left"
               (list (: (OverBar $M) (Abs $x $x)) $->+ (Cn (OverBar $M) (Abs $x $x)) "")
               (list "" $->* (Cn (OverBar $N) (Abs $x $x)) "")
               (list "" $-> (app Ψ $N) (Txt "(因为" $N "是一个值)"))
               (list "" $= (: (app Ψ (app (_^ (Mi "Eval") $V $Lang) $M)) ".") "")))
      "因此, 在这种情形下,"
      (MB (Tab "right center left"
               (list (Eval_N (: (OverBar $M) (Abs $x $x))) $= (app (_^ (Mi "Eval") $V $Lang^^) (: (OverBar $M) (Abs $x $x))))
               (list "" $= (: (app Ψ (Eval_V $M)) ","))))
      "由" (Ref "v-thm4") "和" (Ref "n-thm2") ".")
   (P "2. " (app (_^ (Mi "Eval") $V $Lang) $M) "无定义. 由" (Ref "v-thm4") ", 要么"
      (&->V* $M (&in $N (_^ $Sticks $V $Lang))) ", 要么存在一个无穷序列" (&cm $M_1 $M_2 $..h)
      ", 使得"
      (MB (&-> (&->V (&= $M $M_1) $M_2 $M_3) $..h))
      "{译注: 原文把" $M_3 "印作" $M_2 ".} 在第一种情形下,"
      (MB (Tab "right center left left"
               (list (: (OverBar $M) (Abs $x $x)) $->+ (Cn (OverBar $M) (Abs $x $x)) "")
               (list "" $->* (Cn (OverBar $N) (Abs $x $x)) "")
               (list "" $in (: $Sticks_N ",") (Txt "(由引理6.4)."))))
      "那么由" (Ref "v-thm4") "和" (Ref "n-thm2") ", " (Eval_N (: (OverBar $M) (Abs $x $x))) "和"
      (app (_^ (Mi "Eval") $V $Lang) (: (OverBar $M) (Abs $x $x))) "都无定义.")
   (P "在第二种情形下, 我们有"
      (MB (: (&->+ (: (OverBar $M) (Abs $x $x)) (&= (Cn (OverBar $M) (Abs $x $x)) (Cn (OverBar $M_1) (Abs $x $x))))
             $->+ (Cn (OverBar $M_2) (Abs $x $x)) $->+ $..h ","))
      "结果相同, 这就完成了证明.")
   (P (B (Ref "s-thm3") "的证明.") " 我们略去" (VdL $V $Lang (&>= $M $N)) "蕴涵"
      (VdL $V $Lang^^ (&>= (OverBar $M) (OverBar $N))) "的直接证明, 由它借助Church-Rosser定理立即得出: 若"
      (VdL $V $Lang (&= $M $N)) ", 则" (VdL $V $Lang^^ (&= (OverBar $M) (OverBar $N)))
      ". 于是显然有" (Vd_N (&= (OverBar $M) (OverBar $N))) ".")
   (P "反过来, 设" (Vd_N (&= (OverBar $M) (OverBar $N))) ". 注意" (OverBar $M) "和" (OverBar $N) "具有这样的性质:")
   (P "若" (: $L_1 $..h (_ $L $n)) "是一个子项并且" $L_1 "是一个值, 则" (: $L_2 $..h (_ $L $n))
      "也都是值. 具有这一性质的项中的任何按名调用可约式也都是按值调用可约式, 并且若" $L
      "具有这一性质而" (Vd_N (&>= $L $L^)) ", 则" $L^ "也具有这一性质. 从这些评注可以得出"
      (VdL $V $Lang^^ (&= (OverBar $M) (OverBar $N))) ". {译注: 原文此处的上标写作" $Lang^
      ", 应为笔误.}")
   (P "最后, 若" (&= $M (: (par0 (: (Abs $x (: $x $x $x)) (Abs $x (: $x $x $x)))) $y)) "且"
      (&= $N (: (Abs $x $y) (par0 (: (Abs $x (: $x $x $x)) (Abs $x (: $x $x $x))))))
      ", 则" (VdL $V $Lang^^ (&= (OverBar $M) (OverBar $N))) ", 但是"
      (&nvdash (_^ $lambda $V $Lang) (&= $M $N)) ". 注意" (&~V $M $N) ".")
   (P "完成了按值调用在按名调用中的模拟的讨论之后, 我们接下来讨论按名调用在按值调用中的模拟. "
      "设给定了一个按名调用的语言" $Lang ", 带有某个" (_ $Constapply $N)
      ". 考虑这样一个按值调用的语言" $Lang^ ": 它的常量就是" $Lang "的常量, 它的变量是" $Lang
      "的变量再加上" $ϰ "和" $alpha ", 它的变量列表是" $Lang "的变量列表, 而它的"
      (_ $Constapply $V) "将在稍后通过一个从" $Lang "的项到" $Lang^ "的项的函数" (&\|-> $M (UnderBar $M))
      "给出, 这个函数也有助于指定模拟映射. 方便起见, 令" $Lang^^ "为除了是按名调用的之外与"
      $Lang^ "完全相同的语言. 我们将像以前一样把这些" $Lang "用作上标或前缀. 我们只考虑" $Lang
      "的常量被分为基本和函数两类的情形. 这使得我们可以有一个简单的模拟映射.")
   (P "映射" (&\|-> $M (UnderBar $M)) "递归地定义如下:"
      (MB (Tab "right center left left"
               (list (UnderBar $x) $= $x "")
               (list (UnderBar $a) $= (Lam $ϰ (par0 (: $ϰ (Abs $alpha (: $a (Comb $alpha $I))))))
                     (Txt "(" (&in $a $F:script) "-constants)"))
               (list (UnderBar $b) $= (Lam $ϰ (Comb $ϰ $b)) (Txt "(" (&in $b $B:script) "-constants)"))
               (list (UnderBar (Abs $x $M)) $= (Lam $ϰ (: $ϰ (Abs $x (UnderBar $M)))) "")
               (list (UnderBar (Comb $M $N)) $= (: (Lam $ϰ (: (UnderBar $M) (Abs $alpha (: $alpha (UnderBar $N) $ϰ)))) ".") ""))))
   (P "这里以及下文中, " $I "是项" (Abs $x $x) ".")
   (P "于是, " (&=def (appl (_ $Constapply $V) $a $b)
                    (UnderBar (appl (_ $Constapply $N) $a $b)))
      ", 并且定义一个从" $Lang "的值到" $Lang^ "的项的映射" Φ "也会很方便:"
      (MB (split4 (: (&= (app Φ $x) (Comb $x $I)) ";")
                  (: (&= (app Φ $a) (Lam $alpha (: $a (Comb $alpha $I)))) ";")
                  (: (&= (app Φ $b) $b) ";")
                  (: (&= (app Φ (Lam $x $M)) (Lam $x (UnderBar $M))) "."))))
   (P "我们打算证明以下三个定理:")
   ((Theorem #:id "s-thm4")
    "(无关性). " (&= (Eval_V (: (UnderBar $M) $I)) (app (_^ (Mi "Eval") $N $Lang^^) (: (UnderBar $M) $I)))
    ", 对于任何项" $M ".")
   ((Theorem #:id "s-thm5")
    "(模拟). " (&= (app Φ (app (_^ (Mi "Eval") $N $Lang) $M)) (Eval_V (: (UnderBar $M) $I))) ".")
   ((Theorem #:id "s-thm6")
    "(翻译). " (VdL $N $Lang (&= $M $N)) "当且仅当" (VdL $V $Lang^ (&= (UnderBar $M) (UnderBar $N)))
    "当且仅当" (VdL $V $Lang^ (&= (: (UnderBar $M) $I) (: (UnderBar $N) $I)))
    "当且仅当" (VdL $N $Lang^^ (&= (UnderBar $M) (UnderBar $N)))
    "当且仅当" (VdL $N $Lang^^ (&= (: (UnderBar $M) $I) (: (UnderBar $N) $I))) ".")
   (P "和以前一样, 由此得出, " $Eval_N "给出的所有函数, " $Eval_V "也都给出; 但这个模拟同样不是完美的:")
   ((Corollary #:id "s-cor3")
    (P "1. 对于任何项" $M ", " $N ", 若" (&~V (UnderBar $M) (UnderBar $N)) ", 则" (&~N $M $N) ".")
    (P "2. 对于任何闭项" $M ", " $N ", 若" (&~V (: (UnderBar $M) $I) (: (UnderBar $N) $I)) ", 则"
       (&~N $M $N) ".")
    (P "3. 1和2的逆命题都不成立."))
   ((proof)
    "这与" (Ref "s-cor2") "的证明类似. 作为反例, 可以取" (&= $M (Lam $x (: $x $x)))
    "以及" (&= $N (Lam $x (: $x (Abs $y (: $x $y))))) ".")
   (P "我们略去前几个引理的证明, 因为它们与前一个模拟中相应引理的证明十分类似.")
   ((Lemma #:id "s-lem5")
    (&= (Subst (UnderBar $M) $x (UnderBar $N)) (UnderBar (Subst $M $x $N))) " (" (&notin $x (setE $ϰ $alpha)) ").")
   (P (Em "现在中缀运算" $col "定义在"
          (&-> (&c* (: $Lang $hy $ClosedTerms) (: $Lang^ $hy $Terms)) (: $Lang^ $hy $Terms))
          "上, 定义为:")
      (MB (Tab "right center left left"
               (list (Cn $a $K) $= (: $K (Abs $alpha (: $a (Comb $alpha $I)))) "")
               (list (Cn $b $K) $= (: $K $b) "")
               (list (Cn (Abs $x $M) $K) $= (: $K (Abs $x (UnderBar $M))) "")
               (list (Cn (Comb $M $N) $K) $= (Cn $M (Abs $alpha (: $alpha (UnderBar $N) $K))) (Txt "(" $M "不是一个值)"))
               (list (Cn (Comb $a $N) $K) $= (: $a (app Φ $N) $K) (Txt "(" $N "是一个值)"))
               (list (Cn (Comb $a $N) $K) $= (: $a (par0 (Cn $N $I)) $K) (Txt "(" $N "不是一个值)"))
               (list (Cn (Comb $b $N) $K) $= (: $b (UnderBar $N) $K) "")
               (list (Cn (: (Abs $x $M) $N) $K) $= (: (Abs $x (UnderBar $M)) (UnderBar $N) $K ".") ""))))
   ((Lemma #:id "s-lem6")
    "若" $K "是一个值, 则" (&->+ (: (UnderBar $M) $K) (Cn $M $K)) " (" $M "是闭的).")
   ((Lemma #:id "s-lem7")
    "若" (&->N $M $N) ", 则当" $M "不具有" (: $b $L_1 $..h (_ $L $n)) "的形式时, "
    (&->+ (Cn $M $K) (Cn $N $K)) " (" $M "是闭的).")
   ((Lemma #:id "s-lem8")
    "若" (&in $M (_^ $Sticks $N $Lang)) ", 则"
    (&in (Cn $M $K) (&sube (_^ $Sticks $N $Lang^^) (_^ $Sticks $V $Lang^))) ".")
   (P (Ref "s-thm4") "和" (Ref "s-thm5") "现在完全像" (Ref "s-thm1") "和" (Ref "s-thm2") "那样得出.")
   (P (Ref "s-thm6") "的证明可以说是" (Ref "s-thm4") "和" (Ref "s-thm5") "的证明的一个非确定性的类比.")
   (P "考虑一个项" $M "以及相应的项" (UnderBar $M) "和" (: (UnderBar $M) $I) ". 对" (UnderBar $M) "和"
      (: (UnderBar $M) $I) "的归约同样可以是管理性的或真正的, 但由于我们考虑的是" $>= "而不是" $->
      ", 我们需要的是关系, 而不是像" $col "这样的函数. 所以" (&simr $M $M^) "将意味着" $M^
      "可以通过管理性归约从" (UnderBar $M) "得到, 而" (&simo $M $M^) "意味着" $M^ "可以通过管理性归约从"
      (: (UnderBar $M) $I) "得到. 下面的" (Ref "s-lem9") "对应于上面的" (Ref "s-lem1") "和"
      (Ref "s-lem5") ". " (Ref "s-lem11") "对应于上面的" (Ref "s-lem2") ", " (Ref "s-lem3") ", "
      (Ref "s-lem6") "和" (Ref "s-lem7") ", 并且如果我们对" $simr "和" $simo
      "有正确的定义, 这是可以预期的. 于是可以直接证明, 若"
      (VdL $N $Lang^^ (&= (: (UnderBar $M) $I) (: (UnderBar $N) $I))) ", 则" (: (UnderBar $M) $I) "和"
      (: (UnderBar $N) $I) "归约到这样的项, 它们与某些字母等价的项处于关系" $simo
      "之中, 然后我们使用相当技术性的" (Ref "s-lem10") ". 以这种方式我们表明"
      (VdL $N $Lang^^ (&= (: (UnderBar $M) $I) (: (UnderBar $N) $I))) "蕴涵" (VdL $N $Lang (&= $M $N))
      ", 而" (Ref "s-thm6") "的其余部分是直接的. {译注: 原文这一段中的两处"
      (_^ $lambda $N $Lang^^) "都写作" (_^ $lambda $V $Lang^^) ", 按" (Ref "s-thm6")
      "应为笔误.} 应当指出, 对于另一个方向上的模拟, " (Ref "s-lem10") "的类比不成立.")
   (P "我们令"
      (MB (&=def (Semi $M $N)
              (choice0 (list (list (Subst $N $x $M_1) (Txt "(若" $M "是" (Abs $x $M_1) ")"))
                             (list (Comb $M $N) (Txt "(其他情形)")))))))
   (P (Bar $M $N) "将被有歧义地用来作为" (Comb $M $N) "和" (Semi $M $N)
      "的缩写. 关系" $simr "和" $simo "现在通过一个形式系统来定义, 它的公式具有" (&simr $M $M^)
      "或" (&simo $M $M^) "的形式, 其中" $M "是一个" $Lang "项, 而" $M^ "是一个" $Lang^ "项."
      (Rules
       (list (Txt "I.") (&simr $x $x) "" "")
       (list (Txt "II1.") (&simr $a (Lam $ϰ (: $ϰ (Abs $alpha (: $a (Comb $alpha $I))))))
             (Txt "2.") (&simo $a (Abs $alpha (: $a (Comb $alpha $I)))))
       (list (Txt "III1.") (&simr $b (Lam $ϰ (: $ϰ $b)))
             (Txt "2.") (&simo $b $b))
       (list (Txt "IV1.") (&rule (&simr $M $M^) (&simr (Abs $x $M) (Lam $ϰ (: $ϰ (Abs $x $M^)))))
             (Txt "2.") (&rule (&simr $M $M^) (&simo (Abs $x $M) (Abs $x $M^))))
       (list (Txt "V.") (&rule (&simr $M $M^) (&simr $N $N^)
                             (&simr (Comb $M $N) (Lam $ϰ (par0 (Bar0 $M^ (: (Abs $alpha (: $alpha $N^ $ϰ))))))))
             "" "")
       (list (Txt "VI1.") (&rule (&simr $N $N^) (&simr (Comb $a $N) (Lam $ϰ (par0 (: (par0 (Lam $alpha (: $a (Comb $alpha $I)))) $N^ $ϰ)))))
             (Txt "2.") (&rule (&simr $N $N^) (&simr (Comb $a $N) (Lam $ϰ (: $a $N^ $ϰ)))))
       (list (Txt "VII.") (&rule (&simr $N $N^) (&simr (Comb $b $N) (Lam $ϰ (par0 (: $b $N^ $ϰ))))) "" "")
       (list (Txt "VIII.") (&rule (&simr $N $N^) (&simr $M $M^)
                                (&simr (: (Abs $x $M) $N) (Lam $ϰ (: (Abs $x $M^) $N^ $ϰ)))) "" "")
       (list (Txt "IX.") (&rule (&simr $M $M^) (&simo $M (Bar $M^ $I))) "" "")
       (list (Txt "X.") (&rule (&simr $M $M^) (&simr $M (Lam $ϰ (: $M^ $ϰ)))) "" ""))
      "{译注: 原文规则VI1的结论中的" $ϰ "印作" $K ", 应为笔误.}")
   (P "我们也用" (&simr $M $M^) " (" (&simo $M $M^) ") 来表示公式" (&simr $M $M^) " ("
      (&simo $M $M^) ") 可以由上述规则证明. 注意, 若" (&simr $M $M^) "或" (&simo $M $M^) ", 则"
      (&= (FV $M) (FV $M^)) ". 若" (&simr $M (&= $M^ (Lam $ϰ $M^^))) ", 那么" $ϰ "出现在" $M^^
      "的位置1上, 当且仅当" $M "是一个值, 但不是变量; " $ϰ "出现在" $M^^ "的位置2上, 当且仅当"
      (&simr $M $M^) "是由规则VI, VII, VIII或X之一的应用得出的.")
   ((Lemma #:id "s-lem9")
    (P "1. 若" (&simr $M $M^) "且" (&simr $N $N^) ", 则对某个" $L ","
       (MB (: (&=a (&simr (Subst $N $x $M) $L) (Subst $N^ $x $M^)) ".")))
    (P "2. 若" (&simo $M $M^) "且" (&simr $N $N^) ", 则对某个" $L ","
       (MB (: (&=a (&simo (Subst $N $x $M) $L) (Subst $N^ $x $M^))
              (Side "(" (&notin $x (setE $ϰ $alpha)) ")")) ".")))
   (P "我们略去证明, 它是对" $M "的大小的一个简单归纳.")
   ((Lemma #:id "s-lem10")
    (P "1. 若" (&simr $M $M^) "且" (&=a (&simr $N $N^) $M^) ", 则" (&=a $M $N) ".")
    (P "2. 若" (&simo $M $M^) "且" (&=a (&simo $N $N^) $M^) ", 则" (&=a $M $N) "."))
   ((proof)
    "我们定义集合" (_ $K:script $n) ", " (_ $I:script $n) " (" (&>= $n $0) ") 如下:"
    (MB (Lines
         (split4
            (: (&= (_ $K:script $0) (setE $ϰ)) ";")
            (&= (_ $K:script (&+ $n $1))
                (setI (: $lambda $alpha $alpha $L^ $K_n)
                      (Txt "对某个" $L "有" (&simr $L $L^) ", 且" (&in $K_n (_ $K:script $n)))))
            (Side "(" (&>= $n $0) ")."))
         (: (&= (_ $I:script $n) (&cup (_ $K:script $n) (setI (: (Subst $I $ϰ $K_n)) (&in $K_n (_ $K:script $n)))))
            (Side "(" (&>= $n $0) ")."))))
    (P "我们用" $K_n ", " (_prime $K $n) "等取值于" (_ $K:script $n) ", 用" $I_n "等取值于"
       (_ $I:script $n) ". 那么" (&=a $K_n (_ $K (&prime $n))) "蕴涵" (&= $n (&prime $n)) ", 并且"
       (Subst $I_n $ϰ (_ $K $m)) "属于" (_ $I:script (&+ $m $n)) ".")
    (P "在下文中, " $V "是某个常量, 或者具有" (Abs $alpha (: $a (Comb $alpha $I))) "或"
       (Lam $x $L^_1) "的形式, 其中对某个" $L_1 "有" (&simr $L_1 $L^_1) "; 而" $L^
       "将是某个项, 使得对某个" $L "有" (&simr $L $L^) ".")
    (P "一个项是" (Em "A型") "的, 如果它具有" (Lam $ϰ (: $ϰ $V)) "的形式.")
    (P "一个项是" (Em "B型") "的, 如果它具有" (Lam $ϰ (: $V $L^ $ϰ)) "的形式.")
    (P "一个项是" (Em "C型") "的, 如果它具有" (Lam $ϰ (: $L^ (_ $K $m))) "的形式, 其中" (&> $m $0) ".")
    (P "一个项是" (Em "D型") "的, 如果它具有" (Lam $ϰ (: $V $L^ (_ $K $m))) "的形式, 其中" (&> $m $0) ".")
    (P "一个项是" (Em "E型") "的, 如果它具有" (Lam $ϰ (: (_ $K $m) $V)) "的形式, 其中" (&> $m $0) ".")
    (P "不难表明, 若" (&simr $M $M^) ", 那么" $M^ "是A型的, 当且仅当" (&simr $M $M^)
       "的证明中所用的最后一条规则是II1, III1或IV1之一; 是B型的, 当且仅当它是VI, VII或VIII之一; "
       "是C, D或E型之一, 当且仅当它是V.")
    (P "令" (_ (par0 $a) $n) "为这样的陈述: 若" (&simr $M $M^) ", " (&simr $N $N^)
       "有总大小 (= 步数) 为" $n "的证明, 那么若" (&=a $M^ $N^) ", 则" (&=a $M $N) ".")
    (P "令" (_ (par0 $b) $n) "为这样的陈述: 若" (&simo $M $M^) ", " (&simo $N $N^)
       "有总大小为" $n "的证明, 那么若" (&=a $M^ $N^) ", 则" (&=a $M $N) ".")
    (P "令" (_ (par0 $c) $n) "为这样的陈述: 若" (&simr $M $M^) ", " (&simr $N $N^)
       "有合计大小为" $n "的证明, 那么若对某些" (&in (&cm $I_n (_prime $I $n)) (_ $I:script $n)) "有"
       (&= (Bar0 $M^ $I_n) (Bar0 $N^ (_prime $I $n))) ", 则" (&=a $M $N) "且" (&=a $I_n (_prime $I $n)) ".")
    (P "我们将证明: 若" (_ (par0 $c) $n) ", 则" (_ (par0 $a) $n) "; 若对于所有" (&< $m $n) "有"
       (_ (par0 $a) $m) "和" (_ (par0 $c) $m) ", 则" (_ (par0 $b) $n) "; 并且若对于所有"
       (&< $m $n) "有" (_ (par0 $a) $m) ", " (_ (par0 $b) $m) "和" (_ (par0 $c) $m) ", 则"
       (_ (par0 $c) $n) ". 于是引理是直接的.")
    (P "(i) 设" (_ (par0 $c) $n) "成立, 并且" (&simr $M $M^) ", " (&simr $N $N^)
       "有总大小为" $n "的证明, 而" (&=a $M^ $N^) ". 那么取" (&= (Bar0 $M^ $I_n) (Comb $M^ $ϰ))
       "以及" (&= (Bar0 $N^ (_prime $I $n)) (Comb $N^ $ϰ)) ", " (_ (par0 $c) $n) "就适用.")
    (P "(ii) 设对于所有" (&< $m $n) "有" (_ (par0 $a) $m) "和" (_ (par0 $c) $m) ", "
       (&simo $M $M^) "和" (&simo $N $N^) "有总大小为" $n "的证明, 并且" (&=a $M^ $N^)
       ". 我们按照" (&simo $M $M^) "的证明中所用的最后一条规则把证明分成若干情形.")
    (P "II2. 这里对某个" $a ", " (&= $M $a) "且" (&= $M^ (Abs $alpha (: $a (Comb $alpha $I))))
       ". " (&simo $N $N^) "的证明中所用的最后一条规则显然不能是III2或IV2. 如果它是IX, 那么我们必定有"
       (&simr $N $N^^) "以及" (&= $N^ (Semi $N^^ $I)) ", 其中" (&simr $N $N^^)
       "的证明中的最后一条规则是V, 因为" $N^ "是一个抽象. 比较" $alpha "在" $M^ "和" $N^
       "中的位置就表明这是不可能的. 最后, 如果它是II2, 结果是直接的.")
    (P "III2, IV2. 这与上面类似, 只是IV2要用到" (_ (par0 $a) (&- $n $2)) ".")
    (P "IX. 由对称性, 我们只需考虑用来证明" (&simo $N $N^) "的最后一条规则也是IX的情形. "
       "那么对某些" $M^^ ", " $N^^ ", " (&simr $M $M^^) "和" (&simr $N $N^^) "有总大小为"
       (&- $n $2) "的证明, " (&= $M^ (Bar $M^^ $I)) "且" (&= $N^ (Bar $N^^ $I)) ". 由"
       (_ (par0 $c) (&- $n $2)) "得出" (&=a $M^^ $N^^) ".")
    (P "(iii) 设对于所有" (&< $m $n) "有" (_ (par0 $a) $m) ", " (_ (par0 $b) $m) "和"
       (_ (par0 $c) $m) ", " (&simr $M $M^) ", " (&simr $N $N^) "有合计大小为" $n
       "的证明, 并且对某个" (_ $I:script $n) "中的某些" $I_n ", " (_prime $I $n) "有"
       (&=a (Bar0 $M^ $I_n) (Bar0 $N^ (_prime $I $n))) ".")
    (P "首先我们假设" (&simr $M $M^) "和" (&simr $N $N^) "都不是由X得出的.")
    (P "设" (&= (Bar0 $M^ $I_n) (: $M^ $I_n)) "且" (&= (Bar0 $N^ (_prime $I $n)) (Semi0 $N^ (_prime $I $n)))
       ". 如果" (&simr $N $N^) "是由I得出的, 结果是直接的. 如果" $N^ "是A型的, 那么"
       (&=a (: $M^ $I_n) (: (_prime $I $n) $V)) ", 其中" $V "如上. 这是一个矛盾, 因为"
       (&=a $I_n $V) "是不可能的. 同样的反驳排除了E型.")
    (P "如果" $N^ "是B型的, 那么" (&=a (: $M^ $I_n) (: $V $L^ (_prime $I $n)))
       ", 这是不可能的, 因为" $M^ "是一个值. 这也排除了D型. 最后, 如果" $N^ "是C型的, 那么对某个"
       (_prime $I (&+ $n $m)) "有" (&= (&=a (: $M^ $I_n) (: $L^ (Subst (_prime $I $n) $ϰ (_ $K $m))))
                                  (: $L^ (_prime $I (&+ $n $m))))
       ", 从而" (&=a $I_n (_prime $I (&+ $n $m))) ", 这是一个矛盾, 因为" (&> $m $0) ".")
    (P (&= (Bar0 $M^ $I_n) (Semi0 $M^ $I_n)) "且" (&= (Bar0 $N^ (_prime $I $n)) (: $N^ (_prime $I $n)))
       "的情形是类似的.")
    (P "设" (&= (Bar0 $M^ $I_n) (Semi0 $M^ $I_n)) "且" (&= (Bar0 $N^ (_prime $I $n)) (Semi0 $N^ (_prime $I $n)))
       ". 如果" (&simr $M $M^) "或" (&simr $N $N^) "中有一个是由I得出的, 结果是直接的; 否则, 证明按照"
       $M^ "的类型分成若干情形.")
    (P "A. 这里对某个如上的" $V ", " (&= $M^ (Lam $ϰ (: $ϰ $V))) ", 并且" (&simr $M $M^)
       "是由II1, III1或IV1之一得出的, 而" (&= (Semi0 $M^ $I_n) (: $I_n $V)) ".")
    (P "如果" $N^ "是A型的, 我们看到" (&simr $N $N^) "是由" (&simr $M $M^)
       "所由得出的那条规则 (II1, III1或IV1) 得出的, 结果是直接的, 可能要用到"
       (_ (par0 $a) (&- $n $2)) ".")
    (P "如果" $N^ "是B型的, 对于合适的" (&prime $V) ", " $L^ ", 我们有"
       (&=a (: $I_n $V) (: (&prime $V) $L^ (_prime $I $n))) ", 这与" $I_n "是一个值这一事实矛盾.")
    (P "如果" $N^ "是C型的, 对于某个" (_ $I (&+ $m $n)) ", 我们有"
       (&=a (: $I_n $V) (: $L^ (_ $I (&+ $m $n)))) ", 这是不可能的.")
    (P "如果" $N^ "是D型的, 论证与B型相同.")
    (P "如果" $N^ "是E型的, 对于某些" (_prime $I (&+ $n $m)) ", " (&prime $V) ", 我们得到"
       (&=a (: $I_n $V) (: (_prime $I (&+ $n $m)) (&prime $V))) ", 这是一个矛盾, 因为" (&> $m $0) ".")
    (P "B. 这里" (&= $M^ (Lam $ϰ (: $V $L^ $ϰ))) "且" (&= (Semi0 $M^ $I_n) (: $V $L^ $I_n))
       ". 证明按照" $N^ "的类型分情形.")
    (P "A. 由对称性, 由上面的情形AB得出.")
    (P "B. 这里" (&simr $N $N^) "是由证明" (&simr $M $M^) "的那条规则 (VI, VII或VIII) 得出的, "
       "利用" (_ (par0 $a) (&- $n $2)) "或" (_ (par0 $b) (&- $n $2)) ", 结果是直接的.")
    (P "C. 这里对于合适的" $L^ ", " (_prime $I (&+ $m $n)) ", " (&=a (: $V $L^ $I_n) (: $L^ (_prime $I (&+ $m $n))))
       ", 这是一个明显的矛盾.")
    (P "D. 这里对于合适的" (&prime $V) ", " $L^ ", " (_prime $I (&+ $m $n)) ", "
       (&=a (: $V $L^ $I_n) (: (&prime $V) $L^ (_prime $I (&+ $m $n)))) ", 这是一个矛盾, 因为" (&> $m $0) ".")
    (P "E. 这里对于合适的" (_prime $I (&+ $m $n)) ", " (&=a (: $V $L^ $I_n) (: (_prime $I (&+ $m $n)) (&prime $V)))
       ", 这是一个矛盾.")
    (P "C, D, E. 如果" (&simr $N $N^) "不是由V得出的, 结果由对称性得出. 否则, "
       (&= $M (Comb $M_1 $M_2)) ", 并且" (&simr $M $M^) "的证明中的最后一步具有如下形式:"
       (MB (&rule (&simr $M_1 $M^_1) (&simr $M_2 $M^_2)
                (&simr (Comb $M_1 $M_2) (Lam $ϰ (par0 (Bar0 $M^_1 (: (Abs $alpha (: $alpha $M^_2 $ϰ)))))))))
       "对" $N "也类似.")
    (P "那么" (&= (Semi0 $M^ $I_n) (Bar0 $M^_1 (Abs $alpha (: $alpha $M^_2 $I_n)))) "且"
       (&= (Semi0 $N^ (_prime $I $n)) (Bar0 (_prime $N $1) (Abs $alpha (: $alpha (_prime $N $2) (_prime $I $n)))))
       ", 所以由假设, " (&=a $M^_1 (_prime $N $1)) "且"
       (&=a (Lam $alpha (: $alpha $M^_2 $I_n)) (Lam $alpha (: $alpha (_prime $N $2) (_prime $I $n))))
       ". 于是由假设, " (&=a (_ $M $i) (_ $N $i)) ", 所以" (&=a $M $N) "且" (&= $I_n (_prime $I $n))
       ", 这就完成了证明的这一部分.")
    (P "最后, 设" (&= (Bar0 $M^ $I_n) (: $M^ $I_n)) "且" (&= (Bar0 $N^ (_prime $I $n)) (: $N^ (_prime $I $n)))
       ". 那么" (&=a $I_n (_prime $I $n)) "是直接的, 并且" (&=a $M^ $N^) ". 所以"
       (&=a (Semi0 $M^ $ϰ) (Semi0 $N^ $ϰ)) ", 由证明的前一部分, " (&=a $M $N) ".")
    (P "剩下只需考虑" (&simr $M $M^) "或" (&simr $N $N^) "中有一个是由X得出的可能性. "
       "不失一般性, 设" (&simr $M $M^) "是这样得出的, 所以" (&= $M^ (Lam $ϰ (: $M^_1 $ϰ)))
       ", 其中" (&simr $M $M^_1) ". 如果" (&= (Bar0 $M^ $I_n) (Semi0 $M^ $I_n))
       ", 结果由归纳假设得出. 否则, 如果" (&= (Bar0 $N^ (_prime $I $n)) (Comb $N^ (_prime $I $n)))
       ", 那么" (&=a $I_n (_prime $I $n)) "且" (&=a $M^ $N^) ". 因此"
       (&=a (&= (: $M^_1 $ϰ) (Semi0 $M^ $ϰ)) (Semi0 $N^ $ϰ)) ", 所以由归纳假设, " (&=a $M $N)
       ". 所以剩下的情形是" (&= (Bar0 $M^ $I_n) (: $M^ $I_n)) "且"
       (&= (Bar0 $N^ (_prime $I $n)) (Semi0 $N^ (_prime $I $n)))
       ". 考察各种类型就把它们全都排除了, 只剩下" (&simr $N $N^)
       "由X得出这一种可能, 而这由归纳假设处理, 这就完成了证明."))
   ((Lemma #:id "s-lem11")
    "设" (&simr $M $M^) ", 并且" $N^ "是通过收缩" $M^ "中的一个" $beta "可约式或" $delta
    "可约式而得到的. 那么对某个" $L ", 要么" (&=a (&simr $M $L) $N^) ", 要么"
    (&=a (&simr $N $L) $N^) ", 其中" $N "是通过收缩" $M "中的一个" $beta "可约式或" $delta
    "可约式而得到的. 把" $simr "换成" $simo ", 同样的陈述也成立.")
   (P "我们略去证明, 它是对" (&simr $M $M^) "或" (&simo $M $M^) "的证明的步数的一个直接的归纳.")
   (P (B (Ref "s-thm6") "的证明.") " 直接可以证明" (VdL $N $Lang (&= $M $N)) "蕴涵"
      (VdL $V $Lang^ (&= (UnderBar $M) (UnderBar $N))) ", 由此立即得出"
      (VdL $V $Lang^ (&= (: (UnderBar $M) $I) (: (UnderBar $N) $I))) "以及"
      (VdL $N $Lang^^ (&= (UnderBar $M) (UnderBar $N))) ", 进而"
      (VdL $N $Lang^^ (&= (: (UnderBar $M) $I) (: (UnderBar $N) $I))) ".")
   (P "反过来, 设" (VdL $N $Lang^^ (&= (: (UnderBar $M) $I) (: (UnderBar $N) $I))) ". 那么存在一个项" $Z "使得"
      (VdL $N $Lang^^ (&>= (: (UnderBar $M) $I) $Z)) "且" (VdL $N $Lang^^ (&>= (: (UnderBar $N) $I) $Z))
      ". 由于" (&simo $M (: (UnderBar $M) $I)) ", 由" (Ref "s-lem11") ", 存在一个项" $M_1 "使得"
      (VdL $N $Lang (&>= $M $M_1)) ", 并且对某个项" $M^_1 "有" (&=a (&simo $M_1 $M^_1) $Z)
      ". 类似地, 存在项" $M_2 "和" $M^_2 "使得" (VdL $N $Lang (&>= $N $M_2)) "且"
      (&=a (&simo $M_2 $M^_2) $Z) ". 由" (Ref "s-lem10") ", " (&=a $M_1 $M_2) ". 因此"
      (VdL $N $Lang (&= $M $N)) ", 这就完成了证明.")
   (P "在常量不分为基本常量和函数常量的一般情形下, 一个复杂得多的按名调用在按值调用中的模拟是可行的. "
      "它由以下映射" (&\|-> $M (Tl $M)) "得出:"
      (MB (Tab "right center left"
               (list (Tl $a) $= (Lam $ϰ (: $ϰ (Abs $pi (: $pi $K $a)))))
               (list (Tl $x) $= $x)
               (list (Tl (Lam $x $M)) $= (Lam $ϰ (: $ϰ (Abs $pi (: $pi (Comb $K $I) (Abs $x (Tl $M)))))))
               (list (Tl (: $M $N)) $=
                     (: (Lam $ϰ (: (Tl $M)
                                   (Abs $alpha (: (par0 (: $alpha (Comb $K $I)))
                                                  (par0 (: (Comb $alpha $K) (Abs $delta (: (Comb (Tl $N) $I) (Comb $K $I)))
                                                           (Abs $delta (Tl $N)) $I))
                                                  $ϰ))))))))
      "其中" (&= $K (Lam $x (Lam $y $x))) "且" (&= $I (Lam $x $x)) ".")
   (P "我们只检验了" (Ref "s-thm4") "和" (Ref "s-thm5") "的类比.")
   (H2 "致谢")
   (P "这项工作是在访问Syracuse University期间开展的, 为此我要感谢J. A. Robinson教授; "
      "然后是在访问Stanford University期间, 为此我要感谢J. McCarthy教授; "
      "最后在R. M. Burstall博士的指导下, 借助一项S.R.C.资助在University of Edinburgh完成. "
      "以下诸位也提供了直接和间接的帮助: M. Gordon, R. Milner, L. Morris, J. Reynolds, "
      "J. Schwarz, L. Stephenson和C. Wadsworth. 我还要感谢E. Kerse完成打字工作.")
   (H2 "参考文献")
   (Bib
    (list "H. P. Barendregt, Some extensional term models for combinatory logics and " $lambda "-calculi, "
          "Ph. D. thesis (University of Utrecht, 1971).")
    (list "H. B. Curry, and R. Feys, Combinatory logic, Vol. 1, North Holland, Amsterdam (1958).")
    (list "M. J. Fischer, Lambda calculus schemata, Proc. of an ACM Conference on Proving Assertions "
          "about Programs, Las Cruces (1972).")
    (list "N. D. Goodman, A simplification of combinatory logic, Journal of Symbolic Logic, "
          "Vol. 37, No. 2 (1972).")
    (list "P. J. Landin, The mechanical evaluation of expressions, Computer Journal, Vol. 6, No. 4 (1964).")
    (list "P. J. Landin, A correspondence between ALGOL 60 and Church's lambda notation, "
          "Comm. ACM., Vol. 8, Nos. 2 and 3 (1965).")
    (list "P. J. Landin, A lambda-calculus approach, Advances in Programming and Non-Numerical "
          "Computation (Pergamon Press, 1966).")
    (list "C. McGowan, The correctness of a modified SECD machine, Second ACM symposium on theory "
          "of computing (1970).")
    (list "J. H. Morris, Lambda-calculus models of programming languages, MAC-TR-57, Project MAC, "
          "MIT, Cambridge, Mass. (1968).")
    (list "L. Morris, The next 700 programming language descriptions (Unpublished, 1971).")
    (list "J. C. Reynolds, GEDANKEN " -- " A simple typeless language based on the principle of "
          "completeness and the reference concept, Comm. of the ACM., Vol. 13, No. 5 (1970).")
    (list "J. C. Reynolds, Definitional interpreters for higher-order programming languages, "
          "Presented at ACM National Meeting, Boston (1972).")
    (list "J. C. Reynolds, Personal communication (1972).")
    (list "D. Scott, and C. Strachey, Toward a mathematical semantics for computer languages, "
          "Proceedings of the Symposia on Computers and Automata, Microwave Research Institute, "
          "Symposia Series Vol. 21 (1971) (Polytechnic Institute of Brooklyn, to appear).")
    (list "C. Strachey, and C. P. Wadsworth, Continuations " -- " a mathematical semantics for "
          "handling full jumps, Technical Monograph PRG-11, Oxford, (1974).")
    (list "J. Vuillemin, Implementations of recursion in a simple programming language, "
          "Proc 5th Annual ACM symposium on computing (1973).")
    (list "C. P. Wadsworth, Semantics and pragmatics of the lambda-calculus. Ph. D. thesis "
          "(University of Oxford, 1971).")
    (list "P. Wegner, Programming Languages, Information Structures and Machine Organisation, "
          "(McGraw-Hill, New York, 1968).")
    (list "J. M. Wozencraft and A. Evans, Notes on programming linguistics, MIT, Cambridge, Mass. (1971)."))
   )))
