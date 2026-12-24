#lang racket
(provide sts_p1)
(require "sts_defs.rkt")
;local notation
(define $add (Sf "add"))
(define $Succ (Sf "Succ"))
(define $zero (Sf "zero"))
(define $succ:c (Sf "succ"))
(define $S:c (Sf "S"))
(define $enc (Sf "enc"))
(define (Enc n) (app $enc n))
(define $pred (Sf "pred"))
(define $fix (Sf "fix"))
(define $fix^ (&prime $fix))
(define $Omega:n (Mi "&Omega;" #:attr* '((mathvariant "normal"))))
(define $ltr (Sf "ltr"))
(define $sred:ltr (_ $sred $ltr))
(define $sred:ltr* (_^ $sred $ltr (Mo "*")))
(define $n^ (&prime $n))
(define $n_1:n (Num $n_1))
(define $n_2:n (Num $n_2))
(define $n+m:n (Num (&+ $n $m)))
(define $e2x+x (&+ (Num 2) $x))
(define (sb e) (Subst e $e^ $x))
(define $iff:t (Mtext "当且仅当"))
(define $Erase (Rm "Erase"))
(define (Er E) (app $Erase E))
(define $infer (Sf "infer"))
(define (Inf G E) (Ap $infer G E))
(define $Some (Sf "Some"))
(define $None (Sf "None"))
(define (Some x) (Ap $Some x))
(define $A->B (&-> $A $B))
(define $Gx:A (Upd Γ $x $A))
(define $gx:bot (Upd $gamma $x $bottom))
(define $gx:v (Upd $gamma $x $v))
(define $gamma^ (&prime $gamma))
(define (g e) (app $gamma e))
(define $e1e2 (Ap $e_1 $e_2))
(define $e1+e2 (&+ $e_1 $e_2))
(define $binop (Sf "binop"))
(define $bin_eval (Sf "bin_eval"))
(define $vdash:binop (_ $vdash $binop))
(define $lamxe (Lam $x $e))
(define $E_0 (_ $E $0))
(define $E_1 (_ $E $1))
(define $E_2 (_ $E $2))
(define $A_i (_ $A $i))
(define (InjT i E) (Ap (_^ $inj:k i (&+ $A_1 $A_2)) E))
(define sts_p1
  (list
   (H2. "简单类型lambda演算" #:id "sec-1")
   (MB (Gram (list "变量" (&cm $x $y) $..h)
             (list "运行时项" $e (Alt $x $lamxe $e1e2 $e1+e2 $n:n))
             (list "(运行时)值" $v (Alt $lamxe $n:n))))
   (P (RI "变量与代换") "在简单类型" $lambda "演算中, 变量与代换对于定义项如何求值 (称为"
      (Em "操作语义") ") 起着关键的作用. 在求值过程中, 如果我们将" $lambda "抽象" $lamxe
      "应用于一个值" $v ", 那么" $e "中的变量" $x "就会被" (Em "代换") "为值" $v ". 例如, 项"
      (Ap (@ (Lam $x (&+ $x $1:n))) (Num 41)) "在求值的下一步变为" (&+ (Num 41) $1:n) ".")
   (P "我们用" (sb $e) "来记将" $e "中的" $x "替换为" $e^ "的代换操作. 我们递归地将其定义为:"
      (MB (Defs
           (list (sb $y) $:= $e^ (Side "如果" (&= $x $y)))
           (list (sb $y) $:= $y (Side "如果" (&!= $x $y)))
           (list (sb (@ (Lam $y $e))) $:= (Lam $y $e) (Side "如果" (&= $x $y)))
           (list (sb (@ (Lam $y $e))) $:= (Lam $y (@ (sb $e))) (Side "如果" (&!= $x $y)))
           (list (sb (@ $e1e2)) $:= (Ap (@ (sb $e_1)) (@ (sb $e_2))))
           (list (sb (@ $e1+e2)) $:= (&+ (@ (sb $e_1)) (@ (sb $e_2))))
           (list (sb $n:n) $:= $n:n))))
   (P "正确地定义代换可能颇为棘手. 上述定义通常被认为是不正确的. 为了解释哪里出了问题, 我们需要区分"
      (Em "自由") "变量和" (Em "绑定") "变量: 如果变量" $x "在一个项中出现于绑定子"
      (Q (: $lambda $x)) "的内部, 那么它在该项中就是绑定的 (例如, " $x "在" (Lam $x (&+ $x $y))
      "中是绑定的). 所有其他的变量都称为" (Em "自由的") " (例如, " $y "在" (Lam $x (&+ $x $y))
      "中是自由的).")
   (P "上述朴素的代换定义的问题称为" (Em "变量捕获") ". 如果我们将一个带有自由变量的表达式, 例如"
      $e2x+x ", 插入一个绑定了该自由变量的表达式, 那么就会发生变量捕获. 例如, 如果我们朴素地用"
      $e2x+x "代换" (Lam $x (&+ $y $x)) "中的" $y ", 那么我们会得到" (Lam $x (&+ (@ $e2x+x) $x))
      ". 因为" $x "在" $e2x+x "中是自由的, 但在" (Lam $x (&+ (@ $e2x+x) $x))
      "中却是绑定的, 所以人们称其为变量捕获. 变量捕获是有问题的, 因为编写"
      (Lam* (list $y $x) (&+ $y $x)) "的程序员将不得不预见为" $y
      "插入的函数参数中有哪些变量是自由的.")
   (P "为了避免变量捕获, 正确的代换会在出现冲突的地方重命名绑定变量. 例如, "
      (Subst (@ (Lam $x (&+ $y $x))) $e2x+x $y) "的结果应该是" (Lam $z (&+ (@ $e2x+x) $z))
      ", 这样" $x "就仍然是自由的. 不幸的是, 定义一个恰当地重命名绑定变量的代换操作 (以及对其进行推理) "
      "往往十分繁琐, 尤其是在证明助手之中. 因此, 在纸面上, 标准的做法是假定并遵循"
      (Em "Barendregt变量约定") " " (Cites 3) ": 所有的绑定变量和自由变量都互不相同, "
      "而且这一不变量是隐式地维持的.")
   (P "既然我们要在Rocq中" (Em "机械化") "我们的证明, 我们就不能假定Barendregt变量约定. "
      "作为替代, 我们使用上述 (略有缺陷的) 代换操作. 在我们的使用场景中, 代换只会插入" (Em "封闭")
      "项 (即没有任何自由变量的项), 这就完全避免了变量捕获的问题. (在后面的" (Ref "sec-2.2")
      "中, 我们将讨论带有绑定子的项的更为复杂的de Bruijn表示, 它简化了正确的避免捕获的代换的定义.)")
   (H3. "操作语义" #:id "sec-1.1")
   (P "为了对于程序进行推理, 我们必须为其赋予语义. 下面我们为程序赋予一种" (Em "操作语义")
      ", 也就是说, 我们描述运行时项如何求值. 我们区分三种不同的操作语义: " (Em "结构语义") ", "
      (Em "上下文语义") ", 以及" (Em "大步语义") ".")
   (JHead "结构语义" (&sred $e $e^))
   (P "我们在运行时项上定义一种" (Em "按值调用, 从右到左") "的结构操作语义. 这意味着我们不允许在lambda抽象之下归约, "
      "而且我们总是先将右边的项求值为一个值, 然后才开始对左边的项求值."
      (Rules
       (Rule "app-struct-r" (&sred $e_2 $e_2^) (&sred $e1e2 (Ap $e_1 $e_2^)))
       (Rule "app-struct-l" (&sred $e_1 $e_1^) (&sred (Ap $e_1 $v) (Ap $e_1^ $v)))
       (Rule "beta" (&sred (Ap (@ $lamxe) $v) (Subst $e $v $x)))
       (Rule "plus-struct-l" (&sred $e_1 $e_1^) (&sred (&+ $e_1 $v) (&+ $e_1^ $v)))
       (Rule "plus-struct-r" (&sred $e_2 $e_2^) (&sred $e1+e2 (&+ $e_1 $e_2^)))
       (Rule "plus" (&sred (&+ $n:n $m:n) $n+m:n)))
      "我们用" $sred* "来记" $sred "的自反传递闭包.")
   ((Exercise* #:id "ex-1")
    "证明结构语义" (&sred $e $e^) "是" (Em "确定性的") ". 也就是说, 证明如果" (&sred $e $e^)
    "且" (&sred $e $e^^) ", 那么" (&= $e^ $e^^) ".")
   ((Exercise* #:id "ex-2")
    "语义" (&sred $e $e^) "是一种" (Em "按值调用") "语义, 意思是参数先被求值为值, 然后才被插入到lambda抽象之中. "
    "许多编程语言都使用按值调用的方法 (例如Java, C, Standard ML, 以及OCaml). 另一种做法是推迟函数参数的求值, "
    "而将其未求值的形式直接插入到lambda抽象之中. 这种风格的操作语义称为" (Em "按名调用")
    "语义, 一些函数式语言 (例如Haskell) 遵循这种语义. 该语义的核心规则是:"
    (Rules (Rule "cbn-beta" (&sred:cbn (Ap (@ $lamxe) $e^) (sb $e))))
    (Abc
     (Li "补全" (&sred:cbn $e $e^) "的定义, 并给出一个在" (Em "按名调用") "和" (Em "按值调用")
         "语义下求值到不同值的表达式." (Br)
         (B "提示:") " 对于按名调用, 必须首先对应用的左侧求值.")
     (Li "证明" (&sred:cbn $e $e^) "是确定性的.")))
   (JHead "大步语义" (&down $e $v))
   (P "有时使用所谓的大步语义会比较方便. (小步) 结构语义一步一步地描述表达式如何执行, "
      "而大步语义则直接将表达式与其最终的值联系起来."
      (Rules
       (Rule "literal" (&down $n:n $n:n))
       (Rule "lambda" (&down $lamxe $lamxe))
       (Rule "app" (&down $e_1 $lamxe) (&down $e_2 $v_2) (&down (Subst $e $v_2 $x) $v)
             (&down $e1e2 $v))
       (Rule "plus" (&down $e_1 $n_1:n) (&down $e_2 $n_2:n)
             (&down $e1+e2 (Num (&+ $n_1 $n_2))))))
   ((Exercise* #:id "ex-3")
    "证明大步语义和小步语义" (&sred $e $e^) "是等价的:"
    (MB (split8 (&down $e $v) $iff:t (&sred* $e $v))))
   ((Exercise* #:id "ex-4")
    (&sred $e $e^) "的求值顺序是从右到左. 现在我们要考虑从左到右的求值顺序."
    (Abc
     (Li "定义一个语义" (: $e $sred:ltr $e^) ", 其按照从左到右的顺序对表达式求值.")
     (Li "选取项" $e "和" $e^ "使得" (: $e $sred:ltr $e^) "但并非" (&sred $e $e^) ".")
     (Li "证明当我们求值到值时, 两者是等价的." (Br)
         (B "提示:") " 只需证明" (: $e $sred:ltr* $v) "当且仅当" (&down $e $v) ".")
     (Li "想想你过去遇到过的编程语言. 其中有没有哪种语言可能因为求值顺序是从左到右还是从右到左而得到不同的结果?")))
   (P (RI "上下文语义") "结构语义" (&sred $e $e^) "有两种规则: (1) 像" (RN "app-struct-l")
      "这样的规则, 其下降到项的内部以寻找下一个要归约的子项 (称为" (Em "redex")
      "), 以及 (2) 像" (RN "beta") "和" (RN "plus") "这样归约redex的规则. 接下来, 我们定义第三种操作语义, 即上下文操作语义"
      (&~> $e_1 $e_2) ", 它将对redex的搜索 (即在项的结构上下降) 与归约分离开来. 虽然将redex的搜索与归约分离目前对于我们而言没有什么直接的好处, "
      "但是之后它将带来更加优雅的推理原理.")
   (P "对于上下文语义, 我们首先定义求值上下文:"
      (MB (Gram (list "求值上下文" $K (Alt $hole (Ap $K $v) (Ap $e $K) (&+ $K $v) (&+ $e $K)))))
      "求值上下文是带有一个洞的表达式 (例如" (&+ $hole (Num 41))
      "), 其描述了在表达式的何处可以找到下一个redex. 我们可以用以下函数以一个表达式填充这个洞:")
   (JHead "上下文填充" (Plug $K $e))
   (MB (Defs
        (list (Plug $hole $e) $:= $e)
        (list (Plug (@ (Ap $K $v)) $e) $:= (Ap (@ (Plug $K $e)) $v))
        (list (Plug (@ (Ap $e^ $K)) $e) $:= (Ap $e^ (@ (Plug $K $e))))
        (list (Plug (@ (&+ $K $v)) $e) $:= (&+ (Plug $K $e) $v))
        (list (Plug (@ (&+ $e^ $K)) $e) $:= (&+ $e^ (Plug $K $e)))))
   (JHead "基本归约和上下文归约" (&~>b $e_1 $e_2) (&~> $e_1 $e_2))
   (Rules
    (Rule "beta" (&~>b (Ap (@ $lamxe) $v) (Subst $e $v $x)))
    (Rule "plus" (&~>b (&+ $n:n $m:n) $n+m:n))
    (Rule "ctx" (&~>b $e_1 $e_2) (&~> (Plug $K $e_1) (Plug $K $e_2))))
   ((Lemma* #:id "e-1")
    (B "[上下文提升] ") "如果" (&~> $e_1 $e_2) ", 那么" (&~> (Plug $K $e_1) (Plug $K $e_2)) ".")
   ((proof)
    "假定" (&~> $e_1 $e_2) ". 根据反演, 存在" (&cm $K^ $e_1^ $e_2^) "使得" (&~>b $e_1^ $e_2^)
    ", " (&= $e_1 (Plug $K^ $e_1^)) "且" (&= $e_2 (Plug $K^ $e_2^)) ". 为了构造"
    (&~> (Plug $K (Plug $K^ $e_1^)) (Plug $K (Plug $K^ $e_2^)))
    "的证明, 我们本质上需要将两个上下文复合起来, 以便应用" (RN "ctx") "."
    (P "下面我们定义一个上下文复合操作. 于是, 我们可以根据" (Ref "e-2") "完成这个证明."))
   (JHead "上下文复合" (&compose $K_1 $K_2))
   (MB (Defs
        (list (&compose $hole $K_2) $:= $K_2)
        (list (&compose (@ (Ap $K $v)) $K_2) $:= (Ap (@compose $K $K_2) $v))
        (list (&compose (@ (Ap $e^ $K)) $K_2) $:= (Ap $e^ (@compose $K $K_2)))
        (list (&compose (@ (&+ $K $v)) $K_2) $:= (&+ (@compose $K $K_2) $v))
        (list (&compose (@ (&+ $e^ $K)) $K_2) $:= (&+ $e^ (@compose $K $K_2)))))
   ((Lemma* #:id "e-2")
    (&= (Plug $K_1 (Plug $K_2 $e)) (Plug (@compose $K_1 $K_2) $e)) ".")
   ((proof) "通过对于" $K_1 "进行归纳.")
   ((Exercise* #:id "ex-5")
    "证明结构语义和上下文语义是等价的:"
    (MB (split8 (&sred $e $e^) $iff:t (&~> $e $e^))))
   (H3. (Span "无类型" $lambda "演算") #:id "sec-1.2")
   (P "在开始将" (Em "类型") "整合进我们的演算之前 (在" (Ref "sec-1.3") "中), 我们首先考察lambda演算的"
      (Em "无类型") "版本. 即便没有加法和自然数, 无类型lambda演算在计算上也相当具有表达力" --
      "它是Turing完备的! 现在我们将在片段" (: $e $::= (Alt $x $lamxe $e1e2))
      "中探索其计算能力. 口号是: " (Em "你所需要的只有lambda, 变量, 以及beta归约") ".")
   (P "让我们试着定义一些简单的项:"
      (MB (split16 (&:= $I (Lam $x $x))
                   (&:= $F (Lam* (list $x $y) $x))
                   (&:= $S (Lam* (list $x $y) $y))))
      (MB (split16 (&:= $omega (Lam $x (Ap $x $x)))
                   (&:= $Omega:n (Ap $omega $omega))))
      $I "计算恒等函数, 而" $F "和" $S "分别求值到它们的第一个和第二个参数. " $omega "和" $Omega:n
      "则更加有趣. " $omega "将其参数应用于自身, 而" $Omega:n "将" $omega
      "应用于自身. 让我们试试看对" $Omega:n "求值会发生什么."
      (MB (: $Omega:n $= (Ap $omega $omega) $= (Ap (@ (Lam $x (Ap $x $x))) $omega) $sred
             (Subst (@ (Ap $x $x)) $omega $x) $= (Ap $omega $omega) $= $Omega:n))
      "原来, " $Omega:n "归约到其自身! 因此, 在无类型lambda演算中存在像" $Omega:n "这样" (Em "发散")
      "的项 (即它们的归约链不会终止).")
   (P (RI "Scott编码") "我们不仅可以写出发散的项, 也可以在无类型lambda演算中编码归纳数据类型. 例如, "
      "我们可以将采用Peano表示的自然数 (即带有构造子" $0 "和" $S:c ") 编码为lambda项. 基本的想法是将自然数解释为"
      (Q "情况区分") ". 也就是说, 每个数都是一个带有两个参数" $s "和" $f
      " (即各个情况) 的抽象. 如果这个数是" $0 ", 那么它将返回参数" $s ". 如果这个数是" (Ap $S:c $n)
      ", 那么它将返回将" $f "应用于前驱" $n "的结果."
      (MB (split16 (&:= $zero (Lam* (list $s $f) $s))
                   (&:= (app $succ:c $n) (Lam* (list $s $f) (Ap $f $n)))))
      "注意, 这里" $succ:c "的定义中的" $n "是" (Em "一个lambda项") ".")
   (P "遵循这一原则, 我们可以定义一个编码函数, 其将一个数的编码定义为一个lambda项:"
      (MB (Defs
           (list (Enc $0) $= $zero)
           (list (Enc (Ap $S:c $n)) $= (app $succ:c (Enc $n)))))
      "让我们写下几个数:"
      (MB (Defs
           (list (Enc $0) $= (&= $zero (Lam* (list $s $f) $s)))
           (list (Enc $1) $= (&= (app $succ:c $zero)
                                 (Lam* (list $s $f) (Ap $f (@ (Lam* (list $s $f) $s))))))
           (list (Enc $2) $= (&= (app $succ:c (app $succ:c $zero))
                                 (Lam* (list $s $f)
                                       (Ap $f (@ (Lam* (list $s $f)
                                                       (Ap $f (@ (Lam* (list $s $f) $s))))))))))))
   (P "我们可以使用这种称为Scott编码的表示来对自然数进行计算. 也就是说, 因为我们可以" (Em "根据定义")
      "对数进行情况分析, 所以我们可以区分它们, 并依据情况计算出不同的结果. 例如, 函数"
      (&= $pred (Lam $n (Ap $n $zero $I))) "计算一个Scott编码的自然数的前驱.")
   ((Exercise* #:id "ex-6")
    "在Scott编码的自然数上定义一个函数, 其对于" $0 "返回恒等函数, 而对于其他每个数都发散.")
   ((Exercise* #:id "ex-7")
    (B "[布尔和序对的Scott编码] ") "与数类似, 所有的一阶归纳数据类型 (例如序对和列表) 都存在Scott编码. "
    "这些编码允许我们在无类型lambda演算中使用结构化数据. 为布尔和序对定义一种Scott编码."
    (P "说服你自己: 对于你的编码和封闭值" (&cm $v_1 $v_2) ", 以下性质成立:"
       (Ul (Li (&sred* (Ap (Tt "True") $v_1 $v_2) $v_1))
           (Li (&sred* (Ap (Tt "False") $v_1 $v_2) $v_2))
           (Li (&sred* (Ap (Tt "Fst") (@ (Ap (Tt "Pair") $v_1 $v_2))) $v_1))
           (Li (&sred* (Ap (Tt "Snd") (@ (Ap (Tt "Pair") $v_1 $v_2))) $v_2)))))
   (P "如果我们想要在我们的数上定义稍微更有趣一些的函数, 例如加法" (Ap $add $n $m)
      ", 我们就会遇到一个问题. 加法的朴素定义会是:"
      (MB (&:= $add (Lam* (list $n $m) (Ap $n $m (@ (Lam $n^ (Ap $Succ (@ (Ap $add $n^ $m)))))))))
      "其中" (&:= $Succ (Lam* (list $n $s $f) (Ap $f $n))) ". 不幸的是, 这个定义是有问题的! 我们想要定义的项"
      $add "出现在其自身定义的右侧. 为了解决这个问题, 我们现在将开发一种向无类型lambda演算添加递归的机制.")
   (P (RI "递归") "为了支持递归, 我们定义一个递归算子" $fix " (有时称为不动点组合子或者" $Y "组合子). "
      $fix "的想法是, 给定我们想要定义的递归函数的一个模板" (Lam* (list $f $x) $e) " (其中" $f "可以在" $e
      "中用来进行递归调用), 表达式" (Ap $fix (@ (Lam* (list $f $x) $e)) $v) "归约到"
      (Subst (Subst $e (Ap $fix (@ (Lam* (list $f $x) $e))) $f) $v $x)
      ", 也就是说, 它将" $x "替换为参数, 而将" $f "替换为递归函数. 更确切地说, 我们所期望的" $fix "的归约行为是"
      (MB (&sred* (Ap $fix (@ (Lam* (list $f $x) $e)) $v)
                  (Subst (Subst $e (Ap $fix (@ (Lam* (list $f $x) $e))) $f) $v $x))))
   (P "我们将在下面定义" $fix ". 在此之前, 让我们探索一下如何用" $fix "来定义像" $add "这样的递归函数. 我们将"
      $add "定义为"
      (MB (&:= $add
               (Ap $fix (@ (Lam* (list $a $n)
                                 (Lam $m (Ap $n $m (@ (Lam $n^ (Ap $Succ (@ (Ap $a $n^ $m)))))))))))
          ".")
      "根据这个定义, 我们有:"
      (MB (Defs
           (list (Ap $add $n $m) $sred*
                 (Ap (@ (Lam $m (Ap $n $m (@ (Lam $n^ (Ap $Succ (@ (Ap $add $n^ $m)))))))) $m))
           (list $ $sred
                 (Ap $n $m (@ (Lam $n^ (Ap $Succ (@ (Ap $add $n^ $m)))))))))
      "正如所愿. 事实上, 我们可以证明" $add "具有所期望的计算行为:")
   ((Lemma* #:id "e-3")
    (&sred* (Ap $add (@ (Enc $n)) (@ (Enc $m))) (Enc (&+ $n $m))) ".")
   (P "为了定义" $fix ", 我们将对模板进行抽象, 并假定其是某个抽象的值" $F ". 也就是说, 我们将定义算子" $fix
      "使得" (&sred* (Ap $fix $F $v) (Ap $F (@ (Ap $fix $F)) $v)) ". 如果" $F "是形式为"
      (Lam* (list $f $x) $e) "的模板, 那么" (Ap $F (@ (Ap $fix $F)) $v) "再经过两步归约到"
      (Subst (Subst $e (Ap $fix (@ (Lam* (list $f $x) $e))) $f) $v $x) ".")
   (P (Ap $fix $F) "的定义 (其中" $fix "以" $F "为参数) 由两部分构成:"
      (MB (Defs
           (list (Ap $fix $F) $:= (Lam $x (Ap $fix^ $fix^ $F $x)))
           (list $fix^ $:= (Lam* (list $f $F) (Ap $F (@ (Lam $x (Ap $f $f $F $x))))))))
      "这里的想法是用一个项" $fix^ "来定义" $fix ", 而" $fix^ "依赖于自应用 (就像" $Omega:n
      "那样) 来实现递归. 更具体地说, 我们向" $fix^ "提供其自身, 模板" $F ", 以及函数参数" $x ". 在"
      $fix^ "的定义中, 我们得到作为" $f "的" $fix^ "以及模板" $F ". 代表" $x
      "的参数被省略了, 以得到正确的归约行为 (我们将在下面看到). 给定这些参数, 我们想要将模板" $F "应用于"
      (Ap $fix $F) ". 在" $fix^ "的作用域中, 这意味着我们将" $F "应用于项" (Lam $x (Ap $f $f $F $x)) ".")
   (P "根据这个定义, " (Ap $fix $F) "具有正确的归约行为:"
      (MB (Defs
           (list (Ap $fix $F $v) $= (Ap (@ (Lam $x (Ap $fix^ $fix^ $F $x))) $v))
           (list $ $sred (Ap $fix^ $fix^ $F $v))
           (list $ $sred (Ap (@ (Lam $F (Ap $F (@ (Lam $x (Ap $fix^ $fix^ $F $x)))))) $F $v))
           (list $ $sred (Ap $F (@ (Lam $x (Ap $fix^ $fix^ $F $x))) $v))
           (list $ $= (Ap $F (@ (Ap $fix $F)) $v)))))
   (P "有了一阶归纳数据类型和递归, 我们就可以定义基本的算术运算 (例如加法, 乘法), 并构筑更大的程序. 事实上, "
      "我们现在已经见过了证明无类型lambda演算是Turing完备的所需的全部基本构件 (我们不会在本课程中进行这一证明).")
   (H3. "定型" #:id "sec-1.3")
   (P "现在我们用一个" (Em "类型系统") "来扩展我们的语言. 我们区分包含类型信息的" (Em "源项")
      "和我们在前几节中所使用的" (Em "运行时项") "."
      (MB (Gram (list "类型" (&cm $A $B) (Alt $int $A->B))
                (list "源项" $E (Alt $x (LamT $x $A $E) (Ap $E_1 $E_2) (&+ $E_1 $E_2) $n:n)))))
   (P (Em "变量上下文") " (" (&: Γ (&fin (Mtext "Variables") (Mtext "Types")))
      ") 是一个跟踪变量类型的有限映射. 例如, " (&= (Look Γ $x) $A) "意味着变量" $x "具有类型" $A ".")
   (JHead "Church风格的定型" (GTy Γ $E $A))
   (P "源项上的定型相当于" (Em "检查") "一个源项是否得到了恰当的标注."
      (Rules
       (Rule "var" (&= (Look Γ $x) $A) (GTy Γ $x $A))
       (Rule "lam" (GTy $Gx:A $E $B) (GTy Γ (LamT $x $A $E) $A->B))
       (Rule "app" (GTy Γ $E_1 $A->B) (GTy Γ $E_2 $A) (GTy Γ (Ap $E_1 $E_2) $B))
       (Rule "plus" (GTy Γ $E_1 $int) (GTy Γ $E_2 $int) (GTy Γ (&+ $E_1 $E_2) $int))
       (Rule "int" (GTy Γ $n:n $int))))
   (JHead "Curry风格的定型" (GTy Γ $e $A))
   (P "运行时项上的定型相当于为一个项" (Em "指派") "一个类型 (如果可能的话)."
      (Rules
       (Rule "var" (&= (Look Γ $x) $A) (GTy Γ $x $A))
       (Rule "lam" (GTy $Gx:A $e $B) (GTy Γ $lamxe $A->B))
       (Rule "app" (GTy Γ $e_1 $A->B) (GTy Γ $e_2 $A) (GTy Γ $e1e2 $B))
       (Rule "plus" (GTy Γ $e_1 $int) (GTy Γ $e_2 $int) (GTy Γ $e1+e2 $int))
       (Rule "int" (GTy Γ $n:n $int))))
   ((Exercise* #:id "ex-8")
    (B "[定型的唯一性] ") "证明Church定型是唯一的: 如果" (GTy Γ $E $A) "且" (GTy Γ $E $B)
    ", 那么" (&= $A $B) ". 对于Curry定型而言, 同样的结论成立吗? 证明它或者给出一个反例.")
   (P "对于我们的语言, Church风格的定型和Curry风格的定型之间的联系可以借助于一个类型擦除函数轻易地陈述出来. "
      $Erase "接受源项, 并通过擦除lambda抽象中的类型标注将其转换为运行时项.")
   (JHead "类型擦除" (Er $d*))
   (MB (Defs
        (list (Er $x) $:= $x)
        (list (Er (LamT $x $A $E)) $:= (Lam $x (Er $E)))
        (list (Er (Ap $E_1 $E_2)) $:= (Ap (Er $E_1) (Er $E_2)))
        (list (Er (&+ $E_1 $E_2)) $:= (&+ (Er $E_1) (Er $E_2)))
        (list (Er $n:n) $:= $n:n)))
   ((Lemma* #:id "e-4")
    (B "[擦除] ") "如果" (Ty $E $A) ", 那么" (Ty (Er $E) $A) ".")
   ((Exercise* #:id "ex-9") "证明擦除引理.")
   (JHead "类型推断" (Inf Γ $E))
   (P "简单类型" $lambda "演算中的源项包含了足够的定型信息, 使得我们可以自动推断它们的类型."
      (MB (Defs
           (list (Inf Γ $x) $= (Look Γ $x))
           (list (Inf Γ $n:n) $= (Some $int))
           (list (Inf Γ (@ (LamT $x $A $E))) $= (Some (@ $A->B))
                 (Side "如果" (&= (Inf (@ $Gx:A) $E) (Some $B))))
           (list (Inf Γ (@ (LamT $x $A $E))) $= $None
                 (Side "如果" (&= (Inf (@ $Gx:A) $E) $None)))
           (list (Inf Γ (@ (Ap $E_1 $E_2))) $= (Some $B)
                 (Side "如果" (&= (Inf Γ $E_1) (Some (@ $A->B)))))
           (list $ $ $ (Side "且" (&= (Inf Γ $E_2) (Some $A))))
           (list (Inf Γ (@ (Ap $E_1 $E_2))) $= $None (Side "否则"))
           (list (Inf Γ (@ (&+ $E_1 $E_2))) $= (Some $int)
                 (Side "如果" (&= (Inf Γ $E_1) (Some $int))))
           (list $ $ $ (Side "且" (&= (Inf Γ $E_2) (Some $int))))
           (list (Inf Γ (@ (&+ $E_1 $E_2))) $= $None (Side "否则")))))
   ((Exercise* #:id "ex-10")
    "证明函数" $infer "是正确的, 即以下对应成立:"
    (MB (split8 (&= (Inf Γ $E) (Some $A)) $iff:t (GTy Γ $E $A))))
   (H3. "类型安全性" #:id "sec-1.4")
   (P "现在我们转向用来证明类型系统有用的传统性质: " (Em "类型安全性") ".")
   ((Statement* #:id "e-5")
    (B "[类型安全性] ") "如果" (Ty $e $A) "且" (&~>* $e $e^) ", 那么" $e^ "是可进展的.")
   (P "这里我们称以下的项为可进展的:")
   ((Definition* #:id "e-6")
    (B "[可进展的项] ") "一个 (运行时) 项" $e "是" (Em "可进展的") ", 如果它是一个值, 或者存在" $e^
    "使得" (&~> $e $e^) ".")
   (P "为了证明类型安全性, 我们首先需要证明一系列关于我们的类型系统的中间结果.")
   ((Lemma* #:id "e-7")
    (B "[Curry风格定型的弱化] ") "如果" (GTy Γ_1 $e $A) "且" (&sube Γ_1 Γ_2) ", 那么" (GTy Γ_2 $e $A) ".")
   ((proof) "对于任意的" Γ_2 ", 通过对于" (GTy Γ_1 $e $A) "进行归纳.")
   ((Lemma* #:id "e-8")
    (B "[代换之下定型的保持] ") "如果" (GTy $Gx:A $e $B) "且" (Ty $e^ $A) ", 那么" (GTy Γ (sb $e) $B) ".")
   ((proof) "对于任意的" $B "和" Γ ", 通过对于" $e "进行归纳.")
   ((Lemma* #:id "e-9")
    (B "[典范形式] ") "如果" (Ty $v $A) ", 那么:"
    (Ul (Li "如果" (&= $A $int) ", 那么对于某个" $n "有" (&= $v $n:n) ";")
        (Li "如果对于某些" (&cm $A_1 $A_2) "有" (&= $A (&-> $A_1 $A_2)) ", 那么对于某些" (&cm $x $e) "有"
            (&= $v $lamxe) ".")))
   ((proof) "根据反演.")
   ((Theorem* #:id "e-10")
    (B "[进展] ") "如果" (Ty $e $A) ", 那么" $e "是可进展的.")
   (sketch
    "通过对于" (Ty $e $A) "进行归纳. 我们讨论应用的情况. 令" (Ty $e_1 (&-> $B $A)) "且" (Ty $e_2 $B)
    ". 根据归纳, " $e_1 "和" $e_2 "都是可进展的. 我们区分三种情况:"
    (Abc
     (Li "令" $e_1 "和" $e_2 "都是值. 那么, 根据" (Ref "e-9") ", 对于某个" $x "和" $e "有" (&= $e_1 $lamxe)
         ". 因此, 根据" (RN "beta") ", 我们有" (&~> $e1e2 (Subst $e $e_2 $x)) ".")
     (Li "令" (&~> $e_1 $e_1^) "且" $e_2 "是一个值. 那么, 根据取" (&:= $K (@ (Ap $hole $e_2))) "的" (Ref "e-1")
         ", 有" (&~> $e1e2 (Ap $e_1^ $e_2)) ".")
     (Li "令" (&~> $e_2 $e_2^) ". 那么, 根据取" (&:= $K (@ (Ap $e_1 $hole))) "的" (Ref "e-1") ", 有"
         (&~> $e1e2 (Ap $e_1 $e_2^)) ".")))
   (P "为了完成类型安全性的证明, 我们还需要我们的类型系统的一个重要性质: 保持 (见" (Ref "e-14")
      "). 为了证明保持, 我们定义上下文定型" (CTy $K $A $B) "的概念, 它表达了当用一个类型为" $A
      "的表达式填充一个上下文时, 该上下文的类型是" $B ". 与许多其他的数学概念一样, 有两种定义上下文定型的方式: "
      "多年以来, Derek使用上下文定型的一种" (Em "内涵") "定义, 也就是一种带有类似于定型规则的归纳规则的定义, "
      "从这些规则可以推导出有效的上下文定型. 在下文中, 我们将使用Jules Jacobs的更为简洁的" (Em "外延")
      "定义, 其中我们将我们想要从上下文定型得到的性质直接当作定义.")
   (JHead "上下文定型" (CTy $K $A $B))
   (MB (&:= (@ (CTy $K $A $B))
            (∀ $e (&=> (Ty $e $A) (Ty (Plug $K $e) $B)))))
   ((Lemma* #:id "e-11")
    (B "[分解] ") "如果" (Ty (Plug $K $e) $A) ", 那么存在" $B "使得" (CTy $K $B $A) "且" (Ty $e $B) ".")
   ((proof) "通过对于" $K "进行归纳.")
   ((Lemma* #:id "e-12")
    (B "[复合] ") "如果" (CTy $K $B $A) "且" (Ty $e $B) ", 那么" (Ty (Plug $K $e) $A) ".")
   ((proof) "根据定义. 对于上下文定型的内涵定义而言, 这会是一个归纳.")
   ((Lemma* #:id "e-13")
    (B "[基本保持] ") "如果" (Ty $e $A) "且" (&~>b $e $e^) ", 那么" (Ty $e^ $A) ".")
   ((proof)
    "对于" (&~>b $e $e^) "进行情况分析:"
    (P (Case "1:") (RN "beta") ", " (&= $e (Ap (@ (Lam $x $e_1)) $v)) "且" (&= $e^ (Subst $e_1 $v $x))
       ". 剩下要证明" (Ty (Subst $e_1 $v $x) $A) ". 根据对于" (Ty $e $A) "的反演, 对于某个" $A_0 "我们有"
       (Ty (Lam $x $e_1) (&-> $A_0 $A)) "且" (Ty $v $A_0) ". 根据对于" (Ty (Lam $x $e_1) (&-> $A_0 $A))
       "的反演, 我们有" (GTy (&: $x $A_0) $e_1 $A) ". 根据" (Ref "e-8") ", 我们有"
       (Ty (Subst $e_1 $v $x) $A) ".")
    (P (Case "2:") (RN "plus") ", " (&= $e (&+ $n:n $m:n)) "且" (&= $e^ $n+m:n) ". 根据对于"
       (Ty $e $A) "的反演, 我们有" (&= $A $int) ". 我们根据" (RN "int") "确立" (Ty $n+m:n $int) "."))
   ((Theorem* #:id "e-14")
    (B "[保持] ") "如果" (Ty $e $A) "且" (&~> $e $e^) ", 那么" (Ty $e^ $A) ".")
   ((proof)
    "对于" (&~> $e $e^) "进行反演以得到" (&cm $K $e_1 $e_1^) "使得" (&= $e (Plug $K $e_1)) ", "
    (&= $e^ (Plug $K $e_1^)) "且" (&~>b $e_1 $e_1^) "." (Br)
    "根据" (Ref "e-11") ", 存在" $B "使得" (CTy $K $B $A) "且" (Ty $e_1 $B) "." (Br)
    "根据" (Ref "e-13") ", 由" (Ty $e_1 $B) "和" (&~>b $e_1 $e_1^) ", 我们有" (Ty $e_1^ $B) "." (Br)
    "根据" (Ref "e-12") ", 由" (Ty $e_1^ $B) "和" (CTy $K $B $A) ", 我们有" (Ty (Plug $K $e_1^) $A)
    ", 于是我们就完成了证明.")
   ((Corollary* #:id "e-15")
    (B "[类型安全性] ") "如果" (Ty $e $A) "且" (&~>* $e $e^) ", 那么" $e^ "是可进展的.")
   ((Exercise* #:id "ex-11")
    "我们称一个表达式" $e "是" (Em "安全的") ", 如果对于任意满足" (&~>* $e $e^) "的表达式" $e^ ", " $e^
    "都是可进展的. 如果" $e "是封闭且良类型的, 那么根据类型安全性我们知道" $e
    "必然是安全的. 存在安全但" (Em "并非") "良类型的封闭表达式吗? 换言之, 是否存在一个封闭的表达式" $e
    ", 它是安全的, 但是不存在类型" $A "使得" (Ty $e $A)
    "? 如果存在这样的表达式, 那么给出一个例子, 否则证明它们不存在.")
   ((Exercise* #:id "ex-12")
    (B "[积与和] ") "从逻辑学中, 你知道联结词合取 (" $conj ") 和析取 (" $disj
    "). 编程中与之对应的构造是" (Em "积") "与" (Em "和") ". 下面我们将扩展我们的lambda演算以支持积与和. "
    "让我们从扩展语言的句法和类型系统开始:"
    (MB (Gram
         (list "类型" (&cm $A $B) (Alt $..h (&c* $A $B) (&+ $A $B)))
         (list "源项" $E (Alt $..h (Pair $E_1 $E_2) (Proj $1 $E) (Proj $2 $E)))
         (list "" $ $\| (Alt (Ap (_^ $inj:k $1 (&+ $A $B)) $E) (Ap (_^ $inj:k $2 (&+ $A $B)) $E)
                             (@ (CaseOf $E_0 $E_1 $E_2))))
         (list "运行时项" $e (Alt $..h (Pair $e_1 $e_2) (Proj $1 $e) (Proj $2 $e)))
         (list "" $ $\| (Alt (Inj $1 $e) (Inj $2 $e) (@ (CaseOf $e_0 $e_1 $e_2))))
         (list "(运行时)值" $v (Alt $..h (Pair $v_1 $v_2) (Inj $1 $v) (Inj $2 $v)))))
    (P "积与和的结构操作语义由以下规则给出:"
       (Rules
        $..h
        (Rule "prod-struct-l" (&sred $e_1 $e_1^) (&sred (Pair $e_1 $v_2) (Pair $e_1^ $v_2)))
        (Rule "prod-struct-r" (&sred $e_2 $e_2^) (&sred (Pair $e_1 $e_2) (Pair $e_1 $e_2^)))
        (Rule "proj-struct" (&sred $e $e^) (&sred (Proj $i $e) (Proj $i $e^)))
        (Rule "proj" (&sred (Proj $i (Pair $v_1 $v_2)) $v_i))
        (Rule "inj-struct" (&sred $e $e^) (&sred (Inj $i $e) (Inj $i $e^)))
        (Rule "case-struct" (&sred $e_0 $e_0^) (&sred (CaseOf $e_0 $e_1 $e_2) (CaseOf $e_0^ $e_1 $e_2)))
        (Rule "case-inj" (&sred (CaseOf (Inj $i $v) $e_1 $e_2) (Ap $e_i $v))))
       "而其定型规则如下:"
       (Rules
        $..h
        (Rule "prod" (GTy Γ $E_1 $A) (GTy Γ $E_2 $B) (GTy Γ (Pair $E_1 $E_2) (&c* $A $B)))
        (Rule "proj" (GTy Γ $E (&c* $A_1 $A_2)) (GTy Γ (Proj $i $E) $A_i))
        (Rule "inj" (GTy Γ $E $A_i) (GTy Γ (InjT $i $E) (&+ $A_1 $A_2)))
        (Rule "case" (GTy Γ $E_0 (&+ $B $C)) (GTy Γ $E_1 (&-> $B $A)) (GTy Γ $E_2 (&-> $C $A))
              (GTy Γ (CaseOf $E_0 $E_1 $E_2) $A)))
       "为了方便, 我们可以定义一点句法糖:"
       (MB (&:= (split2 $match:k $e_0 $with:k (Bind (Inj $1 $x_1) $e_1) $\| (Bind (Inj $2 $x_2) $e_2) $end:k)
                (CaseOf $e_0 (@ (Lam $x_1 $e_1)) (@ (Lam $x_2 $e_2))))))
    (P "在本练习中, 你将针对积与和扩展" (Em "上下文") "操作语义和类型安全性证明."
       (Abc
        (Li "扩展运行时项的定型规则 (Curry风格).")
        (Li "扩展典范形式引理的陈述.")
        (Li "扩展求值上下文" $K "的定义.")
        (Li "扩展上下文填充" (Plug $K $e) "的定义.")
        (Li "扩展基本归约" $~>b "的定义.")
        (Li "扩展大步语义的定义.")
        (Li "针对新的情况扩展进展的证明.")
        (Li "针对新的情况扩展复合与分解的证明.")
        (Li "扩展基本保持的证明. 注意我们只需要扩展基本保持的证明: 保持自身的证明没有变化."))
       "注意旧的情况的证明没有变化."))
   ((Exercise* #:id "ex-13")
    (B "[二元运算符] ") "我们的简单演算只有一个运算符: 二元加法. 在本练习中, 我们将添加额外的二元运算符: 乘法"
    $c* "以及减法" $- "."
    (P "事实证明, 二元运算符的操作语义和定型规则都遵循非常相似的模式. 因此, 建立一点共用的机制会很有用. "
       "我们将二元运算符定义如下, 并用一个适用于所有二元运算符的共同表达式来调整我们语言的表达式:"
       (MB (Gram
            (list "二元运算符" (&: $o $O) (Alt $+ $c* $-))
            (list "运行时项" $e (Alt $..h $n:n (Bop $e_1 $o $e_2)))))
       "我们可以为上下文语义定义一条共同的规则, 其中我们有一个对二元运算符求值的函数 "
       "(返回一个option, 以应对运算符不适用于两个运算对象的情况), 我们将" $bin_eval "的定义留给你."
       (Rules (Rule "binop" (&= (Ap $bin_eval $v_1 $v_2) (app $Some $v)) (&~>b (Bop $v_1 $o $v_2) $v))))
    (P "对于扩展定型规则以及进展和保持的证明而言, 建立某种共用的结构同样是值得的. 我们为二元运算符定义一个单独的定型判断, "
       "并使其足够一般, 以便将来用非整数的二元运算符来扩展它 (例如布尔上的二元运算符):"
       (Rules
        (Rule "plus" (: (&sc $int $int) $vdash:binop (&: $+ $int)))
        (Rule "mul" (: (&sc $int $int) $vdash:binop (&: $c* $int)))
        $..h)
       "那么, 我们只需要一条针对二元运算符的定型规则:"
       (Rules
        (Rule "binop" (GTy Γ $E_1 $A_1) (GTy Γ $E_2 $A_2) (: (&sc $A_1 $A_2) $vdash:binop (&: $o $A))
              (GTy Γ (Bop $E_1 $o $E_2) $A))))
    (P "你的任务是遵循以上所勾勒的步骤来补全剩余的细节. 具体来说, 为每个练习执行以下步骤:"
       (Abc
        (Li "扩展基本归约" $~>b "的定义. 为此, 补全" $bin_eval "的定义.")
        (Li "扩展求值上下文" $K "的定义.")
        (Li "扩展上下文填充" (Plug $K $e) "和上下文复合" (&compose $K_1 $K_2) "的定义.")
        (Li "扩展运行时项的定型规则 (Curry风格), 并定义新的定型判断" $vdash:binop ".")
        (Li "扩展典范形式引理的陈述.")
        (Li "扩展代换引理 (代换之下定型的保持) 的陈述.")
        (Li "针对新的情况扩展进展的证明.")
        (Li "扩展基本保持的证明. 注意我们只需要扩展基本保持的证明: 保持自身的证明没有变化.")
        (Li "扩展大步语义的定义."))
       "你会注意到语言现有构造的证明没有变化."))
   (H3. "终止性" #:id "sec-1.5")
   (P "在本节中, 我们想要证明每个良类型的项最终都会归约到一个值.")
   ((Statement* #:id "e-16")
    (B "[终止性] ") "如果" (Ty $e $A) ", 那么存在" $v "使得" (&~>* $e $v) ".")
   (P "我们定义" (Q "语义上良好") "的表达式和值的概念.")
   (JHead "值关系" (VV $A))
   (MB (Defs
        (list (VV $int) $:= (setI $n:n (&in $n $ZZ)))
        (list (VV $A->B) $:=
              (setI $lamxe (∀ $v (&=> (&in $v (VV $A)) (&in (Subst $e $v $x) (EE $B))))))))
   (JHead "表达式关系" (EE $A))
   (MB (&:= (EE $A) (setI $e (∃ $v (&conj (&down $e $v) (&in $v (VV $A)))))) ".")
   (JHead "上下文关系" (GG Γ))
   (MB (&:= (GG Γ) (setI $gamma (&conj (&= (Dom $gamma) (Dom Γ))
                                       (∀ (&= (Look Γ $x) $A) (&in (g $x) (VV $A))))))
       ".")
   (P "在上文中, 我们已经讨论过对单个变量的代换. 对于语义定型的定义, 我们需要" (Em "并行代换")
      ": 即用来自一个映射" $gamma "的值代换多个自由变量的动作.")
   (JHead "代换" (g $e))
   (MB (Defs
        (list (g $x) $:= (Choice0 ($v (Txt "如果&nbsp;" (&= (g $x) $v))) ($x (Txt "否则"))))
        (list (g $n:n) $:= $n:n)
        (list (g $lamxe) $:= (Lam $x (Ap (@ $gx:bot) $e)))
        (list (g $e1e2) $:= (Ap (g $e_1) (g $e_2)))
        (list (g $e1+e2) $:= (&+ (g $e_1) (g $e_2)))))
   (P "现在我们可以定义一个" (Em "语义定型判断") ".")
   (JHead "语义定型" (Tys Γ $e $A))
   (MB (&:= (@ (Tys Γ $e $A)) (∀ (&in $gamma (GG Γ)) (&in (g $e) (EE $A)))) ".")
   ((Lemma* #:id "e-17")
    (B "[值包含] ") "如果" (&in $e (VV $A)) ", 那么" (&in $e (EE $A)) ".")
   ((Theorem* #:id "e-18")
    (B "[语义可靠性] ") "如果" (GTy Γ $e $A) ", 那么" (Tys Γ $e $A) ".")
   ((proof)
    "通过对于" (GTy Γ $e $A) "进行归纳, 然后使用语义定型的" (Em "相容性") "引理 (见" (Ref "e-19") ", "
    (Ref "e-20") "和" (Ref "e-21") "). 相容性引理是说我们可以对于语义定型推导出句法定型的规则. 如此一来, 语义定型就与句法定型是"
    (Em "相容的") ". 在这些语义可靠性证明中, 对于每条句法规则, 归纳假设给予我们该规则的语义前提. "
    "于是, 我们只需要应用相应的相容性引理来完成这一情况."
    (P "针对" (RN "var") ", " (RN "lam") "和" (RN "app") "的相容性引理分别是" (Ref "e-19") ", "
       (Ref "e-20") "和" (Ref "e-21") ". 我们省略了针对" (RN "int") "和" (RN "plus") "的相容性引理."))
   ((Lemma* #:id "e-19")
    (B "[与" (RN "var") "的相容性] ") "如果" (&= (Look Γ $x) $A) ", 那么" (Tys Γ $x $A) ".")
   ((proof)
    (Outline
     $G0
     (G (&= (Look Γ $x) $A) (Tys Γ $x $A))
     (G (Span "设" (&in $gamma (GG Γ))) (&in (g $x) (EE $A)))
     (G (&in (g $x) (VV $A)) "")
     (N "我们根据值包含 (" (Ref "e-17") ") 得出结论.")))
   ((Lemma* #:id "e-20")
    (B "[与" (RN "lam") "的相容性] ") "如果" (Tys $Gx:A $e $B) ", 那么" (Tys Γ $lamxe $A->B) ".")
   ((proof)
    (Outline
     $G0
     (G (Tys $Gx:A $e $B) (Tys Γ $lamxe $A->B))
     (G (Span "设" (&in $gamma (GG Γ))) (&in (g $lamxe) (EE $A->B)))
     (G "" (&in (Lam $x (app (@ $gx:bot) $e)) (EE $A->B)))
     (G "" (Span "根据" (Ref "e-17") ", 需证" (&in (Lam $x (app (@ $gx:bot) $e)) (VV $A->B))))
     (G (Span "设" (&in $v (VV $A)))
        (&in (Subst (@ (Ap (@ $gx:bot) $e)) $v $x) (EE $B)))
     (N "令" (&:= $gamma^ $gx:v) ", 于是"
        (MB (Defs
             (list (app $gamma^ $e) $= (app $gx:v $e))
             (list $ $= (app (Upd $gx:bot $x $v) $e))
             (list $ $= (Subst (@ (app $gx:bot $e)) $v $x)))))
     (G "" (&in (app $gamma^ $e) (EE $B)))
     (N "由" (&in $gamma (GG Γ)) "和" (&in $v (VV $A)) ", 有" (&in $gamma^ (GG (&cm Γ (&: $x $A)))) ".")
     (N "使用假设" (Tys $Gx:A $e $B) ", 我们就完成了证明.")))
   ((Lemma* #:id "e-21")
    (B "[与" (RN "app") "的相容性] ") "如果" (Tys Γ $e_1 $A->B) "且" (Tys Γ $e_2 $A) ", 那么"
    (Tys Γ $e1e2 $B) ".")
   ((proof)
    (Outline
     $G0
     (G (Ls (Tys Γ $e_1 $A->B) (Tys Γ $e_2 $A)) (Tys Γ $e1e2 $B))
     (G (Span "设" (&in $gamma (GG Γ))) (&in (g $e1e2) (EE $B)))
     (G "" (&in (Ap (g $e_1) (g $e_2)) (EE $B)))
     (N "由假设, 存在" (&cm $x $e $v_2) "使得" (&in (&down (g $e_1) $lamxe) (VV $A->B)) "且"
        (&in (&down (g $e_2) $v_2) (VV $A)) ".")
     (N "于是" (&in (Subst $e $v_2 $x) (EE $B)) ",")
     (N (∃ $v (&in (&down (Subst $e $v_2 $x) $v) (VV $B))) ".")
     (N "根据" (RN "app") ", " (&in (&down (Ap (g $e_1) (g $e_2)) $v) (VV $B)) ", 于是我们就完成了证明.")))
   ((Exercise* #:id "ex-14")
    "在值关系中, 我们将" (Q "良好") "的函数值的集合定义为:"
    (MB (&:= (VV $A->B)
             (setI $lamxe (∀ $v (&=> (&in $v (VV $A)) (&in (Subst $e $v $x) (EE $B))))))
        ".")
    "如果我们转而将该集合定义为:"
    (MB (&:= (VV $A->B)
             (setI $v (∀ $v^ (&=> (&in $v^ (VV $A)) (&in (Ap $v $v^) (EE $B))))))
        ",")
    "那么语义可靠性的证明仍然行得通吗? {原注: 回忆一下, 语义可靠性是这样的性质: 封闭的, 句法上良类型的程序也是语义上良类型的.}")
   ((Corollary* #:id "e-22")
    (B "[终止性] ") "如果" (GTy $empty $e $A) ", 那么存在" $v "使得" (&down $e $v) ".")
   ((proof)
    "根据" (Ref "e-18") ", 我们有" (Tys $empty $e $A) ". 取" $gamma "为恒等, 其显然在" (GG $empty)
    "之中. 因此" (&in $e (EE $A)) ". 那么根据定义, " (∃ $v (&down $e $v)) ".")
   ((Exercise* #:id "ex-15")
    "扩展终止性证明以涵盖积与和, 这需要扩展语义可靠性的证明.")
   ((Exercise* #:id "ex-16")
    (B "[按名调用的终止性] ") "回忆一下按名调用的小步语义" (&sred:cbn $e $e^) ". 相应的大步语义定义为:"
    (Rules
     (Rule #f (&down:cbn $n:n $n:n))
     (Rule #f (&down:cbn $lamxe $lamxe))
     (Rule #f (&down:cbn $e_1 $n:n) (&down:cbn $e_2 $m:n) (&down:cbn $e1+e2 $n+m:n))
     (Rule #f (&down:cbn $e_1 $lamxe) (&down:cbn (Subst $e $e_2 $x) $v) (&down:cbn $e1e2 $v)))
    (P "为了证明表达式在按名调用的求值之下终止, 我们可以建立一个与针对按值调用求值的逻辑关系类似的逻辑关系:"
       (MB (Defs
            (list (VV $int) $:= (setI $n:n (&in $n $ZZ)))
            (list (VV $A->B) $:=
                  (setI $lamxe (∀ $e^ (&=> (&in $e^ (EE $A)) (&in (sb $e) (EE $B))))))
            (list (EE $A) $:=
                  (setI $e (∃ $v (&conj (: $e (Mtext "&nbsp;封闭")) (&down:cbn $e $v) (&in $v (VV $A))))))
            (list (GG $empty) $:= (setI $gamma (&= $gamma $empty)))
            (list (GG (&cm Γ (&: $x $A))) $:=
                  (setI (Upd $gamma $x $e) (&conj (&in $gamma (GG Γ)) (&in $e (EE $A)))))
            (list (@ (Tys Γ $e $A)) $:= (∀ (&in $gamma (GG Γ)) (&in (g $e) (EE $A)))))))
    (P "注意我们显式地要求" (Q "良好") "的表达式是封闭的. 此外, 语义定型上下文现在可以包含表达式, 而不仅仅是值. "
       "这两者都是语义可靠性证明行得通所需要的.")
    (P "证明所有良类型的封闭项在按名调用的求值之下都终止, 也就是说, 证明如果" (Ty $e $A) ", 那么对于某个" $v
       "有" (&down:cbn $e $v) "."))))
