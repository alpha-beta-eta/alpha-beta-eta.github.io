#lang racket
(provide thunk:shift_reset_tutorial.html)
(require SMathML)
(define-syntax-rule (define-code* (id str) ...)
  (begin
    (define id (Code str))
    ...))
(define-code*
  (:shift "shift")
  (:reset "reset")
  (:call/cc "call/cc")
  (:shift/reset "shift/reset")
  (:control/prompt "control/prompt")
  (:cupto/prompt "cupto/prompt")
  (:fun "fun")
  (:k "k")
  (:f "f")
  (:x "x")
  (:n "n")
  (:t "t")
  (:a "a")
  (:b "b")
  (:p "p")
  (:q "q")
  (:int "int")
  (:bool "bool")
  (:string "string")
  (:unit "unit")
  (:true "true")
  (:false "false")
  (:times "times")
  (:walk "walk")
  (:yield "yield")
  (:Next "Next")
  (:Done "Done")
  (:start "start")
  (:tree "tree")
  (:tree1 "tree1")
  (:tree_t "tree_t")
  (:loop "loop")
  (:print_nodes "print_nodes")
  (:same_fringe "same_fringe")
  (:printf "printf")
  (:string_of_int "string_of_int")
  (:get "get")
  (:put "put")
  (:state "state")
  (:thunk "thunk")
  (:either "either")
  (:choice "choice")
  (:App "App")
  (:Lam "Lam")
  (:a_normal "a_normal")
  (:id_term^ "id_term'")
  (:unit-arg "()")
  (:=> "=>"))
(define (:M . pre) (apply Code (append pre (list (I "M") ")"))))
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
  (apply Span
         (append (list "[")
                 (apply append (add-between (map (lambda (x) (list (link x))) x*) (list ", ")))
                 (list "]"))))
(define (Bib . bib*)
  (apply Ol
         (for/list ((bib (in-list bib*))
                    (i (in-naturals 1)))
           (keyword-apply Li '(#:attr*) `(((id ,(format "ref~a" i)))) bib))))
(define (Tab #:attr* [attr* '()] align . row*)
  (keyword-apply
   Mtable '(#:attr*) `(((columnalign ,align) . ,attr*))
   (map (lambda (row) (apply Mtr (map Mtd row))) row*)))
(define (Tt s) (Mi s #:attr* '((mathvariant "monospace"))))
(define (Sf s) (Mi s #:attr* '((mathvariant "sans-serif"))))
(define $ast (Mo "&lowast;"))
(define $~> (Mo "&rarrw;"))
(define $slash (Mo "/"))
(define $sc (Mo "&succ;"))
(define $vdash_p (_ $vdash $p))
(define (Tt-op s) (Mo s #:attr* '((mathvariant "monospace"))))
(define $->:tt (Tt-op "-&gt;"))
(define $=>:tt (Tt-op "=&gt;"))
(define $/:tt (Tt-op "/"))
(define-infix*
  (&ast $ast)
  (&~> $~>)
  (&slash $slash)
  (&sc $sc)
  (&vdash $vdash)
  (&vdash_p $vdash_p)
  (&->:tt $->:tt)
  (&=>:tt $=>:tt)
  (&/:tt $/:tt))
(define $10 (Mn "10"))
(define $12 (Mn "12"))
(define $13 (Mn "13"))
(define $30 (Mn "30"))
(define $hole (bra0 (Mo "&sdot;")))
(define $hole0 (: $lb0 $rb0))
(define (Cur x) (bra0 x))
(define split1 (&split 0.5))
(define split2 (&split 1))
(define split6 (&split 6))
(define (Ap f . x*) (apply split1 f x*))
(define (Lam x M) (: $lambda x $. M))
(define $let (Sf "let"))
(define $in:sf (Sf "in"))
(define $Gen (Sf "Gen"))
(define (Let x M N) (split2 $let (&= x M) $in:sf N))
(define (Shift k M) (: $S:script k $. M))
(define (Plug F X) (: F (bra0 X)))
(define (Fn a al b be) (&-> (&slash a al) (&slash b be)))
(define (Fa t s) (: $forall t $. s))
(define (Jp G M T) (&vdash_p G (&: M T)))
(define (J G a M T b) (&vdash (&cm G a) (&cm (&: M T) b)))
(define (Rule name . j*)
  (split1 (apply &rule j*) (Mtext (format "(~a)" name))))
(define e:5*2 (&ast $5 $2))
(define e:3+10 (&+ $3 $10))
(define e:13-1 (&- $13 $1))
(define (e:3+_-1 x) (&- (&+ $3 x) $1))
(define $xz (Ap $x $z))
(define $yz (Ap $y $z))
(define (thunk:shift_reset_tutorial.html)
  (parameterize ([local-entry? #f]
                 [separate-class? #t])
  (TnTmPrelude
   #:title "shift与reset编程入门"
   #:css "styles.css"
   (H1. "shift与reset编程入门")
   (P "浅井健一 (Kenichi Asai), Oleg Kiselyov. 原文标题为"
      (Q "Introduction to Programming with Shift and Reset")
      ", 是CW 2011 (Continuation Workshop 2011) 的教程讲义, 日期为2011年9月23日.")
   (H2 "翻译术语对照")
   (set-attr*
    (SimpleTable
     ("英文" "中文")
     ("continuation / current continuation" "延续 / 当前延续")
     ("delimited / partial continuation" "定界延续 / 部分延续")
     ("delimiter / delimit" "定界符 / 划定界限")
     ("control operator" "控制算子")
     ("continuation-passing style (CPS)" "延续传递风格")
     ("direct style" "直接风格")
     ("redex" "可约式")
     ("hole" "洞")
     ("abort" "中止")
     ("thunk" "thunk (不译)")
     ("answer type" "回答类型")
     ("answer type modification" "回答类型修改")
     ("answer type polymorphism / polymorphic" "回答类型多态 / 回答类型多态的")
     ("pure / impure" "纯的 / 非纯的")
     ("control effect" "控制效应")
     ("weakly polymorphic" "弱多态的")
     ((Span $eta "-expand") (Span $eta "展开"))
     ("reference cell" "引用单元")
     ("co-routine" "协程")
     ("fringe" "边缘")
     ("A-normal form / A-normalization" "A范式 / A范式化")
     ("let insertion / residualize" "let插入 / 残余化")
     ("partial evaluation" "部分求值")
     ("generate-and-test" "生成并测试")
     ("backtracking" "回溯")
     ("straightline program" "直线式程序")
     ("state monad / continuation monad" "状态单子 / 延续单子")
     ("tail position" "尾位置")
     ("(pure) evaluation context" "(纯)求值上下文")
     ("reduction rule / evaluation rule" "归约规则 / 求值规则")
     ("reify" "具体化")
     ("fresh (variable)" "新的(变量)")
     ("type scheme / instance / generalize" "类型模式 / 实例 / 泛化")
     ("type environment / typing judgement" "类型环境 / 类型判断")
     ("sound and complete axiomatization" "可靠且完备的公理化"))
    'align "center")
   (H2 "摘要")
   (P "延续的概念在编程中自然地出现: 条件分支从两种可能的未来中选择一个延续; "
      "抛出异常会丢弃延续的一部分; 尾调用或" (Q "goto") "则以该延续继续执行. "
      "尽管每种语言都隐式地操纵着延续, 但由于人们觉得这很困难, "
      "显式地把延续作为第一级对象来操纵的做法却很少见.")
   (P "本教程旨在对延续做一个平缓的介绍, 并让人尝一尝用控制算子shift和reset进行第一级定界延续编程的滋味. "
      "本教程不假定读者具备关于延续的预备知识, 它会帮助参与者编写简单的协程和非确定性搜索. "
      "本教程应当能让人更容易地理解和欣赏CW 2011上的报告.")
   (P "我们假定读者基本熟悉函数式编程语言, 如OCaml, Standard ML, Scheme和Haskell. "
      "不需要关于延续的预备知识. 我们鼓励参与者带上笔记本电脑, 跟着一起编程.")
   (H2. "引言" #:id "introduction")
   (P "延续表示" (Em "计算的剩余部分")
      ". 操纵延续是一种强大的工具, 它能在不破坏程序整体结构的前提下实现程序的复杂控制流. "
      "它是异常处理的推广, 但表达力要强得多.")
   (P "在程序中显式处理延续的传统方式是把程序变换为延续传递风格 (CPS) " (Cites 13)
      ". 然而, 这要求我们把整个程序 (或者至少是我们想操纵延续的那部分程序) 都变换为CPS. "
      "如果我们想在更直觉性的直接风格程序中操纵延续, 就需要控制算子.")
   (P "最著名的控制算子是Scheme和Standard ML中的" :call/cc ". 然而, " :call/cc
      "捕获的延续是包含全部未来计算的整个延续. 在实践中, 我们想操纵的延续大多只是计算的一部分. "
      "这样的延续称为" (Em "定界") "延续或" (Em "部分") "延续.")
   (P "有若干种捕获定界延续的控制算子, 例如Felleisen的" :control/prompt " " (Cites 6)
      ", Danvy和Filinski的" :shift/reset " " (Cites 4) ", 以及Gunter, Rémy和Riecke的"
      :cupto/prompt " " (Cites 8) ". 本教程使用其中的" :shift/reset
      ", 因为它们的基础最为完善: 它们既有可靠且完备的公理化 " (Cites 9)
      ", 也有多态 " (Cites 2) ". 此外, 由于它与CPS的联系清晰, 人们已经提出了"
      :shift/reset "的许多应用.")
   (P "在这份教程讲义中, 我们通过各种例子来介绍用" :shift "和" :reset
      "编程, 让读者体验一下用" :shift "和" :reset "编程是什么样子.")
   (H3. :shift "和" :reset "的实现" #:id "implementation")
   (P "在各种编程语言中使用" :shift "和" :reset "的方法有很多."
      (Ul (Li "Filinski " (Cites 5) " 证明了可以用" :call/cc "和一个引用单元来模拟"
              :shift/reset ". 用这种方法, 人们可以在Scheme和Standard ML中使用"
              :shift/reset ". 在这种模拟中, 必须事先为每个上下文固定回答类型.")
          (Li "Gasbichler和Sperber在Scheme48上直接实现了" :shift/reset " " (Cites 7)
              ". 据报告, 这一实现比用" :call/cc "模拟要高效得多.")
          (Li "Racket支持包括" :shift/reset "在内的多种控制算子.")
          (Li "Kiselyov在Delimcc库 " (Cites 10) " 中为OCaml, Scheme和Haskell实现了定界控制.")
          (Li "増子 (Masuko) 和浅井在MinCaml编译器中直接实现了" :shift/reset " " (Cites 11)
              ". 它支持带有回答类型修改和多态的类型系统. 同样的想法也被用来实现OchaCaml, "
              "即带有" :shift/reset "的Caml Light扩展 " (Cites 12) ".")))
   (P "在这份教程讲义中, 我们用OchaCaml来解释和演示用" :shift/reset "编程.")
   (H3. "组织结构" #:id "organization")
   (P "下一章通过例子和练习来解释用" :shift "和" :reset
      "编程. 这一章几乎是自成一体的, 不需要定界延续的基础理论. 对" :shift/reset
      "的基础感兴趣的读者可以看第" (Ref "foundations") "章, 它简要概述了" :shift/reset
      "的基础理论. 不过, 更多的细节请读者去读技术论文.")
   (H3. "预备知识" #:id "prerequisite")
   (P "我们假定读者具备函数式编程语言 (如OCaml, Standard ML, Scheme和/或Haskell) 的一般知识, "
      "但不需要关于延续的预备知识. 在第" (Ref "foundations") "章中, 我们假定读者具备带let多态的"
      $lambda "演算及其求值规则和类型系统的一般知识.")
   (H2. "用" :shift "和" :reset "编程" #:id "programming")
   (H3. "什么是延续?" #:id "continuations")
   (P "延续表示" (Em "计算的剩余部分")
      ". 执行一个复杂的程序时, 会选出下一个要求值的表达式 (称为" (Em "可约式")
      ", 即可归约的表达式), 对这个可约式求值, 然后用其结果来执行" (Q "计算的剩余部分")
      ". 这最后的" (Q "计算的剩余部分")
      "就是该可约式的延续. 因此, 不论是否支持控制算子, 延续的概念都会出现在任何编程语言中.")
   (P "延续是相对于当前正在求值的表达式所在的位置而言的. 为了明确当前执行的表达式, "
      "我们用写作" (bra0 $..h) "的方括号把当前表达式括起来. 例如, 考虑一个简单的算术表达式"
      (e:3+_-1 e:5*2) ". 如果我们即将执行这个表达式中的" e:5*2 ", 那么当前表达式就是"
      e:5*2 ". 为了表明这一点, 我们写" (e:3+_-1 (Cur e:5*2)) ". 此时, 延续 (或者说"
      (Em "当前") "延续) 是" (e:3+_-1 $hole) ", 换言之, "
      (Q "给定" $hole " (称为" (Em "洞") ") 的一个值, 给它加三, 再从和中减去一.")
      " 延续与函数的相似之处在于, 它接收洞的一个值, 并用接收到的值对计算的剩余部分求值.")
   (P "我们也可以把当前延续理解为: 把当前表达式替换为一个中止表达式 (如" (Code "raise Abort")
      ") 时被丢弃的计算. 在上面的例子中, " (e:3+_-1 (Cur e:5*2)) "的当前延续是"
      (e:3+_-1 $hole) ", 因为它就是执行" (e:3+_-1 (Cur (Tt "raise Abort")))
      "时被丢弃的计算.")
   (P "当前延续随着计算的进行而变化. " e:5*2 "的求值结束后, 表达式变为"
      (e:3+_-1 $10) ". 由于下一个要求值的表达式是" e:3+10 ", 当前表达式变为" e:3+10
      ", 写作" (&- (Cur e:3+10) $1) ". 此时, 当前延续是" (&- $hole $1) ", 即"
      (Q "减去一.") " " e:3+10 "的求值结束后, 表达式变为" e:13-1
      ". 唯一剩下的要求值的表达式是" e:13-1 ", 写作" (Cur e:13-1)
      ". 此时的当前延续是空上下文" $hole ", 即" (Q "什么也不做."))
   ((Exercise #:id "ex-1")
    "在以下表达式中, 用" $hole "标出下一个要求值的表达式, 从而找出它及其延续. "
    "前者的类型是什么? 给定这个类型的一个值, 延续返回的值是什么类型?"
    (Ol (Li (Code "5 * (2 * 3 + 3 * 4)"))
        (Li (Code "(if 2 = 3 then \"hello\" else \"hi\") ^ \" world\""))
        (Li (Code "fst (let x = 1 + 2 in (x, x))"))
        (Li (Code "string_length (\"x\" ^ string_of_int (3 + 1))"))))
   (H3. "什么是定界延续?" #:id "delimited-continuations")
   (P "定界延续是其范围被划定了界限的延续. 在表达式" (e:3+_-1 (Cur e:5*2))
      "中, 我们隐式地假定了当前表达式的剩余部分横跨整个表达式, 即" (e:3+_-1 $hole)
      ". 然而, 有时我们只想捕获计算剩余部分的一部分, 而不是全部. 这样的延续称为"
      (Em "定界") "延续.")
   (P "当前定界延续所横跨的范围由一个显式的" (Em "定界符") (ang0 $..c)
      "指明. 例如, 在表达式" (&- (ang0 (&+ $3 (Cur e:5*2))) $1) "中, " (Cur e:5*2)
      "处的当前定界延续只是" (ang0 (&+ $3 $hole)) ", 不包含" $-1 ".")
   (H3. "划定延续的界限: " :reset #:id "reset")
   (P "在OchaCaml中, 延续由" :reset "构造划定界限:"
      (CodeB "reset (fun () -> M)")
      "它接收一个thunk " (:M "(fun () -> ") " 并在一个定界的上下文中执行其主体" $M
      ". 如果在" $M "的执行过程中捕获了延续, 那么该延续的界限就划到这个" :reset "为止. 当"
      $M "求值为一个值时, 这个值就成为整个" :reset "表达式的值.")
   (P "例如, 在下面的表达式中:"
      (CodeB "reset (fun () -> 3 + [5 * 2]) - 1")
      (Code "[5 * 2]") "处的当前定界延续变为" (Q "加三") ", 不包含" (Q "减去一")
      ". 不过, 在这个例子中, 由于没有捕获延续, 执行过程毫无意外: " e:5*2 "归约为" $10
      ", 加上" $3 ", " $13 "成为" :reset "的结果, 最终结果是" $12 ".")
   (P "定界延续就是: 当" :reset "被替换为" (Code "try ... with Abort -> ...")
      ", 当前表达式被替换为" (Code "raise Abort") "时被丢弃的计算. 例如,"
      (CodeB "reset (fun () -> 3 + [5 * 2]) - 1")
      "的当前定界延续是" (&+ $3 $hole) ", 因为它就是执行"
      (CodeB "(try 3 + [raise Abort] with Abort -> 0) - 1")
      "时被丢弃的计算.")
   ((Exercise #:id "ex-2")
    "在以下表达式中, 找出定界延续及其类型."
    (Ol (Li (Code "5 * reset (fun () -> [2 * 3] + 3 * 4)"))
        (Li (Code "reset (fun () -> if [2 = 3] then \"hello\" else \"hi\") ^ \" world\""))
        (Li (Code "fst (reset (fun () -> let x = [1 + 2] in (x, x)))"))
        (Li (Code "string_length (reset (fun () -> \"x\" ^ string_of_int [3 + 1]))"))))
   (H3. "捕获延续: " :shift #:id "shift")
   (P "在OchaCaml中, 我们用" :shift "构造来捕获当前定界延续:"
      (CodeB "shift (fun k -> M)")
      "这个表达式的执行分三步进行:"
      (Ol (Li "清除当前定界延续.")
          (Li "被清除的延续绑定到" :k ".")
          (Li "执行主体" $M "."))
      "我们将在后面的小节中详细介绍如何使用" :shift ".")
   (H3. "如何丢弃定界延续" #:id "discard")
   (P :shift "的第一种用法是用下面的形式丢弃定界延续:"
      (CodeB "shift (fun _ -> M)")
      "这里, " (Code "_") "是一个在程序中其他任何地方都不出现的变量. (上面的程序等同于"
      (:M "shift (fun k -> ") ", 其中" :k "在" $M "中根本没有被提及.) "
      (:M "shift (fun _ -> ") "的执行如下进行:"
      (Ol (Li "清除当前定界延续.")
          (Li "被清除的延续作为参数传给" (Code "fun _ -> " (I "M")) ", 但由于它在" $M
              "中没有被提及, 它永远不会被使用.")
          (Li "执行主体" $M ".")))
   (P "由于" :shift "的主体没有提及被捕获的延续, 该延续被丢弃, 直到外围" :reset
      "为止的当前上下文被替换为" $M ". 换言之, 我们可以丢弃 (或中止) 直到外围" :reset
      "为止的计算.")
   (P "例如, 要丢弃" (e:3+_-1 (Cur e:5*2)) "的延续, 我们用" :reset "把整个表达式括起来, 并把"
      $hole "替换为" (:M "shift (fun _ -> ") "."
      (CodeB "# reset (fun () -> 3 + shift (fun _ -> 5 * 2) - 1) ;;
- : int = 10
#")
      "在这种情况下, " $M "是" e:5*2 ", 所以结果变为" $10 ". 我们甚至可以返回不同类型的值."
      (CodeB "# reset (fun () -> 3 + shift (fun _ -> \"hello\") - 1) ;;
- : string = \"hello\"
#")
      "注意, 被丢弃的延续" (e:3+_-1 $hole) "的类型是" (Code "int -> int")
      ". 尽管由" :reset "划定界限的当前上下文本来要返回一个" :int
      "类型的值, 实际返回的却是一个字符串. 尽管如此, 这个表达式仍然是良类型的. "
      "我们稍后会再回到这种类型修改上来.")
   (P "被丢弃的延续只到外围的" :reset "为止. 在下面的例子中, 只有" (Q "加三") "被丢弃:"
      (CodeB "# reset (fun () -> 3 + shift (fun _ -> 5 * 2)) - 1 ;;
- : int = 9
#")
      "在这种情况下, 我们不能返回字符串, 因为" :reset "的值随后要被减去一:"
      (CodeB "# reset (fun () -> 3 + shift (fun _ -> \"hello\")) - 1 ;;
Toplevel input:
> reset (fun () -> 3 + shift (fun _ -> \"hello\")) - 1 ;;
> ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
This expression has type string,
but is used with type int.
#"))
   ((Exercise #:id "ex-3")
    "通过把" $hole "替换为某个" $M "对应的" (:M "shift (fun _ -> ")
    ", 在以下表达式中丢弃当前延续并返回一些值."
    (Ol (Li (Code "5 * reset (fun () -> [&middot;] + 3 * 4)"))
        (Li (Code "reset (fun () -> if [&middot;] then \"hello\" else \"hi\") ^ \" world\""))
        (Li (Code "fst (reset (fun () -> let x = [&middot;] in (x, x)))"))
        (Li (Code "string_length (reset (fun () -> \"x\" ^ string_of_int [&middot;]))"))))
   ((Exercise #:id "ex-4")
    "给定一个整数列表, 下面的函数返回所有元素的乘积."
    (CodeB "(* times : int list -> int *)
let rec times lst = match lst with
    [] -> 1
  | first :: rest -> first * times rest ;;")
    "例如, " (Code "times [2; 3; 5]") "求值为" $30 ". 假设我们把" :times "应用于"
    (Code "[2; 3; 0; 5]") ". 由于列表中有" $0 ", 我们知道无需进行任何乘法, 结果就是" $0
    ". 这样的行为可以这样实现: 在列表中发现" $0 "时, 丢弃当前延续并返回" $0
    ". 修改上面" :times "的定义, 加入下面的子句"
    (CodeB "  | 0 :: rest -> ...")
    "来实现这一行为. 我们该如何调用修改后的" :times "?")
   (H3. "如何提取定界延续" #:id "extract")
   (P :shift "的第二种用法是用下面的形式提取定界延续:"
      (CodeB "shift (fun k -> k)")
      (Code "shift (fun k -> k)") "的执行如下进行:"
      (Ol (Li "清除当前定界延续.")
          (Li "被清除的延续绑定到" :k ".")
          (Li "执行主体" :k ".")))
   (P "由于" :shift "的主体只是一个表示被捕获延续的变量, 最后一步立即结束并返回被捕获的延续. "
      "由于当前定界延续已被清除, 外围" :reset "返回的值就成为被捕获的延续. 因此, 通过执行"
      (Code "shift (fun k -> k)") ", 我们可以提取当前定界延续.")
   (P "例如, 如果我们想捕获" (e:3+_-1 (Cur e:5*2)) "的延续, 就用" :reset
      "把整个表达式括起来, 把" $hole "替换为" (Code "shift (fun k -> k)")
      ", 并把结果绑定到一个变量上以备后用."
      (CodeB "# let f x = reset (fun () -> 3 + shift (fun k -> k) - 1) x ;;
f : int -> int = &lt;fun>
#")
      "由于返回的延续是一个函数, 我们在上面对它进行了" $eta "展开, 把它绑定到一个带有显式参数"
      :x "的函数" :f "上. 我们本可以写:"
      (CodeB "# let f = reset (fun () -> 3 + shift (fun k -> k) - 1) ;;
f : int => int = &lt;fun>
#")
      "但这样一来, 由于绑定到" :f
      "的东西在字面上不是一个值, 我们会得到一个弱多态的延续, 它只能用在具有特定回答类型的上下文中. "
      "在OchaCaml中, 函数的这种特殊地位由一种新的箭头类型" :=> "表示. 关于" :=> "的细节见第"
      (Ref "typing-rules") "节. 这里我们通过对" :f "的定义进行" $eta "展开来避免它.")
   (P "现在, " :f "被绑定到这样一个函数: 应用它时, 它会以所应用的值调用被捕获的延续"
      (Q "加三再减去一") "."
      (CodeB "# f 10 ;;
- : int = 12
#")
      "在这种情况下, " :f "的行为与" (Code "fun x -> reset (fun () -> 3 + x - 1)") "相同.")
   ((Exercise #:id "ex-5")
    "通过把" $hole "替换为" (Code "shift (fun k -> k)")
    ", 提取以下表达式的定界延续, 并给它们起名字. 通过实际把它们应用于一些值, "
    "弄清楚提取出的延续做什么. 它们的类型是什么?"
    (Ol (Li (Code "reset (fun () -> 5 * ([&middot;] + 3 * 4))"))
        (Li (Code "reset (fun () -> (if [&middot;] then \"hello\" else \"hi\") ^ \" world\")"))
        (Li (Code "reset (fun () -> fst (let x = [&middot;] in (x, x)))"))
        (Li (Code "reset (fun () -> string_length (\"x\" ^ string_of_int [&middot;]))"))))
   ((Exercise #:id "ex-6")
    "下面的程序遍历给定的列表, 并原样返回该列表, 不做任何修改. 换言之, 它是列表上的恒等函数."
    (CodeB "(* id : 'a list -> 'a list *)
let rec id lst = match lst with
    [] -> []
  | first :: rest -> first :: id rest ;;")
    "假设我们以列表" (Code "[1; 2; 3]") "为参数调用这个函数, 如下所示:"
    (CodeB "reset (fun () -> id [1; 2; 3]) ;;")
    "这个函数遍历这个列表, 最后到达空列表. 此时的延续是什么? 通过把" (Code "[]") "替换为"
    (Code "shift (fun k -> k)") "来提取它. 提取出的延续的类型是什么? 它做什么?")
   (H3. "如何保存定界延续" #:id "preserve")
   (P "我们不仅可以提取/丢弃延续, 还可以把它们暂时保存在数据结构中, 稍后再恢复它们. "
      "例如, 让我们考虑遍历如下定义的树:"
      (CodeB "type tree_t = Empty
            | Node of tree_t * int * tree_t ;;"))
   (P "下面的函数以深度优先的方式从左到右遍历一棵树, 并打印出在树中找到的所有值."
      (CodeB "(* walk : tree_t -> unit *)
let rec walk tree = match tree with
    Empty -> ()
  | Node (t1, n, t2) ->
      walk t1;
      print_int n;
      walk t2 ;;")
      "例如, 我们有:"
      (CodeB "# let tree1 = Node (Node (Empty, 1, Empty), 2, Node (Empty, 3, Empty)) ;;
tree1 : tree_t = Node (Node (Empty, 1, Empty), 2, Node (Empty, 3, Empty))
# walk tree1 ;;
123- : unit = ()
#")
      "函数" :walk "一口气遍历所有结点. 但有时我们想一次看一个值, 并在接收下一个值 (如果有的话) "
      "之前处理它. 为了实现这样的行为, 我们把" (Code "print_int n") "替换为一个" :shift
      "表达式, 如下所示:"
      (CodeB "(* walk : tree_t => unit *)
let rec walk tree = match tree with
    Empty -> ()
  | Node (t1, n, t2) ->
      walk t1;
      yield n;
      walk t2 ;;")
      "其中" :yield "定义如下:"
      (CodeB "(* yield : int => unit *)
let yield n = shift (fun k -> Next (n, k)) ;;")
      "找到一个结点时, 函数" :walk "调用" :yield "来中止, 并把值" :n
      "连同当前延续一起装进一个合适的构造子" :Next " (马上就会定义) 返回. 于是" :walk
      "的调用者会立即收到第一个值" :n ", 而对其他结点的遍历则被暂停. "
      "当调用者想要另一个值时, 它通过把unit " :unit-arg " 传给延续来恢复遍历. 这个unit成为"
      :yield "的值, 遍历继续进行到" (Code "walk t2")
      ". 这样, 通过把一个值和当前延续一起返回, 就可以停止和恢复函数的执行.")
   (P "既然" :walk "会捕获延续, 我们就需要用" :reset "把它括起来才能调用它. 然而, 我们不能像下面这样简单地用"
      :reset "把" :walk "括起来:"
      (CodeB "reset (fun () -> walk tree1) ;;")
      "因为这会导致类型错误. 记住, 每当" :walk "找到一个结点, 它就会向外围的" :reset "返回"
      (Code "Next (n, k)") ". 另一方面, 如果传给" :walk
      "的树是空树 {译注: 原文此处写作list (列表), 应为tree (树).}, " :walk
      "会返回一个unit. 因此, 如果对" :walk "的调用直接被" :reset "括起来, 这个" :reset
      "既可能返回" (Code "Next (n, k)") ", 也可能返回一个unit, 从而导致类型错误.")
   (P "为了避免类型错误, 我们需要另一个构造子" :Done
      " (马上就会定义), 用来表示树中没有更多结点了. 我们不以unit结束遍历, 而是像下面的定义那样返回"
      :Done ":"
      (CodeB "(* start : tree_t -> 'a result_t *)
let start tree =
  reset (fun () -> walk tree; Done) ;;")
      "请观察: 从" :walk "中调用的" :yield "里, " :shift "主体所返回的值是如何影响外围" :reset
      "所返回的值的类型的. 这意味着, 为一个" :shift "表达式定类型需要关于外围" :reset
      "的类型的信息.")
   (P "剩下的任务是定义两个构造子" :Next "和" :Done ". 它们定义如下:"
      (CodeB "type 'a result_t = Done
                 | Next of int * (unit / 'a -> 'a result_t / 'a) ;;")
      "构造子" :Done "没有参数, 而" :Next
      "有两个参数, 一个是整数, 另一个是延续. 被捕获的延续的类型基本上是一个从" :unit "到"
      (Code "'a result_t") "的函数: 给定一个unit, 它返回" :Done "或" :Next
      ". 不过, 除此之外还必须指明它们的" (Em "回答类型")
      ". 由于被捕获的延续的回答类型是多态的, 我们添加了一个类型参数" (Code "'a")
      ", 并把它同时用作两个回答类型. 我们将在后面的小节中详细地回到回答类型上来.")
   (P "现在我们可以通过调用" :start "来遍历一棵树了. 例如, 下面的函数打印出一棵树的结点中的所有整数:"
      (CodeB "(* print_nodes : tree_t -> unit *)
let print_nodes tree =
  let rec loop r = match r with
      Done -> ()           (* no more nodes *)
    | Next (n, k) ->
        print_int n;       (* print n *)
        loop (k ()) in     (* and continue *)
  loop (start tree) ;;")
      "在最后一行, 通过调用" :start "开始对" :tree "的遍历. 内部函数" :loop
      "检查结果: 如果是" :Done ", 那么" :tree "中没有更多结点了; 如果结果是" :Next
      ", 它处理当前值" :n ", 并通过把" :unit-arg "传给" :k "来继续 (恢复) 遍历. 用"
      :tree1 "调用" :print_nodes ", 我们得到:"
      (CodeB "# print_nodes tree1 ;;
123- : unit = ()
#")
      "类似地, 下面的函数把一棵树中的所有整数加起来:"
      (CodeB "(* add_tree : tree_t -> int *)
let add_tree tree =
  let rec loop r = match r with
      Done -> 0
    | Next (n, k) -> n + loop (k ()) in
  loop (start tree) ;;")
      "我们有:"
      (CodeB "# add_tree tree1 ;;
- : int = 6
#"))
   (P "利用这一想法, 我们可以实现一种两个进程交替执行的协程. 下面的练习以最简单的形式演示了这一点.")
   ((Exercise #:id "ex-7")
    "编写一个函数" :same_fringe ". 给定两棵" :tree_t
    "类型的树, 它以深度优先的方式从左到右遍历这两棵树, 并检查两棵树上遇到的数的序列是否相同. "
    "例如, 下面两棵树的边缘是相同的:"
    (CodeB "let tree1 = Node (Node (Empty, 1, Empty), 2, Node (Empty, 3, Empty)) ;;
let tree2 = Node (Empty, 1, Node (Empty, 2, Node (Empty, 3, Empty))) ;;")
    "我们可以这样实现" :same_fringe
    ": 先把树转换为列表, 再比较得到的列表. 然而, 即使两棵树的第一个元素已经不同, "
    "这种实现也需要把两棵树全部遍历一遍. 请改为编写一个函数, 它能在两个数第一次出现不同时就返回"
    :false ", 而不再进一步遍历树的其余部分.")
   (H3. "如何包装定界延续: printf" #:id "printf")
   (P "捕获在" :k "中的暂停的计算可以通过把" :k "应用于一个值来恢复. 如果我们不立即应用" :k
      ", 而是用" :fun "把这个应用包装起来, 就可以推迟被捕获计算的恢复. 此外, 这使我们能够访问外围"
      :reset "的参数.")
   (P "例如, 考虑下面的表达式:"
      (CodeB "shift (fun k -> fun () -> k \"hello\")")
      "它捕获当前延续, 把它绑定到" :k ", 中止当前计算, 并返回一个thunk "
      (Code "fun () -> k \"hello\"") " 作为外围" :reset
      "的结果. 也就是说, 它暂时挂起当前计算, 等待在外围" :reset
      "的外面传入一个unit. 收到unit时, 它以值" (Code "\"hello\"") "恢复计算.")
   (P "假设上面的表达式被放在上下文" (Code "[...] ^ \" world\"")
      "中, 如下所示: {原注: " :f "的定义经过了" $eta "展开, 以使" :f "是回答类型多态的.}"
      (CodeB "# let f x = reset (fun () ->
                shift (fun k -> fun () -> k \"hello\") ^ \" world\") x ;;
f : unit -> string = &lt;fun>
#")
      "然后我们得到一个thunk " :f ", 当传入" :unit-arg "时, 它会以值" (Code "\"hello\"")
      "恢复计算:"
      (CodeB "# f () ;;
- : string = \"hello world\"
#"))
   (P "请观察, 这个thunk被放在" :reset "之下 (很深的地方), 而它的参数" :unit-arg "却是在"
      :reset "外面传入的. 通过包装延续, 我们可以在词法上留在" :reset "之内的同时, 访问外围"
      :reset "之外的信息. 应用这一想法, 我们可以实现一个(有类型的)printf函数 " (Cites 1) ".")
   ((Exercise #:id "ex-8")
    "把" (Code "\"world\"") "填入下面表达式的洞" (Code "[...]") "中, 我们可以得到"
    (Code "\"hello world!\"") "."
    (CodeB "reset (fun () -> \"hello \" ^ [...] ^ \"!\")")
    "你能不直接填入" (Code "\"world\"") ", 而是用一个表达式填充这个洞, 使得外围" :reset "的"
    (Em "参数") "被填入洞中吗? 换言之, 我们想通过把" (Code "[...]")
    "替换为一个合适的表达式, 得到下面的交互:"
    (CodeB "# reset (fun () -> \"hello \" ^ [...] ^ \"!\") \"world\" ;;
- : string = \"hello world!\"
#")
    (Code "[...]") "中的表达式的行为就像" (Code "%s") "指令. 你能实现" (Code "%d")
    "的行为, 把一个整数参数而不是字符串嵌入到字符串中吗? (用" :string_of_int
    "把整数转换为字符串.) 你能传入多个参数吗? (注意OchaCaml的求值顺序.)")
   (H3. "回答类型修改" #:id "answer-type-modification")
   (P "现在正是考虑带" :shift/reset "的表达式如何定类型的好时机. 在下面的上下文中,"
      (CodeB "reset (fun () -> [...] ^ \" world\")")
      :reset "返回的值看起来是一个字符串, 因为" (Code "^")
      "返回一个字符串. 我们怎样才能给这个表达式传入参数而不产生类型错误呢?")
   (P "要理解printf的例子是如何定类型的, 我们需要知道什么是" (Em "回答类型")
      ". 回答类型是外围" :reset "的类型. 例如, 在表达式"
      (Code "reset (fun () -> 3 + [5 * 2])") " (其中当前表达式是" (Code "5 * 2")
      ") 中, 回答类型是" :int ", 而在表达式" (Code "reset (fun () -> string_of_int [5 * 2])")
      "中, 回答类型是" :string ".")
   (P "如果一个表达式不含" :shift ", 它就可以被放在具有任意回答类型的上下文中. 在上面的例子中, 表达式"
      (Code "5 * 2") "既可以放在" (Code "reset (fun () -> 3 + [...])") "中, 也可以放在"
      (Code "reset (fun () -> string_of_int [...])") "中, 因为在这两种情况下洞的类型都是" :int
      ". 换言之, " (Code "5 * 2") "的延续的回答类型是任意的. 这一性质称为"
      (Em "回答类型多态") ".")
   (P "当表达式含有" :shift "时, 情况就不同了. 由于" :shift "捕获当前延续并安装一个新的延续 (即"
      :shift "的主体), 它可以改变回答类型. 回到printf的例子:"
      (CodeB "reset (fun () -> [...] ^ \" world\")")
      "原来的回答类型是" :string ". 因此, 这个上下文 (下面将被捕获) 的类型是"
      (Code "string -> string") ". 假设我们在" (Code "[...]") "中执行:"
      (CodeB "shift (fun k -> fun () -> k \"hello\")")
      "由于被捕获的延续" :k "的类型是" (Code "string -> string") ", " :shift "返回给外围"
      :reset "的是一个类型为" (Code "unit -> string") "的thunk " (Code "fun () -> k \"hello\"")
      ". 换言之, 由于" :shift "表达式的执行, 外围" :reset "的回答类型从" :string "变成了"
      (Code "unit -> string") ". 这一现象称为" (Em "回答类型修改") ". 这就是上面的" :reset
      "表达式能够接受" :unit-arg "作为参数的原因.")
   (P "由于" :shift "表达式的执行可以改变外围上下文的回答类型, 为了正确地对带" :shift "和" :reset
      "的表达式做类型检查, 有必要始终跟踪回答类型. OchaCaml中的程序就是这样做类型检查的. 技术细节见第"
      (Ref "typing-rules") "节.")
   (H3. "如何包装定界延续: 状态单子" #:id "state-monad")
   (P "通过包装延续, 我们可以访问位于外围" :reset "之外的信息. 利用这一想法, 我们可以通过在外围"
      :reset "之外传递状态的当前值来实现可变状态.")
   (P "例如, 让我们考虑以一个整数作为状态. 就像printf例子中的" (Code "\"world\"")
      "一样, 我们把一个整数作为上下文的参数传来传去, 如下所示:"
      (CodeB "reset (fun () -> M) 3")
      "在这个例子中, 状态的初始值是" $3 ". 在主体" $M "中, 我们可以用下面的函数访问这个状态:"
      (CodeB "# let get () =
    shift (fun k -> fun state -> k state state) ;;
get : unit => 'a = &lt;fun>
#")
      "在把当前延续捕获到" :k "中之后, 函数" :get "中止它, 并向外围上下文返回一个函数"
      (Code "fun state -> k state state") ". 于是, 状态的当前值被传给" :state ". 之后, "
      :k "中的计算以" :state "恢复. 也就是说, " (Code "get ()") "的值成为当前状态的值.")
   (P "在上面的定义中, " :state "被传给了" :k "两次. 第一个成为" (Code "get ()")
      "的值, 而第二个成为执行" (Code "get ()") "之后新状态的值. 被" :shift
      "捕获的延续包括最外层的外围" :reset ". 因此, 把" :k "应用于" :state
      "构成了一个新的上下文. 为了在" :k "的执行过程中提供状态的值, 我们传入执行" :get
      "之后的状态的值. 由于" :get "不应改变状态的值, 我们传入" :state
      "作为状态的新值. 如果我们想定义一个改变状态的函数, 就在那里传入新值. "
      "例如, 下面的函数给当前状态加一 (并返回一个unit):"
      (CodeB "# let tick () =
    shift (fun k -> fun state -> k () (state + 1)) ;;
tick : unit => unit = &lt;fun>
#"))
   (P "为了开始计算, 我们使用下面的函数:"
      (CodeB "# let run_state thunk =
    reset (fun () -> let result = thunk () in
                     fun state -> result) 0 ;;
run_state : (unit => 'a) => 'b = &lt;fun>
#")
      "它以" $0 "为状态的初始值执行" :thunk ". 当" :thunk
      "的执行结束时, 状态的值被忽略, 结果被返回. 使用这些函数, 我们有:"
      (CodeB "# run_state (fun () ->
    tick ();               (* state = 1 *)
    tick ();               (* state = 2 *)
    let a = get () in
    tick ();               (* state = 3 *)
    get () - a) ;;
- : int = 1
#"))
   ((Exercise #:id "ex-9")
    "下面的程序的值会是什么?"
    (CodeB "run_state (fun () ->
  (tick (); get ()) - (tick (); get ())) ;;")
    "通过实际执行它来检查你的结果. (注意OchaCaml的求值顺序.)")
   ((Exercise #:id "ex-10")
    "类似地, 编写一个函数" :put ". 它用" :put "的参数更新状态, 并返回一个unit.")
   (P "本节介绍的方法实际上是在延续单子之上实现了一个状态单子.")
   (H3. "如何重排定界延续 (进阶)" #:id "reorder")
   (P "如果我们在尾位置应用一个延续, 被捕获的计算只是简单地恢复. "
      "如果我们在非尾位置应用一个延续, 就可以在恢复的计算结束之后进行额外的计算. "
      "换个说法, 我们可以交换外围上下文 (被捕获的延续) 和局部 (额外) 计算的执行顺序. "
      "例如, 在下面的表达式中:"
      (CodeB "# reset (fun () -> 1 + (shift (fun k -> 2 * k 3))) ;;
- : int = 8
#")
      (Code "2 * [...]") "的执行与外围上下文" (Code "1 + [...]")
      "的执行被交换了, 后者在前者之前执行. 这个简单的想法可以推广到实现A范式化.")
   (P "考虑下面的" $lambda "项的定义:"
      (CodeB "type term_t = Var of string
            | Lam of string * term_t
            | App of term_t * term_t ;;")
      "给定一个" $lambda "项, 我们想得到它的A范式, 即一个与之等价, 但其中所有应用都被赋予了唯一名字的项. "
      "例如, " $S "组合子" (Lam $x (Lam $y (Lam $z (Ap (@ $xz) (@ $yz))))) "的A范式是"
      (MB (Lam $x (Lam $y (Lam $z (Let $t_1 $xz (Let $t_2 $yz (Let $t_3 (Ap $t_1 $t_2) $t_3))))))))
   (P "为了编写一个A范式化器, 我们首先定义一个恒等函数, 它遍历所有子项并重新构造它们:"
      (CodeB "(* id_term : term_t -> term_t *)
let rec id_term term = match term with
    Var (x) -> Var (x)
  | Lam (x, t) -> Lam (x, id_term t)
  | App (t1, t2) -> App (id_term t1, id_term t2) ;;")
      "由于我们想给每个应用赋予一个唯一的名字, 我们稍微修改上面的函数, 为每个应用引入一个let表达式, 如下所示:"
      (CodeB "(* id_term' : term_t -> term_t *)
let rec id_term' term = match term with
    Var (x) -> Var (x)
  | Lam (x, t) -> Lam (x, id_term' t)
  | App (t1, t2) ->
      let t = gensym () in       (* generate fresh variable *)
      App (Lam (t, Var (t)),     (* let expression *)
           App (id_term' t1, id_term' t2)) ;;")
      "这里, 我们用" (Ap (@ (Lam $t $N)) $M) "来模拟" (Let $t $M $N)
      ". 使用这个新的恒等函数, " $S "组合子被翻译为下面的项:"
      (MB (Lam $x (Lam $y (Lam $z (Let $t_1 (Ap (@ (Let $t_2 $xz $t_2)) (@ (Let $t_3 $yz $t_3)))
                                       $t_1)))))
      "然而, 这不完全是我们想要的. 我们想要的是一个嵌套的let表达式被展平了的项.")
   (P "现在, 假设我们正在用" :id_term^ "遍历" $S "组合子的语法树, 当前正在查看第一个应用"
      $xz ". 此时, 当前延续是" (Q "遍历" $yz ", 重新构造外层的应用, 再重新构造三个lambda") ":"
      (MB (Lam $x (Lam $y (Lam $z (Let $t_1 (Ap $hole (@ (Let $t_3 $yz $t_3))) $t_1)))))
      "为了展平嵌套的let表达式, 我们现在把" $xz "的let表达式的构造 (即" (Let $t_2 $xz $hole)
      ") 与直到lambda为止的其余重构 (即" (Let $t_1 (Ap $hole (@ (Let $t_3 $yz $t_3))) $t_1)
      ") 重新排序, 如下所示:"
      (CodeB "(* a_normal : term_t => term_t *)
let rec a_normal term = match term with
    Var (x) -> Var (x)
  | Lam (x, t) -> Lam (x, reset (fun () -> a_normal t))
  | App (t1, t2) ->
      shift (fun k ->
        let t = gensym () in     (* generate fresh variable *)
        App (Lam (t,             (* let expression *)
                  k (Var (t))),  (* continue with new variable *)
             App (a_normal t1, a_normal t2))) ;;")
      "在" :App "的情况中, 把当前延续捕获到" :k "中之后, 以一个新生成的变量" :t
      "恢复它. 因此, 原来项中的应用被翻译为这个新变量. 整个项的翻译结束之后, " :t
      "的定义被添加到它的前面.")
   (P "由于我们不希望变量的定义越出lambda的作用域, 在" :Lam
      "的情况中划定了上下文的界限. 有了这个定义, 我们就实现了A范式化. "
      "这里介绍的残余化let表达式的方法, 在部分求值界称为" (Em "let插入") ".")
   ((Exercise #:id "ex-11")
    "用上面的函数" :a_normal "把" $S "组合子变换为A范式. 我们能观察到什么?")
   (H3. "如何复制定界延续" #:id "duplicate")
   (P "到目前为止, 我们只使用了被捕获的延续一次. 如果我们多次使用它们, "
      "就可以以各种方式执行计算的剩余部分. 这可以用来实现回溯.")
   (P "考虑下面的函数:"
      (CodeB "(* either : 'a -> 'a -> 'a *)
let either a b =
  shift (fun k -> k a; k b) ;;")
      "函数" :either "接收两个参数" :a "和" :b ", 把当前延续捕获到" :k
      "中, 并按顺序把它分别应用于" :a "和" :b ". 由于" :k "被应用了两次, 调用" :either
      "的计算的剩余部分被执行两次. 也可以把" :either "理解为返回两个值. 事实上, 如果我们在下面的上下文中执行"
      :either ", 就可以真的看到" :either "之后的计算确实被执行了两次."
      (CodeB "# reset (fun () ->
    let x = either 0 1 in
    print_int x;
    print_newline ()) ;;
0
1
- : unit = ()
#")
      "由于" :either "执行它的延续两次, " :x "的值被打印两次, 一次对应" :either
      "的第一个参数, 另一次对应第二个参数.")
   ((Exercise #:id "ex-12")
    "定义一个递归函数" :choice ", 它接收一个值的列表, 并把列表的所有元素一个接一个地返回给延续.")
   (P "使用" :either ", 我们可以轻松地写出简单的生成并测试风格的函数. 例如, 假设我们有两个布尔变量"
      $P "和" $Q ", 想知道下面的布尔公式是否可满足:"
      (MB (&conj (@ (&disj $P $Q)) (@ (&disj $P (&neg $Q))) (@ (&disj (&neg $P) (&neg $Q)))))
      "由于" $P "和" $Q "取" :true "或" :false ", 我们可以写出下面的程序:"
      (CodeB "# reset (fun () ->
    let p = either true false in
    let q = either true false in
    if (p || q) &amp;&amp; (p || not q) &amp;&amp; (not p || not q)
    then (print_string (string_of_bool p);
          print_string \", \";
          print_string (string_of_bool q);
          print_newline ())) ;;
true, false
- : unit = ()
#")
      "注意, 这个程序看起来像一个直线式程序. 它绑定两个变量" :p "和" :q
      ", 检查布尔公式是否被满足, 如果满足就打印变量的值. 没有循环, 没有回溯. 在实际执行中, 算子"
      :either "把它的计算的剩余部分执行两次. 由于" :either
      "出现了两次, 测试总共执行四次, 每次对应" :p "和" :q "的一种可能的赋值. 我们可以把" :either
      "看作非确定性地返回它的参数之一.")
   ((Exercise #:id "ex-13")
    "使用" :choice ", 定义一个函数, 搜索" $1 "到" $5
    "之间满足勾股定理的三个自然数. 换言之, 找出满足"
    (&= (&+ (^ $x $2) (^ $y $2)) (^ $z $2)) "的" (&<= $1 (&cm $x $y $z) $5) ".")
   (H2. :shift "和" :reset "的基础" #:id "foundations")
   (P "本章简要概述" :shift "和" :reset "的基础. 我们考虑的语言是一个从左到右 {原注: 与OchaCaml不同.} 的传值 (CBV) "
      $lambda "演算, 它扩展了多态let表达式和两个控制算子" :shift "和" :reset ".")
   (H3. "语法" #:id "syntax")
   (P (MB (Tab "right right center left"
               (list (Mtext "(值)") $V $::= (&\| $x (Lam $x $M)))
               (list (Mtext "(项)") $M $::=
                     (&\| $V (Ap $M $M) (Let $x $M $M) (Shift $k $M) (ang0 $M)))
               (list (Mtext "(纯求值上下文)") $F $::=
                     (&\| $hole0 (Ap $F $M) (Ap $V $F) (Let $x $F $M)))
               (list (Mtext "(求值上下文)") $E $::=
                     (&\| $hole0 (Ap $E $M) (Ap $V $E) (Let $x $E $M) (ang0 $E)))))
      "在这个演算中, " (:M "shift (fun k -> ") "写作" (Shift $k $M) ", "
      (:M "reset (fun () -> ") "写作" (ang0 $M)
      ". 求值上下文分为两种. 纯求值上下文是洞没有被任何" :reset "括起来的求值上下文.")
   (H3. "归约规则" #:id "reduction-rules")
   (P (MB (Tab "right center left left" #:attr* '((columnspacing "0.8em 0.8em 2em"))
               (list (Ap (@ (Lam $x $M)) $V) $~> (Plug $M (&:= $x $V)) $)
               (list (Let $x $V $M) $~> (Plug $M (&:= $x $V)) $)
               (list (ang0 $V) $~> $V $)
               (list (ang0 (Plug $F (Ap $S:script $V))) $~>
                     (ang0 (Ap $V (@ (Lam $x (ang0 (Plug $F $x))))))
                     (: $x (Mtext "是新的变量")))))
      "前两条规则来自普通的" $lambda "演算. 第三条规则说, 包在值外面的" :reset
      "可以去掉. 最后一条规则说明了如何捕获表示为纯求值上下文" (Plug $F $)
      "的当前延续. 它被具体化为函数" (Lam $x (ang0 (Plug $F $x))) "并传给" $V
      ". 注意, 外围的" :reset "仍保留在规则的右边, 并且具体化得到的函数内部也有一个外围的"
      :reset ". (如果去掉这两个" :reset "中的一个或两个, 我们就得到其他种类的控制算子.)")
   (H3. "求值规则" #:id "evaluation-rule")
   (P "求值规则定义如下:"
      (MB (split6 (&-> (Plug $E $M) (Plug $E $M^)) (Mtext "若") (&~> $M $M^)))
      "求值上下文的定义规定了这个演算的求值顺序是从左到右的 (即函数部分先于参数部分求值).")
   (P "求值规则可以分为三步:"
      (Ol (Li "如果要求值的表达式已经是一个值, 它就是求值的结果. 如果不是, 它可以被分解为"
              (Plug $E $M) "的形式, 其中" $M "是一个可约式.")
          (Li "可约式" $M "按照归约规则归约为" $M^ ".")
          (Li "结果" $M^ "被填回原来的求值上下文" (Plug $E $) ", 得到结果" (Plug $E $M^)
              ". 这就是一步归约的结果.")))
   (H3. "类型规则" #:id "typing-rules")
   (P "类型和类型模式定义如下, 其中" $t "表示类型变量."
      (MB (Tab "right center center left"
               (list (Mtext "类型") $tau $::= (&\| $t (Fn $tau $tau $tau $tau)))
               (list (Mtext "类型模式") $sigma $::= (&\| $tau (Fa $t $sigma)))))
      "这里, 类型" (Fn $tau_1 $alpha $tau_2 $beta) "表示从" $tau_1 "到" $tau_2
      "的函数的类型, 但在这个函数的执行过程中, 回答类型从" $alpha "变为" $beta " " (Cites 3)
      ". 如果一个函数没有任何控制效应 (粗略地说, 这个函数不使用" :shift "), 两个回答类型"
      $alpha "和" $beta "就都成为同一个不在其他任何地方出现的类型变量. 这样的函数称为"
      (Em "纯的") ". 它也被称为" (Em "回答类型多态的") ". 关于回答类型, 见下一节.")
   (P "在OchaCaml中, 纯函数的类型写作" (&->:tt $tau_1 $tau_2)
      ", 省略了回答类型. 另一方面, 非纯函数 (含有" :shift "表达式) 的类型写作"
      (&=>:tt $tau_1 $tau_2) ", 表示 (同样被省略的) 回答类型不是多态的. "
      "当人们想看到所有回答类型时, OchaCaml支持指令" (Code "#answer \"all\";;")
      ". OchaCaml随后会把非纯函数的类型显示为"
      (&->:tt (&/:tt $tau_1 $alpha) (&/:tt $tau_2 $beta)) ".")
   (P "类型判断具有以下两种形式之一:"
      (MB (Tab "left"
               (list (Jp Γ $M $tau))
               (list (J Γ $alpha $M $tau $beta))))
      "前者读作: 在类型环境" Γ "下, 表达式" $M "是纯的, 并且具有类型" $tau
      ". 后者读作: 在类型环境" Γ "下, 表达式" $M "具有类型" $tau ", 并且" $M
      "的执行把回答类型从" $alpha "变为" $beta ". 类型规则如下:"
      (MB (split6 (Rule "var"
                        (&in (@ (&: $x $sigma)) Γ) (&sc $sigma $tau)
                        (Jp Γ $x $tau))
                  (Rule "fun"
                        (J (&cm Γ (&: $x $tau_1)) $alpha $M $tau_2 $beta)
                        (Jp Γ (Lam $x $M) (Fn $tau_1 $alpha $tau_2 $beta)))))
      (MB (split6 (Rule "app"
                        (J Γ $gamma $M_1 (Fn $tau_1 $alpha $tau_2 $beta) $delta)
                        (J Γ $beta $M_2 $tau_1 $gamma)
                        (J Γ $alpha (Ap $M_1 $M_2) $tau_2 $delta))
                  (Rule "exp"
                        (Jp Γ $M $tau)
                        (J Γ $alpha $M $tau $alpha))))
      (MB (Rule "let"
                (Jp Γ $M_1 $tau_1)
                (J (&cm Γ (&: $x (appl $Gen $tau_1 Γ))) $alpha $M_2 $tau_2 $beta)
                (J Γ $alpha (Let $x $M_1 $M_2) $tau_2 $beta)))
      (MB (split6 (Rule "shift"
                        (J (&cm Γ (&: $k (Fa $t (@ (Fn $tau $t $alpha $t)))))
                           $gamma $M $gamma $beta)
                        (J Γ $alpha (Shift $k $M) $tau $beta))
                  (Rule "reset"
                        (J Γ $gamma $M $gamma $tau)
                        (Jp Γ (ang0 $M) $tau))))
      "和通常一样, " (&sc $sigma $tau) "表示类型" $tau "是类型模式" $sigma "的一个实例, "
      (appl $Gen $tau Γ) "表示把" $tau "中不在" Γ "中自由出现的类型变量泛化后得到的类型模式.")
   (H3. "回答类型" #:id "answer-types")
   (P "回答类型是当前上下文的类型. 例如, 在下面的表达式中:"
      (CodeB "reset (fun () -> 3 + [5 * 2] - 1)")
      "当前表达式" (Code "[5 * 2]") "的类型是" :int ", 其外围上下文" (Code "3 + [5 * 2] - 1")
      "返回的值的类型是" :int " (在" (Code "5 * 2") "执行之前和之后都是). 因此, "
      (Code "[5 * 2]") "的回答类型是" :int ". 我们用下面的判断来表示这一类型:"
      (MB (J Γ (Tt "int") (Tt "5 * 2") (Tt "int") (Tt "int")))
      "第一个" :int "是" (Code "5 * 2") "执行之前的回答类型; 第二个" :int "是" (Code "5 * 2")
      "的类型; 第三个" :int "是" (Code "5 * 2") "执行之后的回答类型.")
   (P "表达式的类型与它的回答类型并不总是相同. 例如, 在表达式"
      (CodeB "reset (fun () -> if [2 = 3] then 1 + 2 else 3 - 1)")
      "中 {译注: 原文此处漏掉了" :fun "后面的" :unit-arg ".}, 当前表达式" (Code "2 = 3")
      "具有类型" :bool ", 但回答类型是" :int ". 因此, 类型判断变为:"
      (MB (J Γ (Tt "int") (Tt "2 = 3") (Tt "bool") (Tt "int"))))
   (P "如果当前表达式是纯的, 两个回答类型总是相同的. 由于回答类型不影响纯表达式的类型, "
      "当我们只处理纯表达式时, 可以忘掉回答类型.")
   (P "接下来, 让我们考虑回答类型发生变化的例子."
      (CodeB "reset (fun () ->
  [shift (fun k -> fun () -> k \"hello\")] ^ \" world\")")
      "当前表达式" (Code "[...]") "的类型是什么, 并不是一眼就能看清的, 但它是" :string
      ", 因为当前表达式的结果被传给了需要两个字符串参数的" (Code "^") ". 回答类型是什么? 在"
      (Code "[...]") "执行之前, 当前上下文的回答类型是" :string ", 因为它是返回字符串值的"
      (Code "^") "的结果. 然而, 在" (Code "[...]") "执行之后, 当前延续被捕获到" :k
      "中, 外围" :reset "实际返回的是一个函数" (Code "fun () -> k \"hello\"")
      ". 由于这个函数接收一个unit " :unit-arg " 并返回字符串" (Code "\"hello world\"")
      ", 它大致具有类型" (Code "unit -> string")
      ". 更精确地说, 由于这个函数的类型也必须提及回答类型, 而这个函数原来是纯的, 它具有类型"
      (Code "unit / 'a -> string / 'a") ". 因此, 类型判断变为:"
      (MB (J Γ (Tt "string") (Tt "shift (fun k -> ...)") (Tt "string")
             (Tt "unit / 'a -> string / 'a")))
      "因此, " :shift "的使用可以以各种方式改变回答类型. 这一现象称为" (Em "回答类型修改") ".")
   (P "我们可以用类似的方式理解函数的类型. 例如, 考虑第" (Ref "state-monad")
      "节 {译注: 原文此处写作Section 2.8, 应为笔误.} 中引入的" :get ". 由于这个函数接收"
      :unit-arg "并返回一个整数 (状态的当前值), 如果忽略回答类型, 它的类型是"
      (Code "unit -> int") ". 为了看清回答类型是什么, 我们考虑" :get
      "被使用的上下文. 例如, 在下面的表达式中:"
      (CodeB "reset (fun () ->
  let result = [get ()] + 2 * get () in
  fun state -> result)")
      "由于上下文返回一个函数" (Code "fun state -> result") "作为结果, 回答类型(大致)是"
      (Code "int -> int") ". 因此, " :get "的类型变成类似"
      (Code "unit / (int -> int) -> int / (int -> int)") "的东西. 更精确地说, 由于从" :get
      "的定义来看" :state "的类型并没有被约束为" :int ", 并且上下文的类型可以更一般, " :get
      "的确切类型是:"
      (CodeB "unit / ('a / 'b -> 'c / 'd) -> 'a / ('a / 'b -> 'c / 'd)"))
   (P :shift/reset "的引入迫使我们思考回答类型. 这相当于考虑上下文的类型是什么, 以及它在执行过程中如何变化.")
   (H2 "参考文献")
   (Bib
    (list "Asai, K. " (Q "On Typing Delimited Continuations: Three New Solutions to the Printf Problem")
          ", " (I "Higher-Order and Symbolic Computation") ", Vol. 22, No. 3, pp. 275&ndash;291, "
          "Kluwer Academic Publishers (September 2009).")
    (list "Asai, K., and Y. Kameyama " (Q "Polymorphic Delimited Continuations") ", "
          (I "Proceedings of the Fifth Asian Symposium on Programming Languages and Systems (APLAS'07), LNCS 4807")
          ", pp. 239&ndash;254 (November 2007).")
    (list "Danvy, O., and A. Filinski " (Q "A Functional Abstraction of Typed Contexts")
          ", Technical Report 89/12, DIKU, University of Copenhagen (July 1989).")
    (list "Danvy, O., and A. Filinski " (Q "Abstracting Control") ", "
          (I "Proceedings of the 1990 ACM Conference on Lisp and Functional Programming")
          ", pp. 151&ndash;160 (June 1990).")
    (list "Filinski, A. " (Q "Representing Monads") ", "
          (I "Conference Record of the 21st Annual ACM Symposium on Principles of Programming Languages")
          ", pp. 446&ndash;457 (January 1994).")
    (list "Felleisen, M. " (Q "The Theory and Practice of First-Class Prompts") ", "
          (I "Conference Record of the 15th Annual ACM Symposium on Principles of Programming Languages")
          ", pp. 180&ndash;190 (January 1988).")
    (list "Gasbichler, M., and M. Sperber "
          (Q "Final Shift for Call/cc: Direct Implementation of Shift and Reset") ", "
          (I "Proceedings of the ACM SIGPLAN International Conference on Functional Programming (ICFP'02)")
          ", pp. 271&ndash;282 (October 2002).")
    (list "Gunter, C. A., D. Rémy, and J. G. Riecke "
          (Q "A Generalization of Exceptions and Control in ML-Like Languages") ", "
          (I "Proceedings of the Seventh International Conference on Functional Programming Languages and Computer Architecture (FPCA'95)")
          ", pp. 12&ndash;23 (June 1995).")
    (list "Kameyama, Y., and M. Hasegawa "
          (Q "A Sound and Complete Axiomatization of Delimited Continuations") ", "
          (I "Proceedings of the eighth ACM SIGPLAN International Conference on Functional Programming (ICFP'03)")
          ", pp. 177&ndash;188 (August 2003).")
    (list "Kiselyov, O. "
          (Q "Delimited Control in OCaml, Abstractly and Concretely: System Description")
          ", In M. Blume, N. Kobayashi, and G. Vidal, editors, "
          (I "Functional and Logic Programming (LNCS 6009)") ", pp. 304&ndash;320 (April 2010).")
    (list "Masuko, M., and K. Asai "
          (Q "Direct Implementation of Shift and Reset in the MinCaml Compiler") ", "
          (I "Proceedings of the 2009 ACM SIGPLAN Workshop on ML") ", pp. 49&ndash;60 (September 2009).")
    (list "Masuko, M., and K. Asai " (Q "Caml Light + shift/reset = Caml Shift") ", "
          (I "Theory and Practice of Delimited Continuations (TPDC 2011)")
          ", pp. 33&ndash;46 (May 2011).")
    (list "Plotkin, G. D. " (Q "Call-by-name, call-by-value, and the " $lambda "-calculus") ", "
          (I "Theoretical Computer Science") ", Vol. 1, No. 2, pp. 125&ndash;159 (December 1975)."))
   )))
