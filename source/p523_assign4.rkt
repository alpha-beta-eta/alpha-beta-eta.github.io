#lang racket
(provide p523_assign4.html)
(require SMathML "p523_utils.rkt")
(define (Cell style . html*)
  (keyword-apply Td '(#:attr*) `(((style ,style))) html*))
(define (Set s)
  (if s
      (apply Span `("{" ,@(add-between (map Code (string-split s ",")) ",") "}"))
      ""))
(define (Indent . html*)
  (keyword-apply Span '(#:attr*) '(((style "padding-left: 2em"))) html*))
(define instr-row*
  `((entry ,(I "入口处"))
    (a ,(Code "(set! a r8)"))
    (b ,(Code "(set! b fv0)"))
    (c ,(Code "(set! c (+ a 2))"))
    (if ,(Code "(if (&lt; c 0)"))
    (bcons ,(I "后件之前:"))
    (nop ,(Indent (Code "(nop)")))
    (balt ,(I "替代之前:"))
    (alt ,(Indent (Code "(set! c (+ c b)))")))
    (rax ,(Code "(set! rax (+ c 1))"))
    (tail ,(Code "(r15 rax rbp))"))))
(define extra-key* '(entry bcons balt))
(define (Conflicts a b c)
  (Span "冲突集: " (Code "a") ": " (Set a) ", " (Code "b") ": " (Set b) ", "
        (Code "c") ": " (Set c)))
(define (LiveTable arrow* conflict* . e*)
  (define (lookup k) (assq k e*))
  (define (LRow arrow? instr live rhs)
    (Tr (Cell "padding-right: 1em" (if arrow? "&rarr;" ""))
        (Cell "padding-right: 1em" instr)
        (Cell "border-left: 1px solid; padding: 0 0.5em" live)
        (Cell "border-left: 1px solid; padding: 0 0.5em" rhs)))
  (keyword-apply
   Table '(#:attr*) '(((style "margin: auto; border-collapse: collapse")))
   `(,(Tr (Cell "border-top: 1px solid" "")
          (Cell "border-top: 1px solid" "指令")
          (Cell "border-top: 1px solid; border-left: 1px solid; padding: 0 0.5em"
                "指令之后的活跃集")
          (Cell "border-top: 1px solid; border-left: 1px solid; padding: 0 0.5em"
                "右侧之后的活跃集"))
     ,@(for/list ((r instr-row*)
                  #:when (or (not (memq (car r) extra-key*)) (lookup (car r))))
         (define e (lookup (car r)))
         (LRow (memq (car r) arrow*) (cadr r)
               (if e (Set (cadr e)) "")
               (if e (Set (caddr e)) "")))
     ,(Tr (keyword-apply
           Td '(#:attr*)
           '(((colspan "4") (style "border-top: 1px solid; border-bottom: 1px solid")))
           (list (apply Conflicts conflict*)))))))
(define (G body-rule tail0)
  (Grammar
   (Rule "Program"
         (Alt (Tt "(letrec ([") (Nt "label") (Tt " (lambda () ") (Nt "Body")
              (Tt ")]") (Sup "*") (Tt ") ") (Nt "Body") (Tt ")")))
   body-rule
   (Rule "Tail"
         tail0
         (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Tail") " " (Nt "Tail") (Tt ")"))
         (Alt (Tt "(begin ") (Nt "Effect") (Sup "*") " " (Nt "Tail") (Tt ")")))
   (Rule "Pred"
         (Tt "(true)")
         (Tt "(false)")
         (Alt (Tt "(") (Nt "relop") " " (Nt "Triv") " " (Nt "Triv") (Tt ")"))
         (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Pred") " " (Nt "Pred") (Tt ")"))
         (Alt (Tt "(begin ") (Nt "Effect") (Sup "*") " " (Nt "Pred") (Tt ")")))
   (Rule "Effect"
         (Tt "(nop)")
         (Alt (Tt "(set! ") (Nt "Var") " " (Nt "Triv") (Tt ")"))
         (Alt (Tt "(set! ") (Nt "Var") (Tt " (") (Nt "binop") " " (Nt "Triv") " "
              (Nt "Triv") (Tt "))"))
         (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Effect") " " (Nt "Effect") (Tt ")"))
         (Alt (Tt "(begin ") (Nt "Effect") (Sup "*") " " (Nt "Effect") (Tt ")")))
   (Rule "Loc" (Alt (Nt "reg") " | " (Nt "fvar")))
   (Rule "Var" (Alt (Nt "uvar") " | " (Nt "Loc")))
   (Rule "Triv" (Alt (Nt "Var") " | " (Nt "int") " | " (Nt "label")))))
(define tail-with-loc
  (Alt (Tt "(") (Nt "Triv") " " (Nt "Loc") (Sup "*") (Tt ")")))
(define locate-body
  (Rule "Body"
        (Alt (Tt "(locate ([") (Nt "uvar") " " (Nt "reg") (Tt "]") (Sup "*")
             (Tt ") ") (Nt "Tail") (Tt ")"))))
(define p523_assign4.html
  (TnTmPrelude
   #:title "P523 作业4"
   #:css "styles.css"
   (H1. "P523 作业4")
   (P523Head 4 "2009年2月2日")
   (H2 "翻译术语对照")
   (CTable
    (Row "英文" "中文")
    (Row "pass" "趟")
    (Row "verifier" "验证器")
    (Row "register allocation" "寄存器分配")
    (Row "register assignment" "寄存器指派")
    (Row "graph-coloring register allocator" "图着色寄存器分配器")
    (Row "conflict" "冲突")
    (Row "conflict graph" "冲突图")
    (Row "live analysis" "活跃分析")
    (Row "live / live set" "活跃 / 活跃集")
    (Row "kill" "杀死")
    (Row "consequent / alternative" "后件 / 替代")
    (Row "predicate context" "谓词上下文")
    (Row "tail call" "尾调用")
    (Row "frame variable" "帧变量")
    (Row "unique variable" "唯一变量")
    (Row "location" "位置")
    (Row "spill / spillable / unspillable" "溢出 / 可溢出的 / 不可溢出的")
    (Row "low-degree" "低度数")
    (Row "optimistic register allocation" "乐观寄存器分配")
    (Row "association list" "关联列表")
    (Row "boilerplate code" "样板代码"))
   (H2. "背景" #:id "background")
   (P "在本次作业中, 我们把为局部变量分配寄存器的工作交给编译器, "
      "同时仍然允许我们自己显式地对寄存器和帧变量进行赋值和引用. "
      "编译器将使用一个图着色寄存器分配器.")
   (P "图着色寄存器分配基于这样一个问题: 给图中直接相连的结点涂上不同的颜色, "
      "就像我们可能会给地图上相邻的地理区域涂上不同的颜色一样. "
      "对于图着色寄存器分配器来说, 图的结点是变量和寄存器, "
      "结点之间的连线表示变量和寄存器之间的冲突, 而颜色是具体的寄存器, 例如"
      (Code "rax") "或" (Code "r12")
      ". 所以, 我们的想法是尽量给相互冲突的变量指派不同的寄存器, "
      "而在可能的情况下把互不冲突的变量放到一起, 以便把尽可能多的变量放在寄存器中.")
   (P "两个变量之间的冲突意味着我们不能把它们指派到同一个寄存器, "
      "而一个变量和一个寄存器之间的冲突意味着我们不能把该变量指派到该寄存器. "
      "算法的第一步是确定哪里存在冲突. 我们通过活跃分析来做到这一点.")
   (H3. "活跃分析" #:id "live-analysis")
   (P "两个变量, 或者一个变量和一个寄存器, 在满足以下条件时" (Em "冲突") ":"
      (Ol #:attr* '((type "a"))
          (Li "其中一个在另一个被赋值的某处正在使用中 (活跃)")
          (Li "该赋值不是从一个到另一个的简单移动")))
   (P "要明白为什么是这样, 想象我们正在考虑把两个变量" $x "和" $y
      "指派到同一个寄存器. 如果在" $x "正在使用中的那段指令里没有对" $y
      "的赋值, 那么我们就知道把" $y "放在同一个寄存器中不会抹掉" $x
      ". 然而, 如果" $y "在" $x "正在使用中的那段指令里被赋值, 该赋值就有可能抹掉"
      $x "中的值, 除非恰好存入" $y "的值与已经存在" $x
      "中的值相同, 而一般来说只有当该赋值是把" $x "直接赋给" $y
      "时, 我们才知道情况如此.")
   (P "在任一给定的点上, 如果程序可能还需要一个变量或寄存器的值, "
      "它在该点上就处于使用中, 或者说" (Em "活跃")
      ". 一般来说, 这是一个不可判定的性质, "
      "所以我们保守地假定, 只要不能证明变量不活跃, 它就是活跃的. "
      "我们使用的传统的保守近似是: 如果沿着从给定的点出发的任何一条控制流, "
      "在变量被中间的某个对它的赋值" (Em "杀死")
      " (覆写) 之前出现了对它的引用, 该变量在该点上就是活跃的.")
   (P "考虑下面的例子."
      (CodeB "(begin
  (set! a r8)
  (set! b fv0)
  (set! c (+ a 2))
  (if (&lt; c 0) (nop) (set! c (+ c b)))
  (set! rax (+ c 1))
  (r15 rax rbp))"))
   (P "在" (Code "a") "被赋值的点上, " (Code "b") "和" (Code "c")
      "都不活跃. 这些变量中的值 (如果有的话) 不可能被用到, "
      "因为在任何引用出现之前它们就被赋值覆写了. 在" (Code "b") "被赋值的点上, "
      (Code "a") "是活跃的, 因为在该点之后它被引用了, 但" (Code "c")
      "不活跃. 在" (Code "c") "被赋值的点上, " (Code "b") "是活跃的, 但"
      (Code "a") "不是.")
   (P "由于" (Code "a") "在" (Code "b") "被赋值处是活跃的, 而且这不是把"
      (Code "b") "直接赋给" (Code "a") ", 所以" (Code "a") "和" (Code "b")
      "冲突. 类似地, " (Code "b") "和" (Code "c") "冲突, 因为" (Code "c")
      "在" (Code "b") "活跃的地方被赋值. 但" (Code "a") "和" (Code "c")
      "不冲突, 因为它们都不在对方被赋值的地方活跃. 因此, 可以把" (Code "a")
      "和" (Code "c") "放在同一个寄存器中, 但不能这样放" (Code "a") "和"
      (Code "b") ", 或者" (Code "b") "和" (Code "c") ".")
   (P "由于变量的活跃性取决于它是否还可能被引用, "
      "活跃分析是从计算的叶子开始, 沿着控制流向后进行的. "
      "我们每次对一个过程进行活跃分析, 所以在我们的情形中叶子就是尾调用, "
      "尾调用现在会列出在调用点被认为活跃的位置的集合. "
      "分析从尾调用开始向后进行时, 每看到对变量和寄存器的引用就把它们加进来, "
      "每看到对它们的赋值就把它们去掉. 处理" (Code "if")
      "表达式时, 它分别为后件和替代计算活跃集. 由于我们不知道哪一个会被执行, "
      "在任意一个中活跃的变量都应当被视为在测试表达式的出口处活跃, "
      "所以自然的做法是先把两个集合并在一起, 再在测试部分沿着控制流向上继续. "
      "(我们可以做得比这更聪明一点, 后面会讨论.)")
   (P "假设上面的例子是一个过程的整个体, 活跃分析自下而上地进行如下.")
   (P "1. 活跃集被初始化为" (Set "rax,rbp") ", 这是尾调用中列为活跃的变量的集合."
      (LiveTable '(tail) '("" "" "")
                 '(tail "rax,rbp" #f)))
   (P "2. 向其中加入" (Code "r15") ", 因为它被尾调用引用."
      (LiveTable '(tail) '("" "" "")
                 '(rax "rax,rbp,r15" #f)
                 '(tail "rax,rbp" #f)))
   (P "3. 对" (Code "rax") "的赋值杀死了" (Code "rax")
      ", 把它从在该赋值之后活跃的变量和寄存器的集合中去掉. "
      "此处没有加入任何冲突, 因为左侧是一个寄存器, 而且活跃集中没有出现变量."
      (LiveTable '(rax) '("" "" "")
                 '(rax "rax,rbp,r15" "rbp,r15")
                 '(tail "rax,rbp" #f)))
   (P "4. 由于该赋值的右侧引用了" (Code "c") ", 我们把" (Code "c")
      "加入集合. 这个集合同时用于" (Code "if") "的后件和替代."
      (LiveTable '(rax) '("" "" "")
                 '(nop "rbp,r15,c" #f)
                 '(alt "rbp,r15,c" #f)
                 '(rax "rax,rbp,r15" "rbp,r15")
                 '(tail "rax,rbp" #f)))
   (P "5. 替代中的赋值杀死了" (Code "c") ". " (Code "r15") "和" (Code "rbp")
      "在这里, 即" (Code "c") "被赋值的地方, 是活跃的, 所以我们记录下"
      (Code "c") "与" (Code "r15") "和" (Code "rbp") "冲突."
      (LiveTable '(alt) '("" "" "r15,rbp")
                 '(nop "rbp,r15,c" #f)
                 '(alt "rbp,r15,c" "rbp,r15")
                 '(rax "rax,rbp,r15" "rbp,r15")
                 '(tail "rax,rbp" #f)))
   (P "6. 右侧把" (Code "c") "加了回来, 同时还加入了" (Code "b") "."
      (LiveTable '(alt) '("" "" "r15,rbp")
                 '(nop "rbp,r15,c" #f)
                 '(balt "rbp,r15,c,b" #f)
                 '(alt "rbp,r15,c" "rbp,r15")
                 '(rax "rax,rbp,r15" "rbp,r15")
                 '(tail "rax,rbp" #f)))
   (P "7. " (Code "nop") "既不去掉也不加入任何东西, 所以后件之前的集合与之后的集合相同."
      (LiveTable '(nop) '("" "" "r15,rbp")
                 '(bcons "rbp,r15,c" #f)
                 '(nop "rbp,r15,c" #f)
                 '(balt "rbp,r15,c,b" #f)
                 '(alt "rbp,r15,c" "rbp,r15")
                 '(rax "rax,rbp,r15" "rbp,r15")
                 '(tail "rax,rbp" #f)))
   (P "8. 后件和替代的集合的并用于" (Code "&lt;") "调用."
      (LiveTable '(bcons balt) '("" "" "r15,rbp")
                 '(if "rbp,r15,c,b" #f)
                 '(bcons "rbp,r15,c" #f)
                 '(nop "rbp,r15,c" #f)
                 '(balt "rbp,r15,c,b" #f)
                 '(alt "rbp,r15,c" "rbp,r15")
                 '(rax "rax,rbp,r15" "rbp,r15")
                 '(tail "rax,rbp" #f)))
   (P "9. 谓词加入了" (Code "c") ", 但" (Code "c") "已经在集合中了, 所以集合没有变化."
      (LiveTable '(if) '("" "" "r15,rbp")
                 '(c "rbp,r15,c,b" #f)
                 '(if "rbp,r15,c,b" #f)
                 '(nop "rbp,r15,c" #f)
                 '(alt "rbp,r15,c" "rbp,r15")
                 '(rax "rax,rbp,r15" "rbp,r15")
                 '(tail "rax,rbp" #f)))
   (P "10. 该赋值杀死了" (Code "c") ". " (Code "r15") ", " (Code "rbp") "和"
      (Code "b") "在这里, 即" (Code "c") "被赋值的地方, 是活跃的. 我们已经知道"
      (Code "c") "与" (Code "r15") "和" (Code "rbp") "冲突, 但现在我们还知道"
      (Code "c") "与" (Code "b") "冲突, 以及" (Code "b") "与" (Code "c") "冲突."
      (LiveTable '(c) '("" "c" "b,r15,rbp")
                 '(c "rbp,r15,c,b" "rbp,r15,b")
                 '(if "rbp,r15,c,b" #f)
                 '(nop "rbp,r15,c" #f)
                 '(alt "rbp,r15,c" "rbp,r15")
                 '(rax "rax,rbp,r15" "rbp,r15")
                 '(tail "rax,rbp" #f)))
   (P "11. 右侧加入了" (Code "a") "."
      (LiveTable '(c) '("" "c" "b,r15,rbp")
                 '(b "rbp,r15,b,a" #f)
                 '(c "rbp,r15,c,b" "rbp,r15,b")
                 '(if "rbp,r15,c,b" #f)
                 '(nop "rbp,r15,c" #f)
                 '(alt "rbp,r15,c" "rbp,r15")
                 '(rax "rax,rbp,r15" "rbp,r15")
                 '(tail "rax,rbp" #f)))
   (P "12. 该赋值杀死了" (Code "b") ". " (Code "r15") ", " (Code "rbp") "和"
      (Code "a") "在这里, 即" (Code "b") "被赋值的地方, 是活跃的, 所以我们记录下"
      (Code "b") "与" (Code "r15") ", " (Code "rbp") "和" (Code "a") "冲突, 以及"
      (Code "a") "与" (Code "b") "冲突."
      (LiveTable '(b) '("b" "r15,rbp,a,c" "b,r15,rbp")
                 '(b "rbp,r15,b,a" "rbp,r15,a")
                 '(c "rbp,r15,c,b" "rbp,r15,b")
                 '(if "rbp,r15,c,b" #f)
                 '(nop "rbp,r15,c" #f)
                 '(alt "rbp,r15,c" "rbp,r15")
                 '(rax "rax,rbp,r15" "rbp,r15")
                 '(tail "rax,rbp" #f)))
   (P "13. 右侧没有加入任何东西, 因为我们忽略帧变量."
      (LiveTable '(b) '("b" "r15,rbp,a,c" "b,r15,rbp")
                 '(a "rbp,r15,a" #f)
                 '(b "rbp,r15,b,a" "rbp,r15,a")
                 '(c "rbp,r15,c,b" "rbp,r15,b")
                 '(if "rbp,r15,c,b" #f)
                 '(nop "rbp,r15,c" #f)
                 '(alt "rbp,r15,c" "rbp,r15")
                 '(rax "rax,rbp,r15" "rbp,r15")
                 '(tail "rax,rbp" #f)))
   (P "14. 该赋值杀死了" (Code "a") ". " (Code "r15") "和" (Code "rbp")
      "在这里, 即" (Code "a") "被赋值的地方, 是活跃的, 所以我们记录下"
      (Code "a") "与" (Code "r15") "和" (Code "rbp") "冲突."
      (LiveTable '(a) '("r15,rbp,b" "r15,rbp,a,c" "b,r15,rbp")
                 '(a "rbp,r15,a" "rbp,r15")
                 '(b "rbp,r15,b,a" "rbp,r15,a")
                 '(c "rbp,r15,c,b" "rbp,r15,b")
                 '(if "rbp,r15,c,b" #f)
                 '(nop "rbp,r15,c" #f)
                 '(alt "rbp,r15,c" "rbp,r15")
                 '(rax "rax,rbp,r15" "rbp,r15")
                 '(tail "rax,rbp" #f)))
   (P "15. 右侧加入了" (Code "r8") ", 所以入口处的活跃集包含" (Code "rbp") ", "
      (Code "r15") ", " (Code "r8")
      ". 如果它包含寄存器以外的任何东西, 就说明我们的源程序中有bug."
      (LiveTable '(a) '("r15,rbp,b" "r15,rbp,a,c" "b,r15,rbp")
                 '(entry "rbp,r15,r8" #f)
                 '(a "rbp,r15,a" "rbp,r15")
                 '(b "rbp,r15,b,a" "rbp,r15,a")
                 '(c "rbp,r15,c,b" "rbp,r15,b")
                 '(if "rbp,r15,c,b" #f)
                 '(nop "rbp,r15,c" #f)
                 '(alt "rbp,r15,c" "rbp,r15")
                 '(rax "rax,rbp,r15" "rbp,r15")
                 '(tail "rax,rbp" #f)))
   (P "活跃分析现在完成了, 我们得到了最终的冲突集:"
      (CTable
       (Row (Span (Code "a") ":") (Set "r15,b"))
       (Row (Span (Code "b") ":") (Set "c,r15,a"))
       (Row (Span (Code "c") ":") (Set "r15,b")))
      "{译注: 原文这里列出的最终冲突集中都没有" (Code "rbp")
      ", 与上面的表格以及" (Ref "conflict-graph-representation")
      "中的冲突图不一致.}")
   (P "有几件重要的事情需要注意:"
      (Ul (Li "一个变量永远不会出现在它自己的冲突集中. 要出现的话, "
              "它就必须在自己活跃的地方被赋值, 但它一被赋值就死了. "
              "所以, 通过使用在赋值右侧的计算与赋值本身之间的那段区间上的活跃集, "
              "我们就不必为去掉自冲突做任何特殊的事情. 例如, 处理赋值"
              (Code "(set! c (+ c b))") "时, 我们先从当前的活跃集中去掉"
              (Code "c") ", 然后记录" (Code "c")
              "与活跃集中剩下的任何寄存器和变量之间的冲突, 再把" (Code "c")
              "加回来, 同时加入" (Code "b") ".")
          (Li "我们不为寄存器维护冲突集. 寄存器是固定的; 例如, 我们不能决定把"
              (Code "r8") "放在" (Code "rax")
              "中. 所以寄存器分配器永远不需要询问一个寄存器与哪些其他寄存器和变量冲突.")
          (Li "在上面的例子中, 碰巧在" (Code "a") "被赋值为" (Code "r8") "的点上"
              (Code "r8") "不活跃. 即使" (Code "r8") "是活跃的, 我们也不会把"
              (Code "r8") "加入" (Code "a")
              "的冲突集, 因为该赋值是从一个到另一个的直接移动.")
          (Li "我们在一个赋值处记录的冲突集只取决于左侧的变量, "
              "以及恰好在该赋值发生之前活跃的变量的集合. "
              "确定冲突时, 右侧引用的变量的集合是" (Em "无关的")
              ". 所以当我们看到" (Code "(set! c (+ c b))") "时, 我们" (Em "没有")
              "加入" (Code "b") "和" (Code "c") "之间的冲突, 尽管如果" (Code "b")
              "在该点活跃的话, 我们是会加入的.")
          (Li "一个变量有可能在它不活跃的某个点上被赋值. 如果发生这种情况, "
              "我们可以丢弃该赋值, 并忽略该赋值右侧对任何变量和寄存器的引用. "
              "这样做的话, 我们通常会得到更少的冲突. 然而我们不这样费事, "
              "而是假定某个较早的, 可能是可选的优化趟已经丢弃了无用的赋值. "
              "一般来说, 我们不想通过进行优化来使必需的趟变得复杂, "
              "而且我们希望让编译器的用户来选择是否启用优化.")))
   (P "虽然在处理" (Code "if") "表达式的谓词之前简单地把后件和替代的活跃集并起来是可行的, "
      "但在存在布尔常量" (Code "(true)") "和" (Code "(false)")
      "的情况下, 我们可以通过在谓词上下文中分别维护真活跃集和假活跃集来收集更精确的活跃信息. "
      "对于所有的" (Code "if")
      "表达式, 我们把两个活跃集传给谓词处理程序: 一个真活跃集 (来自后件表达式) "
      "和一个假活跃集 (来自替代表达式). 处理程序把这两个集合传播到任何嵌套的"
      (Code "if") "表达式的后件和替代, 以及任何嵌套的" (Code "begin")
      "表达式的最后一个子表达式. 如果它遇到" (Code "(true)") "或"
      (Code "(false)") ", 就相应地返回真活跃集或假活跃集. "
      "在仅剩的另一种情形, 即谓词原语调用中, 它必须在处理该调用之前把两个集合并起来, "
      "因为原语调用的布尔值是未知的.")
   (P "当整个测试表达式是常量, 因而变量引用出现在死代码中时, 这种做法就有了回报, "
      "即在下面这些情形中."
      (CodeB "(if (true) " (Nt "e" "1") " " (Nt "e" "2") ")
(if (false) " (Nt "e" "1") " " (Nt "e" "2") ")"))
   (P "在第一种情形中, 只有在" (Nt "e" "1") "的入口处活跃的变量才会被显示为在"
      (Code "if") "表达式的入口处活跃, 而在第二种情形中, 只有在" (Nt "e" "2")
      "的入口处活跃的变量才会被显示为在" (Code "if") "表达式的入口处活跃.")
   (P "如果这是唯一的好处, 我们就不会费这个事了, "
      "因为我们假定这样的表达式 (如果需要的话) 会被某个较早的优化趟化简掉. "
      "然而, 它在像下面这样更微妙的情形中也有回报."
      (CodeB "(if (if " (Nt "e" "1") "
        (begin " (Nt "e" "2") " (false))
        " (Nt "e" "3") ")
    " (Nt "e" "4") "
    " (Nt "e" "5") ")"))
   (P "由于从经过" (Nt "e" "2") "的代码不可能到达" (Nt "e" "4") ", 在"
      (Nt "e" "2") "之后活跃的变量的集合只包括那些进入" (Nt "e" "5")
      "时活跃的变量. 通过对紧跟在" (Nt "e" "2") "之后出现的" (Code "(false)")
      "只返回假活跃集, 我们确保了只有这些变量能通过.")
   (H3. "寄存器指派" #:id "register-assignment")
   (P "寄存器指派算法接受两个输入: 一个变量列表和一个冲突表. "
      "它返回一个为全部或部分变量给出的寄存器指派的列表. 它最容易递归地描述如下."
      (Ul (Li "如果变量列表为空, 返回一个空的寄存器指派列表.")
          (Li "如果存在低度数的变量 (可溢出的或不可溢出的均可), 就从变量列表中挑选一个. "
              "否则挑选任意一个可溢出的变量. 低度数的变量是指在当前的冲突表中与少于"
              $k "个变量或寄存器冲突的变量.")
          (Li "进行递归, 把挑选出的变量从变量列表中去掉, "
              "并把挑选出的变量从冲突表中其他变量的冲突列表中去掉. "
              "(因此, 我们期望递归调用为一个短了一个元素的列表指派寄存器, "
              "其冲突图的冲突可能更少.) "
              "递归调用应当返回为剩余变量 (中的至少一部分) 给出的寄存器指派的列表.")
          (Li "尝试为挑选出的变量选择一个寄存器, 避开挑选出的变量与之冲突的任何寄存器, "
              "以及在递归调用返回的寄存器指派列表中, 与之冲突的变量被指派到的任何寄存器. "
              "如果挑选出的是低度数的变量, 这一步就会成功, 否则可能成功也可能不成功. "
              "如果成功, 就把这个指派加入寄存器指派列表, 并返回更新后的列表. "
              "否则返回未更新的列表.")))
   (P "这个算法改编自Preston Briggs等人在"
      (Q "Improvements to graph coloring register allocation")
      " (ACM TOPLAS 16:3, 1994) 中描述的乐观寄存器分配. "
      "{译注: 原文此处写作" (Q "ACM TOPLAS 6:3")
      ", 该文实际发表于TOPLAS第16卷第3期, 应为笔误.}")
   (P "如果寄存器分配器返回的寄存器指派列表为原来的变量集合中的每个变量都包含一个指派, "
      "寄存器分配器就成功了. 否则, 寄存器分配器失败, 列表" (Em "不")
      "包含其指派的那些变量的集合必须被溢出, 即指派到帧位置. "
      "我们目前不处理帧分配, 所以如果发生这种情况, 寄存器分配器只需以适当的信息报错.")
   (H3. "活跃集的表示" #:id "live-set-representation")
   (P "在Scheme中, 活跃集最容易表示为一个没有重复元素的变量和寄存器的列表. "
      "集合还有更高效的表示, 在产品级的编译器中我们会想使用其中一种, "
      "但对于我们的目的来说列表就够了. 处理集合的过程在最新版本的"
      (Code "helpers.ss") "中: " (Code "set-cons") ", 它把单个元素加入一个集合; "
      (Code "union") ", 它求两个或更多集合的并; " (Code "intersect")
      ", 它求两个或更多集合的交; 以及" (Code "difference")
      ", 它返回两个集合的差.")
   (H3. "冲突图的表示" #:id "conflict-graph-representation")
   (P "在Scheme中, 冲突图最容易表示为一个关联列表, "
      "它把每个变量映射到与之冲突的变量和寄存器的列表. 例如,"
      (CodeB "((a r15 rbp b)
 (b r15 rbp a c)
 (c b r15 rbp))")
      "表示为上一节中的例子推导出的冲突集. 这种表示是冗余的, "
      "因为两个变量之间的冲突被列出两次, 每个变量各一次, "
      "但由此能够高效地确定某个特定变量的冲突, 这一好处远远抵得过维护冗余信息的代价.")
   (P "集合运算可以与" (Code "assq") "和" (Code "set-cdr!")
      "一起使用, 来操作以这种方式表示的冲突图.")
   (P "同样, 在产品级的编译器中我们大概会选择一种更高效 (也更复杂) 的表示, "
      "但对于我们的目的来说这种表示就够了.")
   (H2. "Scheme子集4" #:id "subset")
   (P "下面是我们本周要处理的扩充后的Scheme子集的文法."
      (G (Rule "Body"
               (Alt (Tt "(locals (") (Nt "uvar") (Sup "*") (Tt ") ") (Nt "Tail")
                    (Tt ")")))
         tail-with-loc))
   (P "仅有的改变是: (1) " (Code "locate") "形式被替换为一个" (Code "locals")
      "形式, 它列出唯一变量但不列出位置; (2) 每个尾调用现在都包含一个位置的列表"
      (Nt "Loc") (Sup "*") ".")
   (P "唯一变量 (" (Nt "uvar") "), 寄存器 (" (Nt "reg") "), 帧变量 (" (Nt "fvar")
      "), 标签 (" (Nt "label") "), 整数 (" (Nt "int") ") 和二元运算符 ("
      (Nt "binop") ") 与上一个子集相比没有变化.")
   (P (Nt "Body") "中的每个" (Nt "uvar") "都应当在" (Code "locals")
      "列表中恰好出现一次.")
   (P "文法中的表达式仍然受到x86_64目标架构的约束的限制, 如之前的作业中所述.")
   (H2. "语义" #:id "semantics")
   (P (Code "locals") "形式与" (Code "locate")
      "形式相似, 都声明一个唯一变量的集合. 不过, 它不指定位置的集合, "
      "因为为" (Code "locals") "列表中的变量指派位置是编译器的责任.")
   (P "每个调用中列出的位置" (Nt "Loc") (Sup "*")
      "指定了被认为在跳转目标处需要的位置的集合. 对于表示返回的调用, "
      "它通常会包括返回值寄存器" (Code "rax")
      ". 对于表示尾调用的调用, 它会包括参数的位置. 在这两种情况下, 还应当列出"
      (Code "rbp") ", 除非整个程序都没有用到帧变量. 列表中位置的顺序并不重要.")
   (H2. "要做的事" #:id "things-to-do")
   (P "为了处理新的源语言, 我们需要更新验证器, 并添加三个新的趟: "
      "第一个进行活跃分析并构建" (Em "冲突图") ", 第二个指派寄存器, "
      "第三个丢弃每个调用中包含的" (Nt "Loc") (Sup "*")
      "列表. 这三个新的趟跟在" (Code "verify-scheme") "之后, 在"
      (Code "finalize-locations") "之前. 这些新增的和修改过的趟在"
      (Ref "verify-scheme") "到" (Ref "discard-call-live") "中描述.")
   (H3. (Code "verify-scheme") #:id "verify-scheme")
   (P "这一趟必须加以修改, 以反映新的Scheme子集的结构.")
   (H3. (Code "uncover-register-conflict") #:id "uncover-register-conflict")
   (P "这一趟在输出中插入一个冲突图, 它为" (Code "locals") "列表中的每个"
      (Nt "uvar") "列出与之冲突, 即不能与之共享寄存器的其他唯一变量和寄存器的列表. "
      "它不对程序做任何其他改变.")
   (P "这一趟的输出的文法如下."
      (G (append
          (Rule "Body"
                (Alt (Tt "(locals (") (Nt "uvar") (Sup "*") (Tt ")")))
          (list (Row "" ""
                     (Indent (Tt "(register-conflict ") (Nt "conflict-graph") " "
                             (Nt "Tail") (Tt "))")))))
         tail-with-loc)
      "{译注: 原文的文法中此处写作" (Code "register-rconflict")
      ", 应为笔误; 正文和后面的趟中都写作" (Code "register-conflict") ".}")
   (P (Nt "conflict-graph") "应当是一个关联列表, 它把" (Code "locals")
      "列表中的每个变量映射到与之冲突的变量和寄存器的列表, 如"
      (Ref "conflict-graph-representation") "所述.")
   (P "使用在线编译器来生成示例.")
   (H3. (Code "assign-registers") #:id "assign-registers")
   (P "这一趟尝试使用" (Ref "register-assignment")
      "描述的寄存器指派算法, 为" (Code "locals") "列表中的每个" (Nt "uvar")
      "指派寄存器. 可用寄存器的集合由" (Code "helpers.ss") "中定义的"
      (Code "registers") "列表给出.")
   (P "如果成功, 它就把寄存器指派记录在输出的" (Code "locate") "形式中, 并去掉"
      (Code "locals") "和" (Code "register-conflict")
      "形式. 它不对程序做任何其他改变.")
   (P "这一趟的输出的文法与作业3的源语言的文法几乎相同. 仅有的区别是每个调用中包含的"
      (Nt "Loc") (Sup "*") "列表 (它会被下一个趟丢弃), 以及" (Code "locate")
      "绑定右侧的任意位置" (Nt "Loc") "被替换成了寄存器."
      (G locate-body tail-with-loc))
   (P "使用在线编译器来生成示例.")
   (H3. (Code "discard-call-live") #:id "discard-call-live")
   (P "这一趟丢弃每个调用中包含的" (Nt "Loc") (Sup "*")
      "列表. 这一趟的输出的文法与作业3的源语言的文法基本相同. 唯一的区别是"
      (Code "locate") "形式的右侧是寄存器, 而不是" (Nt "Loc")
      " (寄存器或帧变量). 这一微小的区别不应当引起在它之后的趟的任何改变. "
      "{译注: 原文此处漏掉了" (Q "passes") "一词.}"
      (G locate-body (Alt (Tt "(") (Nt "Triv") (Tt ")"))))
   (H2. "样板代码与运行时代码" #:id "boilerplate")
   (P "样板代码和运行时代码没有变化.")
   (H2. "测试" #:id "testing")
   (P "本次作业的一小集不合法的和合法的测试已经发布在" (Code "tests4.ss")
      "中. 你应当确保你的编译器的各趟至少在这集测试上能正常工作.")
   (H2. "编码提示" #:id "hints")
   (P "下面是一些简短的提示:"
      (Ul (Li "如果你以破坏性的方式向冲突表中加入冲突, 即在找到相应的关联之后使用"
              (Code "set-cdr!") ", 那么" (Code "uncover-register-conflict")
              "的辅助函数只需返回一个值, 即活跃变量的集合. "
              "它们不需要返回表达式, 因为体的代码不会改变. (唯一的改变是加上了"
              (Code "register-conflict") "形式.)")
          (Li (Code "assign-registers") "没有必要深入到体的代码中; 它只使用"
              (Code "locals") "列表和" (Code "register-conflict")
              "表, 而且除了用" (Code "locate")
              "形式包裹代码并丢弃其他包装之外, 它不对代码做任何改变.")
          (Li "虽然" (Code "discard-call-live") "确实需要深入到" (Nt "Tail")
              "表达式中, 但它不需要深入到" (Nt "Effect") "和" (Nt "Pred")
              "表达式中.")))
   ))
