#lang racket
(provide aps_p5)
(require "aps_defs.rkt")
;a string literal of SPARC: (Str "cat") prints 'cat'
(define (Str s) (Mi (string-append "'" s "'") #:attr* '((mathvariant "monospace"))))
(define-syntax-rule (define-str* (id str) ...)
  (begin
    (define id (Str str))
    ...))
(define-str*
  (:a "a") (:b "b") (:c "c") (:the "the") (:cat "cat") (:in "in") (:hat "hat") (:rabbit "rabbit")
  (:log "log") (:dog "dog") (:hog "hog") (:bog "bog") (:+ "+") (:- "-")
  (:jack "jack") (:mary "mary") (:peter "peter")
  (:15210 "15210") (:15213 "15213") (:15251 "15251") (:15150 "15150"))
;the name empty; the symbol empty is the empty set in C
(define $emp (C (@it "empty")))
(define $Ord (C (@scr "O")))
(define $SSS (C (@sb SS SS_alpha)))
(define $SN (C (@sb SS (NN times alpha))))
(define $SP (C (@sb SS (alpha times beta))))
(define $SQ (C (@sb SS (alpha times SS_beta))))
(define $a_n-1 (C (@sb a (n - 1))))
(define hatseq (C (@seq ,:the ,:cat ,:in ,:the ,:hat)))
(define logseq (C (@seq ,:a ,:dog ,:in ,:the ,:log)))
(define updates (C (@seq (@tup 4 ,:log) (@tup 1 ,:dog) (@tup 6 ,:hog) (@tup 4 ,:bog) (@tup 0 ,:a))))
(define (Norm x)
  (define (bar f) (Mo "&Verbar;" #:attr* `((stretchy "false") (form ,f))))
  (Mrow (bar "prefix") x (bar "postfix")))
;left aligned rows for tall groups: (Rows (item ...) ...)
(define-syntax-rule (Rows (x ...) ...)
  (rows (list (C x ...) ...)))
(define (rows l)
  (keyword-apply
   Mtable '(#:attr*) '(((columnalign "left") (rowspacing "0.35em")))
   (map (lambda (x) (Mtr (Mtd x))) l)))
(define-syntax-rule (If x ...) (Txt "若&nbsp;" (C x ...)))
;quotation used as a name in titles: 函数map
(define-syntax-rule (Fun f) (Span "函数" (C f)))
(define ch17
  (list
   (PartH "V" "序列")
   (Ch "17" "引论")
   (P "如果要我们指出计算机科学中最基本的思想, 我们最终很可能会得到一个这样的列表, "
      "其包括抽象数据类型 (ADT) 以及用以实现它们的数据结构. 不同于算法, 数据结构需要平衡ADT接口之中不同函数的代价, "
      "这经常涉及取舍.")
   (P "这一部分涵盖一个模仿序列这一数学概念的ADT.")
   (Para "序列的ADT"
         "回忆一下, 一个ADT是通过一个接口定义的, 该接口由在一个给定的抽象类型上的一集函数 (以及可能的一些值) 构成, "
         "而不提及实现. " (Lnk "sec-18" "ADT一章") "定义了这样的一个序列的接口, 刻画了每个函数的类型和语义. "
         "我们定义的许多函数, 例如" (C map) ", " (C reduce) ", " (C filter) "和" (C scan)
         ", 对于开发并行算法特别有用. 该章也涵盖了我们在本书中为这些函数使用的一种简写句法.")
   (Para "序列的代价规格"
         "在接口本身之外, 我们还需要知道一些关于每个函数的代价的东西. 正如" (Lnk "sec-3" "之前的一章")
         "所讨论的, 一个数据类型可以有许多具有不同渐近代价的不同实现, 而代价规格的想法在于刻画一类实现的代价, "
         "而不提及实际的实现. 在一个代价规格中, 每个函数的代价 (功和跨度) 被渐近地定义为大小 (对于序列而言, 即元素的数目) "
         "的函数. " (Lnk "sec-20" "代价一章") "涵盖了序列ADT的三种不同的代价规格. 一种基于数组, 一种基于树, 还有一种基于列表. "
         "它们之中没有哪个完全支配另一个. 在所有情形下, 都是某些函数在这一个之中渐近地更昂贵, 而某些函数在另一个之中渐近地更昂贵.")
   (Para "序列的实现"
         "代价规格意在从特定的实现中抽象出来, 并对于ADT的用户有用, 但是总得有人去实现遵守这些界的数据结构. 在"
         (Lnk "sec-19" "数组序列一章") "中, 我们描述如何匹配基于数组的代价规格的界. "
         "我们从具有给定代价的一小集原始操作开始, 表明如何在规格所给出的界之内实现接口的其余部分.")
   (P "在" (Lnk "sec-21" "例子一章") "中, 我们呈现一些使用序列ADT的例子, 包括几个计算素数的算法. 在"
      (Lnk "sec-22" "瞬态序列一章") "中, 我们描述序列的一个缩减的接口以及该接口的一个使得更新更快的代价规格. "
      "这个代价规格不同于其他的代价规格之处在于它是非纯的" -- "代价会依赖于上下文.")
   (Sec "17.1" "定义序列")
   (P "从数学的立场来看, 有可能以几种方式定义序列. 一种方式是使用集合论. 另一种方式是采取一种更加形式化的基于构造性逻辑的方法, "
      "归纳地定义它们. 这里我们使用基本的集合论.")
   (P "从数学上说, 一个序列是一个被枚举的收集. 和集合一样, 一个序列具有" (Term "元素") ". 序列的" (Term "长度")
      "是序列中元素的数目.")
   (P "序列允许重复: 一个元素可以出现在多个位置上. 一个元素的位置被称为其" (Term "秩") "或者其" (Term "索引")
      ". 传统上, 序列的第一个元素的秩被给定为" $1 ", 但是, 作为计算机科学家, 我们从" $0 "开始.")
   (P "在数学中, 序列可以是有限的或者无限的, 但是对于我们在本书中的目的而言, 有限序列就足够了. 因此, 我们仅考虑有限序列.")
   (P "我们将一个序列定义为一个函数, 其定义域是从零开始的一个连续的自然数集合. "
      "这个定义, 在下面会更精确地陈述, 允许我们简洁地刻画序列上的各种操作的语义.")
   ((Definition "17.1" "序列")
    "一个" (Term $alpha "序列") "是一个从" (C NN) "到" $alpha "的映射 (函数), 对于某个" (C n elem NN)
    ", 其定义域为" (C (@set 0 ... (n - 1))) ".")
   ((Example "17.1")
    "令" (C A = (@set 0 1 2 3)) "而" (C B = (@set ,:a ,:b ,:c)) ". 从" $A "到" $B "的函数"
    (CB R = (@set (@tup 0 ,:a) (@tup 1 ,:b) (@tup 3 ,:a)))
    "的定义域为" (C (@set 0 1 3)) ". 该函数不是一个序列, 因为其定义域有一个间隙."
    (P "从" $A "到" $B "的函数"
       (CB Z = (@set (@tup 1 ,:b) (@tup 3 ,:a) (@tup 2 ,:a) (@tup 0 ,:a)))
       "是一个序列. 该序列的第一个元素是" :a ", 因而其秩为" $0 ". 第二个元素是" :b ", 其秩为" $1 ". 序列的长度为" (C 4) "."))
   (Remark "注意到在该定义中, 序列是由其元素的类型 (即可能的值的集合) 参数化的.")
   (Note "这个数学定义或许看起来学究气, 但是至少出于几个原因, 它是有用的."
         (Ul (Li "它允许给出序列上的函数的语义的一个简洁而精确的定义.")
             (Li "将序列与映射联系起来, 创造了与用于表示更加一般的映射的抽象数据类型 (例如表或者字典) 之间的一种对称.")))
   ((Syntax "17.2" "序列和索引")
    "和在数学中一样, 我们使用一种特殊的记号来书写序列. 记号"
    (CB (@seq a_0 a_1 ... ,$a_n-1))
    "是序列"
    (CB (@set (@tup 0 a_0) (@tup 1 a_1) ... (@tup (@par n - 1) ,$a_n-1)))
    "的简写."
    (P "对于任意的序列" $a ","
       (Ul (Li (C (@ix a i)) "指的是" $a "在位置" $i "上的元素,")
           (Li (C (@ix a l ..h h)) "指的是" $a "的限制在" $l "和" $h "之间的位置上的子序列."))))
   ((Example "17.2")
    "以下是一些示例序列."
    (Ul (Li "对于序列" (C a = (@seq 2 3 5 7 11 13 17 19 23 29)) ", 我们有"
            (Ul (Li (C (@ix a 0) = 2) ",")
                (Li (C (@ix a 2) = 5) ", 以及")
                (Li (C (@ix a 1 ..h 4) = (@seq 3 5 7 11)) ".")))
        (Li "一个" (C ZZ -> ZZ) "函数的序列:"
            (MB (C (@ang ,(Rows (lambda x dot (@sp x 2) cm)
                                (lambda y dot y + 2 cm)
                                (lambda x dot x - 4))))))))
   ((Syntax "17.3" "有序对和字符串")
    "对于具有两个元素的序列以及字符的序列, 我们使用特殊的记号和术语."
    (Ul (Li "一个" (Term "有序对") (C (@tup x y)) "是一对元素, 其中左边的元素" $x "被认定为" (Term "第一个")
            "条目, 而右边的元素" $y "被认定为" (Term "第二个") "条目.")
        (Li "我们将一个字符的序列称为一个" (Term "字符串") ", 并为其使用标准的句法, 例如"
            (C (@tt "'") c_0 i* c_1 i* c_2 ... (@sb c (n - 1)) (@tt "'"))
            "是一个由" $n "个字符" (C c_0 cm ... cm (@sb c (n - 1))) "构成的字符串.")))
   ((Example "17.3" "有序对和字符串")
    (Ul (Li "一个字符序列, 或者说一个字符串: " (C (@seq ,(Str "s") ,(Str "e") ,(Str "q")) equiv ,(Str "seq")) ".")
        (Li "一个整数和字符串 (的有序对) 的序列: "
            (C (@seq (@tup 10 ,(Str "ten")) (@tup 1 ,(Str "one")) (@tup 2 ,(Str "two")))) ".")
        (Li "一个字符串序列的序列: "
            (C (@seq (@seq ,:a) (@seq ,(Str "nested") ,(Str "sequence")))) ".")))))
(define ch18
  (list
   (Ch "18" "序列抽象数据类型")
   (P "序列是本书中所用的最普遍的ADT (抽象数据类型) 之一, 更一般地说在计算中也是如此. 在本章中, 我们呈现一个序列的ADT的接口, "
      "描述该ADT中的函数的语义, 并定义我们在本书中为序列使用的记号.")
   (Sec "18.1" "抽象数据类型")
   ((DataType "18.1" "序列")
    "将布尔定义为"
    (CB BB = (@set true false) cm)
    "并将序定义为"
    (CB ,$Ord = (@set less greater equal) dot)
    "对于任意的元素类型" $alpha ", " (Term $alpha "序列数据类型") "是类型" (C SS_alpha) ", 其由所有的" $alpha
    "序列构成的集合, 以及以下在" (C SS_alpha) "上的值和函数构成."
    (Aligned "left center left"
             ((length) (:) (SS_alpha -> NN))
             ((nth) (:) (SS_alpha -> NN -> alpha))
             ((,$emp) (:) (SS_alpha))
             ((singleton) (:) (alpha -> SS_alpha))
             ((tabulate) (:) ((@par NN -> alpha) -> NN -> SS_alpha))
             ((map) (:) ((@par alpha -> beta) -> SS_alpha -> SS_beta))
             ((subseq) (:) (SS_alpha -> NN -> NN -> SS_alpha))
             ((append) (:) (SS_alpha -> SS_alpha -> SS_alpha))
             ((filter) (:) ((@par alpha -> BB) -> SS_alpha -> SS_alpha))
             ((flatten) (:) (,$SSS -> SS_alpha))
             ((update) (:) (SS_alpha -> (@par NN times alpha) -> SS_alpha))
             ((inject) (:) (SS_alpha -> ,$SN -> SS_alpha))
             ((isEmpty) (:) (SS_alpha -> BB))
             ((isSingleton) (:) (SS_alpha -> BB))
             ((collect) (:) ((@par alpha times alpha -> ,$Ord) -> ,$SP -> ,$SQ))
             ((iterate) (:) ((@par alpha times beta -> alpha) -> alpha -> SS_beta -> alpha))
             ((reduce) (:) ((@par alpha times alpha -> alpha) -> alpha -> SS_alpha -> alpha))
             ((scan) (:) ((@par alpha times alpha -> alpha) -> alpha -> SS_alpha -> (@par SS_alpha times alpha))))
    "其中这些值和函数的语义在本章中描述.")
   ((Syntax "18.2" "序列概括")
    "受到序列的数学记号的启发, 我们使用如下所定义的一种" (Q "序列概括") "记号. 在该定义中,"
    (Ul (Li $i "是一个取遍自然数的变量,")
        (Li $x "是一个取遍一个序列的元素的变量,")
        (Li $e "是一个SPARC表达式,")
        (Li (C e_n) "和" (C e_n^) "是值为自然数的SPARC表达式,")
        (Li (C e_s) "和" (C e_s^) "是值为序列的SPARC表达式,")
        (Li $p "是一个绑定一个或多个变量的SPARC模式."))
    (Aligned "left center left"
             (((@abs e_s)) (equiv) (length e_s))
             (((@ix e_s i)) (equiv) (nth e_s i))
             (((@seq)) (equiv) (,$emp))
             (((@seq e)) (equiv) (singleton e))
             (((@ang e : 0 <= i < e_n)) (equiv) (tabulate (@par lambda i dot e) e_n))
             (((@ang e : p elem e_s)) (equiv) (map (@par lambda p dot e) e_s))
             (((@ang p elem e_s \| e)) (equiv) (filter (@par lambda p dot e) e_s))
             (((@ix e_s e_n cm ..h cm e_n^)) (equiv) (subseq (@tup e_s e_n (e_n^ - e_n + 1))))
             ((e_s ++ e_s^) (equiv) (append e_s e_s^)))
    "{译注: 原文第二行右侧写作" (C nth e_s) ", 漏掉了参数" $i ".}")
   (Sec "18.2" "基本函数")
   ((Definition "18.3" "长度和索引")
    "给定一个序列" $a ", " (C length a) ", 也写作" (C (@abs a)) ", 返回" $a "的长度 (即元素的数目). 函数" (C nth)
    "返回序列在指定的索引上的元素, 例如" (C nth a 2) ", 写作" (C (@ix a 2)) ", 返回" $a "的秩为" $2
    "的元素. 如果所要求的元素超出范围, 那么行为是未定义的, 并导致一个错误.")
   ((Definition "18.4" "空和单元素")
    "值" $emp "是空序列" (C (@seq)) ". 函数" (C singleton) "接受一个元素, 返回一个包含该元素的序列, 例如"
    (C singleton 1) "求值为" (C (@seq 1)) ".")
   ((Definition "18.5" "函数" (C isEmpty) "和" (C isSingleton))
    "为了识别平凡的序列, 例如空序列以及仅包含一个元素的单元素序列, 接口提供了函数" (C isEmpty) "和" (C isSingleton)
    ". 函数" (C isEmpty) "在序列为空时返回" (C true) ", 否则返回" (C false) ". 函数" (C isSingleton)
    "在序列由一个元素构成时返回" (C true) ", 否则返回" (C false) ".")
   (Sec "18.3" "tabulate")
   ((Definition "18.6" "tabulate")
    "函数" (C tabulate) "接受一个函数" $f "和一个自然数" $n ", 通过在每个位置上应用" $f "来产生一个长度为" $n
    "的序列. 函数" $f "可以并行地应用于每个元素. 我们按照如下方式刻画" (C tabulate) "."
    (Prog
     (0 tabulate (@par f : NN -> alpha) (@par n : NN) : SS_alpha)
     (1 = (@seq (@ f 0) (@ f 1) ... (@ f (n - 1))))))
   ((Syntax "18.7" "tabulate")
    "我们为" (C tabulate) "函数使用以下句法"
    (CB (@ang e : 0 <= i < e_n) equiv tabulate (@par lambda i dot e) e_n cm)
    "其中" $e "和" (C e_n) "是表达式, 第二个求值为一个整数, 而" $i "是一个变量. 更一般地, 我们也可以从任意其他的索引开始, 如:"
    (CB (@ang e : e_j <= i < e_n) dot))
   ((Example "18.1" "Fibonacci数")
    "给定函数" (C fib i) ", 其返回第" $i "个Fibonacci数, 表达式"
    (CB a = (@ang fib i : 0 <= i < 10))
    "等价于"
    (CB a = tabulate fib 10 dot)
    "当求值时, 其返回序列"
    (CB a = (@seq 0 1 1 2 3 5 8 13 21 34) dot)
    "{译注: 原文中两处的" (C 10) "均写作" (C 9) ", 但所列出的序列有10个元素.}")
   (Sec "18.4" "map和filter")
   (P "对于一个序列进行映射, 或者过滤掉一个序列中不满足所期望的条件的元素, 是常见的任务. 序列ADT包括了用于这些目的的函数"
      (C map) "和" (C filter) ".")
   ((Definition "18.8" "map")
    "函数" (C map) "接受一个函数" $f "和一个序列" $a ", 将函数" $f "应用于" $a
    "的每个元素, 返回一个由结果构成的等长的序列. 和" (C tabulate) "一样, 在" (C map) "中, 函数" $f
    "可以并行地应用于序列的所有元素."
    (P "我们按照如下方式刻画" (C map) "的行为"
       (Prog
        (0 map (@par f : alpha -> beta) (@par a : SS_alpha) : SS_beta)
        (2 = (@cur (@tup i (@ f x)) : (@tup i x) elem a)))
       "或者等价地"
       (CB map (@par f : alpha -> beta) (@par (@seq a_0 ... ,$a_n-1) : SS_alpha) : SS_beta
           = (@seq (@ f a_0) ... (@ f ,$a_n-1)) dot)
       "{译注: 原文此式中序列从" (C a_1) "开始, 并且漏掉了一个左括号.}"))
   ((Syntax "18.9" "map")
    "我们为" (C map) "函数使用以下句法"
    (CB (@ang e : p elem e_s) equiv map (@par lambda p dot e) e_s cm)
    "其中" $e "和" (C e_s) "是表达式, 第二个求值为一个序列, 而" $p "是一个变量的模式 (例如, " $x "或者"
    (C (@tup x y)) ").")
   ((Definition "18.10" "filter")
    "函数" (C filter) "接受一个布尔函数" $f "和一个序列" $a "作为参数, 将" $f "应用于" $a
    "的每个元素. 然后它返回恰由那些使得" (C (@ f s)) "返回真的元素" (C s elem a)
    "构成的序列, 同时保持所返回元素的相对次序."
    (P "我们按照如下方式刻画" (C filter) "的行为"
       (Prog
        (0 filter (@par f : alpha -> BB) (@par a : SS_alpha) : SS_alpha =)
        (2 (@cur (@tup (@abs (@cur (@tup j y) elem a \| j < i ^^ (@ f y))) x) : (@tup i x) elem a \| (@ f x)))))
    (P "和" (C map) "以及" (C tabulate) "一样, " (C filter) "中的函数" $f "可以并行地应用于元素."))
   ((Syntax "18.11" "filter句法")
    "我们为" (C filter) "函数使用以下句法"
    (CB (@ang x elem e_s \| e) equiv filter (@par lambda x dot e) e_s cm)
    "其中" $e "和" (C e_s) "是表达式. 在这种句法中, 注意冒号 (:) 和竖线 (|) 之间的区分. "
    "我们使用冒号从一个序列中取出元素以供映射, 而我们使用竖线来选择我们想要过滤的元素."
    (P "我们可以同时进行映射和过滤:"
       (Aligned "left center left"
                (((@ang e : x elem e_s \| e_f)) (equiv) (map (@par lambda x dot e) (@par filter (@par lambda x dot e_f) e_s)))))
    (P "出现在冒号之前的东西 (如果有的话) 是应用于序列的每个元素以生成结果的表达式; "
       "出现在竖线之后的东西 (如果有的话) 是应用于每个元素以决定是否保留它的表达式."))
   ((Example "18.2")
    "表达式"
    (CB (@ang (@sp x 2) : x elem a))
    "等价于"
    (CB map (@par lambda x dot (@sp x 2)) a dot)
    "假定" (C a = (@seq 0 1 1 2 3 5 8 13 21 34)) " (来自上文), 其求值为序列:"
    (CB (@seq 0 1 1 4 9 25 64 169 441 1156) dot)
    "{译注: 原文此处漏掉了" (C 9) ".}"
    (P "给定函数" (C isPrime x) ", 其检查" $x "是否是素数, 表达式"
       (CB (@ang x : x elem a \| isPrime x))
       "等价于"
       (CB filter isPrime a dot)
       "当求值时, 其返回序列" (C (@seq 2 3 5 13)) ". {译注: 原文此处漏掉了" (C 3) ".}"))
   (Sec "18.5" "子序列")
   ((Definition "18.12" "子序列")
    "函数" (C (@ subseq a i j)) "提取" $a "的一个从位置" $i "开始且长度为" $j "的连续子序列. 如果该子序列超出" $a
    "的边界, 那么只返回处于" $a "之内的部分. 我们可以按照如下方式刻画" (C subseq)
    (Prog
     (0 subseq (@par a : SS_alpha) (@par i : NN) (@par j : NN) : SS_alpha)
     (2 = (@cur (@tup (k - i) x) : (@tup k x) elem a \| i <= k < i + j)))
    "我们使用以下句法来指称子序列"
    (CB (@ix a e_i ..h e_j) equiv subseq (@tup a e_i (e_j - e_i + 1)) dot))
   (Para "分割序列"
         "正如我们将在本书的其余部分所看到的, 许多算法通过将序列分割为部分来归纳地在一个序列上进行操作, 例如, "
         "分割为第一个元素和其余部分, 也就是" (Term "头") "和" (Term "尾") ", 或者分割为前一半和后一半. 我们可以为这些目的定义额外的函数, 例如"
         (C splitHead) ", " (C splitMid) ", " (C take) "和" (C drop)
         ". 既然所有这些都可以容易地通过子序列表达出来, 我们略去对它们的讨论.")
   (Sec "18.6" "append和flatten")
   (P "为了从更小的序列构造大的序列, 序列ADT提供了函数" (C append) "和" (C flatten) ".")
   ((Definition "18.13" "append")
    "函数" (C append (@tup a b)) "将序列" $b "附加在序列" $a "之后. 更精确地说, 我们可以按照如下方式刻画" (C append)
    (Prog
     (0 append (@par a : SS_alpha) (@par b : SS_alpha) : SS_alpha)
     (2 = a union (@cur (@tup (i + (@abs a)) x) : (@tup i x) elem b)))
    "我们写" (C a ++ b) "作为" (C append a b) "的简短形式.")
   ((Example "18.3" "append")
    (C append) "函数"
    (CB (@seq 1 2 3) ++ (@seq 4 5))
    "产生"
    (CB (@seq 1 2 3 4 5) dot))
   ((Definition "18.14" "flatten")
    "为了附加多于两个的序列, 函数" (C flatten a) "接受一个序列的序列, 并将它们摊平. 对于输入序列"
    (C a = (@seq a_1 a_2 ... a_n)) ", " (C flatten) "返回一个序列, 其元素由所有的" (C a_i)
    "的元素按次序构成. 我们可以按照如下方式更精确地刻画" (C flatten)
    (Aligned "left"
             ((flatten (@par a : ,$SSS) : SS_alpha))
             ((,(Mspace #:attr* '((width "2em")))
               = (@cur (@tup (i + (@sum ((@tup k c) elem a cm k < j)) (@abs c)) x) : (@tup i x) elem b cm (@tup j b) elem a)))))
   ((Example "18.4" "flatten")
    (C flatten) "函数"
    (CB flatten (@seq (@seq 1 2 3) (@seq 4) (@seq 5 6)))
    "产生"
    (CB (@seq 1 2 3 4 5 6) dot))
   (Sec "18.7" "update和inject")
   ((Definition "18.15" "update")
    "函数" (C update (@tup a (@tup i x))) "更新序列" $a "的位置" $i "使其包含值" $x
    ". 如果该位置超出序列的范围, 那么函数不加改变地返回输入序列."
    (P "我们按照如下方式刻画" (C update)
       (Aligned "left"
                ((update (@par a : SS_alpha) (@par i : NN cm x : alpha) : SS_alpha))
                ((,(Mspace #:attr* '((width "2em"))) =
                  ,(Cases (list (C (@cur (@tup j y) : (@tup j y) elem a \| j != i) union (@set (@tup i x)))
                                (If 0 <= i < (@abs a)))
                          (list (C a) "否则")))))))
   ((Definition "18.16" "inject")
    "为了一次更新多个位置, 我们可以使用" (C inject) ". 函数" (C inject a b) "接受一个位置-值序对的序列" $b
    ", 并用关联于每个位置的值来更新该位置. 如果一个位置超出范围, 那么相应的更新被忽略. 如果多个位置是相同的, 那么按" $b
    "的次序的第一个更新生效. 我们将更新序列" $b "的" (Term "度") "定义为以任何一个位置为目标的更新的最大数目.")
   ((Example "18.5" "update和inject")
    "给定字符串序列"
    (CB a = ,hatseq cm)
    (CB update a (@tup 1 ,:rabbit))
    "神奇地产生"
    (CB (@seq ,:the ,:rabbit ,:in ,:the ,:hat))
    "因为位置" $1 "被更新为" :rabbit ". 表达式"
    (CB inject a ,updates)
    "产生"
    (MB logseq)
    "因为位置" $0 "被更新为" :a ", 位置" $1 "被更新为" :dog ", 位置" (C 4) "被更新为" :log
    " (应用两个更新中的第一个). 因为有两个更新以位置" (C 4) "为目标, 而所有其他的位置至多有" $1
    "个更新以之为目标, 所以该更新序列的度是" $2 ".")
   ((Definition "18.17" "非确定性inject")
    "为了一次更新多个位置, 我们也可以使用非确定性inject, 即" (C ninject) ". 函数" (C ninject a b)
    "接受一个位置-值序对的序列" $b ", 并用关联于每个位置的值来更新该位置. 如果一个位置超出范围, 那么相应的更新被忽略. "
    "如果多个位置是相同的, 那么其中任何一个更新都可能生效. 因此, 函数" (C ninject)
    "可能非确定性地对待重复的更新. 因为非确定性inject并不坚持更新的确定性, 它可以更高效地实现, 并且跨度更低.")
   ((Example "18.6" "非确定性inject")
    "给定字符串序列"
    (CB a = ,hatseq cm)
    "表达式"
    (CB ninject a ,updates)
    "可以产生"
    (MB logseq)
    "因为位置" $0 "被更新为" :a ", 位置" $1 "被更新为" :dog ", 位置" (C 4) "被更新为" :log
    " (应用两个更新中的第一个). 它也可以产生"
    (CB (@seq ,:a ,:dog ,:in ,:the ,:bog))
    "{译注: 原文此处的结果和前一个完全相同, 最后一个元素" :log "应为" :bog ".} 位置为" (C 6) "的条目被忽略, 因为它超出了"
    $a "的范围.")
   (Sec "18.8" "collect")
   ((Definition "18.18" "collect")
    "给定一个" (Term "键-值") "序对的序列, 操作" (C collect) "将对应于一个给定的键的所有的值" (Q "收集")
    "在一起. 这个操作在数据处理中相当常见, 在诸如SQL这样的关系数据库语言中, 它被称为" (Q "Group by") ". " (C collect) "的签名是"
    (CB collect : (@par cmp : alpha times alpha -> ,$Ord) -> (@par a : ,$SP) -> ,$SQ dot)
    "这里的" (Q "序集") "是" (C ,$Ord = (@set less equal greater)) "."
    (P "第一个参数" (C cmp) "是一个用于比较类型为" $alpha "的键的函数, 并且必须定义键上的一个全序. 第二个参数" $a
       "是一个键-值序对的序列. " (C collect) "函数将" $a
       "中共享同一个键的所有的值收集在一起成为一个序列, 并将这些值按照其在原序列中出现的次序排列."))
   ((Example "18.7" "collect")
    "以下序列由键-值序对构成, 每个序对表示一名学生和其所修的课程."
    (MB (C kv = (@ang ,(Rows ((@tup ,:jack ,:15210) cm (@tup ,:jack ,:15213) cm)
                             ((@tup ,:mary ,:15210) cm (@tup ,:mary ,:15213) cm (@tup ,:mary ,:15251) cm)
                             ((@tup ,:peter ,:15150) cm (@tup ,:peter ,:15251) cm)
                             (...)))))
    "我们可以通过使用" (C collect cmp) "来确定每名学生所修的课程, 其中" (C cmp) "是一个字符串的比较函数"
    (MB (C collect cmp kv =
           (@ang ,(Rows ((@tup ,:jack (@seq ,:15210 ,:15213 ...)) cm)
                        ((@tup ,:mary (@seq ,:15210 ,:15213 ,:15251 ...)) cm)
                        ((@tup ,:peter (@seq ,:15150 ,:15251 ...)) cm)
                        (...)))))
    "注意到输出序列是基于键在输入序列中的第一次出现来排序的. 类似地, 每名学生所修课程的次序也和输入序列中的一样.")
   (Sec "18.9" "使用迭代进行聚合")
   (P "迭代是一种基本的算法技术. 它涉及一系列步骤, 一个接一个地进行, 其中每一步变换来自上一步的状态. 迭代是一个本质上顺序的过程.")
   ((Definition "18.19" (C iterate) "和" (C iteratePrefixes))
    "函数" (C iterate) "在一个序列上迭代, 同时累积一个" (Q "累计和") ", 即一个在每一步都改变的结果. "
    "它从一个初始结果和一个序列开始, 并在每一步基于序列的下一个元素更新结果."
    (P "函数" (C iterate) "具有类型签名"
       (CB iterate (@par f : alpha times beta -> alpha) (@par x : alpha) (@par a : SS_beta) : alpha)
       "其中" $f "是一个将一个状态和" $a "的一个元素映射到一个新状态的函数, " $x "是初始状态, " $a "是一个序列.")
    (P (C iterate) "的语义定义如下."
       (MB (C iterate f x a = ,(Cases (list (C x) (If (@abs a) = 0))
                                      (list (C iterate f (@par (@ f x (@ix a 0))) (@par (@ix a 1 ..h (@abs a) - 1)))
                                            "否则")))))
    (P "作为迭代的一个变体, 函数" (C iteratePrefixes) "接受和" (C iterate)
       "相同的参数, 但是返回一个序对, 其中第一个分量是一个序列, 由迭代所计算的所有中间结果构成, 直到但不包括最后一个, "
       "而第二个分量是最终结果. 更精确地说, " (C iteratePrefixes) "可以被刻画为"
       (Prog
        (0 iteratePrefixes f x a =)
        (1 let g (@tup b x) y = (@tup (b ++ (@seq x)) (@ f x y)))
        (1 in iterate g (@tup (@seq) x) a end))
       "{译注: 原文中的" (C (@seq x)) "写作" $x ", 但" (C ++) "的两边都应该是序列.}"))
   ((Example "18.8")
    "函数" (C iterate) "通过为序列的每个元素计算一个结果来计算其最终结果. 具体来说, " (C iterate f x a) "计算结果"
    (C x_i) ", " (C 0 <= i <= n = (@abs a)) ", 其中"
    (Aligned "left center left"
             ((x_0) (=) (x))
             ((x_1) (=) ((@ f x_0 (@ix a 0))))
             ((x_2) (=) ((@ f x_1 (@ix a 1))))
             (() (..v) ())
             ((x_n) (=) ((@ f (@sb x (n - 1)) (@ix a n - 1)))))
    "因此, 表达式"
    (CB iterate f x a)
    "求值为" (C x_n) "."
    (P "表达式"
       (CB iteratePrefixes f x a)
       "执行相同的计算, 并返回" (C (@tup (@seq x_0 ... (@sb x (n - 1))) x_n)) "."))
   ((Example "18.9" "迭代")
    "对于一个长度为" (C 5) "的序列, 迭代将其最终结果计算为"
    (CB iterate f x a = (@ f (@ f (@ f (@ f (@ f x (@ix a 0)) (@ix a 1)) (@ix a 2)) (@ix a 3)) (@ix a 4)) dot)
    "{译注: 原文等号右侧的" $x "写作" $v ", 应为笔误.}"
    (P "例如,"
       (CB iterate ,:+ 0 (@seq 2 5 1 6))
       "返回" (C 14) ", 因为它从整数状态" $0 "开始, 然后将序列的整数元素" (C 2) ", " (C 5) ", " (C 1) "和" (C 6)
       "一个接一个地加到状态上.")
    (P "类似地"
       (CB iterate ,:- 0 (@seq 2 5 1 6))
       "返回" (C (@par (@par (@par 0 - 2) - 5) - 1) - 6 = -14) ".")
    (P "函数"
       (CB iterate ,:+ 0 (@par map zeroWhenEven a) cm)
       "使用了将偶数映射到零的函数" (C zeroWhenEven) ", 它只对于序列" $a "中的奇数求和, 返回" (C 6) "."))
   ((Exercise "18.1" "最右的正数")
    "设计一个算法, 对于一个整数序列中的每个元素, 找到其左边的最右的正数. 如果一个元素的左边没有正的元素, 那么算法为该元素返回"
    (C - inf) "."
    (P "例如, 给定序列"
       (CB (@seq 1 0 -1 2 3 0 -5 7))
       "算法会返回"
       (CB (@seq (- inf) 1 1 1 2 3 3 3) dot)))
   (Solution
    "考虑函数"
    (Prog
     (0 extendPositive (@tup (@tup ell b) x) =)
     (1 if x > 0 then)
     (2 (@tup x (b ++ (@seq ell))))
     (1 else)
     (2 (@tup ell (b ++ (@seq ell)))))
    "这个函数的第一个参数是一个元组, 由" (C ell) ", 即所见到的最后一个正值 (或者" (C - inf) "), 以及一个序列" $b
    "构成. 第二个参数" $x "是一个新元素. 该函数以" (C ell) "扩展序列" $b ", 并返回最近见到的正值, 即若" $x "为正则为" $x
    ", 否则为" (C ell) "."
    (P "使用这个函数, 我们可以对于选择一个给定序列" $a "的每个元素左边的最右的正数的问题给出一个算法:"
       (Prog
        (0 let (@tup ell b) = iterate extendPositive (@tup (- inf) (@seq)) a)
        (0 in b)))
    (P "我们可以使用" (C iteratePrefixes) "更优雅地解决同一个问题. 考虑函数"
       (Prog
        (0 selectPositive (@tup ell x) =)
        (1 if x > 0 then)
        (2 x)
        (1 else)
        (2 ell))
       "这个函数接受" (C ell) ", 即所见到的最后一个正值, 以及" $x ", 即来自序列的新元素, 作为参数. 如果" $x "为正, 那么函数返回"
       $x ", 否则返回" (C ell) ". 现在我们可以对于选择一个给定序列" $a "中每个元素之前的最右的正数的问题给出一个算法"
       (Prog
        (0 let (@tup b ell) = iteratePrefixes selectPositive (@par - inf) a)
        (0 in b))
       "{译注: 原文此处写作" (C (@tup ell b)) ", 但" (C iteratePrefixes) "所返回的序对的第一个分量是序列.}"))
   (Note #:t "迭代和操作的次序"
         "迭代是一种强大的技术, 但是可能成为一把过大的锤子, 特别是当不必要地使用它的时候. 例如, 当对于一个序列中的元素求和时, "
         "我们并不需要以某个特定的次序执行加法操作, 因为加法操作是结合的, 因而它们可以以任何想要的次序执行. "
         "基于迭代的计算和的算法没有利用这个性质, 而是以从左到右的次序计算和. 正如我们接下来将看到的, "
         "我们可以利用结合性来并行地对于一个序列的元素求和.")
   (Sec "18.10" "使用归约进行聚合")
   (Para "归约"
         "术语" (Term "归约") "指的是这样一种计算, 其重复地将一个结合的二元操作应用于一集元素, 直到结果被归约为单一的值. "
         "回忆一下, 结合的操作被定义为允许交换操作的次序的操作.")
   (H4 "结合性")
   ((Definition "18.20" "结合函数")
    "一个函数" (C f : alpha times alpha -> alpha) "是结合的, 如果对于所有类型为" $alpha "的" $x ", " $y "和" $z "有"
    (C (@ f (@ f x y) z) = (@ f x (@ f y z))) ".")
   ((Example "18.10")
    "许多函数是结合的."
    (Ul (Li "自然数上的加法和乘法是结合的, 分别以" $0 "和" $1 "为其幺元.")
        (Li "最小值和最大值也是结合的, 分别以" (C inf) "和" (C - inf) "为幺元.")
        (Li "序列上的" (C append) "函数是结合的, 其幺元为空序列.")
        (Li "集合上的并操作是结合的, 以空集为幺元.")))
   (Note "结合性意味着, 当将" $f "应用于一些值时, 执行应用的次序无关紧要. 结合性并不意味着你可以重排一个函数的参数 (那会是交换性).")
   (Important #:t "浮点操作的结合性"
              "浮点操作一般不是结合的, 因为以不同的次序执行它们可能由于精度的丢失而导致不同的结果.")
   ((Definition "18.21" (C reduce) "操作")
    "在序列ADT中, 我们使用函数" (C reduce) "在一个序列上执行归约, 其将一个结合的二元操作应用于序列的元素, 直到结果被归约为单一的值. "
    "该操作函数具有类型签名"
    (CB reduce (@par f : alpha times alpha -> alpha) (@par id : alpha) (@par a : SS_alpha) : alpha)
    "其中" $f "是一个结合函数, " $a "是序列, 而" (C id) "是" $f "的" (Term "左幺元") ", 即对于所有" (C x elem alpha) "有"
    (C (@ f id x) = x) "."
    (P "当连同一个函数" $f "应用于一个输入序列时, " (C reduce) "返回输入序列相对于" $f "的" (Q "和") ". 事实上, 如果" $f
       "是结合的, 那么这个和等于迭代. 我们可以按照如下方式归纳地定义" (C reduce) "的行为"
       (MB (C reduce f id a =
              ,(Cases (list (C id) (If (@abs a) = 0))
                      (list (C (@ix a 0)) (If (@abs a) = 1))
                      (list (C f (@par ,(Rows (reduce f id (@par (@ix a 0 ..h (@floor (@frac (@abs a) 2)) - 1)) cm)
                                              (reduce f id (@par (@ix a (@floor (@frac (@abs a) 2)) ..h (@abs a) - 1))))))
                            "否则"))))))
   ((Example "18.11" "归约和append")
    "表达式"
    (CB reduce append (@seq) (@seq ,(Str "another") ,(Str "way") ,(Str "to") ,(Str "flatten")))
    "求值为"
    (CB ,(Str "anotherwaytoflatten") dot))
   (Important "函数" (C reduce) "比" (C iterate) "限制更多, 因为它是同一个函数, 但是对于输入有额外的限制 (即" $f "是结合的, 并且"
              (C id) "是一个左幺元). 如果函数" $f "是结合的, 那么我们有"
              (CB reduce f id a = iterate f id a dot))
   ((Exercise "18.2")
    "给出一个示例函数" $f ", 一个左幺元" $x ", 以及一个输入序列" $a ", 使得" (C iterate f x a) "和" (C reduce f x a)
    "返回不同的结果.")
   (Important "尽管我们将仅对于结合函数使用" (C reduce) ", 我们为所有良类型的函数定义了它. 为了恰当地处理非结合的函数, " (C reduce)
              "的规格精确地给出了参数函数" $f "被应用的次序. 例如, 当以浮点加法或者乘法进行归约时, 我们将需要把操作的次序纳入考虑. "
              "因为规格定义了操作被应用的次序, " (C reduce)
              "的每个 (正确的) 实现都必须返回相同的结果: 不论实现中所用算法的细节如何, 结果都是确定性的.")
   ((Exercise "18.3")
    "既然" (C reduce) "和" (C iterate) "对于结合函数是等价的, 那么我们为什么要使用" (C reduce) "呢?")
   (Solution "即便" (C reduce) "和" (C iterate) "的输入-输出行为可能匹配, 它们的代价规格是不同的: 不同于严格顺序的" (C iterate) ", "
             (C reduce) "是并行的. 事实上, 正如我们将在" (Lnk "sec-20" "代价一章") "中看到的, " (C iterate)
             "的跨度对于输入的大小而言是线性的, 而" (C reduce) "的跨度是对数的.")
   (Sec "18.11" "使用扫描进行聚合")
   (Para (Span (C scan) "函数")
         "当我们将自己限制于结合函数时, 函数" (C reduce) "的输入-输出行为可以通过" (C iterate) "来定义. 但是反过来则不成立: "
         (C iterate) "并不总是可以通过" (C reduce) "来定义, 因为" (C iterate)
         "可以使用在序列的前缀上计算出的中间状态的结果, 而" (C reduce)
         "不能, 因为这样的中间状态是不可用的. 我们现在描述一个名为" (C scan)
         "的函数, 它允许使用中间计算的结果, 并且还是并行地这样做.")
   ((Definition "18.22" "函数" (C scan) "和" (C scanI))
    "术语" (Q "扫描") "指的是这样一种计算, 其通过重复地应用一个结合的二元操作来归约一个给定序列的每个前缀. " (C scan) "函数具有类型签名"
    (CB scan (@par f : alpha * alpha -> alpha) (@par id : alpha) (@par a : SS_alpha) : (@par SS_alpha * alpha) cm)
    "其中" $f "是一个结合函数, " $a "是序列, 而" (C id) "是" $f "的左幺元. {译注: 原文的标题中" (C scanI) "写作" (C iScan) ".}"
    (P "表达式" (C scan f id a) "求值为序列" $a "的所有前缀的相对于" $f "的累积" (Q "和") ". 出于这个原因, "
       (C scan) "函数被称为" (Term "前缀和") ". {译注: 原文此处的表达式漏掉了参数" (C id) ".}")
    (P "我们按照如下方式通过" (C reduce) "刻画" (C scan) "的语义."
       (MB (C scan f id a =
              (@par ,(Rows ((@ang reduce f id (@ix a 0 ..h (@par i - 1)) : 0 <= i < (@abs a)) cm)
                           (reduce f id a)))))
       "对于这个定义, 我们假定" (C (@ix a 0 ..h -1) = (@seq)) ".")
    (P "当计算位置" $i "的结果时, " (C scan) "并不包括输入序列在该位置上的元素. 有时包括它是有用的. 为此, 我们定义" (C scanI)
       " (" (Q "I") "代表" (Q "inclusive") ", 即包含的).")
    (P "我们按照如下方式通过" (C reduce) "定义" (C scanI) "的语义."
       (CB scanI f id a = (@ang reduce f id (@ix a 0 ..h i) : 0 <= i < (@abs a)))))
   ((Example "18.12" "扫描")
    "考虑序列" (C a = (@seq 0 1 2)) ". " $a "的前缀是"
    (Ul (Li (C (@seq)) ",")
        (Li (C (@seq 0)) ",")
        (Li (C (@seq 0 1)) ",")
        (Li (C (@seq 0 1 2)) "."))
    (P "一个序列的前缀是该序列的所有从其开头开始的子序列. 空序列是任意序列的一个前缀. 计算" (C scan ,:+ 0 (@seq 0 1 2)) "可以写成"
       (MB (keyword-apply
            Mtable '(#:attr*) '(((columnalign "right center left") (columnspacing "0.3em") (rowspacing "0.5em")))
            (list
             (Mtr (Mtd (C scan ,:+ 0 (@seq 0 1 2))) (Mtd (C =))
                  (Mtd (C (@par ,(Rows ((@ang ,(Rows (reduce ,:+ 0 (@seq) cm)
                                                     (reduce ,:+ 0 (@seq 0) cm)
                                                     (reduce ,:+ 0 (@seq 0 1)))) cm)
                                       (reduce ,:+ 0 (@seq 0 1 2)))))))
             (Mtr (Mtd) (Mtd (C =)) (Mtd (C (@tup (@seq 0 0 1) 3))))))))
    (P "计算" (C scanI ,:+ 0 (@seq 0 1 2)) "可以写成"
       (MB (keyword-apply
            Mtable '(#:attr*) '(((columnalign "right center left") (columnspacing "0.3em") (rowspacing "0.5em")))
            (list
             (Mtr (Mtd (C scanI ,:+ 0 (@seq 0 1 2))) (Mtd (C =))
                  (Mtd (C (@ang ,(Rows (reduce ,:+ 0 (@seq 0) cm)
                                       (reduce ,:+ 0 (@seq 0 1) cm)
                                       (reduce ,:+ 0 (@seq 0 1 2)))))))
             (Mtr (Mtd) (Mtd (C =)) (Mtd (C (@seq 0 1 3)))))))))
   (Note #:t "扫描与归约"
         "既然" (C scan) "可以通过归约来刻画, 有人或许会忍不住争辩说它是冗余的. 事实上并非如此: 正如我们将看到的, 对于每个前缀重复地执行"
         (C reduce) "不是功高效的. 引人注目的是, " (C scan) "可以通过执行本质上和" (C reduce) "相同的功和跨度来实现.")
   ((Example "18.13" "复制扫描")
    "当我们想要沿着序列传递信息时, 扫描是有用的. 例如, 设我们被给予了一个类型为" (C SS_NN)
    "的仅由整数构成的序列, 并被要求返回一个等长的序列, 其中每个元素得到先前的正值, 如果有的话, 否则得到" (C - inf)
    ". 例如, 对于输入" (C (@seq 0 7 0 0 3 0)) ", 结果应该是" (C (@seq (- inf) (- inf) 7 7 7 3)) "."
    (P "我们在" (Lnk "ex-18.1" "之前的一个例子") "中考虑过这个问题, 并呈现了一个基于迭代的算法. 因为该算法使用迭代, 它是顺序的. "
       "但是它必须是顺序的吗? 或许, 存在一个并行算法.")
    (P "我们可以使用一个包含的扫描来解决这个问题, 如果我们可以找到一个完成工作关键部分的组合函数" $f
       ". {译注: 按照上面所给出的结果, 这里需要的是不包含当前位置的" (C scan) ", 而非" (C scanI) ".} 考虑函数"
       (CB selectPositive (@tup x y) = if y > 0 then y else x dot)
       "该函数返回其右边的 (第二个) 参数, 如果它是正的, 否则返回其左边的 (第一个) 参数.")
    (P "要在一次扫描中使用, " (C selectPositive) "必须是结合的. 也就是说, 对于所有的" $x ", " $y "和" $z ", 以下等式应该成立:"
       (CB (@ selectPositive x (@ selectPositive y z)) = (@ selectPositive (@ selectPositive x y) z) dot)
       "对应于" $x ", " $y "和" $z "的符号存在八种可能性. 当" (C z > 0) "时, 等式的左边和右边都产生" $z ". 当" (C z <= 0) "且"
       (C y > 0) "时, 左边和右边都产生" $y ". 最后, 当" (C z <= 0) "且" (C y <= 0) "时, 左边和右边都产生" $x ".")
    (P "要在一次扫描中使用" (C selectPositive) ", 我们还需要其左幺元. 因为对于任意的" $y "有"
       (CB selectPositive (@tup (- inf) y) = y cm)
       (C selectPositive) "的左幺元是" (C - inf) ". {译注: 严格来说, 当" (C - inf < y <= 0) "时, 上式的左边等于" (C - inf)
       "而非" $y ", 所以该等式并不对于任意的" $y "成立.}"))
   (Remark #:t "归约和扫描"
           "并行计算的经验表明, " (C reduce) "和" (C scan)
           "是强大的原语, 它们足以表达序列上的许多并行算法. 在某些方面, 这并不令人惊讶, 因为这些函数允许使用两种重要的算法设计技术: "
           (C reduce) "函数允许表达分而治之算法, 而" (C scan) "函数允许表达迭代算法.")))
(define ch19
  (list
   (Ch "19" "数组序列")
   (P "在" (Lnk "sec-18" "ADT一章") "中, 我们刻画了序列ADT中操作的输入-输出行为. 在本章中, "
      "我们概述这些操作如何可以通过使用数组来实现.")
   (Sec "19.1" "一个参数化的实现")
   (P "正如我们在" (Lnk "sec-18" "ADT一章") "中所描述的, 序列ADT包括一打以上的函数. 尽管有可能通过独立地考虑每个函数来呈现一个实现, "
      "通常只要直接实现一个更小的函数子集就够了, 我们可以将其想成是" (Term "原始函数") ", 然后通过原始函数来实现其余的函数.")
   (P "在本节中, 我们简要描述这样一个实现如何可以基于以下的原始函数进行:"
      (Ul (Li (C nth) ",")
          (Li (C length) ",")
          (Li (C subseq) ",")
          (Li (C tabulate) ",")
          (Li (C flatten) ", 以及")
          (Li (C inject) "和" (C ninject) ".")))
   (P "首先, 我们基于原始函数呈现接口其余部分的一个实现. 然后, 我们在" (SecRef "19.2")
      "描述如何实现原始函数. {译注: 原文此处引用的是第1节, 应为笔误.}")
   ((Algorithm "19.1" "函数" $emp)
    "我们可以直接通过" (C tabulate) "来实现空序列" $emp ":"
    (CB ,$emp = tabulate (@par lambda i dot i) 0 dot))
   ((Algorithm "19.2" (Fun singleton))
    "我们可以直接通过" (C tabulate) "来实现函数" (C singleton) ":"
    (CB singleton x = tabulate (@par lambda i dot x) 1 dot))
   ((Algorithm "19.3" (Fun map))
    "函数" (C map) "相对容易通过" (C tabulate) "来实现:"
    (CB map f a = tabulate (@par lambda i dot (@ f (@ix a i))) (@abs a) dot))
   ((Algorithm "19.4" (Fun append))
    "我们可以直接通过" (C flatten) "来实现" (C append) ":"
    (CB append a b = flatten (@seq a b) dot)
    (P "我们也可以使用" (C tabulate) "来实现" (C append) ". 为此, 我们首先定义一个辅助函数:"
       (Aligned "left left right"
                ((select (@tup a b) =) (lambda i dot) (,(Mspace #:attr* '((width "3em"))) "(19.1)"))
                (() (if i < (@abs a) then (@ix a i)) ("(19.2)"))
                (() (else (@ix b i - (@abs a))) ("(19.3)")))
       "{译注: 原文第一行的等号左侧多写了一个参数" $i ".}")
    (P "我们现在可以将" (C append) "陈述为"
       (CB append a b = tabulate (@par select (@tup a b)) (@par (@abs a) + (@abs b)) dot)))
   ((Algorithm "19.5" (Fun filter))
    "我们可以使用" (C map) "和" (C flatten) "的组合来实现" (C filter)
    ". 基本的想法是将序列中条件成立的元素映射到单元素序列, 将其他元素映射到空序列, 然后进行摊平."
    (P "我们首先定义一个函数, 其" (Q "放瘪") "条件" $f "不成立的元素:"
       (Prog
        (0 deflate f x =)
        (1 if (@par f x) then (@seq x))
        (1 else (@seq))))
    (P "我们现在可以将" (C filter) "写成" (C flatten) ", " (C map) "和" (C deflate) "的一个相对简单的应用."
       (Prog
        (0 filter f a =)
        (1 let b = map (@par deflate f) a)
        (1 in flatten b end))))
   ((Algorithm "19.6" (Fun update))
    "我们可以通过" (C tabulate) "来实现函数" (C update) ":"
    (Prog
     (0 update a (@tup i x) =)
     (1 tabulate (@par lambda j dot if i = j then x else (@ix a j)))
     (4.6 (@abs a)))
    "{译注: 原文中的" (C (@ix a j)) "写作" (C (@ix a i)) ", 应为笔误.}")
   ((Algorithm "19.7" "函数" (C isEmpty) "和" (C isSingleton))
    "通过使用" (C length) "函数, 空和单元素的检查是简单的:"
    (Prog
     (0 isEmpty a =)
     (1 (@abs a) = 0)
     ()
     (0 isSingleton a =)
     (1 (@abs a) = 1)))
   ((Algorithm "19.8" (Fun iterate))
    "我们可以通过简单地从左到右在序列上进行迭代来实现迭代."
    (Prog
     (0 iterate f x a =)
     (1 if (@abs a) = 0 then)
     (2 x)
     (1 else if (@abs a) = 1 then)
     (2 (@ f x (@ix a 0)))
     (1 else)
     (2 iterate f (@par (@ f x (@ix a 0))) (@ix a 1 ... (@abs a) - 1))))
   ((Algorithm "19.9" (Fun reduce))
    "我们可以使用分而治之的策略来实现" (C reduce) "."
    (Prog
     (0 reduce f id a =)
     (1 if (@abs a) = 0 then)
     (2 id)
     (1 else if (@abs a) = 1 then)
     (2 (@ix a 0))
     (1 else)
     (2 let)
     (3 mid = (@ floor ((@abs a) / 2)))
     (3 (@tup b c) = (@tup (@ix a 0 ... mid - 1) (@ix a mid ... (@abs a) - 1)))
     (3 (@tup rb rc) = (@par reduce f id b) // (@par reduce f id c))
     (2 in)
     (3 (@ f rb rc))
     (2 end)))
   ((Algorithm "19.10" "使用收缩的扫描")
    "我们将在" (SecRef "27.3")
    "更详细地涵盖扫描. 但是出于完整性, 我们在下面呈现一个实现. 简单起见, 我们假定序列的长度是二的幂, 尽管这不难去除."
    (Prog
     (0 "(* 假定:" (@abs a) "是二的幂. *)")
     (0 scan f id a =)
     (1 case (@abs a))
     (1 \| 0 => (@tup (@seq) id))
     (1 \| 1 => (@tup (@seq id) (@ix a 0)))
     (1 \| n =>)
     (2 let)
     (3 a^ = (@ang (@ f (@ix a 2 i* i) (@ix a 2 i* i + 1)) : 0 <= i < n / 2))
     (3 (@tup r t) = scan f id a^)
     (2 in)
     (3 (@tup (@ang p_i : 0 <= i < n) t) cm "其中" p_i =
        ,(Cases (list (C (@ix r i / 2)) (Txt "若&nbsp;" $i "&nbsp;为偶数"))
                (list (C (@ f (@ix r i / 2) (@ix a i - 1))) "否则")))
     (2 end)))
   (Sec "19.2" "实现原始函数")
   (P "为了高效地支持原始操作, 我们将一个序列表示为一个可能更大的数组之中所包含的一个数组段 (也称为切片), 连同少许额外的信息. "
      "更精确地说, 一个序列被表示为:"
      (Ul (Li "一个元素的数组, 其包含序列中的元素 (但是可能还有更多),")
          (Li "一个" (Q "左") "位置和一个" (Q "右") "位置, 其指示切片的边界, 即数组中 (按次序) 包含序列元素的一个连续区段的开头和结尾.")))
   ((Algorithm "19.11" (Fun nth))
    "使用数组, 索引到任何位置都只需要一次简单的数组访问, 可以以常数的功和跨度达成.")
   ((Algorithm "19.12" (Fun length))
    "因为我们知道对应于序列的数组切片的边界位置, 我们可以使用简单的算术以常数的功和跨度计算长度.")
   ((Algorithm "19.13" (Fun subseq))
    "取一个序列的子序列需要确定新切片的边界. 我们并不需要复制边界之内的数组元素. 因此, 该操作需要基本的算术, 因而可以以常数的功和跨度完成.")
   ((Algorithm "19.14" (Fun tabulate))
    "考虑一个具有如下形式的对" (C tabulate) "的调用:"
    (CB tabulate f n dot)
    "为了构造长度为" $n "的序列, 我们分配一个具有" $n "个元素的新数组, 在每个位置" $i "上求值" $f ", 并将结果写入数组的位置" $i "."
    (P "因为函数" $f "可以在每个元素上独立地并行求值, 该操作具有和函数" $f
       "本身相同的跨度 (在所有位置上取最大值), 而总的功是在每个位置上求值" $f "所需的功之和."))
   ((Algorithm "19.15" (Fun flatten))
    "考虑一个具有如下形式的对" (C flatten) "的调用:"
    (CB flatten a cm)
    "其中" $a "是一个序列的序列."
    (P "为了计算结果序列, 我们首先将" $a "的每个元素映射到其长度; 令" (C ell) "为所得的序列. 然后我们执行扫描" (C scan ,:+ 0 ell)
       ". 这个计算为" $a "的每个元素返回其在" (C flatten) "的结果序列中的位置. 最后, 我们分配一个可以容纳" $a
       "中诸序列的所有元素的数组, 并将" $a "的每个元素并行地写入其相应的段.")
    (P (C scan) "的代价是" (C (@ O (@abs a))) "的功和" (C (@ O (lg (@abs a)))) "的跨度. 最终写入每个元素的代价需要"
       (C (@ O ,(Norm $a))) "的功以及常数的跨度, 其中"
       (C ,(Norm $a) = (@sum (i = 0) ((@abs a) - 1)) (@abs (@ix a i))) ". 因此总的功是" (C (@ O ((@abs a) + ,(Norm $a)))) ", 而跨度是"
       (C (@ O (lg (@abs a)))) "."))
   ((Algorithm "19.16" (Fun inject))
    "考虑一个具有如下形式的对" (C inject) "的调用:"
    (CB inject a b cm)
    "其中" $a "是一个长度为" $n "的序列, 而" $b "是一个由" $m "个更新构成的序列."
    (P "为了将更新注入到序列之中, 我们从" $a "创建一个新数组" (C aa) ", 其中对于所有的" (C 0 <= i < (@abs a)) "有"
       (C (@ix aa i) = (@tup (@ix a i) (@abs b))) ". {译注: 原文中的" (C (@abs b)) "写作" (C (@abs a))
       ", 但初始的第二分量需要大于" $b "中的所有位置.} 然后我们将" $b "中所有的更新并行地" (Q "注入") "到" (C aa) "之中. 为了处理位置" $k "上的每个具有形式" (C (@tup j v))
       "的更新, 我们执行一个原子更新操作, 其按照如下方式进行."
       (Prog
        (0 atomicWrite aa b k =)
        (1 "原子地执行:")
        (2 (@tup j v) <- (@ix b k))
        (2 (@tup w i) <- (@ix aa j))
        (2 if k < i then)
        (3 (@ix aa j) <- (@tup v k)))
       "这个更新操作保证, 在可能的许多冲突的操作之中, 更新序列中的第一个 (最左边的) 获胜并被转移到结果; 其他的更新要么没有发生, 要么被覆写. "
       "在所有更新完成之后, 我们取" (C aa) ", 并创建另一个仅由每个元素的值分量构成的数组.")
    (P "在所有的更新均匀随机地发生的假设之下, 有可能证明, 对于一个被" $d "个更新作为目标的位置, 其更新的次数在期望上是"
       (C (@ O (lg d))) ", 而总的功是" (C (@ O (n + m))) ". 注意到" (C d <= m) ", 因此" (C (@ O (lg m)))
       "的跨度也是一个像样的上界, 但是正如我们将看到的, 在许多情形下" $d " (即度) 是常数."))
   ((Algorithm "19.17" (Fun ninject))
    "考虑一个具有如下形式的对" (C ninject) "的调用:"
    (CB ninject a b cm)
    "其中" $a "是一个要向其中注入更新的序列, 而" $b "是更新."
    (P "为了将更新注入到序列之中, 我们制作数组" $a "的一份副本, 然后使用一个原子写操作来独立地并行写入或者说" (Q "注入")
       "每个更新. 原子写操作的每个实例原子地更新所复制的数组的相关元素. 假定每个原子写操作需要常数的功, "
       "这个实现需要对于更新的数目而言线性的功以及常数的跨度."))
   (Remark #:t "良性作用"
           "在实现原始函数时, 我们谨慎地使用了副作用 (内存更新). 因为这些副作用对于程序员来说是不可见的, 该ADT仍然是纯函数式的, "
           "因而对于并行是安全的. 诸如此类对于纯粹性没有影响的作用有时被称为" (Term "良性作用") ".")))
(define aps_p5 (append ch17 ch18 ch19))
