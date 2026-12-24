#lang racket
(provide aps_p11)
(require "aps_defs.rkt")
;names that the notation of C reads as operators, constants or keywords
(define :union (item '(@it "union")))
(define :empty (item '(@it "empty")))
(define :val (item '(@it "val")))
(define ditto (Mo "&Prime;"))
;(str "jack") is the string constant 'jack'
(define (str s)
  (Mtext #:attr* '((mathvariant "monospace")) (string-append "'" s "'")))
;(stack x ...) puts formulas under each other, to be placed inside fences
(define (stack . x*)
  (keyword-apply
   Mtable '(#:attr*) '(((columnalign "left") (rowspacing "0.2em")))
   (map (lambda (x) (Mtr (Mtd x))) x*)))
(define (Disp x)
  `(mstyle ((displaystyle "true")) ,x))
;trees with labels such as (e,2): (Tree w h ((name x y label) ...) ((a b opt ...) ...))
(define (node name x y label #:rx [rx 22])
  (list name x y '#:label label '#:rx rx '#:ry 15))
(define size-nodes
  (list (node 'r 130 20 (C r cm 8))
        (node 'b 80 70 (C b cm 5))
        (node 's 190 70 (C s cm 2))
        (node 'a 30 120 (C a cm 1))
        (node 'm 120 120 (C m cm 3))
        (node 't 242 120 (C t cm 1))
        (node 'f 80 170 (C f cm 1))
        (node 'n 160 170 (C n cm 1))))
(define ch39
  (list
   (Ch "39" "Treap")
   (P (Lnk "sec-38" "上一章") "中呈现的参数化数据结构确立了一个有趣的观察: 为了实现BST ADT, 我们只需要提供"
      (C joinMid) "的一个实现.")
   (P "在本章中, 我们基于一种被称为" (Term "Treap") " (tree heap, 即树堆) 的数据结构来实现"
      (Lnk "adt-38.1" "38.1") "的接口. 我们表明" (C joinMid) "以及基于它的" (C split) "花费"
      (C (@ O (log n))) "的功 (以及跨度).")
   (P "Treap通过维持概率上平衡的BST来达成其效率. 在许多平衡的BST数据结构之中, Treap很可能是最简单的, "
      "但是, 既然它们是随机化的, 它们只保证近似的平衡, 尽管是以高概率.")
   (Sec "39.1" "Treap的性质")
   (P "Treap背后的想法是将每个键与一个随机选取的优先级关联起来. 然后, 除了维持键上的BST性质之外, "
      "treap还维持这些优先级上的一个" (Q "堆序") ". 这个堆序和你在学习二叉堆时可能见过的一样, 由此产生了"
      (Q "Tree Heap") "这个名字, 或者缩写为" (Q "Treap") ".")
   ((Definition "39.1" "Treap")
    "一个Treap是一棵集合" $K "上的二叉搜索树, 连同每个键的一个" (Term "优先级") ", 由"
    (CB p : KK -> ZZ)
    "给出, 其除了满足键" $K "上的BST性质之外, 还满足优先级" (C (@ p k) cm k elem K) "上的" (Em "堆性质")
    ". 特别地, 对于树的每个具有父结点" $v "的内部结点" $u ", 有"
    (CB (@ p (@ k v)) >= (@ p (@ k u)))
    "其中" (C (@ k v)) "表示一个结点的键. 这只是说, 父结点的优先级大于其子结点的优先级.")
   ((Example "39.1")
    "以下的键-优先级序对" (C (@tup k (@ p k)))
    (CB (@tup a 3) cm (@tup b 9) cm (@tup c 2) cm (@tup e 6) cm (@tup f 5))
    "其中键是按字母表排序的, 构成了以下的Treap:"
    (graph 260 140
           (list (node 'b 100 20 (C b cm 9))
                 (node 'a 45 70 (C a cm 3))
                 (node 'e 155 70 (C e cm 6))
                 (node 'c 100 120 (C c cm 2))
                 (node 'f 210 120 (C f cm 5)))
           '((b a) (b e) (e c) (e f)))
    "因为" $9 "大于" $3 "和" $6 ", 而" $6 "大于" $2 "和" $5 ".")
   (Para "分配优先级"
         "那么, 我们如何分配优先级呢? 正如我们在上面的非正式讨论中简短地提示过的, 事实证明, 如果优先级是随机选取的, "
         "那么树以高概率保证是接近平衡的, 即高度为" (C (@ O (lg (@abs S))))
         ". 我们不久将会表明这一点. 既然我们使用函数" (C (@ p cdot)) "来生成优先级, "
         "我们假定它是一个随机函数 (即对于一个给定的键它总是返回相同的整数, 但是返回哪个值是随机的).")
   (P "我们将" (Em "假定优先级是唯一的") ", 即每个不同的键都映射到一个唯一的优先级. "
      "这对于本章所给出的算法和界而言并不是必要的, 但是它简化了描述和分析.")
   (Para "Treap类型"
         "在我们的讨论中, 我们将使用以下的递归类型作为基于treap的BST类型的定义."
         (TypeDef (type TT) (TLeaf) (TNode of (@par TT times KK times ZZ times TT)))
         "其中" (C TNode) "类型由一个4元组" (C (@tup L k p R)) "构成, " $L "为左子结点, " $k "为键, " $p
         "为优先级, 而" $R "为右子结点. 我们使用" (C TLeaf) "和" (C TNode)
         "来将它们和参数化树接口中的" (C Leaf) "和" (C Node) "区分开来.")
   ((Exercise "39.1")
    "证明, 如果优先级是唯一的, 那么恰存在一个满足Treap性质的树结构.")
   (Sec "39.2" "Treap的高度分析")
   (P "我们可以通过将Treap的结构和快速排序的递归树联系起来以分析Treap的高度, 而后者是"
      (Lnk "sec-36" "我们已经研究过的") ".")
   ((Algorithm "39.2" "生成Treap的快速排序")
    "以下的快速排序变体生成一个treap. 这个算法和我们之前的快速排序几乎相同, 只是它使用" (C Node) "而不是"
    (C append) ", 并且因为它生成的是由唯一的键构成的treap, 该算法只保留一个等于枢轴的键."
    (Prog #:n #t
          (0 qsTree a =)
          (1 if (@abs a) = 0 then TLeaf)
          (1 else let)
          (3 k = "使得 " (@ p k) " 最大的键 " k elem a)
          (3 L = (@ang x elem a \| x < k))
          (3 R = (@ang x elem a \| x > k))
          (3 (@tup L^ R^) = (@par qsTree L) // (@par qsTree R))
          (2 in)
          (3 TNode (@tup L^ k (@ p k) R^))
          (2 end)))
   (P "由" (C (@ qsTree a)) "生成的树即序列" $a "的Treap. 这可以通过归纳看出. 它对于基本情形为真. "
      "现在根据归纳假定它对于两个递归调用所返回的树为真. 那么, 主调用所返回的树也是一个Treap, 因为枢轴" $k
      "具有最高的优先级, 因此被正确地放置在根处, 子树根据归纳处于堆序之中, 又因为" $L "中的键小于枢轴, 而" $R
      "中的键大于枢轴, 所以这棵树具有BST性质. {译注: 原文此处将" $k ", " $L ", " $R "分别写作" $x ", " $l ", " $r
      ", 与算法不符.}")
   (P "基于这个同构, 我们可以用快速排序的递归深度来界定Treap的高度. 回忆一下, 在研究" (Lnk "sec-35" "次序统计量问题")
      "时我们证明了如果我们随机地选取优先级, 那么递归深度以高概率为" (C (@ O (lg n)))
      ". 基于这一事实, 并使用" (Lnk "sec-30.2.1" "并界") ", 我们接着证明了快速排序的递归 (枢轴) 树的深度"
      (Lnk "sec-36.2.2.2" "以高概率是对数的, 即" (C (@ O (lg n)))) ". 因此, 我们得出结论, 一个Treap的高度以高概率为"
      (C (@ O (lg n))) ".")
   (Sec "39.3" "Treap数据结构")
   (P "我们现在已经准备好用Treap来实现" (Lnk "adt-38.1" "38.1") "的ADT了. 特别地, 我们需要一个用于" (C joinMid)
      "函数的算法. 它必须维持Treap的不变量. 我们将" (C size)
      "函数的实现推迟到下一章讨论扩充树的时候. 我们对于参数化BST ADT的Treap实现定义如下.")
   ((DataStructure "39.3" "Treap")
    (Lnk "adt-38.1" "38.1") "的ADT的一个实现."
    (Prog
     (0 type KK)
     (0 type TT = TLeaf \| TNode of (@par TT times KK times ZZ times TT))
     (0 type EE = Leaf \| Node of (@par TT times KK times TT))
     ()
     (0 priority T =)
     (1 case T of)
     (2 TLeaf => - inf)
     (1.5 \| (@ TNode L k p R) => p)
     ()
     (0 (@ join T_1 (@tup k p) T_2) : TT times (@par KK times ZZ) times TT -> TT =)
     (1 if (@par p > (@ priority T_1)) ^^ (@par p > (@ priority T_2)) then)
     (2 (@ TNode T_1 k p T_2))
     (1 else if (@par (@ priority T_1) > (@ priority T_2)) then)
     (2 case T_1 of (@ TNode L_1 k_1 p_1 R_1))
     (3 => (@ TNode L_1 k_1 p_1 (@ join R_1 (@tup k p) T_2)))
     (1 else)
     (2 case T_2 of (@ TNode L_2 k_2 p_2 R_2))
     (3 => (@ TNode (@ join T_1 (@tup k p) L_2) k_2 p_2 R_2))
     ()
     (0 expose T : TT -> EE =)
     (1 case T of)
     (2 TLeaf => Leaf)
     (1.5 \| (@ TNode L k _ R) => (@ Node L k R))
     ()
     (0 joinMid T : EE -> TT =)
     (1 case T of)
     (2 Leaf => TLeaf)
     (1.5 \| (@ Node L k R) => (@ join L (@tup k (@ p k)) R))))
   (Para "join算法"
         "我们现在考虑" (C (@ join T_1 (@tup k p) T_2)) "的算法. 这里" $p "是键" $k "的优先级. 由于" (C joinMid)
         "的要求, 可以保证" (C T_1 < k < T_2) ", 并且我们假定" $T_1 "和" $T_2
         "每个都满足treap的不变量 (即都是BST, 并且优先级处于堆序之中). 为了在结果上维持treap的不变量, "
         "我们不仅需要维持BST的次序, 还需要维持堆性质. 在以下的讨论中, 我们将一棵树的优先级称作其根的优先级 (如果它是一个结点), 或者"
         (C - inf) " (如果它是一个叶). 辅助函数" (C (@ (@tt "priority") T)) "使用" (C (@ O 1)) "的功返回这个优先级.")
   (P "为了维持堆性质, 该算法首先检查是否" (Q "幸运") ", 即优先级" $p "已经大于" $T_1 "和" $T_2
      "的优先级. 在这种情形下, 它可以直接造一个结点, 然后就完成了. 如果不是, 那么它需要检查" $T_1 "和" $T_2
      "哪个的优先级更高, 因为具有更高优先级的那一个的根需要成为总体的根. 在第一种情形下, "
      (C (@ priority T_1) > (@ priority T_2)) ". 在这种情形下, 既然该优先级不是负无穷, 我们知道" $T_1
      "是一个结点 (而不是叶), 令" (C (@tup L_1 k_1 p_1 R_1)) "为其内容 (我们不需要匹配" (C TLeaf) "). 键" $k_1
      "需要在根处, 因为它具有最高的优先级, 而" $L_1 "需要是其左子结点, 因为所有其他的键都大于" $k_1 ". 这给我们留下了"
      $R_1 ", " $k "和" $T_2 ". 这些可以直接用" (C (@ join R_1 (@tup k p) T_2))
      "递归地join起来. {译注: 原文此处写作" (C (@ join R_1 k p T_2)) ", 与代码不符.} 我们知道" (C R_1 < k < T_2)
      ", 所以参数是合法的. 当" (C (@ priority T_1) < (@ priority T_2)) "时存在一个对称的情形.")
   (Para "join的代价"
         "计算join的代价是直接的. 特别地, 在每一步, 它要么结束, 要么在" $T_1 "中往下走一层, 要么在" $T_2
         "中往下走一层. 在每种情形下, 递归调用之前的功都是常数. 因此, " (C join) "总体的功以" (C (@ h T_1) + (@ h T_2))
         "为界. 正如已经陈述的, 一个treap " $T " 的高度以高概率以" (C (@ O (log (@abs T))))
         "为界. 这意味着join的代价以高概率为"
         (C (@ O (log (@abs T_1) + log (@abs T_2))) = (@ O (@ log ((@abs T_1) + (@abs T_2))))) ".")
   (Para "split的代价"
         "我们现在基于我们对于" (C joinMid) "的实现来分析" (Lnk "alg-38.3" (C split) "算法") "的代价.")
   (P "我们注意到" (C split) "算法遍历树, 每层访问一次. 现在, 在每一层它做常数的功, 外加" (C joinM)
      "的功. 然而, 注意到在" (C (@ joinM L_r k^ R)) " (或者" (C (@ joinM L k^ R_l)) ") 中所用的键" (C k^)
      "具有比两棵树" $L_r "和" $R "中的任何一棵都更高的优先级. 这是因为在输入树中, 它在两棵子树之上, "
      "根据treap的不变量它必然具有更高的优先级. 因此, 上面所描述的" (C join) "将花费常数的功" --
      "它只需要检查该键的优先级大于两棵树的优先级, 成功之后就可以立即造出treap结点. 因此, " (C split)
      "中每个递归调用的总体代价是常数, 而" (C (@ split T)) "的总体代价是" (C (@ O (@ h T))) ", 其以高概率为"
      (C (@ O (log (@abs T)))) ". {译注: 原文此处将" (C (@ h T)) "写作" (C (@ h (@abs T))) ".}")))
(define ch40
  (list
   (Ch "40" "扩充二叉搜索树")
   (P "在我们到目前为止关于BST的讨论中, 我们在每个结点内只存储了左右子结点, 键, 以及某种平衡信息 (对于treap而言即优先级). "
      "在许多情形下, 我们希望用更多的信息来扩充树结点. 在本章中, 我们描述如何用这样的附加信息来扩充BST结点, "
      "例如附加的值, 子树的大小, 以及子树的其他聚合值, 诸如键之和.")
   (Sec "40.1" "用值来扩充")
   (P "或许最简单的扩充形式涉及在BST中将一个值和每个键一起存储. 这允许我们表示从每个键到一个关联的值的映射. "
      "这样的映射有时被称为字典, 表, 或者键值存储.")
   (P "实现用值扩充的BST是直接的. 首先, 我们在每个结点中将值和其键一起存储. 我们经常将其称为键值对. "
      "然后, 我们的许多函数将会使用键值对作为参数. 在某些情形下, 我们可能需要改变函数的类型. 例如, "
      (C find) "和" (C split) "现在很可能会返回一个可选的值而不是一个布尔值.")
   (P "表的一个完整接口由" (Lnk "sec-42" "表的一章") "给出.")
   (Sec "40.2" "用大小来扩充")
   (P "作为一种更复杂的扩充, 我们可能想要将树中的每个结点和一个大小字段关联起来, "
      "它告诉我们以该结点为根的子树中有多少个键.")
   ((Example "40.1")
    "BST的一个例子, 其中键按字典序排序, 并且结点以子树的大小扩充."
    (graph 270 190 size-nodes
           '((r b) (r s) (b a) (b m) (s t) (m f) (m n))))
   (Para (Span "以" (C (@ O 1)) "的功得到大小")
         "为了实现以大小扩充的树, 我们可以在每个结点处保存一个" (C size) "字段, 并在创建结点时计算其大小. "
         "为了在我们的树数据结构 (例如treap) 中支持这个字段, 我们可以确保每个树结点都有一个大小字段. 例如, "
         "对于treap而言, 一个结点可以定义为"
         (TypeDef (type TT) (TLeaf) (TNode of (@par TT times KK times ZZ times ZZ times TT)))
         "其中" (C TNode) "类型由一个5元组" (C (@tup L k p n R)) "构成, " $L "为左子结点, " $k "为键, " $p "为优先级, "
         $n "为大小, 而" $R "为右子结点. 那么, 我们可以用" (C (@ O 1)) "的功读取大小, 如:"
         (Prog
          (0 size T =)
          (1 case T of)
          (2 TLeaf => 0)
          (1.5 \| (@ TNode _ _ _ n _) => n)))
   (P "每当我们创建一个新的结点时, 我们可以计算其大小, 办法是将两棵子树的大小相加, 再为结点自身加上一. "
      "对于treap, 我们可以定义"
      (Prog
       (0 makeNode (@tup L k p R) =)
       (1 (@ TNode L k p ((@ size L) + (@ size R) + 1) R)))
      "然后, 在" (Lnk "ds-39.3" "Treap的join算法") "中, 我们可以将" (C (@ TNode cdot cdot cdot cdot)) "的三次出现替换为"
      (C makeNode) ". 这就是需要做的唯一改变.")
   (SSec "40.2.1" "例子: BST中的rank和select")
   (P "设想我们希望用以下的附加函数来扩展" (Lnk "adt-37.7" "BST ADT") "."
      (Ul (Li "函数" (C rank T k) "返回键" $k "在树中的秩, 即" $T "中小于或等于" $k "的键的数目.")
          (Li "函数" (C select T i) "返回" $T "中秩为" $i "的键."))
      "{译注: 原文将以上两处的" $T "写作" $t ".}")
   (P "这样的函数出现于许多应用之中.")
   ((Algorithm "40.1" "rank和select")
    "如果我们有办法计数一棵子树中结点的数目, 那么我们可以轻易地实现" (C rank) "和" (C select)
    "函数. 下面的算法给出了使用一个计算树的大小的操作的实现, 对于树" $T "该操作写作" (C (@abs T)) "."
    (Prog #:n #t
          (0 rank T k =)
          (1 case expose T of)
          (2 Leaf => 0)
          (1.5 \| Node (@tup L k^ R) =>)
          (3.5 case compare (@tup k k^) of)
          (4.5 Less => rank L k)
          (4 \| Equal => (@abs L) + 1)
          (4 \| Greater => (@abs L) + 1 + (@par rank R k)))
    (Prog #:n #t
          (0 select T i =)
          (1 case expose T of)
          (2 Leaf => "抛出异常 " (@rm "OutOfRange"))
          (1.5 \| Node (@tup L k R) =>)
          (3.5 case compare (@tup i ((@abs L) + 1)) of)
          (4.5 Less => select L i)
          (4 \| Equal => k)
          (4 \| Greater => select R (@par i - (@abs L) - 1))))
   (Para (Span (C rank) "和" (C select) "的代价")
         "对于像Treap这样的平衡树, " (C rank) "和" (C select)
         "函数需要对数的跨度, 但是需要线性的功, 因为计算一棵子树的大小花费的时间与子树的大小呈线性关系. 然而, "
         "如果我们扩充树, 使得在每个结点处我们都存储以该结点为根的子树的大小, 那么功就变成对数的了, "
         "因为我们可以用常数的功找到一棵子树的大小.")
   ((Example "40.2")
    "BST的一个例子, 其中键按字典序排序, 并且结点以子树的大小扩充. 由" (C rank (@tup T n)) "和" (C select (@tup T 5))
    "所探索的路径被突出显示. {译注: 原文写作" (C select (@tup T 4)) ", 但是根据" (ERef "算法" "40.1")
    ", " $n "的秩为" $5 ", 而" (C select (@tup T 4)) "的搜索止于" $m ".}"
    (graph 270 190 size-nodes
           '((r b #:color "red" #:width 3) (r s) (b a) (b m #:color "red" #:width 3) (s t) (m f)
                                           (m n #:color "red" #:width 3))))
   ((Exercise "40.1")
    "考虑函数" (C (@ splitRank t i)) ", 其将树" $t "分裂为两棵并返回树" $t_1 "和" $t_2 ", 使得" $t_1 "包含所有秩小于"
    $i "的键, 而" $t_2 "包含所有秩大于或等于" $i "的键. 例如, 这样的函数可以被用来在不完美平衡的树上编写分而治之算法. "
    "通过写出其伪代码来描述如何实现算法" (C splitRank) ", 并分析其功和跨度.")
   (Sec "40.3" "用归约值来扩充")
   (P "为了计算BST中键的基于秩的性质, 我们扩充了BST, 使得每个结点存储其子树的大小. 更一般地, "
      "我们可能想要将每个结点和一个" (Term "归约值") "关联起来, 其由用户所指定的结合性函数" $f
      "对于以该结点为根的子树进行归约计算而来. 一般来说, 对于归约值可以如何计算并没有限制, "
      "它们可以基于键, 也可以基于扩充树所用的附加值. 为了计算归约值, 我们只是将二叉搜索树的每个结点" $u
      "和其子树的归约值一起存储 (即" $u "的所有后代的归约值之和, 可能也包括" $u "自身处的值).")
   ((Example "40.3")
    "以下的图在左边展示了一棵带有键值对的树, 在右边展示了扩充后的树, 其中每个结点额外地维持了其子树之和."
    (graph 540 140
           (list (node 'e 125 20 (C e cm 2))
                 (node 'c 75 70 (C c cm 1))
                 (node 'g 175 70 (C g cm 5))
                 (node 'a 25 120 (C a cm 3))
                 (node 'd 125 120 (C d cm 2))
                 (node 'e2 420 20 (C e cm 2 cm 13) #:rx 34)
                 (node 'c2 365 70 (C c cm 1 cm 6) #:rx 30)
                 (node 'g2 475 70 (C g cm 5 cm 5) #:rx 30)
                 (node 'a2 315 120 (C a cm 3 cm 3) #:rx 30)
                 (node 'd2 415 120 (C d cm 2 cm 2) #:rx 30))
           '((e c) (e g) (c a) (c d) (e2 c2) (e2 g2) (c2 a2) (c2 d2))
           (:seg 208 65 326 65 #:arrow? #t)
           (:math 262 50 "扩充"))
    "根处的和 (" (C 13) ") 是树中所有值之和 (" (C 3 + 1 + 2 + 2 + 5) "). 它也是其两个子结点的归约值 (" $6 "和" $5
    ") 以及其自身的值" $2 "之和.")
   (P "一棵树中每个归约值的值都可以计算为其两个子结点之和, 加上存储于该结点处的值. 这意味着我们可以维持这些归约值, "
      "只需每当创建一个结点时取这三个值的" (Q "和")
      ". 因此, 我们可以通过改变创建结点的方式来改变一个数据结构以支持归约值. 在这样的数据结构中, "
      "如果我们用于归约的函数执行常数的功, 那么该数据结构的功和跨度的界不受影响.")
   (P "对于Treap结构 (或者任何其他的平衡树结构) 的改变和我们用大小来扩充时所做的非常类似. 特别地, 我们会改变"
      (C TNode) "的类型以包括归约值. 然后, 我们会添加一个用于提取它的函数. 如果树是空的, 它会返回" $f "的恒等元素" $I
      ". 最后, 我们会修改我们的" (C makeNode) "函数以应用" $f
      ". 注意到, 要让归约值有意义, 我们需要在每个结点处既存储一个值, 也存储子树中所有这样的值的归约值. 假定值具有类型"
      :val ", 我们可以将树结点改变为:"
      (TypeDef (type TT) (TLeaf)
               (TNode of (@par TT times KK times ZZ times ZZ times ,:val times ,:val times TT)))
      "其中" (C TNode) "类型现在由一个7元组" (C (@tup L k p n v r R)) "构成, " $L "为左子结点, " $k "为键, " $p "为优先级, "
      $n "为大小, " $v "为值, " $r "为归约值, 而" $R "为右子结点. 那么, 对于代码的改变就只是:"
      (Prog
       (0 reducedVal T =)
       (1 case T of)
       (2 TLeaf => I)
       (1.5 \| (@ TNode _ _ _ _ _ r _) => r)
       ()
       (0 makeNode (@tup L k v p R) =)
       (1 let r = (@ f (@ reducedVal L) (@ f v (@ reducedVal R))))
       (2.75 s = (@ size L) + 1 + (@ size R))
       (1 in (@ TNode L k p s v r R) end)))
   (Note "这个想法可以用于任何的二叉搜索树, 而不仅仅是Treap. 我们只需要替换用于创建结点的函数, "
         "使得在它创建结点的同时, 也计算该结点的归约值, 办法是将子结点的归约值和结点自身的值相加.")
   (Remark "在二叉搜索树的一个命令式实现中, 当一个子结点被 (破坏性地) 更新时, "
           "从被修改的结点到根的路径上的诸结点的归约值都必须重新计算.")))
(define ch41
  (list
   (PartH "X" "集合和表")
   (Ch "41" "集合")
   (P "集合既是一种数学结构, 也是由许多编程语言所支持的一种抽象数据类型. 本章呈现了一个用于有限集合的ADT, "
      "其元素取自一个固定的论域, 以及若干代价模型, 包括一个基于" (Lnk "sec-37" "平衡二叉搜索树") "的代价模型.")
   (Sec "41.1" "动机")
   (Blockquote
    (P (Q "一个" (Em "集合") "是将我们的感知或者我们的思维的确定的, 不同的对象汇集为一个整体" --
          "这些对象被称为该集合的" (Em "元素") "."))
    (P "Georg Cantor, 出自" (Q "Contributions to the founding of the theory of transfinite numbers") "."))
   (P "集合论由Georg Cantor创立于十九世纪下半叶, 是数学中最重要的进展之一. 从它之中产生了可数无限集合与不可数无限集合的概念, "
      "并最终产生了计算不可判定性的理论, 即诸如" $lambda
      "演算或Turing机这样的计算机制不能计算所有的函数. 集合论也构成了其他数学分支可以形式化于其上的基础. "
      "早期的集合论, 有时被称为朴素集合论, 允许任何东西处于一个集合之中. 这导致了若干悖论, 例如Russell的著名悖论:"
      (CB "令 " R = (@cur x \| x notin x) cm " 则 " R elem R <=> R notin R dot)
      "这样的悖论由公理集合论的发展解决. 一般在这样的理论中, 一个集合的可能元素的论域需要从原始的概念 (例如整数或实数) 出发, "
      "通过使用各种复合规则 (例如笛卡尔积) 来构建.")
   (P "我们在本书中的目标比试图理解集合论及其许多有趣的意涵要谦逊得多. 在这里, "
      "我们只是认识到在算法设计中集合就其本身而言就是一种非常有用的数据类型, 而且在构建更复杂的数据类型 (例如图) 时也是如此. "
      "此外, 特定种类的集合, 例如映射 (或者说表), 本身也非常有用, 因此值得拥有自己的接口. 我们"
      (Lnk "sec-42" "在下一章中") "讨论表.")
   (P "其他的章节涵盖了可以用来实现集合和表的接口的" (Lnk "sec-37" "二叉搜索树") "和" (Lnk "sec-47" "散列")
      "上的数据结构. 集合和表的应用包括" (Lnk "sec-52" "图") ". 我们注意到" (Lnk "sec-18" "序列") "是一种特定类型的表" --
      "其定义域是从" $0 "到" (C n - 1) "的整数.")
   (Sec "41.2" "集合ADT")
   ((DataType "41.1" "集合")
    "对于一个支持相等的元素论域" (C UU) " (例如整数或字符串), 抽象数据类型" (C (@rm "SET")) "是一个类型" (C SS)
    ", 其表示" (C UU) "的幂集 (即" (C UU) "的所有子集), 但限制于大小有限的集合, 连同下面的函数."
    (Aligned "left center left"
             ((size) (:) (SS -> NN))
             ((toSeq) (:) (SS -> Seq))
             (() () ())
             ((,:empty) (:) (SS))
             ((singleton) (:) (UU -> SS))
             ((fromSeq) (:) (Seq -> SS))
             (() () ())
             ((filter) (:) ((@par UU -> BB) -> SS -> SS))
             ((intersection) (:) (SS -> SS -> SS))
             ((difference) (:) (SS -> SS -> SS))
             ((,:union) (:) (SS -> SS -> SS))
             (() () ())
             ((find) (:) (SS -> UU -> BB))
             ((delete) (:) (SS -> UU -> SS))
             ((insert) (:) (SS -> UU -> SS)))
    "其中" (C NN) "是自然数 (非负整数), 而" (C BB = (@set true false)) ". {译注: 原文将" (C filter) "的类型写作"
    (C (@par (@par UU -> BB) -> SS) -> SS) ", 括号有误; 并将" (C toSeq) "写作" (C toSeq A) ".}")
   ((Syntax "41.2" "集合")
    "在SPARC中, 我们使用标准的集合记号" (C (@set e_0 e_1 ..h e_n)) "来指明一个集合. 记号" (C empty) "或" (C (@set))
    "指的是空集合. 我们也为集合函数使用惯常的数学句法, 诸如" (C (@abs S)) " (大小), " (C union) " (并), " (C cap)
    " (交), 以及" (C setminus) " (差). 此外, 我们使用集合概括来表达" (C filter) "以及从其他集合构造集合.")
   (P "一个集合中所包含的对象被称为该集合的" (Term "成员") "或" (Term "元素") ". 回忆一下, 一个" (Term "集合")
      "是一个由不同对象构成的汇集. 这要求它们所来自的论域" (C UU) "支持相等. 似乎所有的论域都支持相等, 但是考虑一下函数. "
      "两个函数什么时候是相等的? 两个函数是否相等甚至都不是可判定的. 从实践的角度来说, "
      "没有潜在元素上的相等函数就无法实现集合. 事实上, 高效的实现还额外地要求" (C UU)
      "的元素上的一个散列函数以及/或者一个全序.")
   (P "集合ADT由集合上的基本函数构成. 函数" (C size) "接受一个集合并返回该集合中元素的数目. 函数" (C toSeq)
      "将一个集合转换为一个序列, 办法是以一种未指定的方式对于该集合的元素进行排序. 既然一个集合的元素并不必然具有一个全序, "
      "所得到的次序就是任意的. 这意味着" (C toSeq) "在不同的实现中可能返回不同的次序. 然而, "
      "我们假定当使用相同的实现时, 对于相同的集合它总是返回相同的次序, 即它是一个函数. 我们按照如下方式刻画" (C toSeq)
      (CB toSeq (@par (@set x_0 x_1 ... x_n) : SS) : seq = (@seq x_0 x_1 ... x_n))
      "其中诸" $x_i "处于任意的次序.")
   (P "有几个函数能够构造集合. 函数" :empty "返回一个空集合:"
      (CB ,:empty : SS = empty)
      "函数" (C singleton) "从一个给定的元素构造一个单元素集合."
      (CB singleton (@par x : UU) : SS = (@set x))
      "函数" (C fromSeq) "接受一个序列, 并返回一个由该序列中不同的元素构成的集合, 消除了重复的元素. 我们可以将"
      (C fromSeq) "刻画为返回序列" $a "的值域 (回忆一下, 序列是从自然数映射到该序列的元素的部分函数)."
      (CB fromSeq (@par a : seq) : SS = range a))
   (P "有几个函数对于集合进行操作以产生新的集合. 函数" (C filter) "选取一个集合中满足给定布尔函数的元素, 即"
      (CB filter (@par f : UU -> BB) (@par a : SS) : SS = (@cur x elem a \| (@ f x)) dot)
      "函数" (C intersection) ", " (C difference) "以及" :union "在其参数上执行相应的集合操作:"
      (Prog
       (0 intersection (@par a : SS) (@par b : SS) : SS = a cap b)
       (0 difference (@par a : SS) (@par b : SS) : SS = a setminus b)
       (0 ,:union (@par a : SS) (@par b : SS) : SS = a union b))
      "我们将函数" (C intersection) ", " (C difference) "以及" :union "称为" (Term "批量更新") ", 因为它们允许"
      (Q "成批地") "用一个大的元素集合进行更新. {译注: 本段中" (C filter) "的说明原文写作" (Q "elements of a sequence")
      ", 应为集合.}")
   (P "函数" (C find) ", " (C insert) "和" (C delete) "分别是批量函数" (C intersection) ", " :union "和" (C difference)
      "的单个元素版本. 函数" (C find) "检查一个元素是否在一个集合之中" -- "它是集合的基本成员测试."
      (MB (C find (@par a : SS) (@par x : UU) : BB = ,(Cases (list (C true) (Txt "如果" (C x elem a)))
                                                            (list (C false) "否则"))))
      "{译注: 原文将" (C x elem a) "写作" (C x elem A) ", 前面" (C fromSeq) "的说明中的序列" $a "也写作" $A ".}")
   (P "我们也可以用集合的交来刻画" (C find) "函数:"
      (CB find (@par a : SS) (@par x : UU) : BB = (@par (@abs a cap (@set x)) = 1) dot)
      "函数" (C delete) "和" (C insert) "分别从一个集合中删除一个现存的元素, 以及向一个集合中插入一个新的元素:"
      (Prog
       (0 delete (@par a : SS) (@par x : UU) : SS = a setminus (@set x))
       (0 insert (@par a : SS) (@par x : UU) : SS = a union (@set x)))
      "集合上的迭代和归约可以轻易地通过将集合转换为序列来定义, 例如"
      (Prog
       (0 iterate f x a = Sequence.iterate f x (@par toSeq a))
       (0 reduce f x a = Sequence.reduce f x (@par toSeq a)))
      "{译注: 原文在这两个定义的右边漏掉了参数" $x ".}")
   (P "注意到在集合ADT中, 尽管论域" (C UU) "可能是无限的 (例如整数), 但是" (C SS)
      "仅由大小有限的子集构成. 不幸的是, 这一限制意味着该接口并不如一般的集合论那么强大, 但是它使得集合上的计算变得可行. "
      "这一要求的一个推论是, 该接口并不包括一个取集合的补的函数" --
      "这样的函数会从一个大小有限的集合生成一个大小无限的集合 (假定" (C UU) "的大小是无限的).")
   ((Exercise "41.1")
    "使你自己确信, 使用该接口并以有限的功, 没有办法创建一个大小无限的集合.")
   ((Example "41.1")
    "集合上的一些函数:"
    (Aligned "left center left"
             (((@abs (@set a b c))) (=) (3))
             (((@cur x elem (@set 4 11 2 6) \| x < 7)) (=) ((@set 4 2 6)))
             ((find (@set 6 2 9 11 8) 4) (=) (false))
             (((@set 2 7 8 11) union (@set 7 9 11 14 17)) (=) ((@set 2 7 8 9 11 14 17)))
             ((toSeq (@set 2 7 8 11)) (=) ((@seq 8 11 2 7)))
             ((fromSeq (@seq 2 7 2 8 11 2)) (=) ((@set 8 2 11 7)))))
   (Remark "你或许会注意到该接口并不包含一个" (C map) "函数. 如果我们像在序列中那样, 将" (C map)
           "解释为接受一个汇集, 将某个函数应用于每个元素, 然后返回一个相同大小的汇集, 那么这对于集合来说是没有意义的. "
           "考虑一个总是返回" $0 "的函数. 将其映射到一个集合上会返回全为零的结果, 然后这会坍缩为一个恰包含" $0
           "的单元素集合. 因此, 这样的" (C map) "会允许将任意大小的集合归约为一个单元素集合.")
   (Remark "大多数编程语言要么直接支持集合 (例如Python和Ruby), 要么拥有支持它们的库 (例如C++ STL库以及Java集合框架). "
           "它们有时具有不止一个集合的实现. 例如, Java拥有基于散列表和平衡树的集合. 不出意料, "
           "不同的库和语言中的集合接口在微妙之处有所不同. 所以, 当使用这些接口之一时, 你应该总是仔细阅读文档.")
   (Sec "41.3" "集合的代价")
   (P "集合可以用几种方式实现. 如果一个集合的元素取自自然数, 那么有时将该集合表示为一个基于数组的序列是可能而有效的. "
      "如果元素接受一个散列函数, 那么可以使用散列表将元素存储于一个序列之中. 这种方法在实践中常用, "
      "并且就功和空间而言相当高效. 最后, 如果元素不接受散列函数, 但是接受一个能够对于所有元素进行全序排列的比较运算符, "
      "那么集合可以通过使用二叉搜索树来表示. 所有这些方法都假定元素上的一个相等函数 (对于自然数而言, 该相等即自然数上的相等).")
   ((CostSpec "41.3" "用于可枚举集合的数组")
    "令论域" $U "被定义为集合" (C (@set 0 1 ... (u - 1))) ", 其中" (C u elem NN) ". 我们可以表示形式为"
    (C S subseteq U) "的" (Term "可枚举集合") ", 办法是使用一个长度为" (C (@abs U)) "的布尔序列, 其对于每个"
    (C i elem U) "指明是否" (C i elem S) ". 使用数组序列, 可枚举集合上的操作可以根据以下的代价规格实现."
    (GTable
     (list "操作" "功" "跨度")
     (list (C size a) $u $1)
     (list (C singleton x) $u $1)
     (list (C toSeq a) $u $1)
     (list (C filter f a)
           (Disp (C u + (@sum (x elem a)) (@ W (@ f x))))
           (Disp (C 1 + (@max (x elem a)) (@ S (@ f x)))))
     (list (C intersection a_1 a_2) $u $1)
     (list (C ,:union a_1 a_2) $u $1)
     (list (C difference a_1 a_2) $u $1)
     (list (C find a e) $1 $1)
     (list (C insert a x) $u $1)
     (list (C delete a x) $u $1)))
   ((Example "41.2")
    "考虑一个图, 其顶点以直到" $8 "的自然数标记. 我们可以将一个顶点为" (C (@set 0 2 4 6)) "的图用以下的序列表示: "
    (C (@seq 1 0 1 0 1 0 1 0)) ".")
   (P "通过某些简单的优化, 这些界可以得到改进. 例如, 我们可以将集合的大小和布尔序列包括在一起, 这会将" (C size)
      "的代价减少到" (C (@ O 1)) ". 另外, 既然内存中的字可以包含多个位, 我们也可以将多个位打包进每个字之中. 如果字有"
      $b "位, 那么这会将每个" (C (@ O u)) "的界转变为" (C (@ O (u / b))) ".")
   (Para "集合的树表示"
         "如果论域" (C UU) "中的元素接受一个定义了" (C UU) "上的全序的比较函数, 那么我们可以使用平衡二叉搜索树来表示集合. "
         "这种表示允许我们相当高效地实现集合ADT. 对于" (Lnk "cost-41.4" "下面刻画的") "规格, "
         "我们假定比较函数需要常数的功和跨度.")
   ((CostSpec "41.4" "树集合")
    "基于树的集合实现的代价规格如下."
    (GTable
     (list "操作" "功" "跨度")
     (list (C size a) $1 $1)
     (list (C singleton x) $1 $1)
     (list (C toSeq a) (C (@abs a)) (C lg (@abs a)))
     (list (C filter f a)
           (Disp (C (@sum (x elem a)) (@ W (@ f x))))
           (Disp (C lg (@abs a) + (@max (x elem a)) (@ S (@ f x)))))
     (list (C intersection a b) (C m cdot (@ lg (1 + (@frac n m)))) (C (@ lg n)))
     (list (C ,:union a b) ditto ditto)
     (list (C difference a b) ditto ditto)
     (list (C find a e) (C lg (@abs a)) (C lg (@abs a)))
     (list (C insert a x) ditto ditto)
     (list (C delete a x) ditto ditto))
    "其中" (C n = (@ max (@abs a) (@abs b))) "而" (C m = (@ min (@abs a) (@abs b))) ", 并且假定元素的比较花费常数的功.")
   (P "让我们更加详细地考虑这些代价规格. " (C filter)
      "的代价实际上和序列的一样, 因此应该不会令人惊讶. 它假定函数" $f "并行地应用于集合的元素. 函数" (C find) ", "
      (C insert) "和" (C delete) "的代价是人们对于一个平衡二叉树实现可能预期的. 基本上, 树将具有" (C (@ O (lg n)))
      "的深度, 而每个函数都需要从根到某个结点搜索该树. 我们在" (Lnk "sec-38" "这一章") "中涵盖了这样的一个实现.")
   (P "批量函数 (" (C intersection) ", " (C difference) "和" :union
      ") 的功的界可能看起来令人困惑, 特别是因为对数里面的表达式. 为了阐明这一代价, 考虑两种情形是有帮助的, "
      "第一种情形是其中一个集合是单个元素, 另一种情形是两个集合具有相等的长度. 在第一种情形下, "
      "批量函数所做的事情和单个元素的函数" (C find) ", " (C insert) "和" (C delete)
      "是相同的. 的确, 如果我们使用批量函数来实现集合" $A
      "上的单个元素的函数, 那么我们会希望得到相同的渐近性能. 情况的确如此, 因为我们有" (C m = 1) "和" (C n = (@abs A))
      ", 这给出:"
      (CB (@ W n) elem (@ O (@ lg (1 + (@frac n 1)))) = (@ O (lg n)) dot)
      "现在让我们考虑第二种情形, 即两个集合具有相等的长度, 设为" $n ". 在这种情形下我们有" (C m = n) ", 这给出"
      (CB (@ W n) elem (@ O (n cdot (@ lg (1 + (@frac n n))))) = (@ O n) dot))
   (P "我们可以用函数" (C intersection) ", " (C difference) "和" :union " (分别地) 来实现" (C find) ", " (C delete)
      "和" (C insert) ", 办法是用我们感兴趣的元素造一个单元素集合. 这样的实现会是渐近高效的, "
      "给予我们和直接实现一样的功和跨度.")
   (P "反过来, 我们也可以通过迭代用单元素函数来实现批量函数. 因为它使用了迭代, 所得到的算法是顺序的, "
      "而且也是功低效的. 例如, 如果我们通过将" $n "个元素插入到第二个由" $n "个元素构成的集合来实现" :union
      ", 那么代价会是" (C (@ O (n lg n))) ". 当用" (C delete) "来实现" (C difference) ", 以及用" (C find) "和" (C insert)
      "来实现" (C intersection) "时, 我们会得到类似的界. 出于这个原因, 当可能时, 我们偏好使用批量函数" (C intersection) ", "
      (C difference) "和" :union ", 而不是" (C find) ", " (C delete) "和" (C insert) ".")
   ((Example "41.3")
    "我们可以通过逐个插入元素来将一个序列转换为一个集合, 如下"
    (CB fromSeq a = Seq.iterate Set.insert empty a dot)
    "这个实现是功高效的, 但是是顺序的. 我们可以按照如下方式编写一个功高效且并行的函数"
    (CB fromSeq a = Seq.reduce Set.union empty (@ang (@set x) : x elem a) dot))))
(define ch42
  (list
   (Ch "42" "表")
   (P "在本章中, 我们描述表 (也被称为映射或字典) 的一个接口和代价模型. 除了诸如插入, 删除和搜索这样的传统函数, "
      "我们还考虑更加适合于并行的批量函数.")
   (Sec "42.1" "接口")
   (P "将键映射到关联的值的能力作为许多算法和应用的一个组成部分是至关重要的. 在数学上, 这对应于一个映射或者函数. "
      "在编程语言中, 用以支持这种功能的数据类型有各种各样的称呼: 映射, 字典, 表, 键值存储, 以及关联数组. "
      "在本书中, 我们使用术语" (Q "表") ". 传统上, 关注的重点一直是支持插入, 删除和搜索. 在本书中, "
      "我们对于并行感兴趣, 所以和集合一样, 拥有诸如交和映射这样的批量函数是有用的.")
   ((DataType "42.1" "表")
    "对于一个支持相等的键的论域" (C KK) ", 以及一个值的论域" (C VV) ", 抽象数据类型" (C (@rm "TABLE")) "是一个类型"
    (C TT) ", 其表示" (C KK times VV) "的幂集, 但限制为每个键至多出现一次. 该数据类型支持以下函数:"
    (Aligned "left center left"
             ((size) (:) (TT -> NN))
             ((,:empty) (:) (TT))
             ((singleton) (:) (KK times VV -> TT))
             ((domain) (:) (TT -> SS))
             ((tabulate) (:) ((@par KK -> VV) -> SS -> TT))
             ((map) (:) ((@par VV -> VV) -> TT -> TT))
             ((filter) (:) ((@par KK times VV -> BB) -> TT -> TT))
             ((intersection) (:) ((@par VV times VV -> VV) -> TT -> TT -> TT))
             ((,:union) (:) ((@par VV times VV -> VV) -> TT -> TT -> TT))
             ((difference) (:) (TT -> TT -> TT))
             ((find) (:) (TT -> KK -> (@par VV union bot)))
             ((delete) (:) (TT -> KK -> TT))
             ((insert) (:) ((@par VV times VV -> VV) -> TT -> (@par KK times VV) -> TT))
             ((restrict) (:) (TT -> SS -> TT))
             ((subtract) (:) (TT -> SS -> TT)))
    "自始至终, 集合" (C SS) "表示键" (C KK) "的幂集, " (C NN) "是自然数 (非负整数), 而" (C BB = (@set true false)) ".")
   ((Syntax "42.2" "表的记号")
    "在本书中, 我们将写"
    (CB (@set (k_1 \|-> v_1) (k_2 \|-> v_2) ...))
    "来表示一个将" $k_i "映射到" $v_i "的表.")
   (P "函数" (C size) "返回表的大小, 其定义为键值对的数目, 即"
      (CB size (@par a : TT) : NN = (@abs a) dot)
      "函数" :empty "生成一个空表, 即"
      (CB ,:empty : TT = empty dot)
      "函数" (C singleton) "生成一个由单个键值对构成的表, 即"
      (CB singleton (@tup (k : KK) (v : VV)) : TT = (@cur k \|-> v) dot)
      "函数" (C (@ domain a)) "返回表" $a "中所有键的集合.")
   (P "更大的表可以通过使用" (C tabulate) "函数来创建, 其接受一个函数和一个键的集合, "
      "并通过将该函数应用于集合的每个元素来创建一个表, 即"
      (CB tabulate (@par f : KK -> VV) (@par a : SS) : TT = (@cur k \|-> (@ f k) : k elem a) dot))
   (P "函数" (C map) "从一个表创建另一个表, 办法是将一个表中的每个键值对映射到另一个键值对, "
      "即将指定的函数应用于值, 同时保持键相同:"
      (CB map (@par f : VV -> VV) (@par a : TT) : TT = (@cur k \|-> (@ f v) : (@par k \|-> v) elem a) dot))
   (P "函数" (C filter) "选取一个表中满足给定函数的键值对:"
      (CB filter (@par f : KK times VV -> BB) (@par a : TT) : TT
          = (@cur (@par k \|-> v) elem a \| (@ f k v)) dot))
   (P "函数" (C intersection) "取两个表的交以生成另一个表. 为了处理键已经存在于表中的情形, 该函数接受一个类型为"
      (C VV times VV -> VV) "的" (Term "组合") "函数" $f "作为参数. 组合函数" $f
      "应用于具有相同键的两个值以生成一个新的值. 我们将交刻画为"
      (Prog
       (0 intersection (@par f : VV times VV -> VV) (@par a : TT) (@par b : TT) : TT)
       (1.5 = (@cur k \|-> (@ f (find a k) (find b k)) : k elem (@par (@ domain a) cap (@ domain b))))))
   (P "函数" (C difference) "从一个表中减去另一个表, 办法是丢弃第一个表中其键出现于第二个表的所有条目."
      (Prog
       (0 difference (@par a : TT) (@par b : TT) : TT)
       (1.5 = (@cur (@par k \|-> v) elem a \| k notin (@ domain b)))))
   (P "函数" :union "将两个表中的键值对合并为单一的表. 和" (C intersection)
      "一样, 该函数接受一个组合函数以确定出现于两个表中的键的最终值. 我们用" (C intersection) "和" (C difference)
      "函数来刻画" :union "."
      (Prog
       (0 ,:union (@par f : VV times VV -> VV) (@par a : TT) (@par b : TT) : TT)
       (1.5 = (@par intersection f a b) union (@par difference a b) union (@par difference b a))))
   (P "函数" (C find) "返回与键" $k "关联的值. 因为它可能在表中找不到该键, 其结果可能是底 (" (C bot) ")."
      (MB (C find (@par a : TT) (@par k : KK) : (@par VV union bot)
             = ,(Cases (list $v (Txt "如果" (C (@par k \|-> v) elem a)))
                       (list (C bot) "否则"))))
      "{译注: 原文将返回类型写作" (C BB) ", 与" (ERef "数据类型" "42.1") "不符.}")
   (P "给定一个表, 函数" (C delete) "从该表中删除指定键的键值对:"
      (CB delete (@par a : TT) (@par k : KK) = (@cur (@par k^ \|-> v^) elem a \| k != k^) dot))
   (P "函数" (C insert) "将一个键值对插入到一个给定的表之中. 可以将其想成是" :union "的单元素版本, 并按此刻画:"
      (Prog
       (0 insert (@par f : VV times VV -> VV) (@par a : TT) (@tup (k : KK) (v : VV)) : TT)
       (1.5 = ,:union f a (@par singleton (@tup k v)))))
   (P "函数" (C restrict) "将表的定义域限制到一个给定的集合:"
      (CB restrict (@par a : TT) (@par b : SS) : TT = (@cur k \|-> v elem a \| k elem b) dot)
      "它类似于" (C intersection) ", 并且事实上我们有等价"
      (CB intersection first a b = restrict a (@par domain b))
      "其中" (C (@ first x y) = x) ". 也可以将其视为" (C find) "的批量版本, 因为它找到所有出现于" $a "中的" $b
      "的键. {译注: 此处和下面" (C subtract) "的定义中, 原文将" (C SS) "写作" (C set) ".}")
   (P "函数" (C subtract) "从一个表中删除属于一个指定集合的条目:"
      (Prog
       (0 subtract (@par a : TT) (@par b : SS) : TT)
       (1.5 = (@cur (@par k \|-> v) elem a \| k notin b)))
      "它类似于" (C difference) ", 并且事实上我们可以定义"
      (CB difference a b = subtract a (@par domain b))
      "也可以将其视为" (C delete) "的批量版本, 因为它从" $a "中删除所有" $b "的键.")
   (P "除了这些函数之外, 我们还可以提供一个" (C collect) "函数, 其接受一个键值对的序列" $a
      ", 并产生一个表, 其将" $a "中的每个键映射到" $a
      "中与之关联的所有值, 即将所有具有相同键的值聚集在一个序列之中. 这样的函数可以用几种方式实现. 例如, 我们可以使用"
      (Lnk "def-18.18" (C collect) "函数") ", 然后使用tabulate从这个序列造出一个表. 我们也可以按照如下方式使用"
      (C reduce) "更加直接地实现它.")
   ((Algorithm "42.3" "表上的" (C collect))
    (Prog
     (0 collect a = Sequence.reduce)
     (5 (@par Table.union Sequence.append))
     (5 (@set))
     (5 (@ang (@cur k \|-> (@seq v)) : (@tup k v) elem a))))
   ((Syntax "42.4" "表 (续)")
    "我们也将使用以下的简写:"
    (Aligned "left center left"
             (((@ix a k)) (equiv) (find a k))
             (((@cur k \|-> (@ f x) : (@par k \|-> x) elem a)) (equiv) (map f a))
             (((@cur k \|-> (@ f k) : k elem a)) (equiv) (tabulate f a))
             (((@cur (@par k \|-> v) elem a \| (@ p k v))) (equiv) (filter p a))
             ((a setminus m) (equiv) (subtract a m))
             ((a union b) (equiv) (,:union second a b)))
    "其中" (C (@ second a b) = b) ". {译注: 原文第一行右边写作" (C find A k) ", 第三行左边写作"
    (C (@cur k \|-> (@ f x) : k elem a)) ", 均应为笔误.}")
   ((Example "42.1")
    "按照如下方式定义表" $a "和" $b "以及集合" $c ". {译注: 原文将集合" $c "写作" $S ".}"
    (Aligned "left center left"
             ((a) (=) ((@set (,(str "a") \|-> 4) (,(str "b") \|-> 11) (,(str "c") \|-> 2))))
             ((b) (=) ((@set (,(str "b") \|-> 3) (,(str "d") \|-> 5))))
             ((c) (=) ((@set 3 5 7))))
    "下面的例子展示了一些函数, 也使用了我们的句法."
    (Aligned "left right center left"
             ((find :) ((@ix a ,(str "b"))) (=) (11))
             ((filter :) ((@cur k \|-> x elem a \| x < 7)) (=)
                         ((@set (,(str "a") \|-> 4) (,(str "c") \|-> 2))))
             ((map :) ((@cur k \|-> 3 times v : k \|-> v elem b)) (=)
                      ((@set (,(str "b") \|-> 9) (,(str "d") \|-> 15))))
             ((tabulate :) ((@cur k \|-> (@sp k 2) : k elem c)) (=)
                           ((@set (3 \|-> 9) (5 \|-> 25) (7 \|-> 49))))
             ((,:union :) (a union b) (=)
                          ((@set (,(str "a") \|-> 4) (,(str "b") \|-> 3) (,(str "c") \|-> 2) (,(str "d") \|-> 5))))
             ((,:union :) (,:union + (@tup a b)) (=)
                          ((@set (,(str "a") \|-> 4) (,(str "b") \|-> 14) (,(str "c") \|-> 2) (,(str "d") \|-> 5))))
             ((subtract :) (a setminus (@set ,(str "b") ,(str "d") ,(str "e"))) (=)
                           ((@set (,(str "a") \|-> 4) (,(str "c") \|-> 2)))))
    "{译注: 在" (C tabulate) "的例子中, 原文的最后一项写作" (C 9 \|-> 81) ", 但是" (C c = (@set 3 5 7)) ".}")
   (Sec "42.2" "表的代价规格")
   (P "表函数的代价和集合的非常类似. 和集合一样, 三个函数" (C restrict) ", " :union "和" (C subtract) "与三个函数"
      (C find) ", " (C insert) "和" (C delete) "之间分别存在一种对称, 其中前三者实际上是后三者的" (Q "并行") "版本.")
   ((CostSpec "42.5" "表")
    (GTable
     (list "操作" "功" "跨度")
     (list (C size a) $1 $1)
     (list (C singleton (@tup k v)) $1 $1)
     (list (C domain a) (C (@abs a)) (C lg (@abs a)))
     (list (C filter p a)
           (Disp (C (@sum ((@par k \|-> v) elem a)) (@ W (@ p k v))))
           (Disp (C lg (@abs a) + (@max ((@par k \|-> v) elem a)) (@ S (@ p k v)))))
     (list (C map f a)
           (Disp (C (@sum ((@par k \|-> v) elem a)) (@ W (@ f v))))
           (Disp (C lg (@abs a) + (@max ((@par k \|-> v) elem a)) (@ S (@ f v)))))
     (list (C find a k) (C lg (@abs a)) (C lg (@abs a)))
     (list (C delete a k) ditto ditto)
     (list (C insert f a (@tup k v)) ditto ditto)
     (list (C intersection f a b) (C m (@ lg (1 + (@frac n m)))) (C (@ lg (n + m))))
     (list (C difference a b) ditto ditto)
     (list (C ,:union f a b) ditto ditto)
     (list (C restrict a c) ditto ditto)
     (list (C subtract a c) ditto ditto))
    "其中" (C n = (@ max (@abs a) (@abs b))) "而" (C m = (@ min (@abs a) (@abs b))) ", 或者"
    (C n = (@ max (@abs a) (@abs c))) "而" (C m = (@ min (@abs a) (@abs c))) ", 视适用情况而定. 对于" (C insert) ", "
    :union "和" (C intersection) ", 我们假定" (C (@ W (@ f cdot cdot)) = (@ S (@ f cdot cdot)) = (@ O 1))
    ". {译注: 原文将" (C filter) "的跨度中的" (C (@ p k v)) "写作" (C (@ f k v)) ".}")
   (Remark "支持某种形式的映射的抽象数据类型有各种各样的名称, 包括映射, 表, 字典, 以及关联数组. "
           "它们或许是所有数据类型中被研究得最多的. 大多数编程语言都拥有某种形式的映射, "
           "要么是内建的 (例如Python, Perl和Ruby中的字典), 要么拥有支持它们的库 (例如C++ STL库中的map以及Java集合框架).")
   (Remark "表类似于集合: 它们扩展了集合, 使得现在每个键都携带一个值. 它们的代价规格和实现也是类似的.")))
(define-syntax-rule (Keys A)
  (C (@bra (@abs A))))
(define brand
  (lambda (s) (Span #:attr* '((style "font-family: sans-serif; font-weight: bold")) s)))
(define ch43
  (list
   (Ch "43" "次序和扩充")
   (P "有序集合和有序表假定键属于一个全序, 并支持基于这个次序的操作. 本章也描述了扩充表.")
   (P "到目前为止所描述的集合和表的接口并不包括任何使用元素或键的次序的操作. 这允许接口定义在没有自然次序的类型上, "
      "使得接口很适合于基于散列表的实现. 然而, 在许多应用中, 对于键进行排序并使用各种次序操作是有用的. 例如, "
      "在一个数据库中, 人们可能想要找到所有花费在50到100美元之间的顾客, 8月22日那一周的所有电子邮件, "
      "或者10月11日中午之前的最后一笔股票交易.")
   (P "为了这些目的, 我们可以用一些利用次序的附加操作来扩展集合和表上的操作. ADT " (Lnk "adt-43.1" "43.1")
      " 定义了有序集合所支持的操作, 其只是扩展了集合上的操作. " (Term "有序表")
      "上的操作是完全类似的: 它们以类似的方式扩展表上的操作. 注意到" (C split) "和" (C join) "本质上和我们为"
      (Lnk "sec-37" "二叉搜索树") "定义的操作是相同的.")
   (Sec "43.1" "有序集合接口")
   ((DataType "43.1" "有序集合")
    "对于一个全序的元素论域" (C (@tup UU <)) " (例如整数或字符串), 抽象数据类型" (Em "有序集合") "是一个类型" (C SS)
    ", 其表示" (C UU) "的幂集 (即" (C UU) "的所有子集). 它支持以下的函数."
    (P "来自集合ADT (ADT " (Lnk "adt-41.1" "41.1") ") 的所有函数, 外加以下函数.")
    (Aligned "left center left"
             ((first) (:) (SS -> (@par UU union (@set bot))))
             (((@ first A)) (=) (min ,(Keys A)))
             (() () ())
             ((last) (:) (SS -> (@par UU union (@set bot))))
             (((@ last A)) (=) (max ,(Keys A)))
             (() () ())
             ((previous) (:) ((@par SS times UU) -> (@par UU union (@set bot))))
             ((previous (@tup A k)) (=) (max (@cur k^ elem ,(Keys A) \| k^ < k)))
             (() () ())
             ((next) (:) ((@par SS times UU) -> (@par UU union (@set bot))))
             ((next (@tup A k)) (=) (min (@cur k^ elem ,(Keys A) \| k^ > k)))
             (() () ())
             ((split) (:) ((@par SS times UU) -> SS times BB times SS))
             ((split (@tup A k)) (=)
                                 ((@par (@cur k^ elem ,(Keys A) \| k^ < k) cm
                                        k ,(Mover (Mo "&isin;") (Mo "?")) ,(Keys A) cm
                                        (@cur k^ elem ,(Keys A) \| k^ > k))))
             (() () ())
             ((join) (:) ((@par SS times SS) -> SS))
             ((join (@tup A_1 A_2)) (=)
                                    (,(Keys A_1) union ,(Keys A_2) " 假定 "
                                                 (@par max ,(Keys A_1)) < (@par min ,(Keys A_2))))
             (() () ())
             ((getRange) (:) (SS -> UU times UU -> SS))
             ((getRange A (@tup k_1 k_2)) (=) ((@cur k elem ,(Keys A) \| k_1 <= k <= k_2)))
             (() () ())
             ((rank) (:) ((@par SS times UU) -> NN))
             ((rank (@tup A k)) (=) ((@abs (@cur k^ elem ,(Keys A) \| k^ < k))))
             (() () ())
             ((select) (:) ((@par SS times NN) -> (@par UU union (@set bot))))
             ((select (@tup A i)) (=) ("使得 " (@ rank A k) = i " 的 " k elem ,(Keys A)))
             (() () ("或者 " bot ", 如果不存在这样的 " k))
             (() () ())
             ((splitRank) (:) ((@par SS times NN) -> SS times SS))
             ((splitRank (@tup A i)) (=)
                                     ((@par ,(stack (C (@cur k elem ,(Keys A) \| k < (@ select A i)) cm)
                                                    (C (@cur k elem ,(Keys A) \| k >= (@ select A i))))))))
    "其中" (C NN) "是自然数 (非负整数), 而" (C BB = (@set true false)) ". 对于类型为" (C SS) "的" $A ", " (Keys A)
    "表示" $A "的键的数学集合. 我们假定空集合的" $max "或" $min "返回特殊元素" (C bot) ". {译注: 原文在" (C split)
    "的定义中将" (Keys A) "写作" $S ", 在" (C splitRank) "的定义中将" (C (@ select A i)) "写作" (C (@ select S i)) ".}")
   ((Example "43.1")
    "考虑以下按字典序排序的序列:"
    (CB A = (@set ,(str "artie") ,(str "burt") ,(str "finn") ,(str "mike") ,(str "rachel") ,(str "sam") ,(str "tina")))
    (Ul (Li (C first A -> ,(str "artie")) ".")
        (Li (C next (@tup A ,(str "quinn")) -> ,(str "rachel")) ".")
        (Li (C next (@tup A ,(str "mike")) -> ,(str "rachel")) ".")
        (Li (C getRange A (@tup ,(str "burt") ,(str "mike")) -> (@set ,(str "burt") ,(str "finn") ,(str "mike"))) ".")
        (Li (C rank (@tup A ,(str "rachel")) -> 4) ".")
        (Li (C rank (@tup A ,(str "quinn")) -> 4) ".")
        (Li (C select (@tup A 5) -> ,(str "sam")) ".")
        (Li (C splitRank (@tup A 3)
               -> (@par ,(stack (C (@set ,(str "artie") ,(str "burt") ,(str "finn")) cm)
                                (C (@set ,(str "mike") ,(str "rachel") ,(str "sam") ,(str "tina"))))))
            ".")))
   (Sec "43.2" "代价规格: 有序集合")
   (P "我们可以使用二叉搜索树来实现有序集合和有序表. 实现" (C first)
      "是直接的, 因为它只需要沿着左分支往下遍历树, 直到一个左分支为空. 类似地, " (C last) "只需要遍历右分支.")
   ((Exercise "43.1")
    "描述如何使用其他的有序集合函数来实现" (C previous) "和" (C next) ".")
   (P "为了实现" (C split) "和" (C join) ", 我们可以使用二叉搜索树所提供的同样的操作. 操作" (C getRange)
      "可以轻易地用两次对于" (C split) "的调用来实现. 为了高效地实现" (C rank) ", " (C select) "和" (C splitRank)
      ", 我们可以如" (Lnk "sec-40" "另一章") "所描述的那样, 用大小来扩充底层的二叉搜索树实现.")
   ((CostSpec "43.2" "基于树的有序集合和有序表")
    "对于集合和表所支持的操作, 有序集合和有序表函数的代价和基于树的集合 (" (ERef "代价规格" "41.4") ") 以及表 ("
    (ERef "代价规格" "42.5") ") 的一样. ADT " (Lnk "adt-43.1" "43.1") " 中所有操作的功和跨度都是" (C (@ O (lg n)))
    ", 其中" $n "是输入集合或者表的大小, 或者在" (C join) "的情形下是两个输入的大小之和.")
   (Sec "43.3" "接口: 扩充有序表")
   (P "对于有序表 (或许更一般地对于表) 的一种有趣的扩展是用一个归约器函数来扩充表. "
      "我们将会看到这种扩充表的一些应用, 但是让我们首先描述其接口和代价规格.")
   ((Definition "43.3" "归约器扩充的有序表ADT")
    "对于一个指定的归约器, 即值上的一个结合性函数" (C f : VV times VV -> VV) "以及恒等元素" (C I_f)
    ", 一个归约器扩充的有序表支持有序表上的所有操作以及以下操作"
    (Aligned "left center left"
             ((reduceVal) (:) (TT -> VV))
             ((reduceVal A) (=) (Table.reduce f I_f A))))
   (P "函数" (C reduceVal A) "就是返回" $A "中所有值使用结合性运算符" $f "的和, 而" $f
      "是该数据类型的一部分. 支持这个函数可能看起来是冗余的, 因为它可以由现存的" (C reduce) "函数实现. 但是, "
      "通过用归约器来扩充表, 我们可以远为高效地进行归约. 特别地, 通过使用扩充二叉搜索树, 我们可以用" (C (@ O 1))
      "的功和跨度实现" (C reduceVal) ".")
   ((Example "43.2" "分析" (brand "TRAMLAW") "的利润")
    "让我们假设, 基于你在算法方面的专长, 你被零售巨头" (brand "TRAMLAW")
    "聘为顾问. Tramlaw每年在其8000多家商店中售出超过100亿件商品. 和所有的大型零售商一样, "
    "它记录其所做的每一笔销售, 并定期分析这些销售以做出商业和营销决策. 销售记录由做出销售时的时间戳, 销售的金额, "
    "以及与该销售关联的各种其他信息构成."
    (P "Tramlaw想要能够快速地确定在任意时间范围内的销售总额, 例如上周五下午5点到10点之间, 或者整个九月期间, "
       "或者上一场Steelers橄榄球比赛的中场休息期间. 例如, 它使用这种信息来决定人员配置水平或者营销策略. "
       "它需要维护数据库, 使得其可以快速地更新, 不仅包括将新的销售添加到末尾, 还包括合并来自其所有商店的信息, "
       "并可能修改旧数据 (例如如果某件商品被退货, 或者发现一条记录有误).")
    (P "你会如何做这件事呢? 那么, 思考几分钟之后, 你想起了210课上学过的带有归约值的有序表. "
       "{译注: 210应指Carnegie Mellon大学的算法课程15-210.} 你意识到, 如果你以时间戳作为销售信息的键, "
       "并维持销售额之和作为归约值, 那么所需要的所有操作都是廉价的. 特别地, 函数" $f
       "就是加法. 现在, 以下的表达式将会给出任意范围内的和:"
       (CB reduceVal (@par getRange (@tup T t_1 t_2)))
       "这将花费" (C (@ O (lg n))) "的功, 比" (C (@ O n))
       "廉价得多. 现在让我们假设Tramlaw想要做一个稍微更复杂的查询, 他们想要知道过去一年中每天下午5点到7点之间的总销售额. "
       "你可以通过对于每一天应用一次上面的查询来做到这一点. 这些全都可以并行地完成, 并且并行地求和. 总的功将是"
       (C 365 times (@ O (lg n))) ", 这仍然比查看过去一年的所有数据要廉价得多."))
   ((Example "43.3" "与" (brand "QADSAN") "共舞")
    "现在, 在你的下一份顾问工作中, " (brand "QADSAN") "聘请你来更高效地支持对于其股票交易数据的查询. 对于每只股票, "
    "他们记录每笔交易的时间和金额. 这一数据随着新交易的做出而更新. 和Tramlaw一样, 表可能也需要合并, "
    "因为它们可能来自不同的来源: 例如东京证券交易所和纽约证券交易所. Qadsan想要高效地支持返回在任意时间范围"
    (C (@tup t_1 t_2)) "内一笔交易的最高价格的查询."
    (P "你告诉他们, 他们可以使用一个带有归约值的有序表, 以" $max "作为组合函数" $f
       ". 这个查询将会和你为Tramlaw做的顾问工作中的完全一样, 即" (C getRange) "后跟" (C reduceVal)
       ", 并且类似地它将以" (C (@ O (lg n))) "的功运行."))))
(define :fun (str "fun"))
(define :food (str "food"))
(define :chess (str "chess"))
(define :jack (str "jack"))
(define :mary (str "mary"))
(define :peter (str "peter"))
(define-syntax-rule (Post who what)
  (C (@tup ,(str who) ,(str what))))
(define ch44
  (list
   (Ch "44" "例子: 索引和搜索")
   (P "作为集合和表ADT的一个应用, 我们考虑为一个文档集合建立索引, 以提供文档上快速而高效的搜索函数的问题.")
   (P "设想你被给予了一集文档, 其中每个文档都有一个唯一的标识符 (假定是一个字符串) 和一个内容 (也是一个字符串), "
      "而你想要支持一系列函数, 包括"
      (Ul (Li (B "单词搜索: ") "找到包含一个给定单词的文档,")
          (Li (B "逻辑与搜索: ") "找到包含一个给定单词和另一个单词的文档,")
          (Li (B "逻辑或搜索: ") "找到包含一个给定单词或另一个单词的文档,")
          (Li (B "逻辑与非搜索: ") "找到包含一个给定单词但不包含另一个单词的文档.")))
   (P "这个接口大致对应于网络上的搜索引擎所提供的接口, 例如Google和Microsoft的那些. 当搜索网络时, "
      "我们可以将网络上一个页面的url想成是其标识符, 而将该页面的文本 (源代码) 想成是其内容. 当你的搜索词是两个单词时, 例如"
      (Q "parallel algorithms") ", 该搜索词被当作一个逻辑与搜索. 这是常见的搜索形式, 但是搜索引擎也允许你指定上面所描述的其他种类的查询 "
      "(一般是在一个单独的界面中).")
   ((Example "44.1")
    "作为一个简单的文档汇集, 考虑以下由你的朋友们昨天发布的帖子."
    (Prog
     (0 T = la% ,(Post "jack" "chess is fun") cm)
     (2.6 ,(Post "mary" "I had fun in dance club today") cm)
     (2.6 ,(Post "nick" "food at the cafeteria sucks") cm)
     (2.6 ,(Post "josefa" "rock climbing was a blast") cm)
     (2.6 ,(Post "peter" "I had fun at the party, food was great") ra%))
    "其中标识符是名字, 而内容是推文."
    (P "在这个文档集合上, 搜索" :fun "会返回"
       (CB (@set ,:jack ,:mary ,:peter) dot)
       "搜索" (str "club") "会返回" (C (@set ,:mary)) "."))
   (P "我们可以通过采用一个暴力算法来解决搜索问题, 其遍历文档汇集以回答一个搜索查询. "
      "这样的算法会需要至少与文档数目呈线性关系的功, 这对于大型的汇集来说是不可接受的, 特别是当想要交互式的搜索时. "
      "既然在这个问题中我们只对于查询一个静态的, 或者说不变的文档汇集感兴趣, 我们就可以将该算法" (Term "分阶段")
      ": 首先, 我们将文档组织为一个" (Em "索引") ", 然后我们使用该索引来回答搜索查询. "
      "既然我们只构建一次索引, 我们就负担得起为此执行大量的功. 基于这一观察, "
      "我们可以采用以下的ADT来为我们的文档汇集建立索引并进行搜索.")
   ((DataType "44.1" "文档索引")
    (Aligned "left center left"
             ((type word) (=) (string))
             ((type id) (=) (string))
             ((type contents) (=) (string))
             ((type docs) () ())
             ((type index) () ())
             ((makeIndex) (:) ((@par id times contents sequence) -> index))
             ((find) (:) (index -> word -> docs))
             ((queryAnd) (:) ((@par docs times docs) -> docs))
             ((queryOr) (:) ((@par docs times docs) -> docs))
             ((queryAndNot) (:) ((@par docs times docs) -> docs))
             ((size) (:) (docs -> NN))
             ((toSeq) (:) (docs -> id sequence))))
   ((Example "44.2")
    "对于我们在上一个例子中的推文汇集, 我们可以使用" (C makeIndex)
    "来建立这些推文的一个索引, 并定义一个在该索引中寻找一个单词的函数, 如下."
    (CB fw : word -> docs = find (@par makeIndex T))
    "我们构建索引, 然后将" (Code "find") "部分应用于该索引. 以这种方式, 我们使计算分阶段进行, 从而索引只构建一次; "
    "后续的搜索将会使用该索引."
    (P "例如, 代码"
       (CB toSeq (@par queryAnd (@tup (@par fw ,:fun) (queryOr (@tup (@par fw ,:food) (@par fw ,:chess))))))
       "返回所有包含" :fun "以及" :food "或" :chess "其中之一的文档 (推文), 即" (C (@seq ,:jack ,:peter)) ". 代码"
       (CB size (@par queryAndNot (@tup (@par fw ,:fun) (@par fw ,:chess))))
       "返回包含" :fun "但不包含" :chess "的文档的数目, 即" $2 "."))
   (P "我们可以使用集合和表来实现这个接口. 函数" (C makeIndex) "可以按照如下方式实现.")
   ((Algorithm "44.2" "建立索引")
    (Prog
     (0 makeIndex docs =)
     (0 let)
     (1 (@ tagWords i d) = (@ang (@tup w i) : w elem (@ tokens d)))
     (1 pairs = flatten (@ang (@ tagWords i d) \| (@tup i d) elem docs))
     (1 words = Table.collect pairs)
     (0 in)
     (1 (@ang w \|-> Set.fromSeq d \| (@par w \|-> d) elem words))
     (0 end)))
   (P "函数" (C (@ tokens d) : string -> string sequence) "接受一个字符串并将其分裂为一个单词的序列.")
   (P "函数" (C tagWords) "接受一个文档, 其是由文档标识符和内容构成的序对, 将文档分解为词元 (单词), "
      "并用标识符标记每个词元, 返回一个由这些序对构成的序列. 使用这个函数, 我们构造一个单词-标识符序对的序列. 然后, 我们使用"
      (C Table.collect) "来构造一个将每个单词映射到一个标识符序列的表. 最后, 对于每个表条目, "
      "我们将该序列转换为一个集合, 使得我们可以在其上执行集合函数.")
   ((Example "44.3")
    "以下是" (C makeIndex) "如何运作的一个例子. 我们首先使用" (C tagWords) "用文档标识符来标记单词."
    (CB tagWords ,(Post "jack" "chess is fun"))
    "返回"
    (CB (@seq ,(Post "chess" "jack") ,(Post "is" "jack") ,(Post "fun" "jack")))
    (P "为了构建索引, 我们将" (C tagWords) "应用于所有的文档, 并将结果展平为单一的序列. 使用" (C Table.collect)
       ", 我们接着按照单词来收集条目, 创建匹配文档的序列. 在我们的例子中, 所得到的表具有以下形式:"
       (Prog
        (0 words = (@cur ,(stack (C (@par ,(str "a") \|-> (@seq ,(str "josefa"))) cm)
                                 (C (@par ,(str "at") \|-> (@seq ,(str "nick") ,:peter)) cm)
                                 (C ...)
                                 (C (@par ,:fun \|-> (@seq ,:jack ,:mary ,:peter)) cm)
                                 (C ...)))))
       "{译注: 原文第一行中的" (str "josefa") "写作" (str "melissa") ", 与" (ERef "例子" "44.1") "不符.}")
    (P "最后, 对于每个单词, 文档标识符的序列被转换为一个集合."))
   (P "接口的其余部分可以按照如下方式实现:")
   ((Algorithm "44.3" "索引函数")
    (Prog
     (0 find T v = Table.find T v)
     (0 queryAnd A B = Set.intersection A B)
     (0 queryOr A B = Set.union A B)
     (0 queryAndNot A B = Set.difference A B)
     (0 size A = Set.size A)
     (0 toSeq A = Set.toSeq A)))
   (Para "代价"
         "假定所有的词元长度以一个常数为上界, 那么" (C makeIndex)
         "的代价由collect主导, 而其基本上是一次排序. 因此, 功是" (C (@ O (n log n))) ", 而跨度是"
         (C (@ O ((@sp log 2) n))) ".")
   (P "对于一个有" $n "个单词的索引" $I ", " (C find I w) "的代价是" (C (@ O (log n)))
      "的功和跨度, 因为它只涉及表中的一次" (C find) ". " (C queryAnd) ", " (C queryOr) "和" (C queryAndNot)
      "的代价和表上的交, 并, 差相同, 即对于大小为" $n "和" $m " (" (C m < n) ") 的输入为"
      (C (@ O (m (@ log (1 + (@frac n m)))))) "的功和" (C (@ O (log n + log m))) "的跨度.")))
(define aps_p11 (append ch39 ch40 ch41 ch42 ch43 ch44))
