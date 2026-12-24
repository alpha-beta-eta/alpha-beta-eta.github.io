#lang racket
(provide aps_p6)
(require "aps_defs.rkt")
;cost table: rows of cells, every cell is a list of items
(define-syntax-rule (CostTab ((x ...) ...) ...)
  (MB (keyword-apply
       Mtable '(#:attr*)
       '(((columnalign "left center center") (columnspacing "2em") (rowspacing "0.4em") (displaystyle "true")))
       (map (lambda (r) (apply Mtr (map (lambda (c) (Mtd (code* c))) r)))
            (list (list `(x ...) ...) ...)))))
;numbered lines without alignment: (NLines ("21.1" indent x ...) ...)
(define-syntax-rule (NLines (n k x ...) ...)
  (MB (keyword-apply
       Mtable '(#:attr*)
       '(((columnalign "left right") (columnspacing "6em") (rowspacing "0.35em") (displaystyle "true")))
       (list (Mtr (Mtd (Mspace #:attr* '((width k))) (C x ...))
                  (Mtd #:attr* `((id ,(string-append "eq-" n))) (Mtext (string-append "(" n ")"))))
             ...))))
(define T- (C (@ (@scr "T") -)))
(define $empty% (C (@it "empty")))
(define $fdd (C (@ f cdot cdot)))
(define $rootn (C (@sqrt n)))
(define $n/i (C (@frac n i)))
(define $WP (C (@sb W isPrime)))
(define $SP (C (@sb S isPrime)))
(define (st s) (C (@tt ,(string-append "'" s "'"))))
(define :abc (st "abc"))
(define :d (st "d"))
(define :e (st "e"))
(define :f (st "f"))
;the empty string, with a gap so that it does not look like a double quote
(define :nil (Mrow (C (@tt "'")) (Mspace #:attr* '((width "0.2em"))) (C (@tt "'"))))
(define :gap (Mspace #:attr* '((width "0.28em"))))
(define ch20
  (list
   (Ch "20" "序列的代价")
   (P "在本章中, 我们为" (Lnk "sec-18" "序列ADT那一章") "呈现几个代价规格. 这些代价规格适用于使用序列的几种常见表示的实现, "
      "它们分别基于" (Lnk "sec-20.2" "数组") ", " (Lnk "sec-20.3" "树") "以及" (Lnk "sec-20.4" "列表") ".")
   (P "代价规格并不要求描述特定的实现, 但是匹配给定代价的实现的确使用 (分别) 基于数组, 树和列表的数据结构. "
      "然而, 例如, 可能存在许多匹配树代价规格的树实现.")
   (P "我们给出的所有代价界都基于" (Q "纯") "的实现, 正如" (Lnk "sec-8" "函数式算法那一章")
      "中所讨论的. 特别地, 所有的函数都创建新的数据而不改变旧的数据. 在数组代价规格的情形下, "
      "这意味着更新是昂贵的, 因为它们需要复制数组. 在" (Lnk "sec-22" "瞬态序列") "中我们既讨论" (Q "不纯")
      "的代价, 也讨论一种保持纯但是以特定方式使用时能将代价降低到与" (Q "不纯") "的情形相同的接口.")
   (Sec "20.1" "代价规格")
   (P "代价规格描述了一个ADT中的函数的代价" -- "以功和跨度的形式. 一般来说, 许多具体的实现匹配一个特定的代价规格. "
      "例如, 对于序列的树序列规格 (" (SecRef "20.3") "), 一个实现可以使用许多可用的平衡二叉树数据结构中的一种.")
   (P "要使用一个代价规格, 我们不需要知道这些实现如何工作的细节. 因此, 代价规格可以被视为对于实现细节的一种抽象, "
      "这些细节对于算法的目的而言无关紧要.")
   (Note "代价规格类似于餐馆菜单上的价格. 如果我们将ADT的函数视为菜单上的菜品, 那么代价规格就是每道菜的价签. "
         "正如菜单上菜品的价钱不会随着准备过程的具体细节的变化而每天改变 (例如, 不同的厨师可能准备这道菜, "
         "食材的产地可能一天与一天不同), 代价规格提供了一层对于实现细节的抽象, 这些细节是ADT的客户不需要知道的.")
   ((Definition "20.1" "代价规格的支配")
    "通常存在多种实现一个ADT的方式, 因此对于同一个ADT可以有多个代价规格. 我们称一个代价规格" (Term "支配")
    "另一个, 如果对于每一个函数, 其渐近代价都不高于后者的渐近代价.")
   ((Example "20.1")
    "在本章我们所考虑的三个代价规格之中, 没有一个支配另一个. 然而, 基于列表的代价规格几乎被其他的支配了, "
    "因为它近乎是完全顺序的.")
   (Para "选择代价规格"
         "当决定对于一个特定的ADT使用可能的许多代价规格中的哪一个时, 我们通常注意到存在某些权衡: "
         "一些函数在一个规格中更便宜, 而另一些在另一个规格中更便宜. 在这样的情形下, "
         "我们选择对于我们想要分析的算法而言最小化代价的代价规格. 在我们决定要使用的规格之后, "
         "剩下的就是选择匹配该规格的实现, 这可能包括额外的考量.")
   ((Example "20.2")
    "如果一个算法对" (C nth) "作出许多调用而不调用" (C append) ", 那么我们会使用数组序列规格而非树序列规格, "
    "因为在前者中" (C nth) "需要常数的功, 而在后者中它需要对数的功. 反过来, 如果算法主要使用" (C append) "和"
    (C update) ", 那么树序列规格会更好.")
   (Note "延续我们的餐馆类比, 设想你想要在附近的一家餐馆享用一顿不错的三道菜的餐食. "
         "查看你价格范围内的餐馆的菜单, 你可能会意识到其中一家的开胃菜的价格比其他家低, 但是主菜更贵. "
         "(如果情况不是这样, 其他家就会被支配了, 并且假定质量相同, 它们很可能会倒闭.) "
         "假定你的目标是最小化你这顿饭的总价钱, 那么你会将你打算享用的菜品的价钱加起来, 并基于总和作出决定.")
   (Sec "20.2" "数组序列")
   ((CostSpec "20.2" "数组序列")
    "下表刻画了" (Term "数组序列") "的代价. 对于" (C inject) "的代价, 我们定义一个更新序列的度为以同一位置为目标的更新的最大数目. 记号"
    T- "指的是相应操作的迹. " (C scan) "的规格假定" $f "具有常数的功和跨度."
    (CostTab
     (("操作") ("功") ("跨度"))
     ((length a) (1) (1))
     ((nth a i) (1) (1))
     ((singleton x) (1) (1))
     (((@it "empty")) (1) (1))
     ((isSingleton x) (1) (1))
     ((isEmpty x) (1) (1))
     ((tabulate f n) (1 + (@sum (i = 0) n) (@ W (@ f i))) (1 + (@max (i = 0) n) (@ S (@ f i))))
     ((map f a) (1 + (@sum (x elem a)) (@ W (@ f x))) (1 + (@max (x elem a)) (@ S (@ f x))))
     ((filter f a) (1 + (@sum (x elem a)) (@ W (@ f x))) (lg (@abs a) + (@max (x elem a)) (@ S (@ f x))))
     ((subseq a (@tup i j)) (1) (1))
     ((append a b) (1 + (@abs a) + (@abs b)) (1))
     ((flatten a) (1 + (@abs a) + (@sum (x elem a)) (@abs x)) (1 + lg (@abs a)))
     ((update a (@tup i x)) (1 + (@abs a)) (1))
     ((inject a b) (1 + (@abs a) + (@abs b)) ((@ lg (@ (@rm "degree") b))))
     ((ninject a b) (1 + (@abs a) + (@abs b)) (1))
     ((collect f a) (1 + (@ W f) cdot (@abs a) lg (@abs a)) (1 + (@ S f) cdot (@sp lg 2) (@abs a)))
     ((iterate f x a) (1 + (@sum ((@ f y z) elem ,T-)) (@ W (@ f y z))) (1 + (@sum ((@ f y z) elem ,T-)) (@ S (@ f y z))))
     ((reduce f x a) (1 + (@sum ((@ f y z) elem ,T-)) (@ W (@ f y z)))
                     (lg (@abs a) cdot (@max ((@ f y z) elem ,T-)) (@ S (@ f y z))))
     ((scan f x a) ((@abs a)) (lg (@abs a)))))
   (P "函数" (C length) ", " (C nth) ", " $empty% ", " (C singleton) ", " (C isEmpty) ", " (C isSingleton) ", "
      (C subseq) "均需要常数的功和跨度.")
   (Para "tabulate和map"
         "函数" (C tabulate) "和" (C map) "的总功等于在每个位置应用" $f "的功之和, 以及一个额外的单位代价, 用以计入"
         (C tabulate) "或" (C map) "自身.")
   (P "因为并行地应用函数" $f "是可能的" -- "不同的位置之间没有依赖, 所以跨度是在每个位置应用" $f
      "的跨度的最大值, 加上函数调用自身的" $1 ".")
   ((Example "20.3" "以数组代价计的tabulate和map")
    "作为" (C tabulate) "和" (C map) "的一个例子, 有"
    (Calc (list (C (@ W (@ang (@sp i 2) : 0 <= i < n))) (C =)
                (C (@ O (1 + (@sum (i = 0) (n - 1)) (@ O 1))) = (@ O n)) #f)
          (list (C (@ S (@ang (@sp i 2) : 0 <= i < n))) (C =)
                (C (@ O (1 + (@max (i = 0) (n - 1)) (@ O 1))) = (@ O 1)) #f))
    "因为" (C (@sp i 2)) "的功和跨度是" (C (@ O 1)) ". {译注: 原文第一行的求和下标写作" (C 0 = 1) ", 应为笔误.}")
   (Para "filter"
         "函数" (C filter) "的功等于在每个位置应用" $f "的功之和, 以及一个额外的单位代价, 用于函数调用自身.")
   (P "因为并行地应用函数" $f "是可能的" -- "不同的位置之间没有依赖, 所以跨度是在每个位置应用" $f
      "的跨度的最大值, 加上用于执行" (Term "压紧") "的一个对数项, 所谓压紧即将选中的元素连续地打包到结果数组之中.")
   ((Example "20.4" "filter")
    "作为" (C filter) "的一个例子, 我们有"
    (Calc (list (C (@ W (@ang x : x elem a \| x < 27))) (C =)
                (C (@ O (1 + (@sum (i = 0) ((@abs a) - 1)) (@ O 1))) = (@ O (@abs a))) #f)
          (list (C (@ S (@ang x : x elem a \| x < 27))) (C =)
                (C (@ O (lg (@abs a) + (@max (i = 0) ((@abs a) - 1)) (@ O 1))) = (@ O (lg (@abs a)))) #f)))
   (P "操作" (C append) "需要与作为输入给定的序列的长度成比例的功, 并且可以以常数的跨度实现.")
   (P "操作" (C flatten) "推广了" (C append) ", 需要与被展平的序列的总长度成比例的功, "
      "并且可以并行地实现, 其跨度对于被展平的序列数目而言是对数的.")
   (Para "update和inject"
         "操作" (C update) "和" (C inject) "都需要与作为输入给定的序列的长度成比例的功. " (C update)
         "需要与输入序列" $a "的大小成比例的功, 这或许看起来令人惊讶, 因为更新单个元素应该只需要常数的功. "
         "原因在于接口是纯函数式的, 所以输入序列需要被复制" -- "我们不被允许更新旧的副本.")
   (P "函数" (C update) "和非确定性的inject, 即" (C ninject)
      ", 可以以常数的跨度实现, 但是确定性的inject需要更仔细地解决冲突, 并且需要"
      (C (@ O (@ lg (@ (@rm "degree") b)))) "的跨度, 其中更新序列" $b
      "的度是以被更新序列中的同一位置为目标的更新的最大数目.")
   (P "在本章的最后一节中, 我们描述单线程数组序列, 其允许以常数的功更新一个序列, 但是要在特定的限制之下.")
   (Para "collect"
         "实现" (C collect) "的主要代价是一个基于键对序列进行排序的排序步骤. 因此, collect的功和跨度由使用所刻画的比较函数"
         $f "进行 (比较) 排序的功和跨度决定.")
   (Para "聚合的代价"
         "聚合函数" (C iterate) ", " (C reduce) "和" (C scan)
         "的代价更难刻画, 因为它们依赖于其参数, 并且依赖于求值期间计算出的中间值.")
   ((Example "20.5" "迭代append的代价")
    "考虑使用" (C iterate) "来拼接以下的字符串序列:"
    (CB iterate append ,:nil (@seq ,:abc ,:d ,:e ,:f) dot)
    "如果我们只计入求值期间执行的" (C append) "函数的功, 我们得到的总功为" (C 22) ", 因为执行了以下的" (C append) "函数"
    (Ol (Li (C append ,:nil ,:abc) " (功为" $4 "),")
        (Li (C append ,:abc ,:d) " (功为" $5 "),")
        (Li (C append ,(st "abcd") ,:e) " (功为" $6 "), 以及")
        (Li (C append ,(st "abcde") ,:f) " (功为" $7 ")."))
    "现在考虑使用" (C iterate) "来拼接以下的字符串序列, 它是前一个序列的一个排列:"
    (CB iterate append ,:nil (@seq ,:d ,:e ,:f ,:abc))
    "如果我们使用数组序列规格只计入" (C append) "操作的功, 我们得到的总功为" (C 16) ", 因为执行了以下的" (C append) "操作"
    (Ol (Li (C append ,:nil ,:d) " (功为" $2 "),")
        (Li (C append ,:d ,:e) " (功为" $3 "),")
        (Li (C append ,(st "de") ,:f) " (功为" $4 "), 以及")
        (Li (C append ,(st "def") ,:abc) " (功为" $7 ").")))
   (P "因此, 我们在两个都具有" $4 "个元素的序列上使用了迭代, 却得到了不同的代价, 尽管这两个序列互为排列. "
      "原因在于总代价依赖于计算期间生成的中间值.")
   (Para (Span (C iterate) "的规格")
         "为了刻画" (C iterate) "的代价, 我们考虑" (C iterate) "的一次求值所生成的中间值, 其规格最初在"
         (SecRef "18.9") "中给出, 为方便起见复制于此."
         (MB (: (C iterate f x a =)
                (Cases (list $x (C "若 " (@abs a) = 0))
                       (list (C iterate f (@par (@ f x (@ix a 0))) (@par (@ix a 1 ..h (@abs a) - 1))) "否则.")))))
   (P "考虑" (CB iterate f v a) "的一次求值, 并令" (CB (@ (@scr "T") (iterate f v a)))
      "表示所执行的对于" $fdd "的调用连同参数的集合, 如以上的规格所定义. 我们将这个函数调用的集合称为" (C iterate) "的" (Term "迹")
      ", 并将" (C iterate) "的代价定义为这些调用的和.")
   ((CostSpec "20.3" (C iterate) "的代价")
    "考虑" (C iterate f v a) "的求值, 并令" (C (@ (@scr "T") (iterate f v a)))
    "表示所执行的对于" $fdd "的调用连同参数的集合 (迹). 功和跨度如下."
    (Calc (list (C (@ W (iterate f x a))) (C =)
                (C (@ O (1 + (@sum ((@ f y z) elem (@ (@scr "T") (iterate f x a)))) (@ W (@ f y z))))) #f)
          (list (C (@ S (iterate f x a))) (C =)
                (C (@ O (1 + (@sum ((@ f y z) elem (@ (@scr "T") (iterate f x a)))) (@ S (@ f y z))))) #f)))
   ((Example "20.6" "通过迭代排序")
    "作为一个有趣的例子, 考虑函数" (C mergeOne a x) ", 其使用一个假定的比较函数将序列" $a "与单元素序列" (C (@seq x))
    "归并. 该函数以" (C (@ O (lg n))) "的跨度执行" (C (@ O n)) "的功, 其中" $n "是输出序列中元素的总数目. 我们可以按照如下方式使用"
    (C mergeOne) "函数通过迭代对一个序列进行排序"
    (CB iterSort a = iterate mergeOne (@seq) a dot)
    (P "例如, 对于输入" (C a = (@seq 2 1 0)) ", " (C iterSort) "首先归并" (C (@seq)) "和" (C (@seq 2))
       ", 然后将结果" (C (@seq 2)) "与" (C (@seq 1)) "归并, 然后将得到的序列" (C (@seq 1 2)) "与" (C (@seq 0))
       "归并, 以获得最终的结果" (C (@seq 0 1 2)) ".")
    (P (C iterSort) "对于一个长度为" $n "的输入序列的迹由一集对于" (C mergeOne)
       "的调用构成, 其中第一个参数是大小从" $1 "到" (C n - 1) "不等的序列, 而其右参数总是一个单元素序列. 例如, 最后一个"
       (C mergeOne) "将前" (C (@par n - 1)) "个元素与最后一个元素归并, 倒数第二个" (C mergeOne) "将前"
       (C (@par n - 2)) "个元素与倒数第二个元素归并, 等等. 因此, 对于一个长度为" $n "的输入序列" $a ", 总功是"
       (CB (@ W (iterSort a)) <= (@sum (i = 1) (n - 1)) c cdot (@par 1 + i) = (@ O (@sp n 2)) dot))
    (P "使用迹, 我们也可以分析" (C iterSort) "的跨度. 既然我们迭代地在前一个元素之后加入每个元素, "
       "诸归并之间没有并行性, 但是在一个" (C mergeOne) "之内存在并行性, 其跨度是对数的. 我们可以将总跨度计算为"
       (CB (@ S (iterSort a)) <= (@sum (i = 1) (n - 1)) c cdot (@ lg (1 + i)) = (@ O (n lg n)) dot))
    (P "既然平均并行度为" (C (@ W n) / (@ S n) = (@ O (n / lg n)))
       ", 我们看到该算法具有合理数量的并行性. 不幸的是, 它做的功太多了."))
   (Note #:t (Span "算法" (C iterSort))
         "使用这种归约次序, 该算法实际上是从前往后工作的, 使用" (C mergeOne) "将每个元素" (Q "插入")
         "到一个已排序的前缀之中, 放置在正确的位置以维持已排序的次序. 因此, 该算法实现了著名的插入排序.")
   (Para (Span (C reduce) "的代价")
         "回忆一下, 对于" (C reduce) ", 我们曾指出计算的结果不受结合性函数应用的次序的影响, 而且事实上与用" (C iterate)
         "执行同样的计算的结果相同. 然而, " (C reduce) "的代价依赖于操作执行的次序.")
   ((Example "20.7" "reduce append的代价")
    "考虑用以下代码进行拼接"
    (CB reduce append ,:nil (@seq ,:abc ,:d ,:e ,:f) dot)
    "设以从左到右的次序执行append操作, 并使用数组序列规格计入它们的功. 总功是" (C 19) ", 因为执行了以下的" (C append) "操作"
    (Ol (Li (C append ,:abc ,:d) " (功为" $5 "),")
        (Li (C append ,(st "abcd") ,:e) " (功为" $6 "), 以及")
        (Li (C append ,(st "abcde") ,:f) " (功为" $7 ")."))
    "现在考虑以从右到左的次序执行" (C append) "操作. 我们得到的总代价为" (C 15) ", 因为执行了以下的" (C append) "操作"
    (Ol (Li (C append ,:e ,:f) " (功为" $3 "),")
        (Li (C append ,:d ,(st "ef")) " (功为" $4 "), 以及")
        (Li (C append ,:abc ,(st "def")) " (功为" $7 ").")))
   (Para (Span (C reduce) "的规格")
         "为了刻画reduce的代价, 我们基于其规格考虑它的迹, 该规格在" (SecRef "18.10") "中给出, 为方便起见复制于下."
         (MB (: (C reduce f id a =)
                (Cases (list (C id) (C "若 " (@abs a) = 0))
                       (list (C (@ix a 0)) (C "若 " (@abs a) = 1))
                       (list (C (@ f (reduce f id (@par (@ix a 0 ..h (@floor (@frac (@abs a) 2)) - 1)))
                                     (reduce f id (@par (@ix a (@floor (@frac (@abs a) 2)) ..h (@abs a) - 1)))))
                             "否则.")))))
   ((CostSpec "20.4" (C reduce) "的代价")
    "考虑" (C reduce f x a) "的求值, 并令" (C (@ (@scr "T") (reduce f x a)))
    "表示所执行的对于" $fdd "的调用连同参数的集合. 功和跨度定义为"
    (Calc (list (C (@ W (reduce f x a))) (C =)
                (C (@ O (1 + (@sum ((@ f y z) elem (@ (@scr "T") (reduce f x a)))) (@ W (@ f y z))))) #f)
          (list (C (@ S (reduce f x a))) (C =)
                (C (@ O (lg (@abs a) cdot (@max ((@ f y z) elem (@ (@scr "T") (reduce f x a)))) (@ S (@ f y z))))) #f)))
   (Para "reduce的功和跨度"
         "功的界就是所执行的总功, 我们通过对所有组合函数求和, 再加上" (C reduce) "自身的一来得到它. 跨度的界则更有趣. "
         (C lg (@abs a)) "这一项表达了" (C reduce) "的规格中的递归树至多" (C (@ O (lg (@abs a))))
         "深这一事实. 既然递归树中的每个结点的跨度至多为" (C (@max (@ f y z)) (@ S (@ f y z)))
         ", 任意从根到叶的路径的跨度至多为" (C (@ O (lg (@abs a) cdot (@max (@ f a b)) (@ S (@ f a b))))) ".")
   (Para (Span (C scan) "的代价")
         "正如在" (C iterate) "和" (C reduce) "中一样, " (C scan)
         "的代价规格依赖于中间结果. 但是, 这种依赖比我们的ADT规格所能表示的更复杂. 对于" (C scan)
         ", 我们止步于在假定我们用以扫描的函数执行" (C (@ O 1)) "的功和跨度的情况下给出一个代价规格.")
   ((CostSpec "20.5" (C scan) "的代价")
    "考虑表达式" (C scan f x a) ", 其中" $fdd "总是需要" (C (@ O 1)) "的功和跨度. 该表达式的功和跨度定义为"
    (Calc (list (C (@ W (scan f x a))) (C =) (C (@ O (@abs a))) #f)
          (list (C (@ S (scan f x a))) (C =) (C (@ O (lg (@abs a)))) #f)))
   (Sec "20.3" "树序列")
   (P "树序列的代价由" (Lnk "cost-20.6" "下面的代价规格")
      "给出. 该规格表示了一类使用平衡树来表示序列的实现的代价. 每个操作的代价与基于数组的规格类似, 并且许多是完全相同的, 即"
      (C length) ", " (C singleton) ", " (C isSingleton) ", " (C isEmpty) ", " (C collect) ", " (C iterate) ", "
      (C reduce) "和" (C scan) ".")
   (P "也存在区别. 操作" (C nth) "的功和跨度是对数的, 而不是常数的. 这是因为在基于平衡树的实现中, "
      "该操作必须遵循一条从根到叶的路径来找到所求的元素. 对于一个序列" $a ", 这样一条路径的长度为"
      (C (@ O (lg (@abs a)))) ". 尽管" (C nth) "在树序列上做更多的功, " (C append) "却做更少的功. 树序列上" (C append)
      "的功并不需要是线性的, 而是与较大序列的大小与较小序列的大小之比的对数成比例. 例如, 如果两个序列大小相同, 那么"
      (C append) "需要" (C (@ O 1)) "的功. 另一方面, 如果一个长度为" $n "而另一个为" $1 ", 那么功为" (C (@ O (lg n))) ". "
      (C update) "的功在树序列上也比在数组序列上更少.")
   (P "操作" (C map) "和" (C tabulate) "的功与数组序列的相同; 它们的跨度带来了额外的对数开销. " (C filter)
      "的功和跨度对于二者而言是相同的.")
   ((CostSpec "20.6" "树序列")
    "我们按照如下方式刻画" (Term "树序列") "的代价. 记号" T- "指的是相应操作的迹. " (C scan) "的规格假定" $f "具有常数的功和跨度."
    (CostTab
     (("操作") ("功") ("跨度"))
     ((length a) (1) (1))
     ((singleton x) (1) (1))
     ((isSingleton x) (1) (1))
     ((isEmpty x) (1) (1))
     ((nth a i) (lg (@abs a)) (lg (@abs a)))
     ((tabulate f n) (1 + (@sum (i = 0) n) (@ W (@ f i))) (1 + lg n + (@max (i = 0) n) (@ S (@ f i))))
     ((map f a) (1 + (@sum (x elem a)) (@ W (@ f x))) (1 + lg (@abs a) + (@max (x elem a)) (@ S (@ f x))))
     ((filter f a) (1 + (@sum (x elem a)) (@ W (@ f x))) (1 + lg (@abs a) + (@max (x elem a)) (@ S (@ f x))))
     (((@ subseq a i j)) (1 + (@ lg (@abs a))) (1 + (@ lg (@abs a))))
     ((append a b) (1 + (@abs (@ lg ((@abs a) / (@abs b))))) (1 + (@abs (@ lg ((@abs a) / (@abs b))))))
     ((flatten a) (1 + (@abs a) (@ lg ((@sum (x elem a)) (@abs x)))) (1 + (@ lg ((@abs a) + (@sum (x elem a)) (@abs x)))))
     ((inject a b) (1 + (@par (@abs a) + (@abs b)) lg (@abs a)) (1 + (@ lg ((@abs a) + (@abs b)))))
     ((ninject a b) (1 + (@par (@abs a) + (@abs b)) lg (@abs a)) (1 + (@ lg ((@abs a) + (@abs b)))))
     ((collect f a) (1 + (@ W f) cdot (@abs a) lg (@abs a)) (1 + (@ S f) cdot (@sp lg 2) (@abs a)))
     ((iterate f x a) (1 + (@sum ((@ f y z) elem ,T-)) (@ W (@ f y z))) (1 + (@sum ((@ f y z) elem ,T-)) (@ S (@ f y z))))
     ((reduce f x a) (1 + (@sum ((@ f y z) elem ,T-)) (@ W (@ f y z)))
                     (lg (@abs a) cdot (@max ((@ f y z) elem ,T-)) (@ S (@ f y z))))
     ((scan f x a) ((@abs a)) (lg (@abs a)))))
   (Sec "20.4" "列表序列")
   (P "下面的代价规格定义了列表序列的代价. 该规格表示了一类使用 (链接的) 列表来表示序列的实现的代价. "
      "基于列表的实现中的决定性代价是这种表示的顺序本性: 访问位置" $i "处的元素需要从头部遍历列表到" $i ", 这导致"
      (C (@ O i)) "的功和跨度. 因此, 基于列表的实现几乎不暴露任何并行性. 它们的主要优势在于对序列的" (Term "头部") "和"
      (Term "尾部") "的访问是快速的, 它们分别定义为序列的第一个元素, 以及序列的从第二个元素开始的后缀.")
   (P "每个操作的功与基于数组的规格类似. 既然该数据结构大体上是串行的, 每个操作的跨度基本上与其功相同, "
      "只是总和是对其组成部分的跨度取的. " (C subseq) "操作的功和跨度依赖于子序列的起始位置, "
      "因为基于列表的表示可以共享它们的后缀.")
   ((CostSpec "20.7" "列表序列")
    "我们按照如下方式刻画" (Term "列表序列") "的代价. 记号" T- "指的是相应操作的迹. " (C scan) "的规格假定" $f "具有常数的功和跨度."
    (CostTab
     (("操作") ("功") ("跨度"))
     ((length a) (1) (1))
     ((singleton x) (1) (1))
     ((isSingleton x) (1) (1))
     ((isEmpty x) (1) (1))
     ((nth a i) (i) (i))
     ((tabulate f n) (1 + (@sum (i = 0) n) (@ W (@ f i))) (1 + (@sum (i = 0) n) (@ S (@ f i))))
     ((map f a) (1 + (@sum (x elem a)) (@ W (@ f x))) (1 + (@sum (x elem a)) (@ S (@ f x))))
     ((filter f a) (1 + (@sum (x elem a)) (@ W (@ f x))) (1 + (@sum (x elem a)) (@ S (@ f x))))
     ((subseq a (@tup i j)) (1 + i) (1 + i))
     ((append a b) (1 + (@abs a)) (1 + (@abs a)))
     ((flatten a) (1 + (@abs a) + (@sum (x elem a)) (@abs x)) (1 + (@abs a) + (@sum (x elem a)) (@abs x)))
     ((update a (@tup i x)) (1 + (@abs a)) (1 + (@abs a)))
     ((inject a b) (1 + (@abs a) + (@abs b)) (1 + (@abs a) + (@abs b)))
     ((ninject a b) (1 + (@abs a) + (@abs b)) (1 + (@abs a) + (@abs b)))
     ((collect f a) (1 + (@ W f) cdot (@abs a) lg (@abs a)) (1 + (@ S f) cdot (@abs a) lg (@abs a)))
     ((iterate f x a) (1 + (@sum ((@ f y z) elem ,T-)) (@ W (@ f y z))) (1 + (@sum ((@ f y z) elem ,T-)) (@ S (@ f y z))))
     ((reduce f x a) (1 + (@sum ((@ f y z) elem ,T-)) (@ W (@ f y z))) (1 + (@sum ((@ f y z) elem ,T-)) (@ S (@ f y z))))
     ((scan f x a) ((@abs a)) ((@abs a))))
    "{译注: 原文" (C filter f a) "一行的功和跨度中将" $f "写作" $p ", 最后一行写作" (C scan f a) ", 应为笔误.}")
   (Remark "既然它们是串行的, 基于列表的序列对于并行算法设计来说通常效果不佳.")))
(define ch21
  (list
   (Ch "21" "例子")
   (P "本章呈现" (Lnk "sec-18" "序列那一章") "及其" (Lnk "sec-20" "代价规格")
      "的使用例子. 这些例子包括计算机科学中的一个经典问题, 即计算素数的几种解法. 除此之外, "
      "我们也简要讨论可以如何推广" (Lnk "sec-18.1" "之前引入") "的用于构建序列的基于概括的记号, "
      "使其能够在多个定义域 (或变量) 上操作.")
   (Sec "21.1" "杂例")
   ((Problem "21.1" "二维中的点")
    "我们想要创建一个由二维空间中的点" (C (@tup x y)) "构成的序列, 其坐标是满足以下条件的自然数: "
    (CB 0 <= x < n " 且 " 1 <= y < n dot)
    "例如, 对于" (C n = 3) ", 我们想要构造序列"
    (CB (@seq (@tup 0 1) (@tup 0 2) (@tup 1 1) (@tup 1 2) (@tup 2 1) (@tup 2 2)) dot)
    "给出一个解决这个问题的算法, 并且既以朴素的SPARC记号也以使用概括的记号写出该算法.")
   ((Algorithm "21.1" "二维点")
    "以下算法生成所期望的点序列:"
    (Prog
     (0 points2D n =)
     (1 flatten ,:gap lp% tabulate ,:gap lp% lambda x dot tabulate (@par lambda y dot (@tup x (y + 1))))
     (18.4 (@par n - 1) rp%)
     (9.1 n rp% dot))
    "使用" (ERef "句法" "18.2") "的基本序列概括记号, 我们可以更简洁地将同样的代码表达为"
    (CB points2D n = flatten (@ang (@ang (@tup x y) : 1 <= y < n) : 0 <= x < n) dot)
    "通过稍微扩展概括记号以允许多个变量, 我们将同样的算法表达为"
    (CB points2D n = (@ang (@tup x y) : 1 <= y < n cm 0 <= x < n) dot))
   ((Example "21.1")
    "对于给定的" $n ", 算法首先生成具有以下形式的序列"
    (NLines ("21.1" "0em" la% (@seq (@tup 0 1) (@tup 0 2) ... (@tup 0 (n - 1))))
            ("21.2" "0.6em" (@seq (@tup 1 1) (@tup 1 2) ... (@tup 1 (n - 1))))
            ("21.3" "0.6em" ..v)
            ("21.4" "0.6em" (@seq (@tup (n - 1) 1) (@tup (n - 1) 2) ... (@tup (n - 1) (n - 1))))
            ("21.5" "0em" ra%))
    "然后使用" (C flatten) "将内部的序列连接起来.")
   (Important "注意到在" (Lnk "alg-21.1" "上面的算法") "所用的第二种" (Q "多变量概括") "方法中, " (C flatten)
              "是隐藏的. 因此, 当使用这样的多变量记号时, 我们必须计入" (C flatten) "的代价.")
   ((Exercise "21.2" "分析二维点")
    "分析" (Lnk "alg-21.1" "上面给出的") "生成二维点的算法的代价.")
   ((Problem "21.3" "三维中的点")
    "以" (ERef "问题" "21.1") "为基础, 设我们想要生成三维中的点, 并将点限制为那些坐标" (C (@tup x y z)) "是满足以下条件的自然数的点"
    (CB 0 <= x <= n - 1 cm 1 <= y <= n " 且 " 2 <= z <= n + 1 dot)
    "给出一个解决这个问题的算法, 既使用朴素的SPARC记号也使用序列概括.")
   ((Algorithm "21.2")
    "使用" (ERef "句法" "18.2") "的基本序列概括记号, 我们可以将用于计算所有这样的点的序列的代码写成"
    (Prog
     (0 points3D n =)
     (1 flatten (@ang flatten (@ang (@ang (@tup x y z) : 2 <= z <= n + 1) : 1 <= y <= n) : 0 <= x <= n - 1) dot))
    "我们也可以更简洁地将同样的算法写成"
    (Prog
     (0 points3D n =)
     (1 (@ang (@tup x y z) : 0 <= x <= n - 1 cm 1 <= y <= n cm 2 <= z <= n + 1) dot))
    "正如在" (ERef "算法" "21.1") "中一样, 多变量记号产生了一个简洁的算法, "
    "但是对于算法的代价进行推理需要将该算法翻译为更基本的记号, 这样才能计入隐藏的" (C flatten) ".")
   ((Problem "21.4" "Descartes积")
    "呈现一个返回两个序列的Descartes积的算法. 例如, 对于序列" (C a = (@seq 1 2)) "和"
    (C b = (@seq ,(Mn "3.0") ,(Mn "4.0") ,(Mn "5.0"))) ", 算法应该返回" $a "和" $b "的Descartes积, 其为"
    (CB a times b = (@seq (@tup 1 ,(Mn "3.0")) (@tup 1 ,(Mn "4.0")) (@tup 1 ,(Mn "5.0"))
                          (@tup 2 ,(Mn "3.0")) (@tup 2 ,(Mn "4.0")) (@tup 2 ,(Mn "5.0"))) dot))
   ((Algorithm "21.3" "Descartes积")
    "使用" (ERef "句法" "18.2") "的基本序列概括记号, 我们可以将计算两个序列的Descartes积的算法写成"
    (Prog
     (0 CartesianProduct (@tup a b) =)
     (1 flatten (@par map (@par lambda x dot map (@par lambda y dot (@tup x y)) b) a) dot))
    "使用多变量序列概括记号, 我们可以将同样的算法写成"
    (Prog
     (0 CartesianProduct (@tup a b) =)
     (1 (@ang (@tup x y) : x elem a cm y elem b) dot)))
   ((Exercise "21.5" "所有的连续子序列")
    "呈现一个生成给定序列的所有连续子序列的算法.")
   (Solution "以下算法找出序列" $a "的所有连续子序列:"
             (CB (@ang a (@seq i ... j) : 0 <= i < (@abs a) cm i <= j < (@abs a)) dot)
             "同样的算法可以更简单地写成"
             (CB (@ang a (@seq i ... j) : 0 <= i <= j < (@abs a)) dot)
             "以简化的序列概括记号来写, 这等价于"
             (CB flatten (@ang (@ang (@ix a i ..h j) : i <= j < (@abs a)) : 0 <= i < (@abs a)))
             "我们可以进一步将其翻译为"
             (NLines ("21.6" "0em" flatten ,:gap lp% tabulate ,:gap lp% lambda i dot tabulate (@par lambda j dot (@ix a i ..h i + j)))
                     ("21.7" "17.2em" (@par (@abs a) - i) rp%)
                     ("21.8" "8em" (@abs a) rp% dot))
             "{译注: 原文倒数第二个公式中的子序列写作" (C (@ix a i ..h i + j)) ", 与" $j "的范围不符; 式" (EqRef "21.7")
             "写作" (C (@par (@abs a) - i - 1)) ", 这样会漏掉直到末尾的子序列. 二者应为笔误.}")
   ((Exercise "21.6" "所有子序列的代价分析")
    "分析你为" (ERef "练习" "21.5") "给出的算法的代价.")
   (Solution "考虑来自" (Lnk "ex-21.5" "上一个练习的解答") "的算法:"
             (CB (@ang (@ix a i ..h j) : 0 <= i < (@abs a) cm i <= j < (@abs a)) cm)
             "其从序列" $a "中抽取出所有的连续子序列."
             (P "回忆一下, 该记号等价于一个嵌套的" (C tabulate) ", 首先遍历下标" $i ", 然后在内部遍历下标" $j
                ". 然后结果被" (C flatten) "展平. " (C tabulate) "的嵌套允许所有对于" (C (@ix a i ..h j)) " (即"
                (C subseq) ") 的调用并行运行. 令" (C n = (@abs a)) ". 总共存在"
                (CB (@sum (i = 1) n) i = n i* (@par n + 1) / 2 = (@ O (@sp n 2)))
                "个连续子序列, 因而有同样多的对" (C subseq) "的调用, 根据代价规格, 其中每个都具有常数的功和跨度. 因此, 嵌套的"
                (C tabulate) "和" (C subseq) "的功是" (C (@ O (@sp n 2))) ". 内部的" (C tabulate) "的跨度是内部的"
                (C subseq) "的跨度的最大值, 即" (C (@ O 1)) ". 外部的" (C tabulate) "的跨度是内部的" (C tabulate)
                "的最大值, 其又是" (C (@ O 1)) ". 最后的" (C flatten) "需要" (C (@ O (@sp n 2))) "的功和"
                (C (@ O (lg n))) "的跨度, 因为所有子序列的总长度是" (C (@frac (n i* (@par n + 1)) 2) = (@ O (@sp n 2)))
                ", 并且" (C (@abs a) = n) ". 因此, 总功和总跨度为"
                (Calc (list (C (@ W e)) (C =) (C (@ O (@sp (@abs a) 2))) #f)
                      (list (C (@ S e)) (C =) (C (@ O (lg (@abs a)))) #f))))
   ((Exercise "21.7" "带有条件的概括")
    "给定自然数的序列" $a "和字母表中字母的序列" $b ", 我们想要计算出将" $a "的每个偶数元素与" $b "的所有元音元素配对的序列.")
   (Solution "通过添加对于偶数成立的过滤谓词" (C isEven) ", 以及对于元音成立的过滤谓词" (C isVowel) ", 我们可以简单地将其写成"
             (CB (@ang (@tup x y) : x elem a cm y elem b \| isEven x cm isVowel y))
             "{译注: 原文此处漏掉了" (C isVowel) "的参数" $y ".} 以我们更基本的记号来写, 这翻译为"
             (CB flatten (@ang (@ang (@tup x y) : y elem b \| isVowel y) : x elem a \| isEven x) dot))
   (Remark #:t (Span "消除" (C flatten))
           "在本节中, 我们考虑了在坐标为自然数的点的空间上的二维和三维几何例子. 对于这些特定的例子, 我们可以消除对于"
           (C flatten) "的需要, 办法是将多维空间投影到一个一维空间, 并使用自然数上的算术来恢复点的坐标. 然而, "
           "这种技术并不能推广. 例如, 如果我们在两个字符串 (字符的序列) 上进行映射, "
           "那么不存在一种类似的方式能将两个字符串高效地投影为一个我们可以在其上映射的字符串.")
   (Remark #:t "概括"
           "许多编程语言支持基于集合概括的句法, 有时直接用于集合 (例如SETL), 或者用于其他的值的容器, 例如列表, 序列, "
           "或者映射 (例如Python, Haskell和Javascript). 然而, 概括的句法在诸语言之间并不统一. 的确, "
           "即便是在集合论的数学文本之间, 集合概括的句法也各不相同. 在我们的用法中, 我们试图保持自身一致, "
           "但是我们并不总是与别处的用法一致.")
   (Sec "21.2" "计算素数")
   ((Problem "21.8" "素数")
    (Term "素数") "问题要求找出所有小于一个给定的自然数" $n "的素数.")
   (P "回忆一下, 一个自然数" $n "是素数, 如果其恰有两个不同的因数" $1 "和它自身. 例如, 数字" $1 "不是素数, 但是" $2 ", " $3 ", "
      $7 "和" (C 9967) "是素数. 为了简单起见, 我们在本节的剩余部分假定" (C n >= 2) ".")
   (P #:attr* '((id "obs-21.2")) (B "观察. ")
      "如果一个自然数" $n "不是素数, 那么它有一个至多为" $rootn "的因数 {译注: 即异于" $1 "的因数}.")
   (P "这一观察成立, 因为对于任意的" (C i times j = n) ", 要么" $i "要么" $j "小于等于" $rootn ".")
   ((Algorithm "21.4" "暴力素性测试")
    (Prog
     (0 isPrime n =)
     (1 let)
     (2 all = (@ang n mod% i : 1 <= i <= (@floor (@sqrt n))))
     (2 divisors = (@ang x : x elem all \| x = 0))
     (1 in)
     (2 (@abs divisors) = 1)
     (1 end)))
   (Para "暴力素性测试的代价"
         "让我们基于数组序列代价规格计算这个算法的功和跨度. 算法构造一个长度为" (C (@floor (@sqrt n)))
         "的序列, 然后对其进行过滤. 既然计算" (C n mod% i) "以及检查一个值为零" (C x = 0)
         "的功是常数的, 基于数组序列的代价, 我们可以将功写成"
         (CB (@ (@sb W isPrime) n) = (@ O (1 + (@sum (i = 1) (@floor (@sqrt n))) (@ O 1))) = (@ O (@sqrt n)) dot)
         "{译注: 原文将" (C n mod% i) "写作" (C i mod% n) ", 应为笔误.}")
   (P "类似地, 我们可以将跨度写成"
      (CB (@ (@sb S isPrime) n) = (@ O (lg (@sqrt n) + (@max (i = 1) (@floor (@sqrt n))) (@ O 1))) = (@ O (lg n)) dot)
      "其中的加项" (C lg (@sqrt n)) "来自" (C filter) "的代价规格.")
   (P "既然并行度是功与跨度之比, 它是"
      (CB (@ O (@frac (@sqrt n) (lg (@sqrt n)))) dot)
      "这并不是丰富的并行性, 但是足够了, 尤其是因为功很小.")
   ((Algorithm "21.5" "素数问题的暴力解法")
    "既然我们现在可以测试一个数的素性, 我们就可以通过测试直到" $n "的数来解决素数问题. "
    "我们可以按照如下方式编写这样一个暴力算法的代码."
    (Prog
     (0 primesBF n =)
     (1 let)
     (2 all = (@ang i : 1 < i < n))
     (2 primes = (@ang x : x elem all \| (@ isPrime x)))
     (1 in)
     (2 primes)
     (1 end)))
   (P "让我们分析功和跨度, 仍然使用数组序列. 使用" (C tabulate) "构造序列" (C all) "需要线性的功. 对" (C all)
      "进行过滤所需的功是对" (C isPrime) "的调用的功之和; 因此我们有"
      (Calc (list (C (@ (@sb W primesBF) n)) (C =) (C (@ O ((@sum (i = 2) (n - 1)) 1 + (@ (@sb W isPrime) i)))) #f)
            (list #f (C =) (C (@ O ((@sum (i = 2) (n - 1)) 1 + (@sqrt i)))) #f)
            (list #f (C =) (C (@ O (@sp n (3 / 2)))) #f))
      "类似地, 跨度由对" (C isPrime) "的调用的跨度的最大值以及一个对数加项主导."
      (Calc (list (C (@ (@sb S primesBF) n)) (C =) (C (@ O (lg n + (@max (i = 2) n) (@ (@sb S isPrime) i)))) #f)
            (list #f (C =) (C (@ O (lg n + (@max (i = 2) n) lg i))) #f)
            (list #f (C =) (C (@ O (lg n))) #f))
      "因而并行度是"
      (CB (@frac (@ (@sb W primesBF) n) (@ (@sb S primesBF) n)) = (@frac (@sp n (3 / 2)) (lg n)) dot)
      "这是大量的并行性, 但是以大量的功为代价.")
   (P "我们可以改进该算法的功, 因为该算法反复地与因数进行检查, 做了许多冗余的功. 为了测试一个数" $m
      "是否是素数, 算法检查其因数, 然后它对" $m "的倍数, 例如" (C 2 i* m cm 3 i* m cm ...)
      ", 检查基本上相同的因数, 这些因数在很大程度上重叠, 因为如果一个数整除" $m ", 那么它也整除" $m "的倍数.")
   (P "我们通过更主动地消除那些是" (Term "合数") " (即不是素数) 的数来消除这种冗余. 基本的想法是创建一集直到" $n
      "的合数, 并将其用作一个" (Term "筛子") ". 生成这样一个筛子很容易: 对于任意的数" (C i <= (@sqrt n))
      ", 我们只需要包含其直到" $n/i "倍的倍数. 生成了筛子之后, 剩下的就是让直到" $n
      "的数通过筛子. 为了并行地做到这一点, 我们可以使用" (C inject) ", 或者事实上使用 (非确定性的) " (C ninject)
      ", 因为对于同一位置的所有更新注入的都是同一个值.")
   ((Exercise "21.9")
    "为了生成" $2 "和" $n "之间的所有合数, 证明只需考虑所有满足" (C 1 <= i <= (@sqrt n)) "的" (C i elem NN) "以及" $i
    "的所有直到" $n/i "倍的倍数即可.")
   (Solution "根据" (Lnk "obs-21.2" "上面的观察") ", 任意的合数" $n "都有一个至多为" $rootn "的因数. 因此, 考虑小于等于" $rootn
             "的数的倍数就足够了.")
   ((Algorithm "21.6" "素数筛")
    "下面的伪代码呈现了素数筛算法. 想法是将筛子构造为一个长度为" $n "的布尔值" (C true) "的序列, 然后通过将" (C false)
    "写入所有对应于合数的位置来更新该序列. 剩余的" (C true) "值指示了素数."
    (Prog
     (0 primeSieve n =)
     (1 let)
     (2 "(* 合数. *)")
     (2 cs = (@ang i * j : 2 <= i <= (@floor (@sqrt n)) cm 2 <= j <= n / i))
     (2 sieve = (@ang (@tup x false) : x elem cs))
     (2 all = (@ang true : 0 <= i < n))
     (2 isPrime = ninject all sieve)
     (2 primes = (@ang i : 2 <= i < n \| (@ix isPrime i) = true))
     (1 in)
     (2 primes)
     (1 end)))
   (Para "筛法的代价"
         "为了进行分析, 我们将考虑算法的诸阶段, 并表明功和跨度是合数总数目的函数, 我们将该数目记作" $m "."
         (Ul (Li "生成每个合数需要常数的功, 因为它只是一次乘法. 生成合数序列的功对于合数的总数目" $m
                 "而言是线性的. 由于" (C flatten) ", 跨度是" (C (@ O (lg n)))
                 ". 构造筛子需要对于其长度 (即" $m ") 而言线性的功, 以及常数的跨度.")
             (Li (C ninject) "的功也与" (C sieve) "的长度" $m "成比例, 并且其跨度是常数.")
             (Li "使用" (C tabulate) "和" (C filter) "计算" (C primes) "的功与" $n "成比例, 并且跨度是" (C (@ O (lg n))) ".")))
   (P "因此, 总功与合数的数目" $m "成比例, 其大于" $n ", 而总跨度是" (C (@ O (@ lg (n + m)))) ". 为了计算" $m
      ", 我们可以将从" $2 "到" (C (@floor (@sqrt n))) "的每个" $i "所拥有的倍数的数目加起来, 即"
      (Calc (list $m (C =) (C (@sum (i = 2) (@floor (@sqrt n))) (@ceil (@frac n i))) #f)
            (list #f (C <=) (C (@par n + 1) (@sum (i = 2) (@floor (@sqrt n))) (@frac 1 i)) #f)
            (list #f (C <=) (C (@par n + 1) (@ H (@floor (@sqrt n)))) #f)
            (list #f (C <=) (C (@par n + 2) ln (@sp n (1 / 2))) #f)
            (list #f (C =) (C (@frac (n + 2) 2) ln n) #f))
      "这里" (C (@ H n)) "是第" $n "个调和数, 已知其以" (C ln n) "为下界, 并以" (C ln n + 1) "为上界. 因此, 我们有"
      (Calc (list (C (@ (@sb W primeSieve) n)) (C =) (C (@ O (n lg n))) #f)
            (list (C (@ (@sb S primeSieve) n)) (C =) (C (@ O (lg n))) #f))
      "因此, 我们已经将功从" (C (@ O (@sp n (3 / 2)))) "减少到了合理得多的" (C (@ O (n lg n))) ".")
   (Remark "这里描述的计算素数的算法可以追溯到古代, 被归功于昔兰尼的Eratosthenes, 一位希腊数学家.")))
(define ch22
  (list
   (Ch "22" "瞬态和单线程序列")
   (P "本章涵盖支持常数功更新的" (Lnk "sec-18" "序列") "实现.")
   (Sec "22.1" "持久和瞬态的实现")
   (Para "持久数据结构"
         "我们到目前为止所讨论的实现和代价模型都是" (Q "非破坏性") "的, 其意义在于, 如果我们使用一个序列, 例如将该序列传递给诸如"
         (C map) ", " (C update) "或" (C inject) "这样的操作, 那么在该操作完成之后序列保持不变. 这样的实现有时被称为"
         (Term "纯的") "或" (Term "持久的") ".")
   (P "持久性一般是一种合意的性质. 一些算法受益于持久性, 并且它对于并行是安全的. 但是持久性确实伴随着代价, "
      "因为我们不被允许破坏性地就地更新数据. 例如, 在" (Lnk "sec-20.2" "数组序列") "中, " (C update a (@tup i v)) "和"
      (C inject a b) "操作需要" (C (@ Omega (@abs a))) "的功, 因为它们必须复制序列" $a ". 在" (Lnk "sec-20.3" "树序列") "中, "
      (C update a b) "和" (C inject a b) "需要" (C (@ Theta (lg (@abs a)))) "和"
      (C (@ Theta (lg (@abs a) + lg (@abs b)))) "的功, 但是在一些算法中这仍然很高.")
   (Para "瞬态数据结构"
         "持久性并不总是必要的. 例如, 一个算法可能以一种" (Q "线性") "的方式使用一个数据结构, 即其使用, 或者更精确地说"
         (Q "消耗") "该数据结构的一个实例不超过一次. 线性是相对常见的, 特别是在顺序算法之中. 例如, "
         "一个算法可能在每个步骤消耗一个数据结构的一个实例, 并创建一个新的实例, 其又在另一个步骤中被消耗. "
         "在这样的使用情形下, 我们可以在该数据结构的实现中采用破坏性更新: 因为一个实例永远不会被消耗超过一次, "
         "当制造新的实例时破坏或者重用它是安全的. 我们将销毁现有实例的数据结构实现称为" (Term "瞬态的") ".")
   (Para "瞬态实现的缺点"
         "尽管它们可以是高效的, 瞬态实现有一个重要的缺点: 它们一般对于并行不是安全的. 作为一个例子, 考虑以下三个序列:"
         (Aligned "left center left"
                  ((a) (=) ((@seq 0 1 ... (n - 1))))
                  ((b) (=) ((@seq (@tup 0 0) (@tup 1 2) (@tup 2 4) ... (@tup (n - 1) (2 i* n - 2)))))
                  ((c) (=) ((@seq (@tup 0 1) (@tup 1 3) (@tup 2 5) ... (@tup (n - 1) (2 i* n - 1))))))
         "使用瞬态序列, 以下这段将序列" $b "和" $c "注入到另一序列" $a "之中的代码的结果是非确定性的:"
         (CB inject a b // inject a c dot)
         "这段代码有多达" (C (@sp 2 n)) "种不同的结果: 位置" $i "处的元素要么是第" $i "个偶数, 要么是第" $i "个奇数.")
   (P "因此, 瞬态实现可以使得对于并行算法的正确性进行推理变得富有挑战性, 因为我们必须考虑指数数目的可能性. "
      (Lnk "sec-8" "之前的一章") "更详细地涵盖了这一主题. 然而, 这并不意味着应该不惜一切代价避免瞬态数据结构. "
      "它们在顺序算法中通常是可以接受的. 即便是在并行算法中, 有时也有可能以一种结构化的方式使用它们, "
      "并确立它们不会损害正确性.")
   (Sec "22.2" "瞬态序列")
   (Para "常数功的更新"
         "通过改变" (C update) ", " (C inject) "和" (C ninject) "原语以破坏性地更新输入数组, 我们可以创建"
         (Lnk "sec-19" "数组序列") "的一个瞬态版本. 对于一个长度为" $m "的更新序列, 得到的实现具有以下改进的界:"
         (Ul (Li (C update) "的功和跨度为" (C (@ O 1)) ",")
             (Li (C inject) "的功为" (C (@ O m)) ", 跨度为" (C (@ O (lg d))) ", 其中" $d "是更新序列的度,")
             (Li (C ninject) "的功为" (C (@ O m)) ", 跨度为" (C (@ O 1)) ".")))
   (P "注意到这一实现比持久的实现功效率高得多, 因此如果算法执行许多更新, 那么它可以在复杂度上造成真正的区别.")
   (Sec "22.3" "单线程序列")
   (P "单线程序列数据结构提供了一个特定的接口, 其在一些情形下能够结合瞬态序列和持久序列的优点. 该数据结构是持久的" --
      "其函数没有外部可见的作用" -- "但是其实现在内部使用良性作用. 这些良性作用使得代价规格更加微妙.")
   ((Example "22.1")
    "回忆一下, 函数" (C update a (@tup i v)) "在位置" $i "处以值" $v "更新序列" $a ", 返回新的序列, 而" (C inject a b)
    "使用下标-值序对的序列" $b "来更新序列" $a " (每个值都被写入到对应的下标处). 使用数组的代价, " (C update) "需要"
    (C (@ Theta (@abs a))) "的功, 而" (C inject) "需要" (C (@ Theta ((@abs a) + (@abs b)))) "的功."
    (P "我们可以按照如下方式使用" (C update) "来实现" (C inject) "."
       (CB inject a b = iterate update a (@par reverse b))
       "这段代码在" $a "上进行迭代, 作出" $b "中所刻画的每一个更新. 除了完全顺序之外, 问题在于每次更新都做"
       (C (@ Theta (@abs a))) "的功, 所以总功是" (C (@ O ((@abs a) cdot (@abs b)))) ", 而不是" (C (@ O ((@abs a) + (@abs b))))
       ". 问题在于, 为每次更新都复制序列是一种浪费."))
   ((DataType "22.1" "单线程序列")
    "对于任意的元素类型" $alpha ", " $alpha "-" (Term "单线程序列") " (stseq) 数据类型是由所有的" $alpha "-stseq的集合构成的类型"
    (C TT_alpha) ", 以及以下的函数."
    (Aligned "left center left"
             ((fromSeq) (:) (SS_alpha -> TT_alpha))
             ((toSeq) (:) (TT_alpha -> SS_alpha))
             ((nth) (:) (TT_alpha -> NN -> alpha))
             ((update) (:) (TT_alpha -> (@par NN times alpha) -> TT_alpha))
             ((inject) (:) (TT_alpha -> (@sb SS (NN times alpha)) -> TT_alpha)))
    "其中" (C SS_alpha) "是标准的序列, 并且" (C nth) ", " (C update) "和" (C inject) "的行为与它们对于标准序列的行为一样.")
   (P "一个" (C stseq) "基本上就是一个序列, 但是只有非常少的功能. 除了与序列之间的相互转换以外, 仅有的函数是从序列的一个位置读取 ("
      (C nth) "), 更新序列的一个位置 (" (C update) "), 或者更新序列中的多个位置 (" (C inject)
      "). 要使用序列库中的其他函数, 我们需要将一个" (C stseq) "转换回一个序列 (使用" (C toSeq) ").")
   (P "为了定义代价规格, 我们需要区分一个" (C stseq) "的最新版本和更早的版本. 每当我们更新一个序列时, 我们都创建了一个新的版本, "
      "而由于持久性, 旧的版本仍然存在. 然后, 代价规格对于更新最新版本和旧版本给出不同的代价. "
      "这里我们只定义更新和访问最新版本的代价, 因为这是我们将会使用" (C stseq) "的唯一方式.")
   ((CostSpec "22.2" "单线程数组序列")
    (CostTab
     (() ("功") ("跨度"))
     ((fromSeq a) ((@ O (@abs a))) ((@ O 1)))
     ((toSeq a) ((@ O (@abs a))) ((@ O 1)))
     ((nth a i) ((@ O 1)) ((@ O 1)))
     ((update a (@tup i v)) ((@ O 1)) ((@ O 1)))
     ((inject a b) ((@ O (@abs b))) ((@ O (@ lg (@ (@rm "degree") b))))))
    "{译注: 原文最后一行的跨度中写作" (C (@ (@rm "degree") d)) ", 应为笔误.}")
   (P "在该代价规格中, " (C nth) "和" (C update) "的功都是" (C (@ O 1))
      ", 渐近地说这已经是我们所能得到的最好结果了. 然而, 再次强调, 这仅在" $a "是一个序列的最新版本时成立 (即没有其他人更新过它). "
      (C inject) "的功与更新的数目成比例. 它可以被视为" (C update) "的一个并行版本.")
   ((Example "22.2" "重访以update实现的inject")
    "如果我们回到我们之前的例子:"
    (CB inject a b = iterate update a (@par reverse b))
    "使用单线程数组序列, 功现在就是" (C (@ Theta (@abs b))) ", 因为" (C (@abs b))
    "次更新中的每一次都需要常数的功, 并且每次更新都是对于最后的版本进行的. 然而, 跨度也是" (C (@ Theta (@abs b)))
    ", 因为iterate是完全顺序的. 因此, 内置的" (C inject) "对于并行而言要好得多, 但是它们都需要同样多的功.")
   (Para "在本书中的应用"
         "在本书中, 我们可以将" (C stseq) "用于一些图算法, 包括广度优先搜索 (BFS) 和深度优先搜索 (DFS), 以及用于散列表.")
   (SSec "22.3.1" "实现")
   (P "你或许会好奇单线程序列可以如何实现, 使得它们表现得是纯函数式的, 却又匹配给定的代价规格. 这里我们只简要概述一种方法.")
   (P "想法是为每个序列保持一个版本号, 并为序列中的每个位置保持一个版本列表. 每当序列以" (C update) "或" (C inject)
      "被更新时, 版本号就递增. 一个版本列表是对于相应位置的所有更新的一个链表, 每个更新都带有作出更新时的版本号. "
      "最近的版本保持在列表的头部, 其余的以递减次序保持. 一个可变的 (不纯的) 数组被用来保持指向每个列表头部的指针, "
      "并且版本号也是可变的.")
   (P "现在我们考虑如何对于最近的版本进行查找和更新. 对于查找, 我们可以直接看给定的位置, 并从链表的头部取第一个值. "
      "这需要常数的功. 进行更新需要更新版本号, 抓取适当的列表, 将值和版本号添加到列表的前端, "
      "然后使用变更写回列表的新头部 (如果处理得当, 这是一种良性作用). 更新也需要常数的功. 查找或更新旧的版本则更昂贵. "
      "查找需要从给定的位置抓取列表, 然后在列表中寻找正确的版本. 更新需要复制整个数组.")
   (P "有两个棘手的方面. 第一个是确保列表不会变得太大. 这可以这样实现, 一旦更新的数目等于序列的长度, 就复制整个数组. "
      "第二个是在并行环境中确保安全, 这可以通过使用原子的读-修改-写操作来达成. 我们将在本课程的最后部分简要地涵盖这样的操作.")))
(define ch23
  (list
   (Ch "23" "树序列")
   (P "在本章中, 我们呈现一种基于平衡树的序列实现的概览. 该实现以一种最小的树实现作为参数, 其基本上只允许将一棵树切成两棵 (暴露), "
      "以及将两棵树拼接起来 (连接).")
   (Important "这是新近起草的一章. 它是不完整的, 而且很可能有错误 (请毫不犹豫地指出它们). 它目前是在高层次上写的, 没有深入细节. "
              "我们在本书中不怎么使用树序列, 所以读者可以安全地跳过这份材料.")
   (Sec "23.1" "原始树序列")
   (P "正如数组的情形一样, 我们在一个最小的接口之上构建完整的树实现. 在之后的章节中, 我们会展示如何高效地实现这个接口.")
   ((DataType "23.1" "原始树序列")
    "对于任意的元素类型" $alpha ", " $alpha (Term "树序列数据类型") (C SS_alpha) "定义为:"
    (Prog
     (0 type T_alpha = Zero \| One of alpha \| Two of SS_alpha times SS_alpha)
     (0 length : SS_alpha -> NN)
     (0 expose : SS_alpha -> T_alpha)
     (0 join : T_alpha -> SS_alpha))
    "函数" (C expose) "接受一个树序列, 如果其为空则返回" (C Zero) ", 如果其包含单个元素" $x "则返回" (C (@ One x)) ", 否则返回"
    (C (@ Two L R)) ". 在第三种情形下, 结果" $L "和" $R "是将序列切成两段的某种切分的结果, 分别由左侧" $L "和右侧" $R "构成.")
   (P "从树的观点来看, " (C expose) "函数告诉我们树是空的, 具有单个值, 还是一个具有两个子结点" $L "和" $R "的结点.")
   (P (C join) "函数可以被视为逆. 如果给定" (C Zero) ", 那么它会创建一个空的树序列. 如果给定" (C (@ One v)) ", 那么它会创建一个具有单个元素" $v
      "的树序列. 如果给定" (C (@ Two L R)) ", 那么它将两个树序列" $L "和" $R "拼接到一起.")
   (P "从树的观点来看, " (C join) "函数是在构建一棵空树, 一棵单值的树, 或者将两棵树连接起来以形成一棵新的树. "
      "第三种情形可以被想成是创建一个以" $L "和" $R "为子结点的新结点. 然而, 实现必须比这更聪明. 特别地, 两棵树" $L "和" $R
      "可能具有非常不同的大小和高度. 在这种情形下, " (C join) "可能需要对树进行再平衡, 以保持结果几乎是平衡的.")
   (P "使用原始树序列数据类型, 我们可以实现序列数据类型的所有功能. 此外, 假定原始序列接口的功能具有特定的代价界, "
      "那么所有的代价都会满足" (SecRef "20.3") "中讨论的代价界.")
   (P "为了定义我们的原始树序列的代价, 我们假定每个树序列" $T "都有一个与之关联的整数" (Term "秩") ", 记作" (C (@ r T))
      ", 并且诸秩满足以下的条件:"
      (Ol (Li (C (@ r T) elem (@ O (log (@abs T)))) ",")
          (Li "对于" (C (@ expose T) = (@ Two L R)) ": " (Br)
              (C (@ r L) + 1 <= (@ r T) <= (@ r L) + 2) ", 并且" (Br)
              (C (@ r R) + 1 <= (@ r T) <= (@ r R) + 2) ",")
          (Li (C (@ r (@ join (@ Two L R))) <= (@ max (@ r L) (@ r R)) + 1) ".")))
   (P "秩可以直觉地被想成是树的高度. 第一个条件是说, 秩 (" (Q "高度") ") 对于大小而言是对数的. 这表明树是合理地平衡的 "
      "(所有的叶都在大小的对数量级之内). 第二个条件是说, 父结点必须具有比它的两个子结点都大的秩, 但是不超过任何一个子结点的秩加二. "
      "这意味着秩必然是高度的一个上界, 因为当走向每个子结点时, 秩至少减少一. 第三个条件是说, 如果你连接两棵树, "
      "那么得到的树的秩至多比两者中较大的秩多一. 注意到得到的树的秩可能等于那个较大的秩. 这并不破坏第二条规则, "
      "因为连接可能涉及重新排列树以保持其秩较低的旋转.")
   (P "事实证明, 这些条件对于各种平衡方案都成立, 包括红黑树 (秩基于黑高度), AVL树 (秩是高度), 以及重量平衡树 "
      "(秩是大小的以某个适当的数为底的对数). {译注: 原文将红黑树和AVL树的秩写反了, 应为笔误.}")
   ((CostSpec "23.2" "原始树序列")
    "我们按照如下方式刻画" (Term "原始树序列") "的代价."
    (CostTab
     (("操作") ("功和跨度"))
     ((length a) (1))
     ((expose a) (1))
     (((@ join Zero) " 或 " (@ join (@ One x))) (1))
     (((@ join (@ Two L R))) (1 + (@abs (@ r L) - (@ r R))))))
   (P "因而, 连接两棵树的代价与它们的秩之差的绝对值成比例.")
   (P "注意到这些操作中没有并行性. 在从它们构建序列函数时将会用到并行.")
   (P "在本章中, 我们不会描述如何满足这些界, 但是可以用各种树来满足它们, 包括AVL树, 红黑树和重量平衡树. "
      "直觉上这些界应该是讲得通的. 暴露只需要查看树的根, 并在其既不是空的也不是单元素的情况下返回两个子结点. "
      "记录长度只需要在树的每个结点中存储子树的大小, 然后查找它.")
   (P (C (@ join (@ Two L R))) "是唯一特别有趣的情形. 直觉上, 如果输入树" $L "和" $R "具有相同的秩, 那么它应该是便宜的, "
      "因为我们可以只是创建一个新的结点作为它们的父结点, 而不需要任何平衡. 所需的再平衡的量与秩之差成比例, 因而有所刻画的代价.")
   (Sec "23.2" "树序列的参数化实现")
   (P "现在我们描述如何使用原始树序列来实现序列ADT接口的大部分. 该实现由以下的算法给出.")
   ((Algorithm "23.3" "树序列函数")
    (Prog
     (0 (@it "empty") = (@ join Zero))
     ()
     (0 singleton x = (@ join (@ One x)))
     ()
     (0 (@ append a b) = (@ join (@ Two a b)))
     ()
     (0 nth S i =)
     (1 case (@par expose S) of)
     (2 Zero => error)
     (1.3 \| (@ One x) => if (@par i = 0) then x else error)
     (1.3 \| (@ Two L R) =>)
     (2.4 if (@par i >= (@abs L)) then nth R (@par i - (@abs L)))
     (2.4 else nth L i)
     ()
     (0 map f S =)
     (1 case (@par expose S) of)
     (2 Zero => (@it "empty"))
     (1.3 \| (@ One x) => (@ singleton (@ f x)))
     (1.3 \| (@ Two L R) => (@ append (map f L // map f R)))
     ()
     (0 tabulate f n =)
     (1 let tab (@tup s e) =)
     (2 if (@par e <= s) then (@it "empty"))
     (2 else if (@par e = s + 1) then (@ singleton (@ f s)))
     (2 else (@ append ((@ tab s ((@par s + e) / 2)) // (@ tab ((@par s + e) / 2) e))))
     (1 in (@ tab 0 n) end)
     ()
     (0 filter f S =)
     (1 case (@par expose S) of)
     (2 Zero => (@it "empty"))
     (1.3 \| (@ One x) => if (@ f x) then S else (@it "empty"))
     (1.3 \| (@ Two L R) => (@ append (filter f L // filter f R)))
     ()
     (0 drop S n =)
     (1 case (@par expose S) of)
     (2 Zero => (@it "empty"))
     (1.3 \| (@ One x) => if (@par n = 0) then (@ singleton x))
     (5.6 else (@it "empty"))
     (1.3 \| (@ Two L R) =>)
     (2.4 if (@par n > (@abs L)) then (@ drop R (n - (@abs L))))
     (2.4 else (@ append (@ drop L n) R))
     ()
     (0 update S (@tup i v) =)
     (1 case (@par expose S) of)
     (2 Zero => (@it "empty"))
     (1.3 \| (@ One x) => if (@par i = 0) then (@ singleton v) else S)
     (1.3 \| (@ Two L R) =>)
     (2.4 if (@par i >= (@abs L)) then (@ append L (update R (@tup (i - (@abs L)) v))))
     (2.4 else (@ append (update L (@tup i v)) R))
     ()
     (0 subseq S (@tup a n) = (@ take (@ drop S a) n))
     ()
     (0 flatten S = reduce append (@it "empty") S))
    "{译注: 原文" (C nth) "和" (C update) "中的条件写作" (C i > (@abs L)) ", 但是下标从" $0 "开始, 当" (C i = (@abs L))
    "时目标元素在" $R "中; " (C map) "中的模式写作" (C (@ One v)) ", 而右侧使用的是" $x ". 这些应为笔误.}")
   (P "目前, 我们将表明这些实现匹配树序列代价界留作练习. 它们中的一些, 例如" (C nth) ", " (C map) "和" (C tabulate)
      ", 是相对直接的. 函数" (C nth) ", " (C filter) "和" (C drop)
      "则更加棘手, 因为它们涉及对于大小不一定几乎相同的两棵树的连接.")))
(define aps_p6 (append ch20 ch21 ch22 ch23))
