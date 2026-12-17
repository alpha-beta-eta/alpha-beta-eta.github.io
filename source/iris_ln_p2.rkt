#lang racket
(provide iris_ln_p2)
(require SMathML "iris_ln_defs.rkt")
(define $foldr (Kw "foldr"))
(define $sumList (Kw "sumList"))
(define $filter (Kw "filter"))
(define $isList (Mi "isList"))
(define $all (Mi "all"))
(define $isNat (Mi "isNat"))
(define $isBool (Mi "isBool"))
(define $listFilter (Mi "listFilter"))
(define $xs (It "xs"))
(define $xs^ (&prime $xs))
(define $ys (It "ys"))
(define $hd (It "hd"))
(define $:: (Mo "::"))
(define-infix* (&:: $::))
(define $bar0 (Mo "|" #:attr* (quote ((stretchy "false")))))
(define $nil (bra0 $))
(define (IsList l xs) (Ap $isList l xs))
(define (All P xs) (Ap $all P xs))
(define (Foldr f a l) (appl $foldr f a l))
(define (Sum x xs body) (: (_ Σ (&in x xs)) body))
(define (Ht3 P e v Q) (Lines (cur0 P) (Ind 1 e) (cur0 (Bind v Q))))
(define Θ_F (_ Θ $F))
(define Ω_F (_ Ω $F))
(define $mu:x:tau (: $mu (&: $x $tau) $.))
(define (LetIn x e) (split2 $let:k (&:= x e) $in:k))
;the function argument of sumList and filter
(define (Lp x e) (: $lambda x (Mo ",") e))
(define sum-fn
  (Lp $p (Let $x (Proj $1 $p) (Let $y (Proj $2 $p) (&+ $x $y)))))
(define filter-fn
  (Lp $y (Let $x (Proj $1 $y)
              (Let $xs (Proj $2 $y)
                   (If (Ap $p $x) (Inj2 (@ (Ap $ref:k (tu0 $x $xs)))) $xs)))))
;specification of f in foldr
(define f-spec
  (∀ $x (∀ $a^ (∀ $ys (Ht (&* (Ap $P $x) (Ap $I $ys $a^)) (Ap $f (tu0 $x $a^))
                          $r (Ap $I (@ (&:: $x $ys)) $r))))))
(define sum-spec-f
  (∀ $x $a (∀ $ys (split2 (cur0 (&* (Ap $isNat $x) (&= $a (Sum $y $ys $y))))
                          (Ap (@ sum-fn) (tu0 $x $a))
                          (cur0 (Bind $r (&= $r (Sum $y (@ (&:: $x $ys)) $y))))))))
(define filter-p-spec
  (∀ $x (Ht $True (Ap $p $x) $v (&* (Ap $isBool $v) (&= $v (Ap $P $x))))))
(define filter-f-spec
  (∀ $x^ (∀ $a^ (∀ $ys (Ht (&* $True (Ap $isList $a^ (@ (Ap $listFilter $P $ys))))
                           (Ap $p^ (tu0 $x^ $a^))
                           $v (Ap $isList $v (@ (Ap $listFilter $P (@ (&:: $x^ $ys))))))))))
(define iris_ln_p2
  (list
   (H2. "案例研究: foldr" #:id "sec-5")
   (P "在本章中, 我们将用迄今为止引入的逻辑, 为链表上的"
      $foldr "函数给出一个非常一般的高阶规约. 然后我们用这个规约验证"
      $foldr "函数的两个客户端: " $sumList "函数, 它计算链表中所有元素之和; 以及"
      $filter "函数, 它创建一个新的列表, 其中只包含原列表中满足给定谓词的那些元素.")
   (P $foldr "函数的实现如下."
      (MB (Prog (split2 $rec:k (Ap $foldr (&cm $f $a $l)) $:= $match:k $l $with:k)
                (Ind 7 (: (Inj1 $x_1) $=> $a))
                (Ind 6.5 (: $bar0 (Inj2 $x_2) $=> (LetIn $h (Proj $1 (Deref $x_2)))))
                (Ind 11 (LetIn $t (Proj $2 (Deref $x_2))))
                (Ind 11 (Ap $f (tu0 $h (Foldr $f $a $t))))
                (Ind 6.5 $end:k)))
      "第一个参数" $f "是一个以序对为参数的函数, 第二个参数" $a
      "是" $foldr "作用于空列表的结果, 而" $l "是链表.")
   (P $foldr "函数的规约如下."
      (MB (Tab "right left"
               (list (: (∀ $P $I (∀ (&in $f $Val) (∀ $xs (∀ $l $)))))
                     (curb (Lines (&* (IsList $l $xs) (All $P $xs) (: (Ap $I $nil $a) $*))
                                  (pare (∀ (&in $x $Val)
                                           (∀ (&in $a^ $Val)
                                              (∀ $ys (Ht (&* (Ap $P $x) (Ap $I $ys $a^))
                                                         (Ap $f (tu0 $x $a^))
                                                         $r (Ap $I (@ (&:: $x $ys)) $r)))))))))
               (list "" (Ind 1 (Foldr $f $a $l)))
               (list "" (cur0 (Bind $r (&* (IsList $l $xs) (Ap $I $xs $r)))))))
      "其中谓词" (All $P $xs) "表示" $P "对列表的所有元素都成立. "
      "它对列表归纳地定义如下"
      (MB (Tab "right center left"
               (list (All $P $nil) $equiv $True)
               (list (All $P (@ (&:: $x $xs))) $equiv (&* (Ap $P $x) (All $P $xs))))))
   (P "我们希望" $foldr "的规约刻画以下几点:"
      (Ul (Li "第三个参数" $l "需要是一个实现了数学序列" $xs
              "的链表. 这由前条件中的" (IsList $l $xs) "刻画.")
          (Li "我们不希望" $foldr "改变列表. 这由后条件中的"
              (IsList $l $xs) "刻画.")
          (Li "有些客户端可能不想作用于一般的列表, 而只想作用于其中的一部分 "
              "(例如只作用于奇自然数的列表, 或布尔值的列表). "
              "这样来刻画: 让客户端选择一个谓词" $P ", 然后由前条件中的"
              (All $P $xs) "迫使规约只对这样的列表" $xs "成立: 对" $xs "中的所有" $x
              ", " (Ap $P $x) "都成立.")
          (Li "我们希望能把返回值" $r "与被折叠的列表" $xs
              "联系起来. 这通过一个不变式" (Ap $I $xs $r) "来实现. 在"
              $foldr "作用于空列表的情形, 返回值就是所提供的" $a
              ", 因此" $I "的选取需要使" (Ap $I $nil $a)
              "成立. 这由前条件中的断言" (Ap $I $nil $a) "表达."
              (P "前条件中的最后一个断言是函数" $f "的规约, " $f
                 "用来组合列表的元素, 我们在下面对它的规约多作些说明."))))
   (P $foldr "的规约是高阶的, 意思是它涉及嵌套的Hoare三元组 (这里在前条件中). "
      "原因在于" $foldr "以函数" $f "为参数, 因此如果对函数" $f
      "没有一些了解或规约, 我们就无法给出" $foldr
      "的规约. 不同的客户端可能用非常不同的函数实例化" $foldr
      ", 因此很难为" $f "给出一个既合理又足够一般, 能支持所有这些选择的规约. "
      "特别地, 判断何时找到了一个好的, 可证明的规约, 这件事本身就可能很困难.")
   (P "我们为" $f "选择的规约是"
      (MB f-spec)
      "我们通过它在" $foldr "的证明中的用法来解释这个规约, 证明详见下文. 在"
      $foldr "的证明中, 我们只会在" $l "表示序列" (@ (&:: $x $xs))
      "时使用" $f "的规约, 其中序列" $xs "由某个实现" $t
      "表示. 在这种情形下, 我们将用" (Foldr $f $a $t) "作为" $a^ ", "
      $xs "作为" $ys ", " $x "作为" $x "来实例化" $f "的规约.")
   (P "在这个意义上, " $f "的规约只是说: 如果" $x "满足" $P
      ", 并且把" $f "在子序列" $xs "上折叠的结果" $a^
      "满足不变式, 那么把" $f "应用于" (tu0 $x $a^)
      " (这恰恰是" $foldr "在序列" (@ (&:: $x $xs))
      "上所做的事) 会给出一个结果, 使得" $I
      "把它与序列" (@ (&:: $x $xs)) "联系起来.")
   ((Remark #:id "e-5.1")
    "我们对列表的具体实现" $l " (作为链表) 唯一被用到的地方是"
    (IsList $l $xs) ", 在那里它被联系到一个数学序列" $xs
    ". 谓词" (&cm $P $I) "和" $all "都是在数学序列上定义的. "
    "在这个意义上, 我们可以说数学序列是具体列表的抽象或模型, 而"
    (&cm $P $I) "和" $all "都作用于这些模型上, "
    "因此实现细节与数学性质之间的区分就变得清楚了.")
   (P (B "规约的证明"))
   (P "设" (&cm $P $I $f $xs) "和" $l
      "已给定. 由于Hoare三元组是持续的, 而持续性在量化下保持, 我们可以把"
      (MB f-spec)
      "移入上下文, 即我们可以假定它. 因此我们需要证明"
      (MB (Tab "right left"
               (list (: f-spec $vdash) (cur0 (&* (IsList $l $xs) (All $P $xs) (Ap $I $nil $a))))
               (list "" (Ind 1 (Foldr $f $a $l)))
               (list "" (cur0 (Bind $r (&* (IsList $l $xs) (Ap $I $xs $r))))))))
   (P "我们用" (RN "Ht-Rec") "来进行, 即我们需要为" $foldr
      "的函数体证明规约, 其中" $foldr "的每次出现都被替换成了函数" $g
      ", 并且对" $g "假定"
      (MB (∀ $xs (∀ $l (Ht (&* (IsList $l $xs) (All $P $xs) (Ap $I $nil $a))
                           (appl $g $f $a $l)
                           $r (&* (IsList $l $xs) (Ap $I $xs $r))))))
      "成立.")
   (P "根据isList谓词的定义, 列表" $l "所指向的要么是空列表" $nil
      ", 要么有一个头部" $x ", 后面跟着另一个列表" $xs^ ".")
   (P "在第一种情形下, 我们需要证明"
      (MB (Ht (&* (IsList $l $nil) (All $P $nil) (Ap $I $nil $a))
              (: $match:k $l $with:k $..h)
              $r (&* (IsList $l $nil) (Ap $I $nil $r))))
      "而在第二种情形下"
      (MB (Ht (&* (IsList $l (@ (&:: $x $xs^))) (All $P (@ (&:: $x $xs^))) (Ap $I $nil $a))
              (: $match:k $l $with:k $..h)
              $r (&* (IsList $l $xs) (Ap $I $xs $r)))))
   (P "在两种情形下, 我们都用" (Ref "e-4.10") "中导出的match规则来进行.")
   (P "在第一种情形下, 我们有" (&equiv (IsList $l $nil) (&= $l (Ap $inj_1 $unit)))
      ", 因此走的是第一个分支 (由" (RN "Ht-frame") ", " (RN "Ht-Pre-Eq")
      "和" (RN "Ht-ret") "得出), 于是我们需要证明"
      (MB (Ht (&* (IsList $l $nil) (Ap $I $nil $a)) $a
              $r (&* (IsList $l $nil) (Ap $I $nil $r))))
      "把" (IsList $l $nil) "作为框架之后, 剩下要证明的是"
      (MB (Ht (Ap $I $nil $a) $a $r (Ap $I $nil $r)))
      "由于" (Ap $I $nil $r) "可以从" (&* (&= $r $a) (Ap $I $nil $a))
      "得出, 由" (RN "Ht-csq") "只需证明"
      (MB (Ht (Ap $I $nil $a) $a $r (&* (&= $r $a) (Ap $I $nil $a))))
      "而这由" (RN "Ht-frame") "和" (RN "Ht-ret") "得出.")
   (P "在第二种情形下, 我们有"
      (&equiv (IsList $l (@ (&:: $x $xs^)))
              (∃ $hd $l^ (&* (&= $l (Ap $inj_2 $hd)) (&\|-> $hd (tu0 $x $l^))
                             (IsList $l^ $xs^))))
      ". 由" (Ref "e-4.21") "可知走的是第二个分支, 因此我们需要证明"
      (MB (Lines (cur0 (&* (IsList $l^ $xs^) (All $P (@ (&:: $x $xs^))) (Ap $I $nil $a)
                           (&= $l (Ap $inj_2 $hd)) (&\|-> $hd (tu0 $x $l^))))
                 (Ind 1 (LetIn $h (Proj $1 (Deref $x_2))))
                 (Ind 1 (LetIn $t (Proj $2 (Deref $x_2))))
                 (Ind 1 (Ap $f (tu0 $h (@ (appl $g $f $a $t)))))
                 (cur0 (Bind $r (&* (IsList $l (@ (&:: $x $xs^))) (Ap $I (@ (&:: $x $xs^)) $r))))))
      "通过简单地应用" (RN "Ht-let-det") ", " (RN "Ht-frame") ", " (RN "Ht-bind") ", "
      (RN "Ht-load") ", " (RN "Ht-Proj") "和" (RN "Ht-ret") ", 我们需要证明:"
      (MB (Lines (cur0 (&* (IsList $l^ $xs^) (All $P (@ (&:: $x $xs))) (Ap $I $nil $a)
                           (&= $l (Ap $inj_2 $hd)) (&\|-> $hd (tu0 $x $l^))))
                 (Ind 1 (Ap $f (tu0 $x (appl $g $f $a $l^))))
                 (cur0 (Bind $r (&* (IsList $l (@ (&:: $x $xs^))) (Ap $I (@ (&:: $x $xs^)) $r)))))))
   (P "由" (RN "Ht-bind-det") ", 我们需要证明:"
      (Ol (Li (Ap $f (tu0 $x $hole)) "是一个求值上下文.")
          (Li "规约"
              (MB (Lines (cur0 (&* (IsList $l^ $xs^) (All $P (@ (&:: $x $xs^))) (Ap $I $nil $a)
                                   (&= $l (Ap $inj_2 $hd)) (&\|-> $hd (tu0 $x $l^))))
                         (Ind 1 (appl $g $f $a $l^))
                         (cur0 (Bind $r (&* (IsList $l^ $xs^) (Ap $I $xs^ $r) (Ap $P $x)
                                            (&= $l (Ap $inj_2 $hd)) (&\|-> $hd (tu0 $x $l^))))))))
          (Li "规约"
              (MB (Lines (cur0 (&* (IsList $l^ $xs^) (Ap $I $xs^ $v) (Ap $P $x)
                                   (&= $l (Ap $inj_2 $hd)) (&\|-> $hd (tu0 $x $l^))))
                         (Ind 1 (Ap $f (tu0 $x $v)))
                         (cur0 (Bind $r (&* (IsList $l (@ (&:: $x $xs^))) (Ap $I (@ (&:: $x $xs^)) $r)))))))))
   (P (Ol (Li "由于按假定" $f "是一个值, 因此当" $E "是求值上下文时, "
              (Ap $f $E) "也是求值上下文. 而由于" $x "是一个值, 我们有"
              (tu0 $x $hole) "是一个求值上下文, 因此" (Ap $f (tu0 $x $hole))
              "是一个求值上下文"
              " {原注: 如果我们没有让" $f "以元组的形式接收参数, 我们在这里就会卡住, 因为"
              (Ap $f $x $hole) "不是求值上下文. 要绕过这一点, 我们就需要修改规约, 使得"
              (Ap $f $x) "返回一个函数" $g ", 而" $g "应用于" $a^
              "时满足" $f "当前的规约, 即我们需要用一个嵌套的Hoare三元组来给出"
              $f "的规约, 那么" $foldr "的规约就会涉及嵌套三元组中的嵌套三元组.}"
              ".")
          (Li "展开" (&= (All $P (@ (&:: $x $xs^))) (&* (Ap $P $x) (All $P $xs^)))
              "的定义, 把" (&* (Ap $P $x) (&= $l (Ap $inj_2 $hd)) (&\|-> $hd (tu0 $x $l^)))
              "作为框架, 然后使用我们关于" $g "的假设即可得出.")
          (Li "由于" (&=> (&* (IsList $l^ $xs^) (&= $l (Ap $inj_2 $hd)) (&\|-> $hd (tu0 $x $l^)))
                          (IsList $l (@ (&:: $x $xs^))))
              ", 由" (RN "Ht-csq") "只需证明"
              (MB (Lines (cur0 (&* (IsList $l (@ (&:: $x $xs^))) (Ap $P $x) (Ap $I $xs^ $v)))
                         (Ind 1 (Ap $f $x $v))
                         (cur0 (Bind $r (&* (IsList $l (@ (&:: $x $xs^))) (Ap $I (@ (&:: $x $xs^)) $r))))))
              "而这可以通过把" (IsList $l (@ (&:: $x $xs^)))
              "作为框架并使用我们关于" $f "的假设得出.")))
   (P (B "客户端: sumList"))
   (P "下面的客户端是一个计算自然数列表之和的函数, 它在" $+ ", " $0
      "和列表上做一次右折叠. 下面的代码稍长一些, 因为它必须考虑到"
      $f "以序对的形式接收参数."
      (MB (Tab "right left"
               (list (: (Ap $sumList $l) $=) (split2 $let:k (&:= $f (@ sum-fn))))
               (list "" (split2 $in:k (Foldr $f $0 $l))))))
   (P $sumList "函数的规约如下."
      (MB (∀ $l (∀ $xs (Ht (&* (IsList $l $xs) (All $isNat $xs)) (Ap $sumList $l)
                           $r (&* (IsList $l $xs) (&= $r (Sum $x $xs $x)))))))
      "其中"
      (MB (&equiv (Ap $isNat $x)
                  (Choice0 ($True (Txt "若" (&in $x $NN)))
                           ($False (Txt "其他情况")))))
      "是一个表示参数是自然数的谓词.")
   (P $sumList "函数的规约说的是: 给定一个由" $l "实现的自然数列表, "
      (Ap $sumList $l) "的结果是列表中所有自然数之和. 后条件中的"
      (IsList $l $xs) "再次保证了" $sumList "不会改变列表.")
   (P (B "sumList规约的证明 ")
      "设" $l "和" $xs "已给定. 由" (RN "Ht-let-det") ", 只需证明"
      (MB (Lines (cur0 (&* (IsList $l $xs) (All $isNat $xs)))
                 (Ind 1 (Foldr (@ sum-fn) $0 $l))
                 (cur0 (Bind $r (&* (IsList $l $xs) (&= $r (Sum $x $xs $x)))))))
      "使用" $foldr "的规约, 以" $isNat "作为" $P ", 以"
      (&= $a^ (Sum $y $ys $y)) "作为" (Ap $I $ys $a^) ", 以" $0 "作为" $a ", 以"
      (MB (@ sum-fn))
      "作为" $f ", " $l "作为" $l ", " $xs "作为" $xs ", 我们得到"
      (MB (Lines (curb (Lines (pare sum-spec-f)
                              (&* $ (IsList $l $xs) (All $isNat $xs) (&= $0 (Sum $x $nil $x)))))
                 (Ind 1 (Foldr (@ sum-fn) $a $l))
                 (cur0 (Bind $r (&* (IsList $l $xs) (&= $r (Sum $x $xs $x)))))))
      "这几乎就是我们想要的. 区别在于前条件. 由" (RN "Ht-csq") ", 只需证明"
      (MB (&=> (&* (IsList $l $xs) (All $isNat $xs))
               (pare (Lines (∀ $x $a (∀ $ys (Tab "left"
                                                  (list (cur0 (&* (Ap $isNat $x) (&= $a (Sum $y $ys $y)))))
                                                  (list (Ind 1 (Ap (@ sum-fn) (tu0 $x $a))))
                                                  (list (cur0 (Bind $r (&= $r (Sum $y (@ (&:: $x $ys)) $y))))))))
                            (&* $ (IsList $l $xs) (All $isNat $xs) (&= $0 (Sum $x $nil $x)))))))
      (Em "即") ", 只需在不假定任何东西的情况下证明"
      (Ol (Li sum-spec-f)
          (Li (&= $0 (Sum $x $nil $x))))
      "第二项是直接的, 第一项我们留作练习.")
   ((Exercise #:id "e-5.2")
    "证明上面的规约 (1).")
   (P (B "客户端: filter"))
   (P "下面的客户端在列表" $l "上实现了对某个布尔谓词" $p "的过滤, "
      (Em "即") ", 它创建一个" (Em "新列表") ", 其元素恰好是" $l "中满足" $p "的那些元素."
      (MB (Tab "right left"
               (list (: (appl $filter $p $l) $=)
                     (Tab "left left"
                          (list (split2 $let:k (&:= $f (: $lp0 $lambda $y (Mo ","))))
                                (LetIn $x (Proj $1 $y)))
                          (list "" (LetIn $xs (Proj $2 $y)))
                          (list "" (split2 $if:k (Ap $p $x)))
                          (list "" (Ind 0.3 (split2 $then:k (Inj2 (@ (Ap $ref:k (tu0 $x $xs)))))))
                          (list "" (Ind 0.3 (: (split2 $else:k $xs) $rp0)))))
               (list "" (Ind 0.3 $in:k))
               (list "" (Foldr $f (Ap $inj_1 $unit) $l)))))
   (P (B "规约")
      (MB (Tab "right left"
               (list (: $forall $P $. $forall $l $. $forall $xs $.)
                     (cur0 (&* (@ filter-p-spec) (IsList $l $xs))))
               (list "" (Ind 2 (appl $filter $p $l)))
               (list "" (Ind 1 (cur0 (Bind $r (&* (IsList $l $xs)
                                                   (Ap $isList $r (@ (Ap $listFilter $P $xs))))))))))
      "其中"
      (MB (Tab "right center left"
               (list (Ap $listFilter $P $nil) $equiv $nil)
               (list (Ap $listFilter $P (@ (&:: $x $xs))) $equiv
                     (Choice0 ((@ (&:: $x (@ (Ap $listFilter $P $xs))))
                               (Txt "若" (&= (Ap $P $x) $true:k)))
                              ((Ap $listFilter $P $xs) (Txt "其他情况")))))))
   (P "在" $filter "规约的前条件中, 规约"
      (MB filter-p-spec)
      "说的是" $p "实现了布尔谓词" $P ". " $filter
      "的规约说的是: 给定这样一个实现" $p "和一个列表" $l
      ", 其元素对应于数学序列" $xs ", 那么" $filter
      "返回 (而不改变原列表) 一个列表" $r ", 其元素是那些满足" $P "的元素.")
   (P (B "filter规约的证明 ")
      "设" (&cm $P $l) "和" $xs "已给定. 由" (RN "Ht-let-det") ", 只需证明"
      (MB (Lines (cur0 (&* (@ filter-p-spec) (IsList $l $xs)))
                 (Ind 1 (Foldr (@ filter-fn) (Ap $inj_1 $unit) $l))
                 (cur0 (Bind $r (&* (IsList $l $xs) (Ap $isList $r (@ (Ap $listFilter $P $xs))))))))
      "应用" $foldr "的规约, 以" $True "作为" (Ap $P $x) ", 以"
      (Ap $isList $a (@ (Ap $listFilter $P $xs))) "作为" (Ap $I $xs $a) ", 以"
      (MB (@ filter-fn))
      "作为" $f ", " $xs "作为" $xs ", " $l "作为" $l ", 我们得到"
      (MB (Lines (curb (Lines (pare filter-f-spec)
                              (&* $ (IsList $l $xs) (All (@ (Lam $x $True)) $xs)
                                  (Ap $isList (@ (Ap $inj_1 $unit)) (@ (Ap $listFilter $P $nil))))))
                 (Ind 1 (Foldr $p^ (Ap $inj_1 $unit) $l))
                 (cur0 (Bind $r (&* (IsList $l $xs) (Ap $isList $r (@ (Ap $listFilter $P $xs))))))))
      "其中" $p^ "是"
      (MB (: filter-fn "."))
      "的简写.")
   (P "由" (RN "Ht-csq") ", 如果能证明下式, 我们就完成了"
      (MB (Lines (&* (@ filter-p-spec) (IsList $l $xs))
                 $=>
                 (pare filter-f-spec)
                 (&* $ (IsList $l $xs) (All (@ (Lam $x $True)) $xs)
                     (Ap $isList (@ (Ap $inj_1 $unit)) (@ (Ap $listFilter $P $nil))))))
      "由于" (IsList $l $xs) "显然蕴涵" (IsList $l $xs) ", 我们只需证明:"
      (Ol (Li (Lines filter-p-spec (: $=> filter-f-spec)))
          (Li (&=> $True (All (@ (Lam $x $True)) $xs)))
          (Li (&=> $True (Ap $isList (@ (Ap $inj_1 $unit)) (@ (Ap $listFilter $P $nil)))))))
   ((Exercise #:id "e-5.3")
    "证明上述三个蕴涵. " (Br)
    "提示: 对第二项使用归纳法.")
   (H2. "later模态" #:id "sec-6")
   (P (Em "later模态") "是Iris的一个本质特征. 它将与我们在"
      (Ref "sec-8") "中引入的不变式结合起来被大量使用. "
      "不过它也可以用于其他事情, 主要是对使用高阶存储的高阶程序给出规约并进行推理. 我们在"
      (Ref "sec-9") "中展示一个更复杂的例子. 在本章中, "
      "我们通过一个小而相当人为的例子来引入later模态及与之相伴的强大的Löb归纳原理, "
      "这个例子的好处是相对简单, 并且只涉及一个新概念.")
   (P "回忆一下, 在无类型lambda演算中, 可以定义一个不动点组合子, "
      "用来表达递归函数. 在我们的" (_ $lambda (Mtext "ref,conc"))
      "语言中, 有一个原始的不动点组合子" (Rec $f $x $e)
      ", 但为了引入later模态, 我们将展示如何定义一个不动点组合子并为它证明一个合适的规约.")
   (P "为此, 我们假定" $lambda "项有如下规约."
      (MB (Rule #f (&vdash $S (Ht $P (Subst $e $v $x) $u $Q))
                (&vdash $S (Ht $P (Ap (@ (Lam $x $e)) $v) $u $Q)))))
   (P "给定一个值" $F ", 传值调用的Turing不动点组合子" Θ_F "是下面的项"
      (MB (Tab "right center left"
               (list Ω_F $= (: $lambda $r $. (app $F (Lam $x (Ap $r $r $x)))))
               (list Θ_F $= (Ap Ω_F Ω_F))))
      "对于任意的值" $F "和" $v ", 很容易推出 (练习!)"
      (MB (&~> (Ap Θ_F $v) (Ap $F (@ (Lam $x (Ap Θ_F $x))) $v)))
      "因此, 如果" (&= $F (: $lambda $f $x $. $e)) ", 那么就应当把" Θ_F
      "看作" (Rec $f $x $e) ".")
   (P "现在我们希望为" Θ_F "推导出一条有用的证明规则, 它类似于"
      (Ref "fig-5") "中所示" (RN "Ht-Rec") "规则的简化版本"
      " {原注: 这条规则的简化在于去掉了" (RN "Ht-Rec") "规则中的" (Q "逻辑")
      "变量" $y ". 它们对于理解这个例子并不重要, 只会让推理更复杂.}"
      "."
      (MB (Rule "Ht-Turing-fp"
                (Ent Γ (&conj $S (∀ $v (Ht $P (Ap Θ_F $v) $u $Q)))
                     (∀ $v (Ht $P (Ap $F (@ (Lam $x (Ap Θ_F $x))) $v) $u $Q)))
                (Ent Γ $S (∀ $v (Ht $P (Ap Θ_F $v) $u $Q))))))
   (P "但目前逻辑中还没有任何东西能让我们做到这一点. "
      "与上面链表方法的规约不同, 这里没有可以把握的结构, "
      "例如表示列表的数学序列, 后者可以作为拐杖, 用来例如通过归纳证明规约.")
   (P "于是我们需要用一个新的构造来扩展逻辑, 即" $later " (读作"
      (Q "later") ") 模态. later模态最主要的作用是Löb规则:"
      (MB (Rule "L&ouml;b" (&vdash (&conj $Q (Later $P)) $P) (&vdash $Q $P)))
      "它类似于余归纳原理. 它说的是 (在任意上下文" $Q "中), 如果从"
      (Later $P) "可以推出" $P ", 那么不需要任何假设也可以推出" $P
      ". 使用这条规则时, 我们常常说" (Q "通过Löb归纳进行") ", 或者我们将使用"
      (Q "Löb归纳") ".")
   (P "注意, 为了使规则可靠, " $later "模态是必需的: 如果我们在逻辑中承认规则"
      (MBL "(10)" (Rule #f (&vdash (&conj $Q $P) $P) (&vdash $Q $P)))
      "那么逻辑就会变得不一致, 也就是说我们就能证明"
      (&vdash $True $False) ".")
   ((Exercise #:id "e-6.1")
    "假定 (10), 推出" (&vdash $True $False) ".")
   (P "直觉上, " (RN "L&ouml;b") "规则前提中的" $later "模态" (Later $P)
      "保证了在证明" $P "时, 我们需要先" (Q "做一些工作")
      ", 才能把" $P "作为假设使用.")
   (P (Ref "fig-6") "中列出的关于" $later
      "模态的其余规则, 本质上保证了我们可以在正确的位置得到later模态, 以便使用Löb规则.")
   ((Figure* #:id "fig-6")
    "later模态的定律. 一个类型" $tau "是" (Em "有居留元的")
    ", 如果对某个" $t ", " (Jd (&: $t $tau)) "是可推导的."
    (MB (Rules
         (list (Rule "later-mono" (&vdash $Q $P) (&vdash (Later $Q) (Later $P)))
               (Rule "later-weak" (&vdash $Q $P) (&vdash $Q (Later $P)))
               (Rule "L&ouml;b" (&vdash (&conj $Q (Later $P)) $P) (&vdash $Q $P))
               (Rule "&#x25B7;-&exist;" (Txt $tau "有居留元")
                     (&vdash $Q (Later (: $exists (&: $x $tau) $. $P)))
                     (&vdash $Q (: $exists (&: $x $tau) $. (Later $P))))
               (Rule "&exist;-&#x25B7;" (&vdash $Q (∃ $x (Later $P)))
                     (&vdash $Q (Later (∃ $x $P)))))))
    (MB (Rules
         (list (DRule "later-&and;" (&vdash $R (Later (@ (&conj $P $Q))))
                      (&vdash $R (&conj (Later $P) (Later $Q))))
               (DRule "later-&or;" (&vdash $R (Later (@ (&disj $P $Q))))
                      (&vdash $R (&disj (Later $P) (Later $Q))))
               (DRule "later-&forall;" (&vdash $Q (Later (∀ $x $P)))
                      (&vdash $Q (∀ $x (Later $P))))
               (DRule "later-&#8270;" (&vdash $R (&* (Later $P) (Later $Q)))
                      (&vdash $R (Later (@ (&* $P $Q)))))))))
   (P (B "加强Hoare规则 ")
      "为了让later模态在证明规约 (Hoare三元组) 时有用, "
      "我们需要以某种方式把它与程序可以执行的步联系起来. "
      "我们通过尝试证明" (RN "Ht-Turing-fp") "来看看这个问题是如何出现的.")
   (P "我们通过Löb归纳来进行, 因此假定"
      (Later (∀ $v (Ht $P (Ap Θ_F $v) $u $Q))) ", 而要证明"
      (MB (: (∀ $v (Ht $P (Ap Θ_F $v) $u $Q)) "."))
      "设" $v "是一个值. 通过使用" (RN "Ht-bind") "和" (RN "Ht-beta")
      ", 只需证明" (Ht $P (Ap $F (@ (Lam $x (Ap Θ_F $x))) $v) $u $Q)
      ", 于是由我们正在证明的规则的假设, 只需证明"
      (MB (: (∀ $v (Ht $P (Ap Θ_F $v) $u $Q)) "."))
      "然而, 我们只有Löb归纳假设"
      (MB (Later (∀ $v (Ht $P (Ap Θ_F $v) $u $Q))))
      "而从中无法得到所需要的东西. 问题在于, 我们还没有以任何方式把later模态"
      "与编程语言的构造联系起来. 做到这一点的一种办法是有一条更强的"
      (RN "Ht-beta") "规则, 它只在规则结论中三元组的前条件里假定" (Later $P) ":"
      (MB (Rule "Ht-beta" (&vdash $S (Ht $P (Subst $e $v $x) $u $Q))
                (&vdash $S (Ht (Later $P) (Ap (@ (Lam $x $e)) $v) $u $Q))))
      "这条规则之所以合理, 直觉上的解释是: 项" (Ap (@ (Lam $x $e)) $v)
      "比" (Subst $e $v $x) "多需要一步求值; 因此函数体" $e
      "所访问的任何资源都只会在一步" (Em "之后") "才被需要.")
   ((Exercise #:id "e-6.2")
    "使用迄今为止给出的规则, 说服你自己旧的beta规则可以从新的规则导出.")
   (P "我们需要的最后一块是: 如果" $P "是一个持续命题 ("
      (Em "例如") "Hoare三元组或等式), 那么" (Later $P)
      "也是一个持续命题, 这意味着我们可以把它移入和移出前条件 (参见"
      (RN "Ht-Ht") ").")
   (P "我们来证明规则" (RN "Ht-Turing-fp") ". 我们通过Löb归纳进行, 因此假定"
      (MB (Later (∀ $v (Ht $P (Ap Θ_F $v) $u $Q))))
      "而要证明"
      (MB (: (∀ $v (Ht $P (Ap Θ_F $v) $u $Q)) "."))
      "设" $v "是一个值. 通过使用" (RN "later-weak") "和推论规则"
      (RN "Ht-csq") ", 只需证明" (Ht (Later $P) (Ap Θ_F $v) $u $Q)
      ". 由于Hoare三元组是持续命题, 这等价于证明"
      (MB (Ht (Later (@ (&conj (∀ $v (Ht $P (Ap Θ_F $v) $u $Q)) $P)))
              (Ap Θ_F $v) $u $Q))
      "由bind规则和上面引入的更强的规则" (RN "Ht-beta") ", 于是只需证明"
      (MB (Ht (&conj (∀ $v (Ht $P (Ap Θ_F $v) $u $Q)) $P)
              (Ap $F (@ (Lam $x (Ap Θ_F $x))) $v) $u $Q))
      "而这又等价于 (规则" (RN "Ht-Ht") ") 在假定"
      (∀ $v (Ht $P (Ap Θ_F $v) $u $Q)) "的情况下证明"
      (Ht $P (Ap $F (@ (Lam $x (Ap Θ_F $x))) $v) $u $Q)
      ". 但这恰恰是规则" (RN "Ht-Turing-fp") "的前提, 于是证明完毕.")
   (H3* "Hoare三元组的更强规则" #:id "sec-6.1")
   (P "引入later模态之后, 我们可以加强Hoare三元组的规则, "
      "使它们在所描述的项不是值的那些情形下, 允许去掉前条件中的later模态. "
      "从现在起, 我们将使用这些更强的规则. 我们只列出有所不同的规则."
      (MB (Rules
           (list (Rule "Ht-load" (&vdash $S (Ht (Later (&\|-> $ell $u)) (Deref $ell)
                                                $v (&conj (&= $v $u) (&\|-> $ell $u)))))
                 (Rule "Ht-store" (&vdash $S (Ht (Later (&\|-> $ell $hole)) (Store $ell $w)
                                                 $v (&conj (&= $v $unit) (&\|-> $ell $w))))))))
      (MB (Rule "Ht-Rec"
                (Ent (&cm Γ (&: $g $Val))
                     (&conj $S (∀ $y (∀ $v (Ht $P (Ap $g $v) $u $Q))))
                     (∀ $y (∀ $v (Ht $P (Subst $e $g $f $v $x) $u $Q))))
                (Ent Γ $S (∀ $y (∀ $v (Ht (Later $P) (Ap (@ (Rec $f $x $e)) $v) $u $Q))))))
      (MB (Rule "Ht-Match"
                (&vdash $S (Ht $P (Subst $e_i $u $x_i) $v $Q))
                (&vdash $S (Ht (Later $P) (Match (Ap $inj_i $u) $x_1 $e_1 $x_2 $e_2) $v $Q)))))
   ((Exercise #:id "e-6.3")
    "从刚才列出的规则, 导出" (Ref "sec-4") "中的规则, 但" (RN "Ht-Rec")
    "除外, 关于它参见下面的" (Ref "e-7.4") ".")
   ((Exercise #:id "e-6.4")
    "这是上面" (Ref "e-4.12") "的一个变体, 它导出更强的Hoare三元组规则, "
    "使我们能够去掉更多的later模态."
    (P "证明下面的规则"
       (MB (Rule "Ht-let"
                 (&vdash $S (Ht $P $e_1 $x (Later $Q)))
                 (&vdash $S (∀ $v (Ht (Subst $Q $v $x) (Subst $e_2 $v $x) $u $R)))
                 (&vdash $S (Ht $P (Let $x $e_1 $e_2) $u $R))))
       (MB (Rule "Ht-let-det"
                 (&vdash $S (Ht $P $e_1 $x (&conj (Later (&= $x $v)) (Later $Q))))
                 (&vdash $S (Ht (Subst $Q $v $x) (Subst $e_2 $v $x) $u $R))
                 (&vdash $S (Ht $P (Let $x $e_1 $e_2) $u $R))))
       (MB (split16
            (Rule "Ht-seq"
                  (&vdash $S (Ht $P $e_1 $v (Later $Q)))
                  (&vdash $S (Ht (∃ $x $Q) $e_2 $u $R))
                  (&vdash $S (Ht $P (Seq $e_1 $e_2) $u $R)))
            (Rule "Ht-If"
                  (Ht (&* $P (&= $b $true:k)) $e_2 $u $Q)
                  (Ht (&* $P (&= $b $false:k)) $e_3 $u $Q)
                  (Ht (Later $P) (If $b $e_2 $e_3) $u $Q))))))
   (P "在本文档的其余部分, 我们使用这些规则的更强的变体. "
      "(例如, 当我们在后面的章节中提到顺序规则时, 我们指的是上面那条涉及"
      $later "的规则.)")
   (H3* "递归定义的谓词" #:id "sec-6.2")
   (P "加入later模态之后, 我们可以用" (Em "递归定义的谓词")
      "来扩展逻辑. 于是逻辑的项扩展为"
      (MB (&::= $t (&\| $..c (: $mu:x:tau $t))))
      "附带的条件是递归出现必须是" (Em "守卫的") ": 在" (: $mu $x $. $t)
      "中, 变量" $x "只能出现在later模态" $later "之下.")
   (P "新的项的定型规则正如所料"
      (MB (Rule #f (GJd (&: $x $tau) (&: $t $tau)) (Txt $x "在" $t "中是守卫的")
                (GJd (&: (: $mu:x:tau $t) $tau))))
      "其中, 如果" $x "在" $t "中的所有出现都在" $later "模态之下, 就称"
      $x (Em "在") $t (Em "中是守卫的") ". 例如, " $P
      "在下面这些项中是守卫的 (其中" $Q "是一个闭命题)"
      (MB (split16 (Later (@ (&conj $P $Q))) (&=> (@ (Later $P)) $Q) $Q))
      "但在下面这些项中都" (Em "不") "是守卫的"
      (MB (: (split16 (&conj $P (Later $Q)) (&=> $P $Q) (&disj $P $Q)) ".")))
   (P "我们有一条使用守卫的递归定义谓词的新规则, 它表达了不动点性质:"
      (MB (Rule "Mu-fixed"
                (&vdash $Q (&=_tau (: $mu:x:tau $t)
                                   (Subst $t (: $mu:x:tau $t) $x)))))
      "这条规则通常与Löb归纳结合使用.")
   (P "我们稍后会看到使用守卫的递归定义谓词的例子.")
   (H2. "持续模态" #:id "sec-7")
   (P "规则" (RN "Ht-Ht") "和" (RN "Ht-Eq") ", 以及它们在" (Ref "sec-6")
      "中用到的涉及" $later "的推广, 都有些特设. 例如, 它们不允许我们把持续命题的析取"
      "移入和移出前条件. 这一点可以这样解决: 设立一个单独的命题类别, "
      "其中的命题可以移入和移出前条件, 并且这个类别对高阶逻辑的所有联结词封闭. "
      "然而这仍然没有解决如何确保一个命题" (Em "在逻辑内部")
      "是持续的这一问题. 后一个问题在把逻辑用于更高级的例子时很重要. "
      "例如, 它对于从最弱前条件的概念出发定义Hoare三元组 (我们在"
      (Ref "sec-14") "中考虑这一点) 至关重要, 对于逻辑的其他更高级的用法也是如此. "
      "在本章中, 我们给出一种处理持续命题的更统一的方式, 它也解决了第二个问题. "
      "我们引入一个新的模态" $pers " (读作" (Q "persistently") ").")
   (P (Pers $P) "的直觉读法是: 它只包含" $P
      "中这样一些资源, 它们可以拆分成" $P "中的一个可复制的资源" $s
      "和另一个资源" $r ", " (Em "即") ", 那些在" $P
      "中有可复制部分的资源. 因此" (Pers $P) "与" $P
      "相似, 只是它不断言对资源的任何独占所有权. "
      "可复制资源的一个例子是空堆. 如果资源是堆, 那么空堆就是唯一的可复制资源. "
      "作为一个并非如此的具体例子 (这个例子也与我们后面引入的不变式概念有关), "
      "我们可以设想把堆稍加细化作为资源的概念. 假设每个堆都被拆分成两部分"
      (tu0 $h_r $h_w) ", 其中" $h_r "是只读的, 而" $h_w
      "是一个支持读写的普通的堆. " (tu0 $h_r $h_w) "与"
      (tu0 (&prime $h_r) (&prime $h_w)) "的复合只在分量" $h_r "与"
      (&prime $h_r) "相同时才有定义, 并且" $h_w "与" (&prime $h_w)
      "的复合定义为普通的堆的复合. 那么元素" (tu0 $h_r $h_w)
      "的可复制部分就是元素" (tu0 $h_r $empty) ", 其中" $empty "是空堆.")
   (P "可复制资源之所以重要, 是因为我们总可以创建它们的一个副本, 交给其他线程. "
      "精确陈述这一点的一种方式是下面的规则"
      (MB (Rule "persistently-dup" (&dashvdash (Pers $P) (&* (Pers $P) $P))))
      "这条规则可以从持续模态的公理导出, 这些公理见" (Ref "fig-7")
      ". 我们在下面讨论它们.")
   (P "如果命题" $P "满足" (&vdash $P (Pers $P)) ", 我们就称它是"
      (Em "持续的") ". 持续命题之所以重要, 是因为它们是可复制的, 见"
      (Ref "e-7.2") ".")
   (P "持续命题的一个例子是等式关系. 持续命题的一个" (Em "反例")
      "是指向谓词" (&\|-> $x $v) ". 事实上, " (&\|-> $x $v)
      "中的任何堆都至少包含一个位置, 即" $x ". 因此空堆不在"
      (&\|-> $x $v) "中. 根据同样的推理, 我们有"
      (&dashvdash (Pers (@ (&\|-> $x $v))) $False) ".")
   (P "有了上面对" (Pers $P) "的直觉读法, " (Ref "fig-7") "中关于" $pers
      "的前三条公理, " (RN "persistently-mono") ", " (RN "persistently-E")
      "和" (RN "persistently-idemp") ", 都是直接的. "
      "这三条规则一起使我们能够证明持续模态的下面这条" (Q "引入") "规则."
      (MB (Rule "persistently-intro" (&vdash (Pers $P) $Q) (&vdash (Pers $P) (Pers $Q)))))
   ((Exercise #:id "e-7.1")
    "证明上面的引入规则.")
   (P (Ref "fig-7") "右栏的规则说的是" $True "是持续的. 如果资源是堆, 那么"
      $True "是所有堆的集合. 因此" $True "特别地包含空堆, 于是"
      (&= (Pers $True) $True) ". 其余的规则说的是" $pers
      "与命题联结词交换. 我们不解释为什么如此, 因为那需要描述逻辑的一个模型.")
   (P "接下来是规则" (RN "persistently-sep") "和导出规则"
      (RN "persistently-sep-derived")
      " {译注: 原文此处及下文把这条规则的名字写作persistenly-sep-derived, 应为笔误.}"
      ". 它们支配分离合取, 合取与持续模态之间的相互作用."
      (MB (Rule "persistently-sep" (&vdash $S (&conj (Pers $P) $Q))
                (&vdash $S (&* (Pers $P) $Q))))
      "这条规则成立的直觉原因是: " (&conj (Pers $P) $Q) "中的任何资源"
      $r "都可以拆分成" $P "中的一个可复制资源" $s " (由于它是可复制的, 它也在"
      (Pers $P) "中) 和" $r ". 因此" $r "在" (&* (Pers $P) $Q) "中.")
   (P "有一条重要的导出规则, 它说的是在持续模态之下, 合取与分离合取重合. 这条规则是"
      (MB (Rule "persistently-sep-derived" (&vdash $S (Pers (@ (&conj $P $Q))))
                (&vdash $S (Pers (@ (&* $P $Q))))))
      "它等价于蕴涵"
      (MB (: (&vdash (Pers (@ (&conj $P $Q))) (Pers (@ (&* $P $Q)))) ".")))
   (P "为了导出这个蕴涵, 我们先证明下面的规则:"
      (MBL "(11)" (: (Rule #f (&vdash $P (Pers $P)) (&vdash $P (&* $P $P))) "."))
      "事实上, 利用" (&vdash $P (Pers $P)) ", 我们有"
      (MB (&vdash $P (Pers $P) (&conj (Pers $P) (Pers $P)) (&* (Pers $P) (Pers $P)) (&* $P $P)))
      "其中第三步使用了规则" (RN "persistently-sep") ", 最后一步使用了"
      (&vdash (Pers $P) $P) "和分离合取的单调性.")
   (P "接下来, 由于" $pers "与合取交换以及 (11), 我们有"
      (MB (&vdash (&conj (Pers $P) (Pers $Q)) (Pers (@ (&conj $P $Q)))
                  (&* (Pers (@ (&conj $P $Q))) (Pers (@ (&conj $P $Q))))))
      "现在, 利用" (&vdash (&conj $P $Q) $P) "和" (&vdash (&conj $P $Q) $Q)
      "以及" $pers "和" $* "的单调性, 我们有"
      (MB (: (&vdash (&* (Pers (@ (&conj $P $Q))) (Pers (@ (&conj $P $Q))))
                     (&* (Pers $P) (Pers $Q))) "."))
      "因此我们证明了"
      (MBL "(12)" (: (&vdash (&conj (Pers $P) (Pers $Q)) (&* (Pers $P) (Pers $Q))) "."))
      "有了这个, 我们终于可以如下导出" (RN "persistently-sep-derived")
      (MB (&vdash (Pers (@ (&conj $P $Q))) (Pers (Pers (@ (&conj $P $Q))))
                  (Pers (@ (&conj (Pers $P) (Pers $Q))))
                  (Pers (@ (&* (Pers $P) (Pers $Q))))
                  (Pers (@ (&* $P $Q)))))
      "其中最后一步我们再次使用了" (&vdash (Pers $P) $P) "和分离合取的单调性.")
   ((Exercise #:id "e-7.2")
    "使用类似的推理, 证明下面的导出规则."
    (Ol (Li (&vdash (Pers (Pers $P)) (Pers $P)))
        (Li (&vdash (Pers (@ (&=> $P $Q))) (&=> (Pers $P) (Pers $Q))))
        (Li (&vdash (&=> $P $Q) (&wand $P $Q)))
        (Li (&vdash (Pers (@ (&wand $P $Q))) (Pers (@ (&=> $P $Q)))))
        (Li (&vdash (Pers (@ (&wand $P $Q))) (&wand (Pers $P) (Pers $Q))))
        (Li (&vdash (&=> (Pers $P) $Q) (&wand (Pers $P) $Q)))
        (Li "若" (&vdash $P (Pers $Q)) ", 则" (&vdash $P (&* (Pers $Q) $P)) ".")
        (Li (&vdash (&* (@ (&wand $P (@ (&* $Q (Pers $R))))) $P)
                    (&* (@ (&wand $P (@ (&* $Q (Pers $R))))) $P (Pers $R)))))
    "最后两项常常很有用. 它们说的是我们可以在不消耗资源的情况下得到持续命题.")
   ((Exercise #:id "e-7.3")
    "使用" (Ref "fig-7") "中的规则和指向谓词的基本公理, 推出"
    (&vdash (Pers (@ (&\|-> $x $v))) $False) ".")
   ((Exercise #:id "e-7.4")
    "从上面的规则" (RN "Ht-Rec") "证明下面这条关于递归函数调用的导出规则."
    (MB (Rule "Ht-rec-lob"
              (Ent (&cm Γ (&: $f $Val))
                   (&conj $Q (∀ $y (∀ $v (Ht0 (Later $P) (Ap $f $v) Φ))))
                   (∀ $y (∀ $v (Ht0 $P (Subst $e $v $x) Φ))))
              (Ent Γ $Q (∀ $y (∀ $v (Ht0 (Later $P) (Ap (@ (Rec $f $x $e)) $v) Φ))))))
    "提示: 从Löb归纳开始. 使用规则" (RN "Ht-persistently")
    "把Löb归纳假设移入前条件. 然后使用递归规则" (RN "Ht-Rec")
    ", 再次使用" (RN "Ht-persistently") ". 就差不多完成了.")
   ((Figure* #:id "fig-7")
    "持续模态的定律."
    (MB (Rules
         (list (Rule "persistently-dup" (&dashvdash (Pers $P) (&* (Pers $P) $P)))
               (Rule "persistently-mono" (&vdash $P $Q) (&vdash (Pers $P) (Pers $Q)))
               (Rule "persistently-E" (&vdash (Pers $P) $P))
               (Rule "persistently-idemp" (&vdash (Pers $P) (Pers (Pers $P))))
               (Rule "persistently-sep" (&vdash $S (&conj (Pers $P) $Q))
                     (&vdash $S (&* (Pers $P) $Q))))))
    (P "持续模态还有下面这些结构规则.")
    (MB (Rules
         (list (Rule "persistently-&and;"
                     (&dashvdash (Pers (@ (&conj $P $Q))) (&conj (Pers $P) (Pers $Q))))
               (Rule "persistently-&or;"
                     (&dashvdash (Pers (@ (&disj $P $Q))) (&disj (Pers $P) (Pers $Q))))
               (Rule "persistently-&#x25B7;"
                     (&dashvdash (Pers (Later $P)) (Later (Pers $P)))))
         (list (Rule "persistently-&forall;"
                     (&dashvdash (∀ $x (Pers $P)) (Pers (∀ $x $P))))
               (Rule "persistently-&exist;"
                     (&dashvdash (Pers (∃ $x $P)) (∃ $x (Pers $P))))
               "")))
    (P "最后, 我们有三种原始的持续命题.")
    (MB (Rules
         (list (Rule "persistently-True" (&dashvdash $True (Pers $True)))
               (Rule "persistently-Eq" (&dashvdash (&=_tau $t $t^) (Pers (@ (&=_tau $t $t^)))))
               (Rule "persistently-Ht" (&dashvdash (Ht0 $P $e Φ) (Pers (Ht0 $P $e Φ)))))))
    (P "我们有下面这条规则" (RN "Ht-persistently") ", 它与上面的规则结合起来, 推广了"
       (RN "Ht-Ht") ", " (RN "Ht-Eq") "和" (RN "Ht-False") ".")
    (MB (DRule "Ht-persistently"
               (&vdash (&conj (Pers $Q) $S) (Ht $P $e $v $R))
               (&vdash $S (Ht (&conj $P (Pers $Q)) $e $v $R)))))
   ))
