#lang racket
(provide seemingly_impossible_functional_programs.html)
(require SMathML)
(define-syntax-rule (define-code* (id str) ...)
  (begin
    (define id (Code str))
    ...))
(define-code*
  (:find "find")
  (:find_i "find_i")
  (:find_ii "find_ii")
  (:find_iii "find_iii")
  (:find_iv "find_iv")
  (:find_v "find_v")
  (:find_vii "find_vii")
  (:forsome "forsome")
  (:forevery "forevery")
  (:search "search")
  (:p "p")
  (:a "a")
  (:b "b")
  (:h "h")
  (:n "n"))
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...)
     (Table
      (Tr (Td x) ...)
      ...))))
(define (Href url . html*)
  (keyword-apply A '(#:attr*) `(((href ,url))) html*))
(define $dot (Mo "."))
(define $=_n (_ $= $n))
(define $proj (Mi "proj"))
(define (Abs x) (: $\| x $\|))
(define (Conj-proj s s_i)
  (: (__ $Conj (&< $i (Abs s))) (_ $proj s_i)))
(define seemingly_impossible_functional_programs.html
  (TnTmPrelude
   #:title "看似不可能的函数式程序"
   #:css "styles.css"
   (H1. "看似不可能的函数式程序")
   (P "Martín Escardó. 原文标题为" (Q "Seemingly impossible functional programs")
      ", 是发表在Andrej Bauer的博客Mathematics and Computation上的一篇客座文章, "
      "发表于2007年9月28日.")
   (H2 "翻译术语对照")
   (set-attr*
    (SimpleTable
     ("英文" "中文")
     ("exhaustive search" "穷竭搜索")
     ("Cantor space" "Cantor空间")
     ("total predicate / total element" "全谓词 / 全元素")
     ("modulus of uniform continuity" "一致连续模")
     ("intensional / extensional modulus" "内涵的 / 外延的 (一致连续) 模")
     ("Fan Functional" "扇泛函")
     ("higher-type computability theory" "高阶类型可计算性理论")
     ("sum type / insertion" "和类型 / 嵌入")
     ("memoization" "记忆化")
     ("searchable set / quantifier / searcher" "可搜索集 / 量词 / 搜索器")
     ("product functional" "积泛函")
     ("operational / denotational semantics" "操作语义 / 指称语义"))
    'align "center")
   (P "Andrej邀请我来写一写某些令人惊讶的函数式程序. 第一个程序归功于"
      (Href "http://www.cs.swan.ac.uk/~csulrich/" "Ulrich Berger") " (1990), "
      "它在由二进制数字构成的无穷序列的"
      (Q (Href "http://en.wikipedia.org/wiki/Cantor_space" "Cantor空间"))
      "上进行穷竭搜索. 我在文末附上了参考文献. 穷竭搜索的一种弱形式相当于检查一个全谓词是否对于"
      "Cantor空间的所有元素都成立. 因此, 这相当于在Cantor空间上作全称量化. "
      "这有可能以算法的方式, 在有限时间内做到吗?")
   (P "一种更强的形式相当于在存在使谓词成立的例子时找出这样一个例子, 否则就说不存在任何这样的例子.")
   (P "我将使用" (Href "http://www.haskell.org/" "Haskell") "语言, 但是可以很快地把这些程序翻译成, 例如, ML或"
      (Href "http://www.ocaml.org/" "OCaml") ". 这里展示的源代码作为附件"
      (Href "https://math.andrej.com/wp-content/uploads/2007/09/seemingly-impossible.hs"
            "seemingly-impossible.hs")
      "提供.")
   (P "我们可以用布尔值来表示二进制数字, 甚至用整数, 但我更愿意使用另一个类型以避免混淆:"
      (CodeB "> data Bit = Zero | One
>          deriving (Eq)"))
   (P (Code "deriving") "子句让Haskell自己想办法自动判定比特的相等性.")
   (P "对于无穷序列的类型, 本文所考虑的大部分算法都可以使用内置的惰性列表类型. "
      "但为了说明某些要点, 我将采取数学的观点, 把序列看作定义在自然数上的函数. "
      "Haskell定义的下一个版本将会有内置的自然数类型. 目前, 我把它实现为整数类型:"
      (CodeB "> type Natural = Integer
> type Cantor = Natural -> Bit"))
   (P "运算符" (Code "(#)") "接受一个比特" (Code "x") "和一个序列" :a
      ", 产生一个新的序列" (Code "x # a") ", 以" (Code "x") "为头部, 以" :a
      "为尾部 (很像列表的内置运算" (Code "(:)") "):"
      (CodeB "> (#) :: Bit -> Cantor -> Cantor
> x # a = \\i -> if i == 0 then x else a(i-1)"))
   (P "注意, 记号" (Code "\\i -> …") "代表" (: $lambda $i $dot $..h) ".")
   (P "接下来, 我们来到问题的核心, 也就是在Cantor空间上进行穷竭搜索的函数. 函数"
      :find "的规范是这样的: 对于任意全的" :p ", " (Code "find p")
      "总是Cantor空间的一个全元素, 而且, 如果Cantor空间中存在" :a "使得"
      (Code "p a = True") ", 那么" (Code "a = find p") "就是这样一个" :a "的例子."
      (CodeB "> forsome, forevery :: (Cantor -> Bool) -> Bool
> find :: (Cantor -> Bool) -> Cantor"))
   (P "因为我将给出" :find "的好几种实现, 为了能够编译并运行程序, 我必须选择其中之一. "
      "一个典范的选择是第一个,"
      (CodeB "> find = find_i"))
   (P "但欢迎你试验其他的实现. 为了使下面" :find_i "的定义有意义, 你必须采用上面的选择.")
   (P "函数" :find "接受Cantor空间上的一个谓词, 因而它的参数通常是一个" $lambda
      "表达式. 在下面的定义中这并不必要, 因为根据" $eta "规则有" (Code "(\\a -> p a) = p")
      ". 但我为了清晰起见采用了这种写法, 因为这样我们就可以把"
      (Q (Code "find(\\a -> p a)")) "读作" (Q "找到使得" (Code "p(a)") "的" :a) ":"
      (CodeB "> forsome p = p(find(\\a -> p a))
> forevery p = not(forsome(\\a -> not(p a)))"))
   (P "注意, 函数" :forevery " (全称量化) 是通过"
      (Href "http://en.wikipedia.org/wiki/De_Morgan's_laws" "de Morgan律")
      "从函数" :forsome " (存在量化) 得到的. 泛函" :forsome "和" :find_i
      "是通过互递归定义的:"
      (CodeB "> find_i :: (Cantor -> Bool) -> Cantor
> find_i p = if forsome(\\a -> p(Zero # a))
>            then Zero # find_i(\\a -> p(Zero # a))
>            else One  # find_i(\\a -> p(One  # a))"))
   (P "算法" :find_i "背后的直觉想法是清楚的: 如果存在一个以零开头的例子, "
      "那么就取结果以零开头, 否则它必须以一开头. 然后我们用同样的想法递归地构建尾部. "
      "可能不清楚的是, 由于通过调用" :forsome "所产生的间接递归调用, "
      "这个递归最终是否能产生一个数字. 一个数学证明对" :p
      "的一致连续模 (定义见下文) 进行归纳.")
   (P "只在存在例子时返回一个例子, 否则告诉我们不存在任何例子, 这样可能更自然:"
      (CodeB "> search :: (Cantor -> Bool) -> Maybe Cantor
> search p = if forsome(\\a -> p a) then Just(find(\\a -> p a)) else Nothing"))
   (P "类型构造子" (Code "Maybe") "由Haskell预定义为")
   (Blockquote
    (P (Code "data Maybe a = Just a | Nothing")))
   (P "类型论评注: 类型" (Code "Maybe a") "对应于和类型" (&+ $A $1) ", 其中" $1
      "的唯一元素称为" (Code "Nothing") ", 而" (Code "Just") "是嵌入"
      (&-> $A (&+ $A $1)) ".")
   (P "练习: 证明如果我们先定义了" :search ", 那么" :forsome "和" :find
      "都可以直接从" :search "定义出来.")
   (P "常识告诉我们, 函数类型不具有可判定的相等性. 事实上, 众所周知, 例如函数类型"
      (Code "Integer -> Integer") "由于"
      (Href "http://en.wikipedia.org/wiki/Halting_problem" "停机问题")
      "而不具有可判定的相等性. 然而, 常识并不总是正确的, 事实上, 另一些函数类型确实具有可判定的相等性, "
      "例如对于任意具有可判定相等性的类型" (Code "y") ", 类型" (Code "Cantor -> y")
      "就是如此, 而这并不与Turing相矛盾:"
      (CodeB "> equal :: Eq y => (Cantor -> y) -> (Cantor -> y) -> Bool
> equal f g = forevery(\\a -> f a == g a)"))
   (P "这看上去很奇怪, 甚至可疑, 因为Cantor空间在某种意义上比整数更大. "
      "在后续的一篇文章中, 我将解释这与以下事实有关: Cantor空间在拓扑上是紧的, 而整数不是.")
   (P "让我们运行一个例子:"
      (CodeB "> coerce :: Bit -> Natural
> coerce Zero = 0
> coerce One = 1

> f, g, h :: Cantor -> Integer

> f a = coerce(a(7 * coerce(a 4) +  4 * (coerce(a 7)) + 4))

> g a = coerce(a(coerce(a 4) + 11 * (coerce(a 7))))

> h a = if a 7 == Zero
>       then if a 4 == Zero then coerce(a  4) else coerce(a 11)
>       else if a 4 == One  then coerce(a 15) else coerce(a  8)"))
   (P "现在我们调用" (Code "ghci") "解释器 "
      "{译注: 原文网页中这段启动画面里的反斜杠全都丢失了, 这里按GHC 6.6的启动画面补上.}:"
      (CodeB "$ ghci seemingly-impossible.lhs
   ___         ___ _
  / _ \\ /\\  /\\/ __(_)
 / /_\\// /_/ / /  | |      GHC Interactive, version 6.6, for Haskell 98.
/ /_\\\\/ __  / /___| |      http://www.haskell.org/ghc/
\\____/\\/ /_/\\____/|_|      Type :? for help.

Loading package base ... linking ... done.
[1 of 1] Compiling Main             ( seemingly-impossible.lhs, interpreted )
Ok, modules loaded: Main.

*Main>"))
   (P "此时我们可以在解释器的提示符下对表达式求值. 首先我让它在每次求值之后打印时间和空间的使用情况:"
      (CodeB "*Main> :set +s"))
   (P "在我的运行于1.73GHz的Dell 410笔记本电脑上, 我测试了以下表达式:"
      (CodeB "*Main> equal f g
False
(0.10 secs, 3490296 bytes)

*Main> equal f h
True
(0.87 secs, 36048844 bytes)

*Main> equal g h
False
(0.09 secs, 3494064 bytes)

*Main> equal f f
True
(0.91 secs, 38642544 bytes)

*Main> equal g g
True
(0.15 secs, 6127796 bytes)

*Main> equal h h
True
(0.83 secs, 32787372 bytes)"))
   (P "通过改变" :find "的实现, 我将使这个过程更快, 并且还能运行更大的例子. "
      "但目前让我们先继续使用当前的实现.")
   (P "下面是Berger考虑上述构造的主要动机:"
      (CodeB "> modulus :: (Cantor -> Integer) -> Natural
> modulus f = least(\\n -> forevery(\\a -> forevery(\\b -> eq n a b --> (f a == f b))))"))
   (P "这有时被称为" (Em "扇泛函") ", 可以追溯到Brouwer (20世纪20年代), "
      "在高阶类型可计算性理论的圈子里广为人知 (见下文的Normann (2006)). 它找出"
      (Em "一致连续模") ", 其定义为满足下式的最小自然数" $n)
   (Blockquote
    (P (: $forall $alpha $cm $beta
          (@ (&-> (: $alpha $=_n $beta)
                  (&= (app $f $alpha) (app $f $beta)))))
       ", "
       "{译注: 原文的公式漏掉了右括号.}"))
   (P "其中")
   (Blockquote
    (P (&xhArr (: $alpha $=_n $beta)
               (: $forall (&< $i $n) $dot (&= $alpha_i $beta_i)))
       "."))
   (P "这里发生的事情是, 可计算的泛函是连续的, 这相当于说输出的有限部分只依赖于输入的有限部分. "
      "而Cantor空间是紧的, 分析和拓扑中有一条定理说, 定义在紧空间上的连续函数是"
      (Href "http://en.wikipedia.org/wiki/Uniform_continuity" (Em "一致"))
      "连续的. 在这一上下文中, 这相当于存在单个的" $n ", 使得对于所有输入, 只需查看到深度"
      $n "就能得到答案 (在这里答案总是有限的, 因为它是一个整数). "
      "我将在另一篇文章中解释这一切. 这里我将通过在一些例子上运行程序来说明这一点.")
   (P "注意, 只要我们定义了其他所有需要的成分, Haskell的定义就与数学定义相同:"
      (CodeB "> least :: (Natural -> Bool) -> Natural
> least p = if p 0 then 0 else 1 + least(\\n -> p(n+1))

> (-->) :: Bool -> Bool -> Bool
> p --> q = not p || q

> eq :: Natural -> Cantor -> Cantor -> Bool
> eq 0 a b = True
> eq (n+1) a b = a n == b n  &amp;&amp;  eq n a b"))
   (P "为了在实践中理解模泛函, 如下定义投影:"
      (CodeB "> proj :: Natural -> (Cantor -> Integer)
> proj i = \\a -> coerce(a i)"))
   (P "然后我们得到:"
      (CodeB "*Main> modulus (\\a -> 45000)
0
(0.00 secs, 0 bytes)

*Main> modulus (proj 1)
2
(0.00 secs, 0 bytes)

*Main> modulus (proj 2)
3
(0.01 secs, 0 bytes)

*Main> modulus (proj 3)
4
(0.05 secs, 820144 bytes)

*Main> modulus (proj 4)
5
(0.30 secs, 5173540 bytes)

*Main> modulus (proj 5)
6
(1.69 secs, 31112400 bytes)

*Main> modulus (proj 6)
7
(9.24 secs, 171456820 bytes)"))
   (P "所以, 直觉上, 模就是函数所使用的输入的最后一个下标加一. "
      "对于常函数, 比如上面那个, 模是零, 因为没有用到任何下标.")
   (P (B "技术性评注") ". 证明" :find_i "终止所需要的一致连续模的概念与上面的并不完全相同, "
      "而是一个略微不同的变体 (有时称为" (Em "内涵的") "一致连续模, 而我们的这个则被称为"
      (Em "外延的") "一致连续模). 但我不会在这里深入这些数学上的微妙之处. "
      "主要的想法是, 当模为" $0 "时, 递归终止, 程序进入" :find_i
      "定义中的某一个分支, 并开始一个新的递归, 以产生例子的下一个数字. 当" :p "的模为"
      (&+ $n $1) "时, 谓词" (Code "\\a -> p(Zero # a)") "的模为" $n
      "或更小, 因此递归调用总是以更小的模进行, 从而最终会终止. " (B "评注结束."))
   (P "现在我将尝试得到" :find "的更快的实现. 我将分几个阶段修改原来的实现. 首先, 我将通过在函数"
      :find_i "的定义中展开函数" :forsome "的定义来消除互递归:"
      (CodeB "> find_ii p = if p(Zero # find_ii(\\a -> p(Zero # a)))
>             then Zero # find_ii(\\a -> p(Zero # a))
>             else One  # find_ii(\\a -> p(One  # a))"))
   (P "这应该具有基本相同的速度. 现在注意, 如果我们把零和一做成一个参数" :h
      ", 那么条件表达式的两个分支就是相同的. 因此可以像下面这样把条件表达式"
      (Q "提取出来") ":"
      (CodeB "> find_iii :: (Cantor -> Bool) -> Cantor
> find_iii p = h # find_iii(\\a -> p(h # a))
>        where h = if p(Zero # find_iii(\\a -> p(Zero # a))) then Zero else One"))
   (P "对于某些例子, 这 (指数级地!) 更快. 一个线索是, " :h "只有在它被"
      (Q "使用") "时 (如果它被使用的话) 才会被求值 (我们的语言是惰性的). "
      "让我们运行一个例子, 把上面" :find "的定义替换为" (Code "find = find_iii") ":"
      (CodeB "*Main> equal f h
True
(0.00 secs, 522668 bytes)

*Main> equal (proj 1000) (proj 1000)
True
(0.00 secs, 0 bytes)

*Main> equal (proj 1000) (proj 4000)
False
(0.03 secs, 1422680 bytes)

*Main> equal (proj 1000) (proj(2^20))
False
(7.02 secs, 336290704 bytes)"))
   (P "如你所见, 我们尝试的投影函数越大, 比较所花的时间就越长. "
      "为了看看第一个算法有多糟糕, 让我们切换回" (Code "find = find_i") ":"
      (CodeB "*Main> equal (proj 10) (proj 10)
True
(0.05 secs, 1529036 bytes)

*Main> equal (proj 10) (proj 15)
False
(1.61 secs, 72659036 bytes)

*Main> equal (proj 10) (proj 20)
False
(60.62 secs, 2780497676 bytes)"))
   (P "除非我们拥有的比特比可观测宇宙中的原子还多, 并且愿意等上几十亿亿年, "
      "否则前面那些例子无法用这个算法运行, 因为这个算法关于连续模是指数级的.")
   (P "你大概已经注意到, 从" :find_ii "出发还有另一个显然的改进:"
      (CodeB "> find_iv :: (Cantor -> Bool) -> Cantor
> find_iv p = let leftbranch = Zero # find_iv(\\a -> p(Zero # a))
>             in if p(leftbranch)
>                then leftbranch
>                else One # find_iv(\\a -> p(One # a))"))
   (P "实际上, 我从来没有思考过这个算法的性能, 也没有用它做过实验. "
      "让我们看看会得到什么 (你需要替换成" (Code "find = find_iv") "):"
      (CodeB "*Main> equal (proj 10) (proj 20)
False
(0.00 secs, 522120 bytes)

*Main> equal (proj 10) (proj 200)
False
(0.04 secs, 1550824 bytes)

*Main> equal (proj 10) (proj 2000)
False
(3.71 secs, 146039744 bytes)

*Main> equal (proj 10) (proj 20000)
Interrupted."))
   (P "比" :find_i "好得多, 但比" :find_iii "差得多! 我在最后一个例子上放弃了, "
      "因为大约一分钟之后, 它开始拖慢我对这篇文章的编辑.")
   (P "但还有一个好得多的算法, 我现在就来介绍它. 我不会尝试在这篇文章中解释这个算法的工作原理 "
      "(如果你真的感兴趣, 请看下文我的LICS'2007论文), 但我在下面附上了几点评注:"
      (CodeB "> find_v :: (Cantor -> Bool) -> Cantor
> find_v p = \\n ->  if q n (find_v(q n)) then Zero else One
>  where q n a = p(\\i -> if i &lt; n then find_v p i else if i == n then Zero else a(i-n-1))"))
   (P "上面所有的算法, 除了这一个, 都可以很容易地改写成使用惰性列表, 而不是定义在自然数上的函数. "
      "这个算法利用了这样一个事实: 要访问一个用函数表示的序列的某个元素, 并不需要扫描它前面的所有元素. "
      "以一种也许有些神秘的方式, 这个算法隐式地弄清楚了它的参数" :p
      "使用了哪些项, 并且只显式地构造这些项. 如果你愿意, 你可以访问其他的项, 但算法"
      :find_v "不会强制对它们求值. 一种看出" :find_v "正确的方法是对" :n "归纳证明"
      (Code "find_i p n = find_v p n")
      ", 这并不太难, 尽管如果不仔细引入合适的辅助记号, 计算在某些阶段会变得很庞大. "
      "更好的方法是直接理解这一点, 就像上面那篇论文中所做的那样 (你需要去找积泛函, 它推广了这一点).")
   (P "现在这变得非常快了 (取" (Code "find = find_v") "):"
      (CodeB "*Main> equal (proj (2^300)) (proj (2^300))
True
(0.00 secs, 522148 bytes)
*Main> equal (proj (2^300)) (proj (2^400))
False
(0.00 secs, 525064 bytes)"))
   (P "但如果函数使用了它们的参数的好几项, 而不只是一项 (见下面的例子), 这就不再那么好了. "
      "为了解决这个问题, 首先把上面的程序改写成下面这样: 引入一个辅助变量" :b
      "来命名结果, 并把其中一个递归调用 (共有两个) 替换为使用" :b ":"
      (CodeB "> find_vi :: (Cantor -> Bool) -> Cantor
> find_vi p = b
>  where b = \\n -> if q n (find_vi(q n)) then Zero else One
>        q n a = p(\\i -> if i &lt; n then b i else if i == n then Zero else a(i-n-1))"))
   (P "惰性求值在这里帮不上忙, 因为" :b
      "是一个函数, 事实上这使程序稍微变慢了. 现在, 为了让它显著地变快, 我们把恒等函数应用到"
      :b "的定义上. 或者更确切地说, 是恒等函数的一个精心设计的实现, 它以广度优先的方式把"
      :b "存储到一棵无穷二叉树中, 然后再把它取回来 (这个技巧以对数级的开销实现了记忆化):"
      (CodeB "> find_vii :: (Cantor -> Bool) -> Cantor
> find_vii p = b
>  where b = id'(\\n -> if q n (find_vii(q n)) then Zero else One)
>        q n a = p(\\i -> if i &lt; n then b i else if i == n then Zero else a(i-n-1))

> data T x = B x (T x) (T x)

> code :: (Natural -> x) -> T x
> code f = B (f 0) (code(\\n -> f(2*n+1)))
>                  (code(\\n -> f(2*n+2)))

> decode :: T x -> (Natural -> x)
> decode (B x l r) n |  n == 0    = x
>                    |  odd n     = decode l ((n-1) `div` 2)
>                    |  otherwise = decode r ((n-2) `div` 2)

> id' :: (Natural -> x) -> (Natural -> x)
> id' = decode.code"))
   (P "现在取" (Code "find = find_vii") ", 并测试:"
      (CodeB "> f',g',h' :: Cantor -> Integer

> f' a = a'(10*a'(3^80)+100*a'(4^80)+1000*a'(5^80)) where a' i = coerce(a i)

> g' a = a'(10*a'(3^80)+100*a'(4^80)+1000*a'(6^80)) where a' i = coerce(a i)

> h' a = a' k
>     where i = if a'(5^80) == 0 then 0    else 1000
>           j = if a'(3^80) == 1 then 10+i else i
>           k = if a'(4^80) == 0 then j    else 100+j
>           a' i = coerce(a i)

*Main> equal f' g'
False
(6.75 secs, 814435692 bytes)

*Main> equal f' h'
True
(3.20 secs, 383266912 bytes)

*Main> equal g' h'
False
(6.79 secs, 813083216 bytes)

*Main> equal f' f'
True
(3.20 secs, 383384908 bytes)

*Main> equal g' g'
True
(3.31 secs, 400711084 bytes)

*Main> equal h' h'
True
(3.22 secs, 383274252 bytes)"))
   (P "在上面所有的算法中, 只有" :find_vii "能够应付上面这些例子. 一个更有趣的例子是这样的. "
      "两个自然数的有限序列" $s "和" $t "具有相同的元素" (Em "集合") ", 当且仅当两个函数")
   (Blockquote
    (P (Conj-proj $s $s_i) "和" (Conj-proj $t $t_i)))
   (P "相等, 其中上面的记号表示各个投影的逐点逻辑与 (合取), 而" (Abs $s) "是" $s
      "的长度. 下面是这个想法的一个实现:"
      (CodeB "> pointwiseand :: [Natural] -> (Cantor -> Bool)
> pointwiseand [] = \\b -> True
> pointwiseand (n:a) = \\b -> (b n == One) &amp;&amp; pointwiseand a b

> sameelements :: [Natural] -> [Natural] -> Bool
> sameelements a b = equal (pointwiseand a) (pointwiseand b)

*Main>  sameelements
  [6^60, 5^50, 1, 5, 6, 6, 8, 9, 3, 4, 6, 2, 4,6, 1, 6^60, 7^700, 1, 1, 1, 3, 3^30]
  [1, 2, 3, 4, 5, 6, 7, 8, 9, 3^30, 5^50, 6^60, 7^70]
False
(0.14 secs, 21716248 bytes)

*Main> sameelements
  [6^60, 5^50, 1, 5, 6, 6, 8, 9, 3, 4, 6, 2, 4,6, 1, 6^60, 7^70, 1, 1, 1, 3, 3^30]
  [1, 2, 3, 4, 5, 6, 7, 8, 9, 3^30, 5^50, 6^60, 7^70]
False
(0.10 secs, 14093520 bytes)

*Main> sameelements
  [6^60, 5^50, 1, 5, 6, 6, 8, 9, 3, 4, 6, 2, 4,6, 1, 6^60, 7^70, 1, 1, 1, 3, 3^30]
  [1, 2, 3, 4, 5, 6, 8, 9, 3^30, 5^50, 6^60, 7^70]
True
(0.10 secs, 12610056 bytes)

*Main> sameelements
 [6^60, 5^50, 1, 5, 6, 6, 8, 9, 3, 4, 6, 2, 4,6, 1, 6^60, 7^70, 1, 1, 1, 3, 3^30]
 [1, 2, 3, 4, 5, 6, 8, 9, 3^30, 5^50, 6^60, 7^700]
False
(0.12 secs, 17130684 bytes)

*Main> sameelements
[6^60, 5^50, 1, 5, 6, 6, 8, 9, 3, 4, 6, 2, 4,6, 1, 6^60, 7^700, 1, 1, 1, 3, 3^30]
[1, 2, 3, 4, 5, 6, 8, 9, 3^30, 5^50, 6^60, 7^700]
True
(0.12 secs, 17604776 bytes)"))
   (P "人们自然会问, 这是否可以应用于程序验证. 我不知道, 但"
      (Href "http://www.cs.bham.ac.uk/~drg/" "Dan Ghica")
      "和我推测是可以的, 我们正计划研究这个问题.")
   (P "下面的第一条评论给出了一个更快的搜索算法. "
      "{译注: 这条评论也是作者本人写的, 译文附在本文末尾.}")
   (H2 "参考文献与评注" #:attr* '((id "references-with-comments")))
   (Ol
    (Li (Href "http://www.cs.swan.ac.uk/~csulrich/" "Ulrich Berger") ". "
        (B "Totale Objekte und Mengen in der Bereichtheorie")
        ". PhD thesis, Munich LMU, 1990.")
    (Li (Href "http://www.cs.bham.ac.uk/~mhe/" "M.H. Escardo") ". "
        (B (Href "http://www.cs.bham.ac.uk/~mhe/papers/exhaustive.pdf"
                 "Infinite sets that admit fast exhaustive search"))
        ". In LICS'2007, Poland, Wroclaw, 2007年7月. 下载"
        (Href "http://www.cs.bham.ac.uk/~mhe/papers/exhaustive.hs" "配套的Haskell程序") "."
        (P "这篇论文研究了哪些种类的无穷集合允许穷竭搜索. 它给出了从旧的可搜索集系统地构建新的可搜索集的若干算法. "
           "它还证明了, 对于一大类类型, 任何允许量词的子集也都允许搜索器. "
           "从量词构造搜索器的算法很慢, 所以目前这个结果只有理论上的意义. 但其他的算法是快的."))
    (Li "M.H. Escardo. "
        (B (Href "http://www.cs.bham.ac.uk/~mhe/papers/entcs87.pdf"
                 "Synthetic topology of data types and classical spaces"))
        ". ENTCS, Elsevier, volume 87, pages 21-156, 2004年11月."
        (P "如今我会把它称为程序类型的算法拓扑, 而不是数据类型的综合拓扑, 在以后的写作中我将这样称呼它. "
           "它展示了一般拓扑中的概念和定理如何能够直接映射到编程语言中 (我再次使用Haskell). "
           "但它也展示了如何能把这些映射回经典拓扑. 在那里, 可穷竭搜索的集合作为紧集的计算表现而出现."))
    (Li "M.H. Escardo and W.K. Ho. "
        (B (Href "http://www.cs.bham.ac.uk/~mhe/papers/escardo-ho-operational.pdf"
                 "Operational domain theory and topology of a sequential programming language"))
        ". In Proceedings of the 20th Annual IEEE Symposium on Logic in Computer Science (LICS), "
        "2005年6月, pages 427-436."
        (P "如果你想稍微了解一下如何使用domain理论和拓扑来对程序进行推理, 这是一个可能的起点. "
           "我们不是用domain理论和拓扑来定义指称语义, 而是直接从语言 (PCF, 它可以看作Haskell的一个忠实的子集) "
           "的操作语义中把它们提取出来, 绕开了指称语义. domain理论和指称语义的许多定义在这里作为定理出现. "
           "其中有对Berger的程序的一个证明, 包括证明所需的恰当的一致连续模概念."))
    (Li (Href "http://www.math.uio.no/~dnormann/" "Dag Normann") ". "
        (B (Href "http://www.math.uio.no/~dnormann/Bulletin.Normann.04.pdf"
                 "Computing with functionals - computability theory or computer science?"))
        ". Bulletin of Symbolic Logic, 12(1):43-59, 2006."
        (P "这是关于高阶类型可计算性理论的一篇很好的简短的历史和综述 "
           "(这门学科由Kleene和Kreisel的工作在20世纪50年代末建立, 但有一些先驱). "
           "这一理论在函数式程序员中并不广为人知, 但它大概应该广为人知, 至少在那些有理论倾向的人当中. "
           "总有一天应该有人为计算机科学家写一篇介绍性的阐述."))
    (Li (Href "http://homepages.inf.ed.ac.uk/als/" "Alex Simpson") ". "
        (B (Href "http://homepages.inf.ed.ac.uk/als/Research/lazy.ps.gz"
                 "Lazy Functional Algorithms for Exact Real Functionals"))
        ". In " (I "Mathematical Foundations of Computer Science 1998")
        ", Springer LNCS 1450, pp. 456-464, 1998."
        (P "人们可以用无穷序列来精确地表示实数. Alex Simpson使用全称量化泛函开发了一个Riemann积分的算法. "
           "这个算法原来是低效的, 但这不是全称量词的错: Haskell的性能分析器告诉我, "
           "这个积分程序每秒大约执行10000次全称量化, 其中3000次返回" (Code "True") ".")))
   (H2 "第一条评论")
   (P "Martín Escardó, 2007年10月1日:")
   (P "我找到了一种方法, 通过避免使用树, 转而把函数当作树来处理, 使最快的算法快了大约40倍 "
      "{译注: 原文此处写作" (Q "about 40 faster") ", 漏掉了" (Q "times")
      ". 另外, 原文评论中代码的缩进错乱了, " (Code "where")
      "子句里" (Code "l") "和" (Code "r") "两行与" (Code "x")
      "没有对齐, 照原样无法通过编译; 这里重新对齐了缩进.}:"
      (CodeB "> find = find_viii
> findBit :: (Bit -> Bool) -> Bit
> findBit p = if p Zero then Zero else One
> branch :: Bit -> Cantor -> Cantor -> Cantor
> branch x l r n |  n == 0    = x
>                |  odd n     = l ((n-1) `div` 2)
>                |  otherwise = r ((n-2) `div` 2)
> find_viii :: (Cantor -> Bool) -> Cantor
> find_viii p = branch x l r
>  where x = findBit(\\x -> forsome(\\l -> forsome(\\r -> p(branch x l r))))
>        l = find_viii(\\l -> forsome(\\r -> p(branch x l r)))
>        r = find_viii(\\r -> p(branch x l r))"))
   (P "这不需要记忆化, 因为需要记住的东西都绑定在" (Code "where")
      "子句的变量上. 使用这个算法, 比较" (Code "f'") "与" (Code "g'") ", 以及"
      (Code "f'") "与" (Code "h'")
      "是否相等, 所需的时间分别从6.75秒和3.20秒变为0.14秒和0.09秒 (所有情况下都使用Glasgow解释器).")
   ))
