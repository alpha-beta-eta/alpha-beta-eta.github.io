#lang racket
(provide thunk:freer_monads.html)
(require SMathML)
(define-syntax-rule (define-code* (id str) ...)
  (begin
    (define id (Code str))
    ...))
(define-code*
  (:It "It")
  (:It_i "It i")
  (:It_i_a "It i a")
  (:IT "IT")
  (:IT_i_o "IT i o")
  (:IT_i_o_a "IT i o a")
  (:Pure "Pure")
  (:Impure "Impure")
  (:Get "Get")
  (:Put "Put")
  (:Free "Free")
  (:Free_f "Free f")
  (:FFree "FFree")
  (:FFree_f "FFree f")
  (:FEFree "FEFree")
  (:Eff "Eff")
  (:Eff_r "Eff r")
  (:Functor "Functor")
  (:Monad "Monad")
  (:Monoid "Monoid")
  (:fmap "fmap")
  (:return "return")
  (:ask "ask")
  (:tell "tell")
  (:addGet "addGet")
  (:addN "addN")
  (:runReader "runReader")
  (:runWriter "runWriter")
  (:runRdWriter "runRdWriter")
  (:feedAll "feedAll")
  (:Reader "Reader")
  (:Writer "Writer")
  (:State "State")
  (:Error "Error")
  (:ReaderWriter "ReaderWriter")
  (:FReaderWriter "FReaderWriter")
  (:Lan "Lan")
  (:Lan_g "Lan g")
  (:Union "Union")
  (:Member "Member")
  (:inj "inj")
  (:prj "prj")
  (:decomp "decomp")
  (:Typeable "Typeable")
  (:Either "Either")
  (:Arr "Arr r a b")
  (:Arrs "Arrs r a b")
  (:FTCQueue "FTCQueue")
  (:tsingleton "tsingleton")
  (:tviewl "tviewl")
  (:qApp "qApp")
  (:qComp "qComp")
  (:bind^ "bind'")
  (:send "send")
  (:run "run")
  (:handle_relay "handle_relay")
  (:interpose "interpose")
  (:rdwr "rdwr")
  (:NdetEff "NdetEff")
  (:MZero "MZero")
  (:MPlus "MPlus")
  (:mplus "mplus")
  (:ifte "ifte")
  (:msplit "msplit")
  (:IO "IO")
  (:catch "catch")
  (:catchDynE "catchDynE")
  (:RegionEff "RegionEff")
  (:RegionEff_s "RegionEff s")
  (:newRgn "newRgn")
  (:newSHandle "newSHandle")
  (:shGetLine "shGetLine")
  (:Unimo "Unimo")
  (:Comp "Comp"))
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...)
     (Table
      (Tr (Td x) ...)
      ...))))
(define (Href url . html*)
  (keyword-apply A '(#:attr*) `(((href ,url))) html*))
(define (Url url) (Href url url))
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
(define (CTable #:attr* [attr* '()] . html*)
  (keyword-apply Table '(#:attr*) `(((style "margin: auto") . ,attr*)) html*))
(define (Row . x*) (apply Tr (map Td x*)))
(define-Entry*
  (Figure "图" "figure")
  (TableEntry "表" "table"))
(define (tt s) (Mi s #:attr* '((mathvariant "monospace"))))
;svg helpers
(define (num->str x) (if (number? x) (~r x #:precision 1) x))
(define (A* . kv)
  (let loop ((kv kv))
    (cond ((null? kv) '())
          ((not (cadr kv)) (loop (cddr kv)))
          (else (cons (list (car kv) (num->str (cadr kv)))
                      (loop (cddr kv)))))))
(define (:math x y #:anchor [anchor "middle"] #:w [w 160] #:h [h 30] #:size [size #f]
               #:transform [transform #f] . x*)
  (define x0 (case anchor (("start") x) (("end") (- x w)) (else (- x (/ w 2)))))
  (define justify (case anchor (("start") "flex-start") (("end") "flex-end") (else "center")))
  `(foreignObject ,(A* 'x x0 'y (- y (/ h 2)) 'width w 'height h 'transform transform)
                  (div ((style ,(string-append
                                 "display: flex; align-items: center; height: 100%; "
                                 "white-space: nowrap; justify-content: "
                                 justify
                                 (if size (format "; font-size: ~apx" size) ""))))
                       . ,x*)))
(define (:marker kind x y)
  (define (pts . p*) (apply string-append (add-between (map num->str p*) " ")))
  (case kind
    ((diamond)
     `(path ,(A* 'd (format "M ~a L ~a L ~a L ~a Z" (pts x (- y 4)) (pts (+ x 4) y)
                            (pts x (+ y 4)) (pts (- x 4) y))
                 'fill "white" 'stroke "black")))
    ((plus)
     `(path ,(A* 'd (format "M ~a L ~a M ~a L ~a" (pts (- x 4) y) (pts (+ x 4) y)
                            (pts x (- y 4)) (pts x (+ y 4)))
                 'stroke "black")))
    ((disc) `(circle ,(A* 'cx x 'cy y 'r 3 'fill "black")))
    ((cross)
     `(path ,(A* 'd (format "M ~a L ~a M ~a L ~a" (pts (- x 3) (- y 3)) (pts (+ x 3) (+ y 3))
                            (pts (- x 3) (+ y 3)) (pts (+ x 3) (- y 3)))
                 'stroke "black")))
    ((circle) `(circle ,(A* 'cx x 'cy y 'r 3 'fill "white" 'stroke "black")))))
(define legend
  '(("MTL" diamond) ("HIA" plus) ("Old EE" disc) ("EE" cross) ("Inlined EE" circle)))
(define (plot #:title title #:xlabel xlabel #:ylabel ylabel #:x xr #:y yr
              #:scale [scale #f] . data)
  (define L 64) (define T 34) (define W 300) (define H 190)
  (match-define (list x0 x1 xt) xr)
  (match-define (list y0 y1 yt) yr)
  (define (sx x) (+ L (* W (/ (- x x0) (- x1 x0)))))
  (define (sy y) (+ T (* H (/ (- y1 y) (- y1 y0)))))
  (define (line x y dx dy)
    `(path ,(A* 'd (format "M ~a ~a l ~a ~a" (num->str x) (num->str y) dx dy) 'stroke "black")))
  `(svg ,(A* 'viewBox (format "0 0 ~a ~a" (+ L W 16) (+ T H 52)) 'width (+ L W 16)
             'font-family "serif" 'font-size 14
             'style "display: inline-block; margin: 0.5em; max-width: 100%; height: auto;")
        (rect ,(A* 'x L 'y T 'width W 'height H 'fill "none" 'stroke "black"))
        ,@(for/list ((t (in-list xt))) (line (sx t) (+ T H) 0 -4))
        ,@(for/list ((t (in-list xt))) (:math (sx t) (+ T H 12) #:w 40 #:h 20 (Mn (~r t))))
        ,@(for/list ((t (in-list yt))) (line L (sy t) 4 0))
        ,@(for/list ((t (in-list yt))) (:math (- L 4) (sy t) #:anchor "end" #:w 40 #:h 20 (Mn (~r t))))
        ,(:math (+ L (/ W 2)) (+ T H 36) #:w W xlabel)
        ,(:math 16 (+ T (/ H 2)) #:w H #:transform (format "rotate(-90 16 ~a)" (+ T (/ H 2))) ylabel)
        ,(:math (+ L (/ W 2)) 14 #:w W title)
        ,@(if scale (list (:math L (- T 8) #:anchor "start" #:w 60 #:h 20 scale)) '())
        ,@(apply
           append
           (for/list ((pts (in-list data)) (lg (in-list legend)))
             (cons `(polyline
                     ,(A* 'points
                          (apply string-append
                                 (add-between
                                  (for/list ((p (in-list pts)))
                                    (format "~a,~a" (num->str (sx (car p))) (num->str (sy (cadr p)))))
                                  " "))
                          'fill "none" 'stroke "black"))
                   (for/list ((p (in-list pts)))
                     (:marker (cadr lg) (sx (car p)) (sy (cadr p)))))))
        (rect ,(A* 'x (+ L 8) 'y (+ T 8) 'width 104 'height 84 'fill "white" 'stroke "black"))
        ,@(apply
           append
           (for/list ((lg (in-list legend)) (i (in-naturals)))
             (define y (+ T 18 (* i 16)))
             (list (line (+ L 14) y 22 0)
                   (:marker (cadr lg) (+ L 25) y)
                   (:math (+ L 42) y #:anchor "start" #:w 66 #:h 16 #:size 12 (Mtext (car lg))))))))
(define (Pts xs ys) (map list xs ys))
(define (axis-layers where)
  (Span "在" (tt "State") "层" where "的" (tt "Reader") "层数"))
(define time-label "时间 (秒)")
(define alloc-label "总分配量 (字节)")
(define $10^5 (^ (Mn "10") (Mn "5")))
(define $10^3 (^ (Mn "10") (Mn "3")))
(define $10^4 (^ (Mn "10") (Mn "4")))
(define (thunk:freer_monads.html)
  (parameterize ([local-entry? #f]
                 [separate-class? #t])
  (TnTmPrelude
   #:title "更自由的单子, 更可扩展的效应"
   #:css "styles.css"
   (H1. "更自由的单子, 更可扩展的效应")
   (P "Oleg Kiselyov (日本东北大学), 石井大海 (Hiromi Ishii, 日本筑波大学). 原文标题为"
      (Q "Freer Monads, More Extensible Effects") ", 发表于Haskell Symposium 2015.")
   (H2 "翻译术语对照")
   (set-attr*
    (SimpleTable
     ("英文" "中文")
     ("extensible effects" "可扩展效应")
     ("free monad / freer monad" "自由单子 / 更自由单子")
     ("monad transformer / monad transformer library (MTL)" "单子变换器 / 单子变换器库 (MTL)")
     ("effect handler / interpreter" "效应处理器 / 解释器")
     ("effectful computation" "带效应的计算")
     ("rational reconstruction" "理性重构")
     ("boilerplate" "样板代码")
     ("request / reply" "请求 / 回复")
     ("effect signature / request signature" "效应签名 / 请求签名")
     ("effect label" "效应标签")
     ("open union / closed union" "开放并 / 封闭并")
     ("inject / project / orthogonally project" "注入 / 投影 / 正交投影")
     ("effect polymorphism / encapsulation" "效应多态 / 封装")
     ("dynamic binding" "动态绑定")
     ("iteratee / enumerator" "iteratee / enumerator (不译)")
     ("Kleisli composition" "Kleisli复合")
     ("covariant position" "协变位置")
     ("forgetful / left adjoint" "遗忘的 / 左伴随")
     ("left (right) Kan extension" "左(右)Kan扩张")
     ("formal functor / free bifunctor" "形式函子 / 自由双函子")
     ("type-aligned sequence" "类型对齐序列")
     ("continuation / continuation segment" "延续 / 延续片段")
     ("co-density transform" "余稠密变换")
     ("reflection" "反射")
     ("committed choice / soft-cut" "承诺选择 / 软剪枝")
     ("maximal munch" "最长匹配")
     ("flip oracle" "翻转神谕")
     ("work list" "工作列表")
     ("monadic regions / lightweight monadic regions" "单子式区域 / 轻量单子式区域")
     ("rigid type variable" "刚性类型变量")
     ("overlapping / incoherent instances" "重叠实例 / 不融贯实例")
     ("bequeath" "遗赠")
     ("file handle" "文件句柄")
     ("transactional semantics" "事务性语义")
     ("(micro-)benchmark" "(微)基准测试")
     ("strictness annotation / space leak" "严格性注解 / 空间泄漏")
     ("inline / pragma" "内联 / 编译指示"))
    'align "center")
   (H2 "摘要")
   (P "我们给出可扩展效应 (extensible effects) 的一个理性重构. 可扩展效应是近来提出的单子变换器的替代方案, "
      "它是种种让带效应的计算得以复合的努力的汇流. 随着越来越多的样板代码被抽象掉, "
      "自由单子以及随后的可扩展效应便从带效应的计算的直接的项表示中浮现出来. "
      "这一推广过程进一步引出了更自由单子 (freer monad), 它的构造无需" :Functor
      "约束. 更自由单子中暴露出来的延续, 于是可以表示成一个高效的类型对齐的数据结构. "
      "最终的结果是一个在算法上高效的可扩展效应库, 它不仅更易理解, 而且比早先的实现更快.")
   (P "作为新库的示例, 我们展示三个出人意料地简单的应用: 带承诺选择的非确定性 (LogicT), "
      "在有其他效应时捕获IO异常, 以及通过单子式区域半自动地管理文件句柄和其他资源.")
   (P "我们大量使用并推崇一种新的" (Q "惰性") ", 它是左Kan扩张的基础: "
      "不去执行一个运算, 而是保留它的操作数, 并假装它已经完成了.")
   (P (B "分类与主题描述符") " D.3.2 [Programming Languages]: Language Classifications"
      -- "Applicative (functional) languages; F.3.3 [Logics and Meanings of Programs]: "
      "Studies of Program Constructs" -- "Control primitives; F.3.3 [Logics and Meanings of Programs]: "
      "Studies of Program Constructs" -- "Type structure")
   (P (B "关键词") " 自由单子, Kan扩张, 效应处理器, 开放并, 类型与效应系统, 效应交互, 协程")
   (H2. "引言" #:id "introduction")
   (P "单子不能复合, 这一点很早就被认为是一个问题 " (Cites 29)
      ". 两个独立编写的, 使用不同副作用 (因而使用不同单子) 的表达式, 很难在一个程序中结合起来. "
      "修改一个大程序的一小部分, 使之使用一种新的副作用 (例如加上调试输出), "
      "会在整个代码库中激起层层涟漪般的改动. 添加和结合效应的这同一个困难也曾困扰着指称语义 "
      (Cites 7) ". 事实上, 单子是Moggi作为组织指称语义的一种方式引入的, 它继承了这个问题. "
      "解决这个问题的途径可以分为三种. 最流行的是单子变换器 " (Cites 22)
      ", 它在广泛使用的单子变换器库 (MTL) 中得到了实现. 它们基于Moggi最初的"
      (Q "带洞的单子") "的想法, 并在此之上加入了把单子操作穿过变换器栈的提升. "
      "第二种途径通过一个相当复杂的余积 " (Cites 24)
      " 来结合单子, 对它的简化导致了自由单子, 后者因Data types à la carte " (Cites 30)
      " 而流行起来. 第三种途径恰好在单子变换器之前提出, 它把效应看作一种交互, "
      "并引入了副作用请求处理器 " (Cites 7)
      ". 效应处理器的这个想法推广了异常处理器, 它被 " (Cites 4 26)
      " 拾起, 并发展成了语言Eff. 在Haskell中, 它被实现为可扩展效应 " (Cites 21)
      " 以及 " (Cites 17) ".")
   (P "我们在" (Ref "derivation") "中给出一个统一的观点: 通过逐步抽象带效应的计算的直接的项表示, "
      "我们推导出自由单子和可扩展效应. 可扩展效应作为自由单子和开放并这两个想法的结合而浮现出来. "
      "这个统一的理性重构不仅富有教益, 它还指向了" (Ref "freer-monads")
      "中的进一步推广: 更自由单子, 它甚至摆脱了" :Functor
      "约束. 更自由 (或者为了强调, 写作free-er) 单子是一种代数数据类型, "
      "它按其构造本身就是一个单子, 正如列表按构造就是一个幺半群.")
   (P "除了在智识上令人满意之外, 更自由单子在内存上也更经济, 它避免了在每次bind操作时重建请求数据结构. "
      "最主要的是, 通过暴露延续, 更自由单子使得用别的方式来表示延续变得更容易, "
      "即表示成一个类型对齐序列数据结构 " (Cites 31) ", 这在算法上改进了性能. "
      (Ref "final-result") "描述了改进后的可扩展效应库, " (Ref "evaluation")
      "则在若干基准测试上展示它相比MTL和其他效应处理器库更好的性能.")
   (P "因此, 我们的贡献是" (Em "理性地推导出") -- "讲述一个令人信服的故事"
      -- "更自由单子, 它支持效应的轻松添加, 复合以及减除 (也就是封装). "
      "它是迄今为止最高效, 表达能力最强的可扩展单子. 我们在三个应用上展示了它的表达能力, "
      "这些应用以前被认为对于可扩展效应乃至一般的单子来说是困难的. "
      (Ref "nondet") "展示了带承诺选择的非确定性 (LogicT单子) 的异常直接的实现. "
      (Ref "io-exceptions") "给出了在" :IO
      "以外的单子中捕获IO错误的出人意料地简单的实现. IO异常终于在与其他效应 (特别是" :State
      ") 的关系上, 表现得和非IO异常一模一样了. 最后, " (Ref "regions")
      "是效应封装的终极展示: 单子式区域, 它重新实现并简化了 " (Cites 19) " 中基于变换器的库.")
   (P (Ref "related") "描述了相关工作. 完整代码可在"
      (Url "http://okmij.org/ftp/Haskell/extensible/Eff1.hs") "获得.")
   (H2. "推导更自由单子" #:id "derivation")
   (P "在本章中, 我们通过逐步去除效应的项表示中的样板代码, 推导出更自由的和可扩展的单子. "
      "其结果无论多么优雅, 性能都很差, 这将在" (Ref "final-result") "中得到改进.")
   (H3. (tt "Reader") "效应" #:id "reader")
   (P "我们从最简单的副作用开始: 动态绑定, 用MTL的术语来说就是" :Reader ". "
      :Reader "计算依赖于由环境, 也就是由它们的上下文提供的一个值. 副作用可以理解为 "
      (Cites 7) " 表达式与其上下文的交互. 可能的请求可以被指定为一个数据类型, 在我们的情形下是"
      "{原注: 名字" :It "的选择很快就会变得清楚.}"
      (CodeB "data It i a = Pure a
            | Get (i -> It i a)"))
   (P "这种对可能操作的代数建模在Haskell中由Hughes " (Cites 14)
      " 首创, 如今在Haskell中被称为" (Q "operational") " " (Cites 1) ". Hinze " (Cites 13)
      " 清晰地展示了这一技术, 用它推导出了回溯单子变换器. (我们也会在" (Ref "nondet")
      "中处理非确定性.) 表达式" (Code "Pure e") "标记不发出任何请求, 默默地朝着类型为"
      (Code "a") "的值努力的计算" (Code "e") ". 请求" (Code "Get k") "向上下文索要类型为"
      (Code "i") "的(当前动态绑定的)值. 接收到值" (Code "i") "之后, 计算"
      (Code "k i :: It i a") "继续进行, 也许会向上下文索要更多的值. 因此可以把" :Get
      "的参数" (Code "k") "称为一个延续.")
   (P "最简单的索要计算是"
      (CodeB "ask :: It i i
ask = Get Pure")
      "它立即返回接收到的值. 更大的计算借助单子的bind " (Code "(>>=)")
      " 构造出来: " :It_i "是一个单子."
      (CodeB "instance Monad (It i) where
  -- return :: a -> It i a
  return = Pure

  -- (>>=) :: It i a -> (a -> It i b) -> It i b
  Pure x  >>= k = k x
  Get k'  >>= k = Get (k' >>> k)"))
   (P "bind定义中的最后一个子句是说: 一个等待输入, 然后以" (Code "k'") "继续, 再在那之后以"
      (Code "k") "继续的计算" -- "就是一个在等待之后以" (Code "k'") "和" (Code "k")
      "的复合继续的计算. 运算" (Code "(>>>)") ", 即Kleisli复合, 是带效应的函数的复合:"
      (CodeB "(>>>) :: Monad m => (a -> m b) -> (b -> m c) -> (a -> m c)
f >>> g = (>>= g) . f"))
   (P "下面是两个更大的" :Reader "计算的例子"
      (CodeB "addGet :: Int -> It Int Int
addGet x = ask >>= \\i -> return (i+x)

addN :: Int -> It Int Int
addN n = foldl (>>>) return (replicate n addGet) 0")
      "后者索要" (Code "n") "个数并返回它们的和.")
   (P "计算" :addGet "和" :addN "向上下文发出请求. 我们需要定义如何回复, 也就是如何"
      (Q "运行") "这些计算. 下面的解释器在每次请求时都给出同一个值" (Code "i") ": "
      :It_i_a "确实被解释为了" :Reader "单子."
      (CodeB "runReader :: i -> It i a -> a
runReader _ (Pure v) = v
runReader x (Get k)  = runReader x (k x)"))
   (P "与MTL的" :Reader "不同, " :It_i_a "可以有不同的处理方式: 每个请求得到一个新的值, "
      "就好像是从一个输入流中读出的一样:"
      (CodeB "feedAll :: [i] -> It i a -> a
feedAll _ (Pure v) = v
feedAll []     _       = error \"end of stream\"
feedAll (h:t) (Get k)  = feedAll t (k h)")
      "在这种解释下, " :It_i_a "被称为一个iteratee, 而" :feedAll "被称为一个enumerator "
      (Cites 18) ".")
   (H3. (tt "Reader") "/" (tt "Writer") "效应" #:id "reader-writer")
   (P "让我们再添加一个效应: 不是向上下文索要一个值, 而是告诉上下文一个值. 这就是" :Writer
      ", 或者说追踪效应."
      (CodeB "data IT i o a = Pure a
              | Get (i -> IT i o a)
              | Put o (() -> IT i o a)")
      "请求" (Code "Put o k") "把值" (Code "o") "告诉上下文. 在上下文以" (Code "()")
      " 确认之后{原注: 在Haskell中, 这个" (Code "()")
      "确认并不是必需的, 但它更契合我们的故事.}, 计算以" (Code "k ()")
      "继续. 扩展后的" :IT_i_o "同样是一个单子:"
      (CodeB "instance Monad (IT i o) where
  return = Pure
  Pure x    >>= k = k x
  Get k'    >>= k = Get (k' >>> k)
  Put x k'  >>= k = Put x (k' >>> k)")
      "同样, 一个告诉上下文后以" (Code "k'") "继续, 再以" (Code "k") "继续的计算, 实际上是以"
      (Code "k' >>> k") "继续.")
   (P "在MTL的" :Writer "单子中, 被告知的值必须具有" :Monoid "类型. 我们的" :IT_i_o
      "没有这样的约束. 如果我们编写一个类似" :Writer "的" :IT
      "解释器, 把被告知的值累积在一个幺半群中, 那么它就会带有" (Code "Monoid o") "约束:"
      (CodeB "runRdWriter :: Monoid o => i -> IT i o a -> (a,o)
runRdWriter i m = loop mempty m
 where
  loop acc (Pure x)   = (x,acc)
  loop acc (Get k)    = loop acc (k i)
  loop acc (Put o k)  = loop (acc `mappend` o) (k ())")
      "解释" :IT_i_o_a "请求还有其他方式, 例如保留最后被告知的值, 或者把被告知的值写到stderr. "
      "还有一种解释器, 它解释" (Code "IT s s") "计算, 把被告知的值当作下次被索要时要给出的值, 从而把"
      (Code "IT s s") "当作一个" :State "计算.")
   (P :IT_i_o "计算是" :It_i "的扩展. 可惜, 数据类型是不可扩展的. 因此, 我们不得不更改数据类型的名字, "
      "从而修改" :addGet "和" :addN "(的签名), 尽管它们的代码并不关心新的writer效应, 本质上也保持不变.")
   (H3. "自由单子" #:id "free-monad")
   (P "像" :It_i_a "和" :IT_i_o_a "这样描述带效应的计算的数据类型遵循一个共同的模式: "
      "它是一个递归数据类型, 有一个表示没有任何请求的" :Pure
      "变体, 还有若干表示请求的变体, 它们通常包含接收回复的延续 (不期待任何回复的异常除外). "
      "数据类型的递归出现总是作为延续的返回类型, 也就是说处于协变位置. "
      "这种由纯的部分和带效应的部分以及协变的递归出现构成的模式可以被刻画为"
      (CodeB "data Free f a = Pure a
                | Impure (f (Free f a))")
      "其中" (Code "f") "是一个(范畴论意义上的)函子, 也就是说, 在" (Code "f a") "中, 类型"
      (Code "a") "协变地出现. 后一句话的意思是: 如果我们能把类型为" (Code "a")
      "的值转换成某个类型为" (Code "b") "的其他值, 那么我们也能把" (Code "f a") "变成"
      (Code "f b") ". " :Functor "类型类字面上刻画了这一含义:"
      (CodeB "class Functor f where
  fmap :: (a -> b) -> (f a -> f b)")
      (Code "f") "的具体实例定义了请求和回复的类型, 也就是某个特定的带效应的计算的效应签名. "
      "把诸如" :It_i "这样的递归数据类型拆分成一个非递归的" (Q "结构成分")
      "和递归地打结的" (Code "Free f a") ", 是由 " (Cites 28)
      " 首创的 (该文也把可扩展的带效应的解释器用作了例子之一).")
   (P :It_i "和" :IT_i_o "的单子实例看起来也非常相像. 为每个新效应以及每种效应组合一直写这样的实例, "
      "实在令人遗憾. 数据类型" :Free_f "让我们能够刻画这个共同的模式:"
      (CodeB "instance Functor f => Monad (Free f) where
  return = Pure
  Pure a    >>= k = k a
  Impure f  >>= k = Impure (fmap (>>= k) f)")
      "因此, 对于一个函子" (Code "f") ", " :Free_f "是一个单子" -- "自由单子. 新的效应会有新的效应签名"
      (Code "f") ", 但" (Code "Monad (Free f)") "这单独一个实例就适用于它们全体, 无需进一步改写.")
   (P "作为一个例子, 先前的" :IT_i_o "计算现在可以被指定为"
      (CodeB "data ReaderWriter i o x = Get (i -> x) | Put o (() -> x)
instance Functor (ReaderWriter i o) where ...
type IT i o a = Free (ReaderWriter i o) a"))
   (P "自由单子中的" (Q "自由") "一词指的是范畴论中对一个遗忘操作构造其左伴随 " (Cites 2)
      ". 用大白话说, 如果我们取一个单子, 比如说" (Code "State s") ", 连同它的" :return
      ", bind, " :fmap ", " (Code "put") "和" (Code "get") "操作, 然后忘掉前两个, 我们可以把这个单子恢复为"
      (Code "Free (State s)") ", 配上假肢般的" :return "和bind. 简而言之, 我们免费得到了"
      :Monad "实例.")
   (P "一般而言, 单子不能复合: 如果" (Code "M1 a") "和" (Code "M2 a") "是单子, "
      (Code "M1 (M2 a)") "一般不是. 然而, 自由单子是一种特殊形式的单子, 它们是经由函子定义的. "
      "而函子是可以复合的. 在再进行一次推广之后, 我们将会利用这一事实.")
   (H3. "更自由单子" #:id "freer-monads")
   (P "让我们更仔细地看一看" :Free_f "的" :Monad "实例. 那里" :fmap
      "的目的是扩展嵌入在" (Code "(f (Free f a))") "中某处的延续, 方法是把它与新的"
      (Code "k") (Code "(>>>)") "-复合起来. 对于任何请求签名, 运算" :fmap
      "都让我们能够泛型地修改嵌入其中的延续.")
   (P "既然延续参数被如此统一地处理, 那么把它从请求签名中拿出来, 直接放进固定的请求数据结构中, 作为"
      :Impure "的第二个参数, 就是合理的:"
      (CodeB "data FFree f a where
  Pure   :: a -> FFree f a
  Impure :: f x -> (x -> FFree f a) -> FFree f a")
      "请求签名剩下的部分" (Code "f x") "说明了回复的类型" (Code "x")
      ", 回复将被送入延续. 不同的请求有各自的回复类型, 因此" (Code "x")
      "是存在量化的. 于是我们的" :ReaderWriter "效应得到如下签名:"
      (CodeB "data FReaderWriter i o x where
  Get :: FReaderWriter i o i
  Put :: o -> FReaderWriter i o ()")
      "它是一个GADT: " (Code "FReaderWriter i o x") "中的类型变量" (Code "x")
      "根据请求的类型而被实例化. 对于" :Get ", 回复类型是" (Code "i") "; 对于" :Put
      ", 回复类型是unit. 现在" :IT_i_o_a "是"
      (CodeB "type IT i o a = FFree (FReaderWriter i o) a"))
   (P :FFree_f "的单子实例不再需要" (Code "f") "上的" :Functor "约束或任何其他约束:"
      (CodeB "instance Monad (FFree f) where
  ...
  Impure fx k' >>= k = Impure fx (k' >>> k)"))
   (P "与" :Free "相比, " :FFree_f "更令人满意, 因为它抽象了更多的累积延续的共同模式. "
      "它更一般, 不对" (Code "f") "施加任何约束" -- "它" (Q "更自由") ". 继续"
      (Ref "free-monad") "末尾" (Code "State s") "的例子, 现在我们不仅可以忘掉" :return
      "和bind, 还可以忘掉" :fmap "操作, 仍然能通过" (Code "FFree (State s)")
      "构造恢复出状态单子. 我们根本不必再费心定义基本的单子和函子操作了: 我们现在不仅免费得到了"
      :Monad "实例, 还免费得到了" :Functor "和" (Code "Applicative") "实例.")
   (P "更自由单子在内存(以及运行时间)方面也更经济, 因为现在可以直接访问延续, 而不必经由" :fmap
      ", 后者不得不重建被映射的数据结构. " :FFree "的显式延续也使得改变它的表示更加容易, 我们将在"
      (Ref "final-result") "中这样做.")
   (P "Marcelo Fiore在私下交流中提出, 上述" :FFree
      "构造就是左Kan扩张. 为了突出这一点, 我们给出" :FFree "的另一个推导. 回忆一下, 如果"
      (Code "f :: * -> *") "是一个函子, 那么只要我们能把" (Code "x") "值映射成" (Code "a")
      "值, 我们就能把" (Code "f x") "转换成" (Code "f a") ". 如果" (Code "g :: * -> *")
      "不是函子, 这样的转换就是不可能的. 然而我们可以" (Q "作弊") ": 尽管我们无法真正地把"
      (Code "h :: x -> a") (Code "fmap") "到" (Code "g x") "上, 我们可以把它的两个操作数作为一个序对保留下来, "
      "并假定映射已经执行了一样:"
      (CodeB "data Lan (g :: * -> *) a where
  FMap :: (x -> a) -> g x -> Lan g a")
      "对" (Code "Lan g a") "的任何进一步的映射都会更新原有的映射, 而让" (Code "g x")
      "保持原样. 也就是说, " :Lan_g "现在是一个" (Q "形式") "函子:"
      (CodeB "instance Functor (Lan g) where
  fmap h (FMap h' gx) = FMap (h . h') gx")
      "这个" :Lan "构造就是左Kan扩张. 可以把它看作一个自由的Haskell " :Functor
      -- "按构造就是" :Functor -- "正如列表是一个自由幺半群.")
   (P "让我们看看" (Code "Free (Lan g)") "是什么: 在" (Code "Free.Impure") "的类型"
      (Code "(f (Free f a)) -> Free f a") "中把" (Code "f") "替换为" :Lan_g ", 就得到"
      (CodeB "exists x. (x -> (Free (Lan g) a)) -> g x -> Free (Lan g) a")
      "这正是" (Code "FFree.Impure") "的类型. 因此"
      (CodeB "type FFree g = Free (Lan g)")
      "{译注: 原文此处写作" (Code "FFRee") ", 应为笔误.} "
      "顺便一提, 我们将在" (Ref "final-result") "中使用的类型对齐序列, 本质上就是更自由的"
      (Code "Applicative") ".")
   (P "类比" (Q "自由函子") " " :Lan_g ", 我们也可以定义一个" (Q "自由双函子")
      (CodeB "data BiFree p a b where
  Bimap :: (a -> b) -> (c -> d) -> p a c -> BiFree p b d")
      "它是 " (Cites '(16 "§6.3")) " 中所用的双函子的推广.")
   (P "还剩下最后一步推广, 以兑现所承诺的可扩展性.")
   (H3. "从自由(更自由)单子到可扩展效应" #:id "extensible")
   (P "我们在" (Ref "free-monad") "中暗示过, 由函子构建的自由单子的形式适于复合, 因为函子是可以复合的. "
      "本节在更自由单子上展示这种可复合性, 更自由单子是围绕左Kan扩张构建的, 而左Kan扩张按构造就是函子. "
      "可复合性有两个方面: 可扩展的单子类型和模块化的解释器. 后者受到的关注较少: 例如, Data types à la carte "
      (Cites 30) " 提供了前者, 但没有提供后者.")
   (P "如果我们能够添加一个新的效应, 而不必触碰甚至重新编译旧代码, 那么这个单子类型就是可扩展的. "
      :Free_f "或" :FFree_f "让我们能做到这一点: 单子类型以请求签名" (Code "f")
      "为索引. 把这个签名指定为一个普通的数据类型, 例如" (Ref "free-monad") "中的" :ReaderWriter
      "或" (Ref "freer-monads") "中的GADT " :FReaderWriter
      ", 这并不是可扩展的: 普通的变体数据类型是一个封闭并, 变体的数目是固定的. "
      "开放并的构造相对容易, 本质上就是嵌套最简单的并, 即" :Either
      "数据类型. 单子变换器的论文 " (Cites 22) " 已经给出了这样的实现; Swierstra " (Cites 30)
      " 使用的本质上也是同样的东西.")
   (P "我们将使用一种改进了以往实现 (包括 " (Cites 21) " 中的实现) 的开放并. 它提供(抽象)类型"
      (Code "Union (r :: [* -> *]) x") ", 其中第一个参数" (Code "r")
      "是一个类型层面的效应标签列表, 稍后描述. 第二个参数是响应类型, 它取决于特定的请求. 参数"
      (Code "r") "列出了一个计算中可能出现的所有效应; 一个具体的" (Code "Union r x")
      "值包含" (Code "r") "中所列出的请求之一.")
   (P "对可扩展性来说至关重要的是, 能够谈论一个效应, 而无需列出所有其他效应. "
      "为了这种效应多态, 我们的实现提供了一个类型类"
      (CodeB "class Member t r where
  inj :: t v -> Union r v
  prj :: Union r v -> Maybe (t v)")
      "它断言标签" (Code "t") "出现在列表" (Code "r")
      "中. 如果一个效应是并的一部分, 它的请求就可以被注入和投影. 我们还提供另一个函数, 它不见于 "
      (Cites 22 30) ", 用于从并中" (Q "正交投影") ","
      (CodeB "decomp :: Union (t ': r) v -> Either (Union r v) (t v)")
      "它得到的要么是一个标签为" (Code "t") "的请求, 要么是一个更小的, 不含" (Code "t")
      "的并. 效应封装需要这个函数. 早先的可扩展效应库 " (Cites 21)
      " 提供了一个类似的开放并, 它是用重叠实例和" :Typeable "实现的. 特别是后者招致了大量抱怨. "
      "对于一个旨在鼓励使用许多自定义效应的库来说, 派生" :Typeable
      "确实是一个额外的步骤. 对于单子式区域这样的应用, " :Typeable "曾是相当大的障碍, 我们将在"
      (Ref "regions") "中讨论这一点. 当前的实现既不使用重叠实例, 也不使用" :Typeable
      ". 它也不再提供已经不需要的" :Functor "实例.")
   (P "因此, 可扩展的更自由单子, 也就是可扩展效应的单子, 就是带有开放并的" :FFree ":"
      (CodeB "data FEFree r a where
  Pure   :: a -> FEFree r a
  Impure :: Union r x -> (x -> FEFree r a) -> FEFree r a"))
   (P "一个请求标签定义了一个特定的效应及其请求. 例如, " :Reader "和" :Writer "效应有如下标签:"
      (CodeB "data Reader i x where
  Get :: Reader i i
data Writer o x where
  Put :: o -> Writer o ()")
      "非形式地说, 我们把整体式的" :FReaderWriter
      "请求签名拆分成了它的各个组成部分 (它们将在开放并中被结合起来). 最简单的" :Reader "计算, 即"
      (Ref "reader") "中的" :ask ", 现在可以写成"
      (CodeB "ask :: Member (Reader i) r => Eff r i
ask = Impure (inj Get) return")
      "这个签名表明, " :ask "是一个包含" (Code "Reader i") "效应的" (Code "Eff r i")
      "计算, 但没有说可能还存在哪些其他效应. 与" (Ref "reader") "中旧的" :ask "不同, 新的"
      :ask "可以" (Em "原封不动地") "用在带有其他效应的程序中, 无需对代码或签名作任何调整. "
      "因此, 新的" :ask "是可扩展的.")
   (P "让诸如" (Ref "reader-writer") "中的" :runRdWriter
      "这样的解释器变得模块化同样重要, 而这在过去并不总能做到. 我们在" (Ref "final-result")
      "中描述它们.")
   (H3. "自由(更自由)单子的性能问题" #:id "performance-problem")
   (P "自由(以及更自由)单子当然优雅而富有洞见, 但性能很差. 让我们再看一看" :FFree_f "的单子实例"
      (CodeB "instance Monad (FFree f) where
  ...
  Impure fx k' >>= k = Impure fx (k' >>> k)")
      "bind操作遍历它的左参数, 却只是把右参数传来传去. 因此, 左结合的bind的性能, "
      "就像左结合的列表拼接的性能一样, 会很差" -- "在算法上很差. 例如, 无论用" :It_i
      "单子还是用" (Code "FEFree [Reader i]") "单子来实现, " (Code "addN n") "的运行时间都是"
      (Code "n") "的平方. 这是因为" :addN "恰好把" :addGet "向左结合起来. 例如, "
      (Code "addN 3") "求值为"
      (CodeB "(((return >>> addGet) >>> addGet) >>> addGet) 0")
      "它经过3个求值步骤得到"
      (CodeB "((Impure (inj Get) return . (+0)) >>= addGet) >>= addGet")
      "然后bind的两次求值产生最终的请求"
      (CodeB "Impure (inj Get) ((return . (+0) >>> addGet x) >>> addGet)")
      "延续, 也就是" :Impure "的第二个参数, 就是我们开始时的" :addGet
      "链, 只是短了一节. 处理来自上下文的回复, 又将花费与链长成线性的时间. 总的来说, 处理"
      $n "个请求需要" (app $O (^ $n $2)) "的时间. 关于这个性能问题的更多阐释和讨论, 以及一般的解决方案"
      -- "把延续表示为一个高效的数据结构, 即一个类型对齐序列" -- "请读者参阅 " (Cites 31) ".")
   (H2. "最终结果: 更自由, 更好的可扩展" (tt "Eff") "单子" #:id "final-result")
   (P "本章描述我们当前的, 改进后的高效的可扩展效应库. 得益于更自由单子和新的开放并, "
      "与两年前给出的版本 " (Cites 21)
      " 相比, 定义一个新的效应并为它编写处理器变得更容易了. 不再需要任何" :Functor "和"
      :Typeable "实例. 性能也在算法上得到了改进; 见" (Ref "improved-performance") ". 在"
      (Ref "showcase") "中展示这个库之前, 我们先描述最后一项关键改进: 把延续表示为一个高效的数据结构.")
   (H3. "作为数据结构的复合延续" #:id "continuation-data")
   (P "新库基于" (Ref "extensible") "中推导出的" :FEFree "单子 (为便于参考, 在此重复一遍):"
      (CodeB "data FEFree r a where
  Pure   :: a -> FEFree r a
  Impure :: Union r x -> (x -> FEFree r a) -> FEFree r a")
      "只在最后一个方面有所不同: 既然请求延续" (Code "x -> FEFree r a")
      "已经暴露出来, 它就可以用函数以外的方式来表示. 寻找新表示的动机来自于观察" (Code "FEFree f")
      "的单子实例"
      (CodeB "instance Monad (FFree f) where
  ...
  Impure fx k' >>= k = Impure fx (k' >>> k)")
      "它用新的片段" (Code "k") "扩展请求延续" (Code "k'") ". " (Cites 31)
      " 的教训是: 把用越来越多的片段扩展延续的这个" (Em "概念上的")
      "序列, 表示为一个具体的序列. 它会包含所有应当被函数式地复合起来的片段"
      -- "而不真正地复合它们! 我们很快就会看到, 复合并不是真正需要的: "
      "它只是累积延续片段的一种方式, 而且还不是一种高效的方式. "
      "(寻找延续的新表示的另一个动机, 是" (Ref "performance-problem") "中描述的自由(更自由)单子的性能问题.)")
   (P "我们把改进后的" (Code "FEFree r") "单子称为" :Eff_r ", 其中" (Code "r") "与"
      (Ref "extensible") "中一样, 是效应标签的列表. 请求延续"
      -- "它接收回复" (Code "x") "并朝着最终的回答" (Code "a") "努力" -- "于是具有类型"
      (Code "x -> Eff r a") ". 我们为这样的带效应的函数, 也就是把" (Code "a") "映射到" (Code "b")
      "并且还执行由" (Code "r") "表示的效应的函数, 定义方便的类型缩写."
      (CodeB "type Arr r a b = a -> Eff r b"))
   (P "单子bind的任务是累积请求延续, 方法是把它与越来越多的" :Arr "片段" (Code "(>>>)")
      "-复合起来. 我们并不真正进行复合, 而是假定它已经执行了, 只是把被复合的各个部分累积在一个数据结构中. "
      "左Kan扩张用的也是同样的" (Q "假装运算已经执行") "的诀窍. 这个数据结构必须是异构的, 实际上是类型对齐的 "
      (Cites 31) ": 被复合的那些" :Arr "具有不同的" (Code "a") "和" (Code "b")
      "类型, 而且一个函数的结果类型必须与下一个函数的参数类型相匹配. 类型对齐序列按构造就强制了这一不变式. "
      "我们选择了序列" :FTCQueue ", 其接口如下"
      (CodeB "type FTCQueue (m :: * -> *) a b
tsingleton :: (a -> m b) -> FTCQueue m a b
(|>) :: FTCQueue m a x -> (x -> m b) -> FTCQueue m a b
(><) :: FTCQueue m a x -> FTCQueue m x b -> FTCQueue m a b

data ViewL m a b where
  TOne :: (a -> m b) -> ViewL m a b
  (:|) :: (a -> m x) -> (FTCQueue m x b) -> ViewL m a b
tviewl :: FTCQueue m a b -> ViewL m a b")
      (Code "FTCQueue m a b") "表示一个或多个具有一般形状" (Code "a -> m b")
      "的函数的复合. 运算" :tsingleton "构造一个单元素序列, " (Code "(|>)")
      "在右端添加一个新元素, " (Code "(><)") "拼接两个序列; " :tviewl
      "从左端移除元素. 所有操作都具有常数或平均常数的运行时间. 我们的" :FTCQueue
      "可以看作一个更一般的快速类型对齐队列" (Code "FastTCQueue")
      "的极简版本: 见 " (Cites 31) " 以及Hackage上的type-aligned. 于是, 函数 (延续片段) "
      (Code "a -> Eff r t1") ", " (Code "t1 -> Eff r t2") ", ..., " (Code "tn -> Eff r b")
      "的复合被表示为"
      (CodeB "type Arrs r a b = FTCQueue (Eff r) a b")
      "而" :Eff_r "单子具有如下形式"
      (CodeB "data Eff r a where
  Pure   :: a -> Eff r a
  Impure :: Union r x -> Arrs r x a -> Eff r a"))
   (P "函数的复合本身就是一个函数; 同样, " :Arrs "同构于单个的" :Arr " (即"
      (Code "a -> Eff r b") "). 在一个方向上,"
      (CodeB "singleK :: Arr r a b -> Arrs r a b
singleK = tsingleton")
      "转换构建只含一个元素的序列. 在另一个方向上,"
      (CodeB "qApp :: Arrs r b w -> b -> Eff r w
qApp q x = case tviewl q of
  TOne k   -> k x
  k :| t   -> bind' (k x) t
 where bind' :: Eff r a -> Arrs r a b -> Eff r b
       bind' (Pure y) k     = qApp k y
       bind' (Impure u q) k = Impure u (q >< k)")
      :qApp "操作把参数" (Code "x") "应用于由序列" :Arrs "所表示的函数复合. 准确地说, 它把"
      (Code "x") "应用于序列的头部" (Code "k") ", 并把尾部" (Code "t") " (如果有的话) 原样"
      (Q "缝进") "去. 这就是延续的新表示的性能优势. " :bind^ "操作与单子bind " (Code "(>>=)")
      " 相似, 但延续被表示为序列" :Arrs ", 而不是函数" (Code "a -> Eff r b") ". 如果应用"
      (Code "k x") "在常数时间内运行, 那么整个" (Code "qApp q x") "平均花费常数时间.")
   (P "最后, 在" :Eff_r "的单子实例中"
      (CodeB "instance Monad (Eff r) where
  return = Pure
  Pure x     >>= k = k x
  Impure u q >>= k = Impure u (q |> k)")
      "bind操作通过追加另一个片段" (Code "k") "来增长延续序列" (Code "Arrs r x a")
      ", 这花费常数时间.")
   (H3. "库的展示: 定义和解释效应" #:id "showcase")
   (P "现在我们来展示可扩展效应库: 用" :Eff "单子编写和复合带效应的计算. 我们重做" (Ref "reader")
      "和" (Ref "reader-writer") "中的reader和writer例子, 以表明现在添加writer不必改动先前的代码.")
   (P "定义一个效应, 首先要列出它的请求以及相应的回复类型. 对于" (Code "Reader i")
      "效应, 请求只是索要一个类型为" (Code "i") "的回复."
      (CodeB "data Reader i x where
  Get :: Reader i i")
      "因此, 返回所接收到的回复的最简单的客户是"
      (CodeB "ask :: Member (Reader i) r => Eff r i
ask = Impure (inj Get) (tsingleton Pure)")
      "回忆一下, " :tsingleton "创建单元素序列. 下面的库函数让发送请求变得更加容易:"
      (CodeB "send :: Member t r => t v -> Eff r v
send t = Impure (inj t) (tsingleton Pure)"))
   (P (Ref "reader") "中其他的" :Reader "计算" :addGet "和" :addN "是用" :ask
      "和单子操作来表达的; 因此它们的代码不变. 为便于参考, 把它们列在这里:"
      (CodeB "addGet :: Member (Reader Int) r => Int -> Eff r Int
addGet x = ask >>= \\i -> return (i+x)

addN :: Member (Reader Int) r => Int -> Eff r Int
addN n = foldl (>>>) return (replicate n addGet) 0")
      "然而它们的类型变得更一般了: " (Code "addN n") "具有" :Reader
      "效应, 并且可以用在执行其他效应的计算中.")
   (P :Reader "请求的解释器现在必须记住, 可能还有其他请求类型, 要由其他解释器来处理. 下面是"
      (Ref "reader") "中" :runReader "的新版本:"
      (CodeB "runReader :: i -> Eff (Reader i ': r) a -> Eff r a
runReader i m = loop m where
  loop (Pure x) = return x
  loop (Impure u q) = case decomp u of
    Right Get -> loop $ qApp q i
    Left  u   -> Impure u (tsingleton (qComp q loop))")
      "类型签名表明, " (Code "runReader i") "接收带有" (Code "Reader i") "效应的" :Eff
      "计算, 并返回不带该效应的" :Eff "计算. 于是" (Code "Reader i")
      "效应就被处理了, 或者说被封装了. 代码确实回复了" :Get "请求"
      -- "而把其他请求留给其他解释器, 见" (Code "Left u")
      "的情形. 在那个其他解释器回复之后, 程序恢复执行, 并且可能发出更多的" :Get
      "请求. 这就是为什么我们要用函数" :qComp "把reader解释器" (Code "loop") "追加到回复延续"
      (Code "q") "上:"
      (CodeB "qComp :: Arrs r a b -> (Eff r b -> Eff r' c) -> Arr r' a c
qComp g h = h . qApp g")
      "结果延续具有不同的效应标签列表" (Code "r'") ", 因为有些效应将由解释器" (Code "h") "处理.")
   (P "公共的请求处理代码被提取到下面这个由库提供的函数中:"
      (CodeB "handle_relay :: (a -> Eff r w) ->
                (forall v. t v -> Arr r v w -> Eff r w) ->
                Eff (t ': r) a -> Eff r w
handle_relay ret _ (Pure x) = ret x
handle_relay ret h (Impure u q) = case decomp u of
  Right x -> h x k
  Left  u -> Impure u (tsingleton k)
 where k = qComp q (handle_relay ret h)")
      :handle_relay "的前两个参数就像" :return "和bind. 因此reader解释器可以简单地写成"
      (CodeB "runReader i = handle_relay return (\\Get k -> k i)"))
   (P :handle_relay "签名的最后一部分, " (Code "Eff (t ': r) a -> Eff r w")
      ", 表明被处理的效应的标签" (Code "t") "必须位于效应标签列表" (Code "r")
      "的顶部. 诸如上面的" :addN "或下面的" :rdwr "这样的带效应的函数把" (Code "r")
      "真正地当作一个效应标签的集合, 没有特定的顺序, 而处理器则强加了顺序. 这一事实在"
      (Ref "extensible") "中" :Union "的接口里就已经可以看出: 在" :inj "和" :prj
      "的签名中, 效应由类型变量" (Code "r") "表示, 带有一个" :Member "约束. 另一方面, "
      :decomp "则把效应的集合具体地当作一个列表, 被投影的效应" (Code "t")
      "位于其头部. 就我们目前的经验而言, 处理器强加顺序这一点还没有造成问题. "
      "但它在理论上不令人满意. 尽管我们可以通过摆弄" (Code "Constraint")
      "类型来避免它, 但所需的类型注解使得结果不实用. 遗憾的是, 在Haskell中似乎没有任何方便的方式, "
      "能够通过提交相应的字典来消解一个类型类约束. (隐式参数确实非常接近了.)")
   (P "为了在所有效应都已被相应的解释器处理之后运行" :Eff "计算, 库提供了"
      (CodeB "run :: Eff '[] a -> a
run (Pure x) = x")
      :Impure "的情形是不可达的, 因为" (Code "Union '[] a") "没有(非底)值. 于是我们这样运行"
      (Code "addGet 1") ":"
      (CodeB "run . runReader 10 $ addGet 1"))
   (P "让我们添加writer效应, 即告诉上下文一个类型为" (Code "o") "的值:"
      (CodeB "data Writer o x where
  Put :: o -> Writer o ()

tell :: Member (Writer o) r => o -> Eff r ()
tell o = send $ Put o")
      :tell "的类型使它能够在任何带有" (Code "Writer o") "效应的带效应的计算中被结合使用. "
      "下面是一个结合了reader和writer的计算样例"
      (CodeB "-- rdwr :: (Member (Reader Int) r, Member (Writer String) r)
--      => Eff r Int
rdwr = do{ tell \"begin\"; r &lt;- addN 10; tell \"end\"; return r }")
      "它推断出的类型显示在注释中. 由于" :addN "的类型在" (Code "r") "上是多态的, 我们可以把"
      :addN "原样用在带有更多效应的计算中 (" :tell "也是如此).")
   (P "在" (Ref "reader-writer") "中, " :Reader "-" :Writer "计算的解释器是整体式的" :runRdWriter
      ", 它处理两种类型的请求. 现在我们可以只解释" :Writer "请求"
      (CodeB "runWriter :: Eff (Writer o ': r) a -> Eff r (a,[o])
runWriter =
  handle_relay (\\x -> return (x,[]))
    (\\(Put o) k -> k () >>= \\(x,l) -> return (x,o:l))")
      "并且把它与先前写好的" :runReader "字面意义上地复合起来. 于是reader-writer计算样例" :rdwr
      "这样运行"
      (CodeB "(run . runReader 10 . runWriter) rdwr")
      "由于reader效应和writer效应可交换, 解释器的顺序可以调换而不影响结果.")
   (P "人们还可以编写其他的reader和writer解释器, 例如把" :Reader "和" :Writer
      "请求放在一起处理; 最后被告知的值成为下一次" :Reader "请求时要给出的值. 这样我们就实现了"
      :State ", 方法是把它分解为读取的部分和修改的部分. 仅从推断出的类型, 就更容易看出计算的哪些部分修改了状态."
      (CodeB "runStateR :: Eff (Writer s ': Reader s ': r) w -> s -> Eff r (w,s)
runStateR m s = loop s m where
  loop :: s -> Eff (Writer s ': Reader s ': r) w -> Eff r (w,s)
  loop s (Pure x) = return (x,s)
  loop s (Impure u q) = case decomp u of
    Right (Put o) -> k o ()
    Left  u  -> case decomp u of
      Right Get -> k s s
      Left u    -> Impure u (tsingleton (k s))
   where k s = qComp q (loop s)"))
   (H3. "改进后的性能" #:id "improved-performance")
   (P "本节在改变请求延续的表示之后, 在" (Ref "performance-problem")
      "中有问题的例子上重新分析更自由单子的性能. 和以前一样, " (Code "addN 3") "求值为"
      (CodeB "(((return >>> addGet) >>> addGet) >>> addGet) 0")
      "然后求值为"
      (CodeB "((Impure (inj Get) [return . (+0)]) >>= addGet) >>= addGet")
      "bind的两次求值产生请求"
      (CodeB "Impure (inj Get) [return (+0), addGet, addGet]")
      "(为了清楚起见, 我们对类型对齐序列使用了列表记号). 到目前为止, 这个过程及其结果似乎与"
      (Ref "extensible") "中未经优化的单子的情形类似. 区别在于, " :Get
      "请求的延续现在被表示为一个高效的序列. 当一个" :runReader "解释器回复, 比如说回复值"
      (Code "v1") "时, 它执行下列操作, 最终产生一个新的请求. 为了强调, 我们把请求延续的尾部记作"
      (Code "t") " (在我们的例子中, " (Code "t") "是单元素序列" (Code "[addGet]") "):"
      (CodeB "qApp (return (+0) : addGet : t) v1
~> return v1 `bind'` (addGet : t)
~> addGet v1 `bind'` t
~> Impure (inj Get) (return (+v1) : t)")
      "上面的归约序列只处理了原请求的整个延续的两个头部元素. 尾部" (Code "t")
      "只是被传来传去, 甚至都没有被看一眼. 此外, 所有涉及" (Code "t") "的" :FTCQueue
      "操作, 例如拼接等等, 都是常数时间的. 因此, 上面的整个归约序列的运行时间与" (Code "t")
      "的长度无关. 于是整个" (Code "addN n") "计算的运行时间是" (Code "n")
      "的线性函数. 与先前的版本 (" (Ref "extensible") ") 相比, 我们得到了性能上的算法改进, 从平方降到了线性. "
      "性能的关键在于能够查看并移除累积起来的请求延续的初始片段. 如果延续被表示为函数的复合, 我们就无法"
      (Q "反复合") "它们" -- "但我们可以解构一个数据结构.")
   (H2. "性能评估" #:id "evaluation")
   (P "本章报告若干微基准测试, 用于评估可扩展效应 (EE) 相对于单子变换器库MTL, Kammar等人的"
      (Q "Handlers in action (HIA)") " " (Cites 17) " 以及 " (Cites 21) " 中给出的旧版EE的性能.")
   (P "基准测试代码用GHC 7.8.3以选项" (Code "-threaded -O -rtsopts")
      "编译. 我们在一台带有16GB内存的Intel Core i7 (2.8GHz) 笔记本电脑上运行基准测试. "
      "使用Criterion框架来报告运行时间.")
   (H3. "深单子栈基准测试" #:id "deep-stack")
   (P "首先, 我们运行了两个带有许多效应 (深单子栈) 的基准测试计算. 这些基准测试执行一个简单的有状态计算, "
      "在目标" :State "层之下或之上有许多" :Reader "层. 核心的" :State "计算如下:"
      (CodeB "benchS ns = foldM f 1 ns where
  f acc x | x `mod` 5 == 0 = do
              s &lt;- get
              put $! (s+1::Integer)
              return $! max acc x
  f acc x = return $! max acc x")
      "严格性注解是为了避免空间泄漏.")
   (P (Ref "fig-1") "展示了结果. 如果我们在" :State "之下添加额外的" :Reader "层 ("
      (Ref "fig-1") "上半部分), EE以常数时间运行, 而MTL版本花费的时间与层数成线性. "
      "我们的EE比HIA快约12%, 比旧EE快40%. 如果" :State "层位于单子栈的底部 ("
      (Ref "fig-1") "下半部分), HIA和EE版本的运行时间与层数成线性, 而MTL和旧EE则是平方的. 这些结果证实了"
      (Ref "performance-problem") "和" (Ref "improved-performance")
      "中的性能分析: 本文给出的EE库确实在算法上改进了相对于旧版本的性能"
      -- "对于深单子栈, 相对于MTL也是如此. 对于深的栈, MTL的开销确实可能很严重. "
      "我们还看到EE与HIA不相上下.")
   ((Figure #:id "fig-1")
    "MTL, HIA, 旧EE, EE和内联EE的运行时间 (秒). " $x "轴对应于目标" (tt "State")
    "层之" (Em "下") " (上) 或之" (Em "上") " (下) 的" (tt "Reader") "层数."
    (Div #:attr* '((style "text-align: center"))
         (plot #:title (Span (tt "State") "层位于顶部")
               #:xlabel (axis-layers "之下") #:ylabel time-label
               #:x '(-0.25 4.25 (0 1 2 3 4)) #:y '(0.65 2.15 (1 1.5 2))
               (Pts '(0 1 2 3 4) '(0.88 1.05 1.32 1.67 1.99))
               (Pts '(0 1 2 3 4) '(0.85 0.85 0.85 0.85 0.85))
               (Pts '(0 1 2 3 4) '(1.03 1.02 1.03 1.02 1.04))
               (Pts '(0 1 2 3 4) '(0.79 0.79 0.79 0.79 0.80))
               (Pts '(0 1 2 3 4) '(0.74 0.74 0.74 0.74 0.74)))
         (plot #:title (Span (tt "State") "层位于底部")
               #:xlabel (axis-layers "之上") #:ylabel time-label
               #:x '(-0.5 8.5 (0 2 4 6 8)) #:y '(0.6 3.15 (1 1.5 2 2.5 3))
               (Pts '(0 1 2 3 4 5 6) '(0.87 1.05 1.33 1.68 2.08 2.42 2.90))
               (Pts '(0 1 2 3 4 5 6 7 8) '(0.87 0.94 0.95 1.08 1.08 1.08 1.25 1.28 1.37))
               (Pts '(0 1 2 3 4 5 6) '(1.03 1.36 1.68 1.95 2.32 2.59 2.86))
               (Pts '(0 1 2 3 4 5 6 7 8) '(0.80 0.86 0.92 0.98 1.05 1.12 1.22 1.30 1.37))
               (Pts '(0 1 2 3 4 5 6 7 8) '(0.74 0.83 0.89 0.96 1.02 1.12 1.21 1.25 1.33)))))
   (H4. "单子栈深度与内存消耗" #:id "memory")
   (P "我们还通过获取内存剖析, 评估了这两个深单子栈基准测试的内存效率, 使用的是带有RTS选项"
      (Code "-N2 -prof -p -N2 -p -hm") "的GHC. " (Ref "fig-2") "展示了结果.")
   (P "在" :State "层之下添加" :Reader "层 (" (Ref "fig-2")
      "上半部分) 对效应库 (EE和HIA) 的内存消耗影响甚微. 内存使用确实随层数线性增长, "
      "但增长量如此之小, 以至于在图中很难看出来. 相比之下, MTL分配的内存量是层数的平方, "
      "并且与效应库相比相当大. 如果我们在" :State "层之上添加" :Reader "(" (Ref "fig-2")
      "下半部分), 效应库分配内存的线性增长就变得明显得多. MTL的内存使用同样是层数的平方. "
      "这些结果证实了我们对本文给出的EE库的内存效率的预期.")
   ((Figure #:id "fig-2")
    "MTL, HIA, 旧EE, EE和内联EE的总分配量, 以" $10^5 "字节为单位. " $x "轴对应于目标"
    (tt "State") "层之" (Em "下") " (上) 或之" (Em "上") " (下) 的" (tt "Reader") "层数."
    (Div #:attr* '((style "text-align: center"))
         (plot #:title (Span (tt "State") "层位于顶部")
               #:xlabel (axis-layers "之下") #:ylabel alloc-label
               #:x '(0.75 5.25 (1 2 3 4 5)) #:y '(1.6 3.3 (2 2.5 3)) #:scale (: $d* $10^5)
               (Pts '(1 2 3 4 5) '(1.81 2.04 2.35 2.72 3.14))
               (Pts '(1 2 3 4 5) '(1.76 1.77 1.78 1.79 1.80))
               (Pts '(1 2 3 4 5) '(2.04 2.05 2.06 2.07 2.08))
               (Pts '(1 2 3 4 5) '(1.92 1.92 1.93 1.94 1.95))
               (Pts '(1 2 3 4 5) '(1.87 1.88 1.89 1.90 1.91)))
         (plot #:title (Span (tt "State") "层位于底部")
               #:xlabel (axis-layers "之上") #:ylabel alloc-label
               #:x '(0.6 7.4 (1 2 3 4 5 6 7)) #:y '(1.55 4.75 (2 3 4)) #:scale (: $d* $10^5)
               (Pts '(1 2 3 4 5 6 7) '(1.80 2.07 2.42 2.82 3.26 3.75 4.33))
               (Pts '(1 2 3 4 5 6 7) '(1.77 1.92 2.06 2.19 2.33 2.47 2.60))
               (Pts '(1 2 3 4 5 6 7) '(2.04 2.47 2.87 3.28 3.69 4.10 4.49))
               (Pts '(1 2 3 4 5 6 7) '(1.80 2.10 2.26 2.40 2.54 2.69 2.85))
               (Pts '(1 2 3 4 5 6 7) '(1.86 2.05 2.21 2.35 2.50 2.65 2.80)))))
   (H3. "单效应基准测试" #:id "single-effect")
   (P "我们刚刚看到, EE能够克服处理非常多的效应的开销. 为了看看对于单个效应EE和MTL相比如何, "
      "我们运行了一个更简单的基准测试, 只带有单个" :State "效应或单个" :Error "效应 ("
      (Ref "tab-1") ").")
   ((TableEntry #:id "tab-1")
    "只有单层的简单基准测试 (毫秒)."
    (CTable
     #:attr* '((border "1") (cellpadding "4"))
     (Row "" "pure" "MTL" "HIA" "Old EE" "EE" "Inlined EE")
     (Row :State "-" "15.2" "7.16" "840" "579" "488")
     (Row :Error "46.4" "218" "648" "644" "204" "216")))
   (P "单" :State "基准测试使用" :State "单子从10,000,000倒数到0. EE版本比MTL和HIA慢得多, "
      "分别慢30倍和60倍. 这是因为" :State "单子享受着GHC的优待, 有专门的优化遍. "
      "同样, GHC非常擅长优化HIA的简单实例中所用的简单CPS代码. 因此对于单个" :State
      "效应, 我们的EE方法不太合适. 新库仍然明显快于两年前最初的EE版本.")
   (P "相比之下, 对于" :Error "单子, EE和MTL的性能几乎相同, 并且显著地比HIA和旧方法快三倍. "
      :Error "基准测试计算10,000,000个1和0的副本之积, 在发现零因子时抛出一个异常.")
   (P "因此, 对于单层或少数几层的单子计算, EE总体上可以与各个专门化的单子相竞争, 但对于某些单子, 例如"
      :State ", 它运行得慢得多.")
   (H3. "非确定性基准测试" #:id "nondet-bench")
   (P "我们还为非确定性效应运行了另一系列基准测试, 非确定性效应将在" (Ref "nondet") "中详细讨论.")
   (P "第一个基准测试 (" (Ref "fig-3") "上半部分) 用非确定性的蛮力搜索给定界限以内的勾股数:"
      (CodeB "iota k n = if k > n then mzero else return k `mplus` iota (k+1) n

pyth1 :: MonadPlus m => Int -> m (Int, Int, Int)
pyth1 upbound = do
  x &lt;- iota 1 upbound
  y &lt;- iota 1 upbound
  z &lt;- iota 1 upbound
  if x*x + y*y == z*z then return (x,y,z) else mzero")
      "对于MTL版本, 我们使用延续单子变换器" (Code "ContT")
      ". 结果表明, 我们的EE比旧EE快得多, 但比MTL和HIA稍慢. 我们应当强调, 我们的EE库与HIA和MTL不同, "
      "它实现的是更一般的LogicT效应: 带承诺选择的非确定性.")
   (P "下一个基准测试在前一个的基础上, 使用" :State "效应对所有尝试过的选择进行计数. "
      (Ref "fig-3") "下半部分的结果表明, 我们的EE方法比其他替代方案都要快.")
   (P "这些结果证实了EE的良好性能, 对于带有许多层效应的更复杂的计算也是如此.")
   ((Figure #:id "fig-3")
    "MTL, HIA, 旧EE, EE和内联EE的运行时间 (秒). " $x "轴对应于勾股数的搜索范围."
    (Div #:attr* '((style "text-align: center"))
         (plot #:title "简单的勾股数搜索"
               #:xlabel "搜索范围" #:ylabel time-label
               #:x '(20 225 (50 100 150 200)) #:y '(-0.4 6.6 (0 2 4 6))
               (Pts '(30 90 150 210) '(0 0.01 0.05 0.13))
               (Pts '(30 90 150 210) '(0 0.02 0.06 0.15))
               (Pts '(30 90 150 210) '(0 0.45 2.2 6.1))
               (Pts '(30 90 150 210) '(0 0.07 0.35 1.0))
               (Pts '(30 90 150 210) '(0 0.06 0.30 0.85)))
         (plot #:title "带计数的勾股数搜索"
               #:xlabel "搜索范围" #:ylabel time-label
               #:x '(20 225 (50 100 150 200)) #:y '(-0.8 12.8 (0 5 10))
               (Pts '(30 90 150 210) '(0 0.20 1.15 3.25))
               (Pts '(30 90 150 210) '(0 0.18 1.10 3.15))
               (Pts '(30 90 150 210) '(0 0.9 4.3 12.0))
               (Pts '(30 90 150 210) '(0 0.15 0.80 2.20))
               (Pts '(30 90 150 210) '(0 0.13 0.75 2.05)))))
   (H3. "与" (Q "Fusion for Free") "的比较" #:id "fusion")
   (P "就在最近, Wu和Schrijvers " (Cites 32) " 为代数效应处理器引入了" (Q "Fusion for Free")
      "方法. {译注: 原文此处写作" (Q "algebraic event handlers")
      ", 应为笔误, 所引论文的标题即为" (Q "Efficient algebraic effect handlers") ".} "
      "由于他们的实现尚未作为库发布, 我们将以定性的方式简要地比较性能. 具体来说, 我们为MTL, EE和内联EE运行了 "
      (Cites 32) " 中的基准测试" (Code "count_1") "和" (Code "count_2") ". 结果见" (Ref "tab-2") ".")
   ((TableEntry #:id "tab-2")
    "来自Wu和Schrijvers " (Cites 32) " 的计数基准测试的运行时间 (毫秒)."
    (CTable
     #:attr* '((cellpadding "4"))
     (Row "" "" "MTL" "EE" "Inlined")
     (Row (Code "count_1") $10^3 "0.000694" "0.0592" "0.0488")
     (Row "" $10^4 "0.00692" "0.593" "0.489")
     (Row "" $10^5 "0.0689" "5.87" "4.81")
     (Row (Span (Code "count_2") " (" :Writer "位于底部)") $10^3 "0.202" "0.306" "0.287")
     (Row "" $10^4 "4.84" "6.40" "6.51")
     (Row "" $10^5 "54.4" "84.7" "80.8")
     (Row (Span (Code "count_2") " (" :Writer "位于顶部)") $10^3 "0.0859" "0.345" "0.316")
     (Row "" $10^4 "2.85" "6.57" "6.67")
     (Row "" $10^5 "37.3" "85.2" "84.2")))
   (P "这里, " (Code "count_1") "是单" :State "效应基准测试, 在" :State "单子中倒数, 类似于我们在"
      (Ref "single-effect") "中的基准测试. 这是EE相对于MTL最为不利的单一情形, 因为GHC有若干对MTL的"
      :State "单子有利的优化. 表格显示, 在所有情形下, 运行时间随计数不仅线性地增长, 而且成正比地增长. "
      "这在定性上重现了Wu和Schrijvers在 " (Cites 32) " 中报告的行为.")
   (P "下一个基准测试" (Code "count_2") "使用" :State "倒数, 同时还在" :Writer
      "单子中记录每个中间值. Wu和Schrijvers没有指明哪一层在顶部, 因此我们两种情形都运行了, "
      "结果表明这对EE影响不大 (然而对MTL则不然). 运行时间同样看起来是线性的, 但不成正比. 在 "
      (Cites 32) " 中, " (Q "Fusion") "的运行时间是成正比的. 尽管定性的行为同样看起来相似, "
      "但显然需要定量的比较. 我们把它推迟到将来的工作中, 等到 " (Cites 32) " 的代码可以获得时再做.")
   (H3. "关键函数的内联" #:id "inlining")
   (P "EE库的关键函数, 例如" (Ref "final-result") "中描述的" (Code "handle")
      ", 包含一个递归引用, 但没有递归调用. 因此这些函数可以安全地内联. 为了看看这是否有什么不同, "
      "我们为这些函数添加了" (Code "INLINEABLE") "编译指示. 这个编译指示几乎没有效果. 只有当我们手工把"
      :tviewl "内联进" :qApp " (这两个函数定义在不同的模块中) 时, 性能才略有改善.")
   (H2. "带承诺选择的非确定性" #:id "nondet")
   (P "非确定性天然地要权衡多个延续, 因此用显式地处理单个延续的更自由单子来表达它, 似乎是不可能的. "
      "本章表明, " :Eff "单子不仅能够表示非确定性选择, 而且这种表示还保持了延续的共享, "
      "而这在标准的自由单子方法中是丢失了的.")
   (P "自由单子用如下请求函子来建模非确定性:"
      (CodeB "data Ndet x = MZero | MPlus x x
instance Functor Ndet where ...")
      :MZero "像异常一样, 请求把当前这条计算路线作为不成功的而放弃; " :MPlus
      "请求上下文在两个" (Code "Ndet") "计算之间进行选择. 这个请求签名直接来自Haskell中非确定性计算的接口: "
      (Code "MonadPlus") "或" (Code "Alternative") ":"
      (CodeB "instance MonadPlus (Free Ndet) where
  mzero = Impure MZero
  mplus m1 m2 = Impure $ MPlus m1 m2"))
   (P :MPlus "构造子有两个延续参数. 我们要如何把它们分离成" :FFree
      "的单个延续参数呢? 让我们考虑处在上下文中的非确定性选择:"
      (CodeB "(mplus m1 m2 >>= k1) >>= k2
                         {The bind of the Free monad}
~> Impure (fmap (>>= k1) (MPlus m1 m2)) >>= k2
                         {The fmap from the derived Functor instance}
~> Impure (MPlus (m1 >>= k1) (m2 >>= k1)) >>= k2
                         {Repeating for k2}
~> Impure (MPlus ((m1 >>= k1) >>= k2) ((m2 >>= k1) >>= k2))")
      "{译注: 原文第二行漏掉了" (Code "(MPlus m1 m2)") "后面的右括号.} "
      "也就是说, " :MPlus "收集的两个延续实际上有共同的后缀" (Code "k1") ", " (Code "k2")
      ". 这个后缀虽然是共同的, 却没有被共享: 尽管两个" :MPlus
      "延续共有共同的片段, 它们却是各自独立地被复合起来的. 更自由单子要提取出来并加以共享的, 正是这个共同后缀.")
   (P "在把共同的延续后缀分离出来之后, " :MPlus
      "剩下的就是请求上下文挑选并返回两个选择之一. 于是就没有必要在请求中包含选择本身了. 因此在" :Eff
      "框架中, 非确定性效应具有如下签名:"
      (CodeB "data NdetEff a where
  MZero :: NdetEff a
  MPlus :: NdetEff Bool

instance Member NdetEff r => MonadPlus (Eff r) where
  mzero = send MZero
  mplus m1 m2 = send MPlus >>= \\x -> if x then m1 else m2")
      "为了完成实现, 我们添加一个解释器, 例如下面这个, 它把" :NdetEff "效应的非确定性映射到"
      (Code "Alternative") ":"
      (CodeB "makeChoiceA :: Alternative f =>
               Eff (NdetEff ': r) a -> Eff r (f a)
makeChoiceA = handle_relay (return . pure) $ \\m k -> case m of
    MZero -> return empty
    MPlus -> liftM2 (&lt;|>) (k True) (k False)")
      "人们可以在这段代码中认出 " (Cites '(9 "§3")) " 中的" (Q "翻转神谕")
      ", 它非确定性地返回一个布尔值. 正如Danvy和Filinski的代码一样, 我们捕获" :mplus
      "的上下文 (在上面表示为" (Code "k") "), 并且先把" (Code "True") "再把" (Code "False")
      "插入到这同一个上下文中.")
   (P :NdetEff "相对于" (Code "Alternative") "的优势, 不仅在于能够把" :NdetEff
      "与其他(非应用式的)效应 (例如" :State ") 混合在一起. 它还支持所谓的" (Q "承诺选择")
      " " (Cites 25) ", 例如逻辑上的" (Q "if-then-else") " (在Prolog中称为" (Q "软剪枝") "):"
      (CodeB "ifte :: Member NdetEff r =>
        Eff r a -> (a -> Eff r b) -> Eff r b -> Eff r b")
      "声明式地说, 如果非确定性计算" (Code "t") "至少成功一次, 那么" (Code "ifte t th el")
      "等价于" (Code "t >>= th") ". 否则, " (Code "ifte t th el") "等价于" (Code "el") ". "
      (Code "ifte t th el") "与看似等价的" (Code "(t >>= th) `mplus` el") "之间的区别在于, 在后者中, 即使"
      (Code "t") "成功, " (Code "el") "也是一个有效的选择. 在前者中, " (Code "el") "当且仅当"
      (Code "t") "彻底失败时才被选择. " :ifte "的例子之一是带有" (Q "最长匹配") "的" (Code "many")
      "解析器组合子: " (Code "many p") "应当只要参数解析器" (Code "p")
      "成功, 就一直应用它. 下面是另一个更容易解释, 尽管更加人为的例子: 计算素数"
      (CodeB "test_ifte = do
  n &lt;- gen
  ifte (do d &lt;- gen
           guard $ d &lt; n &amp;&amp; n `mod` d == 0)
       (\\_ -> mzero)
       (return n)
 where gen = msum . fmap return $ [2..30]

msum :: MonadPlus m => [m a] -> m a -- choose one from a list")
      "这里" (Code "gen") "非确定性地产生一个候选素数和一个候选除数. 如果所有试图整除候选素数的尝试都失败了, "
      "它就被接受. 例如,"
      (CodeB "test_ifte_run :: [Int]
test_ifte_run = run . makeChoiceA $ test_ifte
-- [2,3,5,7,11,13,17,19,23,29]")
      "给出注释中所示的结果.")
   (P "我们实际上实现的不只是" :ifte ", 而是一般的"
      (CodeB "msplit :: Member NdetEff r =>
          Eff r a -> Eff r (Maybe (a, Eff r a))")
      "它能表达所有其他的承诺选择操作 " (Cites 20) ". 可以把" :msplit "看作" (Q "检查")
      "参数计算, 看它能否成功. 如果一个计算给出了一个回答, 那么这个回答就连同可能产生更多回答的计算一起被返回. "
      "实现是如此直接而短小, 以至于可以把它完整地列出来:"
      (CodeB "msplit = loop []
 where
 loop jq (Pure x) = return (Just (x, msum jq))
 loop jq (Impure u q) = case prj u of
   -- The current choice fails (requested abort)
   Just MZero -> case jq of
     -- check if there are other choices
     []     -> return Nothing
     (j:jq) -> loop jq j
   Just MPlus -> loop ((qApp q False):jq) (qApp q True)
   _ -> Impure u (tsingleton k) where k = qComp q (loop jq)")
      "用文字来说, " (Code "msplit t") "截获" (Code "t") "的" :NdetEff "请求. 如果" (Code "t")
      "要求选择, 即" :MPlus ", 那么一个选择被立即追踪下去, 另一个则被保存在可能选择的工作列表"
      (Code "jq") "中. 当被监视的计算成功时 (此时工作列表就是剩余选择的容器), 或者当所有可能的选择都失败时, "
      "该函数结束.")
   (P "我们已经展示了不仅是非确定性, 而且是带承诺选择的非确定性 (或者说LogicT) " (Cites 20)
      " 的最直接的" :Eff "实现.")
   (H2. "捕获IO异常" #:id "io-exceptions")
   (P "在有其他效应的情况下处理IO错误, 充满了微妙之处. 它也曾被认为是对" :Eff "库的一个挑战. "
      :Eff "不仅迎接了这个挑战, 而且还改进了MTL. 有了可扩展效应, 异常发生时计算的状态对于处理器来说是可用的. "
      "在MTL中, 异常处理器只能访问在它被安装的位置 (也就是进入" :catch
      "的位置) 存在的状态. 此后直到异常发生的位置的任何改变都丢失了.")
   (P "在一般的" (Code "MonadIO") "计算 (而不仅仅是裸的" :IO
      "单子) 中捕获IO错误, 一直是一个相当常被要求的特性, 可以追溯到2003年 {原注: "
      (Url "http://www.haskell.org/pipermail/glasgow-haskell-users/2003-September/005660.html") " "
      (Url "http://haskell.org/pipermail/libraries/2003-February/000774.html")
      "}. 一个早期的方法 {原注: " (Url "http://okmij.org/ftp/Haskell/misc.html#catch-MonadIO")
      "} 在许多包 (例如" (Code "MonadCatchIO") ") 中得到了改进和打磨, 并最终在"
      (Code "exceptions") "中成为事实上的标准. 这个解决方案尽管在许多场合非常有用, 却并非没有问题. "
      "例如, 考虑下面这个带有" :Writer "和" :IO "效应的计算"
      (CodeB "do tell \"begin\"; r &lt;- faultyFn; tell \"end\"; return r
`catch` (\\e -> return . show $ (e::SomeException))")
      "其中" (Code "faultyFn") "抛出一个IO异常或一个用户定义的动态异常. 使用MTL时, 在" :catch
      "之后直到异常发生之前的任何" :Writer "更新都丢失了. 也就是说, 在上面的代码结束之后, 累积的追踪中既没有"
      (Q "end") "也没有" (Q "begin") ". 这样的事务性语义是有用的" -- "但当" :Writer
      "是用来累积调试追踪的时候就不是了. 可惜, MTL没有给我们简便的选择.")
   (P "为了理解MTL的行为, 回忆一下, 它的" (Code "WriterT String IO a") "单子就是"
      (Code "IO (a,String)") ": 它是产生值" (Code "a") "以及对writer字符串的贡献的计算. " :catch
      "的实现如下 (见mtl中的" (Code "liftCatch") ")."
      (CodeB "catch h m = m `IO.catch` \\e -> h e")
      "当一个IO异常被抛出时, 由" (Code "m") "产生的值, 包括它对" :Writer
      "的贡献, 都丢失了. MTL中用于" :State "单子的" (Code "liftCatch")
      "具有类似的行为, 丢弃自进入" :catch "以来累积的状态. 一般而言, MTL中的效应交互取决于变换器层的顺序; 而"
      :IO "单子并不是变换器, 它必须总是位于栈的底部.")
   (P "如果我们用可扩展效应的IO错误处理 {原注: "
      (Url "http://okmij.org/ftp/Haskell/extensible/EffDynCatch.hs")
      "} 执行同样的代码, writer累积的追踪中当然没有" (Q "end") ", 但它确实有" (Q "begin")
      ". 下面是捕获IO异常的全部代码"
      (CodeB "catchDynE :: forall e a r.
             (MemberU2 Lift (Lift IO) r, Exc.Exception e) =>
             Eff r a -> (e -> Eff r a) -> Eff r a
catchDynE m eh = interpose return h m
 where
  h :: Lift IO v -> Arr r v a -> Eff r a
  h (Lift em) k = lift (Exc.try em) >>= \\x -> case x of
    Right x -> k x
    Left  e -> eh e")
      "在可扩展效应库中, IO计算是通过" (Code "Lift IO") "效应来请求的"
      (CodeB "newtype Lift m a = Lift (m a)")
      "它的解释器"
      (CodeB "runLift :: Monad m => Eff '[Lift m] w -> m w")
      "必然是最后一个, 这由特殊的" (Code "MemberU2 Lift (Lift IO) r") "约束来表明. 库函数"
      :interpose "是" :handle_relay "的一个版本, 它虽然回复效应的请求, 却不认为该效应已被处理: "
      :interpose "还可以" (Q "重新抛出") "效应的请求. 函数" :catchDynE "截获IO请求, 把它们包装进"
      (Code "Exception.try") "中, 以具化可能的异常. 因此, IO错误被立即捕获, 并且不会立即丢弃它们的延续. "
      "这样, 作用域内的效应处理器及其状态都得以保留.")
   (P "我们也可以轻松地实现事务性的行为: 异常把状态回滚到异常处理器被安装时的样子; 详见源代码.")
   (H2. "区域" #:id "regions")
   (P "单子式区域由Fluet和Morrisett " (Cites 10)
      " 作为类型安全的区域内存管理系统的一个出人意料地简单的版本而引入. 可以把它看作一个嵌套的" (Code "ST")
      "单子, 同时它还允许在父区域中分配的引用单元被相对省事地用在任何子区域中. 轻量单子式区域 " (Cites 19)
      " 是Fluet和Morrisett的系统的一个扩展版本的Haskell实现, 它被应用于文件句柄这样的IO资源而不是内存单元, "
      "并且使用起来更简单. 轻量区域静态地保证每个可访问的文件句柄都是打开的, 同时提供及时的关闭. "
      "最初的单子式区域使用一个原子性的单子, 以唯一的区域名为索引; 轻量版本则是通过迭代一个类似" (Code "ST")
      "的单子变换器构建的. 可扩展效应以其原子性的, 以效应为索引的" :Eff
      "单子, 诱使人们以更接近Fluet和Morrisett最初风格的方式重新实现轻量区域, 同时仍然避免传递父子关系见证的不便. "
      "这个挑战在 " (Cites 21) " 中被列为将来的工作.")
   (P "用可扩展效应实现单子式区域无疑是一个挑战. 为了确保分配的资源 (例如内存单元或文件句柄) 不会逃出它们的区域, "
      "单子式区域" -- "就像" (Code "ST s") "单子一样" -- "用一个量化的 (或者用GHC的说法, 刚性的) "
      "类型变量来标记计算及其资源的类型. 为这样的类型定义" :Typeable
      "实例是第一个挑战. 更令人担忧的是, 任何涉及含有永远不打算被实例化的刚性变量的类型的类型层面编程, 都是脆弱的. "
      "有时需要不融贯实例 " (Cites 5) ", 这是一个相当令人担忧的扩展, 我们很想避免它. 最后, "
      "轻量单子式区域尽管基于单子变换器, 却有意禁止了任何提升, 从而禁止了添加其他效应. "
      "异常和非确定性显然与区域纪律不相容. 另一方面, " :State "和" :Reader "是良性的, 应当被允许.")
   (P "所有这些挑战都已被克服 {原注: " (Url "http://okmij.org/ftp/Haskell/extensible/EffRegion.hs")
      " " (Url "http://okmij.org/ftp/Haskell/extensible/EffRegionTest.hs") "}. 下面我们描述实现的要点.")
   (P "由于新版本的可扩展效应不再使用" :Typeable ", 第一个挑战消失了. 第二个挑战确实很困难. "
      "Fluet和Morrisett的想法最直接的实现, 是提供一个" :RegionEff_s "效应, 它以刚性类型变量" (Code "s")
      "为索引, " (Code "s") "被当作区域的名字. 在区域内分配的文件句柄将用该区域的名字来标记:"
      (CodeB "newtype SHandle s = SHandle Handle
data RegionEff s a where
  RENew :: FilePath -> IOMode -> RegionEff s (SHandle s)")
      "数据构造子是私有的, 不被导出. (实际的实现要复杂一些, 因为它支持把文件句柄遗赠给祖先区域, 更多讨论见 "
      (Cites 19) ".) 分配新文件句柄的操作将发送一个" (Code "RENew")
      "请求, 并获得用该区域名字标记的句柄."
      (CodeB "newSHandle :: Member (RegionEff s) r => -- simplified
              FilePath -> IOMode -> Eff r (SHandle s)
newSHandle fname fmode = send (RENew fname fmode)")
      "约束列表有所简化, 省略了扫描效应标签列表" (Code "r")
      "并找出最近的, 也就是最内层的区域的名字的类型层面计算. 请求的解释器"
      (CodeB "newRgn :: (forall s. Eff (RegionEff s ': r) a) -> Eff r a")
      "像" (Code "runST") "一样具有高阶秩类型: 非形式地说, 它分配一个新的刚性类型变量" (Code "s")
      ", 即区域的新名字. 解释器记录下它被要求分配的句柄列表, 并在正常或异常退出时关闭它们全部. "
      "使用句柄的操作具有类型"
      (CodeB "shGetLine :: Member (RegionEff s) r =>
             SHandle s -> Eff r String")
      "它强制要求拥有该句柄的名为" (Code "s") "的区域是活跃的: 它的名字在当前的效应标签" (Code "r")
      "之中. 顺便一提, 这个签名" (Em "自动地") "允许在任何祖先区域中分配的句柄被用在子区域中.")
   (P "上面概述的实现确实可行, 只是有两个微妙之处. 把刚性类型变量" (Code "s") "看作区域" :RegionEff_s
      "的名字确实很诱人. 可惜, 无处不在的" (Code "Member (RegionEff s) r") "约束 (它检查"
      :RegionEff_s "效应是当前效应列表" (Code "r") "的一部分) 无法区分仅在刚性类型变量上不同的两个类型"
      (Code "RegionEff s1") "和" (Code "RegionEff s2")
      ". 尽管这些变量永远不会被实例化, 因此永远不可能相同, GHC的约束求解部分却不知道或不理解这一事实. "
      "因此, 我们必须给区域另一个名字, 一个类型层面的数码, 约束求解器能够区分它. 因此, "
      :newSHandle "和" :newRgn "(但不包括" (Code "shGetline") "等) 的签名比上面所示的稍微复杂一些.")
   (P "第二个微妙之处在于允许" :RegionEff "以外的其他效应. 由于一个" :Eff_r
      "计算所有可能的效应都列在" (Code "r") "中, 我们只需检查这个列表, 看该效应是否已知是良性的. "
      "实现提供了这样一个" (Code "SafeForRegion") "约束, 它把" :Reader "和" :State
      "当作是安全的{原注: 由于用户可以编写自己的解释器, 他们很可能把" :Reader
      "当作异常来对待, 而这是不安全的. 我们可以通过不导出" :Reader "请求的数据构造子来防止这种行为.}. "
      (Code "Exc SomeException") "也是允许的, 因为" :newRgn "专门监听这个请求.")
   (P "实现的其余部分是直接的. 它只需极少的修改就通过了旧的轻量区域回归测试.")
   (H2. "相关工作" #:id "related")
   (P "本文所报告的可扩展效应库, 是两年前给出的库 " (Cites 21) " 的简化和改进. " :Eff
      "曾是一个经过余稠密变换的自由单子" -- "这一点在那篇论文中没有讲清楚. 余稠密变换被视为一种优化"
      -- "可惜, 它对模块化的解释器不起作用, 因为模块化的解释器在把请求转交给另一个处理器时必须反射延续. "
      "反射与余稠密优化的不相容性在 " (Cites 31) " 中有详细描述. 我们现在使用的是更简单, 性能好得多的带有类型对齐序列的更自由单子. "
      "新的" :Eff "还使用了开放并的新实现, 它没有那些令人反感的特性: " :Typeable
      "和重叠实例. 第5, 6, 7章中描述的应用, 对于可扩展效应来说也是新的.")
   (P "关于可扩展效应最常见的问题之一, 是它们与Swierstra著名的" (Q "Data types à la carte")
      " " (Cites 30) " 的关系. 二者的相似之处确实惊人: 自由单子, 开放并, 导向类型与效应系统的"
      (Q "模块化") "单子. 尽管à la carte方法提供了可扩展的单子类型, 它却没有提供带有模块化效应的模块化解释器, "
      "因而也没有提供效应封装. 与缺乏可复合性相关的是类型推断的问题, 它需要繁琐的, 本应不必要的注解. "
      "(类型的容器上的包含关系的定义中的歧义, 即造成推断问题的原因, 已经被 " (Cites 3)
      " 中的新方法根除了.) 与旧" :Eff "库的详细比较见"
      (Url "http://okmij.org/ftp/Haskell/extensible/extensible-a-la-carte.html")
      ". 本文则越过自由单子, 走向了更自由单子.")
   (P "与单子变换器相比, " :Eff "中效应的交互不取决于静态固定的变换器顺序, 而取决于效应解释器的顺序, "
      "甚至还可以被动态地调整 (通过监听并截获其他请求的解释器). 与MTL的更广泛的比较见 " (Cites 21)
      ". 那篇论文把" :Eff "与当时已知的其他效应系统联系了起来. 下面我们把" :Eff "与此后引入的系统作比较.")
   (P "Idris的效应系统 " (Cites 6) " 是代数效应在依赖类型设定下的一个实现. 论文 " (Cites 6)
      " 引入了一种领域特定语言" -- "一种记号" -- "用来描述带效应的计算, 并展示了效应的轻松结合. "
      "处理器被指定为一个类型类的实例. 效应的顺序是全局固定的, 效应本质上是在顶层被解释的; 没有效应的封装. "
      "这篇论文出色地论证了效应处理器提供了一种比单子变换器更灵活, 更清晰的替代方案. "
      "我们不同意的是关于局限性的说法: 正如我们在实现中所表明的, 效应方法的表达能力比单子变换器更强, 而不是更弱.")
   (P "与我们的工作密切相关的是Kammar等人的" (Q "Handlers in action") " " (Cites 17)
      ". 我们的库同时使用类型层面的约束和类型层面的列表来管理效应的集合, 而Kammar等人只依赖类型类约束. "
      "约束真正表示的是一个无序的集合. 然而只使用约束就要求所有效应处理器的定义都位于顶层, 因为Haskell不支持局部的类型类实例. "
      "Handlers in Action依靠Template Haskell来避免类型类编码的大部分不便, 并提供一个灵活的用户接口. "
      "所提供的库具有出色的性能, 这一点也可以从我们在" (Ref "evaluation")
      "中的基准测试中看出. 然而Template Haskell的使用大大妨碍了Handlers in Action的实际使用. "
      "本文表明, Kammar等人的许多好处, 可以在一个开发和使用都简单的, 完全停留在Haskell之内的库中获得.")
   (P "更自由单子或类似更自由单子的东西以前就已经出现过, 但把所有的点连起来却花了很长时间. "
      "更自由单子的起源可以追溯到Hughes " (Cites 14) ", Claessen " (Cites 8) "和Hinze " (Cites 13)
      " 的开创性工作, 他们引入并解释了带效应的单子式计算的项表示. 这种表示在单子构造工具包Unimo "
      (Cites 23) " 中得到了充分的发展:"
      (CodeB "data Unimo r a =
    Unit a
  | Effect (r (Unimo r) a)
  | forall b. Bind (Unimo r b) (b -> Unimo r a)")
      "它与" (Ref "freer-monads") "中的" :FFree "非常接近, 特别是" (Code "Bind")
      "构造子, 它的第二个参数累积延续. 为效应请求专门设一个变体" (Code "Effect")
      "被证明是一个缺点, 它要求" (Code "Unimo r a") "单子的解释器处理两种分开的但非常相似的情形: "
      (Code "Effect e") "和" (Code "Bind (Effect e) k")
      ". 可以把自由单子看作消除了这种样板代码" -- "并在此过程中丢掉了显式的延续参数. 我们的" :FFree
      "把显式的延续带了回来. Unimo旨在通过模拟单子变换器来提供可扩展性. Operational教程 " (Cites 1)
      " 引入了"
      (CodeB "data Program instr a where
  Then   :: instr a -> (a -> Program instr b) -> Program instr b
  Return :: a -> Program instr a")
      "它和我们的" :FFree "完全一样. 该教程正确地观察到" (Code "Program instr")
      "是一个单子 (尽管没有证明). 可惜, 这篇论文错误地把" (Code "Program")
      "刻画为一个GADT (它不是: 它只是一个用GADT记号写的存在数据类型), 也没有建立它与自由单子的联系. "
      "而正是这一联系证明了" (Code "Program instr") "确实是一个单子. 更近一些, Kammar等人也离更自由单子只有一步之遥: "
      (Cites '(17 "Figure 5")) " 包含如下定义"
      (CodeB "data Comp h a where
  Ret :: a -> Comp h a
  Do  :: (h `Handles` op) e =>
         op e u -> (Return (op e u) -> Comp h a) -> Comp h a")
      "其中" (Code "Return") "是一个类型族, " (Code "Handles") "是一个三参数的类型类. 它与"
      (Ref "freer-monads") "中的" :FFree "非常非常相似, 只是带有约束. 一个非常相似的, 同样带有约束的数据类型出现在 "
      (Cites 27) " 中, 即用于受约束的单子计算的数据类型" (Code "NM ctx t a")
      ". Handlers in Action似乎没有认识到, 去掉所有约束会得到一个新的代数数据结构, 它按构造就是一个单子. "
      "这篇论文以传统的方式描述" :Comp ": " (Q "单子" (Code "Comp h") ", 它就是由" (Code "h")
      "所处理的那些操作" (Code "op") " (即对某个类型" (Code "e") ", " (Code "(h `Handles` op) e")
      "有定义) 所定义的函子之上的自由单子") ". " (Ref "freer-monads") "中的" :FFree
      "不需要函子, 也没有任何约束或前提条件; 它就是一个单子, 仅此而已.")
   (P "论文 " (Cites 1) " 和 " (Cites 17)
      " 注意到了自由单子的性能问题, 并试图用某种延续传递来克服它" -- "这只在(反射)点之前有效, 如 "
      (Cites 31) " 中所解释的. 后一篇论文引入了类型对齐序列, 也用它们来加速自由单子. "
      "其实现相当复杂, 有相互递归的" (Code "FreeMonad") "和" (Code "FreeMonadView")
      ". 它竭力把类型对齐序列塞进传统的自由单子中, 而不是超越它们. 那篇论文的主要教训"
      -- "把概念上的bind序列表示为一个高效的数据结构" -- "在" (Ref "final-result") "的新" :Eff
      "单子中表达得最为清楚.")
   (P "近来的" (Q "Handlers in scope") " " (Cites 33)
      " 基于Data types à la carte, 对可扩展效应给出了更传统的介绍. 它还引入了处理器作用域的概念, 以及支持它的两种方式. "
      "其背后的想法似乎是, 可以说, 在一个带效应的计算的处理器所在的位置运行这个计算. 对作用域概念的详细研究值得专门写一篇论文.")
   (P "与右Kan扩张相比, 左Kan扩张迄今在函数式编程中找到的应用似乎较少. 一个值得注意的应用是Johann和Ghani的 "
      (Cites 16) ", 它使用左Kan扩张的一种特定形式 (只带有相等性GADT) 来为GADT发展初始代数语义.")
   (H2. "结论" #:id "conclusions")
   (P "我们理性地重构了可扩展效应库的一个简化的, 更高效的版本, 并用三个新的具有挑战性的应用来阐明它: "
      "非确定性, 在有其他效应时处理IO错误, 以及单子式区域. 新库基于更自由单子, 它是传统的自由单子的一个更一般, 更高效的版本. "
      "为了提高效率, 我们系统地运用了左Kan扩张的教训: 不去执行一个运算, 而是把操作数记录在数据结构中, 并假装它已经完成了.")
   (P "我们的抱负是让" :Eff "成为Haskell中唯一的单子. 程序员将不再定义新的单子, 而是定义新的效应, 也就是效应解释器.")
   (H2 "致谢")
   (P "我们非常感谢Marcelo Fiore和勝股審也 (Shin-ya Katsumata) 的许多有益的讨论, 尤其是关于Kan扩张的讨论. "
      "我们感谢匿名审稿人的许多意见.")
   (P "本工作部分受到JSPS KAKENHI资助, 资助号22300005, 25540001, 15H02681.")
   (H2 "参考文献")
   (Bib
    (list "H. Apfelmus. The Operational monad tutorial. The Monad.Reader, 15:37&ndash;56, 2010.")
    (list "S. Awodey. Category Theory, volume 49 of Oxford Logic Guides. Oxford University Press, 2006.")
    (list "P. Bahr. Composing and decomposing data types: a closed type families implementation of "
          "data types à la carte. In WGP@ICFP, pages 71&ndash;82. ACM Press, 31 Aug. 2014.")
    (list "A. Bauer and M. Pretnar. Programming with algebraic effects and handlers. "
          "arXiv:1203.1539 [cs.PL], 2012.")
    (list "J.-P. Bernardy and N. Pouillard. Names for free: polymorphic views of names and binders. "
          "In Haskell [11], pages 13&ndash;24.")
    (list "E. Brady. Programming and reasoning with algebraic effects and dependent types. "
          "In ICFP [15], pages 133&ndash;144.")
    (list "R. Cartwright and M. Felleisen. Extensible denotational language specifications. "
          "In M. Hagiya and J. C. Mitchell, editors, Theor. Aspects of Comp. Soft., number 789 in LNCS, "
          "pages 244&ndash;272. Springer, 1994.")
    (list "K. Claessen. Parallel parsing processes. J. Functional Programming, 14(6):741&ndash;757, 2004.")
    (list "O. Danvy and A. Filinski. Abstracting control. In Proceedings of the 1990 ACM Conference on "
          "Lisp and Functional Programming, pages 151&ndash;160. ACM Press, 27&ndash;29 June 1990.")
    (list "M. Fluet and J. G. Morrisett. Monadic regions. J. Functional Programming, "
          "16(4&ndash;5):485&ndash;545, 2006.")
    (list "Haskell. Haskell Symposium, 2013. ACM.")
    (list "Haskell. Haskell Symposium, 2014. ACM.")
    (list "R. Hinze. Deriving backtracking monad transformers. In ICFP '00, pages 186&ndash;197. ACM Press, 2000.")
    (list "J. Hughes. The design of a pretty-printing library. In First Intl. Spring School on Adv. "
          "Functional Programming Techniques, pages 53&ndash;96, London, UK, UK, 1995. Springer-Verlag.")
    (list "ICFP. ICFP '13, 2013. ACM Press.")
    (list "P. Johann and N. Ghani. Foundations for structured programming with GADTs. "
          "In POPL '08, pages 297&ndash;308. ACM Press, 2008.")
    (list "O. Kammar, S. Lindley, and N. Oury. Handlers in action. In ICFP [15], pages 145&ndash;158.")
    (list "O. Kiselyov. Iteratees. In Proc. of the 11th International Symposium on Functional and "
          "Logic Programming, pages 166&ndash;181, 2012.")
    (list "O. Kiselyov and C.-c. Shan. Lightweight monadic regions. In Proc. 2008 Haskell Symposium, "
          "pages 1&ndash;12. ACM Press, 2008.")
    (list "O. Kiselyov, C.-c. Shan, D. P. Friedman, and A. Sabry. Backtracking, interleaving, and "
          "terminating monad transformers (functional pearl). In ICFP '05, pages 192&ndash;203. "
          "ACM Press, Sept. 2005.")
    (list "O. Kiselyov, A. Sabry, and C. Swords. Extensible effects: an alternative to monad transformers. "
          "In Haskell [11], pages 59&ndash;70.")
    (list "S. Liang, P. Hudak, and M. Jones. Monad transformers and modular interpreters. "
          "In POPL '95, pages 333&ndash;343. ACM Press, 1995.")
    (list "C.-k. Lin. Programming monads operationally with Unimo. In ICFP '06, pages 274&ndash;285. "
          "ACM Press, 2006.")
    (list "C. Lüth and N. Ghani. Composing monads using coproducts. In ICFP '02, pages 133&ndash;144. "
          "ACM Press, 2002.")
    (list "L. Naish. Pruning in logic programming. Technical Report 95/16, Department of Computer Science, "
          "University of Melbourne, 1995.")
    (list "G. Plotkin and M. Pretnar. Handlers of algebraic effects. In ESOP '09, pages 80&ndash;94, "
          "Berlin, Heidelberg, 2009. Springer-Verlag.")
    (list "N. Sculthorpe, J. Bracker, G. Giorgidze, and A. Gill. The constrained-monad problem. "
          "In ICFP [15], pages 287&ndash;298.")
    (list "T. Sheard and E. Pašalić. Two-level types and parameterized modules. "
          "J. Functional Programming, 14(5):547&ndash;587, Sept. 2004.")
    (list "G. L. Steele, Jr. Building interpreters by composing monads. In POPL '94, "
          "pages 472&ndash;492. ACM Press, 1994.")
    (list "W. Swierstra. Data types à la carte. J. Funct. Program., 18(4):423&ndash;436, July 2008.")
    (list "A. van der Ploeg and O. Kiselyov. Reflection without remorse: revealing a hidden sequence "
          "to speed up monadic reflection. In Haskell [12], pages 133&ndash;144.")
    (list "N. Wu and T. Schrijvers. Fusion for free: Efficient algebraic effect handlers. "
          "In MPC 2015, 2015. URL /Research/papers/mpc2015.pdf.")
    (list "N. Wu, T. Schrijvers, and R. Hinze. Effect handlers in scope. In Haskell [12], pages 1&ndash;12."))
   )))
