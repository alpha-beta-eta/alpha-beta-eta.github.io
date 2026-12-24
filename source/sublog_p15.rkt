#lang racket
(provide sublog_p15)
(require "sublog_defs.rkt")
(use-rules! linear adjoint)
(define (Grammar . row*)
  (MB+ (apply STab #:attr* '((columnspacing "0.8em 0.5em 0.5em 1.5em"))
              "left right center left left" row*)))
(define (Defs* . row*)
  (MB+ (apply STab #:attr* '((columnspacing "0.5em 0.5em 1.5em"))
              "left center left left" row*)))
(define $tree '(= tree_A (⊕ (set (: node (⊗ tree_A tree_A)) (: leaf A)))))
;the program mapreduce with the given branches
(define (Mapreduce . row*)
  (MB+ (Lines $tree
              '(row (ap (_ (it mapreduce) (ap A B)) (: y B) (: f_𝖲 (↑ (⊸ (⊗ B B) B))) (: h_𝖲 (↑ (⊸ A B))) (: t tree_A)) =)
              (Ind 1 '(ap recv t))
              (Ind 2 (pare (apply STab #:attr* '((columnspacing "0.2em")) "right left" row*))))))
(define row:y1 (list '(row (node l r) ⇒) '(row (← y_1 (ap call (_ (it mapreduce) (ap A B)) y_1 f_𝖲 h_𝖲 l)) seq)))
(define row:y2 (list "" '(row (← y_2 (ap call (_ (it mapreduce) (ap A B)) y_2 f_𝖲 h_𝖲 r)) seq)))
(define row:p (list "" '(row (← (: p (⊗ B B)) (ap send p (paren y_1 y_2))) seq)))
(define row:fL (list "" '(row (← f_𝖫 (ap send f_𝖲 (ang f_𝖫))) seq)))
(define row:leaf... (list '(alt (row (leaf x) ⇒)) '...))
(define sublog_p15
  (list
   (Ch "15" "伴随SAX")
   (Meta "Frank Pfenning" "2023年10月31日")
   (Sec "15.1" "引论")
   (P "我们在上一讲中引入的SAX版本仍然是纯线性的, 尽管在将其当作编程语言考虑时可以使用递归. "
      "然而, 并非我们想要编写的每个函数都是线性的, 所以我们沿用伴随的方法, 将线性类型与非线性类型混合起来. "
      "这可以进一步推广到模式(mode)的一个预序, 就像" (SecRef "11") "中那样. 有了非线性类型, 我们就可以表达"
      (Em "多播") " (一条消息被发送给多个接收者) 以及" (Em "共享服务器") " (一个提供者具有多个客户). 使得通信是"
      (Em "异步的") "对于这种推广而言至关重要. 例如, 如果没有至少某种 (逻辑) 时间的概念, "
      "就很难设想将一条消息同步地递送给多个客户可能意味着什么.")
   (P "在" MPass "中, 我们有一个自然的信道概念, 信道在整个通信过程中保持稳定, 而其类型不断变化. "
      "在SAX中, 所有消息 (除了单位元之外) 都包含一个延续信道. 是否仍然存在一个稳定的底层信道概念呢? 我们使用"
      (Em "消息序列") "来探索这个问题, 它避免了许多分配新鲜延续信道的情况. 虽然在本讲中没有形式化, "
      "但消息序列允许我们将信道实现为队列, 并且在某些情形下可以计算出队列最大长度的一个精确的界 " (Cp "willsey16")
      ". 句法中的消息序列也允许更加紧凑地编写某些程序.")
   (Sec "15.2" "为SAX添加伴随模态")
   (P "我们回顾一下SAX的句法; 定型规则和动态语义可以在" (SecRef "14") "的末尾找到. 即使没有在形式上加以区分, 我们也用"
      (S x^) "来表示延续信道."
      (Grammar
       (list "消息" 'M '::= '(k x^) '(paren ⊕ &))
       (list "" "" 'alt '(paren y x^) '(paren ⊗ ⊸))
       (list "" "" 'alt '() '(paren 𝟏))
       (list "延续" 'K '::= '(_ (⇒ (ℓ x^) (P_ℓ x^)) (∈ ℓ L)) '(paren ⊕ &))
       (list "" "" 'alt '(paren (⇒ (paren y x^) (P y x^))) '(paren ⊗ ⊸))
       (list "" "" 'alt '(paren (⇒ () P)) '(paren 𝟏))
       (list "进程" 'P '::= '(seq (← x (P x)) (Q x)) 'cut)
       (list "" "" 'alt '(ap fwd x y) 'id)
       (list "" "" 'alt '(ap send x M) "")
       (list "" "" 'alt '(ap recv x K) "")
       (list "" "" 'alt '(ap call p x y_1 ... y_n) ""))
      "我们看到, 消息和延续为一对对偶的类型承担双重职责. 但是这里没有" (S 𝟏) "的对偶" -- "为什么呢? 实际上, "
      "是有一个的, 我们只是没有用过它. 关于它会意味着什么, 见" (SecRef "15.4") ".")
   (P "为了推广到混合的线性/非线性逻辑, 我们引入第二层类型以及在两层之间往返的移位."
      (MB+ (STab #:attr* '((columnspacing "0.8em 0.5em")) "left right center left"
                 (list "结构类型" 'A_𝖲 '::= '(alt ... (↑ A_𝖫)))
                 (list "线性类型" 'A_𝖫 '::= '(alt ... (↓ A_𝖲)))))
      "基于我们到目前为止所见到的对称性, 我们或许会猜想, 它们在某种意义上是对偶的, 使得对于这两种构造, "
      "我们只需要一种新形式的消息和一种新形式的延续. 而情况的确如此. 我们根据它们的极性以SAX的形式写下逻辑规则, "
      "然后指派程序项. 这是如何运作的呢? 回忆一下, 在从相继式演算转移到其半公理形式时, 可逆的规则保持不变, "
      "而不可逆的规则则变成公理. 上移是负的, 所以它的右规则原封不动. 根据我们的预设, " (S Δ)
      "只由结构命题构成. 左规则变成了一条公理. 我们在这里使用" (Em "隐式的")
      "形式, 没有关于弱化和收缩的显式规则, 所以我们允许公理中出现结构的前件, 记作" (S Δ_𝖲) "."
      (Rules '(infer ↑R (⊢ (Δ) (↑ A_𝖫)) (⊢ (Δ) A_𝖫)) '(infer ↑L (⊢ (Δ_𝖲 (↑ A_𝖫)) A_𝖫)))
      "这些规则提示了一种从信道到其处于不同模式(mode)的延续信道的转移. 我们将这种形式的消息写作" (S (ang x^)) "."
      (Rules*
       (list '(infer ↑R (⊢ (Δ) (:: (blue (ap recv x_𝖲 (⇒ (ang x^_𝖫) (P x^_𝖫)))) (: x_𝖲 (↑ A_𝖫))))
               (⊢ (Δ) (:: (blue (P x^_𝖫)) (: x^_𝖫 A_𝖫)))))
       (list '(infer ↑L (⊢ (Δ_𝖲 (: x_𝖲 (↑ A_𝖫))) (:: (blue (ap send x_𝖲 (ang x^_𝖫))) (: x^_𝖫 A_𝖫)))))))
   (P "下移以对称的方式得出. 首先是逻辑规则."
      (Rules '(infer ↓R (⊢ (Δ_𝖲 A_𝖲) (↓ A_𝖲))) '(infer ↓L (⊢ (Δ (↓ A_𝖲)) C_r) (⊢ (Δ A_𝖲) C_r)))
      "在左规则中, 后件" (S C_r) "可以是线性的, 也可以是结构的. 用进程对其加以标注:"
      (Rules*
       (list '(infer ↓R (⊢ (Δ_𝖲 (: x^_𝖲 A_𝖲)) (:: (blue (ap send x_𝖫 (ang x^_𝖲))) (: x_𝖫 (↓ A_𝖲))))))
       (list '(infer ↓L (⊢ (Δ (: x_𝖫 (↓ A_𝖲))) (:: (blue (ap recv x_𝖫 (⇒ (ang x^_𝖲) (Q x^_𝖲)))) (: z_r C_r)))
               (⊢ (Δ (: x^_𝖲 A_𝖲)) (:: (blue (Q x^_𝖲)) (: z_r C_r))))))
      "{译注: 原文规则" (S ↓R) "的后件写作" (S (paren (:: x_𝖫 (↓ A_𝖲)))) ", 应为笔误.}")
   (P "切规则既可以引入线性信道, 也可以引入结构信道, 而结构信道可以在两个分支之间共享. 因为我们只有两个模式(mode), "
      (S 𝖫) "和" (S 𝖲) ", 其中" (S (> 𝖲 𝖫)) ", 所以切有三个版本, 而恒等只有两个版本."
      (Rules '(infer cut (⊢ (Δ_𝖲 Δ Δ^) C_r) (paren (≥ Δ m r)) (⊢ (Δ_𝖲 Δ) A_m) (⊢ (Δ_𝖲 Δ^ A_m) C_r))
             '(infer id (⊢ (Δ_𝖲 A_m) A_m)))
      "我们为消息, 延续和信道保留了良好的对称性和语言. 然而, 动态语义变得更加复杂, 因为沿着共享信道的某些消息应该是持久的, "
      "而且共享服务可能也需要是持久的. 你可以在最近的一篇论文 " (Cp "pfenning23") " 中找到这些规则 "
      (Fn "见" (Href "https://www.cs.cmu.edu/~fp/papers/coordination23.pdf"
                     "https://www.cs.cmu.edu/~fp/papers/coordination23.pdf") ".")
      ". 在下一讲谈论" (Em "期值") "时, 我们将回到混合的线性/非线性程序.")
   (Sec "15.3" "一个例子: mapreduce")
   (P "作为混合的线性/非线性程序的一个例子, 我们在数据位于叶子上的" (Em "线性") "树上编写mapreduce."
      (MB+ (Lines $tree
                  '(= (ap (_ (it mapreduce) (ap A B)) (: r B) (: f_𝖲 (↑ (⊸ (⊗ B B) B))) (: h_𝖲 (↑ (⊸ A B))) (: t tree_A)) ...)))
      "这里, " (S f_𝖲) "和" (S h_𝖲) "是具有结构类型的变量, 因为" $f "在每个结点处都被使用, 而" $h
      "在每个叶子处都被使用. 我们省略了线性变量的标注. 类型参数" $A "和" $B "自身是" (Em "线性的")
      ", 所以我们没有写成" (S (: f_𝖲 (→ (× B B) B))) ". 不过, 存在一个相应的版本, 其中" $A "和" $B
      "是结构类型 (这将需要改变树的类型). 我们从由" $t "接收开始."
      (Mapreduce (list '(row (node l r) ⇒) '...) row:leaf...)
      "在结点的情形下, 我们需要进行两次 (但愿是并行的!) 递归调用. 为了给它们定型, 重要的是" (S f_𝖲) "和" (S h_𝖲)
      "可以被共享. 而且, 是的, 这两次调用独立地进行, 每次都被给予一个新鲜的目的地" (S y_i) "."
      (Mapreduce row:y1 row:y2 (list "" '...) row:leaf...)
      "接下来, 我们想要在" (S y_1) "和" (S y_2) "上调用" $f ", 但在此之前我们需要将" (S f_𝖲) (Q "解包")
      ", 以获得底层的线性函数" (S f_𝖫) ". 为此目的, 我们需要一个send动作, 因为" (S (↑ (⊸ (⊗ B B) B)))
      "是一个负类型. 提供" (S f_𝖲) "的进程首先等待一个线性的延续信道" (S f_𝖫) ", 随后等待一个序对."
      (Mapreduce row:y1 row:y2 row:p row:fL (list "" '...) row:leaf...)
      "现在我们可以将序对" $p "发送给" (S f_𝖫) ", 但我们还需要传递给它一个目的地. 而那就是整体的输出信道" $y "."
      (Mapreduce row:y1 row:y2 row:p row:fL (list "" '(ap send f_𝖫 (paren p y))) row:leaf...)
      "叶子的情形更为简单: 我们只是解包函数" (S h_𝖲) ", 并将其应用于类型为" $A "的数据."
      (Mapreduce row:y1 row:y2 row:p row:fL (list "" '(ap send f_𝖫 (paren p y)))
                 (list '(alt (row (leaf x) ⇒)) '(row (← h_𝖫 (ap send h_𝖲 (ang h_𝖫))) seq))
                 (list "" '(ap send h_𝖫 (paren x y))))
      "除了两次递归调用之外, 这个进程还具有显著的并行性. 进程" $f "接收递归调用的结果以及一个目的地, "
      "并且它可以与递归调用并行运行! 这是fork/join并行与期值 (将在下一讲中探索) 之间的一个差别. "
      "在fork/join中, 我们必须在序对" $p "形成时进行同步; 而在这里, 当" $f "需要从其实参信道接收时才发生同步.")
   (Sec "15.4" "底")
   (P (S 𝟏) "的对偶是什么? 想必, 既然" (S 𝟏) "是正的, 那么它就会是负的. 让我们回顾一下单位元的规则."
      (Rules '(𝟏R) '(𝟏L Δ C))
      "如果我们翻转两侧, 就会看到右规则需要" (Em "后件") "为空."
      (Rules '(⊥R Δ) '(⊥L))
      "我们知道如何检查这些规则是正确的: (局部地) 切归约和恒等展开, 以及全局地切消去和恒等消去. 在局部上, 一切都没有问题."
      (Rules '(<-- (cut_A Δ () ⊥ ·) (<== (⊥R Δ) (over 𝒟^ _)) (⊥L))
             '⟶_R '(over 𝒟^ (⊢ (Δ) ·)))
      (Rules '(<-- (id_A ⊥)) '⟶_E '(<== (⊥R ⊥) (⊥L))))
   (P "正如预期的那样, 进程指派不需要任何新的东西. 我们观察到, 左规则只是被重新命名为公理, 但并没有改变."
      (Rules '(infer ⊥R (⊢ (Δ) (:: (blue (ap recv x (⇒ () P))) (: x ⊥))) (⊢ (Δ) (:: (blue P) ·)))
             '(infer ⊥X (⊢ ((: x ⊥)) (:: (blue (ap send x ())) ·))))
      "按照我们偏置直觉主义判断的方式, 一个进程" (S (⊢ (Δ) (:: P ·))) "是为其自身而计算的, 没有客户. 而且它不能是闭的: "
      (S (⊢ () (:: P ·))) "是不可证明的 (或许除非以某种方式滥用递归), 所以它并不能很好地适合我们的应用.")
   (Sec "15.5" "消息序列")
   (P "正如引论中所提到的, 当我们从同步通信转移到异步通信时, 我们需要引入延续信道. 为每条消息都创建新鲜的信道, "
      "对于理论而言是一个好的模型, 但对于实现来说却不合理. 我们是否可以引入出现在同一条信道上的" (Em "消息序列")
      ", 不仅以此使得通信模型更为现实, 而且也借此编写更为紧凑的程序?")
   (P "直觉上, 一个消息序列只是将延续信道替换为另一条消息. 反过来, 当沿着一条信道接收时, 我们不再一次匹配单条消息, "
      "而是匹配一整个消息序列."
      (Grammar
       (list "消息序列" '(bar M) '::= '(k (bar M)) '(paren ⊕ &))
       (list "" "" 'alt '(paren y (bar M)) '(paren ⊗ ⊸))
       (list "" "" 'alt '() '(paren 𝟏))
       (list "" "" 'alt 'x^ "延续信道")
       (list "延续" '(bar K) '::= '(alt (paren (alt (⇒ (bar M) P) (bar K))) ·) "")
       (list "进程" 'P '::= '(seq (← x (P x)) (Q x)) 'cut)
       (list "" "" 'alt '(ap fwd x y) 'id)
       (list "" "" 'alt '(ap send x (bar M)) "")
       (list "" "" 'alt '(ap recv x (bar K)) "")
       (list "" "" 'alt '(ap call p x y_1 ... y_n) "")))
   (P "在我们对这个扩展语言的静态语义和动态语义加以形式化之前, 我们先考虑两个例子, 看看形式化的发展应该将我们引向何处. 我们从"
      (C "append") "开始, 它对于模式匹配的使用相对简单."
      (Cd "type bin = +{'b0 : bin, 'b1 : bin, 'e : 1}
type list = +{'cons : bin * list, 'nil : 1}

proc append (R : list) (L : list) (K : list) =
  recv L ( 'cons(x,L') => R' <- call append R' L' K ;
                          send R 'cons(x,R')
         | 'nil() => fwd R K )")
      "它可以展开为"
      (Cd "proc append (R : list) (L : list) (K : list) =
  recv L ( 'cons(p) => recv p ((x,L') =>
               R' <- call append R' L' K ;
               p' : bin * list <- send p' (x,R') ;
               send R 'cons(p'))
         | 'nil(u) => recv u (() => fwd R K) )")
      "第二个例子是对于一元形式的" $x "计算" (S (floor ,(~ $x $2))) "的进程."
      (Cd "type nat = +{'zero : 1, 'succ : nat}

proc half (r : nat) (x : nat) =
  recv x ( 'zero() => send r 'zero()
         | 'succ('zero()) => send r 'zero()
         | 'succ('succ(y)) => h <- call half h y ;
                              send r 'succ(h) )")
      "它可以展开为"
      (Cd "proc half (r : nat) (x : nat) =
recv x ( 'zero(x') =>
          recv x' (() => u : 1 <- send u () ;
                         send r 'zero(u))
       | 'succ(x') =>
          recv x' ( 'zero(x'') =>
                     recv x'' (() => u : 1 <- send u () ;
                     send r 'zero(u))
                  | 'succ(y) => h <- call half h y ;
                                send r 'succ(h) ) )")
      "{译注: 原文倒数第二行中的" (C "half") "写作" (C "half'") ", 应为笔误.}")
   (P "我们现在必须以一种与SAX相一致的方式, 为这个经过丰富的语言更新静态语义和动态语义. 正如我们经常所做的那样, "
      "我们从静态语义开始. 消息序列似乎比更为一般的模式匹配形式更容易处理, 所以我们从它们开始. 有两类规则, "
      "一类针对正类型, 向客户发送; 另一类针对负类型, 向提供者发送. 在前提中, 我们必须检查消息序列是否契合信道的类型, "
      "但不再需要原来的信道."
      (Rules '(infer (^ (sf send) +) (⊢ (Δ) (:: (blue (ap send x (bar M))) (: x A)))
               (⊢ (Δ) (: (blue (bar M)) (floor A)))))
      "现在, 对于每个正类型, 我们都有带有相应消息的规则."
      (Rules*
       (list '(infer ⊕R (⊢ (Δ) (: (blue (k (bar M))) (floor (⊕ (_ (set (: ℓ A_ℓ)) (∈ ℓ L))))))
               (⊢ (Δ) (: (blue (bar M)) (floor A_k)))))
       (list '(infer ⊗R (⊢ (Δ (: y A)) (: (blue (paren y (bar M))) (floor (⊗ A B))))
               (⊢ (Δ) (: (blue (bar M)) (floor B))))
             '(infer 𝟏R (⊢ () (: (blue ()) (floor 𝟏))))))
      "当我们遇到一个实际的延续信道而不是一条消息时, 我们使用恒等的一个实例."
      (Rules '(infer id_R (⊢ ((: x^ A)) (: (blue x^) (floor A)))))
      "这些规则看上去眼熟吗? 应该是的! 在你继续往下读之前, 先想一想.")
   (P "这些" (Em "几乎") "就是" (Em "右聚焦") "的规则, 只是我们可以对于任何命题" $A
      "应用恒等来结束聚焦阶段, 而不仅仅是对于原子和负命题. 类似地, " (S ⊗R) "中前提的前件" (S (: y A)) "来自于" $A
      "上的恒等, 而不是在右侧聚焦于" (S (floor A)) ".")
   (P "这些差异反映了" (Em "证明构造") "与" (Em "证明归约") "之间的差异: 对于前者, 我们希望尽可能多地将推理链接起来, "
      "以最小化非确定性; 而对于后者, 我们希望可以自由地将序列写得想要多长就多长, 想要多短就多短. 因此, 我们称这为"
      (Em "部分聚焦") ", 这也反映在记号" (S (floor A)) "中. 部分聚焦的一个有趣性质在于, 那些已经变成公理的右规则又变回了右规则!")
   (P "将这个想法补充完整: 负类型的消息序列对应于" (Em "部分左聚焦") "! 我们在这里使用一个新的记号, 将单个后件"
      (S (: z C)) "写作" $delta "."
      (Rules*
       (list '(infer (_ (sf send) L) (⊢ (Δ (: x A)) (:: (blue (ap send x (bar M))) δ))
               (⊢ (Δ (floor A)) (:: (blue (bar M)) δ))))
       (list '(infer &L (⊢ (Δ (floor (& (_ (set (: ℓ A_ℓ)) (∈ ℓ L))))) (:: (blue (k (bar M))) δ))
               (⊢ (Δ (floor A_k)) (:: (blue (bar M)) δ)))
             '(infer ⊸L (⊢ (Δ (: y A) (floor (⊸ A B))) (:: (blue (paren y (bar M))) δ))
               (⊢ (Δ (floor B)) (:: (blue (bar M)) δ))))
       (list '(infer id_L (⊢ ((floor A)) (:: (blue x^) (: x^ A)))))))
   (Sec "15.6" "模式匹配")
   (P "除了消息的序列之外, 我们也改变了延续, 使得它们可以接收并区分整个消息序列. 这看起来比消息序列自身更为复杂, "
      "因为模式可以嵌套, 并且可以以不同的次序和不同的深度出现. 为了允许这一点, 我们定义" (Em "投影")
      "操作, 它从复杂的模式匹配中筛选出各个情形.")
   (P "我们或许会猜想, 既然消息序列对应于 (部分) 聚焦, 那么模式匹配就将对应于 (部分) 反演. "
      "这并不牵强, 因为相应的逻辑联结词的确是可逆的!")
   (P "我们从左边开始. {译注: 原文写作" (Q "on the right") ", 但这里以及紧接着的规则都是左反演的规则, 应为笔误.}"
      (Rules '(infer (_ (sf recv) L) (⊢ (Δ (: x A)) (:: (blue (ap recv x (bar K))) δ))
               (⊢ (Δ) (A) (:: (blue (bar K)) δ))))
      "判断形式" (S (⊢ (Δ) (A) (:: (bar K) δ))) "受到左侧反演的记号" (S (⊢ (Δ) (ord Ω) C))
      "的启发. 在消息序列的情形下, 有序的反演上下文" (S Ω) "将总是只含单个元素.")
   (P "我们以如下方式构造规则: 判断" (S (⊢ (Δ) (A) (:: (blue (bar K)) δ))) "以及之后的" (S (⊢ (Δ) (: (blue (bar K)) A))) "中的"
      (S (bar K)) "不能为空. 这排除了对于所接收的某条 (良类型的) 消息没有分支的情形.")
   (P "这次我们从合取开始. 当前件是" (S (⊗ A B)) "时, 我们需要接收一条类型为" $A "的信道, 然后" $B
      "必须与余下的延续相匹配."
      (Rules '(infer ⊗L (⊢ (Δ) ((⊗ A B)) (:: (blue (bar K)) δ))
               (⊢ (Δ (: y A)) (B) (:: (blue (＠ (bar K) (paren y ＿))) δ))))
      "只有在所有模式都是序对时投影才有定义, 并且只有在投影" (S (＠ (bar K) (paren y ＿)))
      "非空时规则才能应用. 投影还用" $y "实例化模式中绑定的变量, 使得" (S (＠ (bar K) (paren y ＿)))
      "中的所有分支都使用同一个变量. " (S (: y A)) "被添加到前件中而不是有序上下文中, 这一事实背离了通常的反演, "
      "但对于强制与消息序列 (而不是树) 相匹配来说很重要."
      (MB+ (STab "left center left left"
                 (list '(alt (⇒ (paren z (bar M)) (P z)) (bar K)) "@" '(paren y ＿) '(alt (⇒ (= (bar M)) (P y)) (＠ (bar K) (paren y ＿))))
                 (list '(⇒ (paren z (bar M)) (P z)) "@" '(paren y ＿) '(⇒ (= (bar M)) (P y)))
                 (list '(bar K) "@" '(paren y ＿) "其他情况下无定义")))
      "这里我们将" (S (alt (⇒ (bar M) P) ·)) "缩写为" (S (⇒ (bar M) P))
      ". 因为我们希望语言仍然是确定性的, 所以在单位类型处必须只有单个分支, 并且我们回到通常的进程定型判断."
      (Rules '(infer 𝟏L (⊢ (Δ) (𝟏) (:: (blue (bar K)) δ)) (⊢ (Δ) (:: (blue (＠ (bar K) ())) δ))))
      (MB+ (STab "left center left left"
                 (list '(paren (⇒ () P)) "@" '() '(= P))
                 (list '(bar K) "@" '() "其他情况下无定义"))))
   (P "最后我们来看内部选择. 模式必须全都以标签开头, 所以我们投影到内部选择的每个标签上. "
      "{译注: 原文这里两次都写作外部选择 (external choice), 但规则是关于" (S ⊕) "的, 应为笔误.}"
      (Rules '(infer ⊕L (⊢ (Δ) ((⊕ (_ (set (: ℓ A_ℓ)) (∈ ℓ L)))) (:: (blue (bar K)) δ))
               (⊢ (Δ) (A_ℓ) (:: (blue (＠ (bar K) (ℓ ＿))) δ))
               (paren (∀ (∈ ℓ L)))))
      "如果" (S (＠ (bar K) (ℓ ＿))) "为空, 那么这意味着模式中没有考虑到标签" (S ℓ)
      ", 尽管本应考虑到. 在这种情形下, 我们将无法完成定型推导, 因为其他规则" (S ⊗L) ", " (S 𝟏L) "和"
      (S (^ "cont/var" +)) " (见下文) 都要求延续具有至少一个分支. {译注: 原文这里的" (S ⊗L) "写作" (S ⊕L)
      ", 应为笔误.} 此外, 我们强制所有分支都以" $L "中的标签开头. 后面这个条件对于进展和保持来说并非严格必要, "
      "但它保留了与逻辑推理规则的联系."
      (MB+ (STab #:attr* '((columnspacing "0.8em 0.8em 0.8em 1.5em")) "left center left left left"
                 (list '(paren (alt (⇒ (ℓ (bar M)) P) (bar K))) "@" '(ℓ ＿) '(alt (⇒ (= (bar M)) P) (paren (＠ (bar K) (ℓ ＿)))) "")
                 (list '(paren (alt (⇒ (k (bar M)) P) (bar K))) "@" '(ℓ ＿) '(= (＠ (bar K) (ℓ ＿)))
                       (Txt "对于" (S (≠ k ℓ)) "且" (S (∈ k L))))
                 (list '(paren ·) "@" '(ℓ ＿) '(= ·) "")
                 (list '(bar K) "@" '(ℓ ＿) "其他情况下无定义" ""))))
   (P "当模式由带有单个变量的单个分支构成时, 就出现了最后一种情形. 我们只需回到通常的定型判断."
      (Rules '(infer (^ "cont/var" +) (⊢ (Δ) (A) (:: (blue (paren (⇒ x^ (P x^)))) δ))
               (⊢ (Δ (: x^ A)) (:: (blue (P x^)) δ))))
      "这条规则也标志着与完全反演的一个差别: " $A "不需要是负类型.")
   (P "我们展示负类型上右反演的其余规则, 而不作更多讨论, 因为我们已经见到了所有必要的想法."
      (Rules* (list '(infer recv_R (⊢ (Δ) (:: (blue (ap recv x (bar K))) (: x A))) (⊢ (Δ) (: (blue (bar K)) A))))
              (list '(infer ⊸R (⊢ (Δ) (: (blue (bar K)) (⊸ A B)))
                      (⊢ (Δ (: y A)) (: (blue (＠ (bar K) (paren y ＿))) B)))
                    '(infer &R (⊢ (Δ) (: (blue (bar K)) (& (_ (set (: ℓ A_ℓ)) (∈ ℓ L)))))
                      (⊢ (Δ) (: (blue (＠ (bar K) (ℓ ＿))) A_ℓ))
                      (paren (∀ (∈ ℓ L)))))
              (list '(infer (^ "cont/var" -) (⊢ (Δ) (: (blue (paren (⇒ x^ (P x^)))) A))
                      (⊢ (Δ) (:: (blue (P x^)) (: x^ A)))))))
   (Sec "15.7" "消息序列的动态语义")
   (P "我们可以直接在扩展的句法上给出消息序列和一般模式匹配的动态语义. 这里我们采取一种不同的方法, "
      "其中动态语义由到SAX核心语言的翻译来定义. 这个翻译必须为消息序列的中间部分创建新鲜的信道, "
      "并且必须将复杂的模式分解为简单模式的嵌套匹配.")
   (P "翻译是类型导向的, 所以我们以元层次的函数" (S (= (ap (^ send *) (: x A) (bar M)) P)) "来翻译" (S (ap send x (bar M)))
      ", 其中" $P "只使用简单消息. 类似地, " (S (ap recv x (bar K))) "由" (S (= (ap (^ recv *) (: x A) (bar K)) P))
      "翻译. 我们牢记下列性质 (它们会成为定理), 其中结论在原来的SAX系统中定型."
      (Ol (Li "如果" (S (⊢ (Δ) (:: (blue (ap send x (bar M))) (: x A)))) ", 那么" (S (⊢ (Δ) (:: (blue (paren (ap (^ send *) (: x A) (bar M)))) (: x A)))) ".")
          (Li "如果" (S (⊢ (Δ (: x A)) (:: (blue (ap send x (bar M))) δ))) ", 那么" (S (⊢ (Δ (: x A)) (:: (blue (paren (ap (^ send *) (: x A) (bar M)))) δ)))
              ". {译注: 原文结论中漏掉了前件" (S (: x A)) ".}")
          (Li "如果" (S (⊢ (Δ (: x A)) (:: (blue (ap recv x (bar K))) δ))) ", 那么" (S (⊢ (Δ (: x A)) (:: (blue (paren (ap (^ recv *) x (bar K)))) δ))) ".")
          (Li "如果" (S (⊢ (Δ) (:: (blue (ap recv x (bar K))) (: x A)))) ", 那么" (S (⊢ (Δ) (:: (blue (paren (ap (^ recv *) x (bar K)))) (: x A)))) "."))
      "我们必须推广这些性质以谈论部分聚焦, 这留作练习."
      (Defs*
       (list '(ap (^ send *) (: x (⊕ (set (: ℓ A_ℓ)))) (k (bar M))) '= '(seq (← x^ (ap (^ send *) (: x^ A_k) (bar M))) (ap send x (k x^))))
       (list '(ap (^ send *) (: x (⊗ A B)) (paren y (bar M))) '= '(seq (← x^ (ap (^ send *) (: x^ B) (bar M))) (ap send x (paren y x^))))
       (list '(ap (^ send *) (: x 𝟏) ()) '= '(ap send x ()))
       (list '(ap (^ send *) (: x A) x^) '= '(ap fwd x x^)))
      (Defs*
       (list '(ap (^ send *) (: x (& (set (: ℓ A_ℓ)))) (k (bar M))) '= '(seq (← x^ (ap send x (k x^))) (ap (^ send *) (: x^ A_k) (bar M))))
       (list '(ap (^ send *) (: x (⊸ A B)) (paren y (bar M))) '= '(seq (← x^ (ap send x (paren y x^))) (ap (^ send *) (: x^ B) (bar M))))
       (list '(ap (^ send *) (: x A) x^) '= '(ap fwd x^ x)))
      (Defs*
       (list '(ap (^ recv *) (: x (⊕ (_ (set (: ℓ A_ℓ)) (∈ ℓ L)))) (bar K)) '= '(ap recv x (_ (⇒ (ℓ x^) (ap (^ recv *) (: x^ A_ℓ) (＠ (bar K) (ℓ ＿)))) (∈ ℓ L))))
       (list '(ap (^ recv *) (: x (⊗ A B)) (bar K)) '= '(ap recv x (⇒ (paren y x^) (ap (^ recv *) (: x^ B) (＠ (bar K) (paren y ＿))))))
       (list '(ap (^ recv *) (: x 𝟏) (bar K)) '= '(ap recv x (⇒ () (＠ (bar K) ()))))
       (list '(ap (^ recv *) (: x A) (⇒ x^ (P x^))) '= '(P x)))
      (Defs*
       (list '(ap (^ recv *) (: x (& (_ (set (: ℓ A_ℓ)) (∈ ℓ L)))) (bar K)) '= '(ap recv x (_ (⇒ (ℓ x^) (ap (^ recv *) (: x^ A_ℓ) (＠ (bar K) (ℓ ＿)))) (∈ ℓ L))))
       (list '(ap (^ recv *) (: x (⊸ A B)) (bar K)) '= '(ap recv x (⇒ (paren y x^) (ap (^ recv *) (: x^ B) (＠ (bar K) (paren y ＿))))))
       (list '(ap (^ recv *) (: x A) (⇒ x^ (P x^))) '= '(P x)))
      "{译注: 在原文中, " (S (^ recv *)) "的四个递归调用的信道都写作" $x "而不是绑定的延续信道" (S x^)
      ", 应为笔误. 另外, 原文第二行中的" (S (paren (: x^ B))) "写作" (S x^_B) ".}")))
