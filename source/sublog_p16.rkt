#lang racket
(provide sublog_p16)
(require "sublog_defs.rkt")
(use-rules! processes)
(define (Grammar . row*)
  (MB+ (apply STab #:attr* '((columnspacing "0.8em 0.5em 0.5em 1.5em"))
              "left right center left left" row*)))
(define (Steps* . row*)
  (MB+ (apply STab #:attr* '((columnspacing "0.8em 0.8em 1.5em"))
              "left center left left" row*)))
(define (Brace x label)
  (Munder (Munder (->math x) (Mo "&UnderBrace;" #:attr* '((stretchy "true")))) (Mtext label)))
(define sublog_p16
  (list
   (Ch "16" "期值")
   (Meta "Frank Pfenning" "2023年11月2日")
   (Sec "16.1" "引论")
   (P "在许多方面, 消息传递并发与共享内存并发之间的边界是流动的. 我们可以认为消息传递语言是使用共享内存实现的, "
      "或者认为共享内存表示在线程之间传递的消息. 到目前为止, 我们采取的是通信的消息传递观点, 现在我们将采取共享内存的观点.")
   (P "共享内存有若干种形式. 我们力求找到恰当的抽象层次, 以保留与逻辑的紧密联系, 并且也阐明与消息传递的对应. 原来, "
      (Em "期值") " (future) " (Cp "halstead85") " 恰好完美契合. 它们最初是为Lisp这种动态类型语言开发的, "
      "但与静态定型完全相容 " (Cp "pruiksma22" "somayyajula22" "somayyajula23") ".")
   (P "什么是期值? 考虑函数式语言中的构造"
      (MS (= (ap (bf let) x) (ap (bf future) e_1 (bf in) (e_2 x))))
      "其想法是, " (S (ap (bf future) e_1)) "立即返回一个" (Em "承诺") $p ". 然后我们并行地求值" (S e_1) "和" (S (e_2 p))
      ". 如果" (S (e_2 p)) "的求值需要" $p "的值, 那么它就会阻塞, 直到" (S e_1)
      "的求值通过提供一个值而兑现了承诺, 于是" (S (e_2 p)) "可以继续.")
   (P "与消息传递的类比应该是清楚的: 承诺充当了" (S e_1) "和" (S e_2)
      "之间的通信信道. 我们将期值想成是一个指定的共享内存位置, 最终可以在那里找到承诺的值. 这种观点有若干优势. 首先, "
      "它相当接近于实现. 其次, 它相当自然地适合于" (Em "顺序的")
      "实现, 而这在消息传递之下不那么明显. 最后, 它允许我们形式地研究与消息传递的联系 " (Cp "pfenning23") ".")
   (P "虽然期值本质上并不是亚结构的 (当初构想它时当然也不是如此), 但事实证明已经有人提出了一个亚结构的版本 "
      (Cp "blelloch99") ", 并且它在渐近复杂度上可以比非线性的期值更具优势. 我们在本讲中的发展从线性的版本开始, "
      "然后通过添加结构类型对其加以推广.")
   (P "这种形式的共享内存是" (Em "一次写入的") "共享内存: 一旦写入, 它就可以被多个消费者读取, 但不能被修改. "
      "允许修改将需要一种具有可变共享内存的命令式语言. 这样的语言 (或者命令式宿主语言中的库) 当然存在 "
      "(例如包括Halstead最初的Multilisp), 而其中的程序要通过外部的手段来进行推理. 例如, 我们或许想要使用并发分离逻辑 "
      (Cp "brookes07" "ohearn07" "jung18") " 对Rust程序进行推理, 这是一种亚结构逻辑, 但与我们一直在讨论的那些属于不同的类型. "
      "在这种情形下, 编程语言与逻辑并非由证明即程序的对应联系起来.")
   (Sec "16.2" "重新解释SAX: 正类型")
   (P "根本的想法在于, 相继式中的每个变量都代表一个内存地址. 一个进程" $P "从前件中的地址读取, 并写入到标记后件的地址."
      (MS (⊢ (,(Brace '(cm (: x_1 A_1) ... (: x_n A_n)) "读")) (:: P ,(Brace '(paren (: x A)) "写"))))
      "如果一切都是线性的, 那么进程" $P "应该一定会从所有的" (S x_i) "读取, 并且写入到" $x
      ". 然而, 在有递归的情况下, 单凭类型系统并不能保证这一点, 我们需要一些额外的推理 " (Cp "somayyajula22") ".")
   (P "在消息传递之下, 类型" $A "描述了所交换的消息的类型. 在这里, 它描述了内存单元的内容. "
      "先前的延续信道现在变成了更多数据的地址. 切现在分配一个新的共享单元, 而恒等则将一个单元的内容移动到另一个单元. "
      "我们首先关注正类型."
      (Grammar
       (list "值" 'V '::= '(k x) '(paren ⊕))
       (list "" "" 'alt '(paren x_1 x_2) '(paren ⊗))
       (list "" "" 'alt '() '(paren 𝟏))
       (list "延续" 'K '::= '(_ (⇒ (ℓ x) (P_ℓ x)) (∈ ℓ L)) '(paren ⊕))
       (list "" "" 'alt '(paren (⇒ (paren x_1 x_2) (P x_1 x_2))) '(paren ⊗))
       (list "" "" 'alt '(paren (⇒ () P)) '(paren 𝟏))
       (list "进程" 'P '::= '(seq (← x (P x)) (Q x)) 'cut)
       (list "" "" 'alt '(ap move x y) 'id)
       (list "" "" 'alt '(ap write x V) "")
       (list "" "" 'alt '(ap read x K) "")
       (list "" "" 'alt '(ap call p x y_1 ... y_n) ""))
      "在运行时, 我们将诸如" (S (k a)) "的带标签的值想成是由标签" $k "和地址" $a "构成的序对, 将值" (S (paren a_1 a_2))
      "想成是地址" (S a_1) "和" (S a_2) "的序对, 而将" (S ()) "想成是单位值. 延续基于从内存中读取的值进行分支.")
   (P "我们已将" (S send) "和" (S recv) "替换为" (S write) "和" (S read)
      ". 而且, 我们不是在信道之间转发, 而是将一个内存位置的内容移动到另一个.")
   (P "正类型的静态语义和动态语义都是直接的."
      (Rules* (list '(infer ⊕X (⊢ ((: y A_k)) (:: (blue (ap write x (k y))) (: x (⊕ (_ (set (: ℓ A_ℓ)) (∈ ℓ L))))))
                      (∈ k L)))
              (list '(infer ⊕L (⊢ (Δ (: x (⊕ (_ (set (: ℓ A_ℓ)) (∈ ℓ L))))) (:: (blue (ap read x (_ (⇒ (ℓ y) (Q_ℓ y)) (∈ ℓ L)))) δ))
                      (⊢ (Δ (: y A_ℓ)) (:: (blue (Q_ℓ y)) δ))
                      (paren (∀ (∈ ℓ L)))))
              (list '(infer ⊗X (⊢ ((: x_1 A) (: x_2 B)) (:: (blue (ap write x (paren x_1 x_2))) (: x (⊗ A B))))))
              (list '(infer ⊗L (⊢ (Δ (: x (⊗ A B))) (:: (blue (ap read x (⇒ (paren x_1 x_2) (Q x_1 x_2)))) δ))
                      (⊢ (Δ (: x_1 A) (: x_2 B)) (:: (blue (Q x_1 x_2)) δ))))
              (list '(infer (adj 𝟏 X) (⊢ () (:: (blue (ap write x ())) (: x 𝟏))))
                    '(infer 𝟏L (⊢ (Δ (: x 𝟏)) (:: (blue (ap read x (⇒ () Q))) δ)) (⊢ (Δ) (:: (blue Q) δ)))))
      "{译注: 原文的" (S ⊕L) "中, 结论的进程写作" (S (ap read k)) "而不是" (S (ap read x)) ", 后件写作" (S (paren (: z C)))
      ", 并且前提漏掉了后件; " (S ⊗L) "中, 结论的" (S (: x (⊗ A B))) "写作" (S (: x_1 (⊗ A B))) ", " (S read) "写作"
      (S recv) ". 这些都应为笔误.}")
   (P "切和恒等与相继式演算相比没有改变."
      (Rules '(infer id (⊢ ((: y A)) (:: (blue (ap move x y)) (: x A))))
             '(cut Δ Δ^ x P Q A δ))
      "动态语义依赖于从消息传递的设定中沿用下来的" (S (▷ V K)) "操作. 然而, 我们将位于地址" $a "处的包含值" $V
      "的内存单元 (写作" (S (cell a V)) ") 与进程区分开来. 这将给予我们诸如这样的性质: 一个格局是" (Em "终")
      "格局, 如果它只包含内存单元而不包含进程."
      (Steps*
       (list '(proc (seq (← x (P x)) (Q x))) '⟶ '(cm (proc (P a)) (proc (Q a))) (Txt "(" $a "新鲜)"))
       (list '(cm (cell b V) (proc (ap move a b))) '⟶ '(cell a V) "")
       (list '(proc (ap write a V)) '⟶ '(cell a V) "")
       (list '(cm (cell a V) (proc (ap read a K))) '⟶ '(proc (▷ V K)) "")
       (list '(proc (ap call p a b_1 ... b_n)) '⟶ '(proc (P a b_1 ... b_n))
             (Txt "对于" (S (∈ (= (ap p x y_1 ... y_n) (P x y_1 ... y_n)) Σ)))))
      (Steps*
       (list '(▷ (k a) (_ (⇒ (ℓ x) (P_ℓ x)) (∈ ℓ L))) '= '(P_k a) '(paren (∈ k L)))
       (list '(▷ (paren a_1 a_2) (⇒ (paren x_1 x_2) (P x_1 x_2))) '= '(P a_1 a_2) "")
       (list '(▷ () (⇒ () P)) '= 'P ""))
      "这里是一个我们已经可以编写的简单程序, 它将一个列表反转."
      (Cd "type bin = +{'b0 : bin, 'b1 : bin, 'e : 1}
type list = +{'cons : bin * list, 'nil : 1}

proc rev (R : list) (L : list) (K : list) =
   read L ( 'cons(p) => read p ((x,L') =>
               p' : bin * list <- write p' (x,K) ;
               K' : list <- write K' 'cons(p') ;
               call rev R L' K')
          | 'nil(u) => read u (() =>
               move R K) )

proc reverse (R : list) (L : list) =
   u : 1 <- write u () ;
   K : list <- write K 'nil(u) ;
   call rev R L K")
      "{译注: 原文中的递归调用写作" (C "call R L' K'") ", 漏掉了" (C "rev") "; " (C "write K 'nil(u)") "写作"
      (C "write K 'nil()") ", 没有使用" (C "u") ".} "
      "使用消息序列的等价物, 这可以更加紧凑" -- "我们将在下一讲中回到这一点.")
   (Sec "16.3" "重新解释SAX: 负类型")
   (P "到目前为止, 事情的结果正如人们可能预期的那样: 在正类型上, 接收变成读, 发送变成写. 负类型则带来了一个意外, 因为"
      (Em "后件上的每个动作都是写!") " 这意味着单元不再只包含小的值" $V
      ", 它们还必须包含延续. 我们稍后就会将其写出来. 但首先是规则: 右规则写, 左规则 (即使是以公理的形式) 读."
      (Rules* (list '(infer &R (⊢ (Δ) (:: (blue (ap write x (_ (⇒ (ℓ y) (P_ℓ y)) (∈ ℓ L)))) (: x (& (_ (set (: ℓ A_ℓ)) (∈ ℓ L))))))
                      (⊢ (Δ) (:: (blue (P_ℓ y)) (: y A_ℓ)))
                      (paren (∀ (∈ ℓ L)))))
              (list '(infer &X (⊢ ((: x (& (_ (set (: ℓ A_ℓ)) (∈ ℓ L))))) (:: (blue (ap read x (k y))) (: y A_k)))
                      (∈ k L)))
              (list '(infer ⊸R (⊢ (Δ) (:: (blue (ap write x (⇒ (paren x_1 x_2) (P x_1 x_2)))) (: x (⊸ A B))))
                      (⊢ (Δ (: x_1 A)) (:: (blue (P x_1 x_2)) (: x_2 B)))))
              (list '(infer ⊸X (⊢ ((: x_1 A) (: x (⊸ A B))) (:: (blue (ap read x (paren x_1 x_2))) (: x_2 B))))))
      "{译注: 原文" (S &R) "的进程漏掉了下标" (S (∈ ℓ L)) ".}")
   (P "让我们更仔细地看看线性函数的含义. " (S (ap write a (⇒ (paren x_1 x_2) (P x_1 x_2)))) "会将延续"
      (S (⇒ (paren x_1 x_2) (P x_1 x_2))) "写入到位于地址" $a "处的单元.")
   (P "反过来, " (S (ap read a (paren a_1 a_2))) "会读取延续, 并将" (S a_1) "和" (S a_2) "传递给它, 其中" (S (: a_1 A))
      "是函数的" (Q "实参") ", 而" (S (: a_2 B)) "是结果的目的地.")
   (P "我们的句法现在是:"
      (Grammar
       (list "值" 'V '::= '(k x) '(paren ⊕ &))
       (list "" "" 'alt '(paren x_1 x_2) '(paren ⊗ ⊸))
       (list "" "" 'alt '() '(paren 𝟏))
       (list "延续" 'K '::= '(_ (⇒ (ℓ x) (P_ℓ x)) (∈ ℓ L)) '(paren ⊕ &))
       (list "" "" 'alt '(paren (⇒ (paren x_1 x_2) (P x_1 x_2))) '(paren ⊗ ⊸))
       (list "" "" 'alt '(paren (⇒ () P)) '(paren 𝟏))
       (list "可存储者" 'S '::= '(alt V K) "")
       (list "进程" 'P '::= '(seq (← x (P x)) (Q x)) 'cut)
       (list "" "" 'alt '(ap move x y) 'id)
       (list "" "" 'alt '(ap write x S) "")
       (list "" "" 'alt '(ap read x S) "")
       (list "" "" 'alt '(ap call p x y_1 ... y_n) ""))
      "与纯正类型相比, 动态语义也有微妙的变化. 我们添加下列两条, 而其余的保持不变."
      (Steps*
       (list '(proc (ap write a K)) '⟶ '(cell a K))
       (list '(cm (cell a K) (proc (ap read a V))) '⟶ '(proc (▷ V K)))))
   (P "我们以作为迭代的map作为例子. 首先是消息传递的版本."
      (Cd "type bin = +{'b0 : bin, 'b1 : bin, 'e : 1}
type list = +{'cons : bin * list, 'nil : 1}

type iter = &{'next : bin -o bin * iter, 'done : 1}

proc map (R : list) (i : iter) (L : list) =
  recv L ( 'cons(p) => recv p ((x,L') =>
              f : bin -o bin * iter <- send i 'next(f) ;
              p : bin * iter <- send f (x, p) ;
              recv p ((y, i') => R' <- call map R' i' L' ;
                                 q : bin * list <- send q (y, R') ;
                                 send R 'cons(q)))
         | 'nil(u) => recv u (() =>
              v : 1 <- send i 'done(v) ;
              send R 'nil(v)) )")
      "{译注: 原文中" (C "iter") "写作" (C "iterm") ", 并且倒数第二行漏掉了末尾的分号, 下面的版本也是如此.}")
   (P "为了将其转换为使用期值的程序, 正类型的发送/接收分别变成写/读, 而对于负类型这个对应则要调换过来. "
      "{译注: 原文写作" (Q "分别变成读/写") ", 应为笔误.}"
      (Cd "read L ( 'cons(p) => read p ((x,L') =>
            f : bin -o bin * iter <- read i 'next(f) ;
            p : bin * iter <- read f (x, p) ;
            read p ((y, i') => R' <- call map R' i' L' ;
                               q : bin * list <- write q (y, R') ;
                               write R 'cons(q)))
       | 'nil(u) => read u (() =>
            v : 1 <- read i 'done(v) ;
            write R 'nil(v)) )"))
   (Sec "16.4" "混合的线性/结构期值")
   (P "我们已经有了配方: 我们通过添加适当的移位来组合线性类型和结构类型. 上移本质上是负的, 而下移本质上是正的. "
      "我们已经为这些移位给进程指派了句法, 这里我们加以复用."
      (Grammar
       (list "值" 'V '::= '(k x) '(paren ⊕ &))
       (list "" "" 'alt '(paren x_1 x_2) '(paren ⊗ ⊸))
       (list "" "" 'alt '() '(paren 𝟏))
       (list "" "" 'alt '(ang x) '(paren ↓ ↑))
       (list "延续" 'K '::= '(_ (⇒ (ℓ x) (P_ℓ x)) (∈ ℓ L)) '(paren ⊕ &))
       (list "" "" 'alt '(paren (⇒ (paren x_1 x_2) (P x_1 x_2))) '(paren ⊗ ⊸))
       (list "" "" 'alt '(paren (⇒ () P)) '(paren 𝟏))
       (list "" "" 'alt '(paren (⇒ (ang x) (P x))) '(paren ↓ ↑))
       (list "可存储者" 'S '::= '(alt V K) "")
       (list "进程" 'P '::= '(seq (← x (P x)) (Q x)) 'cut)
       (list "" "" 'alt '(ap move x y) 'id)
       (list "" "" 'alt '(ap write x S) "")
       (list "" "" 'alt '(ap read x S) "")
       (list "" "" 'alt '(ap call p x y_1 ... y_n) ""))
      "在定型规则中, 我们只需酌情将发送和接收替换为写和读."
      (Rules* (list '(infer ↓R (⊢ (Δ_𝖲 (: y_𝖲 A_𝖲)) (:: (blue (ap write x_𝖫 (ang y_𝖲))) (: x_𝖫 (↓ A_𝖲))))))
              (list '(infer ↓L (⊢ (Δ (: x_𝖫 (↓ A_𝖲))) (:: (blue (ap read x_𝖫 (⇒ (ang y_𝖲) (Q y_𝖲)))) δ))
                      (⊢ (Δ (: y_𝖲 A_𝖲)) (:: (blue (Q y_𝖲)) δ))))
              (list '(infer ↑R (⊢ (Δ) (:: (blue (ap write x_𝖲 (⇒ (ang y_𝖫) (P y_𝖫)))) (: x_𝖲 (↑ A_𝖫))))
                      (⊢ (Δ) (:: (blue (P y_𝖫)) (: y_𝖫 A_𝖫)))))
              (list '(infer ↑L (⊢ (Δ_𝖲 (: x_𝖲 (↑ A_𝖫))) (:: (blue (ap read x_𝖲 (ang y_𝖫))) (: y_𝖫 A_𝖫))))))
      "{译注: 原文规则" (S ↓R) "的后件写作" (S (paren (:: x_𝖫 (↓ A_𝖲)))) ", 应为笔误.}")
   (P "在动态语义中, 变化稍微没有那么直接. 对于具有结构类型的地址, 我们需要在动态语义中创建" (Em "持久的单元") ". 我们用"
      (S (! (cell a_𝖲 S))) "来表示持久的单元. 这意味着当它被读取时, 它仍然留在格局中, 而不是被消耗掉. "
      "之前的规则保持原样, 假定所有的地址都是线性的. 此外, 我们还有:"
      (Steps*
       (list '(proc (ap write a_𝖲 S)) '⟶ '(! (cell a_𝖲 S)))
       (list '(cm (! (cell a_𝖲 S)) (proc (ap read a_𝖲 S^))) '⟶ '(proc (⋈ S S^)))
       (list '(cm (! (cell b_𝖲 S)) (proc (ap move a_𝖲 b_𝖲))) '⟶ '(! (cell a_𝖲 S))))
      "这里" (S (⋈ S S^)) "由" (S (▷ (= (⋈ K V) (⋈ V K) V) K)) "定义, 同时顾及正类型和负类型.")
   (P "作为一个例子, 考虑在带有共享二进制数的线性列表上的map. 我们用" (S (@ A m)) "表示模式(mode)为" $m "的类型, 并用"
      (S (adj (paren S) A_𝖲)) "表示" (S (↓ A_𝖲))
      ", 以示其作用域是共享的. 这段代码使用了一些复合值, 与消息序列类似. 我们将在下一讲中回到它们."
      (Cd "type bin[m] = +{'b0 : bin[m], 'b1 : bin[m], 'e : 1}
type bin_s = bin[S]
type list = +{'cons : (S)bin_s * list, 'nil : 1} % linear

proc map (R : list) (F : bin_s -> bin_s) (L : list) =
  read L ( 'cons(<x>,L') => y : bin_s <- read F (x, y) ;
                            R' <- call map R' F L' ;
                            write R 'cons(<y>,R')
         | 'nil() => write R 'nil() )")
      "当然, 也可以给予map其他的模式(mode).")))
