#lang racket
(provide sublog_p6)
(require "sublog_defs.rkt")
(use-rules! linear processes)
(define (Store arrow plus times)
  (MB+ (S (adj store_A = &))
       (curb (Lines `(adj (: ins (,arrow A store_A)) cm)
                    `(: del (adj ,plus (set (: none 𝟏) (: some (,times A store_A)))))))))
(define node:1 "proc node (s : store) (x : bin) (t : store) =\n")
(define sublog_p6
  (list
   (Ch "6" "线性消息传递II")
   (Meta "Frank Pfenning" "2023年9月14日")
   (Sec "6.1" "引论")
   (P "我们继续开发一种并发的线性消息传递语言. 在上一讲中, 我们只引入了下面的构造. 派生和转发对于任意类型都可行, "
      "其他的则适用于特定的类型. 动作是从提供者的视角来看待的."
      (CTable
       #:attr* '((cellpadding "4"))
       (Tr (Th "进程") (Th "动作") (Th "规则") (Th "类型"))
       (Row (S (seq (← x_A (P x)) (Q x))) "派生" (S cut) $A)
       (Row (S (ap fwd x y)) "转发" (S id) $A)
       (Row (S (seq (ap send x k) P)) (Span "发送标签" $k) (S ⊕R) (S (⊕ (_ (set (: ℓ A_ℓ)) (∈ ℓ L)))))
       (Row (S (ap recv x (_ (⇒ ℓ Q_ℓ) (∈ ℓ L)))) (Span "接收标签" $k) (S ⊕L) (S (⊕ (_ (set (: ℓ A_ℓ)) (∈ ℓ L)))))
       (Row (S (ap send x ())) "发送单位元" (S 𝟏R) (S 𝟏))
       (Row (S (ap recv x (⇒ () Q))) "接收单位元" (S 𝟏L) (S 𝟏))
       (Row (S (ap call p x y_1 ... y_n)) (Span "调用进程" $p) "" ""))
      "最后一个不与任何特定的类型相关联, 而是调用一个名为" $p "的已定义进程, 将" $x "和" (S (cm y_1 ... y_n))
      "传递给它. 递归就是这样进来的 (并且超出了线性逻辑的相继式演算), 因为这些进程可以是递归定义的.")
   (P "我们首先对上一讲的动态语义稍作重新表述, 认识到它是" (Em "线性推理") "的一种形式!")
   (Sec "6.2" "作为线性推理的动态语义")
   (P "我们在较早的一讲中提到, 线性推理提供了一种形式的" (Em "真并发")
      ", 因为借助CBA图, 我们实际上无法分辨独立的推理的顺序. 事实上, 上一讲的规则可以写成线性推理的形式, "
      "从而利用先前的观察" (Q "免费") "得到一个并发的语义.")
   (P "我们需要一个谓词, 比如说" (S proc) ", 使得" (S (proc P)) "是一个语义对象, 它表示一个处于状态" $P
      "的正在运行的进程. 今天, 我们把它们称为" (Em "对象") "而不是命题, 因为我们已经征用了命题来表示类型! 我们现在将信道写成"
      $a ", " $b "和" $c ", 因为这样的信道在运行时替换程序中的变量. 它们就像变量一样被定型. 语义对象的整个收集构成一个"
      (Em "格局") (S 𝒞) ", 其中的顺序是无关紧要的."
      (Rules '(infer #f (proc Q) (proc (ap send a ())) (proc (ap recv a (⇒ () Q)))))
      "回忆一下, 这样的一条规则从线性状态中挑出两个相匹配的对象, 并将它们替换为结论. 类似地:"
      (Rules* (list '(infer #f (wide (proc P) (proc Q_k))
                      (proc (seq (ap send a k) P))
                      (proc (ap recv a (_ (⇒ ℓ Q_ℓ) (∈ ℓ L))))
                      (paren (∈ k L))))
              (list '(infer #f (wide (proc (P a)) (proc (Q a))) (proc (seq (← x_A (P x)) (Q x))) (paren (ap a "新鲜")))))
      "关于" $a "的新鲜性的条件有些成问题, 因为前提只匹配线性状态的一部分, 但" $a "在整个状态中必须是"
      (Em "全局新鲜的") ". 在更为技术性的层面上, 这对应于" (Em "存在量化")
      ", 但既然我们尚未讨论量词, 就先依赖于这个全局新鲜性条件.")
   (P "既然我们知道了动态语义" (Q "只是") "线性推理, 对于语义对象上的规则, 我们将回到从左到右的箭头记号. 我们实际上之前为线性推理引入过这个"
      (S (⟶ Δ Δ^)) ", 作为一种更方便的记号 (不要与为相继式前件中的信道定型的那个" (S Δ) "相混淆). 这里, 它会是"
      (S (⟶ 𝒞 𝒞^)) ".")
   (Sec "6.3" "为有限内部选择定型")
   (P "我们实际上只定义了二元内部选择的定型规则. 这里是有限和 (或者说: 有限数目的备选项之间的内部选择) 的规则."
      (Rules '(infer ⊕R (⊢ (Δ) (⊕ (_ (set (: ℓ A_ℓ)) (∈ ℓ L)))) (⊢ (Δ) A_k) (paren (∈ k L)))
             '(infer ⊕L (⊢ (Δ (⊕ (_ (set (: ℓ A_ℓ)) (∈ ℓ L)))) C) (⊢ (Δ A_ℓ) C) (paren (∀ (∈ ℓ L)))))
      "规则" (S ⊕L) "对于每个" (S (∈ ℓ L)) "有一个前提, 因而是有穷的. 添加进程项就产生了定型规则:"
      (Rules* (list '(infer ⊕R (⊢ (Δ) (:: (blue (seq (ap send x k) P)) (: x (⊕ (_ (set (: ℓ A_ℓ)) (∈ ℓ L))))))
                      (⊢ (Δ) (:: P (: x A_k)))
                      (paren (∈ k L))))
              (list '(infer ⊕L (⊢ (Δ (: x (⊕ (_ (set (: ℓ A_ℓ)) (∈ ℓ L))))) (:: (blue (ap recv x (_ (⇒ ℓ Q_ℓ) (∈ ℓ L)))) (: z C)))
                      (⊢ (Δ (: x A_ℓ)) (:: Q_ℓ (: z C)))
                      (paren (∀ (∈ ℓ L))))))
      "假定集合" $L "非空是方便的, 但空集在逻辑上当然不会有问题, 因为" (S (= 𝟎 (⊕ (set)))) ".")
   (Sec "6.4" "沿着信道发送信道")
   (P "Milner的" (S π) "演算 " (Cp "milner99") " 的一个特征是, 人们可以沿着信道发送信道, 从而改变进程之间相互连接的方式. "
      "在线性的设定下, 这样的协议是" (S (⊗ A B)) "和" (S (⊸ A B)) "的计算解释. 因为我们到目前为止处理的都是正类型, 所以我们从"
      (S (⊗ A B)) "开始. 首先, 让我们回顾并分析逻辑规则."
      (Rules '(⊗R Δ_1 Δ_2 A B)
             '(⊗L Δ^ A B C))
      "这两条规则之间的切归约是直接的"
      (Red '⟶_R
           '(as (⊢ (Δ^ Δ_1 Δ_2) C) (<== (cut_A (Δ_1 Δ_2) Δ^ (⊗ A B) C) (⊗R Δ_1 Δ_2 A B) (⊗L Δ^ A B C)))
           '(as (⊢ (Δ^ Δ_1 Δ_2) C)
             (<== (cut_A Δ_2 (Δ^ Δ_1) B C) _ (as (⊢ (Δ^ Δ_1 B) C) (<== (cut_A Δ_1 (Δ^ B) A C) _ (⊢ (Δ^ A B) C))))))
      "从进程的观点来看, 信道" (S (: x (⊗ A B))) "的提供者派生了两个进程, 一个提供" $A ", 另一个提供" $B ". 二者都将与" $x
      "原来的客户相连接. 有若干实用上的理由来选择下面这条备选的右规则, 这里也展示了以信道注解的版本."
      (Rules* (list '(⊗R* Δ A B)
                    '(infer (^ ⊗R *) (⊢ (Δ (: w A)) (: x (⊗ A B))) (⊢ (Δ) (: x B))))
              (list '(⊗L Δ^ A B C)
                    '(infer ⊗L (⊢ (Δ^ (: x (⊗ A B))) C) (⊢ (Δ^ (: y A) (: x B)) C))))
      "以规则" (S (^ ⊗R *)) "结尾的进程会沿着" (S (: x (⊗ A B))) "发送信道" (S (: w A)) ", 并继续提供" (S (: x B))
      ". 对这些进程复用发送/接收风格的句法, 我们得到:"
      (Rules* (list '(processes.⊗R* Δ x w P A B))
              (list '(processes.⊗L Δ^ x y Q z A B C)))
      "计算规则只是传递给定的信道."
      (MS (⟶ (cm (proc (seq (ap send a b) P)) (proc (ap recv a (⇒ y (Q y))))) (cm (proc P) (proc (Q b)))))
      "与标准的双前提版本" (S ⊗R) "相比, 这个使用" (S (^ ⊗R *))
      "的表述有一个很好的性质: 现在唯一派生新进程的规则是切规则. 并且, 每个构造 (发送或接收) 都具有单个延续, "
      "除了发送单位元, 它会终止一个进程.")
   (P "但是这种规则替换实际上可以吗? 我们应该检查 (a) " (S (^ ⊗R *)) "是可靠的, 其意义是我们可以使用" (S ⊗R)
      "来推导它, 以及 (b) 它是完全的, 其意义是我们可以使用它来推导" (S ⊗R)
      ". 这是一个有教益的练习, 所以你或许想要在继续读下去之前尝试一下.")
   (P "在一个方向上我们需要一个恒等, 在另一个方向上我们需要一个切. 如果我们为标准的双前提规则编造一种句法, "
      "那么我们可以将下面的推导翻译为小程序."
      (Rules '(as (⊢ (Δ A) (⊗ A B)) (<== (⊗R A Δ A B) (id A) _))
             '(<== (cut Δ_1 Δ_2 A (⊗ A B)) _ (as (⊢ (A Δ_2) (⊗ A B)) (⊗R* Δ_2 A B))))
      "用" (S (^ ⊗R *)) "全盘" (Em "取代") (S ⊗R) "的缺点是, 切消去在其通常的表述下不再成立. "
      "所以, 新的演算最容易通过翻译来证成, 就像我们在这里所做的那样. 或者, 人们可以表述一个备选的" (Q "切消去")
      "定理, 它允许某些满足子公式性质的切 (所谓的" (Em "分析性切") ") 保留在证明中. 我们不会在这里进一步探究这一点, "
      "因为它并不影响" MPass "语言的计算解释.")
   (Sec "6.5" "例子: 序列")
   (P "在函数式语言中, 使用列表往往是方便的. 在这里, 它们是具有某个任意类型" $A "的信道的序列, 但我们仍然称它们为列表."
      (MS (= list_A (⊕ (set (: nil 𝟏) (: cons (⊗ A list_A))))))
      "这个类型完全是正的, 所以消息仍然只从提供者流向客户. 我们可以定义与和中的备选项相对应的标准构造子. 因为" MPass
      "目前不支持多态, 所以我们限制于二进制数的列表. 应该清楚的是, 没有什么依赖于这个选择. 我们可以定义与" (S nil) "和"
      (S cons) "相对应的样板式构造子."
      (Cd "type list = +{'nil : 1, 'cons : bin * list}

proc nil (l : list) = send l 'nil ; send l ()
proc cons (l : list) (x : bin) (k : list) =
  send l 'cons ; send l x ; fwd l k")
      "一个标准的" (Em "函数式") "程序会将两个列表拼接起来. 我们可以用不同的方式来编写同样的程序. 在" (LstRef "6.1")
      "中, 我们展示了一个版本, 其中对于append的递归调用是一个" (Em "尾调用")
      " (这在函数式语言中通常是不可能的). 我们在每一行上都注解了这一行之后的进程延续的定型. 在文件"
      (C "lecture6.mps") "中还有一个append进程的测试用例.")
   ((Lst "6.1" MPass "中的append进程")
    (Cd "proc append (l : list) (k1 : list) (k2 : list) =
  recv k1 ( 'nil =>          % k1 : 1, k2 : list |- l : list
             recv k1 (() =>  % k2 : list |- l : list
             fwd l k2)
          | 'cons =>         % k1 : bin * list, k2 : list |- l : list
             send l 'cons ;  % k1 : bin * list, k2 : list |- l : bin * list
             recv k1 (x =>   % x : bin, k1 : list, k2 : list |- l : bin * list
             send l x ;      % k1 : list, k2 : list |- l : list
             call append l k1 k2) )"))
   (Sec "6.6" "外部选择")
   (P "我们现在来到负联结词, 从外部选择开始. 与内部选择类似, 我们也将外部选择推广到具有有限数目的备选项. 首先是纯逻辑的规则."
      (Rules '(infer &R (⊢ (Δ) (& (_ (set (: ℓ A_ℓ)) (∈ ℓ L)))) (⊢ (Δ) A_ℓ) (paren (∀ (∈ ℓ L))))
             '(infer &L (⊢ (Δ (& (_ (set (: ℓ A_ℓ)) (∈ ℓ L)))) C) (⊢ (Δ A_k) C) (paren (∈ k L))))
      "与内部选择的规则相反, 提供者必须准备好让客户选择一个合适的" (S (∈ k L))
      ". 我们还看到, 如果这两个证明以一个切相结合, 那么在这个情形下是" (Em "客户向提供者发送一个标签")
      ". 这是负类型的一个特征, 其右规则是可逆的, 因而不包含信息.")
   (P "因为外部选择与内部选择之间的对称性, 我们可以复用进程记号, 只需交换提供者与客户的角色."
      (Rules* (list '(infer &R (⊢ (Δ) (:: (blue (ap recv x (_ (⇒ ℓ P_ℓ) (∈ ℓ L)))) (: x (& (_ (set (: ℓ A_ℓ)) (∈ ℓ L))))))
                      (⊢ (Δ) (:: (blue P_ℓ) (: x A_ℓ)))
                      (paren (∀ (∈ ℓ L)))))
              (list '(infer &L (⊢ (Δ (: x (& (_ (set (: ℓ A_ℓ)) (∈ ℓ L))))) (:: (blue (seq (ap send x k) Q)) (: z C)))
                      (⊢ (Δ (: x A_k)) (:: Q (: z C)))
                      (paren (∈ k L)))))
      "此外, 动态语义中的同一条规则仍然适用, 不需要改变! 用我们的线性记号再次写出它, 仅供参考:"
      (MS (wide (⟶ (cm (proc (ap recv a (_ (⇒ ℓ P_ℓ) (∈ ℓ L)))) (proc (seq (ap send a k) Q))) (cm (proc P_k) (proc Q))) (paren (∈ k L)))))
   (Sec "6.7" "线性推出")
   (P "线性推出" (S (⊸ A B)) "与" (S (⊗ A B)) "是对称的: 提供者" (Em "接收") "一个类型为" $A
      "的信道, 而不是发送一个. 我们也以类似的方式改变相继式演算规则, 以避免规则" (S ⊸L) "具有多个前提."
      (Rules '(⊸R Δ A B)
             '(⊸L* Δ^ A B C))
      "我们直接转到进程指派, 将对于这些规则的逻辑上的研究留给作业2."
      (Rules* (list '(infer ⊸R (⊢ (Δ) (:: (blue (ap recv x (⇒ y (P y)))) (: x (⊸ A B))))
                      (⊢ (Δ (: y A)) (:: (blue P) (: x B)))))
              (list '(processes.⊸L* Δ^ x w Q z A B C)))
      "再一次地, 这个构造的计算规则已经存在: 张量的规则适用. 为了完整起见, 我们重新陈述它."
      (MS (⟶ (cm (proc (ap recv a (⇒ y (P y)))) (proc (seq (ap send a b) Q))) (cm (proc (P b)) (proc Q)))))
   (Sec "6.8" "例子: 存储服务器")
   (P "我们现在使用一个存储服务器的接口作为例子, 它结合了负类型 (外部选择和线性推出). 客户可以选择向存储中插入一个元素, "
      "或者从存储中删除一个元素. 在删除时, 如果存储中没有元素, 那么提供者以" (S none) "答复; 如果有一个元素, 那么提供者以"
      (S some) "后跟该元素来答复."
      (Store '⊸ '⊕ '⊗)
      "与序列一样, 在实现中我们将类型" $A "定为二进制数, 因为" MPass "目前不支持多态.")
   (P "我们的实现表现得像一个栈; 关于队列, 见作业3. 存储的状态由一列进程表示, 每个进程持有一个元素, 而最后一个是空的. "
      "我们首先定义这个空进程. 在插入的情形下, 我们必须以我们所接收到的元素启动一个" (C "node")
      "进程. 这个新存储的尾部必须再次是空的, 所以我们必须派生一个新的空进程."
      (Cd "proc empty (s : store) =
     recv s ( 'ins => recv s (x => e <- call empty e ;
                                   call node s x e )
            | 'del => send s 'none ; send s () )")
      "当接收到一条" (C "'del") "消息时, 我们以" (C "'none")
      "回应并终止. 为了保持存储服务的运行, 我们也可以改变类型并进行递归. 不过, 有了那样的改变, "
      "一个使用存储的进程就永远不能终止, 因为它所使用的存储永远不能终止. 所以我们就不得不给接口添加另一个选项来释放存储. "
      "然而, 由于线性性, 这只有在存储实际上为空时才能成功, 所以将其整合到删除之后的交互中似乎更好.")
   (P "对于一个节点进程, 我们以先前的值" $x "创建一个新的节点" $s^ ", 然后 (通过一个尾调用) 变成一个持有新的值" $y
      "的节点. 外部接口仍然是信道" $s ". 我们将过一遍这段代码, 以练习" (Em "类型导向的编程")
      ": 让类型来告知我们该如何选择. 类型在函数式编程中已经很有帮助了, 而线性性在这里的帮助甚至更大, 因为它进一步约束了我们的选择.")
   (P "我们从仅有头部开始, 展示对于节点的主体有效的定型判断."
      (Cd (string-append node:1 "     % (x : bin) (t : store) |- (s : store)"))
      "此时, 我们不能用" $x "或" $t "做任何有用的事情. 另一方面, " $s "的类型是标签" (S ins) "和" (S del)
      "之间的一个外部选择, 所以客户将会发送这两条消息之一. 我们写下这两个分支, 并注明第一个分支中的定型. 注意, 由于接收到了标签"
      (S ins) ", " $s "的类型已经从" (S store) "推进到了" (S (⊸ bin store)) "."
      (Cd (string-append node:1 "   recv s ( 'ins => ... % (x : bin) (t : store) |- (s : bin -o store)
          | 'del => ... )"))
      "从" $s "的类型, 我们可以看到仍然轮到客户, 这一次是向我们发送一个类型为" (S bin) "的信道 (比如说" $y
      "). 在接收到" $y "之后, 我们拥有信道" $y " (除了" $x "和" $t "之外), 而" $s "的类型已经循环了一整圈, 回到了"
      (S store) "."
      (Cd (string-append node:1 "   recv s ( 'ins => recv s (y =>  ...
                    % (y : bin) (x : bin) (t : store) |- (s : store)
          | 'del => ... )"))
      "此时, 我们似乎有不止一个选项. 我们可以将" $x "或" $y "插入到" $t "中. 或者, 我们可以创建一个持有" $x "且尾部为" $t
      "的新节点, 然后以" $y "进行递归. 让我们采取后者, 因为看起来它或许可以避免一连串插入级联地波及到节点链的末端. "
      "这个惯用法分配一个新的信道" $s^ ", 并派生一个提供该信道的新进程" (S node)
      " {译注: 原文此处写作" (S mode) ", 应为笔误.}. 因为我们将" $x "和" $t "传递给它, 所以它们从前件中消失, 并为" $s^ "所取代."
      (Cd (string-append node:1 "   recv s ( 'ins => recv s (y => s' <- call node s' x t ;
                    % (y : bin) (s' : store) |- (s : store)
          | 'del => ... )"))
      "此时, 我们可以对" (S (it node)) "做一次递归调用, 提供" $s ", 并持有值" $y ", 尾部为" $s^ "."
      (Cd (string-append node:1 "   recv s ( 'ins => recv s (y => s' <- call node s' x t ;
                                 call node s y s')
          | 'del => ... )"))
      "这就处理好了插入分支. 在删除分支中, 我们有下列类型:"
      (Cd (string-append node:1 "   recv s ( 'ins => recv s (y => s' <- call node s' x t ;
                                 call node s y s')
          | 'del =>
   % (x : bin) (t : store) |- (s : +{'none : 1, 'some : bin * store})
             ... )"))
      "因为我们持有一个元素" $x ", 所以我们必须以标签" (S some) "来回应."
      (Cd (string-append node:1 "     recv s ( 'ins => recv s (y => s' : store <- call node s' x t ;
                                   call node s y s')
            | 'del => send s 'some ;
               % (x : bin) (t : store) |- (s : bin * store)
            )"))
      "再一次地, 正类型" (S (⊗ bin store)) "意味着我们应该沿着" $s "发送一个类型为" (S bin) "的信道" --
      "在这个情形下就是我们所持有的元素 (" $x ")."
      (Cd (string-append node:1 "     recv s ( 'ins => recv s (y => s' : store <- call node s' x t ;
                                   call node s y s')
            | 'del => send s 'some ;
                      send s x ;
                      % (t : store) |- (s : store)
            )"))
      "此时我们从" $t "转发到" $s ", 因为" $t "表示栈的其余部分."
      (Cd (string-append node:1 "     recv s ( 'ins => recv s (y => s' : store <- call node s' x t ;
                                   call node s y s')
            | 'del => send s 'some ;
                      send s x ;
                      fwd s t )")))
   (P "我们可以将存储转换回列表, 只需递归地删除元素, 直到存储为空. 这一次我们只展示最终的代码, 但我们建议你像我们对" (S (it node))
      "进程所做的那样过一遍它."
      (Cd "proc store2list (l : list) (s : store) =
   send s 'del ;
   recv s ( 'none => recv s (() => send l 'nil ; send l ())
          | 'some => recv s (x => send l 'cons ; send l x ;
                     call store2list l s) )")
      "你可以在文件" (C "lecture6.mps") "中找到更多一些存储/列表程序的例子.")
   (Sec "6.9" "关于参数性的简短注记")
   (P "作为一个附带的评注, 这个多态类型的" (Em "结构") "版本"
      (Store '→ '+ '×)
      "保证了存储所返回的元素都在插入到空存储中的那些元素之中. 这是" (Em "参数性") " " (Cp "reynolds83")
      " 的一个应用. 然而, 存储可能会丢弃或复制元素. 线性类型"
      (Store '⊸ '⊕ '⊗)
      "加强了这一点: 所返回的元素必须是所插入的元素的一个" (Em "排列") ".")
   (P "我们还猜想 (但尚未证明) 在有序联结词的情形下, 我们可以保证队列或栈的行为.")
   (Sec "6.10" "总结")
   (P "我们分别在" (FigRef "6.1") "和" (FigRef "6.2") "中总结了" MPass "语言的静态语义 (定型规则) 和动态语义 (计算规则).")
   ((Fig "6.1" MPass "的静态语义")
    (Rules* (list '(processes.cut Δ Δ^ x P Q A (: z C))
                  '(processes.id x y A))
            (list '(infer 𝟏R (⊢ () (:: (blue (ap send x ())) (: x 𝟏))))
                  '(processes.𝟏L Δ x Q z C))
            (list '(infer ⊕R (⊢ (Δ) (:: (blue (seq (ap send x k) P)) (: x (⊕ (_ (set (: ℓ A_ℓ)) (∈ ℓ L))))))
                    (⊢ (Δ) (:: (blue P) (: x A_k)))
                    (paren (∈ k L))))
            (list '(infer ⊕L (⊢ (Δ (: x (⊕ (_ (set (: ℓ A_ℓ)) (∈ ℓ L))))) (:: (blue (ap recv x (_ (⇒ ℓ Q_ℓ) (∈ ℓ L)))) (: z C)))
                    (⊢ (Δ (: x A_ℓ)) (:: (blue Q_ℓ) (: z C)))
                    (paren (∀ (∈ ℓ L)))))
            (list '(processes.⊗R* Δ x w P A B))
            (list '(processes.⊗L Δ^ x y Q z A B C))
            (list '(infer &R (⊢ (Δ) (:: (blue (ap recv x (_ (⇒ ℓ P_ℓ) (∈ ℓ L)))) (: x (& (_ (set (: ℓ A_ℓ)) (∈ ℓ L))))))
                    (⊢ (Δ) (:: (blue P_ℓ) (: x A_ℓ)))
                    (paren (∀ (∈ ℓ L)))))
            (list '(infer &L (⊢ (Δ (: x (& (_ (set (: ℓ A_ℓ)) (∈ ℓ L))))) (:: (blue (seq (ap send x k) Q)) (: z C)))
                    (⊢ (Δ (: x A_k)) (:: (blue Q) (: z C)))
                    (paren (∈ k L))))
            (list '(infer ⊸R (⊢ (Δ) (:: (blue (ap recv x (⇒ y (P y)))) (: x (⊸ A B))))
                    (⊢ (Δ (: y A)) (:: (blue P) (: x B)))))
            (list '(processes.⊸L* Δ^ x w Q z A B C))))
   ((Fig "6.2" MPass "的动态语义")
    (MB (STab "left center left left"
              (list '(proc (seq (← x_A (P x)) (Q x))) '⟶ '(cm (proc (P a)) (proc (Q a))) '(paren (ap a "新鲜")))
              (list '(cm (proc (P b)) (proc (ap fwd a b))) '⟶ '(proc (P a)) "")
              (list '(cm (proc (ap fwd a b)) (proc (Q a))) '⟶ '(proc (Q b)) "")
              (list '(cm (proc (seq (ap send x k) P)) (proc (ap recv x (_ (⇒ ℓ Q_ℓ) (∈ ℓ L))))) '⟶ '(cm (proc P) (proc Q_k)) '(paren (∈ k L)))
              (list '(cm (proc (ap send x ())) (proc (ap recv x (⇒ () Q)))) '⟶ '(proc Q) "")
              (list '(cm (proc (seq (ap send a b) P)) (proc (ap recv a (⇒ y (Q y))))) '⟶ '(cm (proc P) (proc (Q b))) ""))))
   (P "{译注: " (FigRef "6.2") "中发送单位元的规则, 其右侧在原文中写作" $Q ", 应为" (S (proc Q)) ".}")))
