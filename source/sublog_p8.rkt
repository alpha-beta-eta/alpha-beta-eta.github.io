#lang racket
(provide sublog_p8)
(require "sublog_defs.rkt")
(use-rules! linear)
;(Interact P A B A^ B^ msg Q to-client?): provider and client before and after a message along a
(define (Interact P Q A B A^ B^ msg to-client?)
  (define after? (and A^ #t))
  (diagram 420 (if after? 215 145)
           (:math 100 15 #:w 120 P)
           (:math 320 15 #:w 120 Q)
           (:math 135 55 #:anchor "end" #:w 135 A)
           (:math 285 55 #:anchor "start" #:w 135 B)
           (:seg 145 55 275 55)
           (:math 210 43 '≤)
           (:math 210 65 'a)
           (:path (if to-client? "M 120 70 C 160 118 260 118 298 71" "M 300 70 C 260 118 160 118 122 71")
                  #:arrow? #t)
           (:math 210 120 #:w 120 msg)
           (if after?
               (G (:seg 100 70 100 178 #:arrow? #t #:dashed? #t)
                  (:seg 320 70 320 178 #:arrow? #t #:dashed? #t)
                  (:math 100 195 A^)
                  (:math 320 195 B^)
                  (:seg 122 195 298 195)
                  (:math 210 183 '≤)
                  (:math 210 205 'a))
               (G))))
(define (Types . row*) (MB+ (apply STab "right center left" row*)))
(define (Ext . x*) (: (S &) (curb (apply Lines x*))))
(define $x-mark '(blue (paren x)))
(define rule:⊕
  '(infer #f (≤ (⊕ (_ (set (: ℓ A_ℓ)) (∈ ℓ L))) (⊕ (_ (set (: k B_k)) (∈ k K))))
    (⊆ L K)
    (≤ A_ℓ (ap B_ℓ (paren (∀ (∈ ℓ L)))))))
(define rule:& '(infer #f (≤ (& (_ (set (: ℓ A_ℓ)) (∈ ℓ L))) (& (_ (set (: k B_k)) (∈ k K))))
                 (⊇ L K)
                 (≤ A_k (ap B_k (paren (∀ (∈ k K)))))))
(define rule:1 '(infer #f (≤ 𝟏 𝟏)))
(define rule:⊗ '(infer #f (≤ (⊗ A_1 A_2) (⊗ B_1 B_2)) (≤ A_1 B_1) (≤ A_2 B_2)))
(define rule:⊸ '(infer #f (≤ (⊸ A_1 A_2) (⊸ B_1 B_2)) (≤ B_1 A_1) (≤ A_2 B_2)))
(define rule:id '(infer id (⊢ ((: y A^)) (:: (blue (ap fwd x y)) (: x A))) (≤ A^ A)))
(define rule:⊗R*
  '(infer (^ ⊗R *) (⊢ (Δ (: y A^_1)) (:: (blue (seq (ap send x y) P)) (: x (⊗ A_1 A_2))))
    (≤ A^_1 A_1)
    (⊢ (Δ) (:: P (: x A_2)))))
(define rule:⊸L*
  '(infer (^ ⊸L *) (⊢ (Δ (: y A^_1) (: x (⊸ A_1 A_2))) (:: (blue (seq (ap send x y) P)) (: z C)))
    (≤ A^_1 A_1)
    (⊢ (Δ (: x A_2)) (:: P (: z C)))))
(define rule:call
  '(infer (sf call) (⊢ ((bar (: y_i B_i))) (:: (ap call f x (bar y_i)) (: x A)))
    (∈ (= (ap f (: x A^) (bar (paren (: y_i B^_i)))) P) Σ)
    (≤ B_i (ap B^_i (paren (∀ i))))
    (≤ A^ A)))
(define sublog_p8
  (list
   (Ch "8" "子类型")
   (Meta "Frank Pfenning" "2023年9月21日")
   (Sec "8.1" "引论")
   (P "到目前为止, 我们总是在一个预设之下工作, 即信道的提供者和客户就其类型达成一致. 这从根本上受到了逻辑中切规则的启发, "
      "并且对于确保所有消息都被恰当地理解, 它似乎也是必要的. 例如, 如果一个进程发送了一个标签, 而接收者期望的是一个信道, "
      "那么进展性质就会彻底失败.")
   (P "在这一讲中, 我们考虑是否能够放松这个限制, 而不违反进展和保持. 如果可以, 那么它或许会允许我们简化某些程序, "
      "或者在我们所写的程序的类型中捕获它们的更多性质.")
   (P "作为一个引导性的例子, 考虑下列两个类型."
      (Types (list 'nat '= '(⊕ (set (: zero 𝟏) (: succ nat))))
             (list 'pos '= '(⊕ (set (: succ nat)))))
      "{译注: 原文此处漏掉了两个" (S ⊕) ".} "
      "如果我们有一个提供者" (S (⊢ (-) (:: P (: n pos)))) "和一个客户" (S (⊢ ((paren (: n nat))) (:: Q -)))
      ", 那么不会出任何差错. " $P "把自己限制为以消息" (S succ) "开始, 而客户不必知晓这一点" --
      "它只是不会收到第一条消息" (S zero) "而已. 另一方面, 如果我们有" (S (⊢ (-) (:: P (: n nat)))) "和"
      (S (⊢ ((paren (: n pos))) (:: Q -))) ", 那么立刻就可能出差错, 因为" $P "可以发送" $Q "所不期望的标签" (S zero) ".")
   (P "我们这里考虑的子类型概念是由" (Ct "gay05") "发展的. 尽管底层的编程语言不同, 但结果本质上是相同的, "
      "只不过在他们的设定中, 发送者和接收者的角色与我们的是颠倒的.")
   (Sec "8.2" "消息被理解")
   (P "在消息传递的设定中, 子类型的关键是确保消息的接收者为它可能收到的每条消息都做好了准备. 从语义上说, 我们以这种方式定义子类型"
      (S (≤ A B)) ":"
      (Blockquote
       (P (Em "如果" (S (⊢ (Δ) (:: P (: a A)))) "并且" (S (≤ A B)) "并且" (S (⊢ (Δ^ (: a B)) (:: Q (: c C))))
              ", 那么沿着信道" $a "的每条消息都被接收者理解.")))
      "对于我们这里研究的目的来说, 我们希望关系" (S (≤ A B)) "尽可能大. 或者, 换一种说法, 如果" (S (≰ A B))
      ", 那么应该存在反例, 也就是沿着信道" $a "的一条不被接收者理解的消息. 所谓" (Q "不理解")
      ", 我们的意思是, 在上一讲的经过重构的规则中"
      (MS (⟶ (cm (proc (seq (ap send a m) P)) (proc (ap recv a K))) (cm (proc P) (proc (▷ m K)))))
      "运算" (S (▷ m K)) "是未定义的.")
   (P "为了看出什么样的子类型可能成立, 我们以一种粗略的方式走一遍类型保持和进展中的关键步骤. "
      "它们构成了在有子类型的情况下进展和保持的证明的核心. 这里重要的一点是逐个联结词地思考, "
      "这样它就是开放式的, 并且可以适配于其他语言.")
   (P "在我们进入细节之前, 有几个我们所期望的一般性质. 我们期望它们是" (Em "可容许的") ", 而不是原始的."
      (Ul (Li "子类型应该是自反的: 对于所有类型" $A ", " (S (≤ A A)) ". 这大致对应于恒等.")
          (Li "子类型应该是传递的: 如果" (S (≤ A B)) "且" (S (≤ B C)) ", 那么" (S (≤ A C)) ". 这大致对应于切.")
          (Li "右包摄应该是可容许的: 如果" (S (⊢ (Δ) (:: P (: a A)))) "且" (S (≤ A B)) ", 那么也有"
              (S (⊢ (Δ) (:: P (: a B)))) ".")
          (Li "左包摄应该是可容许的: 如果" (S (≤ A B)) "且" (S (⊢ (Δ (: b B)) (:: P (: c C)))) ", 那么"
              (S (⊢ (Δ (: b A)) (:: P (: c C)))) ".")))
   (P "我们现在建立一集规则, 它们允许我们得出判断" (S (≤ A B)) ".")
   (P "基于语义定义, 我们可以立刻说出一件事: 如果" $A "和" $B "的顶层类型构造子不同, 那么就不应该有得出"
      (S (≤ A B)) "的规则. 例如, " (S (≰ 𝟏 (⊗ A B))) ", 以及" (S (≰ (⊸ A B) (⊕ (_ (set (: ℓ A_ℓ)) (∈ ℓ L)))))
      ". 在所有这些情形中, 沿着信道发送的消息都不会被接收者理解.")
   (Sec "8.3" "内部选择与单位类型")
   (P "正如引论中的例子所暗示的, " (S (≤ (⊕ (_ (set (: ℓ A_ℓ)) (∈ ℓ L))) (⊕ (_ (set (: k B_k)) (∈ k K))))) "要求" $L "中的每个标签也必须在"
      $K "中. 这是因为提供者会沿着信道" $a "发送某个" (S (∈ ℓ L)) ", 所以接收者必须为它做好准备. 但这还不太充分: 在标签"
      (S (∈ ℓ L)) "被发送之后, 两个进程仍然会沿着" $a "连接着, 但现在提供者将具有类型" (S A_ℓ) ", 而客户具有类型"
      (S B_ℓ) ", 所以其中一个必须是另一个的子类型. 用图来表示:"
      (Interact (Span "提供者" $P) (Span "客户" $Q) '(⊕ (_ (set (: ℓ A_ℓ)) (∈ ℓ L))) '(⊕ (_ (set (: k B_k)) (∈ k K)))
                'A_ℓ 'B_ℓ '(ap send a ℓ) #t)
      "由此我们提取出规则"
      (Rules rule:⊕)
      "我们还无条件地有" (S (≤ 𝟏 𝟏)) ", 因为信道" $a "被关闭了."
      (Interact "提供者" "客户" '𝟏 '𝟏 #f #f '(ap send a ()) #t)
      "对应的规则"
      (Rules rule:1)
      "没有前提, 因为单位消息关闭了信道.")
   (P "此时我们已经可以展示一些例子. 因为类型定义是等价递归的, 所以我们直接展开它们."
      (Rules '(infer #f (≤ pos nat)
               (infer #f (≤ (⊕ (set (: succ nat))) (⊕ (set (: zero 𝟏) (: succ nat)))) (≤ nat nat))))
      "这里我们停在了自反性. 但是, 如果我们认为自反性仅仅是可容许的, 那么我们会继续下去:"
      (Rules '(infer #f (≤ pos nat)
               (infer #f (≤ (⊕ (set (: succ nat))) (⊕ (set (: zero 𝟏) (: succ nat))))
                (infer #f (≤ nat nat)
                 (infer #f (≤ (⊕ (set (: zero 𝟏) (: succ nat))) (⊕ (set (: zero 𝟏) (: succ nat))))
                  (infer #f (≤ 𝟏 𝟏))
                  (≤ nat nat))))))
      "此时我们意识到, 通过展开递归定义, 我们可以无限地继续构建越来越深的推导. 但不知怎么地这应该是没问题的: "
      "如果没有我们实际上会卡住的子证明, 那么当进程通信时就应该不会有" (Q "消息不被理解") "的问题. 所以这个证明系统是"
      (Em "无穷的") ". 即使是无穷推导也足以保证不存在有限的反例.")
   (P "表达这一点的另一种方式是说, 这里的证明规则是" (Em "余归纳地") "解释的. 如果我们总是可以沿着所有开放的分支继续前进, "
      "那么一个证明就是有效的. 这与我们迄今所见的证明系统形成对比, 在那些系统中证明是" (Em "归纳地")
      "定义的: 只有当我们有一个由规则构造的有限证明时, 我们才会满意.")
   (P "一般而言, 余归纳的证明系统更难以使用, 因为我们实际上无法写下无穷的证明. 但是当它们捕获一个直觉性的概念时, "
      "它们仍然可以服务于有用的目的. 在这里, 以及在我所知的其他一些情形中, 它们捕获了反例的不存在. 从构造性的角度来看, "
      "这与一个直接的证明不是一回事, 而是对其否定的反驳, 因而在某种意义上" (Q "弱于") "一个(构造性的归纳)证明.")
   (P "在这个特定的例子中, 我们实际上拥有一个无穷证明的有穷表示, 因为我们到达了一个循环: "
      "顶部的判断与同一证明分支中较低处的一个判断是相同的. 在那种情况下, 我们可以将其标记为一个循环, "
      "而不再进一步探索这个分支. 这种进行方式是可靠的, 因为我们总是可以将循环的证明展开为一个无穷的证明. "
      "或者我们可以说, 如果存在一个反例, 那么就会存在一个最短的反例. 但是最短的反例不会不止一次地经过同一个判断.")
   (P "在课上我们用弧线标注这一点, 但在LaTeX中我们只是给证明中较低的判断加上标签, 然后用它来证成叶子."
      (Rules `(infer #f (≤ pos nat)
               (infer #f (≤ (⊕ (set (: succ nat))) (⊕ (set (: zero 𝟏) (: succ nat))))
                (infer #f (wide (≤ nat nat) ,$x-mark)
                 (infer #f (≤ (⊕ (set (: zero 𝟏) (: succ nat))) (⊕ (set (: zero 𝟏) (: succ nat))))
                  (infer #f (≤ 𝟏 𝟏))
                  (over ,$x-mark (≤ nat nat)))))))
      "在这个特定的例子中, 似乎我们本应能够通过将自反性提升为一条规则来完全避免循环. 在其他例子中, 这是不可能的. 例如:"
      (Types (list 'nat '= '(⊕ (set (: zero 𝟏) (: succ nat))))
             (list 'even '= '(⊕ (set (: zero 𝟏) (: succ odd))))
             (list 'odd '= '(⊕ (set (: succ even)))))
      "我们开始构造" (S (≤ even nat)) "的循环证明:"
      (Rules '(infer #f (≤ even nat)
               (infer #f (≤ (⊕ (set (: zero 𝟏) (: succ odd))) (⊕ (set (: zero 𝟏) (: succ nat))))
                (infer #f (≤ 𝟏 𝟏))
                (dots (≤ odd nat)))))
      "我们看到, 我们已经将" (S (≤ even nat)) "的问题" (Q "归约") "为是否有" (S (≤ odd nat))
      "的问题. 我们继续下去, 直到我们可以完成证明中的所有分支."
      (Rules `(infer #f (wide (≤ even nat) ,$x-mark)
               (infer #f (≤ (⊕ (set (: zero 𝟏) (: succ odd))) (⊕ (set (: zero 𝟏) (: succ nat))))
                (infer #f (≤ 𝟏 𝟏))
                (infer #f (≤ odd nat)
                 (infer #f (≤ (⊕ (set (: succ even))) (⊕ (set (: zero 𝟏) (: succ nat)))) (over ,$x-mark (≤ even nat)))))))
      "为了探索子类型的一次失败, 考虑判断" (S (≤ nat even)) ". 显然, 这应该是不可证明的."
      (Rules '(infer #f (≤ nat even)
               (infer #f (≤ (⊕ (set (: zero 𝟏) (: succ nat))) (⊕ (set (: zero 𝟏) (: succ odd))))
                (infer #f (≤ 𝟏 𝟏))
                (infer #f (≤ nat odd)
                 (over (row "失败, 因为" (⊈ (set zero succ) (set succ)))
                  (≤ (⊕ (set (: zero 𝟏) (: succ nat))) (⊕ (set (: succ even)))))))))
      "这里我们观察到, 这个特定的" (Em "失败的")
      "推导包含了足够的信息来提取出一个消息的序列, 其中最后一条消息是接收者所不期望的: " (S succ) "后面跟着"
      (S zero) ". 而且, 的确, 这个消息序列是数1 (的开头), 而它不是偶数.")
   (Sec "8.4" "例子: 标准形式的二进制数")
   (P "作为另一个例子, 我们考虑二进制数. 由于前导零的可能性, 它们的表示不是唯一确定的. 例如, "
      (S (= (_ (paren ,(Mn "0100")) 2) (_ (paren 100) 2) 4)) ". 如果一个数没有前导零, 我们就说它具有标准形式. 我们可以使用正数作为一个额外的类型来定义它."
      (Types (list 'bin '= '(⊕ (set (: b0 bin) (: b1 bin) (: 𝖾 𝟏))))
             (list 'std '= '(⊕ (set (: b0 pos) (: b1 std) (: 𝖾 𝟏))))
             (list 'pos '= '(⊕ (set (: b0 pos) (: b1 std)))))
      "那么" (S (≤ pos std)) ":"
      (Rules `(infer #f (≤ pos std)
               (infer #f (≤ (⊕ (set (: b0 pos) (: b1 std))) (⊕ (set (: b0 pos) (: b1 std) (: 𝖾 𝟏))))
                (infer #f (wide (≤ pos pos) ,$x-mark)
                 (infer #f (≤ (⊕ (set (: b0 pos) (: b1 std))) (⊕ (set (: b0 pos) (: b1 std))))
                  (over ,$x-mark (≤ pos pos))
                  (dots (≤ std std))))
                (dots (≤ std std)))))
      "这个例子是对循环证明的一个顾虑的 (温和的) 示例: 我们不会将在一个分支上学到的东西转移到另一个分支. "
      "处理它的一种技术是将一个无穷 (循环) 的证明系统转变为一个以正向推理工作的饱和过程. 在这样的系统中会有更多的重用. "
      (Ct "deyoung23") "于是相对于无穷的规则证成了饱和的规则.")
   (P "在我们的 (此时还不完整的) 子类型系统中, 构造循环证明的尝试总是要么有限地失败, 要么最终得到一个 (有限的) 循环证明. "
      "理由在于, 在一个出现了" $n "个句法上不同的类型的签名中, 至多有" (S (^ n 2)) "个序对" (S (≤ A B))
      "可能出现在证明的一个分支上. 当我们的规则集合变得完整时, 情况将依然如此.")
   (Sec "8.5" "张量")
   (P "让我们考虑" (S (: a (⊗ A_1 A_2))) "时的交互. 提供者会发送一个信道" (S (: b A_1)) ", 而此后信道" $a "会具有类型"
      (S A_2) "."
      (Interact (Span "提供者" $P) (Span "客户" $Q) '(⊗ A_1 A_2) '(⊗ B_1 B_2) 'A_2 'B_2 '(ap send a b) #t)
      "由此我们看到, 为了让连接继续是良类型的, 需要" (S (≤ A_2 B_2)) ". 但是由比如说" $R "所提供的信道" $b
      "的情况如何呢? 我们有下列推理链条:"
      (Ol (Li $P "原先是类型为" (S A_1) "的" $b "的客户.")
          (Li $Q "将是其新的客户, " $b "的类型为" (S B_1) ".")
          (Li $R "以某个类型" (S C_1) "将信道提供给" $P ", 所以" (S (≤ C_1 A_1)) "."))
      "所以, 为了使" $R "和" $Q "在信道" $b "上恰当地连接, 我们必须有" (S (≤ A_1 B_1)) ", 因为这样"
      (S (≤ C_1 B_1)) "就由传递性得出.")
   (P "实际上, 我们可以比我们刚刚描述的更加宽松. 只要" (S (≤ A^_1 A_1)) ", 提供者" $P "就可以发送信道"
      (S (: b A^_1)) ". 那么我们得到:"
      (Ol (Li $P "原先是类型为" (S A^_1) "的" $b "的客户.")
          (Li $Q "是新的客户, " $b "的类型为" (S B_1) ".")
          (Li (S (≤ A^_1 A_1)) " (" $P "沿着" (S (: a (⊗ A_1 A_2))) "发送" $b "的条件)")
          (Li $R "是类型为某个" (S C_1) "的提供者, 所以" (S (≤ C_1 A^_1)) "."))
      "尽管如此, " (S (≤ A_1 B_1)) "仍足以保证从提供者" $R "到新客户" $Q "的子类型链条: "
      (S (≤ C_1 A^_1 A_1 B_1)) ". 没有这个条件的话, 如果" (S (≰ (= C_1 A^_1 A_1) B_1))
      ", 就会产生一个不正确的情况, 导致之后沿着信道" $b "可能发生" (Q "消息不被理解") "的错误. 所以我们的规则就是:"
      (Rules rule:⊗)
      "我们可以利用上面所勾勒的子类型来推广规则" (S (^ ⊗R *)) "."
      (Rules rule:⊗R*))
   (Sec "8.6" "负类型")
   (P "对于负类型, 发送者和接收者的角色是颠倒的, 所以我们需要仔细地重新审视情况. 我们从外部选择开始, 它应该与内部选择类似."
      (Interact (Span "提供者" $P) (Span "客户" $Q) '(& (_ (set (: ℓ A_ℓ)) (∈ ℓ L))) '(& (_ (set (: k B_k)) (∈ k K)))
                'A_k 'B_k '(ap send a k) #f)
      "我们看到, 为了使标签" $k "被理解, 我们需要" (S (∈ k L)) ", 所以我们必须要求" (S (⊇ L K))
      ", 这是与内部选择相反的包含关系. 然而, 提供者和客户保持不变, 所以延续的类型必须以相同的次序相关联."
      (Rules rule:&)
      "{译注: 原文此处结论的右侧写作" (S (& (_ (set (: k A_k)) (∈ k K)))) ", 应为笔误, " (FigRef "8.1") "中亦然.}")
   (P "在线性推出的动态语义中, 信道" $b "是由" (Em "提供者") "沿着" $a "接收的."
      (Interact "提供者" "客户" '(⊸ A_1 A_2) '(⊸ B_1 B_2) 'A_2 'B_2 '(ap send a b) #f)
      "信道" $b "的交接导致了下列推理."
      (Ol (Li "一个进程" $R "以类型" (S (≤ C_1 B^_1)) "提供" $b ".")
          (Li "客户" $Q "看到" $b "具有类型" (S (≤ B^_1 B_1)) ".")
          (Li "新的客户" $P "看到" $b "具有类型" (S A_1) "."))
      "所以, 为了使新的连接是良类型的, 我们需要" (S (≤ C_1 A_1)) ". 我们可以通过" (S (≤ C_1 B^_1 B_1 A_1))
      "得到它, 所以我们应该要求" (S (≤ B_1 A_1)) ". 这就是" (Em "函数类型处参数的子类型的逆变性") "在此处的体现."
      (Rules rule:⊸)
      "我们已经预料到了发送信道的定型规则的推广."
      (Rules rule:⊸L*))
   (P "我们可以在规则中寻找推广的机会. 到目前为止, 规则中仅有的另一个比较类型是否相等的地方是恒等规则, 以及切规则, "
      "这取决于人们如何看待它. 我们推广恒等."
      (Rules rule:id)
      "你应该通过简单的传递性推理来说服自己这条规则是正确的.")
   (P "我们不推广切, 因为鉴于左包摄和右包摄的可容许性, 这会使句法复杂化, 而不改变良类型进程的集合. "
      "然而, 我们的确推广了调用规则 (见" (FigRef "8.2") ").")
   (Sec "8.7" "例子: 存储的子类型")
   (P "作为具有负类型的子类型的一个例子, 我们考虑之前的存储接口."
      (Types (list 'store '= (Ext '(row (: ins (⊸ bin store)) cm) '(: del (⊕ (set (: none 𝟏) (: some (⊗ bin store))))))))
      "栈有一些用法, 其中重要的是我们只进行插入, 之后只进行删除, 直到栈为空. 例如, 对由两个栈实现的队列的摊还分析, "
      "就依赖于一个类似这样的性质 " (Cp "okasaki98") ".")
   (P "这是由类型规定的与数据结构的交互协议的一个例子. 在面向对象编程中, 相关的技术被称为" (Em "类型状态分析")
      " " (Cp "strom86") ".")
   (P "我们有两个通信阶段, " (S (^ store 1)) "中我们只插入 (直到第一次删除), 而" (S (^ store 2))
      "中我们只删除. 这在下列两个类型中得到表达."
      (Types (list '(^ store 1) '= (Ext '(row (: ins (⊸ bin (^ store 1))) cm) '(: del (⊕ (set (: none 𝟏) (: some (⊗ bin (^ store 2))))))))
             (list '(^ store 2) '= '(& (set (: del (⊕ (set (: none 𝟏) (: some (⊗ bin (^ store 2))))))))))
      (S store) ", " (S (^ store 1)) "和" (S (^ store 2))
      "之间预期的子类型关系是什么呢? 我们建议你在继续阅读之前自己把它推敲出来.")
   (P "或许, 和我一样, 你弄错了, 例如猜测" (S (≤ (^ store 2) (^ store 1))) ". 让我们看看能否证明它或者找到一个反例."
      (Rules '(infer #f (≤ (^ store 2) (^ store 1))
               (over (row "失败, 因为" (⊉ (set del) (set del ins)))
                (≤ (& (set (: del ...))) (& (set (: del ...) (: ins ...)))))))
      "糟糕! 而且, 的确, 如果客户看到的类型既有插入选项又有删除选项, 那么它可以发送" (S ins)
      ". 这条消息不会被处于阶段2的只期望删除的提供者理解. {译注: 原文此处写作可以发送" (S del) ", 应为笔误.}")
   (P "所以关系是反过来的. 我们跳过类型定义的一些中间展开. 缺失的部分是自反性的一个简单实例, "
      "我们将其标记为一条可容许规则的实例."
      (Rules '(infer #f (≤ (^ store 1) (^ store 2))
               (⊇ (set ins del) (set del))
               (infer-- #f (≤ (⊕ (set (: none 𝟏) (: some (⊗ bin (^ store 2))))) (⊕ (set (: none 𝟏) (: some (⊗ bin (^ store 2)))))))))
      "我们还有" (S (≤ store (^ store 1))) ", 其推导在此时应该不令人惊讶."
      (Rules `(infer #f (wide (≤ store (^ store 1)) ,$x-mark)
               (infer #f (≤ (⊸ bin store) (⊸ bin (^ store 1)))
                (infer-- #f (≤ bin bin))
                (over ,$x-mark (≤ store (^ store 1))))
               (infer #f (≤ (⊕ (set (: none 𝟏) (: some (⊗ bin store)))) (⊕ (set (: none 𝟏) (: some (⊗ bin (^ store 2))))))
                (infer #f (≤ 𝟏 𝟏))
                (infer #f (≤ (⊗ bin store) (⊗ bin (^ store 2)))
                 (infer-- #f (≤ bin bin))
                 (over 𝒟 (≤ store (^ store 2)))))))
      (Rules '(row 𝒟 =)
             '(infer #f (wide (≤ store (^ store 2)) (blue (paren y)))
               (infer #f (≤ (⊕ (set (: none 𝟏) (: some (⊗ bin store)))) (⊕ (set (: none 𝟏) (: some (⊗ bin (^ store 2))))))
                (infer #f (≤ 𝟏 𝟏))
                (infer #f (≤ (⊗ bin store) (⊗ bin (^ store 2)))
                 (infer-- #f (≤ bin bin))
                 (over (blue (paren y)) (≤ store (^ store 2))))))))
   (Sec "8.8" MPass "中的子类型")
   (P "子类型在" MPass "中得到了实现, 当以" (C "--subtyping") "或简写" (C "-s") "调用它时, 就会使用子类型.")
   (P "没有单独的声明来测试子类型, 但是我们可以使用转发, 因为" (S (⊢ ((: x A)) (:: (ap fwd y x) (: y B))))
      "是良类型的, 当且仅当" (S (≤ A B)) ". 例子可以在文件" (C "lecture8.mps") "中找到; 摘录见" (LstRef "8.1") "和"
      (LstRef "8.2") "."
      ((Lst "8.1" "二进制数的一些子集的子类型")
       (Cd "type bin = +{'b0 : bin, 'b1 : bin, 'e : 1}

type std = +{'b0 : pos, 'b1 : std, 'e : 1}
type pos = +{'b0 : pos, 'b1 : std        }

proc pos_std (y : std) (x : pos) = fwd y x  % pos <: std
proc std_bin (y : bin) (x : std) = fwd y x  % std <: bin

fail
proc bin_std (y : std) (x : bin) = fwd y x  % bin </: std")))
   (P (LstRef "8.1") "中的最后一个声明示例了我们如何能够测试" $A (Em "不") "是" $B
      "的子类型. {译注: 原文此处写作清单2, 应为笔误.} 我们通过使用构造" (C "fail <dec>") "来做到这一点, 如果声明"
      (C "<dec>") "失败, 那么它就成功. 如果你以标志" (C "-d") "通过" MPass
      "运行它, 它仍然会显示假如声明前面没有" (C "fail") "时它会打印的错误信息.")
   (P "在程序上测试子类型的仅有的例子是进程" (C "list2store") "和" (C "store2list") ". 前者只将数" (Em "插入")
      "到存储中, 而后者只" (Em "删除") "它们, 所以它们使用本讲中的类型" (S (^ store 1)) "和" (S (^ store 2))
      ". 你可以在" (LstRef "8.2") "中找到代码."
      ((Lst "8.2" "阶段1和阶段2的存储的定型")
       (Cd "type list = +{'nil : 1, 'cons : bin * list}

type store =  &{'ins : bin -o store,
                'del : +{'none : 1, 'some : bin * store}}
type store1 = &{'ins : bin -o store1,
                'del : +{'none : 1, 'some : bin * store2}}
type store2 = &{'del : +{'none : 1, 'some : bin * store2}}

(* note use of 'store1' below! *)
proc list2store (s : store1) (l : list) (t : store1) =
     recv l ( 'nil => recv l (() => fwd s t)
            | 'cons => recv l (x =>
                       send t 'ins ;
                       send t x ;
                       call list2store s l t) )

(* note use of 'store2' below! *)
proc store2list (l : list) (s : store2) =
     send s 'del ;
     recv s ( 'none => recv s (() => send l 'nil ; send l ())
            | 'some => recv s (x => send l 'cons ; send l x ;
                                    call store2list l s) )

proc roundtrip (l : list) (k : list) =
     e <- call empty e ;           % start with empty store
     s <- call list2store s k e ;  % add all elements from k
     call store2list l s           % retrieve all element from s")))
   (Sec "8.9" "总结")
   (P "我们在" (FigRef "8.1") "中总结了余归纳解释的子类型规则, 在" (FigRef "8.2")
      "中总结了更新后的进程定型规则. 其他规则保持不变.")
   ((Fig "8.1" "子类型, 规则余归纳地解释")
    (Rules rule:⊕)
    (Rules rule:1 rule:⊗)
    (Rules rule:& rule:⊸))
   ((Fig "8.2" "进程定型, 为子类型而扩展")
    (Rules* (list rule:id) (list rule:call) (list rule:⊗R*) (list rule:⊸L*)))))
