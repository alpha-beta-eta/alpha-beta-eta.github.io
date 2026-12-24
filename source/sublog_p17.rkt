#lang racket
(provide sublog_p17)
(require "sublog_defs.rkt")
(use-rules! linear)
;a row of memory: label (or #f), then boxes; (Mem y label width (x bar ...) (x content) ...)
(define (mem-row y label width bar* content*)
  (append (if label (list (:math 60 (+ y 15) #:w 110 label)) '())
          (list (:rect 130 y width 30))
          (map (lambda (x) (:seg (+ 130 x) (+ y 5) (+ 130 x) (+ y 25))) bar*)
          (map (lambda (c) (:math (+ 130 (car c)) (+ y 15) #:w 90 (cadr c))) content*)))
(define sublog_p17
  (list
   (Ch "17" "数据布局")
   (Meta "Frank Pfenning" "2023年11月9日")
   (Sec "17.1" "引论")
   (P "数据布局是函数式语言的高效编译中的一个关键组成部分 (例如, 见 "
      (Cp "morrisett95" "weeks06" "vollmer17" "vollmer19")
      "). 然而, 在函数式语言的实现中, 数据布局的决策是留给编译器的, 而不是供程序员使用的. 在今天这一讲中, "
      "我们设计一个类型系统, 其中某些高层次的数据布局决策在类型中是显式的, 而较低层次的细节仍然留给编译器.")
   (P "这个类型系统的令人惊讶的性质在于, 它直接对应于伴随逻辑的半公理表述的一个片段, 我们称之为SNAX. 换言之, "
      "SNAX为数据布局的问题提供了一种逻辑解释! " (Ct "petersen03") "是使用" (Em "有序")
      "类型系统来刻画数据布局的早期尝试. 尽管就其所及的范围而言这是成功的, 但它没有进一步推广. "
      "根本原因似乎是, 有序逻辑的证明即程序解释并不捕获" (Em "邻接性")
      ", 因为一般的切规则必须应用于有序前件中间的一个命题.")
   (P "关于SAX的研究路线提供了一个令人惊讶的转折. 正如先前某一讲所解释的, SAX自身并不满足传统的切消去. "
      "如果切公式来自某条新公理的使用, 因而是目标相继式的一个子公式, 那么某些切就可以被允许. 我们称这些切为"
      (Em "剪切(snip)") ", 并证明切消去的一个新版本 " (Cp "deyoung20")
      ", 其中允许剪切(snip)保留下来. 但是我们没有处理剪切(snip)的" (Em "计算")
      "含义或许是什么这个问题. 原来, " (Em "切") "会分配一个新的内存单元, 而" (Em "剪切(snip)")
      "仅仅计算一个相对于已有地址的地址.")
   (P "半公理证明与数据布局之间的基本联系由" (Ct "deyoung22")
      "针对非线性期值进行了发展. 因为这与本课程的方法和记号在很大程度上是一致的, 所以我们不会在这些讲义中重复它, "
      "而是提供该论文的扩展版本的链接. "
      (Fn (Href "https://arxiv.org/abs/2212.06321v3.pdf" "https://arxiv.org/abs/2212.06321v3.pdf")))
   (P "于是, 这些讲义将只涵盖在共享内存解释之下SNAX源语言中" (Em "部分聚焦")
      "与数据布局之间的联系, 这是 (在本课程期间) 类比于消息序列而被发现的.")
   (Sec "17.2" "数据布局: 复合值")
   (P "消息序列是为了对沿着带缓冲的信道的异步通信进行建模而定义的. 我们只考虑正类型, 因为我们不会具体说明负类型是如何布局的 "
      "(毕竟, 它们不是直接可观察的)."
      (MB+ (STab "left right center left left"
                 (list "消息序列" '(bar M) '::= '(k (bar M)) '(paren ⊕))
                 (list "" "" 'alt '(paren y (bar M)) '(paren ⊗))
                 (list "" "" 'alt '() '(paren 𝟏))
                 (list "" "" 'alt '(ang x^) '(paren ↓))
                 (list "" "" 'alt 'x^ "延续信道")))
      "当我们考虑内存布局时, 我们不需要序对的第一个成分是一个地址" -- "它可以就只是另一个值. 延续信道" (S x^)
      "被替换为一个地址" $x ", 但是在后面将要出现的定型规则中, 我们会限制这样的地址具有负类型. 原因是, "
      "我们想要静态地为一个值分配空间. 我们就写" (S V) "和" (S K) "而不是" (S (bar V)) "和" (S (bar K))
      ", 因为受限的情形只是一个特殊情形."
      (MB+ (STab "left right center left left"
                 (list "值" 'V '::= '(k V) '(paren ⊕))
                 (list "" "" 'alt '(paren V_1 V_2) '(paren ⊗))
                 (list "" "" 'alt '() '(paren 𝟏))
                 (list "" "" 'alt '(ang x) '(paren ↓))
                 (list "" "" 'alt 'x '(paren ⊸ & ↑))))
      "我们将布局图示如下:")
   (apply diagram 470 210
          (append
           (mem-row 5 '(k V) 230 '(75) '((37 k) (152 (row ... V ...))))
           (mem-row 45 '(paren V_1 V_2) 310 '(155) '((77 (row ... V_1 ...)) (232 (row ... V_2 ...))))
           (mem-row 85 '() 13 '() '())
           (mem-row 125 '(ang a) 80 '() '((40 a)))
           (mem-row 165 'a 80 '() '((40 a)))))
   (P "我们想象单位值实际上并不占用任何空间, 但我们仍将其显示为一个窄盒子.")
   (P "让我们来看两个递归类型:"
      (MB+ (Lines '(= nat (⊕ (set (: zero 𝟏) (: succ nat))))
                  '(= list (⊕ (set (: nil 𝟏) (: cons (⊗ nat list)))))))
      "因为这些类型是递归的, 并且是纯粹正的, 所以它们的布局在大小上会是无界的. 这与C中 (可能互) 递归的结构体所提出的是同样的问题. "
      "在C中, 正如在这里, 解决方案是要求经由一个指针/地址进行间接引用, 而它具有固定大小的表示.")
   (P "间接引用既可以经由下移" (S (↓ A)) ", 也可以经由负类型" (S (^ A -)) ". 对于自然数, 有两种明显的选择:"
      (MB+ (STab #:attr* '((columnspacing "3em")) "left left"
                 (list '(= nat (⊕ (set (: zero 𝟏) (: succ (↓ nat))))) "% 及早")
                 (list '(= nat (⊕ (set (: zero 𝟏) (: succ (↑ nat))))) "% 惰性")))
      "第一种会是通常的 (及早的) 自然数, 可以整个地被观察. 第二种会是" (Em "惰性自然数")
      ", 因为一个数的后继会是" (S (ap succ (ang a))) ", 其中在地址" $a "处的是一个能够计算尾部的延续.")
   (P "但是似乎有什么不对劲, 因为混合线性/非线性逻辑中的移位是在结构类型与线性类型之间进行的. 拯救我们的是伴随逻辑的一般性, 其中"
      (S ((_^ ↓ m ℓ) A)) "只要求" (S (≥ ℓ m)) ". 如果我们只处理线性自然数, 那么下移会是" (S ((_^ ↓ 𝖫 𝖫) nat))
      ". 对于结构自然数, 它大概会是" (S ((_^ ↓ 𝖲 𝖲) nat))
      ". 因为目前我们只在纯粹的线性逻辑中工作, 所以我们就用" (S (↓ A)) "来表示" (S ((_^ ↓ 𝖫 𝖫) A)) ".")
   (P "通常的及早列表可能具有指向自然数的指针."
      (MS (= list (⊕ (set (: nil 𝟏) (: cons (⊗ (↓ nat) (↓ list)))))))
      "对于布尔值的列表, 通过" (Q "内联") "布尔值而不是拥有一个指向布尔值的指针, 表示可以更加紧凑."
      (MB+ (Lines '(= bool (⊕ (set (: false 𝟏) (: true 𝟏))))
                  '(= listbool (⊕ (set (: nil 𝟏) (: cons (⊗ bool (↓ listbool))))))))
      "当一个指向元素的指针被嵌入在列表中时, 这称为" (Em "装箱的表示") "; 否则, 就说它是" (Em "未装箱的")
      ". 未装箱的类型" (S listbool) "的数据可能会布局成下列之一, 其中" $a "是列表的尾部的地址.")
   (apply diagram 560 125
          (append
           (mem-row 5 #f 300 '(77 86)
                    '((40 nil) (124 𝖷) (166 𝖷) (208 𝖷) (250 𝖷)))
           (mem-row 45 #f 300 '(77 151 160) '((40 cons) (114 false) (230 a)))
           (mem-row 85 #f 300 '(77 151 160) '((40 cons) (114 true) (230 a)))))
   (P (S nil) "的额外的未使用空间之所以在那里, 是因为类型" (S listbool) "的所有值都应该以相同的宽度来布局.")
   (Sec "17.3" "重访部分聚焦")
   (P "正如从上面的展开中可以看到的, 值仍然产生于部分聚焦, 但是部分性的标准略有不同. 我们从正类型的写规则开始."
      (Rules '(infer (sf write) (⊢ (Δ) (:: (blue (ap write x V)) (: x A))) (⊢ (Δ) (: (blue V) (ceil A)))))
      "现在, 对于每个正类型我们都有规则, 带有相应的值."
      (Rules* '((infer ⊕R (⊢ (Δ) (: (blue (k V)) (ceil (⊕ (_ (set (: ℓ A_ℓ)) (∈ ℓ L))))))
                 (⊢ (Δ) (: (blue V) (ceil A_k)))))
              '((infer ⊗R (⊢ (Δ_1 Δ_2) (: (blue (paren V_1 V_2)) (ceil (⊗ A B))))
                 (⊢ (Δ_1) (: (blue V_1) (ceil A)))
                 (⊢ (Δ_2) (: (blue V_2) (ceil B))))
                (infer 𝟏R (⊢ () (: (blue ()) (ceil 𝟏))))))
      "{译注: 原文" (S ⊗R) "的第二个前提中写作" (S Δ) ", 应为" (S Δ_2) ".} "
      "当我们遇到一个下移或者一个负类型时, 我们就结束部分聚焦的阶段, 或者用相应的公理, 或者用恒等."
      (Rules '(infer (ap down X) (⊢ ((: x A)) (: (blue (ang x)) (ceil (↓ A))))) '(infer (^ id -) (⊢ ((: x (^ A -))) (: (blue x) (ceil (^ A -)))))))
   (P "模式匹配以对称的方式工作. 模式必须足够深, 以涵盖给定类型的所有良类型的值. 现在反演必须在序对的两侧都继续进行, "
      "所以我们需要进行推广, 以允许模式嵌套."
      (MB+ (STab "left right center left"
                 (list "模式序列" '(bar V) '::= '(alt (ap V · (bar V)) (paren ·)))
                 (list "延续" 'K '::= '(alt (paren (alt (⇒ (bar V) P) K)) ·))))
      "嵌套模式的序列与" (S (⊢ (Δ) (ord Ω) (:: (blue K) δ))) "中的有序上下文相匹配. 这个判断开始时" (S Ω) "是一个单元素的序列."
      (Rules '(infer (sf read) (⊢ (Δ (: x A)) (:: (blue (ap read x K)) δ)) (⊢ (Δ) ((ceil A)) (:: (blue K) δ))))
      (Rules* '((infer ⊗L (⊢ (Δ) (ord (⊗ A B) Ω) (:: (blue K) δ)) (⊢ (Δ) (ord A B Ω) (:: (blue (＠ K (paren ＿ ＿))) δ)))
                (infer 𝟏L (⊢ (Δ) (ord 𝟏 Ω) (:: (blue K) δ)) (⊢ (Δ) (ord Ω) (:: (blue (＠ K ())) δ))))
                '((infer ⊕L (⊢ (Δ) (ord (⊕ (_ (set (: ℓ A_ℓ)) (∈ ℓ L))) Ω) (:: (blue K) δ))
                   (⊢ (Δ) (ord A_ℓ Ω) (:: (blue (＠ (bar K) (ℓ ＿))) δ))
                   (paren (∀ (∈ ℓ L)))))
                '((infer ↓L (⊢ (Δ) (ord (paren (↓ A)) Ω) (:: (blue K) δ))
                   (⊢ (Δ (: x A)) (ord Ω) (:: (blue (＠ (bar K) (ang x))) δ)))
                  (infer #f (⊢ (Δ) (ord (^ A -) Ω) (:: (blue K) δ))
                   (⊢ (Δ (: x (^ A -))) (ord Ω) (:: (blue (＠ (bar K) x)) δ))))
                '((infer #f (⊢ (Δ) () (:: (blue (⇒ (paren ·) P)) δ)) (⊢ (Δ) (:: (blue P) δ))))))
   (P "在下面的定义中, 我们不阐明失败的条件 (例如, 如果给定的标记没有分支, 或者如果投影" $p "与模式之间不匹配)."
      (MB+ (STab #:attr* '((rowspacing "0.7em")) "left center left center left left"
                 (list '(paren (alt (⇒ (ap (paren V_1 V_2) · (bar V)) P) K)) '＠ '(paren ＿ ＿) '=
                       '(alt (paren (⇒ (ap V_1 · V_2 · (bar V)) P)) (paren (＠ K (paren ＿ ＿)))) "")
                 (list '(paren (alt (⇒ (ap () · (bar V)) P) K)) '＠ '() '= '(alt (paren (⇒ (bar V) P)) (paren (＠ K ()))) "")
                 (list '(paren (alt (⇒ (ap (ℓ V) · (bar V)) P) K)) '＠ '(ℓ ＿) '=
                       '(alt (paren (⇒ (ap V · (bar V)) P)) (paren (＠ K (ℓ ＿)))) "")
                 (list '(paren (alt (⇒ (ap (k V) · (bar V)) P) K)) '＠ '(ℓ ＿) '=
                       '(＠ K (ℓ ＿)) '(row "对于" (≠ k ℓ) "且" (∈ k L)))
                 (list '(paren (alt (⇒ (ap (ang x) · (bar V)) (P x)) K)) '＠ '(ang y) '= '(alt (paren (⇒ (bar V) (P y))) (paren (＠ K (ang y)))) "")
                 (list '(paren (alt (⇒ (ap x · (bar V)) (P x)) K)) '＠ 'y '= '(alt (paren (⇒ (bar V) (P y))) (paren (＠ K y))) "")
                 (list '(paren ·) '＠ 'p '= '(paren ·) ""))))
   (Sec "17.4" "例子: 三种类型的append")
   (P "我们给出三个不同的例子, 其中有追加两个由指向自然数的指针构成的列表的, 也有追加 (未装箱的) 布尔值的列表的.")
   (P "在第一个例子中, 我们直接传递内存内容, 而不是指针."
      (Cd "type nat = +{'zero : 1, 'succ : <down> nat}
type list = +{'nil : 1, 'cons : <down> nat * <down> list}

proc append (R : list) (L : list) (K : list) =
  read L ( 'nil() => move R K
         | 'cons(<x>, <L'>) => R' : list <- call append R' L' K
                               write R 'cons(<x>, <R'>) )"))
   (P "在下一个版本中, 我们传递指针, 而不是布局结构. 因为在这个版本中我们必须一路匹配, 直到遇到一个地址, 所以递归调用中有一点别扭: "
      "我们或许更愿意不去分解并重新组合列表的尾部."
      (Cd "type nat = +{'zero : 1, 'succ : nat_ptr}
type nat_ptr = <down> nat

type list = +{'nil : 1, 'cons : <down> nat * list_ptr}
type list_ptr = <down> list

proc append (R : list_ptr) (L : list_ptr) (K : list_ptr) =
  read L ( <'nil()> => move R K
         | <'cons(<x>,<L'>)> => R' : list_ptr <- call append R' <L'> K
                                write R 'cons(<x>, R') )"))
   (P "在未装箱的例子中, 我们看到部分匹配可能会相当有帮助, 因为没有它, 我们就需要匹配布尔值的全部, 而不能将其留作一个变量."
      (Cd "type bool = +{'false : 1, 'true : 1}
type boollist = +{'nil : 1, 'cons : bool * <down>boollist}

proc append (R : boollist) (L : boollist) (K : boollist) =
  read L ( 'nil() => move R K
         | 'cons('false(),<L'>) => R' : list <- call append R' L' K
                                   write R 'cons('false(), <R'>)
         | 'cons('true(),<L'>) => R' : list <- call append R' L' K
                                  write R 'cons('true(), <R'>) )")
      "{译注: 代码中" (C "R'") "的类型" (C "list") "应为" (C "boollist") ".} "
      "通过去除值中的变量必须具有负类型这一限制, 就可以容易地容纳部分匹配.")))
