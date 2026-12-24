#lang racket
(provide sublog_p22)
(require "sublog_defs.rkt")
(use-rules! linear state)
(define :empty (S (brack ,(Mspace #:attr* '((width "0.15em"))))))
;a continuation line that starts with an arrow keeps the spacing of the infix operator
(define (Cont t)
  (match t
    (`(,h ,x)
     (: (Mo (if (eq? h '→) "&rarr;" "&multimap;")
            #:attr* '((lspace "0") (rspace "0.22em") (stretchy "false")))
        (->math x)))))
(define gram-attr '((columnspacing "1.5em 0.6em 0.6em")))
(define sublog_p22
  (list
   (Ch "22" "并发逻辑框架")
   (Meta "Frank Pfenning" "2023年12月5日")
   (Sec "22.1" "引论")
   (P "在上一讲中我们引入了线性LF (LLF) 作为一个亚结构框架, 并且看到了如何表示线性半公理相继式演算中的证明. "
      "但是原来, 甚至一些非常简单的线性推理系统也难以表示, 特别是我们在课程开头所使用的那些具有多个结论的系统.")
   (P "为了处理它们, 我们小心地以一些正类型来扩展逻辑框架, 从而得到并发LF (Concurrent LF, CLF) "
      (Cp "watkins02" "cervesato02clf" "watkins04") ", 它在Celf语言中得到了实现 "
      (Cp "schacknielsen08" "schacknielsen11") " " (Fn (Href "https://github.com/clf/celf" "https://github.com/clf/celf"))
      ". 原来, 这会允许我们捕获我们所表示的计算中的某些" (Em "并发")
      ". 然后, 作为一个例子, 我们将编码期值的动态语义, 这比在LLF中可能做到的要直接得多.")
   (Sec "22.2" "重访硬币兑换")
   (P "回忆一下来自" (SecRef "1") "的线性硬币兑换的规则, 其中" $q "是25美分硬币, " $d "是10美分硬币, 而" $n "是5美分硬币."
      (Rules '(infer fromQ (wide d d n) q) '(infer toQ q d d n) '(infer fromD (wide n n) d) '(infer toD d n n))
      "以下是一个简单的证明, 即从一枚25美分硬币和一枚5美分硬币我们可以得到三枚10美分硬币."
      (diagram 300 90
               (:math 65 12 'q)
               (:seg 15 26 115 26)
               (:math 122 26 #:anchor "start" 'fromQ)
               (:math 105 42 'n) (:math 195 42 'n)
               (:seg 97 56 203 56)
               (:math 210 56 #:anchor "start" 'toD)
               (:math 22 72 'd) (:math 62 72 'd) (:math 150 72 'd)))
   (P "在线性逻辑中, 我们可以将这些规则内化为 (结构的!) 命题"
      (MB+ (Lines '(⊸ q (paren (⊗ d d n))) '(⊸ (paren (⊗ d d n)) q) '(⊸ d (paren (⊗ n n))) '(⊸ (paren (⊗ n n)) d)))
      "通过柯里化, 我们可以把第二个和第四个变成某种完全为负的东西, 并在LLF中表示它们, 但是另外两个则不行."
      (MB+ (STab #:attr* '((columnspacing "0.3em 0.3em 2em")) "left center left left"
                 (list 'fromQ ': '(⊸ q (paren (⊗ d d n))) '(red (adj ? ?)))
                 (list 'toQ ': '(⊸ d (⊸ d (⊸ n q))) "")
                 (list 'fromD ': '(⊸ d (paren (⊗ n n))) '(red (adj ? ?)))
                 (list 'toD ': '(⊸ n (⊸ n d)) ""))))
   (P "我们如何才能解决这个问题, 并在LLF中表示这种形式的推理呢? 在继续阅读之前先想一想, "
      "因为你其实已经见过我们所需的技术了 (具体来说, 是在" (SecRef "2") "中).")
   (P "这个技术是将推理步骤移到" (Em "前件") "之中, 同时翻转它们的方向. 于是, 规则就是 (其中" $C "是某个任意的后件):"
      (Rules* '((infer fromQ (⊢ (Δ q) C) (⊢ (Δ d d n) C)) (infer toQ (⊢ (Δ d d n) C) (⊢ (Δ q) C)))
              '((infer fromD (⊢ (Δ d) C) (⊢ (Δ n n) C)) (infer toD (⊢ (Δ n n) C) (⊢ (Δ d) C))))
      "这我们就可以在LLF中表示了, 其中我们将" $q ", " $d ", " $n "和" $C "看成是判断 (并将" $c
      "写成小写) 而不是命题, 以避免一层额外的间接."
      (MB+ (STab #:attr* '((columnspacing "0.3em")) "left center left"
                 (list 'fromQ ': '(paren (⊸ d (⊸ d (⊸ n c))))) (list "" "" (Cont '(⊸ (paren (⊸ q c)))))
                 (list 'toQ ': '(paren (⊸ q c))) (list "" "" (Cont '(⊸ (paren (⊸ d (⊸ d (⊸ n c)))))))
                 (list 'fromD ': '(paren (⊸ n (⊸ n c)))) (list "" "" (Cont '(⊸ (paren (⊸ d c)))))
                 (list 'toD ': '(paren (⊸ d c))) (list "" "" (Cont '(⊸ (paren (⊸ n (⊸ n c))))))))
      "在函数式编程中, 这个技术可以被称为" (Em "延续传递风格") ", 其中" $c "代表延续.")
   (P "现在, 如果我们想要证明从一枚25美分硬币和一枚5美分硬币可以得到三枚10美分硬币, 它会被表示为"
      (MS (⊢ (⊸ (⊸ d (⊸ d (⊸ d c))) (paren (⊸ q (⊸ n c))))))
      "{译注: 原文此处写作" (S (⊢ (⊸ (⊸ d (⊸ d (⊸ d c))) (paren (⊸ q c))))) ", 漏掉了" $n ".} "
      "我们将其证明如下:"
      (Rules '(infer (× ⊸R 3) (⊢ (⊸ (⊸ d (⊸ d (⊸ d c))) (paren (⊸ q (⊸ n c)))))
               (infer fromQ (⊢ ((⊸ d (⊸ d (⊸ d c))) (red q) n) c)
                (infer-- = (⊢ ((⊸ d (⊸ d (⊸ d c))) (red (cm d d n)) n) c)
                 (infer toD (⊢ ((⊸ d (⊸ d (⊸ d c))) d d (blue (cm n n))) c)
                  (dots (⊢ ((⊸ d (⊸ d (⊸ d c))) d d (blue d)) c)))))))
      "上面证明中省略的部分是完全直接的.")
   (P "如果我们将这个推导表示为LLF中的一个项, 那么它会是"
      (MS (⊢ (λ f (λ q_1 (λ n_1 (ap fromQ (λ d_1 (λ d_2 (λ n_2 (ap toD (λ d_3 (ap f d_1 d_2 d_3)) n_1 n_2)))) q_1))))))
      "其中, 和之前一样, 我们将" (S (ap h (seq M_1 ... M_k))) "写作" (S (ap h M_1 ... M_k)) ".")
   (P "关于这个特定的项表示, 有几点注记. 其一是硬币具有独特的身份. 例如, 如果我们交换" $f "的参数, 像在"
      (S (ap f d_3 d_1 d_2)) "中那样, 那么我们就得到一个不同的项. 为了避免这一点并减少可能证明的数目, 我们可以使用"
      (Em "证明无关性") " " (Cp "leywild07") ".")
   (P "另一点是, 不管我们拥有什么硬币和兑换机会, 证明项总会由嵌套的构造子构成. 对此的一个可能的回答是"
      (Em "多重聚焦") " " (Cp "chaudhuri08") ". 另一个回答是显式地构造一个带有正联结词的逻辑框架, 我们现在就来这样做.")
   (Sec "22.3" "CLF")
   (P "并发逻辑框架的设计明确地是为了允许对于线性正向推理进行自然的编码, 以及表达来自前一个例子的那种并发. "
      "在开始使用它之前, 我们在这里只给出一个非常简短的描述" -- "更多信息请参见本讲引论中所提到的技术报告和实现.")
   (P "下面我们以" (Span #:attr* '((style "color: red")) "红色") "标出LLF对LF的添加, 以"
      (Span #:attr* '((style "color: blue")) "蓝色") "标出CLF所做的进一步添加."
      (MB+ (STab #:attr* gram-attr "left left center left"
                 (list "负类型" '(cm A B) '::= '(alt P (→ A B) (Π (: x A) (B x)) (red (⊸ A B)) (red (& A B)) (blue (set (^ A +)))))
                 (list '(blue "正类型") '(blue (cm (^ A +) (^ B +))) '::= '(alt (blue 𝟏) (blue (⊗ (^ A +) (^ B +))) (blue (∃ (: x A) ((^ B +) x))) A))
                 (list "对象" 'M '::= '(alt (ap c S) (ap x S) (λ x (M x)) (red (paren M_1 M_2)) (blue (set E))))
                 (list "脊" 'S '::= '(alt (seq M S) () (red (seq π_1 S)) (red (seq π_2 S))))
                 (list '(blue "表达式") '(blue E) '::= '...)
                 (list "稳定前件" 'Δ '::= '(alt · (cm Δ (: x_𝖲 A)) (red (cm Δ (: x_𝖫 A)))))))
      "这里有几件事情需要注意. 表达式" $E "是正类型的对象, 尚待指明. 正类型以" (S (set (^ A +)))
      "的形式被包含在负类型之中, 如今我们会将其认作一种形式的移位. 类似地, 负类型被直接包含在正类型之中 "
      "(再次地, 这大概应该通过一个移位). 此外, 没有正原子, 尽管本应该有, 因为在我们设计CLF的时候, "
      "我们对于其类型论的理解还不够好. 此外, " (S (→ A B)) ", " (S (⊸ A B)) "和" (S (Π (: x A) (B x))) "的前件" $A
      "应该是正的, " (S (∃ (: x A) (B x))) "中的" $A "大概也是如此. 这最后一组问题在Celf的设计中得到了认识和修正.")
   (P "我们省略了和" (S (⊕ A B)) ", 因为表达式的分支本性使得我们想要允许的项上的相等的形式变得复杂; "
      "之后还有几点评注. 在我们谈到对象/表达式的扩展之前, 让我们写下一些类型, 以说明正类型在硬币兑换的编码中的使用."
      (MB+ (STab #:attr* '((columnspacing "0.3em")) "left center left"
                 (list 'fromQ ': '(⊸ q (set (⊗ d d n))))
                 (list 'toQ ': '(⊸ d (⊸ d (⊸ n (set q)))))
                 (list 'fromD ': '(⊸ d (set (⊗ n n))))
                 (list 'toD ': '(⊸ n (⊸ n (set d))))))
      "这里, 我们甚至需要包裹推出的结论中的单个命题, 因为否则的话这些子句将有资格进行反向链接而不是正向链接.")
   (P "现在来看正向链接的证明项. 由于我们没有和, 表达式就只是let绑定, 而不是一般的match. "
      "{译注: 原文此处写作" (Q "Since we do not have expressions are just let bindings") ", 漏掉了词句, 这里根据上文补足.}"
      (MB+ (STab #:attr* gram-attr "left left center left"
                 (list '(blue "表达式") '(blue E) '::= '(blue (alt (= (ap (bf let) (set p)) (ap M (bf in) E)) T)))
                 (list '(blue "项") '(blue T) '::= (S (blue (alt ,:empty (brack T_1 T_2) (brack M T) M))))
                 (list '(blue "模式") '(blue p) '::= (S (blue (alt ,:empty (brack p_1 p_2) (brack x p) x))))))
      "现在我们展示CLF签名, 其中包括前一个例子的证明项."
      (Cd "q : type.
d : type.
n : type.

toQ : d -o d -o n -o { q }.
fromQ : q -o { d * d * n }.
toD : n -o n -o { d }.
fromD : d -o { n * n }.

ex1 : q -o n -o { d * d * d } =
\\q1. \\n1. { let {[d1, [d2, n2]]} = fromQ q1 in
            let { d3 } = toD n1 n2 in
            [d1, d2, d3] }.")
      "在这个特定的例子中, " (S fromQ) "必须出现在" (S toD) "之前, 因为" (S toD) "的参数" (S n_2) "是在与" (S fromQ)
      "的结果相匹配的模式中绑定的.")
   (P "但是更一般地, 如果两个let表达式可以交换而没有任何变量捕获, 那么我们就认为它们是等价的. 也就是说,"
      (MB+ (STab "right left"
                 (list "" '(paren (= (ap (bf let) p) (ap M (bf in) (bf let) q) (ap N (bf in) T))))
                 (list '= '(paren (= (ap (bf let) q) (ap N (bf in) (bf let) p) (ap M (bf in) T))))
                 (list "" '(row "只要" (= (∩ (FV p) (FV N)) ∅ (∩ (FV q) (FV M)))))))
      "这个相等在基础的层次上就内置于CLF的定义之中, 正如绑定变量的重命名一样. 这允许我们认为表达式捕获了"
      (Q (Em "真并发")) ", 也就是说, 并发动作的不同的独立交错是不可区分的.")
   (P "探索一下我们在前两讲中勾勒的CBA图的概念, 是否会是由交换独立动作而产生的等价类的一种抽象表示, 或许是有趣的. "
      "这可能与之前提到的多重聚焦的概念有关.")
   (Sec "22.4" "表示期值的动态语义")
   (P "不再介绍更多的理论 (它们可以在所给的参考文献中找到), 我们展示线性SAX的正片段的动态语义的一个编码, "
      "这给了我们线性期值. 它可以轻易地扩展到涵盖整个语言, 并且比我们在本课程中所用的SML实现要抽象得多."
      (Cd "val : type.
exp : type.
cont : type.

addr : type.

unit : val.   % 1
pi1 : addr -o val. % A + B
pi2 : addr -o val.
pair : addr -o addr -o val. % A * B

unit_cont : exp -o cont.
plus_cont : (addr -o exp) & (addr -o exp) -o cont.
pair_cont : (addr -o addr -o exp) -o cont.

cut : (addr -o exp) -o (addr -o exp) -o exp.
id : addr -o addr -o exp.
write : addr -o val -o exp.
read : addr -o cont -o exp.

cell : addr -> val -> type.
proc : exp -> type.

pass : val -> cont -> exp -> type.
pass/unit : pass unit (unit_cont P) P.
pass/plus1 : pass (pi1 A) (plus_cont <(\\x. P x), (\\y. Q y)>) (P A).
pass/plus2 : pass (pi2 B) (plus_cont <(\\x. P x), (\\y. Q y)>) (Q B).
pass/pair : pass (pair A B) (pair_cont (\\x. \\y. P x y)) (P A B).

exec/cut : proc (cut (\\x. P x) (\\x. Q x))
        -o { Exists a:addr. proc (P a) * proc (Q a) }.
exec/id : proc (id A B) -o cell B V -o { cell A V }.
exec/write : proc (write A V) -o { cell A V }.
exec/read : proc (read A K) -o cell A V -o pass V K P
          -o { proc P }.")
      "这里有一些微妙之处, 例如在" (C "plus_cont") "的编码中对外部选择的使用, 但是在大多数方面它都是一个完全直接的表示. "
      "还请注意在执行切时, 使用存在量词来动态地创建一个新鲜的地址.")
   (P "与硬币兑换不同, 我们实际上可以在这个编码中执行SAX程序, 因为动态语义所基于的是不在乎非确定性. "
      "在硬币兑换中, 我们永远不会达到静止, 但在这里, 对于使用期值的终止的程序, 我们会达到静止.")
   (P "在前两个例子中, 我们执行一个对布尔值取反的SAX程序, 布尔值由带有两个单元的存储来表示."
      (Cd "#query * 1 * 1
Pi c0:addr. Pi c1:addr. Pi c2:addr.
    cell c0 unit * cell c1 (pi1 c0)
    * proc (read c1 (plus_cont (<(\\u. write c2 (pi2 u)),
                                 (\\u. write c2 (pi1 u))>)))
    -o { cell c0 unit * cell c2 (pi2 c0) }.

#query * 1 * 1
Pi c0:addr. Pi c1:addr. Pi c2:addr.
    cell c0 unit * cell c1 (pi2 c0)
    * proc (read c1 (plus_cont (<(\\u. write c2 (pi2 u)),
                                 (\\u. write c2 (pi1 u))>)))
    -o { cell c0 unit * cell c2 (pi1 c0) }.")
      "实现会以给定类型的项的形式打印出计算的踪迹. 它以" (C "\\!x. M") "展示结构绑定, 而线性绑定就只是" (C "\\x. M") "."
      (Cd "Query (*, 1, *, 1) ...
Solution: \\!c0. \\!c1. \\!c2. \\[X1, [X2, X3]]. {
    let {X4} = exec/read X3 X2 pass/plus1 in
    let {X5} = exec/write X4 in [X1, X5]}
Query ok.

Query (*, 1, *, 1) ...
Solution: \\!c0. \\!c1. \\!c2. \\[X1, [X2, X3]]. {
    let {X4} = exec/read X3 X2 pass/plus2 in
    let {X5} = exec/write X4 in [X1, X5]}
Query ok.")
      "在最后一个查询中, 我们在后件中使用一个存在量词, 以免预先给出答案, 而是让CLF的正向推理为我们计算它."
      (Cd "#query * 1 * 1
    Pi c0:addr. Pi c1:addr. Pi c2:addr.
    cell c0 unit * cell c1 (pi2 c0)
    * proc (read c1 (plus_cont (<(\\u. write c2 (pi2 u)),
                                 (\\u. write c2 (pi1 u))>)))
    -o { Exists V0. Exists V2. cell c0 V0 * cell c2 V2 }.")
      "这里, 答案" (C "!unit") "和" (C "!(pi1 c0)") "作为存在量词的见证呈现在结果之中. 感叹号表明它们不是线性的."
      (Cd "Query (*, 1, *, 1) ..
Solution: \\!c0. \\!c1. \\!c2. \\[X1, [X2, X3]]. {
    let {X4} = exec/read X3 X2 pass/plus2 in
    let {X5} = exec/write X4 in [!unit, [!(pi1 c0), [X1, X5]]]}
Query ok."))))
