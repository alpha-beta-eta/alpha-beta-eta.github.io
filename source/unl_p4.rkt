#lang racket
(provide unl_p4)
(require "unl_defs.rkt")
;(F "复数" "NPL") is an informative feature name with its symbol
(define (F zh f) (Span (Q zh) " (" (C f) ")"))
(define (Cap . html*) (apply Center html*))
(define (Small content)
  (Div #:attr* '((style "margin: 0.8em 0")) content))
(define fig:trees
  (Framed
   (PTree #:level 42
          '("S" ("NP" ("DET" "the")
                      ("NP1" ("NUM" "three")
                             ("NP2" ("ADJ" "big")
                                    ("NP2" ("ADJ" "red")
                                           ("NP2" ("NOUN" "dogs"))))))
                ("VP" ("VB" "ate")
                      ("NP" ("DET" "a")
                            ("NP1" ("ADJ" "raw")
                                   ("NP1" ("NOUN" "steak")))))))
   (Cap "树1")
   (Hr)
   (PTree #:level 42
          '("CLAUSE"
            ("NG" ("DET" "the") ("NUM" "three") ("ADJ" "big") ("ADJ" "red") ("NOUN" "dogs"))
            ("VG" ("VB" "ate"))
            ("NG" ("DET" "a") ("ADJ" "raw") ("NOUN" "steak"))))
   (Cap "树2")))
;the two joined entry conditions
(define fig:or
  (diagram
   150 46
   (:code 6 12 "A") (:code 6 34 "B")
   (:seg 16 12 62 12) (:seg 16 34 62 34) (:seg 62 12 62 34)
   (:seg 62 23 106 23)
   (:seg 106 4 106 42) (:code 110 12 "D") (:code 110 34 "C")))
(define fig:and
  (diagram
   150 46
   (:code 6 12 "A") (:code 6 34 "B")
   (:seg 16 12 44 12) (:seg 16 34 44 34)
   (:path "M 52 2 Q 62 2 62 12 L 62 34 Q 62 44 52 44")
   (:seg 62 23 106 23)
   (:seg 106 4 106 42) (:code 110 12 "C") (:code 110 34 "D")))
(define net:question
  '(or ("PREP*" (or "DANGLING" "---"))
       ("ADJ*" (or "SHORT" "---"))
       "ADVMEAS*"
       ("NG*" (or ("SUB*" (or "SUBJ*" "SUBJT*"))
                  ("OBJ*" (or "OBJ1*" "OBJ2*" "LOBJ*" "TRANS2TO*"))
                  ("COMP*" (or "MEAS*" "---"))
                  "TIME*"
                  "DOWN*"))))
(define fig:network1
  (Net '("CLAUSE"
         (or ("MAJOR" (or "IMPERATIVE" "DECLARATIVE" ("QUESTION" (or "YES-NO" "WH"))))
             ("SEC"
              (or ("ADJUNCT" (or "BOUND" "TO" "ING"))
                  ("RSQ" (or "EN" "TO" "ING" "WHRS"))
                  ("RSNG"
                   (and (or "WHRS"
                            ("ING" (or "SUBING" "---"))
                            ("TO" (or "SUBTO" "---"))
                            ("REPORT" (or "THAT" "---")))
                        (or ("SUBJ" (or "ITSUBJ" "---"))
                            ("OBJ" (or "OBJ1" "OBJ2" "LOBJ" "PREPOBJ")))
                        (or "---" "RELDEL" "UPREL")))))))
       #:right 235
       #:extra
       (lambda (at)
         (define wh (at "WH"))
         (define rsq (at "WHRS" 0))
         (define rsng (at "WHRS" 1))
         (define x 312)
         (define y 4)
         (define ey (net-entry y net:question))
         (append
          (list (:seg (car wh) (cdr wh) x (cdr wh))
                (:seg (car rsq) (cdr rsq) x (cdr rsq))
                (:seg (car rsng) (cdr rsng) x (cdr rsng))
                (:seg x (cdr wh) x (cdr rsng))
                (:seg x ey (+ x 26) ey))
          (net-at (+ x 26) y net:question)))))
;(Ft "PREPREL" "DANGLING") are the features written after an example
(define (Ft . str*)
  (apply Span "&emsp;" (add-between (map C str*) " ")))
(define fig:network2
  (Net '("CLAUSE"
         (or ("BE" (or "THERE" "INT"))
             (named "  "
                    (and (or "ITRNS" "TRANS" "TRANS2" "TRANSL" "ITRNSL" "INT")
                         (or ("PRT" (or "DPRT" "---")) "---")
                         (or ("ACTV" (or "IT" "---"))
                             ("PASV" (or "AGENT" "---")))))))))
(define fig:ng
  (let* ((l* '((30 "DET") (82 "ORD") (134 "NUM") (188 "ADJ*") (254 "CLASF*") (322 "NOUN") (372 "Q*"))))
    (apply diagram 400 54
           (:seg 30 10 372 10)
           (append-map
            (lambda (l)
              (list (:seg (car l) 10 (car l) 28)
                    (:code (car l) 40 (cadr l) #:anchor "middle")))
            l*))))
;the part after DET stands to the right, above the free space of the other systems of NG
(define net:det
  '(or ("DEF" (or "DEM" "POSES" "---"))
       ("INDEF" (and (or "NUMD" "---") (or "QUEST" "---") ""))
       ("QNTFR" (named "  " (and "" (or "NEG" "---"))))))
(define net:of '(and (or "OF" "---") (or "INCOM" "---")))
(define fig:network3
  (Net '("NG"
         (and (or ("PRONG" (or "QUEST" "---")) "TPRONG" "PROPNG" (named "  " (or "NDET" "DET")))
              (or ("SUBJ" (or "SUBJT" "---"))
                  ("OBJ" (or "OBJ1" "OBJ2" "OFOBJ" "PREPOBJ"))
                  "COMP"
                  "TIME"
                  ("POSS" (or "DEFPOSS" "---")))
              (or "NS" "NPL" "NFS")))
       #:right 330
       #:extra
       (lambda (at)
         (define det (at "DET"))
         (define x 215)
         (define-values (ey r e* svg*) (net-draw net:det x 4))
         (define blank* (map cdr (filter (lambda (e) (equal? (car e) "")) e*)))
         (define a (car blank*))
         (define b (cadr blank*))
         (define x1 (+ r 20))
         (define ym (/ (+ (cdr a) (cdr b)) 2))
         (append
          (list (:seg (car det) (cdr det) x (cdr det))
                (:seg (- (car a) 6) (cdr a) x1 (cdr a))
                (:seg (- (car b) 6) (cdr b) x1 (cdr b))
                (:seg x1 (cdr a) x1 (cdr b))
                (:seg x1 ym (+ x1 24) ym))
          svg*
          (net-at (+ x1 24) (+ 4 (- ym (net-entry 4 net:of))) net:of)))))
(define fig:network4
  (Net '("PREPG"
         (or (named "  " (and (or "COMP" "LOBJ" "ADJUNCT" "AGENT")
                              (or "QUEST" "RELPREPG" "UPREL" "UPQUEST")))
             (named "  " (or "Q" "OF"))))))
(define fig:network5
  (diagram
   320 118
   (:code 6 38 "ADJG") (:seg 38 38 66 38)
   (:seg 66 8 66 68)
   (:code 70 16 "Q") (:code 70 38 "COMP") (:code 70 60 "ADJUNCT")
   (:seg 82 16 232 16)
   (:seg 103 38 144 38) (:seg 125 60 144 60) (:seg 144 38 144 60)
   (:seg 144 49 172 49)
   (:seg 172 38 172 112)
   (:code 176 60 "COMPAR") (:code 176 82 "QUEST") (:code 176 104 "---")
   (:seg 172 38 232 38) (:seg 232 16 232 38)
   (:seg 232 27 260 27)
   (:seg 260 8 260 46) (:code 264 16 "THAN") (:code 264 38 "AS")))
(define unl_p4
  (list
   (SSec "2.3.2" "单位, 级和特征")
   (P "我们先来描述系统语法的一些基本概念, 然后再详细说明它们在我们的分析中如何使用. 其中有些描述是重复"
      (SecRef "2.1") "中的材料. 在那一节里, 我们需要对系统语法作出足够的解释, 以便说明PROGRAMMAR. "
      "这里我们对它的细节给出更透彻的解释.")
   (P "首先是分析句子的成分结构 (即句子由较小的部分构筑起来的方式) 时的句法" (Em "单位") "这一观念. "
      "如果看看其他形式的语法, 我们就会发现句法结构通常被表示为二叉树, 分叉的层次很多, 而任何结点处的分支都很少. "
      "这种树没有组织成用来传达意义的不同部分的短语" (Q "分组") ". 例如, 句子"
      (Q "The three big red dogs ate a raw steak.") " (那三条大红狗吃了一块生牛排) 会被分析成类似"
      (FigRef "25") "中第一棵树的样子.")
   (P "系统语法更加注意语言组织成单位的方式, 其中每个单位在传达意义时都有特殊的作用. 在英语中我们可以区分单位的三个基本的"
      (Em "级") ": 小句 (" (C "CLAUSE") "), 词组 (" (C "GROUP") ") 和词 (" (C "WORD") "). 词组有几种类型: 名词词组 ("
      (C "NG") "), 动词词组 (" (C "VG") "), 介词词组 (" (C "PREPG") ") 和形容词词组 (" (C "ADJG")
      "). 在系统语法中, 同一个句子可能被看作具有" (FigRef "25") "中的第二种结构.")
   (Fg "25" fig:trees "分析树")
   (P "在这种分析中, 词 (" (C "WORD") ") 是基本的构件. 词类有" (Q "形容词") ", " (Q "名词") ", " (Q "动词")
      "等, 每个词都是一个完整的单位" -- "它不会被切成假想的碎片 (例如把" (Q "dogs") "分析为由" (Q "dog") "和" (Q "-s")
      "组成, 或者由" (Q "dog") "和" (Q "复数") "组成). 我们转而把每个词看作展现出" (Em "特征") ". 词" (Q "dogs")
      "和" (Q "dog") "是同一个基本词汇项, 但具有特征" (Q "复数") "而不是" (Q "单数") ". 词" (Q "took") ", " (Q "take")
      ", " (Q "taken") ", " (Q "taking") "等都是同一个基本词, 但具有不同的特征, 例如" (F "过去分词" "EN") ", "
      (F "不定式" "INF") ", " (F "-ing" "ING") " 等. 在讨论特征时, 我们将使用几个记号约定. 任何全部以大写字母出现的词, "
      "都是我们的语法和语义程序中用来表示一个特征的实际符号. 用引号括起来的特征名是更能说明含义的英语版本. "
      "程序中的版本通常是英语版本的缩写, 有时我们会用大写打出缩写中的字母, 用小写打出其余字母, 以表明这一点. "
      "这样, 如果" (Q "determiner") " (限定词) 缩写为" (C "DET") ", 我们就可以写" (C "DETerminer") ". 我们甚至可以写"
      (C "QuaNTiFieR") "这样的东西. 当我们想要更仔细时, 则会写" (Q "quantifier") " (量词) (" (C "QNTFR") ").")
   (P "比词大一级的单位是词组 (" (C "GROUP") "), 它有上面提到的四种类型. 每一种在传达意义时都有特定的功能. 名词词组 ("
      (C "NG") ") 描述对象, 动词词组 (" (C "VG") ") 承载关于事件或关系的时间和情态 (逻辑) 状态的复杂消息, 介词词组 ("
      (C "PREPG") ") 描述简单的关系, 而形容词词组 (" (C "ADJG") ") 传达其他种类的关系和对于对象的描述. 这些语义功能在"
      (SecRef "4.2") "中有更详细的描述.")
   (P "每个词组都可以有供组成它的词使用的" (Q "槽") ". 例如, " (C "NG") "具有" (F "限定词" "DET") ", " (F "数词" "NUM")
      ", " (F "形容词" "ADJ") ", " (F "分类词" "CLASF") " 和名词 (" (C "NOUN") ") 的槽. 每个词组也可以像词那样展现出特征. 一个"
      (C "NG") "可以是" (F "单数" "NS") " 或" (F "复数" "NPL") ", 可以像" (Q "the three dogs") "那样是" (F "有定" "DEF")
      ", 也可以像" (Q "a steak") "那样是" (F "不定" "INDEF") ", 等等. 一个" (C "VG") "可以是也可以不是"
      (F "否定" "NEG") ", 可以是" (C "MODAL") " (例如" (Q "could have seen") "), 并且具有时态. (对于复杂时态的分析, 例如"
      (Q "He would have been going to be fixing it.") ", 见" (SecRef "2.3.8") ".)")
   (P "最后, 最高的级是小句 (" (C "CLAUSE") "). 我们谈论小句而不是句子, 因为句子与其说是一种单独的句法结构, "
      "不如说是语篇和语义的单位. 它或者是单个小句, 或者是以某种简单的结构 (例如" (Q "A and B and...")
      ") 连接在一起的一系列小句. 我们单独研究这些连接结构, 因为它们出现在所有的级上, 而并没有真正的必要为句子设立一个单独的句法单位.")
   (P "小句是语言中最复杂, 最多样的单位, 用来表达复杂的关系和事件, 涉及时间, 地点, 方式以及意义的许多其他方面. 它可以是"
      (C "QUESTION") ", " (C "DECLARATIVE") "或" (C "IMPERATIVE") ", 可以是" (F "被动" "PASV") " 或" (F "主动" "ACTV")
      ", 可以是" (C "YES-NO") "疑问句或" (C "WH-") "疑问句 (例如" (Q "Why...?") "或" (Q "Which...?") ").")
   (P "看看我们的示例分析树, 即" (FigRef "25") "中的树2, 可以看到小句由词组构成, 而词组又由词构成. 然而, 很少有句子具有这种简单的三层结构. "
      "词组经常包含其他词组 (例如, " (Q "the call of the wild") " (野性的呼唤) 是一个" (C "NG") ", 它包含" (C "PREPG")
      (Q "of the wild") ", 后者又包含" (C "NG") (Q "the wild") "). 小句可以是其他小句的部分 (例如"
      (Q "Join the Navy " (U "to see the world") ".") " (加入海军去看世界)), 也可以以许多不同的方式用作词组的部分 (例如, 在"
      (C "NG") (Q "the man " (U "who came to dinner")) " (来吃晚饭的那个人) 或" (C "PREPG")
      (Q "by " (U "leaving the country")) " (通过离开这个国家) 之中). 这种现象称为" (Em "级转移")
      ", 它是系统语法的基本原则之一.")
   (P "如果单位可以出现在树中的任何地方, 那么把成分组合为" (Q "单位") ", 而不是采用我们的第一棵分析树所示的那种详细结构, 好处何在? "
      "答案在于我们上面提到的" (Q "特征") ". 每个单位都有一个与之关联的特征集合, 这些特征在传达意义时具有首要的重要性. "
      "我们提到过小句可以具有" (C* "IMPERATIVE" "DECLARATIVE" "QUESTION" "ACTV" "PASV" "YES-NO") "和" (C "WH-")
      "等特征. 它们不是我们对于小句所能作出的互不相干的观察, 而是由确定的逻辑结构联系起来的. " (C "YES-NO") "和" (C "WH-")
      "之间的选择没有意义, 除非小句是" (C "QUESTION") ", 但如果它是" (C "QUESTION") ", 就必须作出这一选择. 类似地, "
      (C "QUESTION") ", " (C "IMPERATIVE") "和" (C "DECLARATIVE") "之间的选择对于" (C "MAJOR")
      "小句 (可以作为句子独立存在的小句) 是强制性的, 但对于" (F "次要" "SEC") " 小句则是不可能的, 例如"
      (Q "the country " (U "which possesses the bomb") ".") " (拥有核弹的国家). " (C "PASV") " (如"
      (Q "the ball was attended by John") " (舞会由John参加)) 和" (C "ACTV") " (如" (Q "John attended the ball.")
      " (John参加了舞会)) 之间的选择则处于完全不同的维度上, 因为无论这些其他特征中的哪些出现, 都可以作出这一选择.")
   (P "我们可以使用几个简单的约定, 以图形方式表示这些逻辑关系. 一集互斥的特征 (例如" (C "QUESTION") ", " (C "DECLARATIVE")
      "和" (C "IMPERATIVE") ") 称为一个" (Em "系统") ", 其表示方法是用一条竖线把这些特征连接起来:")
   (Small (Net '(or "QUESTION" "DECLARATIVE" "IMPERATIVE")))
   (P "竖直方向上的次序并不重要, 因为系统是一集无序的特征, 我们将从中选择一个. 每个系统都有一个" (Em "入列条件")
      ", 它必须得到满足, 选择才有意义. 入列条件可以是关于其他特征是否出现的任意布尔条件. 最简单 (也最常见) 的情形是单个其他特征的出现. "
      "例如, 刚刚画出的系统以特征" (C "MAJOR") "作为其入列条件, 因为只有" (C "MAJOR") "小句才在" (C "DECLARATIVE") ", "
      (C "IMPERATIVE") "和" (C "QUESTION") "之间作选择.")
   (P "这种简单的入列条件用一条水平线表示, 条件位于所进入的系统的左边. 我们可以把" (C "CLAUSE") "的一些特征图示如下:")
   (Small (Net '("CLAUSE" (or ("MAJOR" (or "DECLARATIVE" "IMPERATIVE" ("QUESTION" (or "YES-NO" "WH-")))) "SEC"))))
   (P "经常会有若干独立的选择系统共享同一个入列条件. 例如, " (C "SEC") "和" (C "MAJOR") "之间的选择与" (C "PASV") "和"
      (C "ACTV") "之间的选择都直接依赖于" (C "CLAUSE") "的出现. 这种类型的关系将用一个括号代替竖线来表示.")
   (Small (Net '("CLAUSE" (and (or ("MAJOR" "...") "SEC") (or "PASV" "ACTV")))))
   (P "如果我们想给系统指定一个名字 (以便谈论它), 可以把名字放在通向它的线的上方:")
   (Small (Net '(named "VOICE" (or "PASV" "ACTV"))))
   (P "我们可以把这些记号看作表示" (Q "或") "和" (Q "与") "的逻辑运算, 并可以用它们表示更复杂的入列条件. 如果特征"
      (C "C") "和" (C "D") "之间的选择依赖于" (C "A") (Em "或") (C "B") "的出现, 我们就画:")
   (Small fig:or)
   (P "而如果" (Q (C "C-D")) "系统的入列条件是" (C "A") (Em "和") (C "B") "都出现, 我们就写:")
   (Small fig:and)
   (P "最后, 如果选择是在某个令人感兴趣的东西出现与不出现之间作出的, 我们可以允许" (Q "无标记的") "特征. 我们可能会有这样的系统:")
   (Small (Net '(named "NEGATIVITY" (or "NEGATIVE" "---"))))
   (P "其中特征" (Q "非否定") "没有被赋予名字, 但除非特征" (C "NEGATIVE") "出现, 否则就假定它成立.")
   (P "我们将通过给出所有三个级" -- (C "CLAUSE") ", " (C "GROUP") "和" (C "WORD") -- "的系统网络, 并举出展现这些特征的句子实例, "
      "来解释我们的语法. 我们没有试图在网络中表明所有的逻辑关系" -- "我们的网络可能会指示出一些实际上不可能的特征组合, "
      "要恰当地表示就需要更复杂的网络. 凡有冲突之处, 我们都选择清晰而不是完备. 此外, 我们在同一个网络中既表示了单位的"
      (Q "特征") " (即对于其结构的描述), 也表示了单位的" (Q "功能") " (对于其用途的描述). 在更具理论性的陈述中, 最好能区分这两者. "
      "为特征选择的名字是根据需要临时发明的任意的助记名, 既不如" (Q "整理过的") "版本可能的那样清楚, 也不如它那样有系统.")
   (SSec "2.3.3" "小句")
   (P "英语中展现出最大多样性的结构是小句 (" (C "CLAUSE") "). 它可以表达涉及时间, 地点, 方式和其他修饰语的关系和事件. "
      "它的结构指示出说话者想要强调句子的哪些部分, 并可以表达各种各样的注意焦点和情感. 它决定了一个话语的目的"
      -- "它是疑问, 命令还是陈述" -- "并且是可以独立存在的基本单位. 当其他单位的目的得到理解时, 它们也可以单独出现, 例如在回答问题时, "
      "但小句是语篇的首要单位.")
   (P (C "CLAUSE") "具有几个主要的组成部分和若干可选的组成部分. 除了特殊类型的不完整小句外, 总是有一个动词词组, 其中包含动词, "
      "它指示出所表达的基本事件或关系. 几乎每个" (C "CLAUSE") "都包含主语, 例外的是" (C "IMPERATIVE")
      " (其中语义上的主语被理解为听话的人), 以及其主语位于句法结构中别处的嵌入小句. 除了主语之外, " (C "CLAUSE")
      "还可以具有各种宾语, 这将在后面详细解释. 它可以带许多类型的修饰语 (" (C* "CLAUSE" "GROUP") "和" (C "WORD")
      "), 它们指示出时间, 地点, 方式, 因果关系以及意义的各种其他方面. " (C "CLAUSE") "系统网络的一部分如" (FigRef "26") "所示.")
   (Fg "26" fig:network1 "网络1")
   (P "从网络的顶部开始, 我们看到" (C "MAJOR") " (可以作为句子独立存在的小句) 和" (F "次要" "SEC") " 之间的选择. " (C "MAJOR")
      "小句或者是" (C "IMPERATIVE") " (命令), 或者是" (C "DECLARATIVE") ", 或者是" (C "QUESTION") ". 疑问句或者是" (C "YES-NO")
      -- "可以用" (Q "yes") "或" (Q "no") "回答, 例如:")
   (Exs ("s1" "Did you like the show?"))
   (P "或者是" (C "WH-") " (涉及" (Q "when") ", " (Q "where") ", " (Q "which") ", " (Q "how") "等疑问成分). 选择特征"
      (C "WH-") "会引出一整个包含进一步选择的网络, 它由" (C "QUESTION") "和我们将在后面讨论的两种" (C "SECondary")
      "小句共享. 为了共享这个网络, 我们使用了一个简单的记号技巧" -- "这些符号包含一个" (Q (C "*")) ", 当它们应用于疑问句时, 我们把"
      (C "*") "换成" (Q (C "Q")) ", 而当它们应用于关系小句时, 我们使用" (Q (C "REL")) ". 例如, 网络中的特征" (Q (C "PREP*"))
      "在疑问句中出现时将称为" (C "PREPQ") ", 而在关系小句中则称为" (C "PREPREL")
      ". 这是由这部语法的演变方式造成的, 在以后的版本中, 我们大概会只用一个名字来称呼这些特征. 这一整套特征基本上就是选择对句子的哪个成分提问. "
      "英语允许我们使用小句的几乎任何部分来请求信息. 例如, 在" (C "PREPQ") "中使用的是小句中的介词词组, 如:")
   (Exs ("s2" (U "With what") " did you erase it?"))
   (P "我们更经常见到的是介词处于" (C "DANGLING") "位置, 如:")
   (Exs ("s3" (U "What") " did you erase it " (U "with") "?"))
   (P "沿着网络1回溯, 我们可以看出句子" (ExRef "s3") "具有特征" (C* "PREPQ" "DANGLING" "WH-" "QUESTION") "和" (C "MAJOR") ".")
   (P "我们可以使用专门的疑问副词来询问时间, 地点和方式, 如:")
   (Exs ("s4" (U "Why") " did the chicken cross the road?")
        ("s5" (U "When") " were you born?")
        ("s6" (U "How") " will you tell her the news?")
        ("s7" (U "Where") " has my little dog gone?"))
   (P "这些都用特征" (C "ADJQ") "来标记. 在语篇中, 它们也可以以简短形式 (" (C "SHORT") ") 出现, 其中整个话语是单独一个词, 如:")
   (Exs ("s8" (U "Why") "?"))
   (P "我们可以把词" (Q "how") "与度量副词 (例如" (Q "fast") ") 联用, 来提出" (C "ADVMEASQ") ", 例如:")
   (Exs ("s9" (U "How fast") " can he run the mile?"))
   (P "最灵活的" (C "WH-") "疑问句使用整个名词词组作为疑问成分, 并用专门的代词 (例如" (Q "what") "或" (Q "who") ") 或限定词 (例如"
      (Q "which") "或" (Q "how many") ") 来指示它是疑问成分. 这些小句具有特征" (C "NGQ") ", 并可以根据" (C "NG")
      "在小句中的功能进一步划分. 它可以具有任何可能的" (C "NG") "功能 (这些功能将在谈到下一个网络时更形式化地描述). 例如, 它可以是主语, 给出"
      (C "SUBJQ") ", 例如:")
   (Exs ("s10" (U "Which hand") " holds the M and M's?"))
   (P "它可以是" (C "THERE") "小句 (见下文) 的主语, 给出" (C "SUBJTQ") ":")
   (Exs ("s11" (U "How many Puerto Ricans") " are there in Boston?"))
   (P "补语是" (Q "is") "小句的后一半, 例如:")
   (Exs ("s12" "Her hair is " (U "red") "."))
   (P "它可以用来形成" (C "COMPQ") ":")
   (Exs ("s13" (U "What color") " was her hair?"))
   (P "或者与" (Q "度量") "一起形成" (C "MEASQ") ":")
   (Exs ("s14" (U "How deep") " is the ocean?"))
   (P "名词词组可以是宾语, 引出特征" (C "OBJQ") ", 如:")
   (Exs ("s15" (U "What") " do you want?&emsp;或")
        ("s16" (U "Who") " did you give the book?"))
   (P "它们都是" (C "OBJ1Q") ", 因为第一句只有一个宾语 (" (Q "what") "), 而第二句询问的是第一个宾语而不是第二个宾语 ("
      (Q "who") ", 而不是" (Q "the book") "). 我们使用" (C "DECLARATIVE") "形式" (Q "You gave " (U "me the book"))
      "的顺序. 如果反过来, 我们就会得到" (C "OBJ2Q") ", 例如:")
   (Exs ("s17" (U "What") " did you give him?"))
   (P "如果我们对像" (Q "give") "这样的双宾语动词使用词" (Q "to") "来表达第一个宾语, 就可以得到" (C "TRANSTO2Q") ", 例如:")
   (Exs ("s18" "To " (U "whom") " did you give the book?&emsp;或")
        ("s19" (U "Who") " did you give the book to?"))
   (P "有时" (C "NG") "可以用来指示小句中的时间, 给出" (C "TIMEQ") ":")
   (Exs ("s20" (U "What day") " will the iceman come?"))
   (P "在更复杂的风格中, 我们可以把疑问成分嵌入一个嵌入小句之内, 例如:")
   (Exs ("s21" (U "Which car") " did your brother say that he was expecting us to tell Jane to buy?"))
   (P (C "NG") (Q "which car") "是疑问成分, 但实际上是小句" (Q "Jane to buy...") "的宾语, 而这个小句嵌入了好几层. 这种"
      (C "NGQ") "称为" (C "DOWNQ") ". 疑问成分在嵌入小句中的作用可以是我们一直在描述的那些作用中的任何一种. "
      "例如, 它可以是介词的宾语, 如:")
   (Exs ("s22" (U "What state") " did you say Lincoln was born " (U "in") "?"))
   (P "看看网络中" (C "SECondary") "小句的特征, 我们看到三种主要类型" -- (C "ADJUNCT") ", "
      (F "级转移的后置修饰语" "RSQ") " 和" (F "级转移而充当名词词组" "RSNG") ". " (C "ADJUNCT")
      "小句用作其他小句的修饰语, 给出时间参照, 因果关系和其他类似的信息. 我们可以使用包含" (Q "从属连词") " (例如" (Q "before") ", "
      (Q "while") ", " (Q "because") ", " (Q "if") ", " (Q "so") ", " (Q "unless") "等) 的" (C "BOUND") "小句, 如:")
   (Exs ("s23" (U "While Nero fiddled") ", Rome burned.")
        ("s24" (U "If it rains") ", stay home.")
        ("s25" "Is the sky blue " (U "because it is cold") "?"))
   (P "为了表达方式和目的, 我们使用" (C "TO") "小句或" (C "ING") "小句:")
   (Exs ("s26" "He died " (U "to save us from our sins") ".")
        ("s27" "The bridge was built " (U "using primitive tools") "."))
   (P (C "RSQ") "小句是" (C "NG") "的成分, 跟在名词之后, 处于" (Q "后置修饰语") "位置 (关于" (C "NG") "中各个位置的描述, 见"
      (SecRef "2.3.5") "). 它是最常用的次要小句之一, 可以有四种不同的类型. 其中三种是按照小句内动词词组的形式分类的"
      -- (C* "TO" "ING") "和" (C "EN") " (这里我们用" (Q "en") "表示过去分词, 例如" (Q "broken") "):")
   (Exs ("s28" "the man " (U "to see about a job"))
        ("s29" "the piece " (U "holding the door on"))
        ("s30" "a face " (U "weathered by sun and wind")))
   (P "注意, 被修饰的名词在小句中可以有各种作用. 在例" (ExRef "s28") "和" (ExRef "s29") "中, " (Q "piece") "是" (Q "hold")
      "的主语, 而" (Q "man") "是" (Q "see") "的宾语. 我们也可以说:")
   (Exs ("s31" "the man " (U "to do the job")))
   (P "其中" (Q "man") "是" (Q "do") "的主语. 我们的语义分析在确定次要小句的意义时会理清这些可能性.")
   (P "第四种类型的" (C "RSQ") "小句与" (C "WH-") "疑问句有关, 称为" (C "WHRS") ". 它使用像" (Q "which") "或" (Q "what")
      "这样的wh-成分, 或者像" (Q "that") "这样的词, 把小句与它所修饰的名词关联起来. 它使用这种" (Q "关系")
      "成分的不同方式, 与" (C "WH-") "疑问句中疑问成分的不同可能性非常相似, 事实上两者共享网络的一部分. 这里我们使用字母" (C "REL")
      "来指示我们谈论的是关系小句, 于是网络1中的特征" (C "PREP*") "变成" (C "PREPREL") ". 在句子 (" (ExRef "s2") ") 到 ("
      (ExRef "s22") ") 中, 我们举例说明了不同类型的" (C "WH-") "疑问句. 对于" (C "WHRS RSQ")
      "小句, 我们可以给出平行的句子. 下面的列表给出了一些例子以及相关的特征名:")
   (Exs ("s32" "the thing " (U "with which you erased it") (Ft "PREPREL"))
        ("s33" "the thing " (U "that you erased it with") (Ft "PREPREL" "DANGLING"))
        ("s34" "the reason " (U "why the chicken crossed the road") (Ft "RELADJ"))
        ("s35" "the day " (U "when you were born") (Ft "RELADJ"))
        ("s36" "the way " (U "we will tell her the news") (Ft "RELADJ"))
        ("s37" "the place " (U "my little dog has gone") (Ft "RELADJ"))
        ("s38" "the reason " (U "why") (Ft "RELADJ" "SHORTREL"))
        ("s39" "the hand " (U "which rocks the cradle") (Ft "SUBJREL"))
        ("s40" "the number of Puerto Ricans " (U "there are in Boston") (Ft "SUBJTREL"))
        ("s41" "the color " (U "her hair was last week") (Ft "COMPREL"))
        ("s42" "the depth " (U "the ocean will be") (Ft "MEASREL"))
        ("s43" "the information " (U "that you want") (Ft "OBJ1REL"))
        ("s44" "the man " (U "you gave the book") (Ft "OBJ1REL"))
        ("s45" "the book " (U "which you gave him") (Ft "OBJ2REL"))
        ("s46" "the man to " (U "whom you gave the book") (Ft "TRANSTO2REL"))
        ("s47" "the man " (U "you gave the book to") (Ft "TRANSTO2REL"))
        ("s48" "the day " (U "the iceman came") (Ft "TIMEREL"))
        ("s49" "the car " (U "your brother said he was expecting us to tell Jane to buy") (Ft "DOWNREL"))
        ("s50" "the state " (U "you said Lincoln was born in") (Ft "DOWNREL")))
   (P "注意, 在句子" (ExRef "s36") ", " (ExRef "s37") ", " (ExRef "s40") ", " (ExRef "s41") ", " (ExRef "s42") ", "
      (ExRef "s44") ", " (ExRef "s47") ", " (ExRef "s48") ", " (ExRef "s49") "和" (ExRef "s50") "中, 没有像" (Q "which")
      "或" (Q "that") "这样的关系词. 本来也完全可以把它们都放进去, 但英语允许我们选择省略它们. 当它们不出现时, " (C "CLAUSE")
      "就用特征" (C "RELDEL") "来标记.")
   (P "回到我们的网络, 可以看到还有另外一种基本类型的小句, 即" (C "RSNG") ". 这是经过级转移而用作" (C "NG")
      "的小句. 它可以充当另一个小句, 介词词组或形容词词组的部分. 它有四种基本类型. 前两种是" (C "TO") "和" (C "ING") ", 如:")
   (Exs ("s51" "I like " (U "to fly") "." (Ft "TO"))
        ("s52" (U "Building houses") " is hard work." (Ft "ING"))
        ("s53" "He got it by " (U "saving coupons") "." (Ft "ING")))
   (P "注意, 在" (ExRef "s51") "中" (C "RSNG") "小句是宾语 (" (C "OBJ1") "), 在" (ExRef "s52") "中它是主语 (" (C "SUBJ")
      "), 而在" (ExRef "s53") "中它是介词的宾语 (" (C "PREPOBJ") "). 在" (C "TO") "和" (C "ING")
      "小句之内, 我们可以有单独的主语, 给出特征" (C "SUBTO") "和" (C "SUBING") ":")
   (Exs ("s54" "I wanted " (U "Ruth to lead the revolution") "." (Ft "SUBTO"))
        ("s55" "They liked " (U "John's leading it") "." (Ft "SUBING")))
   (P (C "SUBING") "形式的主语采用所有格.")
   (P "除了" (C "ING") "和" (C "TO") "之外, 我们还有" (C "REPORT CLAUSE")
      ", 它具有整个句子的结构, 并用作关于听到, 知道, 说出之类事情的关系中的参与者:")
   (Exs ("s56" "She heard " (U "that the other team had won."))
        ("s57" (U "That she wasn't there") " surprised us.")
        ("s58" "I knew " (U "he could do it.")))
   (P "在" (ExRef "s56") "和" (ExRef "s57") "中, 词" (Q "that") "用来标记" (C "REPORT CLAUSE") "的开头, 因此它们被赋予特征"
      (C "THAT") ". " (Q "that") "的缺失则不加标记.")
   (P "如果一个小句的主语本身又是" (C "RSNG") "小句, 我们理解起来可能会有困难:")
   (Exs ("s59" (U "That anyone who knew the combination could have opened the lock") " was obvious."))
   (P "有一种特殊的机制, 使用词" (Q "it") "来重新排列句子, 使得复杂的主语出现在最后:")
   (Exs ("s60" "It was obvious " (U "that anyone who knew the combination could have opened the lock.")))
   (P "在这种情况下, 我们说" (C "RSNG") "小句用作" (C "ITSUBJ") ". " (C "TO") "和" (C "ING") "小句也可以这样:")
   (Exs ("s61" "It will be fun " (U "to see them again."))
        ("s62" "It was dangerous " (U "going up without a parachute.")))
   (P "最后一种类型的" (C "RSNG") "是" (C "WHRS") ", 它几乎与上面描述的" (C "WHRS RSQ") "完全相同. 我们不再重述细节, 而是指出我们的几个"
      (C "RSQ") "例子 (句子" (ExRef "s32") "到" (ExRef "s50") ") 可以如何转换, 其余的留给读者去做.")
   (Exs ("s63" "I don't know " (U "what he did it with.") (Ft "PREPREL" "DANGLING"))
        ("s64" "Ask him " (U "when he was born.") (Ft "RELADJ"))
        ("s65" "He told me " (U "why.") (Ft "RELADJ" "SHORTREL"))
        ("s66" "It is amazing " (U "how many Puerto Ricans there are in Boston.") (Ft "SUBJTREL"))
        ("s67" "Only her hairdresser knows " (U "what color her hair was.") (Ft "COMPREL")))
   (P "等等.")
   (P "让我们更仔细地考察一个例子:")
   (Exs ("s68" "I knew " (U "which car your brother said that he was expecting us to tell Jane to buy.")))
   (P "这里我们有一个" (C "DOWNREL") "小句" (Q "which car....buy") ", 它充当" (C "CLAUSE") (Q "I knew...")
      "的宾语. 然而, 这意味着在下面的某处, 必定有另一个小句, 它具有关系成分能够填入的槽. 在这个例子中, 它就是" (C "RSNG TO") "小句"
      (Q "Jane to buy") ", 它缺少宾语. 于是这个小句具有特征" (C "UPREL")
      ", 它指示出所缺少的成分位于结构中上面的某处. 更具体地说, 它是" (C "OBJ1UPREL") ".")
   (P "一旦找到这一联系, 程序本可以改变结构中的指针, 使关系成分成为嵌入小句结构的实际" (C "OBJ1")
      ". 在当前的语法中, 指针保持不动, 而当语义程序引用该对象时, 则使用发给移动函数" (C "*") "的特殊命令.")
   (SSec "2.3.4" "小句中的及物性")
   (P "除了我们已经描述的系统之外, " (C "CLAUSE") "还有一个及物性 (" (C "TRANSITIVITY")
      ") 系统, 它描述小句的基本成分的数目和性质. 我们前面提到过, " (C "CLAUSE")
      "具有主语和各种宾语这样的组成部分. 及物性系统精确地规定了它们. 我们采用了一种非常面向表层的及物性观念, "
      "其中我们注明宾语的数目和基本性质, 但不处理它们的语义作用, 例如" (Q "范围") "或" (Q "受益者") ". Halliday的分析 "
      (Cite "Halliday 1967") " 有所不同, 因为它包含了一些我们更愿意作为语义分析的一部分来处理的方面. 我们的简化网络是:")
   (Fg "27" fig:network2 "网络2")
   (P "首要的基本划分是把小句分为主要动词是" (Q "be") "的小句和具有其他动词的小句. 这样做是因为" (C "BE")
      "小句在传达意义方面具有非常不同的可能性, 并且它们并不具有其他小句所能有的全部句法选择. " (C "BE") "小句分为两种类型"
      -- (C "THERE") "小句, 例如:")
   (Exs ("s69" (U "There was") " an old woman who lived in a shoe."))
   (P "以及" (C "INTensive") " (内包的) " (C "BE") "小句:")
   (Exs ("s70" "War " (U "is") " hell."))
   (P (C "THERE CLAUSE") "只有主语, 标记为" (C "SUBJT") ", 而" (C "INT CLAUSE") "具有主语 (" (C "SUBJect") ") 和补语 ("
      (C "COMPlement") "). 补语可以是" (C "NG") ", 如" (ExRef "s70") "或:")
   (Exs ("s71" "He was " (U "an agent of the FBI.")))
   (P "也可以是" (C "PREPG") ":")
   (Exs ("s72" "The king was " (U "in the counting house.")))
   (P "或者是" (C "ADJG") ":")
   (Exs ("s73" "Her strength was " (U "fantastic."))
        ("s74" "My daddy is " (U "stronger than yours.")))
   (P "其他小句根据它们所具有的宾语的数目和类型来划分. 没有宾语的" (C "CLAUSE") "是不及物的 (" (C "ITRNS") "):")
   (Exs ("s75" "He is running."))
   (P "有一个宾语时它是及物的 (" (C "TRANS") "):")
   (Exs ("s76" "He runs " (U "a milling machine.")))
   (P "有两个宾语时是" (C "TRANS2") ":")
   (Exs ("s77" "I gave " (U "my love a cherry.")))
   (P "有些动词属于一种特殊的类型, 它们使用处所作为第二个宾语. 一个例子是" (Q "put") ", 如:")
   (Exs ("s78" "Put the block " (U "on the table.")))
   (P "注意, 这不能看作是带有修饰语的" (C "TRANS") ", 像下面这样:")
   (Exs ("s79" "He runs a milling machine " (U "in Chicago.")))
   (P "因为动词" (Q "put") "要求给出处所. 我们不能说" (Q "Put the block.") ". 这种类型的" (C "CLAUSE") "称为" (C "TRANSL")
      ", 而处所宾语就是" (C "LOBJ") ". " (C "LOBJ") "可以是" (C "PREPG") ", 如" (ExRef "s78") ", 也可以是专门的副词, 例如"
      (Q "there") "或" (Q "somewhere") ", 如:")
   (Exs ("s80" (U "Where") " did you put it?&emsp;或")
        ("s81" "Put it " (U "there.")))
   (P "有些不及物动词在表达某些意义时也需要处所宾语, 例如:")
   (Exs ("s82" "The block is sitting " (U "on the table.")))
   (P "这称为" (C "ITRNSL") ".")
   (P "最后, 还有一些" (C "INTensive") "小句, 它们不是" (C "BE") "小句, 但具有补语 (" (C "COMPlement") "), 如:")
   (Exs ("s83" "He felt " (U "sick.") "&emsp;和")
        ("s84" "He made me " (U "sick.")))
   (P "由于我们的题材简单, 我们还没有碰到过这些小句, 要恰当地处理它们还需要进一步的分析.")
   (P "当这些特征与网络1中描述的特征相互作用时, 我们一直在提到的任何成分都可以被修改或删除. 例如, 在下面的例子中:")
   (Exs ("s85" "the block which I told " (U "you to put on the table")))
   (P "带下划线的" (C "CLAUSE") "是" (C "TRANSL") ", 但它的" (C "OBJ1") "缺失了, 因为它是" (C "UPREL") ".")
   (P "英语有一种通过组合动词和" (F "小品词" "PRT") " 来造出新词的方法, 产生像" (Q "pick up") ", " (Q "turn on") ", "
      (Q "set off") "或" (Q "drop out") "这样的组合. 它们并非简单地把动词和小品词的意义结合起来, 而是有一种特殊的意义附着在这个词对上, "
      "这种意义可能与其中任何一个词单独出现时的意义都非常不同. 我们的词典包含一个由这种词对构成的表, 语法程序会使用它们. 如果" (C "CLAUSE")
      "的动词是一个" (C "PRT") "词对的一部分, 它就具有特征" (C "PRT") ". 小品词可以紧接着出现在该词之后:")
   (Exs ("s86" "He " (U "threw away") " the plan."))
   (P "也可以出现在移位后的位置上 (用特征" (C "DPRT") "标记):")
   (Exs ("s87" "He " (U "threw") " the plans " (U "away.")))
   (P "不论是否有" (C "PRT") ", 我们都要在特征被动 (" (C "PASV") ") 和主动 (" (C "ACTV") ") 之间作出选择. " (C "ACTV")
      "把语义主语放在最前面:")
   (Exs ("s88" (U "The President") " started the war."))
   (P "而" (C "PASV") "把语义宾语放在最前面:")
   (Exs ("s89" (U "The war") " was started by the President."))
   (P "如果有以" (Q "by") "开头的" (C "PREPG") ", 它就被解释为语义主语 (如" (ExRef "s89") "), 并且" (C "CLAUSE") "具有特征"
      (C "AGENT") ".")
   (P "如果" (C "CLAUSE") "是主动的, 并且它的主语是" (C "RSNG CLAUSE") ", 我们就可以使用前面描述过的" (C "IT") "形式. 这用特征"
      (C "IT") "来标记, 而它的主语标记为" (C "ITSUBJ") ", 如句子" (ExRef "s60") ", " (ExRef "s61") "和" (ExRef "s62") ".")
   (SSec "2.3.5" "名词词组")
   (P "解释名词词组 (" (C "NOUN GROUP") ") 句法的最好方法, 是看看" (Q "槽和填充物")
      "分析, 它描述了名词词组可以具有的不同组成部分. 有些类型的" (C "NG") ", 例如带有代词和专有名词的" (C "NG")
      ", 不具有这种相同的构造, 它们将在后面单独解释.")
   (P "我们将图示典型的" (C "NG") "结构, 用" (Q (C "*")) "指示同一个成分可以出现不止一次. 这些" (Q "槽")
      "中的大多数是可选的, 在任何特定的" (C "NG") "中可能被填充, 也可能不被填充. 不同符号的意义在下面解释.")
   (Fg "28" fig:ng (C "NG") "结构")
   (P "最重要的组成部分是名词 (" (C "NOUN") "), 它几乎总是出现 (如果没有出现, " (C "NG") "就是不完整的, 即" (C "INCOMplete")
      "). 它给出关于" (C "NG") "所指称的一个或多个对象的基本信息. 紧接在" (C "NOUN") "之前, 有任意多个" (F "分类词" "CLASF")
      ". " (C "CLASF") "的例子有:")
   (Exs ("s90" (U "plant") " life")
        ("s91" (U "water meter cover adjustment") " screw"))
   (P "注意, 同一类词既可以充当" (C "CLASF") ", 又可以充当" (C "NOUN") -- "事实上, Halliday只使用一个词类 (称为" (C "NOUN")
      "), 而区分" (Q "中心词") "和" (Q "分类词") "这两种功能. 我们把两者分开, 是因为我们的词典按照词类给出词的意义, 而名词用作"
      (C "CLASF") "时往往具有特殊的意义.")
   (P "在" (C "CLASF") "之前有形容词 (" (C "ADJ") "), 例如" (Q "big beautiful soft red...")
      ". 我们可以根据下面这一事实把形容词与分类词区分开来: 形容词可以用作" (C "BE CLAUSE") "的补语, 而分类词不可以. 我们可以说"
      (Q "red hair") " (红色的毛发), 或" (Q "horse hair") " (马毛), 或" (Q "That hair is red.") ", 但我们不能说"
      (Q "That hair is horse.") ", 因为" (Q "horse") "是" (C "CLASF") "而不是" (C "ADJ") ". 形容词还可以采用比较级 ("
      (C "COMPARative") ") 和最高级 (" (C "SUPerlative") ") 形式 (" (Q "red, redder, and reddest") "), 而分类词不可以 ("
      (Q "horse, horser, and horsest") "!!?).")
   (P "紧接在" (C "NOUN") "之后, 我们可以有各种后置修饰语 (" (C "Q") "), 它可以是" (C "PREPG") ":")
   (Exs ("s92" "the man " (U "in the moon")))
   (P "或者是" (C "ADJG") ":")
   (Exs ("s93" "a night " (U "darker than doom")))
   (P "或者是" (C "CLAUSE RSQ") ":")
   (Exs ("s94" "the woman " (U "who conducts the orchestra")))
   (P "我们已经讨论了" (C "RSQ") "小句的许多类型. 在后面的几节里, 我们将讨论可以作为后置修饰语出现的" (C "PREPG") "和" (C "ADJG")
      "类型.")
   (P "最后, " (C "NG") "中的前几个成分共同给出它的逻辑描述" -- "它指称的是单个对象, 一类对象, 一组对象, 等等. 限定词 (" (C "DET")
      ") 是" (C "NG") "的正常开头, 它可以是" (Q "a") "或" (Q "that") "这样的词, 也可以是所有格. 它后面跟着" (F "序数词" "ORD")
      ". 有一个由数字构成的序数词的无穷序列 (" (Q "first, second, third...") "), 还有少数其他的序数词, 例如" (Q "last") "和"
      (Q "next") ". 它们可以被识别出来, 因为只有它们能够出现在像" (Q "the") "这样的" (C "DET") "和数词之间, 如:")
   (Exs ("s95" "the " (U "next") " three days"))
   (P "最后是数词 (" (C "NUMber") "). 它可以是简单的整数, 如" (Q "one") ", " (Q "two") "等, 也可以是更复杂的构造, 例如"
      (Q "at least three") "或" (Q "more than a thousand") ". " (C "NG") "的所有槽有可能都被填充, 如:")
   (Cb "
DET  ORD   NUM  ADJ ADJ CLASF CLASF NOUN
the first three old red city fire hydrants

          Q(PREPG)        Q(CLAUSE)
         without covers you can find")
   (P "几乎任何子集的组合也都是可能的. 记住这些基本的组成部分, 让我们来看看" (FigRef "29") "中" (C "NG") "的系统网络.")
   (Fg "29" fig:network3 "网络3")
   (P "首先, 我们可以看看" (C "NG") "的主要类型. 由代词构成的" (C "NG") "称为" (C "PRONG") ". 它可以是疑问的 (" (C "QUESTion")
      "), 例如" (Q "who") "或" (Q "what") ", 也可以是非疑问的 (无标记的情形), 例如" (Q "I") ", " (Q "them") ", " (Q "it")
      "等. 特征" (C "TPRONG") "标记的是其中心词为特殊的" (C "TPRON") "的" (C "NG") ", 例如" (Q "something") ", "
      (Q "everything") ", " (Q "anything") "等. 它们进入一种特有的构造, 其中只包含中心词和后置修饰语, 并且形容词可以跟在中心词之后, 如:")
   (Exs ("s96" "anything " (U "green") " which is bigger than the moon"))
   (P "{译注: 原文此处的编号写作s95, 与前面的例句重复, 而s96缺失, 应为笔误.}")
   (P "特征" (C "PROPNG") "标记的是由专有名词构成的" (C "NG") ", 例如" (Q "John") ", " (Q "Oklahoma") "或"
      (Q "The Union Of Soviet Socialist Republics.") ".")
   (P "这三类特殊的" (C "NG") "不具有上面描述的结构. " (C "PRONG") "是单个代词 (" (C "PRONoun") "), " (C "PROPNG") "是一串"
      (C "PROPN") ", 而" (C "TPRONG") "有它自己的特殊句法. 其余的" (C "NG")
      "属于无标记的 (正常的) 类型. 可以根据究竟有哪些成分出现来对它们进行分类, 但这样做时我们必须清楚我们在系统语法中的基本目标. 我们可以注明"
      (C "NG") "是否包含" (C "CLASF") ", 但这没有多大意义. 另一方面, 我们确实会注明例如它是否具有" (C "DET") ", 以及它具有何种类型的"
      (C "DET") ", 因为这对于" (C "NG") "的意义以及它与其他单位发生联系的方式至关重要. 我们区分具有限定词的" (C "NG") " (标记为"
      (C "DET") ") 和没有限定词的" (C "NG") " (" (C "NDET") "), 如:")
   (Exs ("s97" (U "Cats") " adore " (U "fish.") (Ft "NDET"))
        ("s98" (U "The cat") " adored " (U "a fish.") (Ft "DET")))
   (P (C "DET") "可以是有定的 (" (C "DEFinite") ", 例如" (Q "the") "或" (Q "that") "), 不定的 (" (C "INDEFinite") ", 例如"
      (Q "a") "或" (Q "an") "), 或者是量词 (" (C "QNTFR") ", 例如" (Q "some") ", " (Q "every") "或" (Q "no")
      "). 有定限定词可以是指示词 (" (C "DEMonstrative") ", 即" (Q "this") ", " (Q "that") "等), 或者是词" (Q "the")
      " (无标记的情形), 或者是所有格 (" (C "POSSessive") ") " (C "NG") ". " (C "NG") (Q "the farmer's son")
      " (那个农夫的儿子) 以" (C "NG") (Q "the farmer") "作为其限定词, 并具有特征" (C "POSES") "来指示这一点.")
   (P (C "INDEF NG") "可以用数词作为限定词, 例如:")
   (Exs ("s99" (U "five") " gold rings")
        ("s100" (U "at least a dozen") " eggs"))
   (P "在这种情况下, 它具有特征" (C "NUMDET") "; 它也可以使用" (C "INDEF") "限定词, 例如" (Q "a")
      ". 无论在哪种情况下, 它都可以选择是否为疑问的 (" (C "QUESTion") "). " (C "NUMDET") "的疑问形式是" (Q "how many")
      ", 而其他情形的疑问形式是" (Q "which") "或" (Q "what") ".")
   (P "最后, " (C "NG") "可以由量词 (" (C "QNTFR")
      ") 来限定. 虽然可以按照各种不同的标准对量词进一步分类, 但我们是在语义中而不是在句法中这样做的. 在句法上使用的分类只有单数和复数之分 (见下文), 以及否定 ("
      (C "NEGative") ") 和非否定之分.")
   (P "如果" (C "NG") "是" (C "NUMD") "或" (C "QNTFR") ", 它就可以属于一种标记为" (C "OF") "的特殊类型, 例如:")
   (Exs ("s101" "three " (U "of") " the offices")
        ("s102" "all " (U "of") " your dreams"))
   (P (C "OF NG") "具有一个限定词 (" (C "DETerminer") "), 后面跟着" (Q "of") ", 再后面跟着一个有定的 (" (C "DEFinite") ") "
      (C "NG") ".")
   (P "具有限定词的" (C "NG") "还可以选择成为不完整的 (" (C "INCOMplete") "), 省去" (C "NOUN") ", 如:")
   (Exs ("s103" "Give me " (U "three."))
        ("s104" "I want " (U "none.")))
   (P "注意, 能够带有特征" (C "OF") "的情形和能够成为" (C "INCOM") "的情形之间存在着对应关系. 我们既不能说" (Q "the of them")
      ", 也不能说" (Q "Give me the.") ". 所有格是一个例外 (我们可以说" (Q "Give me Juan's.") ", 但不能说" (Q "Juan's of them")
      "), 它们被单独处理 (见下文).")
   (P "网络3的中间部分描述了" (C "NG") "可以充当的不同功能. 在描述" (C "CLAUSE") "时, 我们描述了" (C "NG") "用作" (C "SUBJ")
      ", " (C "COMP") "和各种类型的宾语 (" (C "OBJect") "). 此外, 它还可以充当" (C "PREPG") "的宾语 (" (C "PREPOBJ") "), 如:")
   (Exs ("s105" "the rape of " (U "the lock")))
   (P "如果它是我们的某个特殊的" (C "OF NG") "中" (Q "of") "的宾语, 它就称为" (C "OFOBJ") ":")
   (Exs ("s106" "none of " (U "your tricks")))
   (P (C "NG") "还可以用来指示时间 (" (C "TIME") "), 如:")
   (Exs ("s107" (U "Yesterday") " the world ended.")
        ("s108" (U "The day she left") ", all work stopped."))
   (P "最后, " (C "NG") "可以是另一个" (C "NG") "的所有格 (" (C "POSSessive") ") 限定词. 在下面的例子中:")
   (Exs ("s109" (U "the cook's") " kettles"))
   (P (C "NG") (Q "the cook") "具有特征" (C "POSS") ", 指示它是" (C "NG") (Q "the cook's kettle")
      " (那个厨师的水壶) 的限定词, 而后者具有特征" (C "POSES") ".")
   (P "当" (C "PRONG") "用作" (C "POSS") "时, 它必须使用专门的所有格代词, 例如" (Q "my") ", " (Q "your") "等. 我们可以在不完整的"
      (C "NG") "中使用" (C "POSS") ", 例如:")
   (Exs ("s110" "Show me " (U "yours."))
        ("s111" (U "John's") " is covered with mud."))
   (P "有一类特殊的代词用于这些" (C "NG") " (标记为" (C "DEFPOSS") "), 例如" (Q "yours") ", " (Q "mine") "等.")
   (P "继续看网络3的最后一部分, 我们看到人称和数的特征. 它们用来使名词与动词 (如果" (C "NG")
      "是主语) 以及限定词相匹配, 以避免不合语法的组合, 例如" (Q "these kangaroo") "或" (Q "the women wins") ". 就" (C "PRONG")
      "而言, 第一, 第二和第三人称的单数和复数都有专门的代词. 特征" (C "NFS") "只与第一人称单数代词 (" (Q "I") ", " (Q "me") ", "
      (Q "my") ", " (Q "mine") ") 一起出现, 而其他人称之间不作区分, 因为它们对于分析没有影响. 所有单数代词或其他单数" (C "NG")
      "都用特征" (C "NS") "标记. 代词" (Q "you") "总是被当作复数来处理, 而就语法来说, " (Q "we") ", " (Q "you") ", " (Q "they")
      "或任何复数 (" (C "NPL") ") " (C "NG") "之间都不作区分. 当然, 它们在语义上是有差别的, 这将在后面各章中考虑.")
   (SSec "2.3.6" "介词词组")
   (P (C "PREPG") "是一种比较简单的结构, 用来表达关系. 它由一个介词 (" (C "PREPosition") ") 和跟在后面的宾语 (" (C "PREPOBJ")
      ") 组成, 该宾语或者是" (C "NG") ", 或者是" (C "RSNG CLAUSE")
      ". 在有些情况下, 介词由两个或三个词的组合而不是单个词构成, 如:")
   (Exs ("s112" (U "next to") " the table")
        ("s113" (U "on top of") " the house"))
   (P "语法对此作了安排, 而词典列出了可能的组合及其意义. 这种组合中的词标记为" (C "PREP2") ". " (C "PREPG") "的网络见"
      (FigRef "30") ".")
   (Fg "30" fig:network4 "网络4")
   (P (C "PREPG") "可以以几种方式充当" (C "CLAUSE") "的成分. 它可以是补语 (" (C "COMPlement") "):")
   (Exs ("s114" "Is it " (U "in the kitchen") "?"))
   (P "可以是处所宾语 (" (C "LOBJ") "):")
   (Exs ("s115" "Put it " (U "on the table.")))
   (P "可以是附加语 (" (C "ADJUNCT") "):")
   (Exs ("s116" "He got it " (U "by selling his soul.")))
   (P "或者是施事 (" (C "AGENT") "):")
   (Exs ("s117" "It was bought " (U "by the devil.")))
   (P "如果" (C "PREPG") "是" (C "QUESTION CLAUSE") "的成分, 它可以通过以" (C "QUEST NG") "作为宾语而成为疑问成分:")
   (Exs ("s118" "in " (U "what city"))
        ("s119" "for " (U "how many days"))
        ("s120" "by " (U "whom")))
   (P "在这种情况下, " (C "PREPG") "也标记为" (C "QUEST") ". " (C "PREPREL CLAUSE") "包含" (C "RELPREPG") ":")
   (Exs ("s121" "the place " (U "in which") " she works"))
   (P "如果" (C "CLAUSE") "是" (C "UPQUEST") "或" (C "UPREL") ", 那么" (C "PREPG") "可以就是那个" (Q "缺少")
      "了提供向上指称的部分的成分. 在这种情况下, 它也标记为" (C "UPREL") ":")
   (Exs ("s122" "the lady I saw you " (U "with")))
   (P "或者" (C "UPQUEST") ":")
   (Exs ("s123" "Who did you knit it " (U "for") "?"))
   (P "在这些情况下, 它还标记为" (C "SHORT") ", 以指示宾语没有明确地出现在" (C "PREPG") "中. 如果它是" (C "DANGLING PREPQ") "或"
      (C "PREPREL CLAUSE") "中的" (C "PREPG") ", 它也可以是简短的:")
   (Exs ("s124" "what do you keep it " (U "in") "?"))
   (P "在" (C "NG") "之内, " (C "PREPG") "充当后置修饰语 (" (C "Q") "):")
   (Exs ("s125" "the man " (U "in the iron mask")))
   (P "或者充当" (C "OF NG") "的主体:")
   (Exs ("s126" "some " (U "of the people")))
   (SSec "2.3.7" "形容词词组")
   (P (C "ADJG") "是一种专门的单位, 用作内包小句的补语 (" (C "COMPlement") "), " (C "NG") "的后置修饰语 (" (C "Qualifier")
      "), 或者" (C "CLAUSE ADJUNCT") ". 其网络是:")
   (Fg "31" fig:network5 "网络5")
   (P "用作" (C "ADJUNCT") "的" (C "ADJG") "包含一个副词, 例如下面的" (Q "fast") ":")
   (Exs ("s127" "He could run " (U "faster than an arrow.")))
   (P "而不是形容词. (显然, 在制作这部语法的理论性版本时, 我们的术语在这样的地方需要作一些整理.) 另外两种类型的" (C "ADJG")
      "使用形容词, 如在后置修饰语 (" (C "Qualifier") ") 中:")
   (Exs ("s128" "a hotel " (U "as bad as the other one")))
   (P "或者在补语 (" (C "COMPlement") ") 中:")
   (Exs ("s129" "They were " (U "blissful.")))
   (P (C "ADJG") "的基本形式包括" (C "THAN") ":")
   (Exs ("s130" "holier " (U "than") " thou"))
   (P (C "AS") ":")
   (Exs ("s131" (U "as") " quick " (U "as") " a flash"))
   (P "比较级 (" (C "COMPARative") "):")
   (Exs ("s132" "This one is " (U "bigger.")))
   (P "或者疑问 (" (C "QUESTion") "):")
   (Exs ("s133" (U "How well") " can he take dictation?"))
   (P "网络的安排表明, 充当后置修饰语的" (C "ADJG") "只能是前两种形式" -- "我们不能不使用" (Q "than") "而说" (Q "a man bigger")
      ", 也不能说" (Q "a man big") ". 在像" (Q "anything") "这样的" (C "TPRON") "的特殊情形中, 如:")
   (Exs ("s134" "anything " (U "strange")))
   (P "词" (Q "strange") "被看作" (C "ADJ") ", 它是" (C "NG") "的直接成分, 而不是" (C "ADJG") ".")
   (P "这部语法还没有解释词" (Q "than") "的更复杂的用法.")
   ))
