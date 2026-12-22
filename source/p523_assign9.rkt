#lang racket
(provide p523_assign9.html)
(require SMathML "p523_utils.rkt")
(define (Nt* s) (Span (Nt s) (Sup "*")))
(define (LetAlt body)
  (Alt (Tt "(let ([") (Nt "uvar") " " (Nt "Value") (Tt "]") (Sup "*") (Tt ") ")
       (Nt body) (Tt ")")))
(define p523_assign9.html
  (TnTmPrelude
   #:title "P523 作业9"
   #:css "styles.css"
   (H1. "P523 作业9")
   (P523Head 9 "2009年3月9日")
   (H2 "翻译术语对照")
   (CTable
    (Row "英文" "中文")
    (Row "pass" "趟")
    (Row "language-dependent portion" "依赖于语言的部分")
    (Row "front-end" "前端")
    (Row "unique variable (uvar)" "唯一变量")
    (Row "label" "标签")
    (Row "suffix" "后缀")
    (Row "machine constraint" "机器约束")
    (Row "form" "形式")
    (Row "live" "活跃")
    (Row "frame" "帧")
    (Row "boilerplate code" "样板代码")
    (Row "run-time code" "运行时代码"))
   (H2. "背景" #:id "background")
   (P "在这次作业中, 我们开始编写编译器中依赖于语言的部分, 即编译器中把Scheme程序转换成UIL程序的部分. "
      "我们的第一个任务很简单: 实现一个Scheme子集, 它与UIL很像, 但以" (Code "let")
      "代替了" (Code "locals") "和" (Code "set!")
      ". 我们通过编写两个趟来把新子集中的程序转换成UIL, 其中一个趟把由let约束的变量的集合记录在一个"
      (Code "locals") "形式中, 另一个趟把" (Code "let") "表达式替换为" (Code "set!") "表达式.")
   (H2. "Scheme子集9" #:id "subset")
   (P "下面是我们这周要处理的Scheme子集的文法:"
      (Grammar
       (Rule "Program"
             (Alt (Tt "(letrec ([") (Nt "label") (Tt " (lambda (") (Nt* "uvar")
                  (Tt ") ") (Nt "Tail") (Tt ")]") (Sup "*") (Tt ") ") (Nt "Tail") (Tt ")")))
       (Rule "Tail"
             (Nt "Triv")
             (Alt (Tt "(") (Nt "binop") " " (Nt "Value") " " (Nt "Value") (Tt ")"))
             (Alt (Tt "(alloc ") (Nt "Value") (Tt ")"))
             (Alt (Tt "(") (Nt "Value") " " (Nt* "Value") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Tail") " " (Nt "Tail") (Tt ")"))
             (Alt (Tt "(begin ") (Nt* "Effect") " " (Nt "Tail") (Tt ")"))
             (LetAlt "Tail"))
       (Rule "Pred"
             (Tt "(true)")
             (Tt "(false)")
             (Alt (Tt "(") (Nt "relop") " " (Nt "Value") " " (Nt "Value") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Pred") " " (Nt "Pred") (Tt ")"))
             (Alt (Tt "(begin ") (Nt* "Effect") " " (Nt "Pred") (Tt ")"))
             (LetAlt "Pred"))
       (Rule "Effect"
             (Tt "(nop)")
             (Alt (Tt "(mset! ") (Nt "Value") " " (Nt "Value") " " (Nt "Value") (Tt ")"))
             (Alt (Tt "(") (Nt "Value") " " (Nt* "Value") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Effect") " " (Nt "Effect") (Tt ")"))
             (Alt (Tt "(begin ") (Nt* "Effect") " " (Nt "Effect") (Tt ")"))
             (LetAlt "Effect"))
       (Rule "Value"
             (Nt "Triv")
             (Alt (Tt "(") (Nt "binop") " " (Nt "Value") " " (Nt "Value") (Tt ")"))
             (Alt (Tt "(alloc ") (Nt "Value") (Tt ")"))
             (Alt (Tt "(") (Nt "Value") " " (Nt* "Value") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Value") " " (Nt "Value") (Tt ")"))
             (Alt (Tt "(begin ") (Nt* "Effect") " " (Nt "Value") (Tt ")"))
             (LetAlt "Value"))
       (Rule "Triv"
             (Alt (Nt "uvar") " | " (Nt "int") " | " (Nt "label")))))
   (P "唯一变量 (" (I "uvar") "), 标签 (" (I "label") "), 整数 (" (I "int")
      "), 二元运算符 (" (I "binop") ") 和关系运算符 (" (I "relop")
      ") 与UIL中的相同. 整数值上的机器约束也沿用UIL的.")
   (P "在一个" (I "Program") "中, 由" (Code "letrec") "表达式约束的每个" (I "label")
      "都必须有唯一的后缀, 由" (Code "lambda") "或" (Code "let") "表达式约束的每个"
      (I "uvar") "也都必须有唯一的后缀. (这比UIL更严格, UIL允许一个" (I "Body")
      "中的" (I "uvar") "与另一个" (I "Body") "中的" (I "uvar") "有相同的后缀.)")
   (H2. "要做的事" #:id "things-to-do")
   (P "为了处理新的源语言, 我们需要添加三个新的趟:"
      (Ul (Li (Code "verify-scheme") ",")
          (Li (Code "uncover-locals") ", 以及")
          (Li (Code "remove-let") ".")))
   (P "我们将在编译器中保留" (Code "verify-uil")
      ", 作为对依赖于语言的前端的检查, 所以我们编译器的前四个趟将是"
      (Code "verify-scheme") ", " (Code "uncover-locals") ", " (Code "remove-let")
      "和" (Code "verify-uil") ".")
   (P "新的趟在" (Ref "verify-scheme") "到" (Ref "remove-let") "中描述.")
   (H3. (Code "verify-scheme") #:id "verify-scheme")
   (P "这一趟与" (Code "verify-uil") "类似, 但必须反映语言的变化, 即添加了"
      (Code "let") ", 并去掉了" (Code "locals") "和" (Code "set!") ".")
   (H3. (Code "uncover-locals") #:id "uncover-locals")
   (P "这一趟扫描每个" (Code "lambda") "体或" (Code "letrec") "体, 找出该体中由"
      (Code "let") "表达式约束的所有变量, 并把这些变量记录在一个包在该体外面的"
      (Code "locals") "形式中.")
   (P "文法唯一的变化是引入了" (Code "locals") "形式."
      (Grammar
       (Rule "Program"
             (Alt (Tt "(letrec ([") (Nt "label") (Tt " (lambda (") (Nt* "uvar")
                  (Tt ") ") (Nt "Body") (Tt ")]") (Sup "*") (Tt ") ") (Nt "Body") (Tt ")")))
       (Rule "Body"
             (Alt (Tt "(locals (") (Nt* "uvar") (Tt ") ") (Nt "Tail") (Tt ")")))))
   (P "由于体中的代码没有变化, 每个文法辅助过程 (例如" (Code "Tail")
      ") 只需返回在该体中的" (Code "let") "表达式左边找到的唯一变量的列表.")
   (H3. (Code "remove-let") #:id "remove-let")
   (P "这一趟把输入程序中的每个" (Code "let") "表达式替换为" (Code "set!")
      "表达式, 即进行类似下面这样的转换:"
      (CodeB "(let ([" (I "x") " " (I "e") "] ...) " (I "body") ")  &rarr;  (begin (set! "
             (I "x") " " (I "e") ") ... " (I "new-body") ")")
      "其中" (I "new-body") "是递归处理" (I "body") "的结果.")
   (P "由于" (Code "let")
      "的各个右边的求值顺序是未指定的, 你可以考虑一下如何重新排列上面的变换所产生的赋值, "
      "使最终的汇编代码更短和/或更高效. 例如, 通过重新排列赋值, "
      "你也许能产生这样一个程序, 其中跨越调用而活跃, 因而必须保存在帧中的变量更少.")
   (P "这一趟的输出属于UIL, 它的文法在" (LINK "作业8" "p523_assign8.html") "中给出.")
   (H2. "样板代码与运行时代码" #:id "boilerplate")
   (P "样板代码和运行时代码没有变化.")
   (H2. "测试" #:id "testing")
   (P "这次作业的一小集不合法的和合法的测试已经发布在" (Code "tests9.ss")
      "中. 你应当确保你的编译器的各趟至少在这集测试上能正常工作.")
   (H2. "编码提示" #:id "hints")
   (P "在开始之前, 研究一下在线编译器对几个例子的输出.")
   (P "在" (Code "remove-let") "中使用" (Code "make-begin") ", 以避免嵌套的"
      (Code "begin") "表达式.")
   ))
