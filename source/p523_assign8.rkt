#lang racket
(provide p523_assign8.html)
(require SMathML "p523_utils.rkt")
(define (Ii s) (Mi s #:attr* '((mathvariant "italic"))))
(define $base (Ii "base"))
(define $offset (Ii "offset"))
(define $val (Ii "val"))
(define Value* (Span (Nt "Value") (Sup "*")))
(define p523_assign8.html
  (TnTmPrelude
   #:title "P523 作业8"
   #:css "styles.css"
   (H1. "P523 作业8")
   (P523Head 8 "2009年3月2日")
   (H2 "翻译术语对照")
   (CTable
    (Row "英文" "中文")
    (Row "pass" "趟")
    (Row "verifier" "验证器")
    (Row "universal intermediate language (UIL)" "通用中间语言")
    (Row "primitive" "原语")
    (Row "allocation pointer" "分配指针")
    (Row "heap" "堆")
    (Row "word size" "字长")
    (Row "unique variable (uvar)" "唯一变量")
    (Row "machine constraint" "机器约束")
    (Row "boilerplate code" "样板代码"))
   (H2. "背景" #:id "background")
   (P "在本作业中, 我们完成我们的" (Q "通用中间语言")
      " (UIL), 这是一种独立于源语言的中间语言, 因而适合作为多种源语言的目标.")
   (P "为了完成UIL, 我们需要添加用于分配存储空间, 在已分配的存储空间中存储数据, "
      "以及从已分配的存储空间中取出数据的原语.")
   (H2. "UIL" #:id "uil")
   (P "下面是UIL的文法. 它在我们之前的中间语言的基础上添加了" (Code "alloc") ", "
      (Code "mref") "和" (Code "mset!") "原语."
      (Grammar
       (Rule "Program"
             (Alt (Tt "(letrec ([") (Nt "label") (Tt " (lambda (") (Nt "uvar") (Sup "*")
                  (Tt ") ") (Nt "Body") (Tt ")]") (Sup "*") (Tt ") ") (Nt "Body") (Tt ")")))
       (Rule "Body"
             (Alt (Tt "(locals (") (Nt "uvar") (Sup "*") (Tt ") ") (Nt "Tail") (Tt ")")))
       (Rule "Tail"
             (Nt "Triv")
             (Alt (Tt "(alloc ") (Nt "Value") (Tt ")"))
             (Alt (Tt "(mref ") (Nt "Value") " " (Nt "Value") (Tt ")"))
             (Alt (Tt "(") (Nt "binop") " " (Nt "Value") " " (Nt "Value") (Tt ")"))
             (Alt (Tt "(") (Nt "Value") " " Value* (Tt ")"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Tail") " " (Nt "Tail") (Tt ")"))
             (Alt (Tt "(begin ") (Nt "Effect") (Sup "*") " " (Nt "Tail") (Tt ")")))
       (Rule "Pred"
             (Tt "(true)")
             (Tt "(false)")
             (Alt (Tt "(") (Nt "relop") " " (Nt "Value") " " (Nt "Value") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Pred") " " (Nt "Pred") (Tt ")"))
             (Alt (Tt "(begin ") (Nt "Effect") (Sup "*") " " (Nt "Pred") (Tt ")")))
       (Rule "Effect"
             (Tt "(nop)")
             (Alt (Tt "(set! ") (Nt "uvar") " " (Nt "Value") (Tt ")"))
             (Alt (Tt "(mset! ") (Nt "Value") " " (Nt "Value") " " (Nt "Value") (Tt ")"))
             (Alt (Tt "(") (Nt "Value") " " Value* (Tt ")"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Effect") " " (Nt "Effect") (Tt ")"))
             (Alt (Tt "(begin ") (Nt "Effect") (Sup "*") " " (Nt "Effect") (Tt ")")))
       (Rule "Value"
             (Nt "Triv")
             (Alt (Tt "(alloc ") (Nt "Value") (Tt ")"))
             (Alt (Tt "(mref ") (Nt "Value") " " (Nt "Value") (Tt ")"))
             (Alt (Tt "(") (Nt "binop") " " (Nt "Value") " " (Nt "Value") (Tt ")"))
             (Alt (Tt "(") (Nt "Value") " " Value* (Tt ")"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Value") " " (Nt "Value") (Tt ")"))
             (Alt (Tt "(begin ") (Nt "Effect") (Sup "*") " " (Nt "Value") (Tt ")")))
       (Rule "Triv"
             (Alt (Nt "uvar") " | " (Nt "int") " | " (Nt "label")))))
   (P "唯一变量 (" (I "uvar") "), 标签 (" (I "label") "), 整数 (" (I "int")
      "), 二元运算符 (" (I "binop") ") 和关系运算符 (" (I "relop")
      ") 都与上一个作业中描述的中间语言相同. 对整数值的机器约束也沿用上一个子集.")
   (H2. "语义" #:id "semantics")
   (P (Code "(alloc " (I "expr") ")") "对" (I "expr") "求值, 产生一个值" $n
      ", 通过增加分配指针寄存器来保留" $n "个字节的存储空间, 并返回这块存储空间的基地址. 值"
      $n "应当是宿主机器字长的倍数. 分配指针寄存器应当通过helpers.ss中新的变量"
      (Code "allocation-pointer-register") "来确定.")
   (P (Code "(mset! " (I "base-expr") " " (I "offset-expr") " " (I "expr") ")")
      "对" (I "base-expr") ", " (I "offset-expr") "和" (I "expr") "求值, 产生值"
      $base ", " $offset "和" $val ". 它把" $val "存储在地址" (&+ $base $offset) "处.")
   (P (Code "(mref " (I "base-expr") " " (I "offset-expr") ")")
      "对" (I "base-expr") "和" (I "offset-expr") "求值, 产生值" $base "和" $offset
      ". 它返回存储在地址" (&+ $base $offset) "处的值.")
   (H2. "要做的事" #:id "things-to-do")
   (P "必须编写一个新的趟" (Code "verify-uil")
      ", 它将永久保留在我们的编译器中, 即使在我们开始编写编译器中依赖于语言的部分之后也是如此, "
      "用来检查依赖于语言的部分是否生成了良构的UIL代码. 这一趟只需直接修改上周的验证器.")
   (P "本作业的一大挑战是, 除了添加" (Code "verify-uil")
      "之外, 由你自己决定支持这三个新原语所需的修改. 我们会在课上讨论总体策略的各种可能. "
      "你可以使用你能找到的任何其他资源, 包括这门课现在和以前的学生. 和往常一样, "
      "你必须声明任何合作, 并且对你的代码的修改必须主要是你自己的工作. "
      "在你尝试执行你的计划时, 教师会帮助你解决出现的问题, "
      "但除了主持课上的讨论之外, 他们会尽量避免给你任何策略上的指导.")
   (P "本周的文档尤其重要, 其中应当包括对你的策略的详细描述. "
      "我们鼓励你尽早起草这份描述, 并在编写编译器的过程中使它保持最新. 这将帮助你完善你的思考.")
   (H2. "样板代码与运行时代码" #:id "boilerplate")
   (P "运行时代码没有变化, 但样板代码必须把分配指针寄存器初始化为堆的基地址. "
      "helpers.ss中的" (Code "emit-program") "现在会生成做这件事的样板代码.")
   (H2. "测试" #:id "testing")
   (P "本作业的一小集不合法的和合法的测试将于本周晚些时候发布在" (Code "tests8.ss")
      "中, 其中可能包括班上学生提交的测试. 你应当确保你的编译器的各趟至少在这集测试上能正常工作.")
   ))
