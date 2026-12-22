#lang racket
(provide p523_assign15.html)
(require SMathML "p523_utils.rkt")
(define (Star s) (Span (Nt s) (Sup "*")))
(define (Plus s) (Span (Nt s) (Sup "+")))
(define $e (I "e"))
(define $t (I "t"))
(define $e1 (Nt "e" "1"))
(define $e2 (Nt "e" "2"))
(define $e3 (Nt "e" "3"))
(define p523_assign15.html
  (TnTmPrelude
   #:title "P523 作业15"
   #:css "styles.css"
   (H1. "P523 作业15")
   (P523Head 15 "2009年4月19日")
   (H2 "翻译术语对照")
   (CTable
    (Row "英文" "中文")
    (Row "pass" "趟")
    (Row "parser" "句法分析器")
    (Row "unquoted / quoted" "未被引用的 / 被引用的")
    (Row "datum" "数据")
    (Row "empty list" "空表")
    (Row "implicit begin" "隐式的begin")
    (Row "one-armed if" "单臂的if")
    (Row "primitive" "原语")
    (Row "keyword" "关键字")
    (Row "scope" "作用域")
    (Row "binding / unbound" "绑定 / 未绑定的")
    (Row "shadowing" "遮蔽")
    (Row "unique variable (uvar)" "唯一变量")
    (Row "well formed" "良构的")
    (Row "fresh" "新鲜的")
    (Row "helper" "辅助函数")
    (Row "environment" "环境")
    (Row "association list" "关联列表")
    (Row "action procedure" "动作过程")
    (Row "boilerplate code" "样板代码")
    (Row "run-time code" "运行时代码"))
   (H2. "背景" #:id "background")
   (P "在这一趟中, 我们通过把" (Code "verify-scheme")
      "替换为一个Scheme句法分析器来完成我们的编译器 (耶!). 这个句法分析器识别一个更丰富的语言, 它允许:"
      (Ul (Li "未被引用的fixnum, 布尔和空表常量;")
          (Li "变量是任意的符号;")
          (Li (Code "lambda") ", " (Code "let") "和" (Code "letrec") "的主体是隐式的"
              (Code "begin") "表达式;")
          (Li "单臂的" (Code "if") "表达式;")
          (Li (Code "or") "和" (Code "and") ";")
          (Li "对原语" (Code "not") "的调用.")))
   (P "在最终的源语言中, 一个变量可以被多个" (Code "lambda") ", " (Code "let") "和"
      (Code "letrec") "表达式绑定, 其作用域按通常的Scheme规则确定. 没有保留的名字, "
      "所以一个关键字或原语的名字在对该名字的" (Code "lambda") ", " (Code "let") "或"
      (Code "letrec") "绑定的作用域内会失去其特殊含义. 例如,"
      (CodeB "(let ([if (lambda (x y z) z)]) (if #t 0 1))")
      "是一个合法的程序, 它求值为1.")
   (H2. "Scheme子集15" #:id "subset")
   (P "下面是我们本周要处理的Scheme子集的文法:"
      (Grammar
       (Rule "Program"
             (Nt "Expr"))
       (Rule "Expr"
             (Nt "constant")
             (Nt "var")
             (Alt (Tt "(quote ") (Nt "datum") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Expr") " " (Nt "Expr") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Expr") " " (Nt "Expr") " " (Nt "Expr") (Tt ")"))
             (Alt (Tt "(and ") (Star "Expr") (Tt ")"))
             (Alt (Tt "(or ") (Star "Expr") (Tt ")"))
             (Alt (Tt "(begin ") (Star "Expr") " " (Nt "Expr") (Tt ")"))
             (Alt (Tt "(lambda (") (Star "uvar") (Tt ") ") (Plus "Expr") (Tt ")"))
             (Alt (Tt "(let ([") (Nt "var") " " (Nt "Expr") (Tt "]") (Sup "*") (Tt ") ")
                  (Plus "Expr") (Tt ")"))
             (Alt (Tt "(letrec ([") (Nt "var") " " (Nt "Expr") (Tt "]") (Sup "*") (Tt ") ")
                  (Plus "Expr") (Tt ")"))
             (Alt (Tt "(set! ") (Nt "uvar") " " (Nt "Expr") (Tt ")"))
             (Alt (Tt "(") (Nt "prim") " " (Star "Expr") (Tt ")"))
             (Alt (Tt "(") (Nt "Expr") " " (Star "Expr") (Tt ")"))))
      "其中:"
      (Ul (Li (I "constant") "是" (Code "#t") ", " (Code "#f") ", " (Code "()")
              "或一个fixnum;")
          (Li "fixnum是一个精确整数;")
          (Li (I "datum") "是一个常量, 由" (I "datum") "构成的序对, 或由" (I "datum")
              "构成的向量; 以及")
          (Li (I "var") "是一个任意的符号.")))
   (P "原语的集合现在包括单参数的" (Code "not")
      "运算符, 除此之外没有变化. fixnum上的约束没有变化.")
   (H2. "要做的事" #:id "things-to-do")
   (P "这次作业我们有两件事要做:"
      (Ul (Li "把" (Code "verify-scheme") "替换为一个新的趟" (Code "parse-scheme"))
          (Li "确保整个编译器能正常工作.")))
   (P "你必须上交你的每一趟的代码, 即" (Code "parse-scheme")
      "以及把源程序编译成汇编语言程序所需的所有其他趟. "
      "由于你的趟可能与我们的不同, 你提交的文件还应当适当地设置" (Code "compiler-passes")
      "参数, 让我们能够运行你的编译器.")
   (H3. (Code "parse-scheme") #:id "parse-scheme")
   (P "这一趟要完成几项任务:"
      (Ul (Li "验证输入程序的句法是正确的;")
          (Li "验证没有未绑定的变量;")
          (Li "把所有变量转换成唯一变量, 并正确地处理标识符 (其他变量, 关键字名字和原语名字) 的遮蔽;")
          (Li "把未被引用的常量转换成被引用的常量;")
          (Li "验证每个常量和被引用的数据都是良构的, 其中每个fixnum都在fixnum的范围内;")
          (Li "用语言中的其他表达式改写" (Code "not") "调用, " (Code "and") "表达式和"
              (Code "or") "表达式.")))
   (P "大体上说, 这一趟必须识别源语言中的程序, 拒绝其他所有程序, 并把源语言中的程序替换成"
      (LINK "作业14" "p523_assign14.html") "的源语言中的程序.")
   (P "这一趟应当按照下面的规约展开" (Code "not") "调用, " (Code "and") "表达式和"
      (Code "or") "表达式:"
      (CodeB "(not " $e ")  &rarr;  (if " $e " '#f '#t)")
      (CodeB "(and)  &rarr;  '#t
(and " $e ")  &rarr;  " $e "
(and " $e1 " " $e2 " " $e3 " ...)  &rarr;
  (if " $e1 " (and " $e2 " " $e3 " ...) '#f)")
      (CodeB "(or)  &rarr;  '#f
(or " $e ")  &rarr;  " $e "
(or " $e1 " " $e2 " " $e3 " ...)  &rarr;
  (let ([" $t " " $e1 "]) (if " $t " " $t " (or " $e2 " " $e3 " ...)))")
      "其中" $t "是一个新鲜的唯一变量, 并且嵌套的对" (Code "and") "和" (Code "or")
      "的调用会被递归地展开.")
   (P "你也许会忍不住想对出现在" (Code "if") "表达式的测试部分的" (Code "not")
      "调用作特殊处理, 如下:"
      (CodeB "(if (not " $e1 ") " $e2 " " $e3 ")  &rarr;  (if " $e1 " " $e3 " " $e2 ")")
      "但如果你的" (Code "optimize-jumps") "趟工作正常, 这样做应当不会产生任何更好的汇编代码.")
   (P "在我们的实现中, 我们给" (Code "Expr")
      "辅助函数传递一个环境, 它表示为一个关联列表, 把标识符映射到动作过程. "
      "每个动作过程接受一个环境和一个表达式, 并适当地变换它的输入表达式. "
      "初始的环境包含每个关键字和原语名字的绑定. 例如, 我们的" (Code "and")
      "动作过程匹配输入表达式的句法, 并按照上面给出的展开把它转换成嵌套的" (Code "if")
      "表达式."
      (CodeB "(lambda (env x)
  (match x
    [(and ,[(Expr env) -> x*] ...)
     (if (null? x*)
         '(quote #t)
         (let f ([x* x*])
           (let ([x (car x*)] [x* (cdr x*)])
             (if (null? x*)
                 x
                 `(if ,x ,(f x*) (quote #f))))))]
    [,x (error who \"invalid Expr ~s\" x)]))"))
   (P "当遇到一个变量绑定时, 就把一个从该变量到一个通用的" (Q "变量")
      "动作过程的关联加到表示环境的关联列表的前端, 从而遮蔽任何已有的绑定.")
   (P "不过, 你可以按你喜欢的任何方式组织你的代码.")
   (H2. "样板代码与运行时代码" #:id "boilerplate")
   (P "样板代码和运行时代码没有变化.")
   (H2. "测试" #:id "testing")
   (P "这次作业的一小集不合法的和合法的测试已经发布在" (Code "tests15.ss")
      "中. 你应当确保你的编译器的各趟至少在这集测试上能正常工作.")
   (P "本周一定要既测试合法的测试, 也测试不合法的测试, 因为你的" (Code "parse-scheme")
      "趟负责拒绝不合法的输入.")
   (H2. "编码提示" #:id "hints")
   (P "在开始之前, 先研究一下在线编译器对若干例子的输出.")
   ))
