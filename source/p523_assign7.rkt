#lang racket
(provide p523_assign7.html)
(require SMathML "p523_utils.rkt")
(define (Ind k . html*)
  (keyword-apply Span '(#:attr*) `(((style ,(format "padding-left: ~aem" k)))) html*))
(define (Star s) (Span (Nt s) (Sup "*")))
(define (Plus s) (Span (Nt s) (Sup "+")))
(define (Sm . x*) (apply Span x*))
(define $n-1 (Sm (I "n") "&minus;1"))
(define $k-1 (Sm (I "k") "&minus;1"))
(define $n+k-1 (Sm (I "n") "+" (I "k") "&minus;1"))
(define p523_assign7.html
  (TnTmPrelude
   #:title "P523 作业7"
   #:css "styles.css"
   (H1. "P523 作业7")
   (P523Head 7 "2009年2月24日")
   (H2 "翻译术语对照")
   (CTable
    (Row "英文" "中文")
    (Row "pass" "趟")
    (Row "nontail call" "非尾调用")
    (Row "calling conventions" "调用约定")
    (Row "caller / callee" "调用者 / 被调用者")
    (Row "caller-save register" "调用者保存的寄存器")
    (Row "frame" "帧")
    (Row "frame pointer" "帧指针")
    (Row "frame variable" "帧变量")
    (Row "new frame / new-frame variable" "新帧 / 新帧变量")
    (Row "frame home" "帧中的归宿")
    (Row "unique variable (uvar)" "唯一变量")
    (Row "label" "标签")
    (Row "location" "位置")
    (Row "machine constraint" "机器约束")
    (Row "context (Value/Effect)" "(值/效应) 上下文")
    (Row "return point" "返回点")
    (Row "return-value register" "返回值寄存器")
    (Row "parameter register" "参数寄存器")
    (Row "live / live range" "活跃 / 活跃范围")
    (Row "call-live" "跨调用活跃")
    (Row "conflict graph / conflict table" "冲突图 / 冲突表")
    (Row "spill" "溢出")
    (Row "register allocation" "寄存器分配")
    (Row "helper" "辅助函数")
    (Row "body / body wrapper" "主体 / 主体包装")
    (Row "flow sensitive" "流敏感的")
    (Row "offset" "偏移量")
    (Row "boilerplate code" "样板代码")
    (Row "run-time code" "运行时代码"))
   (H2. "背景" #:id "background")
   (P "在这次作业中, 我们对源语言做一处改动: 加入非尾调用. "
      "虽然对语言来说这是一个简单的改动, 但它在许多方面影响着编译器.")
   (H2. "调用约定" #:id "calling-conventions")
   (P "为了处理非尾调用, 我们需要在" (LINK "作业6" "p523_assign6.html")
      "给出的调用约定上再补充几条说明"
      "{译注: 原文此处写作" (Q "given in :")
      ", 引用的对象缺失了. 从上下文看, 指的应是作业6第2章给出的调用约定.}:"
      (Ul (Li "在非尾调用处, 调用者负责把帧指针移到它自己的帧之上, "
              "以建立被调用者的帧, 并把被调用者的帧参数放进被调用者的帧中; 以及")
          (Li "在返回处, 被调用者负责确保帧指针重新指向它的帧的底部.")))
   (H2. "Scheme子集6" #:id "subset")
   (P "我们本周要处理的Scheme子集的文法在" (I "Value") "和" (I "Effect")
      "上下文中加入了非尾调用."
      (Grammar
       (Rule "Program"
             (Alt (Tt "(letrec ([") (Nt "label") (Tt " (lambda (") (Star "uvar")
                  (Tt ") ") (Nt "Body") (Tt ")]") (Sup "*") (Tt ") ") (Nt "Body") (Tt ")")))
       (Rule "Body"
             (Alt (Tt "(locals (") (Star "uvar") (Tt ") ") (Nt "Tail") (Tt ")")))
       (Rule "Tail"
             (Nt "Triv")
             (Alt (Tt "(") (Nt "binop") " " (Nt "Value") " " (Nt "Value") (Tt ")"))
             (Alt (Tt "(") (Nt "Value") " " (Star "Value") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Tail") " " (Nt "Tail") (Tt ")"))
             (Alt (Tt "(begin ") (Star "Effect") " " (Nt "Tail") (Tt ")")))
       (Rule "Pred"
             (Tt "(true)")
             (Tt "(false)")
             (Alt (Tt "(") (Nt "relop") " " (Nt "Value") " " (Nt "Value") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Pred") " " (Nt "Pred") (Tt ")"))
             (Alt (Tt "(begin ") (Star "Effect") " " (Nt "Pred") (Tt ")")))
       (Rule "Effect"
             (Tt "(nop)")
             (Alt (Tt "(set! ") (Nt "uvar") " " (Nt "Value") (Tt ")"))
             (Alt (Tt "(") (Nt "Value") " " (Star "Value") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Effect") " " (Nt "Effect") (Tt ")"))
             (Alt (Tt "(begin ") (Star "Effect") " " (Nt "Effect") (Tt ")")))
       (Rule "Value"
             (Nt "Triv")
             (Alt (Tt "(") (Nt "binop") " " (Nt "Value") " " (Nt "Value") (Tt ")"))
             (Alt (Tt "(") (Nt "Value") " " (Star "Value") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Value") " " (Nt "Value") (Tt ")"))
             (Alt (Tt "(begin ") (Star "Effect") " " (Nt "Value") (Tt ")")))
       (Rule "Triv"
             (Alt (Nt "uvar") " | " (Nt "int") " | " (Nt "label")))))
   (P "唯一变量 (" (I "uvar") "), 标签 (" (I "label") "), 整数 (" (I "int")
      "), 二元运算符 (" (I "binop") ") 和关系运算符 (" (I "relop")
      ") 与前一个子集相比没有变化. 整数值上的机器约束也沿用前一个子集.")
   (H2. "要做的事" #:id "things-to-do")
   (P "为了处理新的源语言, 我们需要对下面这些趟做小的更新:"
      (Ul (Li (Code "verify-scheme") ",")
          (Li (Code "remove-complex-opera*") ",")
          (Li (Code "flatten-set!") ",")
          (Li (Code "select-instructions") ",")
          (Li (Code "uncover-register-conflict") ",")
          (Li (Code "assign-registers") ",")
          (Li (Code "assign-frame") ",")
          (Li (Code "finalize-frame-locations") ", 以及")
          (Li (Code "finalize-locations") ";"))
      "对下面这些趟做大的更新:"
      (Ul (Li (Code "impose-calling-conventions") ",")
          (Li (Code "uncover-frame-conflict") ", 以及")
          (Li (Code "discard-call-live") ";"))
      "重写:"
      (Ul (Li (Code "expose-frame-var") ";"))
      "加入:"
      (Ul (Li (Code "pre-assign-frame") ", 以及")
          (Li (Code "assign-new-frame") ";"))
      "丢弃:"
      (Ul (Li (Code "introduce-allocation-forms") "."))
      "并对我们的寄存器分配趟和帧分配趟的迭代做一处小的改动.")
   (P "这看起来工作量很大, 事实也确实如此. 幸运的是, 唯一全新的趟是"
      (Code "assign-new-frame") ", 因为" (Code "pre-assign-frame")
      "本质上与" (Code "assign-frame") "相同.")
   (P "新的趟和更新了的趟在" (Ref "verify-scheme") "到" (Ref "expose-basic-blocks")
      "中描述. 迭代上的改动在" (Ref "iterating") "中描述.")
   (H3. (Code "verify-scheme") #:id "verify-scheme")
   (P "这一趟需要两处简单的添加, 每处一个" (Code "match")
      "子句, 用来处理" (I "Value") "和" (I "Effect") "上下文中的非尾调用.")
   (H3. (Code "remove-complex-opera*") #:id "remove-complex-opera")
   (P "这一趟需要两处简单的添加, 每处一个" (Code "match")
      "子句, 用来处理" (I "Value") "和" (I "Effect") "上下文中的非尾调用.")
   (H3. (Code "flatten-set!") #:id "flatten-set")
   (P "这一趟需要两处简单的添加, 每处一个" (Code "match")
      "子句, 用来处理" (I "Value") "和" (I "Effect") "上下文中的非尾调用.")
   (P "这一趟的输出的文法如下."
      (Grammar
       (Rule "Program"
             (Alt (Tt "(letrec ([") (Nt "label") (Tt " (lambda (") (Star "uvar")
                  (Tt ") ") (Nt "Body") (Tt ")]") (Sup "*") (Tt ") ") (Nt "Body") (Tt ")")))
       (Rule "Body"
             (Alt (Tt "(locals (") (Star "uvar") (Tt ") ") (Nt "Tail") (Tt ")")))
       (Rule "Tail"
             (Nt "Triv")
             (Alt (Tt "(") (Nt "binop") " " (Nt "Triv") " " (Nt "Triv") (Tt ")"))
             (Alt (Tt "(") (Nt "Triv") " " (Star "Triv") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Tail") " " (Nt "Tail") (Tt ")"))
             (Alt (Tt "(begin ") (Star "Effect") " " (Nt "Tail") (Tt ")")))
       (Rule "Pred"
             (Tt "(true)")
             (Tt "(false)")
             (Alt (Tt "(") (Nt "relop") " " (Nt "Triv") " " (Nt "Triv") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Pred") " " (Nt "Pred") (Tt ")"))
             (Alt (Tt "(begin ") (Star "Effect") " " (Nt "Pred") (Tt ")")))
       (Rule "Effect"
             (Tt "(nop)")
             (Alt (Tt "(set! ") (Nt "uvar") " " (Nt "Triv") (Tt ")"))
             (Alt (Tt "(set! ") (Nt "uvar") (Tt " (") (Nt "binop") " " (Nt "Triv") " "
                  (Nt "Triv") (Tt "))"))
             (Alt (Tt "(set! ") (Nt "uvar") (Tt " (") (Nt "Triv") " " (Star "Triv") (Tt "))"))
             (Alt (Tt "(") (Nt "Triv") " " (Star "Triv") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Effect") " " (Nt "Effect") (Tt ")"))
             (Alt (Tt "(begin ") (Star "Effect") " " (Nt "Effect") (Tt ")")))
       (Rule "Triv"
             (Alt (Nt "uvar") " | " (Nt "int") " | " (Nt "label")))))
   (H3. (Code "impose-calling-conventions") #:id "impose-calling-conventions")
   (P "这一趟同样需要两处添加, 每处一个" (Code "match")
      "子句, 用来处理非尾调用; 此外, 它还必须为它找到的非尾调用记录下传出的帧变量的列表. "
      "(如果你的这一趟还不处理" (I "Pred") "和" (I "Effect") "表达式, 那么现在就得处理了.)")
   (P "对于" (I "Effect") "上下文中的非尾调用, 这一趟应当进行如下的变换:"
      (CodeB "(" (I "proc") " " (Nt "e" "0") " ... " (Nt "e" $n-1) " " (Nt "e" (I "n"))
             " ... " (Nt "e" $n+k-1) ")
  &rArr;  (return-point " (I "rp-label") "
        (begin
          (set! " (Nt "nfv" "0") " " (Nt "e" (I "n")) ")
          ...
          (set! " (Nt "nfv" $k-1) " " (Nt "e" $n+k-1) ")
          (set! " (Nt "p" "0") " " (Nt "e" "0") ")
          ...
          (set! " (Nt "p" $n-1) " " (Nt "e" $n-1) ")
          (set! " (I "ra") " " (I "rp-label") ")
          (" (I "proc") " " (I "fp") " " (I "ra") " " (Nt "p" "0") " ... " (Nt "p" $n-1)
             " " (Nt "nfv" "0") " ... " (Nt "nfv" $k-1) ")))")
      "其中变量" (Nt "nfv" "0") "到" (Nt "nfv" $k-1) "是新鲜的唯一变量, 而"
      (I "rp-label") "是一个新鲜的标签. "
      "{译注: 原文最后一行写作" (Code "... " (Nt "fv" $k-1))
      ", 应为" (Code "... " (Nt "nfv" $k-1)) "的笔误.}")
   (P "变量的列表" (Code "(" (Nt "nfv" "0") " ... " (Nt "nfv" $k-1) ")")
      "还必须作为新帧之一记录在包在主体外面的" (Code "new-frames")
      "形式 (见下面的文法) 中. 最容易的做法是把它们加到一个不断增长的列表上, "
      "这个列表存放在" (Code "Body") "辅助函数的一个局部变量中. 其他的辅助函数也都需要塞进"
      (Code "Body") "里面.")
   (P "我们使用新帧变量而非帧变量, 是因为我们还不知道传出的帧会位于何处, "
      "也就是说, 还不知道调用者的帧有多大. 这将由新的趟" (Code "assign-new-frame") "决定.")
   (P "新帧变量的赋值之间的相对顺序无关紧要, 寄存器变量的赋值之间的顺序也是如此. "
      "不过, 所有新帧变量的赋值都应当出现在所有寄存器赋值之前, 以限制参数寄存器的活跃范围.")
   (P "对于出现在赋值右侧的非尾调用, 这一趟应当进行与上面本质上相同的变换, 只不过要在"
      (Code "return-point") "形式之后跟上一个赋值, 把返回值寄存器赋给左侧的变量, "
      "被调用者会把它的值留在这个寄存器中."
      (CodeB "(set! " (I "uvar") "
  (" (I "proc") " " (Nt "e" "0") " ... " (Nt "e" $n-1) " " (Nt "e" (I "n"))
             " ... " (Nt "e" $n+k-1) "))
  &rArr;  (begin
        " (I "如上的return-point代码") "
        (set! " (I "uvar") " " (I "rv") "))"))
   (P "最简单的做法是回调" (Code "Effect") "辅助函数来处理这个调用, 然后用赋值构建"
      (Code "begin") "表达式, 所用的" (Code "match") "子句类似下面这样."
      (CodeB "[(set! ,var (,rator ,rand* ...))
 (make-begin
   `(,(Effect `(,rator ,rand* ...))
     (set! ,var ,return-value-register)))]"))
   (P "包在主体外面的新的" (Code "new-frames")
      "形式为主体中找到的每个帧 (按顺序) 列出新帧变量. 例如:"
      (CodeB "(new-frames ((nfv.17 nfv.18 nfv.19) (nfv.20)) " (I "tail") ")")
      "声明了" (I "tail") "包含两个" (Code "return-point")
      "形式, 其中一个有三个传出的新帧参数 (" (I "nfv.17") ", " (I "nfv.18") "和"
      (I "nfv.19") "), 另一个有一个新帧参数 (" (I "nfv.20")
      "). 这些列表不必按任何特定的顺序出现, 但在每个列表之内, "
      "第一个传出参数必须列在第一位, 第二个其次, 依此类推.")
   (P "这一趟还必须做一件事, 那就是把每个新帧变量都包括在" (Code "locals")
      "形式中. 如果不这样做, " (Code "uncover-frame-conflict")
      "就不会知道要在冲突表中为它们建立关联.")
   (P "这一趟的输出的文法如下."
      (Grammar
       (Rule "Program"
             (Alt (Tt "(letrec ([") (Nt "label") (Tt " (lambda () ")
                  (Nt "Body") (Tt ")]") (Sup "*") (Tt ") ") (Nt "Body") (Tt ")")))
       (Rule "Body"
             (Alt (Tt "(locals (") (Star "uvar") (Tt ")") (Br)
                  (Ind 1 (Tt "(new-frames (") (Star "Frame") (Tt ") ") (Nt "Tail") (Tt "))"))))
       (Rule "Frame"
             (Alt (Tt "(") (Star "uvar") (Tt ")")))
       (Rule "Tail"
             (Alt (Tt "(") (Nt "Triv") " " (Star "Loc") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Tail") " " (Nt "Tail") (Tt ")"))
             (Alt (Tt "(begin ") (Star "Effect") " " (Nt "Tail") (Tt ")")))
       (Rule "Pred"
             (Tt "(true)")
             (Tt "(false)")
             (Alt (Tt "(") (Nt "relop") " " (Nt "Triv") " " (Nt "Triv") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Pred") " " (Nt "Pred") (Tt ")"))
             (Alt (Tt "(begin ") (Star "Effect") " " (Nt "Pred") (Tt ")")))
       (Rule "Effect"
             (Tt "(nop)")
             (Alt (Tt "(set! ") (Nt "Var") " " (Nt "Triv") (Tt ")"))
             (Alt (Tt "(set! ") (Nt "Var") (Tt " (") (Nt "binop") " " (Nt "Triv") " "
                  (Nt "Triv") (Tt "))"))
             (Alt (Tt "(return-point ") (Nt "label") (Tt " (") (Nt "Triv") " " (Star "Loc") (Tt "))"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Effect") " " (Nt "Effect") (Tt ")"))
             (Alt (Tt "(begin ") (Star "Effect") " " (Nt "Effect") (Tt ")")))
       (Rule "Loc"
             (Alt (Nt "reg") " | " (Nt "fvar")))
       (Rule "Var"
             (Alt (Nt "uvar") " | " (Nt "Loc")))
       (Rule "Triv"
             (Alt (Nt "Var") " | " (Nt "int") " | " (Nt "label")))))
   (H3. (Code "uncover-frame-conflict") #:id "uncover-frame-conflict")
   (P "这一趟需要添加一个" (Code "match") "子句来处理非尾调用, 即" (Code "return-point")
      "形式. 此外, 它还必须确定" (Em "跨调用活跃")
      "的变量和帧位置的集合. 如果一个变量或帧位置跨越某个调用仍然活跃, "
      "也就是说, 在该调用的返回点上它的值可能仍会被用到, 那么它就是跨调用活跃的.")
   (P (Code "call-live") "变量和帧位置的集合记录在一个新的" (Code "call-live")
      "主体包装中, 供" (Code "assign-new-frame")
      "使用. 跨调用活跃变量 (但不包括帧位置) 的集合另外记录在一个" (Code "spills")
      "包装中, 供" (Code "pre-assign-frame") "使用.")
   (P "实际上, 跨调用活跃的变量和帧位置就是在某个" (Code "return-point")
      "形式之后活跃的那些. 收集跨调用活跃变量的整个集合, 最容易的做法是让处理"
      (Code "return-point") "形式的" (Code "Effect")
      "辅助函数把它们加到一个不断增长的集合上, 这个集合存放在" (Code "Body")
      "辅助函数的一个局部变量中. 其他的辅助函数也都需要塞进" (Code "Body") "里面.")
   (P "在进入" (Code "return-point") "形式时活跃的变量和帧位置的集合, 既包括在离开"
      (Code "return-point") "形式时活跃的那些 (即跨调用活跃的变量和帧位置), 也包括在进入塞在"
      (Code "return-point") "形式里面的" (I "Tail") "表达式时活跃的那些; 这个"
      (I "Tail") "表达式应当像其他任何" (I "Tail") "表达式一样处理.")
   (P "这一趟的输出中只有" (I "Body") "的文法不同. 区别在于加入了" (Code "spills") ", "
      (Code "call-live") "以及 (和以前一样的) " (Code "frame-conflict") "包装."
      (Grammar
       (Rule "Body"
             (Alt (Tt "(locals (") (Star "uvar") (Tt ")") (Br)
                  (Ind 1 (Tt "(new-frames (") (Star "Frame") (Tt ")")) (Br)
                  (Ind 2 (Tt "(spills (") (Star "uvar") (Tt ")")) (Br)
                  (Ind 3 (Tt "(frame-conflict ") (Nt "conflict-graph")) (Br)
                  (Ind 4 (Tt "(call-live (") (Star "uvar/fvar") (Tt ") ") (Nt "Tail") (Tt ")))))"))))))
   (H3. (Code "pre-assign-frame") #:id "pre-assign-frame")
   (P "这一趟为" (Code "spills") "列表中列出的变量找到帧中的归宿. 它与"
      (Code "assign-frame") "的区别仅在于输入和输出的" (I "Body") "形式的结构. 与"
      (Code "assign-frame") "一样, 它消去" (Code "spills") "形式, 但留下其他形式. 它还加入"
      (Code "locate") "形式, 这个形式在它的输入中并不存在. 所以输出的" (I "Body")
      "文法如下所示."
      (Grammar
       (Rule "Body"
             (Alt (Tt "(locals (") (Star "uvar") (Tt ")") (Br)
                  (Ind 1 (Tt "(new-frames (") (Star "Frame") (Tt ")")) (Br)
                  (Ind 2 (Tt "(locate ([") (Nt "uvar") " " (Nt "fvar") (Tt "]") (Sup "*") (Tt ")")) (Br)
                  (Ind 3 (Tt "(frame-conflict ") (Nt "conflict-graph")) (Br)
                  (Ind 4 (Tt "(call-live (") (Star "uvar/fvar") (Tt ") ") (Nt "Tail") (Tt ")))))"))))))
   (H3. (Code "assign-new-frame") #:id "assign-new-frame")
   (P "对于每个主体, 这一趟根据" (Code "call-live")
      "列表中的变量和帧变量的位置, 确定该主体的帧的大小. 然后, 它为"
      (Code "new-frames") "形式中列出的每个新帧变量选择归宿, "
      "并重写主体的代码, 把被调用者的帧放在紧挨着主体的帧之上的地方.")
   (P "帧的大小就是跨调用活跃的变量或帧变量的帧位置的最大下标加一. "
      "帧变量的下标可以直接通过" (Code "helpers.ss") "中的过程"
      (Code "frame-var->index") "{译注: 原文排版成了" (Q "frame-var-¿index")
      ", 这是排版错误.} 确定, 而确定一个变量的下标, 首先要通过" (Code "locate")
      "形式找到它被指派到的帧变量.")
   (P "一旦确定了帧的大小" (I "n") ", 每个传出的新帧变量序列就被指派到帧位置"
      (Nt "fv" (I "n")) ", " (Nt "fv" (I "n") "+1")
      ", 等等. 这些指派与前一趟已经在" (Code "locate") "形式中做出的指派一起记录在那里. "
      "此外, 每个" (Code "return-point") "形式都被重写, 使帧指针寄存器递增和递减该过程的帧中"
      (I "n") "个项所代表的字节数" (I "nb") "."
      (CodeB "(return-point " (I "rp-label") " " (I "tail") ")  &rArr;
  (begin
    (set! " (I "fp") " (+ " (I "fp") " " (I "nb") "))
    (return-point " (I "rp-label") " " (I "tail") ")
    (set! " (I "fp") " (- " (I "fp") " " (I "nb") ")))"))
   (P (I "nb") "可以通过把" (I "n") "左移" (Code "helpers.ss") "中的变量"
      (Code "align-shift") "的值来计算.")
   (P "例如, 考虑下面的" (I "Body") "."
      (CodeB "(locals (nfv.17 nfv.18 nfv.19 nfv.20 " (I "local") " ...)
  (new-frames ((nfv.17 nfv.18 nfv.19) (nfv.20))
    (locate ([rp.12 fv0] [x.3 fv2])
      (frame-conflict " (I "conflict-table") "
        (call-live (rp.12 x.3 fv1)
          " (I "tail") ")))))")
      "帧的大小是3, 因为跨调用活跃的变量和帧变量的位置的最大下标是2. ("
      (Code "rp.12") "的下标是0, " (Code "x.3") "的下标是2, " (Code "fv1")
      "的下标是1. 0, 2和1中的最大值是2.) 因此, 指派给每个帧变量序列的位置都从"
      (Code "fv3") "开始, 如下面的输出所示."
      (CodeB "(locals (" (I "local") " ...)
  (ulocals ()
    (locate ([rp.12 fv0] [x.3 fv2]
             [nfv.17 fv3] [nfv.18 fv4] [nfv.19 fv5]
             [nfv.20 fv3])
      (frame-conflict " (I "conflict-table") "
        " (I "tail") "))))")
      "{译注: 原文这两段代码中写作" (Code "frame-confict") ", 输出中还写作"
      (Code "[hfv.17 fv3]") ", 应分别为" (Code "frame-conflict") "和"
      (Code "[nfv.17 fv3]") "的笔误.}")
   (P "不再需要的" (Code "new-frames") "和" (Code "call-live")
      "形式已被去掉. 此外, 新帧变量也已从" (Code "locals")
      "形式中移除, 这只需从传入的局部变量集合中减去" (Code "new-frames")
      "形式中列出的所有新帧变量即可.")
   (P "多出了一个形式: 以前由" (Code "introduce-allocation-forms") "插入的"
      (Code "ulocals") "形式; 现在我们可以从编译器中丢弃那一趟了.")
   (P "在上面例子的" (I "tail") "中, 帧指针在每个" (Code "return-point")
      "形式前后递增和递减的量是3按" (Code "align-shift") "放大后的值, 在"
      (Code "helpers.ss") "中" (Code "align-shift") "的标准值3之下, 就是24.")
   (P "理想情况下, 我们会在每个非尾调用处独立地确定帧的大小, 而不是采用"
      (Q "一刀切") "的做法, 那样可能在某些调用处产生过大的帧. 这需要"
      (Code "uncover-frame-conflict") "留下更详细的" (Code "call-live") "信息, 也会使"
      (Code "assign-new-frame") "复杂得多. 我们决定还是把复杂度压下来.")
   (H3. (Code "introduce-allocation-forms") #:id "introduce-allocation-forms")
   (P "这一趟不复存在了, 也就是说, 它不再出现在通过" (Code "compiler-passes")
      "参数声明的趟的集合中. 它以前引入的" (Code "locate") "形式现在由"
      (Code "pre-assign-frame") "引入, 而" (Code "ulocals") "形式现在由"
      (Code "assign-new-frame") "引入.")
   (H3. (Code "select-instructions") #:id "select-instructions")
   (P "这一趟需要添加一个简单的" (Code "match") "子句, 用来处理" (I "Effect")
      "上下文中的" (Code "return-point") "形式.")
   (H3. (Code "uncover-register-conflict") #:id "uncover-register-conflict")
   (P "这一趟需要添加一个简单的" (Code "match") "子句, 用来处理" (I "Effect")
      "上下文中的" (Code "return-point") "形式.")
   (P "非尾调用是对所有调用者保存的寄存器的隐式赋值. 对于"
      (Code "uncover-frame-conflict") ", 我们不关心涉及寄存器的冲突. 对于"
      (Code "uncover-register-conflict")
      ", 在调用之后只有寄存器可能是活跃的 (因为所有跨调用活跃的变量都已被溢出), "
      "而我们不关心寄存器与寄存器之间的冲突. 因此, 我们不必操心非尾调用是一个隐式赋值这件事, "
      "不过我们可以验证在" (Code "return-point")
      "形式之后, 除了帧指针寄存器和返回值寄存器之外, 没有其他寄存器是活跃的.")
   (H3. (Code "finalize-frame-locations") #:id "finalize-frame-locations")
   (P "这一趟需要添加一个简单的" (Code "match") "子句, 用来处理" (I "Effect")
      "上下文中的" (Code "return-point")
      "形式. 它还需要处理每个调用中列出的活跃位置的集合, 就像它们是任意的"
      (I "Triv") "表达式一样, 以防活跃位置的集合中出现新帧变量. 例如,"
      (CodeB "(" (I "proc rbp r15 r8 r9 nfv.20") ")")
      "应当被转换成"
      (CodeB "(" (I "proc rbp r15 r8 r9 fv3") ")")
      "如果" (Code "nfv.20") "已被指派到帧变量" (Code "fv3") "的话.")
   (P "如果不这样做, " (Code "uncover-register-conflict") "在它的活跃集中遇到"
      (I "nfv.20") "时就会出错.")
   (H3. (Code "discard-call-live") #:id "discard-call-live")
   (P "这一趟现在必须处理" (I "Effect") "和" (I "Pred")
      "表达式, 以寻找非尾调用, 而以前所有的调用都处在" (I "Tail") "上下文中.")
   (H3. (Code "finalize-locations") #:id "finalize-locations")
   (P "这一趟需要添加一个简单的" (Code "match") "子句, 用来处理" (I "Effect")
      "上下文中的" (Code "return-point") "形式.")
   (H3. (Code "expose-frame-var") #:id "expose-frame-var")
   (P "这一趟现在必须是流敏感的, 以跟踪帧指针寄存器的变化. 这是必要的, 因为我们现在在每个"
      (Code "return-point") "形式之前递增帧指针, 而帧变量可能出现在"
      (Code "return-point")
      "形式之内. 出现在受这些帧指针递增之一影响的代码中的帧变量, 其下标必须按递增的量加以调整. "
      "为了使这一点完全一般化, 这一趟应当能够处理帧指针递增和递减的任意放置, "
      "以防某个优化趟以某种方式移动或改变了它们, 例如, 在两个或更多非尾调用相继出现时让帧指针保持原位.")
   (P "这一趟所用的每个辅助函数都需要被告知帧指针当前的偏移量. "
      "它还需要把最终的偏移量作为一个额外的返回值返回, 即同时返回变换后的表达式和最终的帧指针偏移量. "
      (Code "Effect") "辅助函数需要识别帧指针的递增和递减, 并相应地调整偏移量. 对于"
      (I "if") "表达式, " (Code "then") "部分和" (I "else")
      "部分应当以相同的偏移量开始, 即从" (I "test")
      "部分出来时的偏移量, 而且最好验证一下" (I "then") "部分和" (I "else")
      "部分结束时的偏移量是相同的.")
   (H3. (Code "expose-basic-blocks") #:id "expose-basic-blocks")
   (P "这一趟需要添加一个" (Code "match") "子句, 用来处理" (I "Effect") "上下文中的"
      (Code "(return-point " (I "rp-label") " " (I "tail") ")") "形式.")
   (P "它应当把" (Q "其余的") "表达式 (那些跟在" (Code "return-point")
      "形式后面的) 打包进一个" (Code "lambda") "表达式, 并把" (I "rp-label")
      "绑定到这个" (Code "lambda") "表达式; 像处理其他任何" (I "Tail")
      "表达式一样处理被封装的" (I "tail") "表达式; 并像处理其他任何" (I "Effect")
      "表达式一样处理" (Q "之前的") "表达式 (同一个" (Code "begin") "表达式中位于"
      (Code "return-point") "形式之前的那些, 如果有的话).")
   (H3. "迭代" #:id "iterating")
   (P "由于有些变量 (跨调用活跃的变量) 在迭代开始之前就被赋予了帧中的归宿, "
      "我们需要对迭代做一处简单的改动, 即把" (Code "finalize-frame-locations")
      "从迭代的底部 (在那里它只在" (Code "assign-frame")
      "之后运行) 移到迭代的顶部, 在那里它每次都会运行. 它需要在迭代开始时运行, 以最终确定由"
      (Code "pre-assign-frame") "和" (Code "assign-new-frame")
      "指派的位置. 有了这一改动, 再加上新的趟, " (Code "compiler-passes")
      "参数设置如下."
      (CodeB "(compiler-passes '(
  verify-scheme
  remove-complex-opera*
  flatten-set!
  impose-calling-conventions
  uncover-frame-conflict
  pre-assign-frame
  assign-new-frame
  (iterate
    finalize-frame-locations
    select-instructions
    uncover-register-conflict
    assign-registers
    (break when everybody-home?)
    assign-frame)
  discard-call-live
  finalize-locations
  expose-frame-var
  expose-basic-blocks
  flatten-program
  generate-x86-64
))"))
   (H2. "样板代码与运行时代码" #:id "boilerplate")
   (P "样板代码和运行时代码没有变化.")
   (H2. "测试" #:id "testing")
   (P "这次作业的一小集不合法的和合法的测试已经发布在" (Code "tests7.ss")
      "中. 你应当确保你的编译器的各趟至少在这集测试上能正常工作.")
   (H2. "编码提示" #:id "hints")
   (P "在开始之前, 先研究一下在线编译器对若干例子的输出.")
   ))
