#lang racket
(provide p523_assign6.html)
(require SMathML "p523_utils.rkt")
(define (Nt* s) (Span (Nt s) (Sup "*")))
(define (n2s x) (number->string x))
(define (:text x y #:anchor [anchor "start"] #:size [size 14] . str*)
  `(text ((x ,(n2s x)) (y ,(n2s y)) (text-anchor ,anchor)
          (dominant-baseline "central") (font-size ,(n2s size))
          (stroke "none") (fill "black"))
         . ,str*))
(define (:math x y #:anchor [anchor "middle"] #:w [w 160] #:h [h 30] . x*)
  (define x0 (case anchor (("start") x) (("end") (- x w)) (else (- x (/ w 2)))))
  (define justify (case anchor (("start") "flex-start") (("end") "flex-end") (else "center")))
  `(foreignObject ((x ,(n2s x0)) (y ,(n2s (- y (/ h 2))))
                   (width ,(n2s w)) (height ,(n2s h)))
                  (div ((style ,(string-append
                                 "display: flex; align-items: center; height: 100%; "
                                 "white-space: nowrap; font-size: 14px; justify-content: "
                                 justify)))
                       . ,x*)))
(define (:points . xy*)
  (let iter ((xy* xy*) (s* '()))
    (if (null? xy*)
        (string-join (reverse s*) " ")
        (iter (cddr xy*)
              (cons (format "~a,~a" (car xy*) (cadr xy*)) s*)))))
(define (:polyline #:fill [fill "none"] . xy*)
  `(polyline ((points ,(apply :points xy*)) (fill ,fill))))
(define (:line x1 y1 x2 y2 #:marker [marker #f])
  `(line ,(append `((x1 ,(n2s x1)) (y1 ,(n2s y1)) (x2 ,(n2s x2)) (y2 ,(n2s y2)))
                  (if marker '((marker-end "url(#a6-arrow)")) '()))))
(define (:dots x y)
  `(g ((stroke "none") (fill "black"))
      (circle ((cx ,(n2s x)) (cy ,(n2s y)) (r "2")))
      (circle ((cx ,(n2s x)) (cy ,(n2s (+ y 10))) (r "2")))
      (circle ((cx ,(n2s x)) (cy ,(n2s (+ y 20))) (r "2")))))
(define (Rm s) (Mi s #:attr* '((mathvariant "normal"))))
(define $fv (Mi "fv"))
(define $pp (Rm "p"))
(define (Arg . x*) (apply : (Mtext "参数") x*))
(define stack-diagram
  (Svg
   #:attr* '((width "640") (height "600") (stroke "black")
             (style "display: block; margin: auto"))
   `(defs ()
          (marker ((id "a6-arrow") (markerWidth "8") (markerHeight "8")
                   (refX "8") (refY "4") (orient "auto"))
                  (path ((d "M0,0 L8,4 L0,8 z") (fill "black") (stroke "none")))))
   ;stack
   (:polyline 300 70 300 10 425 10 425 70)
   (:polyline 300 70 321 52 342 70 362 52 383 70 404 52 425 70)
   (:polyline 300 440 300 82 321 64 342 82 362 64 383 82 404 64 425 82 425 440)
   (:polyline #:fill "#e5e5e5"
              300 440 425 440 425 490 404 472 383 490 362 472 342 490 321 472 300 490 300 440)
   (:polyline #:fill "#e5e5e5"
              300 502 321 484 342 502 362 484 383 502 404 484 425 502 425 555 300 555 300 502)
   (:text 435 130 "栈的未使用部分")
   (:line 190 215 190 150 #:marker #t)
   (:text 200 182 "栈向上增长")
   (:dots 283 345)
   (:math 290 385 #:anchor "end" #:w 60 (_ $fv $2))
   (:math 290 405 #:anchor "end" #:w 60 (_ $fv $1))
   (:math 290 425 #:anchor "end" #:w 60 (_ $fv $0))
   (:math 365 385 #:w 110 (Arg (&+ $n $3)))
   (:math 365 405 #:w 110 (Arg (&+ $n $2)))
   (:math 365 425 #:w 110 (Arg (&+ $n $1)))
   (:text 435 405 "当前帧")
   (:text 435 485 "更早的帧")
   (:line 245 440 297 440 #:marker #t)
   (:math 240 440 #:anchor "end" #:w 40 (Rm "fp"))
   (:text 362 578 #:anchor "middle" "栈")
   ;registers
   (:text 40 330 #:size 13 "寄存器:")
   (:math 120 360 #:anchor "end" #:w 60 (: (Rm "fp") (Mo ":")))
   (:text 128 360 "帧指针")
   (:math 120 386 #:anchor "end" #:w 60 (: (Rm "rv") (Mo ":")))
   (:text 128 386 "返回值")
   (:math 120 412 #:anchor "end" #:w 60 (: (_ $pp (&- $n $1)) (Mo ":")))
   (:math 128 412 #:anchor "start" #:w 100 (Arg $n))
   (:dots 108 428)
   (:math 120 470 #:anchor "end" #:w 60 (: (_ $pp $1) (Mo ":")))
   (:math 128 470 #:anchor "start" #:w 100 (Arg $2))
   (:math 120 496 #:anchor "end" #:w 60 (: (_ $pp $0) (Mo ":")))
   (:math 128 496 #:anchor "start" #:w 100 (Arg $1))
   (:math 120 524 #:anchor "end" #:w 60 (: (Rm "ra") (Mo ":")))
   (:text 128 524 "返回地址")))
(define p523_assign6.html
  (TnTmPrelude
   #:title "P523 作业6"
   #:css "styles.css"
   (H1. "P523 作业6")
   (P523Head 6 "2009年2月20日")
   (H2 "翻译术语对照")
   (CTable
    (Row "英文" "中文")
    (Row "pass" "趟")
    (Row "calling conventions" "调用约定")
    (Row "frame variable" "帧变量")
    (Row "frame pointer" "帧指针")
    (Row "frame" "帧")
    (Row "return address" "返回地址")
    (Row "return-address register" "返回地址寄存器")
    (Row "return-value register" "返回值寄存器")
    (Row "parameter registers" "参数寄存器")
    (Row "caller / callee" "调用者 / 被调用者")
    (Row "caller-save / callee-save" "调用者保存 / 被调用者保存")
    (Row "formal / actual parameter" "形式参数 / 实际参数")
    (Row "primitive" "原语")
    (Row "tail call / nontail call" "尾调用 / 非尾调用")
    (Row "unique variable (uvar)" "唯一变量")
    (Row "label" "标签")
    (Row "location" "位置")
    (Row "machine constraint" "机器约束")
    (Row "semantics" "语义")
    (Row "jump" "跳转")
    (Row "live / live range" "活跃 / 活跃范围")
    (Row "continuation" "延续")
    (Row "consequent / alternative" "后件 / 替代")
    (Row "boilerplate code" "样板代码")
    (Row "run-time code" "运行时代码"))
   (H2. "背景" #:id "background")
   (P "既然编译器已经能够为我们的局部变量找到寄存器和帧位置, "
      "我们也就可以把处理参数和返回值的工作交给它了. "
      "这将使我们不必在测试用例中显式地直接与寄存器和帧变量打交道. "
      "我们还将推广我们的语言, 允许在过程调用和原语调用中任意嵌套表达式.")
   (P "为了处理参数, 编译器重写代码, 使得形式参数被赋值到一集特定的寄存器和帧位置, "
      "并在调用点安排把同一集位置赋值为各个参数值. "
      "在返回点, 编译器安排把返回值存放在一个特定的返回值寄存器中, "
      "并跳转 (尾调用) 到存放在一个特定的返回地址寄存器中的返回地址. "
      "用于参数, 返回值和返回地址的具体的寄存器和帧位置由" (Em "调用约定")
      "决定, 调用约定还决定了被调用者所保存的寄存器的集合 ("
      (Q "被调用者保存") "寄存器), 以及在需要时必须由调用者保存的寄存器的集合 ("
      (Q "调用者保存") "寄存器).")
   (H2. "调用约定" #:id "calling-conventions")
   (P "标准的x86_64调用约定在"
      (I "System V Application Binary Interface AMD64 Architecture Processor Supplement")
      "中描述, 但由于我们的过程不需要与用其他语言编写的过程交互, "
      "我们将使用我们自己的, 更简单的约定:"
      (Ul (Li "前" $n "个 (可能为零个) 参数通过" (Code "helpers.ss") "的变量"
              (Code "parameter-registers") "给出的寄存器传递;")
          (Li "其余的参数通过帧位置" (Code "fv0") ", " (Code "fv1")
              "等传递, 它们映射到以变量" (Code "frame-pointer-register")
              "给出的寄存器为基址的连续的字;")
          (Li "返回地址通过变量" (Code "return-address-register") "给出的寄存器传递;")
          (Li "过程的值通过变量" (Code "return-value-register") "给出的寄存器返回; 并且")
          (Li "所有寄存器都是调用者保存的.")))
   (P "帧指针寄存器或许可以被看作是被调用者保存的, "
      "因为在被调用者返回时它必须恰好指向调用者的帧的上方, "
      "正如在调用点它恰好指向调用者的帧的上方一样. "
      "然而, 在程序执行期间, 整个栈或者栈的某些部分有可能被重新安置, "
      "例如, 为了支持栈大小的调整, 或者延续的捕获和调用. "
      "所以即便帧指针寄存器相对于当前帧的基址的位置是固定的, 其中实际的地址也可能不同. "
      "因此, 帧指针更恰当地应被看作是被调用者的一个隐式的返回值, "
      "而如果原来的位置确实需要保留, 调用者必须自己做到这一点.")
   (P "调用约定可以用下图概括."
      stack-diagram)
   (H2. "Scheme子集6" #:id "subset")
   (P "我们这周要处理的Scheme子集的文法添加了形式参数和实际参数, "
      "并且不再允许显式地使用固定的寄存器和帧位置. "
      "它现在还允许过程调用, 原语调用或者赋值的子表达式是任意嵌套的"
      (I "Value") "表达式."
      (Grammar
       (Rule "Program"
             (Alt (Tt "(letrec ([") (Nt "label") (Tt " (lambda (") (Nt* "uvar")
                  (Tt ") ") (Nt "Body") (Tt ")]") (Sup "*") (Tt ") ") (Nt "Body") (Tt ")")))
       (Rule "Body"
             (Alt (Tt "(locals (") (Nt* "uvar") (Tt ") ") (Nt "Tail") (Tt ")")))
       (Rule "Tail"
             (Nt "Triv")
             (Alt (Tt "(") (Nt "binop") " " (Nt "Value") " " (Nt "Value") (Tt ")"))
             (Alt (Tt "(") (Nt "Value") " " (Nt* "Value") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Tail") " " (Nt "Tail") (Tt ")"))
             (Alt (Tt "(begin ") (Nt* "Effect") " " (Nt "Tail") (Tt ")")))
       (Rule "Pred"
             (Tt "(true)")
             (Tt "(false)")
             (Alt (Tt "(") (Nt "relop") " " (Nt "Value") " " (Nt "Value") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Pred") " " (Nt "Pred") (Tt ")"))
             (Alt (Tt "(begin ") (Nt* "Effect") " " (Nt "Pred") (Tt ")")))
       (Rule "Effect"
             (Tt "(nop)")
             (Alt (Tt "(set! ") (Nt "uvar") " " (Nt "Value") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Effect") " " (Nt "Effect") (Tt ")"))
             (Alt (Tt "(begin ") (Nt* "Effect") " " (Nt "Effect") (Tt ")")))
       (Rule "Value"
             (Nt "Triv")
             (Alt (Tt "(") (Nt "binop") " " (Nt "Value") " " (Nt "Value") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Value") " " (Nt "Value") (Tt ")"))
             (Alt (Tt "(begin ") (Nt* "Effect") " " (Nt "Value") (Tt ")")))
       (Rule "Triv"
             (Alt (Nt "uvar") " | " (Nt "int") " | " (Nt "label")))))
   (P "唯一变量 (" (I "uvar") "), 标签 (" (I "label") "), 整数 (" (I "int")
      "), 二元运算符 (" (I "binop") ") 和关系运算符 (" (I "relop")
      ") 与前一个子集相比没有变化. 整数值上的机器约束也沿用前一个子集.")
   (H2. "语义" #:id "semantics")
   (P "过程调用或原语调用的子表达式可以以任意顺序求值, 即从左到右, 从右到左, "
      "或任何其他顺序, 只要任意两个参数的求值不交错进行. "
      "只有在涉及效应时, 交错才是可察觉的.")
   (H2. "要做的事" #:id "things-to-do")
   (P "为了处理新的源语言, 我们需要更新" (Code "verify-scheme") "; 添加三个新的趟:"
      (Ul (Li (Code "remove-complex-opera*") ",")
          (Li (Code "flatten-set!") ", 以及")
          (Li (Code "impose-calling-conventions") ";"))
      "并对" (Code "expose-frame-variable") "做一点小的修改.")
   (H3. (Code "verify-scheme") #:id "verify-scheme")
   (P "这一趟必须修改, 以反映文法的变化.")
   (H3. (Code "remove-complex-opera*") #:id "remove-complex-opera*")
   (P "这一趟把嵌套的原语调用从过程调用和其他原语调用内部移除, 使参数值成为"
      (Q "平凡的") ". 这一趟产生的程序属于下面的文法所描述的语言."
      (Grammar
       (Rule "Program"
             (Alt (Tt "(letrec ([") (Nt "label") (Tt " (lambda (") (Nt* "uvar")
                  (Tt ") ") (Nt "Body") (Tt ")]") (Sup "*") (Tt ") ") (Nt "Body") (Tt ")")))
       (Rule "Body"
             (Alt (Tt "(locals (") (Nt* "uvar") (Tt ") ") (Nt "Tail") (Tt ")")))
       (Rule "Tail"
             (Nt "Triv")
             (Alt (Tt "(") (Nt "binop") " " (Nt "Triv") " " (Nt "Triv") (Tt ")"))
             (Alt (Tt "(") (Nt "Triv") " " (Nt* "Triv") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Tail") " " (Nt "Tail") (Tt ")"))
             (Alt (Tt "(begin ") (Nt* "Effect") " " (Nt "Tail") (Tt ")")))
       (Rule "Pred"
             (Tt "(true)")
             (Tt "(false)")
             (Alt (Tt "(") (Nt "relop") " " (Nt "Triv") " " (Nt "Triv") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Pred") " " (Nt "Pred") (Tt ")"))
             (Alt (Tt "(begin ") (Nt* "Effect") " " (Nt "Pred") (Tt ")")))
       (Rule "Effect"
             (Tt "(nop)")
             (Alt (Tt "(set! ") (Nt "uvar") " " (Nt "Value") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Effect") " " (Nt "Effect") (Tt ")"))
             (Alt (Tt "(begin ") (Nt* "Effect") " " (Nt "Effect") (Tt ")")))
       (Rule "Value"
             (Nt "Triv")
             (Alt (Tt "(") (Nt "binop") " " (Nt "Triv") " " (Nt "Triv") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Value") " " (Nt "Value") (Tt ")"))
             (Alt (Tt "(begin ") (Nt* "Effect") " " (Nt "Value") (Tt ")")))
       (Rule "Triv"
             (Alt (Nt "uvar") " | " (Nt "int") " | " (Nt "label")))))
   (P "与前一个文法相比, 唯一的变化是原语调用和过程调用的子表达式现在是"
      (I "Triv") "表达式, 而不是" (I "Value") "表达式.")
   (P "为了做到这一点, 每个非平凡的" (I "Value")
      "都必须在调用之外被赋值给一个新的唯一变量. 例如:"
      (CodeB "(f$1 (+ (* x.2 x.5) 7) (sra x.1 3))")
      "变成"
      (CodeB "(begin
  (set! tmp.7 (* x.2 x.5))
  (set! tmp.6 (+ tmp.7 7))
  (set! tmp.8 (sra x.1 3))
  (f$1 tmp.6 tmp.8))"))
   (P "在这个过程中引入的新的唯一变量的集合必须添加到包围该体的"
      (Code "locals") "列表中.")
   (H3. (Code "flatten-set!") #:id "flatten-set!")
   (P "这一趟在必要时重写" (Code "set!") "表达式, 把它们推进" (Code "if")
      "和" (Code "begin") "表达式内部, 使得在输出中, 每个" (Code "set!")
      "的右边既不包含" (Code "if") "表达式也不包含" (Code "begin")
      "表达式. 我们这样做是为了把赋值转换成一种更接近汇编指令的形式. "
      "这一趟产生的程序应当属于下面的文法所描述的语言, 它唯一的不同在于"
      (Code "set!") "的右边 (再一次) 被限制为一个" (I "Triv") "或者原语调用."
      (Grammar
       (Rule "Program"
             (Alt (Tt "(letrec ([") (Nt "label") (Tt " (lambda (") (Nt* "uvar")
                  (Tt ") ") (Nt "Body") (Tt ")]") (Sup "*") (Tt ") ") (Nt "Body") (Tt ")")))
       (Rule "Body"
             (Alt (Tt "(locals (") (Nt* "uvar") (Tt ") ") (Nt "Tail") (Tt ")")))
       (Rule "Tail"
             (Nt "Triv")
             (Alt (Tt "(") (Nt "binop") " " (Nt "Triv") " " (Nt "Triv") (Tt ")"))
             (Alt (Tt "(") (Nt "Triv") " " (Nt* "Triv") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Tail") " " (Nt "Tail") (Tt ")"))
             (Alt (Tt "(begin ") (Nt* "Effect") " " (Nt "Tail") (Tt ")")))
       (Rule "Pred"
             (Tt "(true)")
             (Tt "(false)")
             (Alt (Tt "(") (Nt "relop") " " (Nt "Triv") " " (Nt "Triv") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Pred") " " (Nt "Pred") (Tt ")"))
             (Alt (Tt "(begin ") (Nt* "Effect") " " (Nt "Pred") (Tt ")")))
       (Rule "Effect"
             (Tt "(nop)")
             (Alt (Tt "(set! ") (Nt "uvar") " " (Nt "Triv") (Tt ")"))
             (Alt (Tt "(set! ") (Nt "uvar") (Tt " (") (Nt "binop") " "
                  (Nt "Triv") " " (Nt "Triv") (Tt "))"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Effect") " " (Nt "Effect") (Tt ")"))
             (Alt (Tt "(begin ") (Nt* "Effect") " " (Nt "Effect") (Tt ")")))
       (Rule "Triv"
             (Alt (Nt "uvar") " | " (Nt "int") " | " (Nt "label")))))
   (P "当" (Code "set!") "表达式的右边是一个" (Code "begin") "表达式时, "
      (Code "set!") "应当被推进" (Code "begin") "内部, 并以" (Code "begin")
      "的最后一个子表达式作为它的右边."
      (CodeB "(set! " (Nt "x") " (begin " (Nt "e" "1") " ... " (Nt "e" "n&minus;1")
             " " (Nt "e" "n") "))  &rarr;
  (begin " (Nt "e" "1") " ... " (Nt "e" "n&minus;1") " (set! " (Nt "x") " "
             (Nt "e" "n") "))"))
   (P "当右边是一个" (Code "if") "表达式时, " (Code "set!") "应当被推进"
      (Code "if") "内部并被复制, 使得" (Code "if")
      "的后件和替代都成为赋值的右边."
      (CodeB "(set! " (Nt "x") " (if " (Nt "e" "1") " " (Nt "e" "2") " "
             (Nt "e" "3") "))  &rarr;
  (if " (Nt "e" "1") " (set! " (Nt "x") " " (Nt "e" "2") ") (set! " (Nt "x")
             " " (Nt "e" "3") "))"))
   (P "当然, 在这两种情况下, 新的右边都可能是一个" (Code "if") "或" (Code "begin")
      "表达式, 所以有必要一直递归下去, 直到右边是" (Code "if") "或" (Code "begin")
      "表达式以外的东西为止.")
   (H3. (Code "impose-calling-conventions") #:id "impose-calling-conventions")
   (P "这一趟把调用约定施加到输出代码上. "
      "它安排每个参数视情况通过寄存器或栈传递, 并安排返回值通过寄存器返回. 完成之后, "
      (Code "lambda") "表达式不再有显式的形式参数, 调用和返回都被归结为跳转的等价物. "
      "这一趟产生的程序与" (Code "uncover-frame-conflict")
      "的输入语言属于同一个语言. 这个语言由下面的文法描述."
      (Grammar
       (Rule "Program"
             (Alt (Tt "(letrec ([") (Nt "label") (Tt " (lambda () ")
                  (Nt "Body") (Tt ")]") (Sup "*") (Tt ") ") (Nt "Body") (Tt ")")))
       (Rule "Body"
             (Alt (Tt "(locals (") (Nt* "uvar") (Tt ") ") (Nt "Tail") (Tt ")")))
       (Rule "Tail"
             (Alt (Tt "(") (Nt "Triv") " " (Nt* "Loc") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Tail") " " (Nt "Tail") (Tt ")"))
             (Alt (Tt "(begin ") (Nt* "Effect") " " (Nt "Tail") (Tt ")")))
       (Rule "Pred"
             (Tt "(true)")
             (Tt "(false)")
             (Alt (Tt "(") (Nt "relop") " " (Nt "Triv") " " (Nt "Triv") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Pred") " " (Nt "Pred") (Tt ")"))
             (Alt (Tt "(begin ") (Nt* "Effect") " " (Nt "Pred") (Tt ")")))
       (Rule "Effect"
             (Tt "(nop)")
             (Alt (Tt "(set! ") (Nt "Var") " " (Nt "Triv") (Tt ")"))
             (Alt (Tt "(set! ") (Nt "Var") (Tt " (") (Nt "binop") " "
                  (Nt "Triv") " " (Nt "Triv") (Tt "))"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Effect") " " (Nt "Effect") (Tt ")"))
             (Alt (Tt "(begin ") (Nt* "Effect") " " (Nt "Effect") (Tt ")")))
       (Rule "Loc"
             (Alt (Nt "reg") " | " (Nt "fvar")))
       (Rule "Var"
             (Alt (Nt "uvar") " | " (Nt "Loc")))
       (Rule "Triv"
             (Alt (Nt "Var") " | " (Nt "int") " | " (Nt "label")))))
   (P "我们对调用约定的这种特定选择不应当被硬编码进这一趟的代码中. "
      "相反, 这一趟应当只假定有固定数目 (可能为零) 的参数寄存器"
      (&cm (_ $p $0) (_ $p $1) $..h (_ $p (&- $n $1)))
      ", 一个帧指针寄存器" (I "fp") ", 一个返回值寄存器" (I "rv")
      ", 以及一个返回地址寄存器" (I "ra") ". 实际要使用的寄存器由"
      (Code "helpers.ss") "中新的变量" (Code "parameter-registers") ", "
      (Code "frame-pointer-register") ", " (Code "return-value-register") "和"
      (Code "return-address-register") "给出.")
   (P "这一趟以及编译器的其余部分应当用这些变量的不同设置来测试, "
      "包括更多的, 更少的和不同的参数寄存器, 不同的返回值寄存器, 不同的帧指针寄存器, "
      "以及不同的返回地址寄存器. 用与某个参数寄存器相同的返回值寄存器来测试也是个好主意. "
      "这一趟还应当在总共只有少数几个寄存器的情况下测试, 这可以通过把"
      (Code "helpers.ss") "的变量" (Code "registers") "设置为一个更短的列表来做到. "
      "我们建议你不要修改" (Code "helpers.ss") ", 而是在测试时在你的驱动程序文件中给这些变量赋值.")
   (P "这一趟通过三种变换来达到它的效果. 首先, 它把每个" (Code "lambda")
      "表达式的形式参数转换成局部变量, 并从相应的寄存器和帧位置初始化这些局部变量."
      (CodeB "(lambda (" (Nt "x" "0") " ... " (Nt "x" "n&minus;1") " " (Nt "x" "n")
             " ... " (Nt "x" "n+m&minus;1") ")
  (locals (" (I "局部变量") " ...)
    " (I "体") "))
  &rArr; (lambda ()
      (locals (" (I "局部变量") " ... " (I "rp") " " (Nt "x" "0") " ... "
             (Nt "x" "n&minus;1") " " (Nt "x" "n") " ... " (Nt "x" "n+m&minus;1") ")
        (begin
          (set! " (I "rp") " " (I "ra") ")
          (set! " (Nt "x" "0") " " (Nt "p" "0") ")
          ...
          (set! " (Nt "x" "n&minus;1") " " (Nt "p" "n&minus;1") ")
          (set! " (Nt "x" "n") " " (Nt "fv" "0") ")
          ...
          (set! " (Nt "x" "n+m&minus;1") " " (Nt "fv" "m&minus;1") ")
          " (I "体") ")))")
      "其中" (I "rp") "是一个新的唯一变量, 用来命名隐式的返回地址参数.")
   (P "它先对寄存器变量赋值, 以限制" (I "ra") "和参数寄存器的活跃范围.")
   (P "对于" (Code "letrec") "体, 这个变换是" (Code "lambda")
      "表达式的变换的一种退化形式, 因为" (Code "letrec")
      "体没有形式参数. 不过, 它仍然有一个隐式的返回地址参数."
      (CodeB "(locals (" (I "局部变量") " ...) " (I "体") ")
  &rArr; (locals (" (I "局部变量") " ... " (I "rp") ")
      (begin
        (set! " (I "rp") " " (I "ra") ")
        " (I "体") "))")
      "{译注: 原文此处的排版有误, 这个变换的各行被挤在一行里, 并以" (Code ";==")
      "相连; 这里按照前面" (Code "lambda") "表达式的变换的格式恢复了它.}")
   (P "用来实现" (Code "lambda") "体的" (I "Body") "辅助过程也可以用于"
      (Code "letrec") "体, 只要在处理" (Code "letrec") "体时给它传入一个空的形式参数列表.")
   (P "其次, 它把相应的寄存器和帧位置赋值为每个调用中实际参数的值. "
      "它把每个调用的句法中的参数替换为一集被假定在调用处活跃的位置, 即返回地址寄存器"
      (I "ra") ", 帧指针寄存器" (I "fp") ", 以及参数被放入的那些位置的集合. "
      "这个集合中位置的顺序无关紧要, 因为它只是声明了在调用点活跃的位置的集合."
      (CodeB "(" (I "过程") " " (Nt "e" "0") " ... " (Nt "e" "n&minus;1") " "
             (Nt "e" "n") " ... " (Nt "e" "n+k&minus;1") ")
  &rArr; (begin
      (set! " (Nt "fv" "0") " " (Nt "e" "n") ")
      ...
      (set! " (Nt "fv" "k&minus;1") " " (Nt "e" "n+k&minus;1") ")
      (set! " (Nt "p" "0") " " (Nt "e" "0") ")
      ...
      (set! " (Nt "p" "n&minus;1") " " (Nt "e" "n&minus;1") ")
      (set! " (I "ra") " " (I "rp") ")
      (" (I "过程") " " (I "fp") " " (I "ra") " " (Nt "p" "0") " ... "
             (Nt "p" "n&minus;1") " " (Nt "fv" "0") " ... " (Nt "fv" "k&minus;1") "))"))
   (P "这里, " (Code "rp") "是为外围的" (Code "lambda") "表达式选取的同一个唯一变量.")
   (P "我们最后才对参数寄存器赋值, 以限制它们的活跃范围.")
   (P "处理非尾调用需要多做一点工作, 但由于我们的子集还没有非尾调用, 我们暂时不必为它们操心.")
   (P "第三, 也是最后, 这一趟把每个是" (I "Triv") "或原语调用的" (I "tail")
      "转换成一个对返回值寄存器的显式赋值, 以及一个对返回点的调用. "
      "返回值寄存器被假定在进行调用时是活跃的, 所以它被列为在调用点活跃. "
      "返回地址寄存器不应当被包括在内, 因为对它的最后一次引用就在这个调用本身之中."
      (CodeB (I "表达式") "
  &rArr; (begin
      (set! " (I "rv") " " (I "表达式") ")
      (" (I "rp") " " (I "fp") " " (I "rv") "))"))
   (P "这里同样, " (Code "rp") "是为外围的" (Code "lambda") "表达式选取的同一个唯一变量.")
   (P "如果一个" (I "Tail") "表达式是" (Code "if") "表达式或" (Code "begin")
      "表达式, 这一趟应当一直递归下去, 直到找到一个" (I "Tail")
      "表达式, 它要么是一个过程调用 (这时适用上面的第二种变换), 要么是一个"
      (I "Triv") "或原语调用 (这时适用第三种变换).")
   (H3. (Code "expose-frame-variable") #:id "expose-frame-variable")
   (P "这一趟应当更新为从" (Code "helpers.ss") "中新的变量"
      (Code "frame-pointer-register") "确定实际的帧指针寄存器. 它还应当使用"
      (Code "helpers.ss") "的" (Code "align-shift")
      "变量来确定帧索引需要移位多少才能转换成字节索引, 以避免把字长硬编码进编译器.")
   (H2. "样板代码与运行时代码" #:id "boilerplate")
   (P "样板代码没有变化, 但帧指针寄存器, 返回地址寄存器和返回值寄存器应当通过"
      (Code "helpers.ss") "的变量" (Code "frame-pointer-register") ", "
      (Code "return-address-register") "和" (Code "return-value-register")
      "来确定. " (Code "helpers.ss") "中的过程" (Code "emit-program")
      "已经被重写, 以做到这一点.")
   (P "运行时代码没有变化.")
   (H2. "测试" #:id "testing")
   (P "这次作业的一小集不合法的和合法的测试已经发布在" (Code "tests6.ss")
      "中. 你应当确保你的编译器的各趟至少在这集测试上能正常工作.")
   (H2. "编码提示" #:id "hints")
   (P "在开始之前, 研究一下在线编译器对几个例子的输出.")
   (P "在这三个趟的每一个中都使用" (Code "make-begin") ", 以避免嵌套的"
      (Code "begin") "表达式.")
   ))
