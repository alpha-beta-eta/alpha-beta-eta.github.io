#lang racket
(provide planner_p3)
(require "planner_defs.rkt")
;pages 88-89 are missing from the MIT scan, they follow the DTIC scan (AD0744620)
;(Ty "ATOM" "说明" ...) is an item of a list explaining a type or a form
(define (Ty form . html*)
  (apply Li (C form) html*))
;(Gets ("a" "(l)") ...) lists the values obtained by identifiers after a match
(define (Gets . l*)
  (apply Indent
         (map (lambda (l)
                (Div (C (car l)) "获得值" (C (cadr l))))
              l*)))
;(Ev "code" "value") is an example of evaluation, (Only "code" "value") one of matching
(define (Ev code value . html*)
  (apply P (C code) "求值为" (C value) html*))
(define (Only code value . html*)
  (apply P (C code) "只匹配" (C value) html*))
(define fig:lookup
  (diagram
   560 640
   ;nodes
   (:circ 20 50) (:code 42 50 "|BINDING-STATE|")
   (:seg 20 62 20 253 #:arrow? #t) (:code 30 158 "|IDENTIFIER|")
   (:circ 20 268)
   (:seg 31 273 327 409 #:arrow? #t) (:code 130 302 "VALUE")
   ;stack
   (:code 360 20 "|PROCESS|") (:label 436 20 "的栈" #:anchor "start")
   (:seg 333 36 538 36) (:seg 333 36 333 172) (:seg 538 36 538 172)
   (:seg 333 172 333 218 #:dashed? #t) (:seg 538 172 538 218 #:dashed? #t)
   (:rect 333 218 205 80) (:seg 333 244 538 244) (:seg 333 271 538 271)
   (:code 436 258 "|PREVIOUS-VALUE|" #:anchor "middle")
   (:code 436 285 "|IDENTIFIER|" #:anchor "middle")
   (:seg 333 298 333 368 #:dashed? #t) (:seg 538 298 538 368 #:dashed? #t)
   (:rect 333 368 205 88) (:seg 333 394 538 394) (:seg 333 427 538 427)
   (:code 436 411 "|CURRENT-VALUE|" #:anchor "middle")
   (:code 436 442 "|IDENTIFIER|" #:anchor "middle")
   (:seg 333 456 333 526 #:dashed? #t) (:seg 538 456 538 526 #:dashed? #t)
   ;links
   (:path "M 353 231 C 270 231 270 130 329 88" #:arrow? #t)
   (:code 282 160 "PREVIOUS" #:anchor "end")
   (:path "M 353 381 C 270 381 270 298 329 260" #:arrow? #t)
   (:code 282 316 "PREVIOUS" #:anchor "end")
   (:seg 436 526 436 624 #:arrow? #t)
   (:label 424 574 "增长" #:anchor "end")))
(define fig:product
  (diagram
   420 250
   (:code 190 16 "<COMPLEX>" #:anchor "middle")
   (:seg 190 28 84 208 #:arrow? #t) (:code 122 116 "REAL" #:anchor "end")
   (:seg 190 28 336 190 #:arrow? #t) (:code 276 106 "IMAGINARY")
   (:code 80 228 "<NUM>" #:anchor "middle")
   (:code 342 208 "<NUM>" #:anchor "middle")))
(define fig:sum
  (diagram
   460 270
   (:code 205 16 "<FRUIT>" #:anchor "middle")
   (:seg 60 236 172 36 #:arrow? #t) (:code 104 134 "APPLES" #:anchor "end")
   (:seg 400 236 242 36 #:arrow? #t) (:code 332 134 "ORANGES")
   (:code 60 252 "<FIX>" #:anchor "middle")
   (:code 400 252 "<FIX>" #:anchor "middle")))
(define planner_p3
  (list
   (Ch "4" "模式匹配语言MATCHLESS")
   (P "MATCHLESS是一种模式导向的语言, 用于PLANNER的实现. MATCHLESS既用在PLANNER的内部运作之中, "
      "也作为演绎系统自身之中的一种工具. MATCHLESS在某些方面类似于其他的结构模式匹配语言, 例如CONVERT和SNOBOL. "
      "它的设计考虑了以下各点:")
   (P "0. 语言必须服从模式导向计算的基本原理: 过程体应该是一个描述该过程的目的的模式. "
      "这条原理在PLANNER中有更进一步的发展, 在那里过程是根据其意图而被调用的.")
   (P "1. 语言应该非常强大, 然而简单的构造应该被高效地编译. 通过将更多的知识纳入一个程序之中, "
      "必须能够提高其效率, 直至达到它所运行的机器所施加的极限.")
   (P "2. 函数必须能够分别编译.")
   (P "3. 它不应为了高效的解释而需要语法分析. 过程应该能够自然而高效地由其他过程构造和编辑.")
   (P "4. 语言必须以自然的方式与PLANNER衔接, 因为它被用作演绎系统的一个基本部分. "
      "有效的问题求解需要一个精巧的可编程匹配器.")
   (P "5. 语言应该对称地处理字符串, 列表, 向量, 元组和节点, 从而在大多数情况下, "
      "不论结构是由向量, 元组, 节点还是列表构成的, 同一个程序都能够运行. 实际使用哪一种形式由声明决定.")
   (P "6. 语言不应有自动的强制. 任何想要对其参数进行强制的过程都应该能够轻易地做到这一点.")
   (P "7. 语言应该只有一种求值得到值的方式. 定位符应该总是以相同的方式显式地生成.")
   (P "8. 语言的所有循环都应该保证是恰当嵌套的.")
   (Sec "4.1" "标识符和表达式的句法")
   (P "MATCHLESS试图服从模式导向计算的基本原理: 过程体应该是该过程所要完成的事情的一个模式. 例如, 它允许列表"
      (C "(a b c)") "仅仅通过求值" (C "(a b c)") "而产生. "
      "在试图实现这条原理的过程中, 我们被引导着发展出了一定数量的句法, 而这些句法 (不幸的是!) 必须得到描述.")
   (SSec "4.1.1" "标识符的前缀运算符")
   (P "正如在模式匹配语言中通常的那样, 我们将允许" (C* "3" "a" "(a b)") "和" (C "(e (f g))")
      "这样的常量只匹配其自身. 标识符由一个前缀运算符指明, 前缀运算符说明了该标识符要如何使用. 例如, "
      (C ".x") "是标识符" (C "x") "的元素值. 如果" (C "x") "具有值" (C "(a 3)") ", 那么"
      (C ".x") "将只匹配" (C "(a 3)") ". 我们需要能够在模式匹配中改变一个标识符的值. 设"
      (C "x") "具有值" (C "3") ". 如果我们将" (C "_x") " (" (C "x") "的暂时的值) 与" (C "(a b)")
      "匹配, 那么" (C "x") "就被给予值" (C "(a b)") ". 如果模式的其余部分匹配, 那么标识符" (C "x")
      "将保持值" (C "(a b)") ". 否则的话, " (C "x") "的值将恢复为" (C "3") ". 再设" (C "x") "具有值"
      (C "3") ". 如果我们将" (C ":x") " (" (C "x") "的改变了的值) 与" (C "(a b)") "匹配, 那么" (C "x")
      "就被给予值" (C "(a b)") ". 然而, 不论模式的其余部分是否匹配, " (C "x") "的值都将保持为" (C "(a b)") ".")
   (P "以上的前缀运算符实际上是借助于过程调用来定义的. 我们并不迷恋前缀运算符的句法, "
      "但是它们比下面所列出的过程更容易键入.")
   (P "为了对语言的原语给出说明, 需要一点元句法. 我们将使用" (C "|") "来界定代表元素的元句法变量, 而使用"
      (C "-") "来界定代表序列的元句法变量.")
   (P "下表说明产生元素值的前缀运算符:")
   (Indent
    (P (C ".|x|") " = " (C "<VALUE |x|>") " 标识符" (C "|x|") "的元素值")
    (P (C ",|x|") " = " (C "<GLOBAL |x|>") " " (C "|x|") "的元素全局值"))
   (P "下表说明匹配元素的前缀运算符:")
   (Indent
    (P (C "?|x|") " = " (C "<GIVEN |x|>") " 在" (C "|x|") "尚不具有值时将把匹配元素的值给予" (C "|x|")
       "; 否则的话, " (C "?|x|") "将只匹配" (C "|x|") "的值.")
    (P (C ":|x|") " = " (C "<ALTER!-PERSISTENT |x|>") " 将把" (C "|x|")
       "的值改变为匹配元素, 即便" (C "|x|") "已经具有一个值.")
    (P (C "_|x|") " = " (C "<ALTER!-TENTATIVE |x|>") " 将暂时地把" (C "|x|")
       "的值改变为匹配元素, 但是如果有失败回退, 那么" (C "|x|") "的旧值将被恢复."))
   (P "如果" (C "x") "具有值" (C "(a 1)") ", 那么" (C "(b .x 4)") "将求值为" (C "(b (a 1) 4)")
      ". 字符" (C "!") "是转义字符. 我们将使用" (C "!.x") "来代表标识符" (C "x") "的段值. 例如, "
      (C "(b !.x 4)") "将求值为" (C "(b a 1 4)") ". 在每种情况下, 在标识符的前缀运算符之前加上" (C "!")
      "都将得到该标识符的段前缀运算符. {译注: 原文此处漏掉了" (C "!") ".} 如果我们将模式"
      (C "(c !:x d)") "与值" (C "(c 3 a d)") "匹配, 那么" (C "x") "将被给予" (C "(3 a)") "作为它的值.")
   (P "下表说明产生段值的前缀运算符:")
   (Indent
    (P (C "!.|x|") " = " (C "{VALUE |x|}") " 标识符" (C "|x|") "的段值")
    (P (C "!,|x|") " = " (C "{GLOBAL |x|}") " " (C "|x|") "的段全局值"))
   (P "下表说明匹配段的前缀运算符:")
   (Indent
    (P (C "!?|x|") " = " (C "{GIVEN |x|}") " 在" (C "|x|") "尚不具有值时将把匹配段的值给予" (C "|x|")
       "; 否则的话, " (C "!?|x|") "将只匹配" (C "|x|") "的值.")
    (P (C "!:|x|") " = " (C "{ALTER!-PERSISTENT |x|}") " 将把" (C "|x|")
       "的值改变为匹配段, 即便" (C "|x|") "已经具有一个值.")
    (P (C "!_|x|") " = " (C "{ALTER!-TENTATIVE |x|}") " 将暂时地把" (C "|x|")
       "的值改变为匹配段, 但是如果有失败回退, 那么" (C "|x|") "的旧值将被恢复."))
   (P "Gerry Sussman和我发展了以下的方案, 用来在被解释的代码中查找标识符的值. "
      "当一个标识符被绑定时, 标识符栈上存储以下信息:")
   (Ol (Li "该标识符的名字")
       (Li "该标识符的当前值")
       (Li "该标识符先前被绑定时在栈上的位置"))
   (P "与每个绑定环境和标识符相关联, 我们有该标识符最近一次被绑定时在标识符栈上的位置.")
   (Fig fig:lookup "标识符查找的机制")
   (SSec "4.1.2" "表达式的句法")
   (P "MATCHLESS对于函数调用使用波兰前缀记法, 实际的调用以" (C "<") "和" (C ">") "界定. 当然, 我们使用字符"
      (C "(") "和" (C ")") "来界定列表. 我们使用字符" (C "[") "和" (C "]") "来界定向量. 例如, "
      (C "<+ 2 3>") "求值为" (C "5") ". 如果" (C "y") "具有值" (C "4") ", 那么" (C "<+ .y 1>")
      "将只匹配" (C "5") ". " (C "(.y)") "的值是" (C "(4)") ", 而" (C "(<+ .y 1> (4 a) .y)") "的值是"
      (C "(5 (4 a) 4)") ". 如果函数调用是要代表一个段, 那么它就以" (C "{") "和" (C "}") "界定. 函数"
      (C "REST") "将返回作为参数给予它的列表的其余部分. 例如, " (C "<rest (a b c)>") "求值为" (C "(b c)")
      ". 但是" (C "(1 {rest (a b c)} e f)") "求值为" (C "(1 b c e f)") ". 此外, "
      (C "(a b {rest (1 (e f) g)} k)") "将只匹配" (C "(a b (e f) g k)")
      ". 列表, 向量和节点的成分可以通过下标来选取. 例如, " (C "<2 (a b c)>") "求值为" (C "b") ", 而"
      (C "<3 [(a) e 5]>") "求值为" (C "5") ". 表达式" (C "<get |i| |x|>") "将返回结构" (C "|x|") "的第"
      (C "|i|") "个成分的位置. 其他的值由模式计算而来. " (C "[.y (a b) .y]") "的值是" (C "[4 (a b) 4]")
      ". 元组存储在栈中, 而向量则被垃圾回收. 从词法上说, 一个元组的作用域是包围它的最小的一对" (C "<") "和"
      (C ">") "或者" (C "{") "和" (C "}") ". 除此之外, 向量和元组是不可区分的. 通过以" (C "|<") "和" (C ">")
      "而不是" (C "<") "和" (C ">") "来界定一个函数的某个参数, 该参数可以与其他参数并行地计算. 例如, 在表达式"
      (C "<* |<+ 7 3> <+ 2 4>>") "中, " (&+ $7 $3) "可以与" (&+ $2 $4) "并行地计算. 如果函数的一个参数以"
      (C "!|<") "和" (C ">") "界定, 那么它" (Em "必须") "能够并行地计算. 换言之, 如果一个分支被阻塞, "
      "那么另一个分支必须能够继续执行.")
   (Sec "4.2" "类型")
   (P "类型的层次是:")
   (Ul
    (Ty "<?>" "表示通用类型."
        (Ul
         (Ty "<WORD>" "表示不是指针的原始类型."
             (Ul
              (Ty "FALSE" "表示逻辑类型假. 在条件表达式中, 所有其他数据都被认为是真. 空的函数调用" (C "<>")
                  "将求值为" (C "#FALSE") ".")
              (Ty "CHARACTER" "表示字符, 例如" (C "!\"a") "或者" (C "!\"U") ". 这里我们又将" (C "!")
                  "用作转义字符. " (C "!") "将" (C "\"") "转换为单个字符的引号.")
              (Ty "<NUMBER>" "表示数."
                  (Ul
                   (Ty "<FIXED>" "表示定点数."
                       (Ul
                        (Ty "FIX" "表示小的定点数.")
                        (Ty "BIG" "表示大的定点数.")))
                   (Ty "FLOAT" "表示浮点数.")))))
         (Ty "<POINTER>" "表示指针."
             (Ul
              (Ty "ATOM" "表示原子. 以下都是原子: " (C* "a" "foo") "和" (C "hello") ".")
              (Ty "<STRUCTURE>" "表示结构化数据. 取一个结构的" (C "REST") "以及选取第" $n
                  "个元素的运算在所有的结构上都有定义, 包括元组, 向量, 列表和节点. "
                  "对于某些结构而言, 由于特殊硬件的缘故这些运算更加高效."
                  (Ul
                   (Ty "TUPLE" "表示元素的元组. 元组从一个进程的栈中分配, 并在过程退出时被删除. "
                       "元组占据连续的存储块. 一旦创建了一个元组, 它的结构就不能改变, 它的长度也不能增加.")
                   (Ty "VECTOR" "表示向量. 向量分配有连续的存储块, 当不再有指针指向它们时, 这些存储块会被垃圾回收. "
                       "尽管向量的结构不能改变, 但是它的长度可以以一次垃圾回收为代价而增加. 除此之外, 向量与元组是相同的.")
                   (Ty "STRING" "表示字符串. 这只是字符的向量. 例如, " (C* "\"ba\"" "\"3\"") "和"
                       (C "\"a b\"") "都是字符串.")
                   (Ty "LIST" "表示列表. 列表相对于向量的优点在于它们的结构在创建之后可以改变. "
                       "它们的缺点在于获取第" $n "个元素需要花费与" $n "成正比的时间.")
                   (Ty "NODE" "表示具有性质的节点. 节点是语言中结构化数据的最一般的形式. "
                       "其他形式是出于专门结构的效率原因而被包括进来的. 节点的成分通过下标获取, 当前以散列编码实现. "
                       "一个向量的大小大约是其对应的节点表示的三分之一."))))))))
   (P "以下的类型不会在这里解释. 将其包括进来只是为了完整性. 这些复杂类型及其缩写是:")
   (Ul
    (Ty "JUNCTION" "表示汇合点.")
    (Ty "ACTIVATION" "表示活动.")
    (Ty "STATE" "表示状态.")
    (Ty "ARC" "表示节点的弧.")
    (Ty "BIND" "表示绑定.")
    (Ty "<LOCATIVE>" "表示定位符, 或者说推广的位置."
        (Ul
         (Ty "VECTOR-LOCATIVE" "表示指向向量的一个元素的定位符.")
         (Ty "TUPLE-LOCATIVE" "表示指向元组的一个元素的定位符.")
         (Ty "BINDING-LOCATIVE" "表示指向标识符的值的定位符.")
         (Ty "LIST-LOCATIVE" "表示指向列表的一个元素的定位符.")
         (Ty "LIST-REST-LOCATIVE" "表示指向列表的其余部分的定位符.")
         (Ty "NODE-LOCATIVE" "表示指向节点的一个元素的定位符.")))
    (Ty "LABEL" "表示标号函数.")
    (Ty "PROCESS" "表示进程.")
    (Ty "STACK" "表示栈.")
    (Ty "RING" "表示环.")
    (Ty "ELEMENT-CALL" "表示元素调用.")
    (Ty "SEGMENT-CALL" "表示段调用.")
    (Ty "SEGMENT-VALUE-CALL" "表示段值调用."))
   (Sec "4.3" "匹配的简单例子")
   (P "结构匹配的想法对于MATCHLESS处理器而言是根本性的. 借助于原始函数" (C "<IS? |pattern| |expression|>")
      ", 我们可以确定" (C "|pattern|") "是否匹配" (C "|expression|") ". 如果匹配成功, 那么函数" (C "IS")
      "具有值真, 否则具有值" (C "<>") " (即" (C "FALSE")
      "). 模式匹配通过使用副作用来进行, 它将标识符的值改变为它们所匹配的对象的值. MATCHLESS中的赋值语句是原语"
      (C "IS") "的一个变种. 表达式" (C "<_ |pattern| |expression|>") "仅当" (C "|pattern|") "匹配"
      (C "|expression|") "时才是良定义的. 函数" (C "_") "的值是" (C "|expression|")
      "的值. 以下我们给出匹配的一些例子, 其中在赋值语句执行之后列出了标识符的值. 我们使用字符" (C "-")
      "来界定段. 例如, 列表" (C "(a b c)") "具有子段:")
   (P (C* "--" "-a-" "-a b-" "-a b c-" "-b c-" "-b-") "和" (C "-c-") ".")
   (P "字符" (C "<") "和" (C ">") "用来界定函数调用.")
   (Cb "
<prog [a [!=atom h] c]
  ;\"This is a comment.
    We are inside a program in which we have
    declared a, declared h to be of type atom,
    and declared c\"
  ;\"in the test below
    the function IS will return true
    since the pattern (_a k _h !_c) matches
    the value ((l) k b o a)\"
  <is? (_a k _h !_c) ((l) k b o a)>>
")
   (Gets '("a" "(l)") '("h" "b") '("c" "(o a)"))
   (P "这个程序的值为真, 即" (C "IS") "语句的值.")
   (Cb "
<prog [c [!=atom h] a]
  ;\"h is of type atom\"
  <is? (!_c _h k _a) (a j b k q)>>
")
   (Gets '("c" "(a j)") '("h" "b") '("a" "q"))
   (Cb "
<prog [first last middle]
  <is? (_first !_middle _last) (a b c d)>>
")
   (Gets '("first" "a") '("middle" "(b c)") '("last" "d"))
   (Cb "
<prog [a b]
  <is? (_a _b) (d)>>
")
   (P "失败, 因为" (C "(d)") "中只有一个元素.")
   (Cb "
<prog [[!=atom a]]
  ;\"a is of type atom\"
  <is? _a (o t)>>
")
   (P "失败, 因为" (C "(o t)") "不是一个原子.")
   (P "由前缀运算符" (C ".") "后跟一个标识符构成的表达式将只匹配与该标识符的值相等的对象.")
   (Cb "
<prog [a]
  <is? (!_a !.a) (a b c a b c)>>
")
   (Gets '("a" "(a b c)"))
   (Cb "
<prog [a b]
  <is? (!_a x !.a !_b) (a b x d x a b x d q)>>
")
   (Indent
    (Div (C "a") "获得值" (C "(a b)"))
    (Div "一个失败发生, 因为" (C "(!.a !_b)") "不会匹配" (C "(d x a b x d q)"))
    (Div (C "a") "获得值" (C "(a b x d)"))
    (Div (C "b") "获得值" (C "(q)")))
   (P "由前缀运算符" (C "?") " (给定的值) 后跟一个标识符构成的表达式, 在该标识符具有值时匹配它的值, "
      "否则该标识符就被赋予一个值.")
   (Cb "
<prog [a]
  <is? ?a t>>
")
   (Gets '("a" "t"))
   (Cb "
<prog [[!=fix [a 5]]]
  <is? ?a 4>>
")
   (P (C "a") "被声明为具有类型" (C "fix") ", 并在进入" (C "prog") "时初始化为" (C "5")
      ". 因此, 该赋值语句失败.")
   (Cb "
<prog [a]
  <is? (!_a !?a) (a b c c b a)>>
")
   (P "失败, 因为一旦" (C "a") "被赋予了一个值, " (C "a") "就只能匹配与" (C "a") "的值相等的段.")
   (P "函数" (C "MATCH?") "比函数" (C "IS?") "多少更强大一些, 因为它能够将模式与模式匹配.")
   (Cb "
<prog [x y]
  <match ?x ?y>
  ;\"link x and y by matching them to each other\"
  <match ?x 3>
  ;\"let x have the value 3 and thus set y to 3\"
  .y
  ;\"the value of y is the value of the prog\">
")
   (P "求值为" (C "3") ".")
   (P "对于标识符的值的限制可以作为匹配的结果而获得.")
   (Cb "
<prog [x]
  <match ?x <less 5>>
  ;\"x will only match numbers less than 5\"
  <match 6 ?x>>
")
   (P "失败, 因为" (C "6") "并不小于" (C "5") ".")
   (P "副作用可以通过结构来传播:")
   (Cb "
<prog [x y z]
  <match ?x [?y !?z]>
  <match (a b c) ?x>
  ;\"y gets the value a and z gets the value (b c)\">
")
   (Sec "4.4" "过程的定义")
   (SSec "4.4.1" "函数过程")
   (Proc "
<FUNCTION
  +checker+ +activation-name+ [-function-declarations-]
  -expressions->
"
         "其中" (C "+activation-name+") "和" (C "+checker+")
         "是可选的, 将求值为一个函数. 当这个函数被调用时, 它会将" (C "|function-declarations|")
         "中的形式参数绑定到实际参数, 求值诸" (C "-expressions-")
         ", 并返回最后一个的值作为函数的值. " (C "+checker+") "必须具有形式" (C "<|procedure| -arguments->")
         " (用于单个值) 或者" (C "{|procedure| -arguments-}") " (用于多个值). " (C "+checker+")
         "被当作返回的值所必须匹配的一个模式. 这个匹配以使得任何副作用都是持久的方式进行. "
         (C "|-function-declarations-|") "具有以下形式之一:")
   (Indent
    (P (C "|arguments-specification|") ", 它可以是以下之一:")
    (Ul
     (Ty "[-formal-parameter-specifications-]"
         ", 其中每个" (C "|formal-parameter-specification|") "具有以下形式之一:"
         (Ul
          (Ty "|evaluation-specification|"
              ", 其中每个" (C "|evaluation-specification|") "必须是以下之一:"
              (Ul
               (Ty "'|identifier|" "意味着" (C "|identifier|") "将被绑定到写保护的, "
                   (Em "未求值的") "对应的实际参数.")
               (Ty "|identifier|" "意味着" (C "|identifier|") "将被绑定到对应的实际参数的" (Em "值") ".")))
          (Ty "[|attribute-specification| |evaluation-specification|]"
              ", 其中" (C "|attribute-specification|") "必须是以下之一:"
              (Ul
               (Ty "|attribute|")
               (Ty "[-attributes-]"))
              "其中每个属性必须是以下之一:"
              (Ul
               (Ty "¬\"SPECIAL\"" "意味着该标识符可以在其他模块中自由地使用. 符号" (C "¬\"SPECIAL\"")
                   "是一个唯一的字符串.")
               (Ty "<|procedure| -arguments->" "意味着该标识符必须总是要么未赋值, 要么绑定到匹配模式"
                   (C "<|procedure| -arguments->") "的一个对象. 这个约束由PLANNER强制施行. "
                   "将该模式与标识符的新值匹配的任何副作用都是持久的.")))))
     (Ty "[-formal-parameter-specifications- ¬\"OPTIONAL\" -optional-formal-parameter-specifications-]"
         ", 其中" (C "|optional-formal-parameter-specification|") "要么是一个"
         (C "|formal-parameter-specification|") ", 要么是"
         (C "[|attribute-specification| [|evaluation-specification| |initial-value|]]") ". "
         (C "¬\"OPTIONAL\"") "构造归功于Chris Reeve. 它使得可选的参数成为可能, "
         "并且指明了当实际参数没有出现时该标识符要如何初始化.")
     (Ty "[-formal-parameter-specifications- ¬\"REST\" |identifier-specification|]"
         "将把" (C "|identifier-specification|") "中的标识符绑定到由其余的参数求值后构成的元组.")
     (Ty "[-formal-parameter-specifications- ¬\"REST\" '|identifier-specification|]"
         "将把" (C "|identifier-specification|") "中的标识符绑定到由其余的未求值的参数构成的写保护的向量. "
         (C "'") "变种归功于Gary Peskin.")
     (Ty "[¬\"BIND\" |identifier-specification| |arguments-specification| -declarations-]"
         "用来首先将" (C "|identifier-specification|") "中的标识符绑定到函数被调用时有效的诸绑定. "
         "在几乎所有的情况下, 都可以通过将函数读入一个局部的句法块从而不会发生标识符冲突来避免使用" (C "¬\"BIND\"") ".")
     (Ty "[¬\"PATTERN\" |calling-pattern| |arguments-specification|]"
         "为模式导向的调用定义一个调用模式. 调用模式具有形式" (C "[-declarations- |pattern|]")
         ", 它为" (C "|pattern|") "声明标识符.")))
   (P "例如:")
   (Indent
    (Ev "<<function [¬\"rest\" x] <2 .x>> 11 21 33>" "21" ", 因为" (C "<2 [11 21 33]>") "是" (C "21") ".")
    (Ev "<<function [¬\"rest\" 'x] .x> a <+ 3 4> c>" "[a <+ 3 4> c]" ".")
    (Ev "<<function [x] .x> 3>" "3" ".")
    (Ev "<<function [x] .x> a>" "a" ".")
    (Ev "<<function !=fix [[!=fix x]] .x> <+ 2 2>>" "4" ", 其中" (C "!=fix") "是" (C "<OF-TYPE fix>") ".")
    (Ev "<<function !=fix [[!=fix x]] <+ .x 1>> 2>" "3" ".")
    (Ev "<<function !=fix [[!=fix x] [!=fix y]] <+ .x .y>> 2 3>" "5" ".")
    (Ev "<<function [x ¬\"optional\" [y 3]] <+ .x .y>> 4>" "7" ".")
    (Ev "<<function [x ¬\"optional\" [y 3]] <+ .x .y>> 4 5>" "9" ".")
    (Ev "<<function [[!=fix 'x]] .x> 3>" "3" ".")
    (Ev "<<function ['x] .x> a>" "a" ".")
    (Ev "<<function ['x] .x> <+ 2 2>>" "<+ 2 2>" "."))
   (P "我们想给出模式导向的调用的一个简单例子. 设我们有一个需要疏通的水槽" (C "s")
      ". 经典的解决方案是知道可以应用于该水槽的一位水管工的名字. 因此, 例如我们可以求值"
      (C "<plumber-Perlman s>")
      ". 我们实际上要采取的方式是登广告说我们需要疏通一个水槽. 当然, 我们不会让随便什么人来摆弄我们的水槽; "
      "他必须得到很好的推荐. 例如, 他应该便宜而迅速. 我们将求值")
   (Cb "
<call
  [<[unstop s] $5>
   <speedy>]>
")
   (P "来提出让某人以" (C "$5") "疏通我们的水槽, 只要他是迅速的. 现在设周围有几位水管工:")
   (Cb "
<define plumber-Greenblatt
  <function
    [¬\"pattern\"
     [[sink] [unstop ?sink]]
     fee]
    <cond
      [<is <less $4> .fee>
       <fail>]>
    ;\"if the fee is less than $4
      then fail\"
    <Roto-Rooter .sink>
    ;\"otherwise apply Roto-Rooter
      to the sink\">>

<define plumber-Perlman
  <function
    [¬\"pattern\"
     [[sink] [unstop ?sink]]
     fee]
    <pour Drano .sink>
    ;\"pour Drano in the sink\"
    <send-bill <times 2 .fee>>
    ;\"send a bill for twice the originally
      agreed fee\">>
")
   (P "为了试着让我们的水槽得到疏通, 我们可以求值:")
   (Cb "
<prog []
  <call
    [<[unstop s] $5>
     <speedy>]>
  ;\"advertise for a speedy plumber to
    unstop sink s for $5\"
  <cond
    [<stopped-up? s>
     <fail>]>
  ;\"if the sink is still stopped up
    then try again\">
")
   (P "设" (C "plumber-Greenblatt") "和" (C "plumber-Perlman") "都被归类为迅速的. 因此, PLANNER将选择其中之一来调用, "
      "因为两者都具有与调用模式" (C "[unstop s]") "匹配的模式. 如果其中任何一个失败, 那么就会尝试另一个. "
      "如果其中一个返回了, 但是当他回来时水槽仍然是堵塞的, 那么第一个人所造成的烂摊子将被撤销, 并尝试另一个人. "
      "{译注: 原文此处将" (Q "堵塞的") "写作unstopped (疏通了的), 应为笔误.}")
   (P "我们可以如下定义函数" (C "reverse") ", 它返回其参数的一个新构造的逆转:")
   (Cb "
<define reverse
  <function [x]
    <rule [] .x
      |[<empty>
        .x]
      [<structure>
       <<storage .x> {reverse <rest .x>} <1 .x>>]
      ¬\"else\"
      <error>>>>
")
   (P "因此, " (C "<reverse [a [b c] 4]>") "是" (C "[4 [b c] a]") ".")
   (P "具有任意数目参数的函数通过传递一个包含求值后的参数的元组来容纳. 设我们已经有了一个函数" (C "PLUS")
      ", 它将两个数加在一起.")
   (Cb "
<define +
  <function pl
    ;\"let the name of the current activation be pl\"
    [¬\"rest\" x]
    ;\"we will receive a variable number of
      arguments in the tuple x\"
    <for
      [[result 0] n]
      ;\"initialize the identifier result to 0\"
      [[¬\"test\"
        <is? [] .x>
        <.pl .result>
        ;\"exit .pl with .result\"
        ;\"each time before executing
          the loop test to see
          if x is a null tuple and if so then
          return the result\"]
       [¬\"step\" <chop x>]
       ;\"after each pass through the loop chop x by
         assigning x to the rest of x\"]
      <_ :result <plus <1 .x> .result>>
      ;\"the body of the loop is to add the first element of
        x into the result\">>>
")
   (Indent
    (Ev "<+ 3 {rest (4 5 6)} 7>" "21" ".")
    (Ev "<+ 3 2 4>" "9" "."))
   (Proc "
<ACTOR-FUNCTION
  [|object| |tail| |locative| |choice| -function-declarations-]
  -body->
"
         "恰如函数" (C "FUNCTION") ", 除了以下几点:"
         (P "它在模式匹配中被当作一个演员.")
         (P "第一个参数" (C "|object|") "是匹配对象.")
         (P "第二个参数" (C "|tail|") "是匹配对象的一个尾部, 而对于元素调用则是" (C "<>") ".")
         (P "第三个参数" (C "|locative|") "是指向" (C "|object|") "的一个定位符, 如果不存在这样的定位符则是" (C "<>") ".")
         (P "第四个参数" (C "|choice|") "不为假, 仅当该演员函数可以自行选择要匹配多少."))
   (P "演员函数的值是对象尚待匹配的其余部分. 演员函数作为演员和函数之间的一个内部接口是有用的.")
   (SSec "4.4.2" "宏过程")
   (P "宏由解释器和编译器展开. 其结果分别被解释和编译. 宏过程看起来像是")
   (Proc "<MACRO |formal-parameters| -expressions->"
         "宏的展开是最后一个表达式的值. 字符" (C "!'") "用来抑制调用. 例如, 尽管" (C "<+ 2 2>") "求值为" (Em "数") (C "4")
         ", " (C "!'<+ 2 2>") "求值为函数调用" (C "<+ 2 2>") ".")
   (Cb "
<define choploc
  <macro ['x]
    !'<putloc
        .x
        !'<rest !'<in .x>>>>>
")
   (P "宏" (C "choploc") "将接受一个位置作为其参数, 并致使该位置的内容改变为包含先前内容的其余部分.")
   (P (C "<choploc <at y>>") "展开为" (C "<putloc <at y> <rest <in <at y>>>>") ".")
   (P "我们也可以如下将函数" (C "+") "定义为一个宏:")
   (Cb "
<define +
  <macro [¬\"rest\" 'x]
    ;\"let x be the vector of unevaluated arguments\"
    <rule .x
      [<empty>
       ;\"if x is <+> then the answer is 0\"
       0]
      #declare
      [[first rest]
       ;\"declare identifiers first and rest\"
       [:first !:rest]
       ;\"otherwise let first be the first argument and
         rest be the rest of the arguments\"
       !'<plus .first !'<+ !.rest>>
       ;\"the answer is written out using
         binary plus instead of +\"]>>>
")
   (P "因此, " (C "<+ 3 2 4>") "展开为" (C "<plus 3 <plus 2 <plus 4 0>>>") ".")
   (SSec "4.4.3" "演员过程")
   (P "演员在模式中用来匹配值. 函数和演员之间的主要区别在于, 函数产生值, 而演员匹配值. "
      "演员和函数以完全类似的方式接受其参数. 演员的例子可以在下面的" (SecRef "4.5") "找到.")
   (Proc "
<ACTOR
  +checker+ +activation-name+ |function-declarations|
  -patterns->
"
         "其中" (C "+activation-name+") "和" (C "+checker+") "是可选的, 求值为一个演员. 当这个演员被调用时, 它在"
         (C "|function-declarations|") "中的标识符被绑定之后, 匹配与所有的" (C "-patterns-") "都匹配的一个对象. "
         (C "|function-declarations|") "的解释与" (C "FUNCTION") "中的" (Em "完全") "相同.")
   (Indent
    (Only "<<actor [¬\"rest\" x] <2 .x>> 1 a 3>" "a" ".")
    (Only "<<actor [¬\"rest\" 'x] <2 .x>> a <+ 3 4> c>" "<+ 3 4>" ".")
    (Only "<<actor [x] .x> 3>" "3" ".")
    (Only "<<actor [x] .x> a>" "a" ".")
    (Only "<<actor !=fix [[!=fix x]] .x> <+ 2 2>>" "4" ", 其中" (C "!=fix") "是" (C "<OF-TYPE fix>") ".")
    (Only "<<actor !=fix [[!=fix x]] <+ .x 1>> 2>" "3" ".")
    (Only "<<actor !=fix [[!=fix x] [!=fix y]] <+ .x .y>> 2 3>" "5" ".")
    (Only "<<actor [[!=fix 'x]] .x> 3>" "3" ".")
    (Only "<<actor ['x] .x> a>" "a" ".")
    (Only "<<actor ['x] .x> <+ 2 2>>" "<+ 2 2>" "."))
   (SSec "4.4.4" "类型过程")
   (P "类型过程用来定义新的类型. 新的类型可以由已经定义的类型的并, 直积和直和来定义. "
      "类型也可以由模式定义为过程.")
   (Cb "<define empty <either () []>>")
   (P "将" (C "empty") "定义为要么是空列表" (C "()") ", 要么是空向量" (C "[]") ".")
   (Cb "<define monadic <either <number> !=atom <empty>>>")
   (P "将类型" (C "monadic") "定义为一个数, 或者是原子的, 或者是一个空的结构.")
   (Cb "
<define property-list
  <actor <list> []
    <star (!=atom <?>)>>>
")
   (P "性质列表是由首元素为原子的二元素列表所构成的列表. 演员" (C "STAR")
      "即正则表达式的Kleene星. 例如, 以下都是性质列表: " (C* "()" "((a (3)))") "和"
      (C "((p1 4) (hello (r 3)))") ".")
   (SSec "4.4.4.1" "类型的并")
   (Proc "<EITHER -alternative-types->"
         "是必须为诸备选类型之一的一个类型. 例如, 我们可以将类型" (C "<number>") "定义为要么是" (C "<fixed>")
         ", 要么是类型" (C "float") ". 类型的析取表达了对于什么可以被认为属于新的类的一个约束.")
   (Cb "<define number <either <fixed> !=float>>")
   (Cb "
<prog [[<number> [x 3]]]
  ;\"x is declared to be of type <number> and
    initialized to 3\"
  <cond
    [<is? !=fix .x>
     yes]>>
")
   (P "求值为" (C "yes") ", 因为" (C "x") "实际上具有类型" (C "fix") ".")
   (SSec "4.4.4.2" "类型的积")
   (Proc "
<PRODUCT
  |type-name| |kind| |formal-parameters|
  -projection-specifications->
"
         "将创建一个名为" (C "|type-name|") "的类型, 它由" (C "|kind|") "存储构成, 具有" (C "|formal-parameters|")
         " (与函数的情形一样) 和" (C "-projection-specifications-") ". 每个" (C "|projection-specification|")
         "必须具有以下形式:"
         (Cb "
[|apparent-projector-names| [|initial| |pat|] +checker+
 |actual-projector|]
")
         (P (C "|apparent-projector-names|") "要么是单独一个投影子名字, 要么是"
            (C "[|identifier| |list-of-projector-names|]") ", 其中" (C "|identifier|") "遍历"
            (C "|list-of-projector-names|") ". 如果" (C "+checker+") "出现, 那么只有匹配" (C "+checker+")
            "的对象才能存储在该成分之中. 当一个实例被构造时, 其元素被给予值" (C "|initial|")
            ". 当一个实例被分解时, 模式" (C "|pat|") "被用于匹配. 如果只给出了" (C "|initial|") ", 那么"
            (C "|pat|") "被假定与" (C "|initial|") "相同. 如果没有指定实际投影子, 那么将使用下一个未使用的整数投影子. "
            "是过程调用的实际投影子会引出一个" (Em "虚") "投影子, 其存储不必在物理上出现于数据结构之中. 一个积类型可以"
            (Em "收缩") "到构造它的那种" (C "|kind|") "存储. 函数" (C "PRODUCT")
            "是从我与Nick Pippinger的一些讨论中产生的."))
   (Fig fig:product "直积构造")
   (Cb "
<define complex
  <product complex vector [r i]
    [real [.r] <number>]
    [imaginary [.i] <number>]>>
")
   (P "类型" (C "complex") " (意即复数) 是带有投影子" (C "real") "的类型" (C "<number>") "与带有投影子"
      (C "imaginary") "的类型" (C "<number>") "的直积. 对象" (C "complex")
      "实际上是两个过程: 一个是作为构造子的函数, 一个是作为分解子的演员. 构造子-分解子实现了函数和演员的重叠.")
   (Indent
    (Ev "<complex 3 4>" "#complex [3 4]" ", 其中" (C "#") "是类型标记.")
    (P (C "<retract <complex 3 4>>") "是" (C "[3 4]") ".")
    (P (C "<getc real <complex 3 4>>") " (它计算复数" (&+ $3 (&i* $4 $i)) "的实成分) 求值为" (C "3") ".")
    (Ev "<getc imaginary <complex 3 4>>" "4" "."))
   (Cb "
<prog [[<number> a b]]
  ;\"This a comment. We are
    inside a program. The identifiers a and b are
    declared to be numbers\"
  ;\"in the assignment statement below
    the pattern <complex _a _b> is matched
    against the expression #complex [3 4]\"
  <_ <complex _a _b> <complex 3 4>>>
")
   (Gets '("a" "3") '("b" "4"))
   (Cb "
<getc real
  <_
    <complex <replace 7> 4>
    <complex 3 4>>>
")
   (P "求值为" (C "7") ".")
   (Cb "
<prog [[!=complex [c <complex 1 2>]]]
  <getc real .c>>
")
   (P "求值为" (C "1") ".")
   (P "我们需要能够取得一个积的诸成分的位置. " (C "<getc |projector| |structure|>") "就用于这个目的. 表达式"
      (C "<PUTLOC |l| |x|>") "将位置" (C "|l|") "设置为值" (C "|x|") ", 并返回值" (C "|x|") ".")
   (Cb "
<prog [[x <complex 3 4>]]
  ;\"x is initialized to #complex [3 4]\"
  <putloc
    <getc real .x>
    2>
  ;\"x now has the value #complex [2 4]\">
")
   (P "我们可以如下定义一个以零初始化的下三角矩阵:")
   (Cb "
<define triangular
  <product triangular vector [n]
    [[i <thru 1 .n>]
     [<ivector .i <function [j] 0>>
      ;\"each component is initialized to
        a zero vector of length i\"]
     <ivector .i>
     ;\"each component must be a vector
       of length i\"]>>
")
   (Indent
    (Ev "<triangular 1>" "#triangular [[0]]" ".")
    (Ev "<triangular 2>" "#triangular [[0] [0 0]]" ".")
    (Ev "<2 <triangular 2>>" "[0 0]" "."))
   (P "我们可以如下定义类型PDP-10指令:")
   (Cb "
<define instruction
  <product instruction fix
    [op acc indir index addr]
    [opcode [.op] !=fix <bits 9 27>]
    [accumulator [.acc] !=fix <bits 4 23>]
    [indirect [.indir] !=fix <bits 1 22>]
    [index [.index] !=fix <bits 4 18>]
    [address [.addr] !=fix <bits 18 0>]>>
")
   (P "一条PDP-10指令具有距离字的右端27位的9位操作码, 4位累加器编号, 1位用来指示间接寻址, 4位变址寄存器编号, "
      "以及18位地址. 操作码为172且累加器字段为4的指令致使机器停机. 我们可以用" (C "<instruction 172 4 0 0 0>")
      "来构造这样一条指令, 它求值为八进制的" (C "#instruction 254400000000") ".")
   (P "下一个例子展示了虚成分的使用.")
   (Cb "
<define aobjn-ptr
  <product aobjn-ptr fix
    [l a]
    [length
     [.l]
     !=fix
     <signed-bits 18 18>]
    [address
     [.a]
     !=fix
     <bits 18 0>]>>
")
   (P "在PDP-10上, 一个aobjn指针是一个字, 其左半包含一个向量的其余部分的长度的相反数, "
      "而其右半是所指向的该向量的元素的地址. 尾记录是恰好位于向量之后的一个虚成分. 它可以如下定义:")
   (Cb "
<define trailer
  <function [x]
    <get
      <+
        <getc address .x>
        <- <getc length .x>>
        1>
      <getc address .x>>>>
")
   (Proc "<TYPE-VECTOR -element-specifications->"
         "构造一个类型向量, 其中每个元素规格具有形式" (C "[|type| |value|]") ", 它将表观成分" (C "|type|")
         "初始化为" (C "|value|") ".")
   (Cb "
<getc fix
  <type-vector
    [float \"above\"]
    [fix \"below\"]>>
")
   (P "求值为" (C "\"below\"") ".")
   (Proc "<CHARACTER-VECTOR -element-specifications->"
         "构造一个字符向量, 其中每个元素规格具有形式" (C "[|character| |value|]") ", 它将表观成分"
         (C "|character|") "初始化为" (C "|value|") ".")
   (Cb "
<putc
  <character-vector
    [!\"a beginning]
    [!\"z end]>
  [!\"a very-beginning]>
")
   (P "求值为")
   (Cb "#character-vector [[!\"a very-beginning] [!\"z end]]")
   (SSec "4.4.4.3" "类型的扩张")
   (P "我们需要能够扩张值的类型, 而不在其他方面改变它们. 例如, 3个橙子与定点数3是不同的.")
   (Proc "<EXTENSION |type-name| |made-of|>"
         "将创建一个新的类型" (C "|type-name|") ", 它是" (C "|made-of|") "的一个扩张. 我们可以这样定义类型"
         (C "oranges") ":"
         (Cb "<define oranges <extension oranges fix>>")
         (P "现在" (C "<oranges 3>") "求值为" (C "#oranges 3") "."))
   (Proc "<UNEXTEND |type-name|>"
         "返回" (C "|type-name|") "是其扩张的那个类型的名字. 因此, " (C "<unextend oranges>") "求值为" (C "fix") ".")
   (P "给定类型的单个元素可以由函数" (C "RETRACT") "来收缩.")
   (P (C "<retract <oranges 3>>") "求值为定点数" (C "3") ".")
   (P "类似地, 我们可以这样定义" (C "apples") ":")
   (Cb "<define apples <extension apples fix>>")
   (P "{译注: 原文此处将" (C "extension") "之后的" (C "apples") "写作" (C "appl") ", 应为笔误.}")
   (P "然后我们可以将" (C "fruit") "定义为" (C "apples") "和" (C "oranges") "的并.")
   (Cb "<define fruit <either !=oranges !=apples>>")
   (P (C "<oranges 3>") "求值为" (C "#oranges 3") ", 它是一个" (C "<fruit>") ".")
   (P (C "<+ <oranges 3> <apples 4>>") "是一个错误, 因为你不能把苹果和橙子相加! 要将苹果和橙子相加, 函数" (C "+")
      "必须在一个局部的词法块中重新定义.")
   (P (C "<is? <fruit> <oranges 3>>") "为真.")
   (P (C "<is? <fruit> 3>") "是" (C "<>") " (即" (C "FALSE") ").")
   (P "演员" (C "<AS |pattern| |injector|>") "将被定义为匹配一个对象" (C "|obj|") ", 仅当" (C "|obj|") "具有"
      (C "|injector|") "的值域的类型, 并且" (C "|pattern|") "匹配" (C "<RETRACT |obj|>") ".")
   (Cb "
<prog [[!=fix org]]
  <is? <as :org oranges> <oranges 3>>>
")
   (Gets '("org" "3"))
   (P "{译注: 原文此处的声明写作" (C "[!=fix org]") ", 少了一层方括号, 应为笔误.}")
   (P (C "<is? <as 4 apples> <oranges 4>>") "是" (C "<>") " (即" (C "FALSE") ").")
   (SSec "4.4.4.4" "直和")
   (P "类型的直和可以构造为这些类型的扩张的析取.")
   (Fig fig:sum "直和构造")
   (SSec "4.4.4.5" "同质类型")
   (Proc "<HOMOGENEOUS |n| |structure| |type|>"
         "将把" (C "|n|") "定义为由" (C "|type|") "构成的一个同质的" (C "|structure|") ".")
   (P (C "<homogeneous string vector character>") "将类型" (C "string") "定义为字符的一个同质向量.")
   (P (C "<homogeneous big vector fix>") "将类型" (C "big") "定义为小的定点数的一个同质向量.")
   (SSec "4.4.5" "外部中断")
   (P "得到承认的两种外部中断是" (C "ATTENTION") "中断和" (C "ALARM")
      "中断. 外部中断的当前形式归功于Peter Bishop. ATTENTION处理程序由标识符" (C "HANDLER!-ATTENTION")
      "的全局值所掌控, 它必须具有表观成分" (C "¬\"PROCESS\"") "和" (C "¬\"HANDLER\"") ". 如果"
      (C "¬\"PROCESS\"") "成分是" (C "<>") ", 那么某个正在运行的进程将被中断. 初始的ATTENTION处理程序是")
   (Cb "
!%<block (<oblist attention!-> <oblist>)>

<repeat out
  [¬\"labels\"
   [¬\"special\"
    [dismiss
     <function [] <.out>>
     ;\"the label function dismiss will
       dismiss the interrupt\"]]]
  <print <eval <read>>>>

!%<end-block>
")
   (P "标识符" (C "ALARMS!-TIME") "的全局值是闹钟规格的一个写保护的列表. 每个中断规格具有以下的表观成分:")
   (Ul
    (Ty "¬\"TIME\"" "是中断将要在其后发生的时间. 中断规格按照时间递增的顺序存储.")
    (Ty "¬\"IDENTIFICATION\"" "是标识该闹钟的一个对象.")
    (Ty "¬\"HANDLER\"" "在闹钟响起时被求值.")
    (Ty "¬\"PROCESS\"" "是要被中断的进程. 如果该成分是" (C "<>") ", 那么某个正在运行的进程被中断."))
   (P "标识符" (C "TIMERS!-RUNTIME") "的全局值是针对所有PLANNER进程的定时器规格的一个写保护的列表. 每个进程的"
      (C "¬\"TIMERS\"") "表观成分是一个类似的写保护的列表, 其中是针对该进程所累积的运行时间的定时器. "
      "每个中断规格具有以下的表观成分:")
   (Ul
    (Ty "¬\"TIME\"" "是中断将要在其后发生的时间. 中断规格按照时间递增的顺序存储.")
    (Ty "¬\"IDENTIFICATION\"" "是标识该闹钟的一个对象.")
    (Ty "¬\"HANDLER\"" "在闹钟响起时被求值.")
    (Ty "¬\"PROCESS\"" "是要被中断的进程. 如果该成分是" (C "<>") ", 那么某个正在运行的进程被中断."))
   (P "以上的数据结构可以使用以下的函数来修改:")
   (Proc "
<SET-ALARM
  |identification|
  |time|
  |handler|
  |process-to-be-interrupted|>
"
         "将设置一个带有" (C "|identification|") "的闹钟, 它将在" (C "|time|") "之后响起, 以" (C "|handler|")
         "中断" (C "|process-to-be-interrupted|") ".")
   (Proc "
<UNSET-ALARM
  |pattern-for-identification|
  |pattern-for-time|>
"
         "取消所有其标识匹配" (C "|pattern-for-identification|") "且其时间匹配" (C "|pattern-for-time|") "的闹钟.")
   (Proc "
<SET-TIMER
  |process|
  |identification|
  |runtime|
  |handler|
  |process-to-be-interrupted|>
"
         "为" (C "|process|") "设置一个带有" (C "|identification|") "的定时器, 它将在" (C "|runtime|")
         "之后响起, 以" (C "|handler|") "中断" (C "|process-to-be-interrupted|") ". 如果" (C "|process|") "是"
         (C "<>") ", 那么该定时器对所有进程所使用的时间计时.")
   (Proc "
<UNSET-TIMER
  |process|
  |pattern-for-identification|
  |pattern-for-runtime|>
"
         "取消" (C "|process|") "的所有其标识匹配" (C "|pattern-for-identification|") "且其运行时间匹配"
         (C "|pattern-for-runtime|") "的定时器.")))
