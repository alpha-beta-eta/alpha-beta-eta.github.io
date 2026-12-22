#lang racket
(provide p523_assign10.html)
(require SMathML "p523_utils.rkt")
(define (e_ n) (Span (I "e") (Sub n)))
(define (Mul a b) (: a $i* b))
(define (Bin s) (_ (Mn s) $2))
(define $64 (Mn "64"))
(define $addr (Mi "addr"))
(define (Box . cell*)
  (keyword-apply
   Table '(#:attr*)
   '(((style "margin: auto; border-collapse: collapse; text-align: center")))
   cell*))
(define (BoxCell s)
  (Td #:attr* '((style "border: 1px solid; padding: 0.5em 2em")) s))
(define p523_assign10.html
  (TnTmPrelude
   #:title "P523 作业10"
   #:css "styles.css"
   (H1. "P523 作业10")
   (P523Head 10 "2009年3月21日")
   (H2 "翻译术语对照")
   (CTable
    (Row "英文" "中文")
    (Row "pass" "趟")
    (Row "verifier" "验证器")
    (Row "primitive" "原语")
    (Row "value/predicate/effect primitive" "值/谓词/效应原语")
    (Row "unique variable (uvar)" "唯一变量")
    (Row "label" "标签")
    (Row "object representation" "对象表示")
    (Row "immediate object" "立即值")
    (Row "heap allocation" "堆分配")
    (Row "tag / tagging" "标记 / 打标记")
    (Row "primary tag" "主标记")
    (Row "secondary tag" "次标记")
    (Row "escape tag" "逃逸标记")
    (Row "low-tag representation" "低位标记表示")
    (Row "true address / true pointer" "真实地址 / 真指针")
    (Row "mask" "掩码")
    (Row "shift" "移位")
    (Row "fixnum" "fixnum")
    (Row "pair" "序对")
    (Row "vector" "向量")
    (Row "procedure" "过程")
    (Row "byte offset" "字节偏移量")
    (Row "accessor / mutator" "访问器 / 修改器")
    (Row "applicative order" "应用序")
    (Row "type predicate / equivalence predicate" "类型谓词 / 等价谓词")
    (Row "boilerplate code" "样板代码")
    (Row "run-time code" "运行时代码"))
   (H2. "背景" #:id "background")
   (P "在这次作业中, 我们向语言中加入各种Scheme数据类型和原语, "
      "这是让我们的语言更像Scheme的重要一步.")
   (H2. "Scheme子集10" #:id "subset")
   (P "下面是本周我们要处理的Scheme子集的文法:"
      (Grammar
       (Rule "Program"
             (Alt (Tt "(letrec ([") (Nt "label") (Tt " (lambda (") (Nt "uvar") (Sup "*")
                  (Tt ") ") (Nt "Value") (Tt ")]") (Sup "*") (Tt ") ") (Nt "Value") (Tt ")")))
       (Rule "Value"
             (Nt "label")
             (Nt "uvar")
             (Alt (Tt "(quote ") (Nt "Immediate") (Tt ")"))
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Value") " " (Nt "Value") (Tt ")"))
             (Alt (Tt "(begin ") (Nt "Effect") (Sup "*") " " (Nt "Value") (Tt ")"))
             (Alt (Tt "(let ([") (Nt "uvar") " " (Nt "Value") (Tt "]") (Sup "*")
                  (Tt ") ") (Nt "Value") (Tt ")"))
             (Alt (Tt "(") (Nt "value-prim") " " (Nt "Value") (Sup "*") (Tt ")"))
             (Alt (Tt "(") (Nt "Value") " " (Nt "Value") (Sup "*") (Tt ")")))
       (Rule "Pred"
             (Tt "(true)")
             (Tt "(false)")
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Pred") " " (Nt "Pred") (Tt ")"))
             (Alt (Tt "(begin ") (Nt "Effect") (Sup "*") " " (Nt "Pred") (Tt ")"))
             (Alt (Tt "(let ([") (Nt "uvar") " " (Nt "Value") (Tt "]") (Sup "*")
                  (Tt ") ") (Nt "Pred") (Tt ")"))
             (Alt (Tt "(") (Nt "pred-prim") " " (Nt "Value") (Sup "*") (Tt ")")))
       (Rule "Effect"
             (Tt "(nop)")
             (Alt (Tt "(if ") (Nt "Pred") " " (Nt "Effect") " " (Nt "Effect") (Tt ")"))
             (Alt (Tt "(begin ") (Nt "Effect") (Sup "*") " " (Nt "Effect") (Tt ")"))
             (Alt (Tt "(let ([") (Nt "uvar") " " (Nt "Value") (Tt "]") (Sup "*")
                  (Tt ") ") (Nt "Effect") (Tt ")"))
             (Alt (Tt "(") (Nt "effect-prim") " " (Nt "Value") (Sup "*") (Tt ")"))
             (Alt (Tt "(") (Nt "Value") " " (Nt "Value") (Sup "*") (Tt ")")))
       (Rule "Immediate"
             (Alt (Nt "fixnum") " | " (Tt "()") " | " (Tt "#t") " | " (Tt "#f")))))
   (P "唯一变量 (" (Nt "uvar") "), 标签 (" (Nt "label")
      "), 以及对唯一变量和标签的限制, 都与" (LINK "作业9" "p523_assign9.html") "的子集相同.")
   (P (Nt "fixnum") "是一个处于机器相关的范围之内的精确整数, 这个范围可以由helpers.ss中的"
      (Code "fixnum-bits") "确定.")
   (P "合法的" (Nt "value-prim") ", " (Nt "pred-prim") "和" (Nt "effect-prim")
      "的名字及其参数个数由下表给出."
      (CTable
       (Row (B "类别") (B "名字") (B "参数个数"))
       (Row (I "value") (Code "+") "2")
       (Row "" (Code "-") "2")
       (Row "" (Code "*") "2")
       (Row "" (Code "car") "1")
       (Row "" (Code "cdr") "1")
       (Row "" (Code "cons") "2")
       (Row "" (Code "make-vector") "1")
       (Row "" (Code "vector-length") "1")
       (Row "" (Code "vector-ref") "2")
       (Row "" (Code "void") "0")
       (Row (I "pred") (Code "&lt;=") "2")
       (Row "" (Code "&lt;") "2")
       (Row "" (Code "=") "2")
       (Row "" (Code ">=") "2")
       (Row "" (Code ">") "2")
       (Row "" (Code "boolean?") "1")
       (Row "" (Code "eq?") "2")
       (Row "" (Code "fixnum?") "1")
       (Row "" (Code "null?") "1")
       (Row "" (Code "pair?") "1")
       (Row "" (Code "vector?") "1")
       (Row (I "effect") (Code "set-car!") "2")
       (Row "" (Code "set-cdr!") "2")
       (Row "" (Code "vector-set!") "3")))
   (H2. "对象表示" #:id "object-representation")
   (P "我们的对象表示的核心是" (I "ptr") " (读音与" (Q "footer") "押韵.) "
      "简单地说, 一个ptr就是把一个Scheme对象编码为一个整数. "
      "对于立即值, 例如fixnum, ptr是该对象打了标记的版本. "
      "对于堆分配的对象, 例如序对, ptr是指向该对象的打了标记的指针.")
   (P "为什么要给对象打标记? 比如说, 把fixnum表示为与之等价的整数, 把序对表示为真指针, 会更加自然. "
      "然而, 这一般是不可能的, 因为我们需要能够在运行时把序对和fixnum区分开, "
      "并把序对和fixnum都与其他所有类型的对象区分开. 否则, 我们就无法实现像"
      (Code "pair?") "和" (Code "fixnum?")
      "这样的类型谓词. 往后在类型检查和垃圾回收上我们也会遇到问题. "
      "所以我们给每种对象一个不同的标记. 幸运的是, 我们所用的标记机制几乎不增加开销.")
   (P "我们将为ptr使用64位的" (I "低位标记") "表示, 其中标记存放在一个64位字的低三位中. "
      "为了能用三位作标记, 我们把每个真指针都对齐到64位 (8字节, 双字) 边界上, "
      "这样每个真指针的最低处都有三位总是零. 只要我们把这三位清零或者以其他方式考虑到它们的存在, "
      "这三位就可以被设为任何值, 而仍然能确定真实地址. "
      "换个角度看, 每个真实地址都是八的倍数, 所以我们可以用介于其间的所有数, 例如"
      (&+ $addr $1) "到" (&+ $addr $7) ", 来标识不同类型的对象.")
   (P "我们把ptr的低三位称为" (I "主标记") ". 一个主标记专用于fixnum, 一个用于"
      (Q "其他立即值") ", 一个用于序对, 一个用于过程, 一个用于向量. "
      "八个可能的标记值中, 其余三个主标记未被分配.")
   (P "fixnum被分配的标记是" (Bin "000") ". fixnum的ptr表示只不过是一个61位的整数值左移三位, 即乘以8. "
      "例如, fixnum 7 (" (Bin "111") ") 由ptr 56 (" (Bin "111000") ") 表示. "
      "事实证明, 让低位为零, 并让乘数的大小与一个字的字节数相同, 是很方便的, "
      "原因我们以后会讲到.")
   (P "序对, 过程和向量是我们仅有的堆分配的对象. "
      "一个堆分配的对象的ptr, 是通过把标记加到它的真实地址上得到的. "
      "例如, 一个标记为" (Code "5") ", 真实地址为" (Code "2000") "的对象的ptr表示是"
      (Code "2005") ". 自然, 这意味着从ptr减去标记就可以得到真实地址.")
   (P "除fixnum以外的所有立即值, 即布尔值, 空表和void, 共用同一个主标记. "
      "为了让它们共用同一个主标记, 我们需要用额外的位来区分它们, 即一个" (I "次标记")
      ". 我们把最低有效字节中剩下的五位用作次标记. "
      "换个角度看, 对于非fixnum的立即值, 我们把整个最低有效字节用作标记. "
      "事实上, 对于这些立即值中的每一个, 最低有效字节就决定了该常量的整个值.")
   (P "要判断我们拿到的是否是某种特定类型的对象, 可以施加相应的掩码 (使用" (Code "logand")
      "), 再把所得的值与该类型对象的标记相比较. 例如, 要判断我们拿到的是否是一个序对, 就施加掩码"
      (Bin "111") ", 再把结果与序对的标记相比较.")
   (P "我们有三个未使用的主标记值. 如果我们另有多于三种的堆分配的类型, "
      "就没有足够的主标记来支持它们了. 在这种情况下, 我们会留出其中一个标记作为逃逸标记. "
      "具有这种主类型的对象会在其堆分配部分的第一个字中包含实际的标记 (即次标记). "
      "这种机制能产生几乎无限多的标记值, 因此也可以用来支持数量不定的用户定义类型.")
   (P "为了让这一点更具体些, 下面是主标记的一种可能的分配, 用二进制表示."
      (Ul (Li (Code "000") ": fixnum")
          (Li (Code "001") ": 序对")
          (Li (Code "010") ": 过程")
          (Li (Code "011") ": " (I "未使用"))
          (Li (Code "100") ": " (I "未使用"))
          (Li (Code "101") ": " (I "未使用"))
          (Li (Code "110") ": 非fixnum的立即值")
          (Li (Code "111") ": 向量")))
   (P "在这样的主标记分配下, 真实地址为80000的过程由ptr 80002表示, 它的二进制形式如下"
      (CodeB "10011100010000010"))
   (P "下面是非fixnum的立即值的次标记的一种可能的分配, 列出了整个低位字节."
      (Ul (Li (Code "00000110") ": " (Code "#f"))
          (Li (Code "00001110") ": " (Code "#t"))
          (Li (Code "00010110") ": " (Code "()"))
          (Li (Code "00011110") ": void")))
   (P "其他许多分配方式都是可能的. 实际上, 使用三个低位标记位和64位 (八字节) 字长的约定也并非一成不变. "
      "由于这些东西可能随时间变化, 好的做法是不把任何依赖于标记的常量写死在编译器中. "
      "取而代之, 应使用helpers.ss中定义的符号名字. 例如, 序对的标记值由变量"
      (Code "tag-pair") "的值给出, fixnum移位的位数由" (Code "shift-fixnum")
      "给出. 看一看helpers.ss中这些变量以及相关变量的定义, 熟悉一下那里有些什么.")
   (P "用这些变量的其他取值来测试你的编译器, 以确保你没有把特定的标记值写死在里面, 是个好主意.")
   (H2. "要做的事" #:id "things-to-do")
   (P "为了用Scheme数据类型和Scheme原语替换UIL整数和UIL原语, 并处理相应的文法变化, "
      "我们必须调整验证器, 并添加一个新的趟" (Code "specify-representation")
      ", 把Scheme数据类型和原语翻译为UIL数据类型和原语. "
      "{译注: 原文此处写作" (Q "UIL datatypes in primitives") ", 应为" (Q "UIL datatypes and primitives")
      "的笔误.}")
   (H3. (Code "verify-scheme") #:id "verify-scheme")
   (P "这一趟必须更新以反映语言的变化.")
   (H3. (Code "specify-representation") #:id "specify-representation")
   (P "这一趟的目标是把所有Scheme数据类型都转换为与之等价的ptr, 使它们在输出语言中表示为整数, "
      "同时把对Scheme原语的调用翻译为对UIL原语的调用.")
   (P "尽管这一趟处理所有的Scheme数据类型, 但把它的职责分成三个逻辑部分来考虑是有益的: "
      "(1) 处理立即数据以及作用于立即数据的运算符; "
      "(2) 处理非立即 (堆分配的) 数据以及作用于非立即数据的运算符; "
      "(3) 处理类型谓词和等价谓词.")
   (P (B "处理立即数据类型:"))
   (P "我们的语言中的立即数据类型是fixnum, 布尔值, 空表和void对象. 专门处理fixnum的运算符是"
      (Code "*") ", " (Code "+") ", " (Code "-") "以及关系运算符, 例如"
      (Code "&lt;") "和" (Code "=") ". 我们的语言没有专门处理其他立即数据类型的运算符.")
   (P "把布尔常量, 空表和void转换为与之等价的ptr是平凡的. " (Code "#f")
      "被转换为helpers.ss中变量" (Code "$false") "的值, " (Code "#t") "转换为"
      (Code "$true") ", " (Code "()") "转换为" (Code "$nil") ", void转换为" (Code "$void")
      ". (尽管void不会作为quote常量出现, 但值原语" (Code "void") "应当被当作void常量处理.)")
   (P "把fixnum转换为与之等价的ptr几乎同样容易: 只需把fixnum的值左移" (Code "shift-fixnum") "位.")
   (P "由于我们对fixnum的表示的选择, 大多数作用于fixnum的原语操作都不需要调整. "
      "假设" (Code "shift-fixnum") "为3, 每个fixnum " $x "实际上由整数" (Mul $8 $x) "表示. 对于"
      (Code "+") "和" (Code "-") ", 不需要调整, 因为"
      (&= (&+ (Mul $8 $x) (Mul $8 $y)) (Mul $8 (@ (&+ $x $y)))) "且"
      (&= (&- (Mul $8 $x) (Mul $8 $y)) (Mul $8 (@ (&- $x $y))))
      ". 类似地, 对于" (Code "&lt;") ", " (Code "=") "等, 也不需要调整, 因为"
      (&< (Mul $8 $x) (Mul $8 $y)) "当且仅当" (&< $x $y) ", "
      (&= (Mul $8 $x) (Mul $8 $y)) "当且仅当" (&= $x $y) ", 等等.")
   (P "只有对于" (Code "*") "我们才需要做调整. 对于" (Code "*") "我们确实需要调整, 因为"
      (&= (: (Mul $8 $x) $d* (Mul $8 $y)) (Mul $64 (@ (: $x $d* $y))))
      ". 所以我们先把其中一个操作数移回右边, 注意到"
      (&= (: (Mul $8 $x) $d* $y) (Mul $8 (@ (: $x $d* $y))))
      ". 如果其中一个参数是常量, 我们就可以在编译时进行这次移位; "
      "在这种常见的情况下, 移位没有运行时开销. 因此, 对于"
      (e_ "1") "和" (e_ "2") "都不是常量的" (Code "(* " (e_ "1") " " (e_ "2") ")") ", 我们产生"
      (Code "(* " (e_ "1") " (sra " (e_ "2") " 3))") ", 而对于"
      (Code "(* " (I "e") " (quote " (I "n") "))") "或"
      (Code "(* (quote " (I "n") ") " (I "e") ")") ", 我们产生"
      (Code "(* " (I "e") " " (I "m") ")") ", 其中" $m "是" $n "右移3位的结果. 在运行时对"
      (Code "sra") "的调用中, 常量" (Code "3") "是" (Code "shift-fixnum")
      "的实际值, 而不是与之等价的ptr.")
   (P "尽管我们的大多数标记分配都是任意的, 但给fixnum使用零标记的决定, "
      "恰恰是为了让算术运算基本不受打标记的影响. " (Code "shift-fixnum")
      "的值并不重要: 不同的移位会得到不同的乘数, 但所有这些性质仍然成立. "
      "记得在你的代码中使用" (Code "shift-fixnum") ", 而不是像" (Code "3") "和" (Code "8")
      "这样的常量.")
   (P (B "处理非立即 (堆分配的) 数据类型:"))
   (P "我们的语言中 (还) 没有非立即的常量, 所以我们不必操心如何把它们转换为UIL常量. "
      "此外, 我们还没有加入一等过程, 所以目前我们仅有的堆分配的数据类型是序对和向量. "
      "因此, 我们只需专注于处理创建, 访问和修改序对与向量的运算符, 即"
      (Code "cons") ", " (Code "make-vector") ", " (Code "car") ", " (Code "cdr") ", "
      (Code "vector-length") ", " (Code "vector-ref") ", " (Code "set-car!") ", "
      (Code "set-cdr!") "和" (Code "vector-set!")
      ". 我们需要把它们中的每一个都转换为使用UIL中分配和操作内存的原语, 即"
      (Code "alloc") ", " (Code "mref") "和" (Code "mset!") ", 的代码.")
   (P "我们先考虑序对. 序对由一个ptr表示, 与之等价的真实地址指向一个两个字的内存块, "
      "其中car字段可能 (但不一定) 在cdr字段之前."
      (Box (Caption #:attr* '((style "text-align: left")) "序对")
           (Tr (BoxCell "car") (BoxCell "cdr"))))
   (P "访问器" (Code "car") "和" (Code "cdr") "被翻译为以不同的字节偏移量对" (Code "mref")
      "的调用. 序对的car字段相对于序对的真实地址的字节偏移量由helpers.ss中的变量"
      (Code "disp-car") "给出. 然而, 简单地把" (Code "disp-car")
      "加到序对的ptr表示上是不行的, 因为ptr本身相对于真实地址偏移了" (Code "tag-pair")
      ". 因此, car字段的字节偏移量是通过从" (Code "disp-car") "减去" (Code "tag-pair")
      "确定的, 即"
      (CodeB "(car " (I "e") ")  &rarr;  (mref " (I "e") " " (I "offset-car") ")")
      "其中" (I "offset-car") "是" (Code "(- disp-car tag-pair)") "的值. " (Code "cdr")
      "的翻译与之类似, 用" (Code "disp-cdr") "代替" (Code "disp-car") ". 修改器"
      (Code "set-car!") "和" (Code "set-cdr!") "被转换为对" (Code "mset!")
      "的调用, 使用与" (Code "car") "和" (Code "cdr") "相同的字节偏移量. 例如:"
      (CodeB "(set-car! " (e_ "1") " " (e_ "2") ")  &rarr;  (mset! " (e_ "1") " "
             (I "offset-car") " " (e_ "2") ")"))
   (P "要分配一个序对, 我们只需像下面这样调用" (Code "alloc") ":"
      (CodeB "(alloc " (I "size-pair") ")")
      "其中" (I "size-pair") "是helpers.ss中变量" (Code "size-pair") "的值. "
      (Code "alloc") "返回所分配的块的地址. 我们通过把序对的标记加到这个地址上, 把它转换为一个ptr:"
      (CodeB "(+ (alloc " (I "size-pair") ") " (I "tag-pair") ")"))
   (P "现在我们有了一个序对, 但还没有填充它. 我们用与" (Code "set-car!") "和"
      (Code "set-cdr!") "等价的" (Code "mset!") "来做这件事."
      (CodeB "(cons " (e_ "1") " " (e_ "2") ")  &rarr;
  (let ([tmp-car " (e_ "1") "] [tmp-cdr " (e_ "2") "])
    (let ([tmp (+ (alloc " (I "size-pair") ") " (I "tag-pair") ")])
      (begin
        (mset! tmp " (I "offset-car") " tmp-car)
        (mset! tmp " (I "offset-cdr") " tmp-cdr)
        tmp)))"))
   (P "我们也可以进行下面这个更简单的变换."
      (CodeB "(cons " (e_ "1") " " (e_ "2") ")  &rarr;
  (let ([tmp (+ (alloc " (I "size-pair") ") " (I "tag-pair") ")])
    (begin
      (mset! tmp " (I "offset-car") " " (e_ "1") ")
      (mset! tmp " (I "offset-cdr") " " (e_ "2") ")
      tmp))")
      "然而, 这会违反Scheme的应用序语义, 因为序对会在" (Code "cons")
      "的参数之前被分配. 在我们目前的Scheme子集中这是察觉不到的, 但如果我们决定加入"
      (Code "call/cc") ", 就察觉得到了.")
   (P "为了让这一点更具体些, 我们使用helpers.ss中" (Code "size-pair") ", "
      (Code "tag-pair") ", " (Code "disp-car") "和" (Code "disp-cdr") "的实际值."
      (CodeB "(cons " (e_ "1") " " (e_ "2") ")  &rarr;
  (let ([tmp-car " (e_ "1") "] [tmp-cdr " (e_ "2") "])
    (let ([tmp (+ (alloc 8) 1)])
      (begin
        (mset! tmp -1 tmp-car)
        (mset! tmp 3 tmp-cdr)
        tmp)))")
      "{译注: 在本作业所附的helpers.ss中, " (Code "size-pair") "为16, " (Code "tag-pair")
      "为1, " (Code "disp-car") "为0, " (Code "disp-cdr") "为8, 按此应为"
      (Code "(alloc 16)") "和" (Code "(mset! tmp 7 tmp-cdr)")
      "; 原文的数值与每个字4字节时的取值相符.}")
   (P "处理向量稍微复杂一些. 一个向量包含一个长度字段, 后面跟着一串额外的字段, "
      "其中存放着向量的元素."
      (Box (Caption #:attr* '((style "text-align: left")) "向量")
           (Tr (BoxCell "长度") (BoxCell "元素") (BoxCell "&middot;&middot;&middot;")
               (BoxCell "元素"))))
   (P "原语" (Code "vector-length") "可以按与" (Code "car") "相同的方式处理, 用"
      (Code "tag-vector") "和" (Code "disp-vector-length") "代替" (Code "tag-pair") "和"
      (Code "disp-car") ".")
   (P (Code "vector-ref") "的UIL代码比" (Code "car")
      "的UIL代码要复杂一些, 因为我们现在要处理一个下标. "
      "这个下标必须加到第一个元素的偏移量上, 才能确定所选元素的偏移量. "
      "一般的情况, 即下标在编译时未知的情况, 如下所示."
      (CodeB "(vector-ref " (e_ "1") " " (e_ "2") ")  &rarr;  (mref " (e_ "1") " (+ "
             (I "offset-vector-data") " " (e_ "2") "))")
      "其中" (I "offset-vector-data") "是" (Code "(- disp-vector-data tag-vector)")
      "的值. 当下标在编译时已知时, 我们可以在编译时进行这次加法, 从而避免运行时的加法."
      (CodeB "(vector-ref " (e_ "1") " " (I "k") ")  &rarr;  (mref " (e_ "1") " " (I "n") ")")
      "其中" $n "是" (Code "(+ (- disp-vector-data tag-vector) " (I "k") ")") "的值.")
   (P "这真的正确吗? 我们知道" (Code "mref")
      "需要的是字节偏移量, 而我们的向量下标是以元素序号给出的, 本质上是字偏移量. "
      "真的是这样吗? 正是在这里, fixnum的表示又一次帮了我们. "
      "我们安排让fixnum的乘数恰好等于一个字的字节数, 这样当我们加上fixnum下标时, "
      "实际上加的是实际下标的" $w "倍, 其中" $w "是一个字的字节数. "
      "在这种情况下, 打标记实际上为我们省去了一次运算.")
   (P "处理" (Code "vector-set!") "与处理" (Code "vector-ref") "类似, 只不过产生的是对"
      (Code "mset!") "而不是对" (Code "mref") "的调用.")
   (P "要分配一个向量, 我们必须以与为" (Code "vector-ref") "计算" (Code "mref")
      "偏移量大致相同的方式来计算大小. 除此之外, 向量的分配与序对的分配类似. "
      "同样, 我们有两种情况: 一种是大小为常量, 另一种则不是. 大小为常量的情况如下所示."
      (CodeB "(make-vector " (I "k") ")  &rarr;
  (let ([tmp (+ (alloc " (I "n") ") ,tag-vector)])
    (begin
      (mset! tmp " (I "offset-vector-length") " " (I "k") ")
      tmp))")
      "其中" (I "offset-vector-length") "是" (Code "(- disp-vector-length tag-vector)")
      "的值, " $n "是" (Code "(+ disp-vector-data " (I "k") ")") "的值. "
      "{译注: 原文代码中" (I "tag-vector") "前带有逗号 (unquote), "
      "按上下文这里指的就是" (Code "tag-vector") "的值, 与序对的例子中的" (I "tag-pair") "相同.}")
   (P "大小可变的情况与之类似."
      (CodeB "(make-vector " (I "e") ")  &rarr;
  (let ([tmp1 " (I "e") "])
    (let ([tmp2 (+ (alloc (+ " (I "disp-vector-data") " tmp1)) " (I "tag-vector") ")])
      (begin
        (mset! tmp2 " (I "offset-vector-length") " tmp1)
        tmp2)))"))
   (P (B "处理类型谓词和等价谓词:"))
   (P "余下的原语大多是类型谓词, 它们的实现方式如" (Ref "object-representation")
      "所述, 即分离出相应的一组标记位, 再与相应的标记相比较. UIL原语" (Code "logand")
      "用来分离出标记, " (Code "=") "用来进行比较:"
      (CodeB "(= (logand " (I "e") " " (I "mask") ") " (I "tag") ")")
      "每个" (I "type") "的掩码和标记值在机器定义中以" (Code "mask-" (I "type")) "和"
      (Code "tag-" (I "type")) "给出.")
   (P "谓词" (Code "null?") "可以按与其他类型谓词相同的方式处理, 但更容易的做法是把它当作对"
      (Code "eq?") "的调用, 其第二个参数是一个隐含的quote空表, 即把"
      (Code "(null? " (I "e") ")") "当作" (Code "(eq? " (I "e") " '())") ".")
   (P "这就只剩下" (Code "eq?") "了, 它很容易. 由于所有Scheme对象都表示为整数 (具体来说是ptr), "
      (Code "eq?") "可以简单地转换为" (Code "=") "."
      (CodeB "(eq? " (e_ "1") " " (e_ "2") ")  &rarr;  (= " (e_ "1") " " (e_ "2") ")"))
   (P (B "总结:"))
   (P "下面几项总结了这一趟必须做的事:"
      (Ul (Li "把quote的fixnum和其他立即值转换为与之等价的不带quote的ptr, "
              "使用helpers.ss中相应变量的值.")
          (Li "调整乘法的一个操作数, 尽可能在编译时进行, 否则在运行时进行, 使用helpers.ss中的变量"
              (Code "shift-fixnum") ".")
          (Li "把对" (Code "cons") "和" (Code "make-vector") "的调用转换为对" (Code "alloc")
              "的调用. 尽可能利用" (Code "make-vector") "中的常量长度.")
          (Li "把对" (Code "car") ", " (Code "cdr") ", " (Code "vector-length") "和"
              (Code "vector-ref") "的调用转换为对" (Code "mref") "的调用. 尽可能利用"
              (Code "vector-ref") "中的常量下标.")
          (Li "把对" (Code "set-car!") ", " (Code "set-cdr!") "和" (Code "vector-set!")
              "的调用转换为对" (Code "mset!") "的调用. 尽可能利用" (Code "vector-set!")
              "中的常量下标.")
          (Li "把类型谓词" (Code "boolean?") ", " (Code "fixnum?") ", " (Code "pair?") "和"
              (Code "vector?") "展开为对" (Code "logand") "和" (Code "=")
              "的调用, 并插入符号化的掩码和标记常量的相应值. "
              "{译注: 原文此处写作" (Q (Code "fixnum?") ", " (Code "fixnum?")) ", 其中一个应为"
              (Code "boolean?") ".}")
          (Li "把对" (Code "eq?") "的调用转换为对" (Code "=") "的调用. 把对" (Code "null?")
              "的调用当作以空表为一个参数的对" (Code "eq?") "的调用, 因此也把它们转换为对"
              (Code "=") "的调用.")))
   (P "就是这样! 处理所有这些情况涉及大量代码, 但借助一些好的抽象, 许多情况都可以类似地处理.")
   (H2. "样板代码与运行时代码" #:id "boilerplate")
   (P "样板代码没有变化. 更新后的" (Code "runtime.c")
      "中的运行时代码现在假定从Scheme返回的值是一个Scheme对象, "
      "并用一个简陋的Scheme打印器打印该对象, 这样我们就能在输出中看到真正的表, 向量, 布尔值等.")
   (H2. "测试" #:id "testing")
   (P "这次作业的一小集不合法的和合法的测试已经发布在" (Code "tests10.ss")
      "中. 你应当确保你的编译器的各趟至少在这集测试上能正常工作.")
   (H2. "编码提示" #:id "hints")
   (P "开始之前, 先研究在线编译器对若干例子的输出.")
   (P "使用" (Code "make-begin") "来避免嵌套的" (Code "begin") "表达式.")
   ))
