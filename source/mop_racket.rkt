#lang racket
(provide mop_racket.html)
(require SMathML)
(define (escape str)
  (string-replace
   (string-replace str "&" "&amp;")
   "<" "&lt;"))
(define (C . str*) (apply Code (map escape str*)))
(define (CB . str*) (apply CodeB (map escape str*)))
(define (Href url . html*)
  (keyword-apply A '(#:attr*) `(((href ,url))) html*))
(define (CTable #:attr* [attr* '()] . html*)
  (keyword-apply Table '(#:attr*) `(((style "margin: auto") . ,attr*)) html*))
(define (Row . x*) (apply Tr (map Td x*)))
(define-Entry*
  (Figure "图" "figure"))
;svg
(define (:node x y str)
  `(g ()
      (rect ((x ,(number->string (- x 62))) (y ,(number->string (- y 15)))
             (width "124") (height "30") (rx "4")
             (fill "none") (stroke "currentColor")))
      (text ((x ,(number->string x)) (y ,(number->string y))
             (text-anchor "middle") (dominant-baseline "central")
             (font-family "Iosevka") (font-size "14") (fill "currentColor"))
            ,(escape str))))
(define (:path d #:dashed? [dashed? #f])
  `(path ((d ,d) (fill "none") (stroke "currentColor")
          (stroke-dasharray ,(if dashed? "5 4" "none"))
          (marker-end "url(#mop-arrow)"))))
(define :metaobjects
  `(svg ((xmlns "http://www.w3.org/2000/svg")
         (viewBox "0 0 620 330") (width "620") (height "330")
         (style "max-width: 100%"))
        (defs ()
          (marker ((id "mop-arrow") (viewBox "0 0 10 10") (refX "10") (refY "5")
                   (markerWidth "8") (markerHeight "8") (orient "auto"))
                  (path ((d "M 0 0 L 10 5 L 0 10 z") (fill "currentColor")))))
        ,(:node 270 25 "<top>")
        ,(:node 270 95 "<object>")
        ,(:node 80 190 "<point>")
        ,(:node 270 190 "<generic>")
        ,(:node 460 190 "<class>")
        ,(:node 460 295 "<entity-class>")
        ,(:node 80 295 "p")
        ,(:node 270 295 "describe")
        ,(:path "M 270 80 L 270 40")
        ,(:path "M 110 175 L 215 110")
        ,(:path "M 270 175 L 270 110")
        ,(:path "M 430 175 L 325 110")
        ,(:path "M 440 280 L 440 205")
        ,(:path "M 80 280 L 80 205" #:dashed? #t)
        ,(:path "M 270 280 L 270 205" #:dashed? #t)
        ,(:path "M 332 200 L 410 280" #:dashed? #t)
        ,(:path "M 80 205 C 120 260 370 260 420 205" #:dashed? #t)
        ,(:path "M 480 280 L 480 205" #:dashed? #t)
        ,(:path "M 522 183 C 590 160 590 220 522 197" #:dashed? #t)))
(define mop_racket.html
  (TnTmPrelude
   #:title "元对象协议: 一个Racket教程"
   #:css "styles.css"
   (H1. "元对象协议: 一个Racket教程")
   (P "面向对象语言通常是一个黑盒. 类如何继承, 实例如何存放, 方法如何选择, 都由语言的设计者决定, "
      "用户只能接受. " (Em "元对象协议") " (metaobject protocol, MOP) 打开了这个黑盒: "
      "它把语言实现的一部分整理成一个有文档的, 面向对象的接口, 用户可以在语言内部, 用平常写程序的方式, "
      "局部地调整语言本身.")
   (P "这种想法的经典著作是Kiczales, des Rivi&egrave;res和Bobrow的"
      (I "The Art of the Metaobject Protocol") " (1991, 以下简称AMOP). "
      "AMOP的第一部分并不是从协议的规格讲起, 而是先写出一个小型CLOS的实现, "
      "再一步步把实现打开. 本文仿照这样的讲法, 但是使用Racket, 并且对象系统的设计取自Kiczales后来用Scheme写的"
      (Href "https://www.cs.cmu.edu/Groups/AI/util/lang/scheme/oop/tinyclos/" "Tiny CLOS")
      ", 它比AMOP中的CLOS子集要小得多. 本文不是AMOP的翻译, 例子和代码都是重新写的.")
   (P "本文假定读者熟悉Racket, 包括结构体和简单的宏, 但不要求了解CLOS. 全文的代码分成两个文件: "
      (C "closed.rkt") "是第1章和第2章的封闭实现, " (C "open.rkt") "是第3章以后的开放实现. "
      "每个文件的代码都按出现的次序给出, 没有省略, 读者可以边读边输入. "
      "以" (C ">") "开头的是在REPL中的交互.")
   (P "阅读时请留意三种不同的角色. " (Em "用户") "用对象系统编写程序; "
      (Em "实现者") "编写对象系统; 而" (Em "元对象程序员")
      "介于二者之间, 他使用元对象协议来扩展对象系统, 供用户使用. "
      "第1章里只有前两种角色, 第三种角色的出现正是本文的主题.")
   (H2. "对象系统是如何实现的" #:id "closed")
   (P "本章实现一个封闭的对象系统. 它很小, 但是具备CLOS的基本特征: 多继承, 通用函数, 多方法, 以及"
      (C "call-next-method") ".")
   (H3. "用户看到的语言")
   (P "先看台面上的样子. 下面的程序定义了三个类, 一个通用函数, 以及它的两个方法."
      (CodeB "(define-class &lt;point> (&lt;object>) x y)
(define-class &lt;colored> (&lt;object>) color)
(define-class &lt;colored-point> (&lt;colored> &lt;point>))

(define-generic describe)
(define-method (describe [p &lt;point>])
  (list 'point (slot-ref p 'x) (slot-ref p 'y)))
(define-method (describe [c &lt;colored>])
  (cons (slot-ref c 'color) (call-next-method)))"))
   (P (C "define-class") "依次给出类名, 直接超类, 以及直接槽. " (Em "槽") " (slot) 就是其他语言中的字段. "
      (C "<colored-point>") "自己没有声明槽, 但是从两个超类继承了" (C "color") ", " (C "x") "和" (C "y") ".")
   (P (Em "通用函数") " (generic function) 是普通的函数, 调用时写作" (C "(describe p)")
      ". 它的行为由若干" (Em "方法") "共同定义. 每个方法带有" (Em "特化子") " (specializer), "
      "说明它适用于哪些类的参数. 需要注意的是, 方法属于通用函数, 而不属于类. "
      "这与Java或Python不同, 也因此一个方法可以同时对多个参数特化.")
   (P "一次调用可能有多个方法适用. 此时先执行最特殊的那个, 它可以用" (C "(call-next-method)")
      "调用次特殊的方法. 对于一个" (C "<colored-point>") "的实例, 我们期望"
      (C "describe") "先执行" (C "<colored>") "的方法, 再执行" (C "<point>") "的方法.")
   (P "以上就是用户需要知道的一切. 现在转到台面下.")
   (H3. "表示类和实例")
   (P "文件" (C "closed.rkt") "的开头如下."
      (CB "#lang racket/base
(require racket/list
         racket/stxparam
         (for-syntax racket/base syntax/parse))"))
   (P "类是一个结构体. 前三个字段记录了定义中写出的信息, 后两个字段是由前三个字段推导出的信息. "
      "实例也是一个结构体, 由它的类和存放槽值的向量构成."
      (CB "(struct class (name direct-supers direct-slots
               [cpl #:mutable] [slots #:mutable]))
(struct instance (class fields))

(define (make-class name direct-supers direct-slots)
  (define c (class name direct-supers direct-slots #f #f))
  (set-class-cpl! c (compute-cpl c))
  (set-class-slots! c (compute-slots c))
  c)"))
   (P "区分写出的信息和推导出的信息很有用. 创建类的时候只推导一次, "
      "以后访问槽和调用方法时就直接使用推导的结果. 我们将会看到, 元对象协议的许多内容正是关于如何推导的.")
   (H3. "继承" #:id "inheritance")
   (P "多继承的困难之处在于, 一个类的所有超类构成一个图, 而查找方法和槽时需要一个线性的次序. "
      "解决的办法是为每个类计算一个" (Em "类优先级列表") " (class precedence list, CPL): "
      "它包含这个类自身及其所有超类, 越特殊的越靠前. "
      "一种简单的算法是从这个类开始深度优先地遍历超类, 遇到重复时只保留最后一次出现."
      (CB "(define (compute-cpl c)
  (define visited
    (let walk ([c c])
      (cons c (append-map walk (class-direct-supers c)))))
  (reverse (remove-duplicates (reverse visited) eq?)))"))
   (P "保留最后一次出现, 保证了每个类都排在它的所有超类之前: 遍历中, 一个类每次出现之后都紧跟着它的超类. "
      "以" (C "<colored-point>") "为例, 遍历得到"
      (CodeB "&lt;colored-point> &lt;colored> &lt;object> &lt;top> &lt;point> &lt;object> &lt;top>")
      "去掉前面重复的" (C "<object>") "和" (C "<top>") ", 就得到"
      (CodeB "&lt;colored-point> &lt;colored> &lt;point> &lt;object> &lt;top>")
      "这个算法并不完美, 我们在" (Ref "cpl-extension") "再来讨论它的缺陷.")
   (P "有了CPL, 槽的继承就很简单: 收集CPL中每个类的直接槽, 同名的只算一个."
      (CB "(define (compute-slots c)
  (remove-duplicates (append-map class-direct-slots (class-cpl c))
                     eq?))"))
   (P "现在可以创建最初的两个类. " (C "<top>") "是所有类的超类, "
      (C "<object>") "是用户定义的类的共同超类."
      (CB "(define <top> (make-class '<top> '() '()))
(define <object> (make-class '<object> (list <top>) '()))

(define-syntax-rule (define-class name (super ...) slot ...)
  (define name (make-class 'name (list super ...) '(slot ...))))

(define-class <point> (<object>) x y)
(define-class <colored> (<object>) color)
(define-class <colored-point> (<colored> <point>))")
      (CB "> (map class-name (class-cpl <colored-point>))
'(<colored-point> <colored> <point> <object> <top>)
> (class-slots <colored-point>)
'(color x y)"))
   (P "Racket自身的值也应该能够参与方法的选择, 所以我们为其中的几种定义类. "
      "函数" (C "class-of") "返回任意值的类. 没有专门对应的类的值, 就归于" (C "<top>") "."
      (CB "(define-class <number> (<top>))
(define-class <string> (<top>))
(define-class <symbol> (<top>))
(define-class <procedure> (<top>))

(define (class-of x)
  (cond
    [(instance? x) (instance-class x)]
    [(number? x) <number>]
    [(string? x) <string>]
    [(symbol? x) <symbol>]
    [(procedure? x) <procedure>]
    [else <top>]))"))
   (H3. "访问槽")
   (P "第" (C "i") "个槽的值存放在向量的第" (C "i") "个位置, 所以访问槽就是先由槽名求出位置."
      (CB "(define (allocate-instance c)
  (instance c (make-vector (length (class-slots c)) #f)))

(define (slot-location obj name)
  (define c (class-of obj))
  (or (index-of (class-slots c) name eq?)
      (error 'slot-ref \"no slot ~a in class ~a\" name (class-name c))))

(define (slot-ref obj name)
  (vector-ref (instance-fields obj) (slot-location obj name)))

(define (slot-set! obj name value)
  (vector-set! (instance-fields obj) (slot-location obj name) value))"))
   (P "没有赋值过的槽, 其值为" (C "#f") ". 这又是一个实现者替用户做出的决定.")
   (H3. "通用函数和方法")
   (P "通用函数是一个带有方法列表的结构体. 它应该能够像普通函数那样被调用, 这正是Racket的"
      (C "prop:procedure") "的用途."
      (CB "(struct generic (name [methods #:mutable])
  #:property prop:procedure
  (λ (self . args) (apply-generic self args)))
(struct method (specializers procedure))"))
   (P "调用通用函数分为两步: 先找出适用的方法, 并从最特殊到最不特殊排序; 再依次执行."
      (CB "(define (apply-generic g args)
  (apply-methods g (compute-methods g args) args))

(define (compute-methods g args)
  (sort (filter (λ (m) (applicable? m args)) (generic-methods g))
        (λ (m1 m2) (more-specific? m1 m2 args))))"))
   (P "一个方法适用, 是指每个参数都属于对应的特化子. 比较两个方法时, 从左向右找到第一个不同的特化子, "
      "它们在相应参数的类的CPL中谁靠前, 谁所在的方法就更特殊."
      (CB "(define (instance-of? x c)
  (and (memq c (class-cpl (class-of x))) #t))

(define (applicable? m args)
  (define specializers (method-specializers m))
  (and (= (length specializers) (length args))
       (andmap instance-of? args specializers)))

(define (more-specific? m1 m2 args)
  (for/first ([s1 (method-specializers m1)]
              [s2 (method-specializers m2)]
              [arg args]
              #:unless (eq? s1 s2))
    (define tail (memq s1 (class-cpl (class-of arg))))
    (and (memq s2 tail) #t)))"))
   (P "注意比较用的是" (Em "参数的类") "的CPL, 而不是特化子自己的CPL. "
      (C "<colored>") "和" (C "<point>") "之间没有继承关系, 孤立地看, 说不上谁更特殊. "
      "只有对于" (C "<colored-point>") "的实例, 二者才有了先后.")
   (P "执行方法时, 我们把" (Q "下一个方法") "包装成一个函数, 作为额外的第一个参数传入."
      (CB "(define (apply-methods g methods args)
  (when (null? methods)
    (error (generic-name g) \"no applicable method for ~s\" args))
  (define (next) (apply-methods g (cdr methods) args))
  (apply (method-procedure (car methods)) next args))"))
   (P "添加方法时, 如果已经有特化子完全相同的方法, 就替换它."
      (CB "(define (same-specializers? m1 m2)
  (equal? (method-specializers m1) (method-specializers m2)))

(define (add-method g m)
  (set-generic-methods!
   g
   (cons m (filter (λ (old) (not (same-specializers? old m)))
                   (generic-methods g)))))")
      "这里可以放心地使用" (C "equal?") ", 因为不透明的结构体在" (C "equal?") "之下按同一性比较.")
   (P "最后是语法. " (C "define-method") "把方法体变成一个函数, 其第一个参数就是上面的" (C "next")
      ". 我们用语法参数让" (C "call-next-method") "在方法体中指代它. 没有写特化子的参数, 特化子是" (C "<top>") "."
      (CB "(define-syntax-rule (define-generic name)
  (define name (generic 'name '())))

(define-syntax-parameter call-next-method
  (λ (stx)
    (raise-syntax-error #f \"used outside of define-method\" stx)))

(begin-for-syntax
  (define-syntax-class parameter
    (pattern [name:id specializer:expr])
    (pattern name:id #:with specializer #'<top>)))

(define-syntax (define-method stx)
  (syntax-parse stx
    [(_ (g:expr p:parameter ...) body:expr ...+)
     #'(add-method
        g
        (method (list p.specializer ...)
                (λ (next p.name ...)
                  (syntax-parameterize
                      ([call-next-method (make-rename-transformer #'next)])
                    body ...))))]))"))
   (H3. "创建实例")
   (P "创建实例分为分配和初始化两步. 初始化是一个通用函数, 用户可以为自己的类添加方法. "
      "默认的方法把每个初始化参数存入同名的槽."
      (CB "(define-generic initialize)
(define-method (initialize [obj <object>] initargs)
  (for ([(name value) (in-hash initargs)])
    (slot-set! obj name value)))

(define (make c . initargs)
  (define obj (allocate-instance c))
  (initialize obj (apply hasheq initargs))
  obj)"))
   (P (C "make") "的参数是交替出现的名字和值, 恰好可以直接交给" (C "hasheq") ".")
   (H3. "运行")
   (P "至此整个系统已经完成. 我们来定义本章开头的通用函数, 并检查它的行为."
      (CB "(define-generic describe)
(define-method (describe [p <point>])
  (list 'point (slot-ref p 'x) (slot-ref p 'y)))
(define-method (describe [c <colored>])
  (cons (slot-ref c 'color) (call-next-method)))")
      (CB "> (define p (make <colored-point> 'x 1 'y 2 'color 'red))
> (describe p)
'(red point 1 2)
> (describe (make <point> 'x 3 'y 4))
'(point 3 4)
> (slot-ref p 'z)
slot-ref: no slot z in class <colored-point>"))
   (P (C "<colored>") "的方法并不知道" (C "<point>") "的存在, 它调用的下一个方法取决于参数的类. "
      "像" (C "<colored>") "这样, 自身不完整, 专门用来与其他类组合的类, 通常称为" (Em "mixin") ".")
   (P "多方法的例子:"
      (CB "(define-generic combine)
(define-method (combine a b) (list a b))
(define-method (combine [a <number>] [b <number>]) (+ a b))
(define-method (combine [a <string>] [b <string>]) (string-append a b))")
      (CB "> (combine 1 2)
3
> (combine \"a\" \"b\")
\"ab\"
> (combine 1 \"b\")
'(1 \"b\")"))
   ((Exercise #:id "ex-swap")
    "如果把" (C "<colored-point>") "的直接超类改为" (C "(<point> <colored>)")
    ", " (C "(describe p)") "的结果是什么? 为什么?")
   ((Exercise #:id "ex-alone")
    "对一个" (C "<colored>") "的直接实例调用" (C "describe") "会发生什么? "
    "怎样添加一个方法, 使得" (C "<colored>") "单独使用时也有意义, 而又不影响" (C "<colored-point>") "?")
   (H2. "内省: 向台面下看" #:id "introspection")
   (P "第1章的实现里, 每个类, 通用函数和方法都由一个结构体表示. 这些台面下的对象描述的不是用户的问题, "
      "而是用户的" (Em "程序") ", 因此称为" (Em "元对象") " (metaobject). "
      "如果把读取元对象的函数公开出来, 用户就能编写关于程序的程序. 这样的接口称为" (Em "内省协议") ":"
      (CTable
       #:attr* '((border "1") (cellpadding "4"))
       (Row "元对象" "读取函数")
       (Row "类" (Span (C "class-name") ", " (C "class-direct-supers") ", " (C "class-direct-slots")
                       ", " (C "class-cpl") ", " (C "class-slots")))
       (Row "通用函数" (Span (C "generic-name") ", " (C "generic-methods")))
       (Row "方法" (Span (C "method-specializers") ", " (C "method-procedure")))
       (Row "任意值" (C "class-of"))))
   (P "公开并不等于把结构体的定义交给用户. 协议只承诺这些函数存在, 以及它们返回什么; "
      "实现者仍然可以更换内部的表示. 第3章中我们就会这样做.")
   (H3. "浏览程序")
   (P "从类元对象可以还原出它的定义."
      (CB "(define (class->definition c)
  `(define-class ,(class-name c)
     ,(map class-name (class-direct-supers c))
     ,@(class-direct-slots c)))")
      (CB "> (class->definition <point>)
'(define-class <point> (<object>) x y)"))
   (P "遇到复杂的继承关系时, 更有用的问题是: 一个给定的调用, 究竟会执行哪些方法? "
      "只要停在" (C "compute-methods") "这一步, 就能得到答案."
      (CB "(define (which-methods g . args)
  (for/list ([m (compute-methods g args)])
    (map class-name (method-specializers m))))")
      (CB "> (which-methods describe p)
'((<colored>) (<point>))
> (which-methods combine 1 2)
'((<number> <number>) (<top> <top>))"))
   (H3. "用程序生成类")
   (P "元对象也可以由程序创建. 假设用户有许多mixin, 要是为每种组合都写一个" (C "define-class")
      ", 类的数目就会失控. 不妨在需要时才创建, 并记住已有的组合."
      (CB "(define combinations (make-hash))
(define (combination . supers)
  (hash-ref! combinations supers
             (λ () (make-class 'combination supers '()))))")
      (CB "> (describe (make (combination <colored> <point>) 'x 5 'y 6 'color 'blue))
'(blue point 5 6)
> (eq? (combination <colored> <point>) (combination <colored> <point>))
#t"))
   (P (C "define-class") "所做的不过是调用" (C "make-class") ", 所以动态创建的类与静态定义的类没有区别.")
   ((Exercise #:id "ex-origin")
    "编写函数" (C "slot-origin") ", 给定一个类和一个槽名, 返回CPL中最先声明这个槽的类的名字.")
   ((Exercise #:id "ex-subclasses")
    "仅仅使用本章的内省协议, 能否编写一个函数, 返回一个类的所有直接子类? 如果不能, 缺少的是什么?")
   (H2. "打开实现" #:id "open")
   (P "内省协议让用户能够" (Em "看") ", 但是不能" (Em "改") ". 考虑这样三个用户:"
      (Ul (Li "第一个用户希望能为槽指定默认值, 而不是一律为" (C "#f") ".")
          (Li "第二个用户希望某个槽由类的所有实例共享.")
          (Li "第三个用户的类有几百个槽, 但是每个实例只用到其中几个, 他希望实例不要为没有用到的槽预留空间."))
      "这些要求都合理, 而且所要改变的都只是实现中的一两行. "
      "然而, 如果由实现者把它们逐一加进语言, 语言就会越来越臃肿, 而且总会有第四个用户. "
      "如果让用户各自去修改实现, 他们的程序就不再能够共存.")
   (P "元对象协议的回答是: 实现者不去选择一个固定的设计, 而是提供以默认行为为中心的" (Em "一片")
      "设计, 用户可以在其中移动, 并且移动只影响他自己的类.")
   (H3. "想法")
   (P "怎样让一个行为既有默认的定义, 又能局部地改变? 面向对象编程恰好就是做这件事的. "
      "第1章中, 类的行为由" (C "compute-cpl") ", " (C "compute-slots") ", "
      (C "allocate-instance") "这样的普通函数决定, 它们的参数是类. 所以只需:"
      (Ol (Li "让类自身也成为某个类的实例, 这个类叫做" (C "<class>") ".")
          (Li "把上述函数变成通用函数, 默认的行为就是特化于" (C "<class>") "的方法.")))
   (P "于是元对象程序员可以定义" (C "<class>") "的子类, 并为它添加方法, 从而得到行为不同的类. "
      "实例是类的类, 称为" (Em "元类") " (metaclass). 通用函数和方法也照此办理, 它们分别是"
      (C "<generic>") "和" (C "<method>") "的实例.")
   (P "下面是我们将要实现的" (Em "干预协议") " (intercessory protocol). 大写的是通用函数, 缩进表示谁调用谁."
      (CodeB "make
  ALLOCATE-INSTANCE               分配实例
  INITIALIZE                      初始化实例
    (对于类)
    COMPUTE-CPL                   计算类优先级列表
    COMPUTE-SLOTS                 计算全部的槽
    COMPUTE-GETTER-AND-SETTER     决定如何读写一个槽

add-method
  COMPUTE-APPLY-GENERIC           决定如何调用通用函数
    COMPUTE-METHODS               决定如何选择方法
    COMPUTE-APPLY-METHODS         决定如何执行选出的方法"))
   (P "最有意思的是" (C "compute-getter-and-setter") ". 一种直接的设计是把" (C "slot-ref")
      "本身变成关于类的通用函数, 但是那样每次访问槽都要付出一次通用函数调用的代价. "
      "这里的设计则是在创建类时, 就为每个槽问一次" (Q "以后怎么读写它")
      ", 回答是两个函数, 存放在类里. 我们在" (Ref "design") "再来讨论这个选择.")
   (P "这个想法很简单, 不过实现时处处都有循环: 创建类需要通用函数, 创建通用函数又需要类. "
      "本章余下的部分就来解开这些循环. 如果读者更想先看看协议的用处, 可以先读"
      (Ref "extensions") ", 以后再回到这里.")
   (H3. "实例和槽")
   (P "现在开始写" (C "open.rkt") "."
      (CB "#lang racket/base
(require racket/list
         racket/stxparam
         (for-syntax racket/base syntax/parse))"))
   (P "既然类和通用函数都是实例, 我们就只需要一种表示. 唯一特殊的是通用函数, 它必须能够被调用. "
      "我们把能够调用的实例称为" (Em "实体") " (entity), 它多出一个字段, 存放被调用时执行的函数."
      (CB "(struct instance ([class #:mutable] fields))
(struct entity instance ([procedure #:mutable])
  #:property prop:procedure
  (λ (self . args) (apply (entity-procedure self) args)))"))
   (P "槽也比先前丰富一些: 除了名字, 它还可以带有选项, 例如" (C "[x 'default 0]")
      ". 系统本身不解释任何选项, 它们是留给元对象程序员的."
      (CB "(struct slot (name options))

(define (->slot s) (if (slot? s) s (slot s (hasheq))))

(define (slot-option s key [default #f])
  (hash-ref (slot-options s) key default))"))
   (P (C "class-of") "与第1章相同. 其中内置值的类要到本章最后才定义, 而在那之前, 自举的过程不会用到它们."
      (CB "(define (class-of x)
  (cond
    [(instance? x) (instance-class x)]
    [(number? x) <number>]
    [(string? x) <string>]
    [(symbol? x) <symbol>]
    [(procedure? x) <procedure>]
    [else <top>]))"))
   (P "每个类都有一张表" (C "accessors") ", 从槽名映射到该槽的读函数和写函数构成的序对. 访问槽就是查这张表."
      (CB "(define (slot-ref obj name)
  ((car (slot-accessor obj name)) obj))

(define (slot-set! obj name value)
  ((cdr (slot-accessor obj name)) obj value))

(define (slot-accessor obj name)
  (define c (class-of obj))
  (define accessors
    (if (eq? c <class>)
        class-accessors
        (slot-ref c 'accessors)))
  (hash-ref accessors name
            (λ ()
              (error 'slot-ref \"no slot ~a in class ~a\"
                     name (class-name c)))))"))
   (P "这里出现了第一个循环. 类是实例, " (C "accessors") "是类的一个槽, 所以要访问"
      (C "obj") "的槽, 就要先访问" (C "obj") "的类的槽, 而这又要先访问类的类的槽. "
      "沿着" (C "class-of") "一直向上, 总会到达" (C "<class>")
      ", 因为它是自身的实例. 我们在此处直接给出答案" (C "class-accessors")
      ", 使得递归终止. 这样做是安全的: 协议规定" (C "<class>") "自身的行为不可改变.")
   (P "类有哪些槽由我们决定. 默认情况下, 第" (C "i") "个槽存放在第" (C "i") "个字段里."
      (CB "(define class-slot-names
  '(name direct-supers direct-slots cpl slots
    initializers     ; 每个字段的初始化函数
    accessors))      ; 槽名 -> (读函数 . 写函数)

(define (field-getter i)
  (λ (obj) (vector-ref (instance-fields obj) i)))
(define (field-setter i)
  (λ (obj value) (vector-set! (instance-fields obj) i value)))

(define (field-accessors names)
  (for/hasheq ([name names] [i (in-naturals)])
    (values name (cons (field-getter i) (field-setter i)))))

(define class-accessors (field-accessors class-slot-names))"))
   (P "内省协议与第2章相同, 只是现在用" (C "slot-ref") "实现. 使用者察觉不到区别."
      (CB "(define (class-name c) (slot-ref c 'name))
(define (class-direct-supers c) (slot-ref c 'direct-supers))
(define (class-direct-slots c) (slot-ref c 'direct-slots))
(define (class-cpl c) (slot-ref c 'cpl))
(define (class-slots c) (slot-ref c 'slots))
(define (generic-name g) (slot-ref g 'name))
(define (generic-methods g) (slot-ref g 'methods))
(define (method-specializers m) (slot-ref m 'specializers))
(define (method-procedure m) (slot-ref m 'procedure))"))
   (H3. "最初的类" #:id "bootstrap-classes")
   (P "正式的" (C "make") "要调用通用函数, 而此时还没有通用函数. "
      "因此最初的几个类只能手工构造, 这个过程称为" (Em "自举") " (bootstrapping). "
      "好在它们都至多有一个直接超类, 所以推导很简单."
      (CB "(define (fill-class! c name supers slot-names)
  (slot-set! c 'name name)
  (slot-set! c 'direct-supers supers)
  (slot-set! c 'direct-slots (map ->slot slot-names))
  (slot-set! c 'cpl (cons c (append-map class-cpl supers)))
  (define slots (append-map class-direct-slots (class-cpl c)))
  (slot-set! c 'slots slots)
  (slot-set! c 'initializers (map (λ (s) (λ () #f)) slots))
  (slot-set! c 'accessors (field-accessors (map slot-name slots))))

(define (blank-class metaclass)
  (instance metaclass (make-vector (length class-slot-names) #f)))

(define (boot-class name supers slot-names [metaclass <class>])
  (define c (blank-class metaclass))
  (fill-class! c name supers slot-names)
  c)"))
   (P "第二个循环是" (C "<class>") "是自身的实例, 而且是" (C "<object>")
      "的子类, 但是" (C "<object>") "又是" (C "<class>") "的实例. "
      "办法是先分配一个空的" (C "<class>") ", 让它指向自身, 等到" (C "<object>") "就绪之后再填入内容."
      (CB "(define <class> (blank-class #f))
(set-instance-class! <class> <class>)

(define <top> (boot-class '<top> '() '()))
(define <object> (boot-class '<object> (list <top>) '()))
(fill-class! <class> '<class> (list <object>) class-slot-names)"))
   (P "填入之前就能对空的" (C "<class>") "以及它的实例使用" (C "slot-set!")
      ", 正是因为" (C "slot-accessor") "中的那个特殊情况.")
   (P "还需要三个类. " (C "<generic>") "的实例是实体, 与普通实例的分配方式不同. "
      "既然分配方式由元类决定, " (C "<generic>") "就需要一个不同的元类, 即" (C "<entity-class>") "."
      (CB "(define <entity-class> (boot-class '<entity-class> (list <class>) '()))
(define <generic>
  (boot-class '<generic> (list <object>) '(name methods) <entity-class>))
(define <method>
  (boot-class '<method> (list <object>) '(specializers procedure)))"))
   ((Figure #:id "fig-metaobjects")
    "最初的类之间的关系. 实线箭头指向直接超类, 虚线箭头指向所属的类. "
    (C "p") "是" (C "<point>") "的实例, " (C "describe") "是" (C "<generic>") "的实例. "
    "为了清楚起见, 省略了从" (C "<top>") "和" (C "<object>") "到" (C "<class>") "的虚线."
    (Div :metaobjects #:attr* '((style "text-align: center"))))
   (P "请仔细区分" (Ref "fig-metaobjects") "中的两种关系. " (C "<point>")
      "是" (C "<object>") "的" (Em "子类") ", 同时是" (C "<class>") "的" (Em "实例")
      ". 前者决定" (C "<point>") "的实例有何行为, 后者决定" (C "<point>") "自身有何行为.")
   (H3. "通用函数和方法")
   (P "通用函数和方法的最初几个实例同样手工构造. 我们知道" (C "<generic>") "的字段依次是名字和方法列表, "
      (C "<method>") "的字段依次是特化子和函数, 所以直接写出向量即可."
      (CB "(define (make-generic name)
  (entity <generic> (vector name '())
          (λ args (no-applicable-method name args))))

(define (make-method specializers procedure)
  (instance <method> (vector specializers procedure)))

(define (no-applicable-method name args)
  (error name \"no applicable method for ~s\" args))"))
   (P "语法与第1章几乎相同, 只是多了几个可选的部分: " (C "define-class") "可以用" (C "#:metaclass")
      "指定元类, 槽可以带选项; " (C "define-method") "可以用" (C "#:class") "指定方法的类."
      (CB "(define-syntax-rule (define-generic name)
  (define name (make-generic 'name)))

(define-syntax-parameter call-next-method
  (λ (stx)
    (raise-syntax-error #f \"used outside of define-method\" stx)))

(begin-for-syntax
  (define-syntax-class parameter
    (pattern [name:id specializer:expr])
    (pattern name:id #:with specializer #'<top>))
  (define-syntax-class slot-spec
    (pattern name:id #:with expr #'(slot 'name (hasheq)))
    (pattern [name:id option:expr ...]
      #:with expr #'(slot 'name (hasheq option ...)))))

(define-syntax (define-method stx)
  (syntax-parse stx
    [(_ (g:expr p:parameter ...)
        (~optional (~seq #:class c:expr))
        body:expr ...+)
     #:with build
     (if (attribute c)
         #'(λ (specializers procedure)
             (make c 'specializers specializers 'procedure procedure))
         #'make-method)
     #'(add-method
        g
        (build (list p.specializer ...)
               (λ (next p.name ...)
                 (syntax-parameterize
                     ([call-next-method (make-rename-transformer #'next)])
                   body ...))))]))

(define-syntax (define-class stx)
  (syntax-parse stx
    [(_ id:id (super:expr ...)
        (~optional (~seq #:metaclass metaclass:expr)
                   #:defaults ([metaclass #'<class>]))
        s:slot-spec ...)
     #'(define id
         (make metaclass
               'name 'id
               'direct-supers (list super ...)
               'direct-slots (list s.expr ...)))]))"))
   (P "接下来是协议中的八个通用函数. 它们现在还没有方法."
      (CB "(define-generic allocate-instance)
(define-generic initialize)
(define-generic compute-cpl)
(define-generic compute-slots)
(define-generic compute-getter-and-setter)
(define-generic compute-apply-generic)
(define-generic compute-methods)
(define-generic compute-apply-methods)"))
   (P "添加方法时, 除了更新方法列表, 还要重新询问协议, 这个通用函数以后应该如何调用. "
      "一处细节与第1章不同: 只有类也相同的方法才会被替换. "
      "这样, 元对象程序员定义的特殊种类的方法, 就不会顶替特化子相同的普通方法."
      (CB "(define (same-method? m1 m2)
  (and (eq? (class-of m1) (class-of m2))
       (equal? (method-specializers m1) (method-specializers m2))))

(define (add-method g m)
  (slot-set! g 'methods
             (cons m (filter (λ (old) (not (same-method? old m)))
                             (generic-methods g))))
  (set-entity-procedure! g (compute-apply-generic g)))"))
   (P "判断方法是否适用以及哪个更特殊的函数, 照搬第1章."
      (CB "(define (instance-of? x c)
  (and (memq c (class-cpl (class-of x))) #t))

(define (applicable? m args)
  (define specializers (method-specializers m))
  (and (= (length specializers) (length args))
       (andmap instance-of? args specializers)))

(define (more-specific? m1 m2 args)
  (for/first ([s1 (method-specializers m1)]
              [s2 (method-specializers m2)]
              [arg args]
              #:unless (eq? s1 s2))
    (define tail (memq s1 (class-cpl (class-of arg))))
    (and (memq s2 tail) #t)))"))
   (H3. "调用协议的自举" #:id "bootstrap-invocation")
   (P "最后也是最难的循环在于通用函数的调用. 它分为两个问题.")
   (P (B "先有鸡还是先有蛋. ") "添加任何方法都要调用" (C "compute-apply-generic")
      ", 而它是一个还没有方法的通用函数. 所以在添加它的第一个方法之前, 先给它一个临时的函数, "
      "作用是直接执行刚刚加入的那个方法."
      (CB "(set-entity-procedure!
 compute-apply-generic
 (λ (g)
   ((method-procedure (car (generic-methods g))) #f g)))"))
   (P (B "无穷递归. ") "调用一个通用函数, 要用" (C "compute-methods") "选择方法. 但是"
      (C "compute-methods") "自身也是通用函数, 调用它也要选择方法, 于是又要调用" (C "compute-methods")
      ". 解决的办法与" (C "slot-ref") "一样, 找到递归必经的一处, 在那里直接给出答案: "
      "当调用协议中的通用函数作用于调用协议中的通用函数时, 总是使用默认的方法."
      (CB "(define invocation-generics
  (list compute-apply-generic compute-methods compute-apply-methods))

(define-method (compute-apply-generic [g <generic>])
  (cond
    [(memq g invocation-generics)
     (define (default) (last (generic-methods g)))
     (λ args
       (if (memq (car args) invocation-generics)
           (apply (method-procedure (default)) #f args)
           ((compute-apply-methods g) ((compute-methods g) args) args)))]
    [else
     (define find-methods (compute-methods g))
     (define call-methods (compute-apply-methods g))
     (λ args (call-methods (find-methods args) args))]))"))
   (P "默认的方法是最先添加的, 而新方法总是加在列表的前面, 所以它就是列表的最后一个. "
      "以调用" (C "(compute-methods describe)") "为例: " (C "describe")
      "不在" (C "invocation-generics") "之中, 于是要计算" (C "(compute-methods compute-methods)")
      ". 这时参数在其中, 直接执行默认方法, 递归终止.")
   (P "另外两个默认方法与第1章的同名函数内容相同. 区别在于, 它们不直接计算结果, 而是" (Em "返回一个函数")
      ", 由它来计算结果."
      (CB "(define-method (compute-methods [g <generic>])
  (λ (args)
    (sort (filter (λ (m) (applicable? m args)) (generic-methods g))
          (λ (m1 m2) (more-specific? m1 m2 args)))))

(define-method (compute-apply-methods [g <generic>])
  (λ (methods args)
    (let call ([methods methods])
      (when (null? methods)
        (no-applicable-method (generic-name g) args))
      (define (next) (call (cdr methods)))
      (apply (method-procedure (car methods)) next args))))"))
   (P "从现在起, 通用函数已经完全可用.")
   (H3. "实例的创建")
   (P (C "make") "与第1章的定义一字不差, 只不过" (C "allocate-instance") "现在是通用函数了."
      (CB "(define (make c . initargs)
  (define obj (allocate-instance c))
  (initialize obj (apply hasheq initargs))
  obj)

(define (initial-fields c)
  (for/vector ([init (slot-ref c 'initializers)]) (init)))

(define-method (allocate-instance [c <class>])
  (instance c (initial-fields c)))
(define-method (allocate-instance [c <entity-class>])
  (entity c (initial-fields c) #f))

(define-method (initialize [obj <object>] initargs)
  (for ([(name value) (in-hash initargs)])
    (slot-set! obj name value)))"))
   (P "通用函数的初始化需要补上空的方法列表, 以及没有方法时执行的函数."
      (CB "(define-method (initialize [g <generic>] initargs)
  (call-next-method)
  (slot-set! g 'methods '())
  (set-entity-procedure!
   g (λ args (no-applicable-method (generic-name g) args))))"))
   (P "类的初始化是整个协议的核心. " (C "call-next-method") "执行" (C "<object>")
      "的方法, 把" (C "name") ", " (C "direct-supers") "和" (C "direct-slots")
      "存入槽中, 这是写出的信息. 其余部分是推导出的信息, 每一步都交给协议中的通用函数."
      (CB "(define-method (initialize [c <class>] initargs)
  (call-next-method)
  (slot-set! c 'cpl (compute-cpl c))
  (slot-set! c 'slots (compute-slots c))
  (define initializers '())
  (define (allocator init)
    (define i (length initializers))
    (set! initializers (cons init initializers))
    (values (field-getter i) (field-setter i)))
  (define accessors
    (for/hasheq ([s (class-slots c)])
      (define-values (getter setter)
        (compute-getter-and-setter c s allocator))
      (values (slot-name s) (cons getter setter))))
  (slot-set! c 'initializers (reverse initializers))
  (slot-set! c 'accessors accessors))"))
   (P (C "allocator") "是这里的关键. 它代表" (Q "在实例中占用一个字段")
      "这个动作: 传给它一个初始化函数, 它就分配一个新字段, 并返回该字段的读函数和写函数. "
      (C "compute-getter-and-setter") "的方法可以调用它一次, 也可以不调用, 甚至调用多次. "
      "这样, 元对象程序员能够决定槽存放在哪里, 却不需要知道实例的内部表示.")
   (P "余下的默认方法就都很简单了. 同名的槽合并为一个, 选项冲突时以更特殊的类为准."
      (CB "(define-method (compute-cpl [c <class>])
  (define visited
    (let walk ([c c])
      (cons c (append-map walk (class-direct-supers c)))))
  (reverse (remove-duplicates (reverse visited) eq?)))

(define-method (compute-slots [c <class>])
  (define all (append-map class-direct-slots (class-cpl c)))
  (for/list ([same (group-by slot-name all eq?)])
    (slot (slot-name (car same))
          (for*/fold ([options (hasheq)])
                     ([s (reverse same)]
                      [(key value) (in-hash (slot-options s))])
            (hash-set options key value)))))

(define-method (compute-getter-and-setter [c <class>] s allocator)
  (allocator (λ () #f)))"))
   (P "最后定义内置值的类. 此时" (C "define-class") "已经可以使用."
      (CB "(define-class <number> (<top>))
(define-class <string> (<top>))
(define-class <symbol> (<top>))
(define-class <procedure> (<top>))"))
   (H3. "检查")
   (P "对于用户来说, 一切如旧."
      (CB "(define-class <point> (<object>) x y)
(define-class <colored> (<object>) color)
(define-class <colored-point> (<colored> <point>))

(define-generic describe)
(define-method (describe [p <point>])
  (list 'point (slot-ref p 'x) (slot-ref p 'y)))
(define-method (describe [c <colored>])
  (cons (slot-ref c 'color) (call-next-method)))")
      (CB "> (describe (make <colored-point> 'x 1 'y 2 'color 'red))
'(red point 1 2)"))
   (P "而在台面下, 类和通用函数自身也成了对象."
      (CB "> (class-name (class-of <point>))
'<class>
> (class-name (class-of <class>))
'<class>
> (class-name (class-of describe))
'<generic>
> (class-name (class-of <generic>))
'<entity-class>
> (map class-name (class-cpl <entity-class>))
'(<entity-class> <class> <object> <top>)"))
   ((Exercise #:id "ex-ground")
    "如果去掉" (C "slot-accessor") "中对" (C "<class>") "的特殊处理, 计算"
    (C "(slot-ref p 'x)") "时会发生什么? 请写出最初几步的调用.")
   ((Exercise #:id "ex-define-class")
    (C "define-class") "在" (C "<number>") "之前没有使用过. 为什么不能用它来定义" (C "<object>") "?")
   (H2. "扩展语言" #:id "extensions")
   (P "现在我们换上元对象程序员的身份, 来满足第3章开头的那些用户. 每个扩展都遵循同样的步骤: "
      "定义一个元类, 为协议中的某个通用函数添加方法, 再用" (C "#:metaclass") "使用它.")
   (H3. "槽的默认值")
   (P "第一个用户想要槽的默认值. 默认值只影响字段的初始化, 所以只要在调用" (C "allocator")
      "时换一个初始化函数. 没有指定默认值的槽, 仍然交给下一个方法处理."
      (CB "(define-class <default-class> (<class>))

(define-method (compute-getter-and-setter [c <default-class>] s allocator)
  (if (hash-has-key? (slot-options s) 'default)
      (allocator (λ () (slot-option s 'default)))
      (call-next-method)))")
      (CB "> (define-class <account> (<object>)
    #:metaclass <default-class>
    owner
    [balance 'default 0])
> (define a (make <account> 'owner 'alice))
> (list (slot-ref a 'owner) (slot-ref a 'balance))
'(alice 0)"))
   (P "整个扩展只有几行, 而且没有触及实现. " (C "<point>") "等普通的类也完全不受影响, "
      "因为新方法只适用于" (C "<default-class>") "的实例.")
   (H3. "共享的槽")
   (P "第二个用户想要由所有实例共享的槽. 这样的槽不占用实例的字段, 所以不调用" (C "allocator")
      ", 而是把值存放在闭包的变量里."
      (CB "(define-class <shared-class> (<class>))

(define-method (compute-getter-and-setter [c <shared-class>] s allocator)
  (cond
    [(slot-option s 'shared)
     (define value (slot-option s 'default))
     (values (λ (obj) value)
             (λ (obj new) (set! value new)))]
    [else (call-next-method)]))"))
   (P "两个扩展是独立编写的, 但是可以组合. 元类也是类, 组合它们就用多继承."
      (CB "(define-class <rich-class> (<shared-class> <default-class>))

(define-class <ticket> (<object>)
  #:metaclass <rich-class>
  number
  [price 'default 10]
  [sold 'default 0 'shared #t])

(define-method (initialize [t <ticket>] initargs)
  (call-next-method)
  (slot-set! t 'sold (+ (slot-ref t 'sold) 1))
  (slot-set! t 'number (slot-ref t 'sold)))")
      (CB "> (define t1 (make <ticket>))
> (define t2 (make <ticket> 'price 5))
> (list (slot-ref t1 'number) (slot-ref t1 'price) (slot-ref t1 'sold))
'(1 10 2)
> (list (slot-ref t2 'number) (slot-ref t2 'price) (slot-ref t2 'sold))
'(2 5 2)"))
   (P (C "sold") "由" (C "<shared-class>") "的方法处理, " (C "price") "经由" (C "call-next-method")
      "到达" (C "<default-class>") "的方法, " (C "number") "则一直到达默认的方法. "
      "这与第1章中" (C "<colored>") "和" (C "<point>") "的合作是同一个机制, 只是上升了一层. "
      "AMOP和本文都把协议写成面向对象的程序, 好处正在于此.")
   (H3. "带有状态的类")
   (P "元类可以有自己的槽. 它们是" (Em "类") "的槽, 而不是类的实例的槽. "
      "例如, 下面的元类记录每个类创建过多少实例."
      (CB "(define-class <counted-class> (<class>) count)

(define-method (initialize [c <counted-class>] initargs)
  (call-next-method)
  (slot-set! c 'count 0))

(define-method (allocate-instance [c <counted-class>])
  (slot-set! c 'count (+ (slot-ref c 'count) 1))
  (call-next-method))")
      (CB "> (define-class <widget> (<object>) #:metaclass <counted-class> label)
> (slot-ref <widget> 'count)
0
> (define w1 (make <widget> 'label 'ok))
> (define w2 (make <widget> 'label 'cancel))
> (slot-ref <widget> 'count)
2
> (slot-ref w1 'count)
slot-ref: no slot count in class <widget>"))
   (P (C "count") "属于" (C "<widget>") "自身, " (C "w1") "并没有这个槽. "
      "对比前一节的" (C "sold") ": 它是实例的槽, 只不过碰巧共用一个存储位置.")
   (H3. "另一种类优先级列表" #:id "cpl-extension")
   (P "默认的" (C "compute-cpl") "有一个缺陷. 考虑"
      (CB "(define-class <a> (<object>))
(define-class <b> (<a>))
(define-class <d> (<a> <b>))")
      (CB "> (map class-name (class-cpl <d>))
'(<d> <b> <a> <object> <top>)"))
   (P (C "<d>") "的定义把" (C "<a>") "写在" (C "<b>") "的前面, 但是结果中" (C "<b>")
      "在前. 这两个要求本来就互相矛盾, 默认的算法却没有报错, 而是默默地违背了用户写出的次序. "
      "Python, Raku等语言使用的C3算法则会拒绝这样的定义. 它把各个超类的CPL以及直接超类的列表合并起来, "
      "每次取出一个不在任何列表的尾部出现的类."
      (CB "(define (c3-merge lists)
  (define nonempty (filter pair? lists))
  (define (good? c)
    (not (ormap (λ (l) (memq c (cdr l))) nonempty)))
  (cond
    [(null? nonempty) '()]
    [(findf good? (map car nonempty))
     => (λ (c)
          (cons c (c3-merge (map (λ (l) (remq c l)) nonempty))))]
    [else (error 'compute-cpl \"inconsistent class hierarchy\")]))

(define-class <c3-class> (<class>))

(define-method (compute-cpl [c <c3-class>])
  (define supers (class-direct-supers c))
  (cons c (c3-merge (append (map class-cpl supers) (list supers)))))")
      (CB "> (define-class <cp> (<colored> <point>) #:metaclass <c3-class>)
> (map class-name (class-cpl <cp>))
'(<cp> <colored> <point> <object> <top>)
> (make <c3-class> 'name '<bad>
        'direct-supers (list <a> <b>) 'direct-slots '())
compute-cpl: inconsistent class hierarchy"))
   (P "协议对" (C "compute-cpl") "的返回值有要求: 它必须以这个类自身开头, 包含所有的超类, 并且每个类只出现一次. "
      "协议的规格不仅要说明调用什么, 还要说明元对象程序员的方法必须遵守什么, 否则其他部分就无从依赖它的结果.")
   (H3. "方法的组合" #:id "method-combination")
   (P "扩展的对象不限于类. CLOS允许定义" (C ":before") "和" (C ":after")
      "方法: 它们分别在主要方法之前和之后执行, 只为了副作用, 不影响返回值. "
      "它们适合用来附加行为, 而不必惦记着调用" (C "call-next-method") "."
      (CB "(define-class <before-method> (<method>))
(define-class <after-method> (<method>))

(define-class <daemon-generic> (<generic>) #:metaclass <entity-class>)

(define-method (compute-apply-methods [g <daemon-generic>])
  (define apply-primary (call-next-method))
  (define (run methods args)
    (for ([m methods])
      (apply (method-procedure m) #f args)))
  (λ (methods args)
    (define-values (before others)
      (partition (λ (m) (instance-of? m <before-method>)) methods))
    (define-values (after primary)
      (partition (λ (m) (instance-of? m <after-method>)) others))
    (run before args)
    (begin0 (apply-primary primary args)
            (run (reverse after) args))))"))
   (P "方法的选择和排序没有改变, 改变的只是如何执行选出的方法, 所以只需要覆盖"
      (C "compute-apply-methods") ". " (C "<daemon-generic>")
      "的实例必须能够调用, 所以它的元类是" (C "<entity-class>") "."
      (CB "(define draw (make <daemon-generic> 'name 'draw))
(define-method (draw [p <point>])
  (displayln \"point\")
  'done)
(define-method (draw [p <point>]) #:class <before-method>
  (displayln \"open\"))
(define-method (draw [p <point>]) #:class <after-method>
  (displayln \"close\"))
(define-method (draw [c <colored>]) #:class <before-method>
  (displayln \"set color\"))")
      (CB "> (draw (make <colored-point> 'x 1 'y 2 'color 'red))
set color
open
point
close
'done"))
   (P "这里" (C "<point>") "上有三个特化子相同的方法. 它们没有互相替换, 靠的是"
      (C "same-method?") "中对类的检查.")
   ((Exercise #:id "ex-strict")
    "编写元类" (C "<strict-class>") ", 使得读取没有赋值过的槽时报错, 而不是返回" (C "#f") ".")
   ((Exercise #:id "ex-dynamic")
    "满足第3章开头的第三个用户: 编写元类" (C "<dynamic-class>")
    ", 使得无论类有多少个槽, 每个实例都只占用一个字段. 提示: 这个字段存放一张可变的散列表.")
   ((Exercise #:id "ex-around")
    "为" (C "<daemon-generic>") "增加" (C "<around-method>")
    ". around方法最先执行, 它可以用" (C "call-next-method") "来执行其余的一切, 包括before方法.")
   ((Exercise #:id "ex-metaclass-inheritance")
    "用普通的" (C "define-class") "(不写" (C "#:metaclass") ") 定义" (C "<account>")
    "的一个子类. 它的实例的" (C "balance") "是多少? 为什么? 你认为应当如何处理?")
   (H2. "协议的设计" #:id "design")
   (P "第4章的扩展之所以简短, 是因为协议恰好在合适的地方留下了入口. 这不是偶然的. "
      "本章回过头来看几条设计上的考虑.")
   (H3. "何时提问")
   (P "比较两种让用户控制槽访问的协议. 第一种在每次访问时提问: 把" (C "slot-ref")
      "变成通用函数, 用户的方法直接返回槽的值. 第二种在创建类时提问: 用户的方法返回以后用来访问的函数. "
      "第一种更直接, 而第二种把提问的代价移到了只发生一次的时刻. "
      "本文的" (C "slot-ref") "无论使用怎样的元类, 每次访问都只是查一次表, 再调用一次函数.")
   (P "调用协议也是如此. " (C "compute-methods") "不返回方法的列表, 而返回一个计算方法列表的函数, "
      "从而默认的" (C "compute-apply-generic") "只需要在添加方法时询问一次. "
      "代价是协议有了时间上的约定: 如果在" (C "describe") "定义之后, 才为它的类添加"
      (C "compute-methods") "的方法, 那么" (C "describe") "要到下次添加方法时才会受到影响. "
      "所以元对象程序员应该先准备好元类和它们的方法, 再创建使用它们的对象. "
      "{注记: Tiny CLOS选择了另一边. 它的默认方法在每次调用时都重新询问协议, 比较灵活, 但是比较慢.}")
   (H3. "为优化留出余地")
   (P "提前提问的好处可以用一个例子来说明. 每次调用通用函数都要筛选和排序方法, 但是其结果只取决于各个参数的类. "
      "因此可以把结果缓存起来, 以参数的类的列表为键."
      (CB "(define-class <caching-generic> (<generic>)
  #:metaclass <entity-class>
  cache)

(define-method (compute-methods [g <caching-generic>])
  (define find-methods (call-next-method))
  (define cache (make-hash))
  (slot-set! g 'cache cache)
  (λ (args)
    (hash-ref! cache (map class-of args)
               (λ () (find-methods args)))))

(define size (make <caching-generic> 'name 'size))
(define-method (size [x <top>]) 1)
(define-method (size [s <string>]) (string-length s))")
      (CB "> (map size (list \"abc\" 1 2 3 \"de\"))
'(3 1 1 1 2)
> (hash-count (slot-ref size 'cache))
2"))
   (P "五次调用只计算了两次. 缓存最麻烦的地方在于何时失效, 而这里我们什么都不必做: "
      "添加方法会重新调用" (C "compute-apply-generic") ", 进而重新调用" (C "compute-methods")
      ", 于是自然得到一张空的表."
      (CB "> (define-method (size [n <number>]) (abs n))
> (hash-count (slot-ref size 'cache))
0
> (size -7)
7"))
   (P "这个优化作为扩展来实现, 只是为了展示. 实现者完全可以把它放进默认的方法里, 用户不会察觉. "
      "一个协议如果规定得太细, 例如承诺每次调用都会执行" (C "applicable?")
      ", 就等于禁止了这样的优化. 所以协议要说明的不仅是什么会发生, 还有什么" (Em "不") "作保证.")
   (H3. "分层")
   (P "调用协议有三个通用函数, 上层调用下层. " (C "compute-apply-generic")
      "控制整个调用过程, 因此最强大, 但是覆盖它就要自己负责一切. "
      (C "compute-methods") "和" (C "compute-apply-methods") "各自只管一部分, 能力较小, 使用起来却方便得多. "
      "before和after方法只需要第三个, 缓存只需要第二个. "
      "分层的协议让小的改动只需要小的努力, 又不排除大的改动.")
   (P "分层也可以由元对象程序员继续下去. 例如, 某个元类的" (C "compute-getter-and-setter")
      "可以先调用一个新的通用函数" (C "dynamic-slot?") "来决定一个槽是否动态分配, "
      "于是它的子类只需要覆盖这个简单的判断. 扩展本身也有了协议.")
   (H3. "局部性")
   (P "本文的每个扩展都只影响主动选择它的类或者通用函数. 要保持这个性质, 元对象程序员需要遵守一条规矩: "
      "为协议的通用函数添加方法时, 至少有一个参数要特化于自己定义的类. "
      "假如有人直接为" (C "<class>") "重新定义" (C "compute-cpl")
      ", 他就改变了所有人的语言. 我们的实现没有禁止这种做法, 而AMOP明确规定, 可移植的程序不得如此.")
   (H3. "结语")
   (P "回顾全文: 我们先写出一个普通的实现, 然后问, 其中的哪些决定用户可能想要改变; "
      "把这些决定变成通用函数, 让它们作用于元对象; 最后为由此产生的循环逐一找到终点. "
      "这套方法并不限于对象系统. 编译器, 窗口系统, 数据库, 凡是用户会抱怨"
      (Q "它的默认选择不适合我") "的地方, 都可以考虑用同样的方式打开.")
   (P "接下来可以读AMOP的第3章和第4章, 那里有更丰富的例子, 以及协议设计中的更多权衡; "
      "也可以读Tiny CLOS的源码, 它与本文的" (C "open.rkt") "结构相近, 主要的区别有:"
      (Ul (Li (C "compute-methods") "还会调用一个通用函数" (C "compute-method-more-specific?")
              ", 因而方法的次序也可以改变.")
          (Li "默认的CPL算法是CLOS的拓扑排序, 遇到矛盾的次序会报错.")
          (Li "槽是列表, 初始化参数是属性表, 实例则用闭包表示.")
          (Li (C "<class>") "和" (C "<entity-class>") "之间还有一个" (C "<procedure-class>") ".")))
   ((Exercise #:id "ex-eql")
    "CLOS允许方法特化于单个对象, 例如只对数" (C "0") "适用的方法. "
    "假设我们修改" (C "instance-of?") ", 使得特化子可以是这样的对象, " (C "<caching-generic>")
    "还正确吗? 这对协议的设计有何启示?")
   (H2. "习题解答")
   (H3. "封闭实现")
   (P (Ref "ex-swap") ". 结果是" (C "'(point 1 2)") ". 此时CPL中" (C "<point>")
      "在前, 所以先执行" (C "<point>") "的方法, 而它没有调用" (C "call-next-method")
      ", " (C "<colored>") "的方法就没有机会执行. 可见mixin应该写在它所修饰的类的前面.")
   (P (Ref "ex-alone") ". " (C "<colored>") "的方法调用" (C "call-next-method")
      ", 但是没有下一个方法, 于是报错. 可以添加一个特化于" (C "<object>") "的方法, 作为兜底:"
      (CB "(define-method (describe [obj <object>]) '())")
      (CB "> (describe (make <colored> 'color 'red))
'(red)
> (describe p)
'(red point 1 2)"))
   (P (Ref "ex-origin") "."
      (CB "(define (slot-origin c name)
  (class-name
   (findf (λ (k) (memq name (class-direct-slots k)))
          (class-cpl c))))")
      (CB "> (slot-origin <colored-point> 'y)
'<point>"))
   (P (Ref "ex-subclasses") ". 不能. 内省协议中, 类只指向超类, 没有函数从超类得到子类, 也没有函数列出所有的类. "
      "必须由实现者在" (C "make-class") "中记录. 而对于第3章的系统, 元对象程序员自己就能办到: "
      "定义一个元类, 在" (C "initialize") "的方法中把新的类登记到它的超类上.")
   (H3. "开放实现")
   (P (Ref "ex-ground") ". " (C "(slot-ref p 'x)") "要计算" (C "(slot-ref <point> 'accessors)")
      ", 它要计算" (C "(slot-ref <class> 'accessors)") ", 而" (C "<class>")
      "的类还是" (C "<class>") ", 所以又要计算" (C "(slot-ref <class> 'accessors)")
      ", 永不终止. 其实等不到这一步: 自举时第一次使用" (C "slot-set!") "就已经陷入循环了.")
   (P (Ref "ex-define-class") ". " (C "define-class") "展开成对" (C "make")
      "的调用, 它需要" (C "allocate-instance") ", " (C "initialize")
      "等通用函数都已经有了方法, 而那些方法的特化子和通用函数自身的类, 都离不开" (C "<object>") ".")
   (P (Ref "ex-strict") ". 用一个独一无二的值来标记没有赋值过的字段."
      (CB "(define unset (string->uninterned-symbol \"unset\"))

(define-class <strict-class> (<class>))

(define-method (compute-getter-and-setter [c <strict-class>] s allocator)
  (define-values (getter setter) (allocator (λ () unset)))
  (values (λ (obj)
            (define value (getter obj))
            (when (eq? value unset)
              (error 'slot-ref \"slot ~a is not initialized\" (slot-name s)))
            value)
          setter))")
      (CB "> (define-class <book> (<object>) #:metaclass <strict-class> title author)
> (define b (make <book> 'title \"AMOP\"))
> (slot-ref b 'title)
\"AMOP\"
> (slot-ref b 'author)
slot-ref: slot author is not initialized"))
   (P (Ref "ex-dynamic") ". 为第一个槽分配存放散列表的字段, 并把它的读函数记在类里, 供后面的槽使用."
      (CB "(define-class <dynamic-class> (<class>) table)

(define-method (compute-getter-and-setter [c <dynamic-class>] s allocator)
  (unless (slot-ref c 'table)
    (define-values (getter setter) (allocator make-hasheq))
    (slot-set! c 'table getter))
  (define table (slot-ref c 'table))
  (define name (slot-name s))
  (values (λ (obj) (hash-ref (table obj) name #f))
          (λ (obj value) (hash-set! (table obj) name value))))")
      (CB "> (define-class <person> (<object>)
    #:metaclass <dynamic-class>
    name age address)
> (define bob (make <person> 'name 'bob))
> (list (slot-ref bob 'name) (slot-ref bob 'age))
'(bob #f)
> (vector-length (instance-fields bob))
1"))
   (P (Ref "ex-around") ". 把" (C "<daemon-generic>") "原来的行为当作最内层的下一个方法."
      (CB "(define-class <around-method> (<method>))
(define-class <around-generic> (<daemon-generic>)
  #:metaclass <entity-class>)

(define-method (compute-apply-methods [g <around-generic>])
  (define apply-others (call-next-method))
  (λ (methods args)
    (define-values (around others)
      (partition (λ (m) (instance-of? m <around-method>)) methods))
    (let call ([around around])
      (if (null? around)
          (apply-others others args)
          (apply (method-procedure (car around))
                 (λ () (call (cdr around)))
                 args)))))

(define area (make <around-generic> 'name 'area))
(define-method (area [n <number>]) (* n n))
(define-method (area [n <number>]) #:class <before-method>
  (displayln \"before\"))
(define-method (area [n <number>]) #:class <around-method>
  (displayln \"around\")
  (list 'area (call-next-method)))")
      (CB "> (area 3)
around
before
'(area 9)"))
   (P (Ref "ex-metaclass-inheritance") ". 是" (C "#f") "."
      (CB "> (define-class <savings> (<account>) rate)
> (slot-ref (make <savings>) 'balance)
#f")
      "子类继承了槽及其选项, 但是它的元类是" (C "<class>")
      ", 而解释" (C "default") "选项的是元类" (C "<default-class>")
      "的方法. 元类不会自动继承. 默默地丢掉默认值显然不好, 可以考虑的处理有: 在" (C "initialize")
      "中检查, 超类与子类的元类不同时就报错, CLOS的默认做法大致如此; "
      "或者像Python那样, 没有写元类时从超类推断.")
   (P (Ref "ex-eql") ". 不正确. " (C "0") "和" (C "1") "的类相同, 但是适用的方法可能不同, "
      "而缓存只以类为键. 缓存之所以成立, 依赖于" (Q "适用的方法只取决于参数的类")
      "这个承诺. 如果希望允许这样的特化子, 协议就需要让人能够询问, 对于给定的类, 答案是否只取决于类. "
      "CLOS的MOP为此设有一个专门的通用函数" (C "compute-applicable-methods-using-classes")
      ", 它除了返回方法的列表, 还返回一个布尔值, 表明这个答案是否可靠.")
   ))
