#lang racket
(provide imp3_p4)
(require "imp3_defs.rkt")
;the top of the stack comes first
(define (Stack . row*)
  (keyword-apply CTable '(#:attr*) '(((border "1") (style "margin: 0.5em auto; border-collapse: collapse")))
                 (map (lambda (row) (Tr (Td #:attr* '((style "padding: 0.1em 1em")) row))) row*)))
(define imp3_p4
  (list
   (Ch "4" "基于栈的模型")
   (P "对于一个基于堆的Scheme实现 (作者的C-Scheme " (Cites "Dyb83")
      ") 的执行剖析表明, 被测试的程序有一半以上的运行时间花费在执行变量查找和函数调用上. "
      "与之相对的是, 花费在创建闭包, 创建延续以及调用延续上的时间微不足道. "
      "这部分是由于大多数程序执行的大量变量引用和函数调用, 加上执行这些操作的开销. "
      "于是, 要改进Scheme系统的效率, 就需要改进这些基本的操作. "
      "在基于堆的系统中, 找到一个变量潜在地需要沿着数个链接行进, 而执行函数调用需要环境肋骨和调用帧的堆分配.")
   (P "或许比总体的效率问题更糟的是, 知道了变量引用和函数调用相对于其他操作来说缓慢, 这可能会影响编程风格. "
      "程序员理所当然地认为函数调用和变量引用是相对廉价的; 发现它们并非如此是令人不安的, "
      "而这可能导致一种勉强的编程风格 (避免使用变量和函数), 其对于可读性和模块化产生了不利的影响.")
   (P "诸如Algol 60, Pascal或者C这样的块结构语言的典型实现并不需要使用堆来分配环境或者调用帧. "
      "然而, 尽管所有这三种语言都允许嵌套的块, 并且Algol 60和Pascal允许嵌套的函数声明, "
      "但是这些语言都不像Scheme那样, 允许函数被返回并随后在外围的块或者函数的作用域之外被调用. "
      "早期的Scheme实现者相信, 因为需要支持第一级函数, 用于块结构语言的标准技术并不适合于Scheme. "
      "对尾调用进行优化以及支持延续的需要, 使得早期的实现者进一步确信标准的栈技术是不适合的. "
      "然而, 正如本章将要表明的, 只需要少许修改就可以使得这些技术为Scheme所用. "
      "所得到的实现模型允许大多数函数调用在很少或者没有分配的情况下执行, 并且允许变量引用以一次或者两次内存引用执行. "
      "为了支持闭包, 被赋值的变量以及延续, 堆分配仍然是必要的. "
      "因为函数调用和变量引用更快, 并且堆分配是有限的, 所以大多数程序的运行时间都大幅减少.")
   (P "本章的第一节描述了一种块结构语言的典型的基于栈的实现, 包括对于所涉及的数据结构和概念的讨论. "
      "之后呈现了这个标准实现的编译器和虚拟机. 这为本章的剩余各节打下了基础, 为完整Scheme语言的基于栈的模型提供了依据.")
   (P "接下来的五节通过对前一章的基于堆的模型, 以及实现该模型的编译器和虚拟机的一系列修改, 发展出Scheme的一个基于栈的模型. 在"
      (SecRef "4.2") "中, 基于堆的模型被修改以将控制栈移动到真正的栈上, 使得函数调用更快, 但是延续的创建和应用更慢. "
      (SecRef "4.3") "进一步修改这个模型以将环境移动到栈上, 牺牲了对于第一级函数, 尾调用优化以及赋值的支持. "
      "对于第一级函数, 赋值和优化的尾调用的支持分别在" (SecRef "4.4") ", " (SecRef "4.5") "和" (SecRef "4.6") "中加入.")
   (P "所得到的模型支持Scheme, 并且对于调用帧和变量绑定使用真正的栈. "
      "这个模型已经在作者的Chez Scheme系统中证明了自身的可行性, 该系统在1985年初首次发布时, 比任何其他的Scheme系统都要快得多.")
   (P "最后, " (SecRef "4.7") "描述了一些重要的技术, 复杂的编译器可以采用它们来在某些情况下避免闭包, 被赋值的变量以及延续的 "
      "(不那么显著的) 分配开销.")
   (Sec "4.1" "块结构语言的基于栈的实现")
   (P "本节描述了Algol 60, C或者Pascal的典型实现. 为了简化呈现, 所考虑的源语言是Scheme的一个没有第一级函数, "
      "延续和优化的尾调用的方言, 从而使其与更加标准的块结构语言相似. 参数按值传递, "
      "与之相对的是允许参数按名传递的Algol 60, 以及允许参数按引用传递的Pascal. (参数传递风格之间的区分在这里并不重要.) 函数可以作为参数 ("
      (Em "泛函") "), 但是它们并不是第一级对象, 因为它们不能可靠地被保持, 并在定义它们的作用域不复存在之后被调用.")
   (SSec "4.1.1" "调用帧")
   (P "每当函数被应用于一集参数时, 就会创建一个调用帧. {原注: 在某些情况下, 每当进入一个新的块时也会创建一个调用帧, "
      "就像一些Algol 60实现 " (Cites "Ran64") " 那样, 在这种情况下新的块被认为是一个没有参数的函数. "
      "一种类似的解决方案是将任何块的局部声明都当作一次函数调用, 其中的参数就是局部声明的变量. "
      "这对于像Scheme的" (Code "let") "表达式这样初始化总是与声明一起出现的语言构造来说是最为合适的. "
      "然而, 更经常地, 实现将在嵌套的块中声明的变量当作当前调用帧局部的临时存储位置, 以避免创建单独的调用帧的开销.} "
      "它必须存放传给被调用函数的参数, 任何在返回时要恢复的被保存的指针和寄存器 (程序计数器, 表达式的临时值等), "
      "局部临时值的空间, " (Em "动态链") ", 以及" (Em "静态链") " (对于动态链和静态链的描述见下一小节).")
   (P "本节所描述的栈模型中的调用帧包含"
      (Ol (Li "帧指针, 其存放着被挂起的调用的调用帧的地址 (动态链),")
          (Li "传给被调用函数的参数,")
          (Li "返回地址 (该调用之后的下一表达式), 以及")
          (Li "帧指针, 其存放着被调用函数的向外下一层作用域的调用帧的地址 (静态链)."))
      "这些信息在调用帧中的布局如下:"
      (Stack "静态链 (最后压入)" "第一个参数" "&vellip;" "最后一个参数" "下一表达式" "动态链 (最先压入)")
      "调用帧中各个域的次序多少有些任意; 然而, 将下一表达式 (返回地址) 和动态链置于参数和静态链之下, "
      "极大地简化了对于优化的尾调用的支持 (见" (SecRef "4.6") ").")
   (SSec "4.1.2" "动态链和静态链")
   (P "动态链总是指向" (Em "调用者") "的帧. 它在从函数返回时被用来确定下一帧处于栈上的何处. "
      "动态链有时是不必要的, 因为下一帧总是恰好处于栈上当前帧的下方; 假定当前帧和前一帧的大小为编译器所知, "
      "它常常就能生成在返回时恢复前一帧的高效代码. 然而, 动态链几乎总是被使用, 以简化返回序列, 支持调试, "
      "或者便于使用微代码的调用和返回指令 (诸如VAX的" (Code "calls") "/" (Code "callg") "和" (Code "ret") "指令 "
      (Cites "Dig81") ").")
   (P "另一方面, 静态链总是指向" (Em "被调用函数") "的最近的外围函数定义的帧, "
      "即包含在被调用函数之内可见的最近的外层变量绑定集合的帧. 假设语言不支持闭包, 优化的尾调用或者延续, "
      "这在这里是重要的, 因为必须保证这个帧仍然处于栈上. 例如, 如果闭包可以被返回并在其作用域之外被使用, "
      "那么在闭包被调用时, 对于该闭包来说静态可见的帧可能已经不见了. 类似地, 优化尾调用可能会引起当前栈帧被删除; "
      "当对处于其作用域之内的函数的调用需要它时, 它将不再可用. 延续也造成了类似的问题, 其将在" (SecRef "4.3") "中讨论.")
   (P "静态链可能会, 也可能不会与动态链指向相同的帧. 动态链在栈上创建了单独一条帧的链 (" (Em "动态链条")
      "), 每个链接都指向下方的帧. 然而, 静态链潜在地创建了许多条" (Em "静态链条")
      ", 其中每个链接都指向下方某处的一个帧, 而每条链条都终止于作用域中最外层函数的帧.")
   (P "在基于堆的模型中, 静态链条和动态链条也存在, 但是它们彼此分离地存在. 由调用帧链接而成的控制栈就是动态链条, "
      "而每个环境表示一条静态链条. 静态链和动态链就是将这些结构结合在一起的链接. 动态链是指向控制栈中下一帧的指针; "
      "静态链是指向环境的下一肋骨的指针.")
   (P "动态链条和静态链条的分离便于对闭包和尾调用的支持. 闭包要求绑定的保持, 所以自然只有静态链条需要被保留. "
      "保留整个动态链条 (有时要大得多) 会浪费存储空间. 优化的尾调用要求动态链条的一部分被释放, 即便静态链条可能仍然是需要的.")
   (P "堆分配保护了闭包中所保持的静态链条 (环境) 以及延续中所保持的动态链条免于被后续的操作覆盖. "
      "对于真正的栈, 随着控制进入和离开被调用的例程, 相同的内存位置在不同的时间记录着不同的信息. "
      "每当创建调用帧或者值肋骨时都分配一块新的内存, 就保证了没有什么会被覆盖 "
      "(只是存储管理器可能会确定该调用帧或者值肋骨不再需要, 并回收其存储以备后用).")
   (SSec "4.1.3" "泛函")
   (P "在这个简单的栈模型的框架之内, 将函数作为参数传递是可能的, 只要该函数仅在其作用域中的调用帧活跃时被调用. "
      "也就是说, 函数不可被返回或者存储起来, 并在它所需要的静态链条已被覆盖之后才被调用. "
      "因为泛函可能会从具有不同静态链条的块或者函数中被调用, 所以泛函必须保持静态链条, 正如上一章的闭包保持环境那样. "
      "这需要在创建泛函时将帧的地址与泛函的体一起保存起来, 并在调用泛函时恢复它.")
   (P "在这个系统中创建泛函的代码看起来与基于堆的模型中创建闭包的代码相同:"
      (CodeB "(define functional
  (lambda (body e)
    (list body e)))")
      "然而, 有一个重要的不同之处; 传递给" (Code "functional") "函数的环境" (C 'e)
      "是一个指向栈中的帧的帧指针, 而不是一个堆上分配的环境.")
   (P "既然泛函从不会比创建它的代码活得更久 (也就是说, 一旦退出了创建它的作用域, 它就不能再被使用), "
      "那么就没有必要像" (Code "list") "操作的使用所蕴涵的那样对泛函进行堆分配. "
      "转而, 更为适当的做法是在负责创建该泛函的函数的调用帧之中, 在栈上为泛函给出空间. "
      "为了保持调用帧的简单, 这里没有采用这种改进.")
   (SSec "4.1.4" "栈操作")
   (P "基于栈的模型和基于堆的模型在实现上的主要区别自然是, 调用帧和变量绑定被放置在真正的栈上, "
      "而非放置在堆上分配的链接结构之中. 这种区别对于实现的影响并没有人们可能期望的那么大; "
      "本节所呈现的编译器和虚拟机与前一章所呈现的相当类似.")
   (P "栈实现为一个Scheme向量:"
      (CodeB "(define stack (make-vector 1000))")
      "当然, 所选择的长度 (" (Code "1000") ") 是任意的. {原注: 如果机器运作正确, 那么就不需要对栈下溢进行检查, "
      "而对栈上溢的检查虽然是必要的, 但是从未展示. 我们假定, 为之设计该系统的高性能实现的机器体系结构, "
      "会提供某种机制来捕获栈上溢并进行报告或者从中恢复.} 栈索引随着元素的加入从零开始增长, "
      "并且允许多个栈指针 (实际上是向量索引). 函数" (Code "push")
      "接受一个栈指针 (其应该是虚拟机心目中当前的栈顶) 和一个对象, 并将该对象添加到栈的顶部. 它返回更新后 (增加后) 的栈指针:"
      (CodeB "(define push
  (lambda (x s)
    (vector-set! stack s x)
    (+ s 1)))")
      "函数" (Code "push") "对应于许多当代的机器体系结构所提供的自动增量或者自动减量操作数寻址方式.")
   (P "提供了两个操作来引用或者改变栈的元素, " (Code "index") "和" (Code "index-set!") ". 函数" (Code "index")
      "接受一个栈指针 (其应该处于或者低于虚拟机心目中当前的栈顶) 和一个索引, 并返回在距栈指针的指定偏移处找到的对象. 类似地, 函数"
      (Code "index-set!") "接受一个栈指针, 一个索引和一个对象, 并将该对象放置在距栈指针的指定偏移处:"
      (CodeB "(define index
  (lambda (s i)
    (vector-ref stack (- (- s i) 1))))")
      (CodeB "(define index-set!
  (lambda (s i v)
    (vector-set! stack (- (- s i) 1) v)))")
      "(表达式" (Code "(- (- s i) 1)") "允许使用正的索引来相对于栈指针进行引用, 尽管栈向相反的方向增长.) "
      (Code "index") "和" (Code "index-set!") "操作对应于许多当代的机器体系结构所提供的延迟操作数寻址方式.")
   (P "当虚拟机减小其心目中当前的栈顶指针时, 元素就隐式地从栈中移除了.")
   (SSec "4.1.5" "翻译")
   (P "下面所展示的编译器在三个相对次要的方面不同于" (SecRef "3.5") "的编译器.")
   (P "首先, 因为函数的参数会被直接放置在调用帧之中, 所以调用帧的大小是参数数目的一个函数. 虚拟机的" (Code "return")
      "指令负责移除调用帧, 它必须拥有这个信息. 因此, " (Code "return") "指令被扩充以接受一个参数" (C 'n)
      ", 其告诉它除了它显式地移除并恢复的所保存的动态链和下一表达式之外, 还要从栈中移除多少个元素. "
      "因为静态链也存储在栈上, 但是并不会被显式地移除, 所以它被包括在这个计数之中.")
   (P "第二个不同之处是, 既然不支持尾调用, 关于" (Code "tail?") "的条件表达式就从函数应用的代码中移除了.")
   (P "第三个不同之处是, 对于延续的支持被完全略去了.")
   (P "以下是编译器:"
      (CodeB "(define compile
  (lambda (x e next)
    (cond
      [(symbol? x)
       (compile-lookup x e
         (lambda (n m)
           (list 'refer n m next)))]
      [(pair? x)
       (record-case x
         [quote (obj)
          (list 'constant obj next)]
         [lambda (vars body)
          (list 'close
                (compile body
                         (extend e vars)
                         (list 'return (+ (length vars) 1)))
                next)]
         [if (test then else)
          (let ([thenc (compile then e next)]
                [elsec (compile else e next)])
            (compile test e (list 'test thenc elsec)))]
         [set! (var x)
          (compile-lookup var e
            (lambda (n m)
              (compile x e (list 'assign n m next))))]
         [else
          (recur loop ([args (cdr x)]
                       [c (compile (car x) e '(apply))])
            (if (null? args)
                (list 'frame next c)
                (loop (cdr args)
                      (compile (car args)
                               e
                               (list 'argument c)))))])]
      [else
       (list 'constant x next)])))"))
   (P "下面所展示的函数" (Code "compile-lookup") "和" (Code "extend") "与" (SecRef "3.5")
      "中用于 (改进的) 基于堆的模型的同名函数是相同的. {译注: 准确地说, 这里的" (Code "compile-lookup")
      "多接受一个参数" (C 'return) ", 将肋骨索引和元素索引作为两个参数传递给它, 而不是返回两者的序对.} "
      "这是因为两个模型都需要遍历给定数目的链接以找到正确的帧或者肋骨, 并引用该帧或者肋骨之内的给定位置. 然而, 注意到"
      (Code "extend") "现在只被编译器使用, 而不在虚拟机中使用, 因为值存储在栈上而非环境的肋骨之中."
      (CodeB "(define compile-lookup
  (lambda (var e return)
    (recur nxtrib ([e e] [rib 0])
      (recur nxtelt ([vars (car e)] [elt 0])
        (cond
          [(null? vars) (nxtrib (cdr e) (+ rib 1))]
          [(eq? (car vars) var) (return rib elt)]
          [else (nxtelt (cdr vars) (+ elt 1))])))))")
      (CodeB "(define extend
  (lambda (e r)
    (cons r e)))"))
   (SSec "4.1.6" "求值")
   (P "虚拟机具有与" (SecRef "3.5") "的虚拟机相似的结构, 并且支持大部分相同的指令. 有两个寄存器以完全相同的方式使用, 即累积器 ("
      (C 'a) ") 和下一表达式 (" (C 'x) "), 而有两个的使用方式不同, 即环境 (" (C 'e) ") 和栈 (" (C 's) "). " (C 'e)
      "寄存器仍然存放着某种意义上的环境, 即静态链. 然而, 它现在是一个指向向外下一层作用域的调用帧的栈指针. " (C 's)
      "寄存器是一个指向当前栈顶的栈指针. 有一个寄存器, 即当前肋骨 (" (C 'r)
      "), 完全消失了. 它不再是需要的, 因为参数被直接放置在栈上而非放入堆上分配的肋骨之中.")
   (P "虚拟机所支持的某些指令相较于前一章的虚拟机在行为上有所改变, 如以下的总结所示. "
      "{译注: 原文的总结沿用了" (SecRef "3.4") "原文的操作数形式 (包括其中写反了的" (C '(frame x ret)) "), 而这里的编译器和虚拟机实际使用的是" (C '(refer n m x)) ", "
      (C '("close" body x)) ", " (C '(assign n m x)) "和" (C '(frame ret x)) ".}")
   (P (C '(halt)) "行为相同.")
   (P (C '(refer var x)) "沿着栈上的静态链行进, 而不是沿着堆上分配的环境中的链接行进. (此外, 一旦它找到适当的帧, 就使用一次"
      (Code "index") "操作来取代循环.)")
   (P (C '(constant obj x)) "行为相同.")
   (P (C '("close" vars body x)) "创建泛函而非闭包. {译注: 原文此处将" (Code "close") "写作" (Code "closure") ".}")
   (P (C '(test then else)) "行为相同.")
   (P (C '(assign var x)) "沿着栈上的静态链行进, 而不是沿着堆上分配的环境中的链接行进.")
   (P (C '(conti x)) "不受支持.")
   (P (C '(nuate s var)) "不受支持.")
   (P (C '(frame x ret)) "通过压入动态链 (当前帧指针) 和下一表达式" (C 'ret)
      "来开始一个新的帧. 前一章的虚拟机在堆中构建调用帧.")
   (P (C '(argument x)) "将参数压入栈中, 而不是向当前肋骨添加元素.")
   (P (C '(apply)) "行为相似, 但是将来自泛函的静态链压入栈中, 而不是通过添加肋骨来在其之上构建.")
   (P (C '(return n)) "接受一个额外的参数" (C 'n) ", 其决定了除了所保存的动态链和下一表达式之外, 它从栈中移除的元素数目.")
   (P "以下是虚拟机的代码:"
      (CodeB "(define VM
  (lambda (a x e s)
    (record-case x
      [halt () a]
      [refer (n m x)
       (VM (index (find-link n e) m) x e s)]
      [constant (obj x)
       (VM obj x e s)]
      [close (body x)
       (VM (functional body e) x e s)]
      [test (then else)
       (VM a (if a then else) e s)]
      [assign (n m x)
       (index-set! (find-link n e) m a)
       (VM a x e s)]
      [frame (ret x)
       (VM a x e (push ret (push e s)))]
      [argument (x)
       (VM a x e (push a s))]
      [apply ()
       (record a (body link)
         (VM a body s (push link s)))]
      [return (n)
       (let ([s (- s n)])
         (VM a (index s 0) (index s 1) (- s 2)))])))")
      "唯一尚未描述的辅助函数是" (Code "find-link") ", 它是" (SecRef "3.5") "的基于堆的模型中" (Code "lookup")
      "函数的外层循环的对应物. 它接收两个参数, 一个数字" (C 'n) "和一个帧指针" (C 'e) ", 并在从" (C 'e)
      "开始的静态链条中定位第" (C 'n) "个帧 (从零开始): {译注: 原文此处将静态链条写作" (Q "static frame") ".}"
      (CodeB "(define find-link
  (lambda (n e)
    (if (= n 0)
        e
        (find-link (- n 1) (index e -1)))))"))
   (P "下面所展示的" (Code "evaluate")
      "函数调用编译器, 并以空表为初始累积器, 以编译后的输入表达式为下一表达式, 以零为当前帧指针和栈指针来启动虚拟机:"
      (CodeB "(define evaluate
  (lambda (x)
    (VM '() (compile x '() '(halt)) 0 0)))"))
   (Sec "4.2" "对动态链条进行栈分配")
   (P "本节以及之后的各节将" (SecRef "3.5") "的基于堆的模型一步一步地变换为一个能够实现得几乎与前一节所展示的基于栈的模型一样高效的模型. "
      "为了支持闭包, 延续和尾调用, 需要作出一些让步, 但是这些让步中的大多数只需要影响利用了这些特性的程序. "
      "所得到的模型能够导致一种在内存分配, 内存引用以及所执行的指令数目方面比基于堆的模型高效得多的实现.")
   (P "变换的第一步在本节中展示, 即将动态链条, 或者说控制栈, 放置在真正的栈上, 而将静态链条, 或者说环境, 留在堆中. "
      "这样做的主要困难在于对延续的支持. 延续必须能够保持并恢复动态链条, 即便在该链条的一部分或者全部已经从栈中移除, "
      "并且栈已经被重写之后.")
   (SSec "4.2.1" "快照延续")
   (P "这里所采取的解决方案是制作栈的一个副本, 或者说" (Em "快照")
      ", 以存储在延续之中, 并在延续被调用时恢复该副本. 其中所保持的返回地址和环境指针提供了继续计算所需的充分信息, "
      "正如当栈在堆上分配时那样. 此外, 对栈本身不会作出任何改变 (帧在顶部被添加和移除, 而帧中的任何东西都不会改变), "
      "所以重复的结构并不牵涉更新的问题.")
   (P "这个解决方案是有效的" -- "但是它看起来可能相当昂贵. 毕竟, 栈可能会变得相当大, "
      "而与创建延续相关联的分配和复制开销, 以及与调用延续相关联的复制开销可能是巨大的. "
      "之所以这并不令人十分担忧, 是因为与函数调用相比, 延续的创建和调用是不频繁的. "
      "换言之, 从函数调用中节省的分配和执行时间几乎总是超过创建和调用延续的相应代价.")
   (P "为了看出为什么所节省的超过所付出的, 首先考虑一个不使用延续的程序. 当动态链条在栈上分配时, "
      "这个程序从不需要在堆上分配任何调用帧. 另一方面, 考虑一个很少进行调用, 但是创建并且或许调用了许多延续的程序. "
      "这个程序会创建小的延续; 很少的调用意味着很少的调用帧. 或许更加典型的会是这样一个程序, 其动态链条增长又收缩, "
      "而与这种增长和收缩相比, 创建或者调用延续相对不那么频繁. 对于这个程序来说, 在栈上创建的许多调用帧永远不会需要堆分配, "
      "因为它们永远不会被延续所需要. 少数的调用帧会需要, 但是对于它们来说, 总的分配开销可能仍然不会更多; "
      "如果每个调用帧恰好被保存在一个延续之中, 那么它在堆中所占据的空间并不比它一开始就被放置在那里更多 "
      "(取决于分配机制, 潜在地会更少).")
   (P "事实上, 唯一保证这种解决方案显著落后的情形是相当刻意的. 这就是当一个程序执行许多嵌套的或者递归的调用, "
      "从而在栈上构建起一条大的动态链条, 并且在这条动态链条保持完好时创建并且或许调用不止一个延续, "
      "然后在不进行任何更多调用的情况下经由动态链条返回. 在这种情形下, 当延续被创建时栈是大的, "
      "而由程序创建的所有调用帧最终都在堆中出现在不止一处. "
      "{原注: 在许多情况下, 可以通过将栈移动到堆中并留下一个链接, 而不是复制它, 来避免这种重复. "
      "这意味着不仅在延续被显式地调用时, 而且在传递给" (Code "call/cc")
      "的函数正常返回时, 都要将其复制回来. 这就是Texas Instruments的PC Scheme " (Cites "Bar86")
      " 的实现所选择的解决方案.}")
   (P "或许这之所以是一个合理的解决方案的最重要的原因是, 任何不使用延续的程序都不为它们付出代价, "
      "并且即便是适度使用延续的程序, 为它们付出的代价也少于从现在更加廉价的函数调用中所节省的. "
      "这是一条良好原则的一个简单实例, 即使得常见的操作尽可能快, 而让不那么常见的操作自行付出代价.")
   (SSec "4.2.2" "求值")
   (P "以栈分配取代堆分配并不影响编译器, 但是的确影响了少数虚拟机指令. (因为编译器与" (SecRef "3.5")
      "所展示的相同, 所以在这里就不展示了.) 改变的指令是那些操纵栈寄存器" (C 's) "的指令. 它们是" (Code "conti") ", "
      (Code "nuate") ", " (Code "frame") "和" (Code "return") "指令. {译注: 按照原文的字面, 编译器与虚拟机并不匹配. "
      (SecRef "3.5") "的编译器生成的是" (Code "(refer (" (I "rib") " . " (I "elt") ") " (I "x") ")")
      ", 而下面的虚拟机期望的是" (C '(refer n m x)) "和三个参数的" (Code "lookup") ". 若要运行这些代码, 编译器应该像"
      (SecRef "4.1") "那样使用以" (C 'return) "为参数的" (Code "compile-lookup") ", 而" (Code "lookup") "应该直接接受"
      (C 'n) "和" (C 'm) ". 我们以这种方式修改后, 对其进行了测试, 所得到的系统工作正常.}")
   (P (Code "frame") "和" (Code "return") "指令的改变仅在于它们现在使用" (Code "push") ", " (Code "index") "和"
      (Code "-") "来操纵栈, 取代了" (Code "cons") ", " (Code "car") "和" (Code "cdr") ". 所使用的" (Code "push") "和"
      (Code "index") "操作就是在前一节中定义的那些.")
   (P (Code "conti") "指令仍然创建一个延续, 但是它在函数" (Code "save-stack") "的帮助之下做到这一点:"
      (CodeB "(define continuation
  (lambda (s)
    (closure
     (list 'refer 0 0 (list 'nuate (save-stack s) '(return)))
     '())))")
      "函数" (Code "save-stack") "创建一个Scheme向量来存放栈, 并复制当前栈从其开头 (索引为" (Code "0")
      ") 直到作为参数" (C 's) "传入的当前栈指针的部分:"
      (CodeB "(define save-stack
  (lambda (s)
    (let ([v (make-vector s)])
      (recur copy ([i 0])
        (unless (= i s)
          (vector-set! v i (vector-ref stack i))
          (copy (+ i 1))))
      v)))")
      (Code "nuate") "指令使用辅助函数" (Code "restore-stack") "来恢复由" (Code "save-stack")
      "所保存的栈: {译注: 原文此处写作" (Code "saved-stack") ", 应为笔误.}"
      (CodeB "(define restore-stack
  (lambda (v)
    (let ([s (vector-length v)])
      (recur copy ([i 0])
        (unless (= i s)
          (vector-set! stack i (vector-ref v i))
          (copy (+ i 1))))
      s)))"))
   (P "以下是虚拟机:"
      (CodeB "(define VM
  (lambda (a x e r s)
    (record-case x
      [halt () a]
      [refer (n m x)
       (VM (car (lookup n m e)) x e r s)]
      [constant (obj x)
       (VM obj x e r s)]
      [close (body x)
       (VM (closure body e) x e r s)]
      [test (then else)
       (VM a (if a then else) e r s)]
      [assign (n m x)
       (set-car! (lookup n m e) a)
       (VM a x e r s)]
      [conti (x)
       (VM (continuation s) x e r s)]
      [nuate (stack x)
       (VM a x e r (restore-stack stack))]
      [frame (ret x)
       (VM a x e '() (push ret (push e (push r s))))]
      [argument (x)
       (VM a x e (cons a r) s)]
      [apply ()
       (record a (body e)
         (VM a body (extend e r) '() s))]
      [return ()
       (VM a (index s 0) (index s 1) (index s 2) (- s 3))])))")
      (Code "evaluate")
      "函数将累积器初始化为空表, 将下一表达式初始化为编译后的输入表达式, 将环境和值肋骨初始化为空表, 并将栈指针初始化为零:"
      (CodeB "(define evaluate
  (lambda (x)
    (VM '() (compile x '() '(halt)) '() '() 0)))"))
   (Sec "4.3" "对静态链条进行栈分配")
   (P "前一节展示了动态链条如何能够从堆中移动到栈上. 从基于堆的模型到基于栈的模型的变换的另一半是将静态链条移动到栈上. "
      "这个问题多少要更加困难, 需要本节以及之后的三节来描述.")
   (P "本节展示了将静态链条移动到栈上的修改, 代价是略去对于第一级函数, 赋值以及优化的尾调用的支持. "
      "之后的三节将这些特性逐一地重新加入到模型之中.")
   (SSec "4.3.1" "将变量的值包括在调用帧之中")
   (P "将静态链条移动到栈上意味着将函数的参数与已经存在于调用帧之中的控制信息一起放入调用帧. 这可以通过将" (SecRef "4.1")
      "所展示的基于栈的模型与" (SecRef "4.2") "所展示的修改过的基于堆的模型合并来完成. "
      "这两个模型的合并允许参数像" (SecRef "4.1") "的系统那样被放置在调用帧之中, 同时允许对于延续的支持.")
   (P "然而, " (SecRef "4.1") "的系统不支持第一级函数或者优化的尾调用. 该系统不支持第一级函数, "
      "是因为那会要求保持处于栈上的静态链条. 当然, 可以在每次创建闭包时都保存整个栈, 就像在创建延续时保存整个栈那样. "
      "这很可能是一个不可接受的解决方案, 因为闭包的创建在Scheme中相当常见, 比延续的创建要常见得多. "
      "一种高效得多的策略在" (SecRef "4.4") "中呈现.")
   (P "同一个系统不支持尾调用, 是因为当调用者的帧包含可能为被调用函数所需要的变量绑定时, 并不总是能够删除它. "
      "这个问题的解决方案在" (SecRef "4.6") "中讨论.")
   (P "此外, 当延续可能被创建时, 对赋值的支持也变得困难. 在延续如" (SecRef "4.3")
      "的系统那样被支持的情况下, 对于栈上分配的变量绑定的赋值难以处理, 这是因为一个多重更新的问题. "
      "因为每个延续都可能拥有栈的一个片段的自己的副本, 所以同一个栈帧的副本可能处于内存中不止一处. "
      "如果变量绑定像在" (SecRef "4.1") "的系统中那样直接存储在调用帧之中, 这就意味着一个变量的值可能存储在不止一处. "
      "对于这样的变量的赋值会要求更新所有的副本, 而不仅仅是当前处于栈上的那个.")
   (P "这是一个严重的问题, 因为编译器不可能察觉延续何时会被创建或者调用, 以及何时不会被创建. "
      "这意味着需要某种运行时的簿记来支持赋值, 从而减慢赋值并引起额外的存储开销 (可能是在堆中). 这个问题的解决方案在"
      (SecRef "4.5") "中给出.")
   (SSec "4.3.2" "翻译和求值")
   (P "新的编译器和虚拟机必须将参数的值放入调用帧并支持延续, 但是它们不支持第一级函数, 赋值或者优化的尾调用. "
      "既然这个设计是" (SecRef "4.1") "和" (SecRef "4.2")
      "的设计的合并, 那么编译器和虚拟机可以通过合并来自这两节的编译器和虚拟机来产生, 这应该并不令人惊讶.")
   (P "这些编译器和虚拟机已经有了一些共同的特征: 栈的本质结构, 以及为诸如常量和" (Code "if")
      "表达式这样的简单表达式所生成的代码. 新的系统保持了这些相似之处, 从" (SecRef "4.1")
      "的代码中取得将参数和静态链压入栈中的代码, 并从" (SecRef "4.2")
      "的代码中取得创建和调用延续的代码. 对第一级函数, 赋值和尾调用的支持被完全略去了.")
   (P "在编译器和虚拟机的代码中, 有一件事情可能并不显然, 即函数" (Code "continuation")
      "的代码相较于前一节略有改变, 以反映" (Code "return") "指令的改变:"
      (CodeB "(define continuation
  (lambda (s)
    (closure
     (list 'refer 0 0 (list 'nuate (save-stack s) '(return 0)))
     '())))")
      "如同在" (SecRef "4.1") "中那样, " (Code "return")
      "需要一个参数, 即除了动态链和下一表达式之外, 要从栈中移除的元素数目. 因为在" (Code "conti")
      "指令之前压入的帧既不包含参数也不包含静态链, 所以在这种情况下要移除的数目总是零. {译注: 原文说这个帧是由" (Code "conti")
      "指令压入的, 实际上压入它的是" (Code "frame") "指令.}")
   (P "以下是合并后的编译器和虚拟机的代码. 辅助函数如前面各节所定义 (" (Code "evaluate") "函数与" (SecRef "4.1") "的相同)."
      (CodeB "(define compile
  (lambda (x e next)
    (cond
      [(symbol? x)
       (compile-lookup x e
         (lambda (n m)
           (list 'refer n m next)))]
      [(pair? x)
       (record-case x
         [quote (obj)
          (list 'constant obj next)]
         [lambda (vars body)
          (list 'close
                (compile body
                         (extend e vars)
                         (list 'return (+ (length vars) 1)))
                next)]
         [if (test then else)
          (let ([thenc (compile then e next)]
                [elsec (compile else e next)])
            (compile test e (list 'test thenc elsec)))]
         [call/cc (x)
          (list 'frame
                next
                (list 'conti
                      (list 'argument
                            (compile x e '(apply)))))]
         [else
          (recur loop ([args (cdr x)]
                       [c (compile (car x) e '(apply))])
            (if (null? args)
                (list 'frame next c)
                (loop (cdr args)
                      (compile (car args)
                               e
                               (list 'argument c)))))])]
      [else
       (list 'constant x next)])))")
      (CodeB "(define VM
  (lambda (a x e s)
    (record-case x
      [halt () a]
      [refer (n m x)
       (VM (index (find-link n e) m) x e s)]
      [constant (obj x)
       (VM obj x e s)]
      [close (body x)
       (VM (closure body e) x e s)]
      [test (then else)
       (VM a (if a then else) e s)]
      [conti (x)
       (VM (continuation s) x e s)]
      [nuate (stack x)
       (VM a x e (restore-stack stack))]
      [frame (ret x)
       (VM a x e (push ret (push e s)))]
      [argument (x)
       (VM a x e (push a s))]
      [apply ()
       (record a (body link)
         (VM a body s (push link s)))]
      [return (n)
       (let ([s (- s n)])
         (VM a (index s 0) (index s 1) (- s 2)))])))"))
   (Sec "4.4" "显示闭包")
   (P "第一级函数造成了与延续类似的问题, 因为闭包的存在可能会要求保持某些原本不必要的信息. "
      "对于延续而言, 这个信息是从延续的那一点开始的整条动态链条, 以及包含着在继续时可能需要的变量绑定的静态链条. "
      "对于闭包而言, 所保持的信息量要小得多; 只需要一条静态链条, 而并不需要动态链条.")
   (P "出于这个原因, 像创建延续时所做的那样简单地复制整个栈, 会是极其低效的. "
      "转而, 本节描述了一种只保持该函数所需要的特定静态链条 (实际上, 只保持特定的值) 的策略. 它引入了一种新的函数对象, 即"
      (Em "显示闭包") " (display closure). 这种对象的创建和维护类似于在更加传统的块结构语言的实现中" (Em "显示表")
      " (display) 的创建和维护.")
   (P "本节提供了关于显示表的使用的背景信息, 然后描述显示闭包以及它是如何被创建和维护的, 最后以新的编译器和虚拟机作结.")
   (SSec "4.4.1" "显示表")
   (P "在具有深度嵌套的函数定义和块的程序中, 通过遍历静态链来访问一个特定的块的自由变量可能是低效的. "
      "对静态链的遍历在每个块层次上都需要一次额外的内存引用. 有时会使用显示表来改进自由变量的访问 " (Cites "Ran64")
      ". 显示表是显示指针的一个数组, 每个显示指针存放着当前静态链条中一个帧的地址. "
      "因为显示指针通常被存放在机器寄存器或者高速内存之中, 所以通常会对程序的最大嵌套层次施加限制. "
      "编译器强制施行这个限制; 它根据程序的结构确定嵌套层次, 以及要专门用于每个块的显示指针.")
   (P "当指向每个帧的指针都处于索引寄存器之中时, 对任何变量的访问至多需要一次内存引用来将显示指针带入寄存器 (如果它处于内存之中), "
      "以及一次内存引用来访问值, 即以其相对于帧的位置对显示指针进行索引. "
      "进入块时的开销是极小的: 至多一次内存引用, 以将当前帧的地址存储到显示指针之中.")
   (P "对于显示表的方法来说, 静态链不再是需要的, 因为相同的链接信息在显示指针的集合中得到维护. "
      "因此, 在进入块时初始化显示指针的代价, 就由所避免的将静态链保存在帧中的代价抵偿了.")
   (P "在存在泛函的情况下, 显示表的方法并不容易得到支持. 显示表通常通过对当前显示表的增量改变来维护, 即初始化一个新的显示指针. "
      "但是, 泛函可能是以一集完全不同的显示指针创建的. 泛函必须保持整个集合, 并在执行之前恢复它.")
   (SSec "4.4.2" "创建显示闭包")
   (P "在显示表的方法中, 每个显示元素都是一个指向静态链条中的一个调用帧的指针. 设想, 转而每个显示元素都是一个指向静态链条的某个调用帧中的一个特定"
      (Em "值") "的指针. 这可能会需要更多或者更少的显示元素, 因为当前块可能会需要静态链条的每个调用帧中的零个, "
      "一个或者更多个变量. 在实践中, 一个特定的块很少会使用外层块中的超过少数几个自由变量, 正如块的嵌套很少会很深, "
      "所以在这两种情况下所需要的显示元素的数目通常都是小的.")
   (P "维护指向特定值的指针的一个优点是, 在沿着适当的指针来到值之后不需要进行索引. "
      "对于通常的显示表方法而言, 在沿着指针行进之后, 需要一次索引操作来在调用帧中找到值, 因为指针指向的是调用帧而非值.")
   (P "将这再推进一步, 设想系统并不在显示表中维护一集指向值的指针, 而是维护一集实际的" (Em "值")
      ". {原注: 这预设了值不会改变, 除非作出某种安排以将改变后的值从显示表写回到栈上原来的位置. "
      "这是将对于赋值的支持推迟到本章后面的原因之一.} 这会节省指针的解引用以及索引操作. "
      "此外, 如果一个特定的块所需要的值都存储在显示表之中, 那么就没有必要在栈上保持静态链条了! "
      "这正是支持第一级函数所需要的, 因为第一级函数可能会比创建它们的代码活得更久.")
   (P "使用这个想法, 前一节的系统可以被修改以处理第一级函数, 即通过创建和维护" (Em "显示闭包")
      "来取代简单的泛函. 显示闭包包含该函数的每个自由变量的值的一个副本, 以及该函数本身的代码. "
      "也就是说, 值的集合 (其可以保存在一个类似于向量的结构之中) 取代了泛函中所保存的静态链, 或者先前各节的闭包中所保存的环境.")
   (P "为了确切地看到显示闭包是什么样子的, 考虑由以下表达式定义的函数:"
      (CodeB "(lambda (x) (lambda (f) (f x)))")
      "如果它被应用于符号" (Code "a") ", 那么结果会是一个看起来像这样的显示闭包:"
      (Cells "code" "a")
      "其中" (Code "code") "表示" (Code "(lambda (f) (f x))") "的代码. 这段代码会通过在它自己的闭包中查找第二个元素 "
      "(第一个, 也是唯一的自由变量的值) 来访问" (Code "x") ".")
   (P "类似地, 对于由以下表达式定义的函数"
      (CodeB "(lambda (x y) (lambda (f) (f x y)))")
      "将其应用于符号" (Code "a") "和" (Code "b") ", 结果会是一个看起来像这样的显示闭包:"
      (Cells "code" "a" "b")
      "在这里, " (Code "code") "会通过查看其闭包的第二个元素来访问" (Code "x") ", 并通过查看其闭包的第三个元素来访问"
      (Code "y") ".")
   (P "为了创建显示闭包, 编译器有必要计算该函数的自由变量的集合, 并生成收集这些变量的值且将它们存储在闭包中的代码. "
      "本节的剩余部分呈现了一个计算函数的自由变量的简单算法, 以及一个实现修改后的模型的新的编译器和虚拟机.")
   (SSec "4.4.3" "寻找自由变量")
   (P "计算表达式的自由变量的集合意味着找出在该表达式之内被引用但是没有被绑定的变量的集合. "
      "做到这一点的一种方法是遍历该表达式及其嵌套的子表达式, 记住由外围的" (Code "lambda")
      "表达式所绑定的变量的集合. 任何被引用且不在这个集合之中的变量都是自由变量.")
   (P "以下函数" (Code "find-free") "使用这个简单的算法, 在给定初始的绑定变量集合" (C 'b) "的情况下, 返回表达式" (C 'x)
      "的自由变量的集合. 因为它必须递归地下降到输入表达式之中, 所以它必须识别每种类型的句法形式: 变量, " (Code "quote")
      "表达式, " (Code "lambda") "表达式, " (Code "if") "表达式, " (Code "call/cc") "表达式, 应用, 以及常量."
      (CodeB "(define find-free
  (lambda (x b)
    (cond
      [(symbol? x) (if (set-member? x b) '() (list x))]
      [(pair? x)
       (record-case x
         [quote (obj) '()]
         [lambda (vars body)
          (find-free body (set-union vars b))]
         [if (test then else)
          (set-union (find-free test b)
                     (set-union (find-free then b)
                                (find-free else b)))]
         [call/cc (exp) (find-free exp b)]
         [else
          (recur next ([x x])
            (if (null? x)
                '()
                (set-union (find-free (car x) b)
                           (next (cdr x)))))])]
      [else '()])))")
      "当输入表达式是变量时, 自由变量的集合要么是空表 (空集), 要么是包含该变量的列表 (集合), 这取决于该变量是否出现在绑定变量的集合"
      (C 'b) "之中. 在所有其他情况下, 自由变量的集合是在输入表达式的子表达式 (如果有的话) 之中找到的自由变量的并. 对于"
      (Code "lambda") "表达式而言, 这就是在体中递归地找到的自由变量的集合; 在递归时, 该" (Code "lambda")
      "表达式的形式参数被添加到绑定变量的集合之中.")
   (P (Code "find-free") "采用了一对辅助函数, " (Code "set-member?") "和" (Code "set-union")
      ", 它们实现了列表上的集合成员判断和集合的并操作. 它们的定义是直接的, 但是出于完整性还是在下面给出, "
      "连同下一节所需要的少数几个其他定义."
      (CodeB "(define set-member?
  (lambda (x s)
    (cond
      [(null? s) '()]
      [(eq? x (car s)) 't]
      [else (set-member? x (cdr s))])))") (CodeB "(define set-cons
  (lambda (x s)
    (if (set-member? x s)
        s
        (cons x s))))") (CodeB "(define set-union
  (lambda (s1 s2)
    (if (null? s1)
        s2
        (set-union (cdr s1) (set-cons (car s1) s2)))))") (CodeB "(define set-minus
  (lambda (s1 s2)
    (if (null? s1)
        '()
        (if (set-member? (car s1) s2)
            (set-minus (cdr s1) s2)
            (cons (car s1) (set-minus (cdr s1) s2))))))") (CodeB "(define set-intersect
  (lambda (s1 s2)
    (if (null? s1)
        '()
        (if (set-member? (car s1) s2)
            (cons (car s1) (set-intersect (cdr s1) s2))
            (set-intersect (cdr s1) s2)))))"))
   (SSec "4.4.4" "翻译")
   (P "支持显示闭包的编译器必须确定每个" (Code "lambda")
      "表达式的自由变量, 生成适当的变量引用以收集这些变量的值, 并将这些值存储在显示闭包之中. "
      "另外, 它必须处理对于两种类型的变量的引用: 当前调用帧局部的变量, 以及存储在活跃函数的显示闭包中的变量.")
   (P "编译器的代码如下所示. 它采用了以上所定义的函数" (Code "find-free") "来找出" (Code "lambda")
      "表达式的自由变量. 编译器及其剩余的辅助函数在代码之后解释."
      (CodeB "(define compile
  (lambda (x e next)
    (cond
      [(symbol? x) (compile-refer x e next)]
      [(pair? x)
       (record-case x
         [quote (obj) (list 'constant obj next)]
         [lambda (vars body)
          (let ([free (find-free body vars)])
            (collect-free free e
              (list 'close
                    (length free)
                    (compile body
                             (cons vars free)
                             (list 'return
                                   (length vars)))
                    next)))]
         [if (test then else)
          (let ([thenc (compile then e next)]
                [elsec (compile else e next)])
            (compile test e (list 'test thenc elsec)))]
         [call/cc (x)
          (list 'frame
                next
                (list 'conti
                      (list 'argument
                            (compile x e '(apply)))))]
         [else
          (recur loop ([args (cdr x)]
                       [c (compile (car x) e '(apply))])
            (if (null? args)
                (list 'frame next c)
                (loop (cdr args)
                      (compile (car args)
                               e
                               (list 'argument c)))))])]
      [else (list 'constant x next)])))")
      "最重要的改变在于对" (Code "lambda") "表达式的处理. 在调用" (Code "find-free") "以找出" (Code "lambda")
      "表达式的自由变量之后, 编译器使用函数" (Code "collect-free") " (如下所示) 来收集这些变量, 以便包括在闭包之中. "
      (Code "collect-free") "安排将每个自由变量的值依次压入栈中 (使用" (Code "argument") "指令):"
      (CodeB "(define collect-free
  (lambda (vars e next)
    (if (null? vars)
        next
        (collect-free (cdr vars) e
          (compile-refer (car vars) e
            (list 'argument next))))))")
      "辅助函数" (Code "compile-refer") "被编译器用于变量引用, 也被" (Code "collect-free")
      "用于收集自由变量的值. 变量引用比之前的编译器中略微更加复杂, 因为变量既可能在栈上的当前调用帧中找到, "
      "也可能在当前函数的闭包中找到. " (Code "compile-refer") "采用了函数" (Code "compile-lookup") ", 其类似于前一节的"
      (Code "compile-lookup") ". 主要的不同之处在于, 这个版本接受两个" (Code "return")
      "参数, 一个用于它找到局部变量时, 一个用于自由变量, 并且这个版本只需要查看两个层次; "
      "一个变量要么在局部变量的列表之中, 要么在自由变量的列表之中. 编译时环境是一个序对, 其" (Code "car")
      "是局部变量的列表, 而其" (Code "cdr") "是自由变量的列表."
      (CodeB "(define compile-refer
  (lambda (x e next)
    (compile-lookup x e
      (lambda (n) (list 'refer-local n next))
      (lambda (n) (list 'refer-free n next)))))")
      (CodeB "(define compile-lookup
  (lambda (x e return-local return-free)
    (recur nxtlocal ([locals (car e)] [n 0])
      (if (null? locals)
          (recur nxtfree ([free (cdr e)] [n 0])
            (if (eq? (car free) x)
                (return-free n)
                (nxtfree (cdr free) (+ n 1))))
          (if (eq? (car locals) x)
              (return-local n)
              (nxtlocal (cdr locals) (+ n 1)))))))")
      "这个编译器生成了数个新的或者修改过的指令; 接下来将这些指令与新的虚拟机一起描述.")
   (SSec "4.4.5" "求值")
   (P "两条新的指令, " (Code "refer-local") "和" (Code "refer-free") ", 替换了由之前的虚拟机所实现的" (Code "refer")
      "指令. 它们是仅有的新指令. 另外, " (Code "close") ", " (Code "frame") "和" (Code "return")
      "指令需要修改. 为了支持从活跃函数的闭包之中引用自由变量, 需要一个额外的虚拟机寄存器" (C 'c)
      ". (此外, 既然环境现在部分地存储在当前调用帧之中, 部分地存储在当前闭包之中, 旧的" (C 'e) "寄存器就被重新命名为"
      (C 'f) ", 代表" (Q "帧") " (frame).)")
   (P "以下是新的或者修改过的指令的总结:")
   (P (C '(refer-local n x)) "这条指令将存储在当前调用帧" (C 'f) "中的第" (C 'n) "个参数的值加载到累积器之中.")
   (P (C '(refer-free n x)) "这条指令将存储在当前闭包" (C 'c) "中的第" (C 'n) "个自由变量的值加载到累积器之中.")
   (P (C '("close" n body x)) "闭包现在是包含函数体以及该函数的自由变量的值的向量; 这条指令由" (C 'body) "和栈顶的" (C 'n)
      "个条目构建这个向量, 并将其放入累积器之中.")
   (P (C '(frame ret x)) "这条指令现在保存当前闭包" (C 'c) "和当前帧指针" (C 'f) ", 而不只是帧指针.")
   (P (C '(return n)) "这条指令现在恢复闭包和帧指针, 而不只是帧指针.")
   (P "以下是虚拟机的代码:"
      (CodeB "(define VM
  (lambda (a x f c s)
    (record-case x
      [halt () a]
      [refer-local (n x)
       (VM (index f n) x f c s)]
      [refer-free (n x)
       (VM (index-closure c n) x f c s)]
      [constant (obj x)
       (VM obj x f c s)]
      [close (n body x)
       (VM (closure body n s) x f c (- s n))]
      [test (then else)
       (VM a (if a then else) f c s)]
      [conti (x)
       (VM (continuation s) x f c s)]
      [nuate (stack x)
       (VM a x f c (restore-stack stack))]
      [frame (ret x)
       (VM a x f c (push ret (push f (push c s))))]
      [argument (x)
       (VM a x f c (push a s))]
      [apply ()
       (VM a (closure-body a) s a s)]
      [return (n)
       (let ([s (- s n)])
         (VM a (index s 0) (index s 1) (index s 2) (- s 3)))])))"))
   (P "辅助函数" (Code "closure")
      "负责构建表示显示闭包的向量. 它构建一个具有适当长度的向量, 将函数体的代码放入第一个向量槽位, "
      "并将在栈上找到的自由变量的值放入剩余的槽位:"
      (CodeB "(define closure
  (lambda (body n s)
    (let ([v (make-vector (+ n 1))])
      (vector-set! v 0 body)
      (recur f ([i 0])
        (unless (= i n)
          (vector-set! v (+ i 1) (index s i))
          (f (+ i 1))))
      v)))"))
   (P "函数" (Code "closure-body") "和" (Code "index-closure") "引用显示闭包的体或者参数值. {译注: 这里的参数值实际上指的是自由变量的值.} " (Code "index-closure") "类似于"
      (Code "index") ", 后者相对于栈指针引用栈的一个给定元素:"
      (CodeB "(define closure-body
  (lambda (c)
    (vector-ref c 0)))")
      (CodeB "(define index-closure
  (lambda (c n)
    (vector-ref c (+ n 1))))"))
   (P "剩余的辅助函数相较于之前的虚拟机没有改变. {译注: 事实并非如此, 函数" (Code "continuation") "也需要相应地改变, 因为"
      (Code "closure") "的参数已经不同, 并且" (Code "refer") "指令也不复存在. 可以将其定义为"
      (CodeB "(define continuation
  (lambda (s)
    (closure
     (list 'refer-local 0
           (list 'nuate (save-stack s) '(return 0)))
     0
     s)))")
      "我们以这个定义对本节以及" (SecRef "4.5") "的系统进行了测试, 它们工作正常.}")
   (P "最后, " (Code "evaluate") "函数编译输入表达式, 并以累积器" (C 'a) "中的空表, 下一表达式寄存器" (C 'x)
      "中的编译后的表达式, 当前帧" (C 'f) "和栈指针" (C 's) "的默认指针值" (Code "0") ", 以及当前闭包" (C 'c)
      "的空表来调用虚拟机 (因为任何正确编译的程序都不会有任何自由变量, 所以当前闭包的初始值" (Code "()") "从不会被引用):"
      (CodeB "(define evaluate
  (lambda (x)
    (VM '() (compile x '() '(halt)) 0 '() 0)))"))
   (Sec "4.5" "支持赋值")
   (P "真正的栈的引入 (" (SecRef "4.2") ") 要求为每个延续制作栈的一个副本. 当绑定被放置在栈上而非环境之中时 ("
      (SecRef "4.3") "), 这意味着每当创建延续时, 存储在被复制的栈上的绑定就会存储在 (至少) 两处. "
      "此外, 随着显示闭包的加入 (" (SecRef "4.4") "), 每当创建闭包时, 自由变量的绑定都会被复制. "
      "因此, 每个变量都可能出现在栈上, 出现在一个或者更多个保存的栈 (延续) 之中, 以及出现在一个或者更多个闭包之中.")
   (P "只要变量没有被赋值, 变量绑定的多个副本就不会引起问题. 然而, 如果变量被赋值, 那么该变量绑定的每个副本都必须被更新. "
      "一般说来, 在编译时确定包含一个特定的变量绑定的闭包和延续的集合是不可能的. "
      "因此, 需要运行时的簿记和查找来跟踪并更新绑定, 而这种机制的开销很可能比使用环境更加昂贵. "
      "此外, 运行时的簿记会需要某种堆分配来存放一集指向持有每个变量绑定的副本的闭包和延续的指针. "
      "既然目标之一是减少堆分配以及变量访问 (包括赋值) 的时间, 那么这个解决方案很可能会比堆分配更糟.")
   (P "另一方面, 对于所有变量都使用环境看起来是浪费的, 因为大多数Scheme变量从不会被赋值. 这里所采取的解决方案是为每个被赋值的变量, "
      "并且仅为被赋值的变量, 引入一个" (Em "盒子")
      ", 即在堆中分配的单单元对象. 指向这个盒子的指针取代了值, 存储在栈上的调用帧之中; 盒子的内容才是值. "
      "当延续或者显示闭包被创建时, 被复制的正是这个指针. 这允许变量的值被调用帧, 任何栈的副本, 以及任何显示闭包所共享, "
      "而只有每个值一个单元这一可能的最小的额外分配开销.")
   (P "幸运的是, 因为词法作用域, 编译器可以为每个变量确定它是否可能会被赋值, 正如它能够知道该变量在一个特定的函数中是否是自由的, "
      "或者代码中一个特定的出现指的是哪个变量. 它可以通过分析每个变量的作用域之内的" (Code "set!")
      "表达式来确定这一点. 如果事情不是如此, 那么系统在变量实际被赋值之前都不能确定它可能会被赋值, 而到了那时可能就太迟了. "
      "换言之, 系统将不得不持悲观态度, 为所有的变量分配盒子.")
   (P "当变量绑定被放置在环境中时, 负责创建包含参数值的环境肋骨的是发起调用的例程, 而不是被调用的函数. "
      "然而, 一般说来, 调用者不可能知道被调用函数的参数中的哪些 (如果有的话) 可能会被该函数赋值, "
      "所以调用者不能负责对被赋值的变量装盒. 转而, 被调用的函数自身必须为每个可能会被赋值的参数创建一个盒子, "
      "并将参数的值放入这个盒子之中. 因此, 函数调用的运作如同之前的系统; 参数在帧头之后被压入栈中, 而控制被传递给该函数. "
      "一旦控制到达该函数, 但是在它开始执行其体之前, 该函数分配盒子.")
   (P "对于未装盒 (未被赋值) 的变量, 变量引用没有改变. 对于装盒 (被赋值) 的变量, 唯一的不同之处是一层额外的间接, "
      "因为存储在调用帧或者闭包中的条目是指向变量的值的指针, 而不是值本身.")
   (P "在创建闭包时, 对自由变量的收集没有改变, 即便对于装盒的变量也是如此. 既然闭包必须拥有盒子而非值, 那么就不需要间接.")
   (P "盒子的使用在某些方面类似于按引用调用的参数传递. 对于按引用调用, 发起调用的函数传递指向每个参数的指针, "
      "而非每个参数的值 (就像在按值调用中那样). 相似之处在于, 在两种情况下, 值都通过间接的内存引用获得, "
      "并且在两种情况下, 其意图都是允许共享对变量的赋值. 然而, 对于按引用调用, 值通常保存在栈位置之中, 而非堆中 "
      "(至少在传统的块结构语言实现中如此). 此外, 引用, 或者说指针, 由发起调用的函数生成, 而不像装盒的变量那样由被调用的函数生成.")
   (P "Cardelli的ML实现 " (Cites "Car83" "Car84")
      " 使用了本质上与显示闭包相同的对象来支持第一级函数, 但是并不支持变量赋值. 赋值不是ML语言的一部分. 然而, ML语言的确有一种"
      (Em "引用单元") " (ref cell) 数据类型, 程序员可以显式地使用它, 其方式与这里由系统使用盒子的方式相同. "
      "事实上, 可以使用预处理器来插入执行对被赋值的变量装盒和拆盒的代码; 这种方法被用于T (Scheme的一个方言) 的Yale "
      (Q "Orbit") "编译器之中 " (Cites "Kra86") ".")
   (P "关于盒子, 延续和闭包的一种潜在改进是足够重要的, 值得在这里提及, 尽管它并不容易应用于Scheme. "
      "如果在一个特定的被赋值的变量活跃时 (也就是说, 在运行处于该变量作用域之内的代码时), 不可能获得延续, "
      "并且不可能创建引用或者赋值该变量的闭包, 那么就没有必要为该变量创建盒子. "
      "如果没有编译器的大量分析, 第一个条件是否被满足并不容易确定; 任何对于处于该变量作用域之外的代码的函数调用都潜在地会导致延续的创建. "
      "另一方面, 第二个条件通过查看处于该变量作用域之内的每个" (Code "lambda")
      "表达式的自由变量的列表就能够容易地检查. 支持第一级函数和赋值但是不支持延续的语言 (诸如Common Lisp) 的实现能够从这种优化中获益; "
      "创建盒子的标准不仅是变量被赋值, 而且还有它在某个可能会为之创建闭包的函数中自由地出现.")
   (SSec "4.5.1" "翻译")
   (P "为了支持装盒的变量, 对编译器作出的最有趣的改变涉及找出" (Code "lambda")
      "表达式中被赋值的变量, 并为这些变量生成盒子. 寻找" (Code "lambda")
      "表达式的被赋值的变量与寻找表达式的自由变量是类似的问题. 以下函数" (Code "find-sets") "查找对于变量集合" (C 'v)
      "中任意变量的赋值. 它返回" (C 'v) "中被赋值的变量的集合."
      (CodeB "(define find-sets
  (lambda (x v)
    (cond
      [(symbol? x) '()]
      [(pair? x)
       (record-case x
         [quote (obj) '()]
         [lambda (vars body)
          (find-sets body (set-minus v vars))]
         [if (test then else)
          (set-union (find-sets test v)
                     (set-union (find-sets then v)
                                (find-sets else v)))]
         [set! (var x)
          (set-union (if (set-member? var v) (list var) '())
                     (find-sets x v))]
         [call/cc (exp) (find-sets exp v)]
         [else
          (recur next ([x x])
            (if (null? x)
                '()
                (set-union (find-sets (car x) v)
                           (next (cdr x)))))])]
      [else '()])))")
      (Code "find-sets") "的实现在两个主要的方面不同于" (Code "find-free") "的实现. 第一个不同之处是" (Code "find-sets")
      "搜索赋值, 而非引用. 另一个是" (Code "find-sets") "只查找包含在其第二个参数" (C 'v) "之中的变量, 而"
      (Code "find-free") "查找不在它的集合参数之中的变量. {译注: 原文说的是" (Code "find-free") "查找不在" (C 'v)
      "中的变量, 而该函数的这个参数实际上名为" (C 'b) ".} (本节后面所给出的" (Code "find-free")
      "的定义与先前所给出的定义只有略微的不同, 即将" (Code "set!") "表达式加入到它必须遍历的表达式的集合之中.)")
   (P "一旦编译器确定了" (Code "lambda") "表达式的参数的哪个子集会被赋值, 它就必须生成为这些参数创建盒子的代码. 以下函数"
      (Code "make-boxes") "由被赋值的变量的列表 (" (C 'sets) ") 和参数的列表 (" (C 'vars) ") 来生成这种代码:"
      (CodeB "(define make-boxes
  (lambda (sets vars next)
    (recur f ([vars vars] [n 0])
      (if (null? vars)
          next
          (if (set-member? (car vars) sets)
              (list 'box n (f (cdr vars) (+ n 1)))
              (f (cdr vars) (+ n 1)))))))")
      "变量" (C 'n) "对参数进行计数; 参数的编号由" (Code "box")
      "指令用来访问正确的栈位置 (见后面所给出的对于虚拟机指令的描述).")
   (P "以下是编译器的代码. 尚未描述的主要改变是增加了参数" (C 's)
      ", 其告诉编译器哪些自由变量被赋值, 以及在编译变量引用, 变量赋值和" (Code "lambda")
      "表达式时对这个参数的使用和维护. 略微修改过的辅助函数" (Code "find-free") "展示如下, 而辅助函数" (Code "compile-refer")
      "和" (Code "compile-lookup") "与前一节所给出的那些相同."
      (CodeB "(define compile
  (lambda (x e s next)
    (cond
      [(symbol? x)
       (compile-refer x e
         (if (set-member? x s)
             (list 'indirect next)
             next))]
      [(pair? x)
       (record-case x
         [quote (obj) (list 'constant obj next)]
         [lambda (vars body)
          (let ([free (find-free body vars)]
                [sets (find-sets body vars)])
            (collect-free free e
              (list 'close
                    (length free)
                    (make-boxes sets vars
                      (compile body
                               (cons vars free)
                               (set-union
                                sets
                                (set-intersect s free))
                               (list 'return (length vars))))
                    next)))]
         [if (test then else)
          (let ([thenc (compile then e s next)]
                [elsec (compile else e s next)])
            (compile test e s (list 'test thenc elsec)))]
         [set! (var x)
          (compile-lookup var e
            (lambda (n)
              (compile x e s (list 'assign-local n next)))
            (lambda (n)
              (compile x e s (list 'assign-free n next))))]
         [call/cc (x)
          (list 'frame
                next
                (list 'conti
                      (list 'argument
                            (compile x e s '(apply)))))]
         [else
          (recur loop ([args (cdr x)]
                       [c (compile (car x) e s '(apply))])
            (if (null? args)
                (list 'frame next c)
                (loop (cdr args)
                      (compile (car args)
                               e
                               s
                               (list 'argument c)))))])]
      [else (list 'constant x next)])))")
      (CodeB "(define find-free
  (lambda (x b)
    (cond
      [(symbol? x) (if (set-member? x b) '() (list x))]
      [(pair? x)
       (record-case x
         [quote (obj) '()]
         [lambda (vars body)
          (find-free body (set-union vars b))]
         [if (test then else)
          (set-union (find-free test b)
                     (set-union (find-free then b)
                                (find-free else b)))]
         [set! (var exp)
          (set-union (if (set-member? var b) '() (list var))
                     (find-free exp b))]
         [call/cc (exp) (find-free exp b)]
         [else
          (recur next ([x x])
            (if (null? x)
                '()
                (set-union (find-free (car x) b)
                           (next (cdr x)))))])]
      [else '()])))"))
   (SSec "4.5.2" "求值")
   (P "虚拟机支持数条新的指令, 描述如下:")
   (P (C '(indirect x)) (Code "indirect") "指令假定累积器是一个盒子, 并通过将该盒子的内容 (以" (Code "unbox")
      "获得) 放入累积器来执行间接. {原注: 也可以不增加" (Code "indirect") "指令, 而是增加两条新的引用指令, "
      (Code "refer-local-indirect") "和" (Code "refer-free-indirect") ", 因为" (Code "indirect")
      "只在变量引用之后使用. 这会导致一个更加高效但是不那么模块化的虚拟机.}")
   (P (C '("box" n x)) "这条指令分配一个新的盒子, 将距栈顶的第" (C 'n) "个元素 (从零开始) 放入该盒子, 并将这个盒子放回到第"
      (C 'n) "个槽位之中.")
   (P (C '(assign-local n x)) (Code "assign-local") "指令类似于" (Code "refer-local")
      "指令, 只是它将累积器存储到局部变量之中, 而非从局部变量加载累积器, 并且它总是进行间接 (使用" (Code "set-box!") ").")
   (P (C '(assign-free n x)) (Code "assign-free") "指令与" (Code "assign-local") "相同, 只是如同" (Code "refer-free")
      "那样, 它访问当前闭包而非栈.")
   (P "加入了这些新指令的虚拟机的代码如下所示:"
      (CodeB "(define VM
  (lambda (a x f c s)
    (record-case x
      [halt () a]
      [refer-local (n x)
       (VM (index f n) x f c s)]
      [refer-free (n x)
       (VM (index-closure c n) x f c s)]
      [indirect (x)
       (VM (unbox a) x f c s)]
      [constant (obj x)
       (VM obj x f c s)]
      [close (n body x)
       (VM (closure body n s) x f c (- s n))]
      [box (n x)
       (index-set! s n (box (index s n)))
       (VM a x f c s)]
      [test (then else)
       (VM a (if a then else) f c s)]
      [assign-local (n x)
       (set-box! (index f n) a)
       (VM a x f c s)]
      [assign-free (n x)
       (set-box! (index-closure c n) a)
       (VM a x f c s)]
      [conti (x)
       (VM (continuation s) x f c s)]
      [nuate (stack x)
       (VM a x f c (restore-stack stack))]
      [frame (ret x)
       (VM a x f c (push ret (push f (push c s))))]
      [argument (x)
       (VM a x f c (push a s))]
      [apply ()
       (VM a (closure-body a) s a s)]
      [return (n)
       (let ([s (- s n)])
         (VM a (index s 0) (index s 1) (index s 2) (- s 3)))])))"))
   (P "最后, " (Code "evaluate") "函数略有改变, 以将表示空集的初始值" (Code "()")
      "作为被赋值的自由变量的集合传递给编译器:"
      (CodeB "(define evaluate
  (lambda (x)
    (VM '() (compile x '() '() '(halt)) 0 '() 0)))"))
   (Sec "4.6" "尾调用")
   (P "前一章的基于堆的模型通过简单地避免为尾调用创建新的帧来优化尾调用. 本质上相同的机制可以在这里采用. "
      "然而, 因为除了其他的帧信息之外, 变量绑定也存储在栈上, 所以这些变量绑定必须被移除. "
      "这并不像看上去那样直接, 因为只要绑定仍然可能被引用 (例如, 被在该绑定的作用域之内创建的函数引用), 就不能移除它们.")
   (P "在采用静态链, 从而需要存放在当前帧之上的一个或者更多个帧中的自由变量绑定的实现中, "
      "可能一个变量必须在其帧不再被需要之后很久仍然存放在栈上. 因此, 某些尾调用不能被优化. "
      "一般说来, 如果有任何可能被调用的例程会返回到发起调用的例程的变量的作用域之中, 那么发起调用的例程的调用帧就必须留在栈上. "
      "作为参数传递的泛函可能会允许这样的返回发生, 即便最初的调用是对于定义在当前作用域之外的函数的.")
   (P "然而, 在没有嵌套函数声明的简单块结构语言 (诸如C) 中, 优化所有的尾调用是可能的, "
      "因为尾调用永远不可能返回到发起调用的函数的变量的作用域之中. 如果嵌套的块所引入的变量就像通常所做的那样被放置在当前帧之内, "
      "那么它们就不会造成问题. 此外, 如果嵌套的块被认为是没有参数的函数的应用, 那么这些应用从不会被认为是尾调用.")
   (P "采用显示闭包的实现能够在控制因尾调用离开一个函数时立即释放存放着该函数的参数的栈位置, "
      "因为不可能通过所涉及的特定的栈位置进行引用. 即便如此, 一般说来在尾调用的参数被求值并放置到栈上之前, "
      "变量绑定还是不能被释放. 因此, 要释放的栈位置最终处于栈上比参数更低的地方; 为了完全释放存储, 移位是必要的.")
   (SSec "4.6.1" "对参数移位")
   (P "帧头 (由虚拟机中的" (Code "frame") "指令压入) 由 (a) 调用者的显示闭包, (b) 调用者的帧指针, 以及 (c) "
      "该调用之后要执行的下一表达式构成. 这些信息都不依赖于被调用的函数. 如果我们将尾调用看成是跳转而非调用, "
      "那么容易看出, 当被调用的函数尾调用 (跳转至) 一个新的函数时, 这些信息都不需要改变. 因此, "
      "在这个系统中, 就像在前一章的系统中那样, 尾调用并不重新构建帧, 而是将既有的帧留在栈上.")
   (P "然而, 正如以上所提及的, 在尾调用即将执行之前, 发起调用的函数的参数仍然在栈上, 处于要被调用的函数的参数的下方. "
      "例如, 考虑以下的Scheme表达式:"
      (CodeB "(let ([g (lambda (x) x)])
  (let ([f (lambda (x y) (g y))])
    (h (f 'a 'b))))")
      "这个表达式创建了名为" (Code "f") "和" (Code "g") "的函数. 函数" (Code "f") "调用" (Code "g")
      ", 并返回该调用的值; 这是一个尾调用. 对" (Code "f") "的调用被用作传给" (Code "h") "的参数, 而" (Code "h")
      "必须在这个表达式之外定义. 因为其值被发起调用的代码直接使用, 所以对" (Code "f") "的调用不是尾调用.")
   (P "当" (Code "f") "在最内层的" (Code "let") "表达式的体中被调用时, 栈顶的前几个条目会如下所示:"
      (Stack (Span (Code "a") ", " (Code "f") "的第一个参数")
             (Span (Code "b") ", " (Code "f") "的第二个参数")
             (Span "对" (Code "f") "的调用之后的下一表达式")
             (Span (Code "f") "的调用者的帧指针")
             (Span (Code "f") "的调用者的显示闭包"))
      "在对" (Code "g") "的尾调用即将发生之前, 传给" (Code "g") "的参数也已经被添加:"
      (Stack (Span (Code "b") ", " (Code "g") "的第一个参数")
             (Span (Code "a") ", " (Code "f") "的第一个参数")
             (Span (Code "b") ", " (Code "f") "的第二个参数")
             (Span "对" (Code "f") "的调用之后的下一表达式")
             (Span (Code "f") "的调用者的帧指针")
             (Span (Code "f") "的调用者的显示闭包"))
      "然而, 当" (Code "g") "获得控制时, 栈应该存放着传给" (Code "g") "的参数以及帧头, 而不存放传给" (Code "f")
      "的参数, 由于对" (Code "g") "的调用是尾调用, 它们不再是需要的:"
      (Stack (Span (Code "b") ", " (Code "g") "的第一个参数")
             (Span "对" (Code "f") "的调用之后的下一表达式")
             (Span (Code "f") "的调用者的帧指针")
             (Span (Code "f") "的调用者的显示闭包"))
      "完成这个改变的最直接的方法是将被调用函数的参数移位以覆盖发起调用的函数的参数, 同时从栈指针中减去所移除的参数的数目.")
   (P "注意在压入参数之前压入帧头这个看似任意的决定在这里是如何得到回报的. 如果帧头信息在参数之后, 即恰好在调用之前压入, "
      "那么它最终会处于旧的参数和新的参数之间, 而重新安排会更加复杂:"
      (Stack (Span (Code "b") ", " (Code "g") "的第一个参数")
             (Span "对" (Code "f") "的调用之后的下一表达式")
             (Span (Code "f") "的调用者的帧指针")
             (Span (Code "f") "的调用者的显示闭包")
             (Span (Code "a") ", " (Code "f") "的第一个参数")
             (Span (Code "b") ", " (Code "f") "的第二个参数"))
      "给定这种栈布局, 就有必要在对参数移位时保存帧信息, 或者执行不止一次移位, "
      "除非传给被调用函数的参数数目与传给发起调用的函数的参数数目相同 (就像在递归的尾调用, 即直接尾递归的情况下那样).")
   (SSec "4.6.2" "翻译")
   (P "为了优化尾调用而对编译器作出的改变只影响" (Code "call/cc")
      "和应用的代码. 在两种情况下, 所生成的代码都必须在两个方面对于尾调用敏感: 首先, 对于尾调用, 不生成" (Code "frame")
      "指令, 其次, 对于尾调用, 生成" (Code "shift") "指令以将新的参数移位以覆盖旧的参数. 这些改变展示在以下的新编译器中:"
      (CodeB "(define compile
  (lambda (x e s next)
    (cond
      [(symbol? x)
       (compile-refer x e
         (if (set-member? x s)
             (list 'indirect next)
             next))]
      [(pair? x)
       (record-case x
         [quote (obj) (list 'constant obj next)]
         [lambda (vars body)
          (let ([free (find-free body vars)]
                [sets (find-sets body vars)])
            (collect-free free e
              (list 'close
                    (length free)
                    (make-boxes sets vars
                      (compile body
                               (cons vars free)
                               (set-union
                                sets
                                (set-intersect s free))
                               (list 'return (length vars))))
                    next)))]
         [if (test then else)
          (let ([thenc (compile then e s next)]
                [elsec (compile else e s next)])
            (compile test e s (list 'test thenc elsec)))]
         [set! (var x)
          (compile-lookup var e
            (lambda (n)
              (compile x e s (list 'assign-local n next)))
            (lambda (n)
              (compile x e s (list 'assign-free n next))))]
         [call/cc (x)
          (let ([c (list 'conti
                         (list 'argument
                               (compile x e s
                                        (if (tail? next)
                                            (list 'shift
                                                  1
                                                  (cadr next)
                                                  '(apply))
                                            '(apply)))))])
            (if (tail? next)
                c
                (list 'frame next c)))]
         [else
          (recur loop ([args (cdr x)]
                       [c (compile (car x) e s
                                   (if (tail? next)
                                       (list 'shift
                                             (length (cdr x))
                                             (cadr next)
                                             '(apply))
                                       '(apply)))])
            (if (null? args)
                (if (tail? next)
                    c
                    (list 'frame next c))
                (loop (cdr args)
                      (compile (car args)
                               e
                               s
                               (list 'argument c)))))])]
      [else (list 'constant x next)])))"))
   (SSec "4.6.3" "求值")
   (P "虚拟机所需要的唯一的新指令是下面所描述的" (Code "shift") "指令.")
   (P (C '(shift n m x)) (Code "shift") "指令将栈顶的" (C 'n) "个元素沿着栈向下移动" (C 'm) "个位置.")
   (P "移位由虚拟机所调用的函数" (Code "shift-args") "执行. 它将给定数目的值沿着栈向下移动, 并返回新的栈指针:"
      (CodeB "(define shift-args
  (lambda (n m s)
    (recur nxtarg ([i (- n 1)])
      (unless (&lt; i 0)
        (index-set! s (+ i m) (index s i))
        (nxtarg (- i 1))))
    (- s m)))"))
   (P "虚拟机代码的改变只有" (Code "shift") "指令的加入. 完整的代码展示如下:"
      (CodeB "(define VM
  (lambda (a x f c s)
    (record-case x
      [halt () a]
      [refer-local (n x)
       (VM (index f n) x f c s)]
      [refer-free (n x)
       (VM (index-closure c n) x f c s)]
      [indirect (x)
       (VM (unbox a) x f c s)]
      [constant (obj x)
       (VM obj x f c s)]
      [close (n body x)
       (VM (closure body n s) x f c (- s n))]
      [box (n x)
       (index-set! s n (box (index s n)))
       (VM a x f c s)]
      [test (then else)
       (VM a (if a then else) f c s)]
      [assign-local (n x)
       (set-box! (index f n) a)
       (VM a x f c s)]
      [assign-free (n x)
       (set-box! (index-closure c n) a)
       (VM a x f c s)]
      [conti (x)
       (VM (continuation s) x f c s)]
      [nuate (stack x)
       (VM a x f c (restore-stack stack))]
      [frame (ret x)
       (VM a x f c (push ret (push f (push c s))))]
      [argument (x)
       (VM a x f c (push a s))]
      [shift (n m x)
       (VM a x f c (shift-args n m s))]
      [apply ()
       (VM a (closure-body a) s a s)]
      [return (n)
       (let ([s (- s n)])
         (VM a (index s 0) (index s 1) (index s 2) (- s 3)))])))")
      "{译注: 沿用之前的" (Code "continuation") "定义时, 处于尾部位置的" (Code "call/cc")
      "不能正常工作. 延续中的指令" (Code "(return 0)") "假定栈顶恰好就是帧头, 但是对于尾部位置的" (Code "call/cc")
      ", 并没有压入新的帧, 所以被捕获的栈的顶部还有当前函数的参数. 解决办法是让" (Code "conti")
      "指令携带要移除的元素数目" (C 'n) " (在尾部位置时为" (Code "(cadr next)") ", 否则为" (Code "0") "), 并使用"
      (Code "(return " (I "n") ")") ". 我们以这种方式修改后, 对其进行了测试, 所得到的系统工作正常.}")
   (Sec "4.7" "潜在的改进")
   (P (SecRef "4.6") "的最终模型本质上就是作者的Chez Scheme系统所实现的模型. 然而, 任何严肃的Scheme实现, "
      "诸如Chez Scheme, 都必须处理数个没有被该模型直接涵盖的功能和效率问题. 其中一些问题在本节中有所触及; "
      "另一些在先前已经讨论过了, 包括分段栈的使用 (" (SecRef "4.5") ") 以及对装盒变量的避免 (" (SecRef "4.7")
      "). {译注: 这里的交叉引用有误. 对装盒变量的避免在" (SecRef "4.5") "中讨论, 而分段栈在正文中并没有真正讨论过, "
      "与之最为接近的是" (SecRef "4.2") "关于PC Scheme的原注.}")
   (SSec "4.7.1" "全局变量和原始函数")
   (P "大多数Scheme程序都使用数个由系统提供的原始函数, 用于列表处理, 泛型算术以及各种其他的操作. "
      "因为这些原始函数被系统中的所有程序共享, 所以将它们绑定到全局可见的变量是有用的; "
      "这种变量在每个程序中都可见, 而不需要用户作出任何显式的绑定.")
   (P "全局变量对于以用户定义的函数来扩展Scheme系统也是有用的. Scheme系统通常允许程序员定义一集可以以任意次序彼此调用的函数, "
      "并且允许重新定义其中的任何函数以修正不正确的程序.")
   (P "处理全局绑定的最自然的方法是给予它们与其他变量相同的地位, 并将它们复制到任何引用它们的函数的显示闭包之中. "
      "这种方法会要求所有的全局绑定都被给予盒子, 因为不能确定地知道一个全局变量不会被赋值. "
      "然而, 它会显著地增加大多数显示闭包的大小.")
   (P "另一种可能性是将指向全局变量的盒子的指针提前放入为程序员所输入的表达式生成的代码之中. "
      "也就是说, 输入表达式中对全局变量的每个引用都被替换为直接对该变量的盒子的引用, 而不是通过在运行时创建的显示闭包. "
      "{原注: 事实上, 如果我们愿意将函数代码的编译或者链接推迟到为该代码创建闭包之时, "
      "那么将所有的变量引用 (无论装盒与否) 都提前放入代码之中, 从而完全避免闭包的显示部分, 也是可能的. "
      "这甚至会允许更好的代码生成, 因为函数的未装盒 (未被赋值) 的自由变量会具有常量值 " (Cites "Amb84")
      ". 然而, 在大多数情形下, 这种运行时编译或者链接的代价不太可能得到补偿.}")
   (SSec "4.7.2" "直接函数调用")
   (P "可以优化直接函数调用 (其通常产生于" (Code "let") "表达式), 以避免创建闭包并执行函数调用. 直接" (Code "lambda")
      "调用的变量对应于Algol 60或者C中一个块的局部声明的变量. 编译器可以生成代码来将这些局部变量放入调用帧之内的栈位置, "
      "而不是强迫创建闭包和调用帧. 编译器要么通过在调用帧中预留空间, 要么通过在需要时扩展调用帧来做到这一点.")
   (P "在Algol 60或者C中, 这节省了一个调用帧在栈上的分配. 在Scheme中, 这节省了对直接应用的" (Code "lambda")
      "表达式的自由变量的值的收集, 以及创建闭包对象所需要的分配.")
   (SSec "4.7.3" "尾递归优化")
   (P "在Scheme中, 递归函数被用来实现循环; 没有其他执行迭代的方法. 常常出现的情况是, 递归函数直接地调用自身, "
      "并且只在尾部位置这样做 (尾递归). 如果有充分的分析来保证这一点, 并且保证用来命名该递归过程的变量从不会被赋值, "
      "那么就可以将递归调用改变为直接跳转, 而不是经由闭包来找到该函数的值. "
      "{原注: 此外, 如果插入了检查以验证函数接收到正确数目和类型的参数, 那么可能可以在直接尾调用时避免这些检查.}")
   (P "另外, 如果该函数被直接调用 (就像" (Code "recur") "那样), 那么应该可以避免闭包的创建 (类比于直接"
      (Code "lambda") "调用), 并且执行在更加传统的语言中普遍应用于循环构造的优化.")
   (SSec "4.7.4" "避免闭包的堆分配")
   (P "在某些情况下, 可以对闭包进行栈分配而非堆分配, 或者完全避免闭包的创建. 这只有当编译器能够证明闭包不能比创建它的代码活得更久时才是可能的, "
      "就像在以下的例子中那样, 其中绑定到" (Code "f") "的闭包不需要堆分配:"
      (CodeB "(let ([f (lambda (x) (+ x x))])
  (f 3))")
      "如果闭包被传递给另一个可能会保存该闭包的 (未知的) 函数, 或者如果它从创建它的代码中返回, 那么该闭包就必须在堆上分配.")
   (SSec "4.7.5" "产生跳转以取代延续")
   (P "延续常常被用于简单的非局部退出, 就像在以下的函数中那样, 其对从输入文件读取的一集数求和, "
      "直到读取到特殊的文件结束 (eof) 对象为止. 如果从文件读取的任何对象不是数, 那么该函数就以值" (Code "error") "退出:"
      (CodeB "(define sum-input
  (lambda (file)
    (call/cc
      (lambda (quit)
        (recur sum ([x (read file)])
          (if (eof-object? x)
              0
              (if (number? x)
                  (+ (sum (read file)) x)
                  (quit 'error))))))))")
      "不用" (Code "call/cc") "来更加清晰地编写这个特定的程序是可能的, 但是它起到了展示" (Code "call/cc")
      "对于非局部退出的使用的作用. 在这种情况下, " (Code "call/cc") "的效应就是将变量" (Code "quit")
      "确立为仅仅是循环结尾处的一个标号, 而在循环之内对" (Code "quit") "的调用仅仅是到这个标号的" (Q "goto")
      ". 复杂的编译器能够识别这些情形, 并生成适当的标号和跳转来取代昂贵得多的栈复制和分配.")
   (P "为了使其奏效, 必须遵守一些限制. 最重要的限制是延续必须不能比创建它的代码活得更久, "
      "否则栈就需要被恢复 (因此, 在创建延续时需要被保存). {译注: 原文此处写作" (Q "must be able to outlive")
      ", 漏掉了否定词.}")))
