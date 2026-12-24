#lang racket
(provide context_OS.html)
(require SMathML)
(define-syntax-rule (define-code* (id str) ...)
  (begin
    (define id (Code str))
    ...))
(define-code*
  (:CC "CC")
  (:CC-r "CC r")
  (:CC-r-Req-r "CC r (Req r)")
  (:Req-r "Req r")
  (:Exit "Exit")
  (:Read "Read")
  (:Write "Write")
  (:Char "Char")
  (:r "r")
  (:p "p")
  (:k "k")
  (:cat "cat")
  (:service "service")
  (:interpret "interpret")
  (:resume "resume")
  (:world "world")
  (:pcb "pcb")
  (:req "req")
  (:received_character "received_character")
  (:traverse "traverse")
  (:visit "visit")
  (:tree1 "tree1")
  (:Nothing "Nothing")
  (:Z-r "Z r")
  (:Done "Done")
  (:Yet "Yet")
  (:Int "Int")
  (:open "open")
  (:curr "curr")
  (:next "next")
  (:write "write")
  (:close "close")
  (:z1 "z1")
  (:z2 "z2")
  (:z3 "z3")
  (:Tree "Tree")
  (:ls "ls")
  (:cd "cd")
  (:touch "touch")
  (:mkdir "mkdir")
  (:rm "rm")
  (:mv "mv")
  (:cp "cp")
  (:echo "echo"))
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...)
     (Table
      (Tr (Td x) ...)
      ...))))
(define (Href url . html*)
  (keyword-apply A '(#:attr*) `(((href ,url))) html*))
(define (Cite . x*)
  (define (link n) (Href (format "#ref~a" n) (number->string n)))
  (define (item x)
    (if (pair? x)
        (list (link (car x)) "&ndash;" (link (cadr x)))
        (list (link x))))
  (apply Span
         (append (list "[")
                 (apply append (add-between (map item x*) (list ", ")))
                 (list "]"))))
(define (Bib . bib*)
  (apply Ol
         (for/list ((bib (in-list bib*))
                    (i (in-naturals 1)))
           (keyword-apply Li '(#:attr*) `(((id ,(format "ref~a" i)))) bib))))
(define $print (Mi "print"))
(define context_OS.html
  (TnTmPrelude
   #:title "操作系统中的定界延续"
   #:css "styles.css"
   (H1. "操作系统中的定界延续")
   (P "Oleg Kiselyov (FNMOC) 和单中杰 (Chung-chieh Shan, Rutgers University). "
      "原文标题为" (Q "Delimited continuations in operating systems")
      ", 发表于CONTEXT 2007.")
   (H2 "翻译术语对照")
   (set-attr*
    (SimpleTable
     ("英文" "中文")
     ("evaluation context" "求值上下文")
     ("(delimited) continuation" "(定界)延续")
     ("delimiter / prompt" "定界符 / 提示符")
     ("execution context" "执行上下文")
     ("capture (a continuation)" "捕获 (延续)")
     ("coroutine" "协程")
     ("side effect" "副作用")
     ("central authority" "中央权威")
     ("continuation-passing style" "延续传递风格")
     ("transaction / transactional" "事务 / 事务性的")
     ("roll back / undo" "回滚 / 撤销")
     ("copy on write" "写时复制")
     ("snapshot / checkpoint" "快照 / 检查点")
     ("reconciliation / interposition" "调和 / 介入")
     ("system call" "系统调用")
     ("job queue" "作业队列")
     ("process control block" "进程控制块")
     ("socket" "套接字")
     ("scheduler" "调度器")
     ("region label" "区域标签")
     ("sandbox" "沙箱")
     ("traversal" "遍历")
     ("nondestructive update" "非破坏性更新")
     ("isolation" "隔离性")
     ("arbiter" "仲裁者")
     ("race condition" "竞争条件")
     ("revision control" "版本控制")
     ("cursor / handle" "游标 / 句柄")
     ("zipper" "zipper (不译)")
     ("multitasking" "多任务")
     ("commit" "提交")
     ("stack segmentation" "栈分段")
     ("memory-management unit" "内存管理单元")
     ("persistent virtual memory" "持久虚拟内存"))
    'align "center")
   (H2 "摘要")
   (P (Em "定界延续") "是编程语言中定界求值上下文的含义. "
      "我们表明, 它们为系统编程中出现的许多场景提供了统一的观点, "
      "例如对系统服务的请求, 输入/输出的事件处理器, 进程的快照, "
      "正在被读取和更新的文件系统, 以及Web页面. "
      "明确地认识到定界延续的这些用途, 帮助我们设计一个由并发的, "
      "隔离的事务构成的系统, 其中诸如快照, 撤销, 写时复制, 调和, "
      "以及介入这样的理想特性都是默认就有的. "
      "这也让我们能够利用来自编程语言研究的高效实现技术. "
      "Zipper文件系统是这些想法的原型.")
   (H2. "引言" #:id "introduction")
   (P "在编程语言研究中无处不在的一种上下文概念是" (Em "求值上下文")
      ". 如果程序的一部分当前正在运行 (也就是说, 正在被求值), "
      "那么程序的其余部分就在期待着这一部分的结果, 通常是在等待它. "
      "程序的这个其余部分就是正在运行的那部分的求值上下文. 例如, 在程序"
      (Q (&+ $1 (&c* $2 $3))) "中, 乘法" (Q (&c* $2 $3))
      "的求值上下文是程序的其余部分" (Q (: $1 $+)) ".")
   (P "求值上下文的含义是一个将结果值映射到回答的函数. 例如, 求值上下文"
      (Q (: $1 $+)) "的含义是加一函数, 所以它把结果值" $6
      "映射到回答" $7 ". 类似地, 在一个打开文件并概括其内容的程序中, "
      "打开文件这一动作的求值上下文的含义是一个函数, "
      "它把文件句柄映射到该文件内容的概要. 这个函数被称为" (Em "延续") ".")
   (P "当一个延续产生的是一个中间回答, 而不是整个计算的最终结果时, 它就是"
      (Em "定界的") ". 例如, 当加一函数被当作程序"
      (Q (app $print (&+ $1 (&c* $2 $3)))) "中" (Q (: $1 $+))
      "的含义时, 它就是一个定界延续. 类似地, "
      "如果我们把概括内容的程序看作操作系统的一部分, "
      "而操作系统要到几个月之后计算机关机时才得到其最终结果, "
      "那么我们就把从文件句柄到内容概要的函数视为一个定界延续. "
      (Em "定界符") " (或" (Em "提示符")
      ") 是中间回答的产生者 (例如概括内容的程序) 与系统其余部分之间的边界.")
   (P "人们已经为延续这一概念发现了许多用途 " (Cite 1)
      ": 在编程语言的语义理论中 " (Cite 2 3)
      ", 作为编程语言设计和实现的实用策略 " (Cite 4 5)
      ", 以及在自然语言语义学中 " (Cite 6 7)
      ". 在操作系统研究中, 延续鲜为人知, 也很少被显式地使用. "
      "在本文中, 我们跨越操作系统和编程语言之间的边界, 通过例子论证延续, "
      "尤其是定界延续, 在操作系统中无处不在" -- "哪怕只是隐式地. "
      "我们主张, 系统程序员应当认识到定界延续的应用, "
      "以便设计出具有合理默认行为的系统, 并使用文献中的高效技术来实现它们.")
   (P "定界延续的一个例子出现在操作系统与在其管理下运行的用户程序之间的交互中. "
      "用户程序时不时地会向操作系统内核请求一项服务, 例如读取一个文件. "
      "当内核接收到对系统服务的请求时, 它首先保存用户进程的状态, 或者说"
      (Em "执行上下文") ". 在处理完请求之后, 内核恢复该进程, 并把回复传给它. "
      "如果请求需要一些时间来处理, 例如必须从硬盘中取数据时, "
      "操作系统可能会让某个别的用户进程在此期间运行, "
      "并且只有在硬盘完成工作时才恢复原来的用户进程. "
      "我们可以把执行上下文看作一个函数, 它把内核的回复映射到用户进程的结果. "
      "这个函数是一个定界延续; 这里的定界符就是用户进程与系统其余部分之间的边界.")
   (P "保存一个进程的执行上下文以便之后恢复, 被称为" (Em "捕获")
      "该进程的延续 " (Cite 8)
      ". 被捕获的延续通常恰好被调用一次, 但有时它会被调用多次. "
      "例如, 一个典型的操作系统会提供这样的服务: 让进程把自己复制 ("
      (Q "fork") ") 成两个并行的进程, 或者保存自己的一个快照以便将来恢复. "
      "另一些时候, 被捕获的延续永远不会被调用, 例如当进程调用" (Q "exit")
      "服务来销毁自己时. 两个或多个各自调用对方一次的延续被称为"
      (Em "协程") ". 例如, 在PDP-7 Unix操作系统中, "
      "shell和其他用户进程作为协程互相转移控制 (使用" (Q "exec") "系统服务 "
      (Cite 9) ").")
   (P "操作系统内核的概念已经进入了编程语言的文献, 例如用来以模块化且严格的方式描述诸如状态, "
      "异常, 输入/输出和回溯这样的" (Em "副作用") "意味着什么 " (Cite '(10 12))
      ". 这些工作中反复出现的一个想法是" (Em "中央权威") " " (Cite 13)
      ", 它在执行计算的程序与提供文件等资源的外部世界之间斡旋交互. "
      "一个计算要么产生一个值, 要么产生一个副作用. "
      "副作用是一个要求中央权威执行某个动作 (例如读取文件) 的请求, "
      "并配上一个延续函数, 该函数接受动作的结果并恢复计算.")
   (P "在实际的系统编程中, 延续最为人所知的用途是编写并发程序 " (Cite 8 '(14 20))
      ", 分布式程序 " (Cite '(21 23)) ", 以及Web程序 " (Cite '(24 29))
      ". 在这些以及许多其他应用中, 程序员都以" (Em "延续传递风格")
      "来编写事件的处理 " (Cite 30) ", 无论程序员是否意识到了这一事实. "
      "在有所意识的情况下, 延续指导了一种网络协议的设计, "
      "该协议不要求服务器跟踪每个连接的状态, 因而更具可扩展性, 更容易迁移, "
      "也更能抵抗拒绝服务攻击 " (Cite 31) ".")
   (P "本文关注延续的一种较少为人知的用途: 文件系统. 我们着重于" (Em "事务性")
      "文件系统, 它把每一个操作, 例如修改, 删除或重命名文件, 都当作一个"
      (Em "事务") ", 并且事务可以被撤销 (也就是说, 回滚). "
      "我们的Zipper文件系统把它与其用户之间的每个连接都作为一个定界延续来管理, "
      "所以实现" (Em "写时复制") "是自然而容易的: "
      "每个用户看起来都独占地使用着一个单独的文件系统, "
      "但在各用户之间相同的部分实际上只存储一次并被共享, "
      "直到某个用户修改了它的" (Q "副本") "使之变得不同为止.")
   (P (Href "#instances" "第2章") "更详细地给出了系统编程中定界延续的两个例子. "
      (Href "#zipper-fs" "第3章") "描述我们的Zipper文件系统. "
      (Href "#conclusion" "第4章") "回顾我们从显式地认识延续中所收获的好处.")
   (H2. "延续的实例" #:id "instances")
   (P "我们给出定界延续的两个例子: 请求系统服务的用户进程, 以及对数据结构的遍历. "
      "这两个例子看起来毫不相关, 却使用了同一种编程语言设施 (下面记为" :CC
      "), 因而简化了它们的实现. 我们已经构建了Zipper文件系统, "
      "作为这两个例子的可工作的原型. 我们的原型以及下面的示例代码都是用Haskell编写的, "
      "这是一门高级的通用编程语言, 我们选用它是因为它适合于操作系统 " (Cite 32)
      ", 并且其记号简洁, 接近于数学规范.")
   (H3. "系统调用" #:id "system-calls")
   (P "第一个例子是一个调用系统服务的用户进程. 正如上面简述的那样, "
      "该进程捕获其当前延续, 并把它连同所请求的动作一起发送给内核. "
      "下面的代码定义了一个数据结构" :Req-r ", 它把延续和动作组合在一起."
      (CodeB "data Req r = Exit
           | Read (Char -> CC r (Req r))
           | Write Char (() -> CC r (Req r))"))
   (P "所定义的可能动作有" :Exit ", " :Read "和" :Write ". " :Exit
      "请求的意思是销毁该进程: 它不包含延续, 因为进程已经结束了. "
      :Read "请求的意思是读取一个字符: 它包含一个延续, 该延续接受读到的字符 ("
      :Char "), 产生另一个请求 (通常是" :Exit
      ") 作为回答, 并且可能在计算过程中发出更多的请求. 这个延续的类型"
      (Code "Char -> CC r (Req r)") "反映了该延续可能发出更多请求这一事实: "
      :CC-r "标记了可能招致副作用的计算的类型, 所以类型" :CC-r-Req-r
      "表示一个在可能招致副作用之后产生" :Req-r "的计算. (参数" :r "是一个"
      (Em "区域标签") " " (Cite 33 34) ", 与我们这里无关.) " :Write
      "请求的意思是写一个字符: 它包含要写的字符 (" :Char
      "), 以及一个什么也不接受的延续; 因此其类型为"
      (Code "() -> CC r (Req r)") ".")
   (P "利用这些服务, 我们可以编写一个简单的用户进程" :cat ", 把输入复制到输出."
      (CodeB "service p req = shiftP p (\\k -> return (req k))

cat p = do input &lt;- service p Read
           service p (Write input)
           cat p"))
   (P "函数" :service "发起一个" (Em "系统调用") ": " :cat "调用" :service
      "来向内核请求读服务和写服务.")
   (P "上面的变量" :p "是一个控制定界符: 它表示用户进程与内核之间的边界, "
      "对用户进程发给内核的请求中的延续进行定界. 在上面" :service
      "的定义中, 表达式" (Code "shiftP p (\\k -> ...)")
      "的意思是让用户进程捕获直到定界符" :p "为止的定界延续, 并称之为" :k
      ". 因为" :p "把用户进程与内核分隔开, 所以定界延续" :k
      "恰好就是用户进程的执行上下文. 子表达式" (Code "return (req k)")
      "的意思是让用户进程带着一个新的请求数据结构退出到内核, "
      "该数据结构包含了所捕获的定界延续" :k ".")
   (P "现在我们从用户进程如何发起请求, 转到操作系统内核如何处理请求. "
      "内核在一个名为" :interpret "的函数中处理系统调用, 该函数接受三个参数."
      (Ol (Li "记录" :world "表示整个操作系统的状态. 在其他字段之外, 它还包括"
              (Em "作业队列") ", 即等待运行的进程的集合.")
          (Li (Em "进程控制块") :pcb
              "描述分配给当前进程的各种资源, 例如被称为" (Em "套接字")
              "的网络连接. 套接字构成了进程的输入和输出通道.")
          (Li "来自进程的请求, 其类型为" :Req-r
              ", 它说明了进程是如何退出的, 以及是否应当恢复它, 如何恢复它.")))
   (P "函数" :interpret "由操作系统的另一个组件" -- (Em "调度器")
      -- "来调用. 调度器把旧的" :world "传给" :interpret ", 并取回更新后的"
      :world ", 然后从更新后的作业队列中的进程里选出下一个要运行的进程.")
   (P "让我们来考察" :interpret "如何实现" :Exit "和" :Read "动作. "
      :Exit "请求的处理方式是释放进程的资源, 例如关闭它的套接字. "
      "进程本身永远不会恢复, 它所使用的内存可以立即回收, "
      "因为系统中已经没有任何延续引用该进程了. 进程控制块也同样可以回收."
      (CodeB "interpret world pcb Exit = do liftIO (sClose (psocket pcb))
                              return world"))
   (P "读取一个字符可能要花很长时间, 而在此期间应当允许其他用户进程运行. "
      "因此内核并不立即响应" :Read "请求. 相反, " :interpret
      "函数创建一条关于该套接字上的待处理读操作的记录, 并把这条记录追加到作业队列中. "
      "然后它把带有更新后作业队列的" :world "返回给调度器."
      (CodeB "interpret world pcb (Read k) = return world
  {jobQueue = jobQueue world ++ [JQBlockedOnRead pcb k]}"))
   (P "内核仅仅通过在待处理读操作的记录中存储进程的延续, "
      "来跟踪正在等待字符的进程. 当内核从某个套接字接收到数据时, "
      "它在作业队列中找到任何与之相关的待读请求, 并通过调用下面的函数" :resume
      "来恢复被阻塞的进程."
      (CodeB "resume world (JQBlockedOnRead pcb k) received_character =
  do req &lt;- k received_character
     interpret world pcb req"))
   (P "该函数取出被挂起进程的延续" :k ", 并把" :received_character
      "传给它, 从而恢复该进程. 进程最终会返回另一个请求" :req
      ", 它会像上面那样被" :interpret "处理.")
   (P "这个例子展示了一个刚刚 (向内核) 让出控制的进程如何就是一个延续 " (Cite 14)
      ". 事实上, 我们已经在Perl 5编程语言中实现了定界延续, "
      "其做法是把它们表示为一直让出控制直到接收到客户端连接为止的服务器进程. "
      "尽管定界延续的数学含义是一个把来自客户端的请求值映射到来自服务器的响应回答的函数, "
      "但这个函数是由数据结构表示的 " (Cite 35)
      ", 因而可以被保存到文件中或发送到远程主机. "
      "把捕获的延续保存起来以便之后重用, 就是给进程拍一个快照, 或者说给它设一个"
      (Em "检查点") ".")
   (P "上面代码中的控制定界符" :p "把内核与用户进程分隔开. "
      "同一种定界符也可以被用户进程 (例如调试器) 用来在沙箱中运行一个子计算, "
      "并在把来自沙箱的请求转发给内核之前拦截它们. 这种" (Em "介入")
      "设施自然地产生于我们把请求视为包含定界延续的观点.")
   (H3. "数据遍历" #:id "data-traversal")
   (P "定界延续的第二个看起来毫不相关的例子, 是对复杂数据结构的遍历和更新. "
      "为简单起见, 我们这里考虑的不是目录树, 而是一棵二叉树, "
      "其中每个结点要么包含两个分支, 要么是一个以整数为标签的叶结点."
      (CodeB "data Tree = Leaf Int | Node Tree Tree"))
   (P "我们定义一个操作来遍历树的叶子, 并可能为其中一些叶子返回一个新的, 更新过的版本."
      (CodeB "traverse :: Monad m => (Int -> m (Maybe Int)) -> Tree -> m Tree
traverse visit l@(Leaf n) = do result &lt;- visit n
                               return (maybe l Leaf result)
traverse visit (Node l r) = do l &lt;- traverse visit l
                               r &lt;- traverse visit r
                               return (Node l r)"))
   (P :traverse "函数的第一个参数" :visit "本身是一个函数, 其类型为"
      (Code "Int -> m (Maybe Int)") ". 它接受当前叶结点的整数标签, 并返回"
      :Nothing "或一个用来更新该结点的新标签. 例如, 下面的代码构造出一棵像"
      :tree1 "那样的树, 只不过所有小于2的叶标签都被替换为5."
      (CodeB "traverse (\\n -> return (if n &lt; 2 then Just 5 else Nothing)) tree1"))
   (P "这个更新是" (Em "非破坏性的") ": 旧的" :tree1
      "保持完好, 可以被看作更新之前数据的一个快照. 如果在计算中不再进一步使用"
      :tree1 ", 系统就会回收它所占用的存储空间. 另一方面, 进一步使用" :tree1
      ", 就是" (Q "撤销") "这次更新. 非破坏性更新所占用的内存只比破坏性更新多一点点, "
      "因为新树与旧树" (Em "共享") "任何未被修改的数据. 也就是说, " :traverse
      "执行的是写时复制. (上面的代码实际上只在各次遍历之间共享未修改的"
      (Em "叶子") ". 对代码稍加修改 (已在Zipper文件系统中实现), "
      "就能让我们也共享未修改的" (Em "分支") ".)")
   (P "由" :traverse "执行的非破坏性更新的另一个好处是" (Em "隔离性")
      ": 任何同时使用" :tree1 "的其他计算都不会受到我们的更新的影响, 并且可以并发地进行. "
      "两个希望知道彼此更新的并发遍历必须交换这些更新, 可能要通过一个共同的仲裁者"
      -- "操作系统内核" -- "并使用" (Href "#system-calls" "第2.1节")
      "中讨论的同一个基于定界延续的系统调用接口. "
      "仲裁者可以调和或拒绝这些更新, 并把结果报告给并发的遍历. "
      "结果不依赖于执行更新的顺序" -- "也就是说, 我们避免了" (Em "竞争条件")
      -- "因为非破坏性更新不会修改它们所共享的同一个原始版本的数据. "
      "同类的非破坏性更新也被用于分布式版本控制和健壮的分布式电信软件之中 "
      (Cite 36) ".")
   (P "对于读取和更新文件, 文件系统, 进程树或数据库而言, 像" :traverse
      "这样的接口是比如今更为流行的基于" (Em "游标") " (或基于" (Em "句柄")
      ") 的接口更为合适的访问原语, 因为遍历接口消除了忘记释放游标, "
      "或者试图使用已经释放了的游标的风险 " (Cite 37)
      ". 遍历接口的表达能力也毫不逊色: 当真的需要基于游标的访问时, "
      "可以利用定界延续从遍历接口自动地得到它, 正如我们现在要解释的那样.")
   (P (Em "zipper") " " (Cite 38) " 数据类型" :Z-r
      "就是通常被称为数据库游标或文件句柄的东西."
      (CodeB "data Z r = Done Tree | Yet Int (Maybe Int -> CC r (Z r))"))
   (P "一个zipper的状态要么是" :Done ", 要么是" :Yet ". " :Done
      "的zipper已经完成了对旧树的遍历, 并持有一棵新树. " :Yet
      "的zipper表示一个尚未完成的遍历, 它持有当前的叶标签 (" :Int
      ") 以及一个推进遍历的延续 (" (Code "Maybe Int -> CC r (Z r)") ").")
   (P "Zipper提供如下的接口. " :open "函数在一棵初始树上开始一次遍历. "
      :curr "函数读取当前的叶标签. " :next "函数推进遍历, 而" :write
      "则先更新当前的叶标签, 然后推进遍历. " :close
      "函数结束遍历并返回新树."
      (CodeB "open :: Tree -> CC r (Z r)
open tree = promptP (\\p -> let visit n = shiftP p (return . Yet n)
                           in liftM Done (traverse visit tree))

curr :: Z r -> Int
curr (Yet n _) = n

next :: Z r -> CC r (Z r)
next (Yet _ k) = k Nothing

write :: Int -> Z r -> CC r (Z r)
write n (Yet _ k) = k (Just n)

close :: Z r -> CC r Tree
close (Done tree) = return tree
close z = next z >>= close"))
   (P "下面的示例程序使用这些函数把第一个叶标签加到第二个叶标签上."
      (CodeB "test2 = runCC (do z1 &lt;- open tree1
                  let s1 = curr z1
                  z2 &lt;- next z1
                  let s2 = curr z2
                  z3 &lt;- write (s1+s2) z2
                  close z3)"))
   (P "这种编程风格就像使用数据库游标或文件句柄一样, 只不过函数" :next "和" :write
      "是非破坏性的, 它们返回新的zipper (上面的" :z2 "和" :z3
      ") 来反映树的新状态. 使用旧的zipper (" :z1 "和" :z2
      "), 我们可以回到遍历的任何过去状态, 撤销在那一点之后的更新. "
      "如果我们不使用旧的zipper, 系统就会回收它们所占用的存储空间. "
      "和之前一样, 来自同一次遍历的不同zipper通过写时复制共享数据. "
      "把捕获的延续保存起来以便之后重用, 就是给数据拍一个" (Em "快照") ".")
   (H2. "Zipper文件系统" #:id "zipper-fs")
   (P "Zipper文件系统是一个原型文件服务器和操作系统. "
      "它只由大约1000行Haskell代码组成, 其中大约一半实现了定界延续和zipper. "
      "它提供多任务, 异常处理和事务性存储, 全都使用定界延续来实现. "
      "更多信息, 包括完整的源代码, 可以在网上获得: "
      (Href "http://okmij.org/ftp/Computation/Continuations.html#zipper-fs"
            "http://okmij.org/ftp/Computation/Continuations.html#zipper-fs"))
   (P "Zipper文件系统中的存储是一个很像上面的" :Tree
      "的数据结构, 只不过叶子包含文件数据, 而树结点可以有任意数目的分支, "
      "这些分支由字符串名字标识, 这些名字起着与传统文件系统中目录名和文件名相同的作用. "
      "系统把上面描述的遍历和zipper操作导出为供客户端访问的接口. "
      "一个简单的内核管理着若干" (Em "shell") "进程, "
      "每个shell进程都让一个用户通过网络连接访问这个接口. "
      "多个用户可以同时连接, 并使用诸如" :ls " (列出目录内容), " :cat
      " (显示目录内容), " :cd " (在另一个目录中工作), " :touch " (创建文件), "
      :mkdir " (创建目录), " :rm " (删除), " :mv " (移动), " :cp " (复制) 和"
      :echo " (把一个字面字符串写入文件) 这样的命令. "
      "得益于自然地产生于定界延续之使用的写时复制语义, " :cp
      " (复制) 命令只需要在文件系统中的两个位置之间建立共享, 而不必复制任何实际的文件数据. "
      "与Unix操作系统不同, 人们可以从任何结点顺序地遍历到" (Em "下一个") "结点.")
   (P "内核使用定界延续来提供系统调用, 以及调度接下来运行哪个用户进程. "
      (Em "类型系统") "把各个进程彼此隔离开来, "
      "并阻止它们执行输入/输出或修改全局状态, 除非是通过向内核发出请求. "
      "因此, 任何处理器都可能被调度去运行任何进程, "
      "而不必担心两个进程同时访问同一块内存时常常导致的不良交互. "
      "这种保护类似于Unix进程之间的保护, "
      "只不过我们是通过软件中的编程语言类型, 而不是硬件中的内存管理单元来实施它的.")
   (P "对于Zipper文件系统的用户而言, 它最与众不同之处在于其存储的事务性语义. "
      "用户可以撤销诸如删除目录或截断文件这样的错误. 此外, 多个用户之间是完全隔离的: "
      "每个网络连接看起来都独占地使用着一个单独的文件系统, "
      "就好像每个操作总是发生在其他每个操作之前或之后, 而从不并发. "
      "两个客户端都未修改的数据在它们之间共享. 这些特性都是zipper免费附送的.")
   (P "如同数据库事务那样, 客户端可以通过" (Q "提交")
      "来宣布它的更新. 提交请求由一个中央权威处理, 它检查更新并接受或拒绝它, "
      "而没有竞争条件的风险. 任何事务系统都需要一种冲突解决机制, "
      "例如版本化, 打补丁或人工干预. 我们的系统在维护全局状态的中央权威中解决冲突, "
      "而不是在用户进程中解决, 用户进程不能直接修改全局状态. "
      "因此冲突解决策略更容易实现.")
   (H2. "结论" #:id "conclusion")
   (P "我们已经描述了Zipper文件系统如何显式地把定界延续用于多任务和存储. "
      "对于存储, 定界延续使得提供事务性语义, 完全的隔离性和顺序遍历变得自然而容易. "
      "对于多任务, 定界延续使得调度进程执行, 响应输入和输出事件以及处理异常变得自然而容易. "
      "在这两种应用中, 定界延续都让我们能够利用最先进的实现技术, 例如写时复制和"
      (Em "栈分段") " " (Cite '(39 41)) ".")
   (P "最近大量涌现的以高级编程语言实现的操作系统和文件系统 " (Cite 32 42 43)
      ", 其根源可以追溯到Multics, Inferno和SPIN这样的早期系统. "
      "我们的工作展示了定界延续如何特别有帮助, "
      "尤其是在与详细描述数据形状和代码效应的类型相结合时. "
      "我们使用这样的类型来把进程放进沙箱, 隔离事务, 防止竞争条件, "
      "提高到多处理器上的可扩展性, 并消除硬件中的用户-内核边界.")
   (P "我们把通常被认为是持久数据结构的文件系统, "
      "看作一个作为协程与外部世界通信的持续进行的遍历进程. "
      "更一般地, 小到单个整数变量的数据, 也可以有益地被看作一个可以与之交换消息的进程 "
      (Cite 44 45) ". 进程与数据之间的这种视角交替促使我们发问: "
      "由Multics开创的持久虚拟内存的愿景, "
      "在今天这个内存管理单元无处不在的世界里是否仍然有意义?")
   (P "任何软件组件都可以使用定界延续与世界的其余部分交互. "
      "当延续通过对副作用的限制而被隔离时, 这种交互自然而容易地支持快照, 撤销和调和. "
      "因此, 使用一个操作系统可以而且应当就是在一个虚拟文件系统中导航, "
      "该文件系统包含所有潜在交互的历史和记录.")
   (H2 "参考文献")
   (Bib
    (list "Reynolds, J.C.: The discoveries of continuations. "
          "Lisp and Symbolic Computation 6 (1993) 233&ndash;247")
    (list "Strachey, C., Wadsworth, C.P.: Continuations: A mathematical semantics for handling full jumps. "
          "Higher-Order and Symbolic Computation 13 (2000) 135&ndash;152")
    (list "Fischer, M.J.: Lambda-calculus schemata. "
          "Lisp and Symbolic Computation 6 (1993) 259&ndash;288")
    (list "Kelsey, R., Clinger, W.D., Rees, J., Abelson, H., Dybvig, R.K., Haynes, C.T., "
          "Rozas, G.J., Adams, IV, N.I., Friedman, D.P., Kohlbecker, E., Steele, G.L., Bartley, "
          "D.H., Halstead, R., Oxley, D., Sussman, G.J., Brooks, G., Hanson, C., Pitman, "
          "K.M., Wand, M.: Revised" (Sup "5") " report on the algorithmic language Scheme. "
          "Higher-Order and Symbolic Computation 11 (1998) 7&ndash;105 Also as "
          (I "ACM SIGPLAN Notices") " 33(9):26&ndash;76.")
    (list "Steele, Jr., G.L.: RABBIT: A compiler for SCHEME. Master's thesis, "
          "Department of Electrical Engineering and Computer Science, "
          "Massachusetts Institute of Technology (1978) Also as Memo 474, "
          "Artificial Intelligence Laboratory, Massachusetts Institute of Technology.")
    (list "Shan, C.c., Barker, C.: Explaining crossover and superiority as left-to-right evaluation. "
          "Linguistics and Philosophy 29 (2006) 91&ndash;134")
    (list "Barker, C., Shan, C.c.: Types as graphs: Continuations in type logical grammar. "
          "Journal of Logic, Language and Information 15 (2006) 331&ndash;370")
    (list "Wand, M.: Continuation-based multiprocessing revisited. "
          "Higher-Order and Symbolic Computation (1999) 283")
    (list "Ritchie, D.M.: The Evolution of the Unix Time-sharing System. "
          "AT&amp;T Bell Laboratories Technical Journal 63 (1984) 1577&ndash;93")
    (list "Sitaram, D., Felleisen, M.: Control delimiters and their hierarchies. "
          "Lisp and Symbolic Computation 3 (1990) 67&ndash;99")
    (list "Kiselyov, O.: How to remove a dynamic prompt: Static and dynamic delimited "
          "continuation operators are equally expressible. Technical Report 611, "
          "Computer Science Department, Indiana University (2005)")
    (list "Kiselyov, O., Shan, C.c., Friedman, D.P., Sabry, A.: Backtracking, interleaving, "
          "and terminating monad transformers (functional pearl). In: ICFP '05: "
          "Proceedings of the ACM International Conference on Functional Programming, "
          "ACM Press (2005) 192&ndash;203")
    (list "Cartwright, R., Felleisen, M.: Extensible denotational language specifications. "
          "In Hagiya, M., Mitchell, J.C., eds.: Theoretical Aspects of Computer Software: "
          "International Symposium. Number 789 in Lecture Notes in Computer Science, "
          "Springer-Verlag (1994) 244&ndash;272")
    (list "Kumar, S., Bruggeman, C., Dybvig, R.K.: Threads yield continuations. "
          "Lisp and Symbolic Computation 10, 2 (1998) 223&ndash;236")
    (list "Dybvig, R.K., Hieb, R.: Continuations and concurrency. In: Proceedings of the "
          "Second ACM SIGPLAN Symposium on Principles and Practice of Parallel Programming. "
          "(1990) 128&ndash;136")
    (list "Dybvig, R.K., Hieb, R.: Engines from continuations. "
          "Journal of Computer Languages 14, 2 (1989) 109&ndash;123")
    (list "Shivers, O.: Continuations and threads: Expressing machine concurrency directly "
          "in advanced languages. In: Proceedings of the Second ACM SIGPLAN Workshop "
          "on Continuations. (1997)")
    (list "Haynes, C.T., Friedman, D.P., Wand, M.: Obtaining coroutines with continuations. "
          "Journal of Computer Languages 11 (1986) 143&ndash;153")
    (list "Li, P., Zdancewic, S.: A language-based approach to unifying events and threads. "
          (Href "http://www.cis.upenn.edu/~stevez/papers/LZ06b.pdf"
                "http://www.cis.upenn.edu/~stevez/papers/LZ06b.pdf")
          " (2006)")
    (list "Adya, A., Howell, J., Theimer, M., Bolosky, W.J., Douceur, J.R.: Cooperative task "
          "management without manual stack management, or, event-driven programming is "
          "not the opposite of threaded programming. In: Proceedings of the 2002 USENIX "
          "Annual Technical Conference, USENIX (2002) 289&ndash;302")
    (list "Sumii, E.: An implementation of transparent migration on standard Scheme. "
          "In Felleisen, M., ed.: Proceedings of the Workshop on Scheme and Functional "
          "Programming. Number 00-368 in Tech. Rep., Department of Computer Science, "
          "Rice University (2000) 61&ndash;63")
    (list "Sewell, P., Leifer, J.J., Wansbrough, K., Zappa Nardelli, F., Allen-Williams, M., "
          "Habouzit, P., Vafeiadis, V.: Acute: High-level programming language design for "
          "distributed computation. In: ICFP '05: Proceedings of the ACM International "
          "Conference on Functional Programming, ACM Press (2005) 15&ndash;26")
    (list "Murphy, VII, T., Crary, K., Harper, R.: Distributed control flow with classical "
          "modal logic. In Ong, C.H.L., ed.: Computer Science Logic: 19th International "
          "Workshop, CSL 2005. Number 3634 in Lecture Notes in Computer Science, "
          "Springer-Verlag (2005) 51&ndash;69")
    (list "Queinnec, C.: Continuations and web servers. "
          "Higher-Order and Symbolic Computation 17 (2004) 277&ndash;295")
    (list "Graunke, P.T.: Web Interactions. PhD thesis, College of Computer Science, "
          "Northeastern University (2003)")
    (list "Colomba, A.: SISCweb: A framework to facilitate writing stateful Scheme web "
          "applications in a J2EE environment. "
          (Href "http://siscweb.sf.net/" "http://siscweb.sf.net/") " (2007)")
    (list "Balat, V., et al.: Ocsigen: A Web server and a programming framework providing "
          "a new way to create dynamic Web sites. "
          (Href "http://www.ocsigen.org" "http://www.ocsigen.org") " (2007)")
    (list "Belapurkar, A.: Use continuations to develop complex Web applications. "
          "IBM developerWorks (2004)")
    (list "Krishnamurthi, S., Hopkins, P.W., McCarthy, J., Graunke, P.T., Pettyjohn, G., "
          "Felleisen, M.: Implementation and use of the PLT Scheme Web server. "
          "Higher-Order and Symbolic Computation (2007)")
    (list "Williams, N.J.: An implementation of scheduler activations on the NetBSD "
          "operating system. In: Proceedings of the FREENIX Track: 2002 USENIX Annual "
          "Technical Conference, Berkeley, CA, USENIX (2002) 99&ndash;108")
    (list "Shieh, A., Myers, A., Sirer, E.G.: Trickles: A stateless transport protocol. "
          "Summaries of OSDI'04. USENIX ;login: vol. 30, No. 2, 2005, p. 66 (2004) "
          "6th Symposium on Operating Systems Design and Implementation, OSDI'04. "
          "Work-in-Progress Reports.")
    (list "Hallgren, T., Jones, M.P., Leslie, R., Tolmach, A.P.: A principled approach to "
          "operating system construction in Haskell. In Danvy, O., Pierce, B.C., eds.: "
          "Proceedings of the 10th ACM SIGPLAN International Conference on Functional "
          "Programming, ICFP 2005, Tallinn, Estonia, September 26-28, 2005, ACM (2005) "
          "116&ndash;128")
    (list "Launchbury, J., Peyton Jones, S.L.: State in Haskell. "
          "Lisp and Symbolic Computation 8 (1995) 293&ndash;341")
    (list "Moggi, E., Sabry, A.: Monadic encapsulation of effects: A revised approach "
          "(extended version). Journal of Functional Programming 11 (2001) 591&ndash;627")
    (list "Danvy, O., Nielsen, L.R.: Defunctionalization at work. In: Proceedings of the "
          "3rd International Conference on Principles and Practice of Declarative "
          "Programming, ACM Press (2001) 162&ndash;174")
    (list "Nystr&ouml;m, J.H., Trinder, P.W., King, D.J.: Are high-level languages suitable "
          "for robust telecoms software? In Winther, R., Gran, B.A., Dahll, G., eds.: "
          "Computer Safety, Reliability, and Security, 24th International Conference, "
          "SAFECOMP 2005, Fredrikstad, Norway, September 28-30, 2005, Proceedings. "
          "Volume 3688 of Lecture Notes in Computer Science., Springer (2005) 275&ndash;288")
    (list "Kiselyov, O.: General ways to traverse collections. "
          (Href "http://okmij.org/ftp/Scheme/enumerators-callcc.html"
                "http://okmij.org/ftp/Scheme/enumerators-callcc.html")
          "; "
          (Href "http://okmij.org/ftp/Computation/Continuations.html"
                "http://okmij.org/ftp/Computation/Continuations.html")
          " (2004)")
    (list "Huet, G.: The zipper. Journal of Functional Programming 7 (1997) 549&ndash;554")
    (list "Clinger, W.D., Hartheimer, A., Ost, E.M.: Implementation strategies for "
          "continuations. Higher-Order and Symbolic Computation Vol. 12 (1999) 7&ndash;45")
    (list "Bruggeman, C., Waddell, O., Dybvig, R.K.: Representing control in the presence "
          "of one-shot continuations. In: ACM SIGPLAN 1996 Conference on Programming "
          "Language Design and Implementation. (1996)")
    (list "Gasbichler, M., Sperber, M.: Final shift for call/cc: Direct implementation of "
          "shift and reset. In: ICFP '02: Proceedings of the ACM International Conference "
          "on Functional Programming, ACM Press (2002) 271&ndash;282")
    (list "Derrin, P., Elphinstone, K., Klein, G., Cock, D., Chakravarty, M.M.T.: Running "
          "the manual: an approach to high-assurance microkernel development. In: Haskell "
          "'06: Proceedings of the 2006 ACM SIGPLAN workshop on Haskell, ACM Press (2006) "
          "60&ndash;71")
    (list "Jones, I., et al.: Halfs, a Haskell filesystem. "
          (Href "http://www.haskell.org/halfs/" "http://www.haskell.org/halfs/") " (2006)")
    (list "Ernst, E.: Method mixins. Report PB-557, Department of Computer Science, "
          "University of Aarhus, Denmark (2002)")
    (list "Van Roy, P.: Convergence in language design: A case of lightning striking four "
          "times in the same place. In Hagiya, M., Wadler, P., eds.: Proceedings of FLOPS "
          "2006: 8th International Symposium on Functional and Logic Programming. "
          "Number 3945 in Lecture Notes in Computer Science, Springer-Verlag (2006) 2&ndash;12"))
   ))
