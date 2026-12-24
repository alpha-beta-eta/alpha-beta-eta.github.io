#lang racket
(provide rabbit_p5)
(require "rabbit_defs.rkt")
(define rabbit_p5
  (list
   (H2 "注记")
   (NoteHead "aset")
   (P "诚然, " (Code "ASET'")
      "是一个产生副作用的实际的命令, 并且不是以应用式的方式来表达的. 在实践中"
      (Code "ASET'") "只被用于两个目的: 初始化全局变量 (往往与MacLISP原语有关), "
      "以及实现具有状态的对象 (cell, 在PLASMA的意义上 " (Cite "Smith and Hewitt") " "
      (Cite "Hewitt and Smith")
      "). 如果我们要从头重新设计SCHEME, 我想我们会引入cell作为我们的原始副作用, " "而非"
      (Code "ASET'") ". 使用" (Code "ASET'")
      "的决定主要是出于能够轻易与MacLISP环境对接的愿望 (并且作为推论, "
      "能够在三天而不是三年之内实现SCHEME!).")
   (P "我们注意到, 在三个人所写的大约一百页的SCHEME代码中, 未加引号的" (Code "ASET")
      "从未被使用过, 而" (Code "ASET'")
      "只被使用了十几次, 总是用于上面提到的两个目的之一. "
      "在人们想要写下某种赋值的大多数情形下, 展开为应用式构造的宏就足够了.")
   (NoteHead "code-pointers")
   (P "在概念上, 闭包由指向某段代码 (" (Q "脚本") " " (Cite "Smith and Hewitt")
      ") 的指针和一个环境构成. 在RABBIT格式的" (Code "CBETA")
      "中, 指向代码的指针被编码为两层: 指向特定的一段MacLISP代码的指针, 加上该"
      (Code "PROG")
      "之内的一个标签. 这种实现是MacLISP强加给我们的. 如果我们能够轻易地创建指向"
      (Code "PROG") "中间的指针, 那么我们就可以避免这种两层的编码.")
   (P "另一方面, 这不仅仅是工程上的权宜之计, 我们也可以为其提供合理的语义解释: "
      "我们并不编译许多小函数, 而是编译单个大函数, 它是一条巨大的" (Code "CASE")
      "语句. 每当我们想要制作一个小函数的闭包时, " "我们实际上闭合了另一个不同的小函数, "
      "它以一个用于分派的额外参数来调用这个大函数.")
   (NoteHead "continuation-variable-hack")
   (P "自从本论文写成以来, "
      "对于转换为延续传递风格的例程的一个简单修改已经消除了一些寄存器倒腾. "
      "这一改变的效果是, 在诸如以下的情形下, 将一个延续变量代换为另一个延续变量:"
      (CodeB "((CLAMBDA (CONT-3 ...) ...)
 CONT-2 ...)")
      "其中在" (Code "CLAMBDA") "表达式的体中, " (Code "CONT-3") "将被代换为"
      (Code "CONT-2") ". 一旦完成这一点, " (Code "CONT-3")
      "就没有被引用, 于是凭借第2阶段的分析, 它实际上根本不会被传递. "
      "其结果是延续不会在寄存器之间来回复制. 在正文的迭代阶乘例子中, "
      "实际的寄存器指派将会是:"
      (CodeB "CONT-5      **CONT**
VAR-1       **ONE**
FNVAR-2     &lt;none>
VAR-3       **TWO**
VAR-4       **THREE**")
      "在附录中靠近例程" (Code "CONVERT-COMBINATION")
      "的地方, 对这一优化有更加透彻的讨论.")
   (NoteHead "dijkstra")
   (P (Cite "Dijkstra") " 中有一段评论, 大意是说以函数调用来定义" (Em "while") "-"
      (Em "do") "构造似乎异常笨拙. 在 " (Cite "Steele")
      " 中我们回答说, 这部分是由于Dijkstra选择了ALGOL来表达该定义. "
      "在这里我们要补充说, 尽管这样的定义是完全可行的, 并且对于编译的目的有用, "
      "但是我们永远不需要告诉用户, 我们是以这种方式来定义" (Em "while") "-" (Em "do")
      "的! 只有宏的编写者才需要知道所涉及的复杂性; 用户不需要, 也不应该在意, "
      "只要在他使用该构造时它能够工作.")
   (NoteHead "eval-control")
   (P "在编译器中, 通常至少会区分三种" (Q "求值上下文") ": 值, 控制和效应. (例如, 见 "
      (Cite "Wulf") ".) 为控制而求值出现在" (Code "IF")
      "的谓词中, 在那里, 重点与其说是产生一个数据对象, "
      "不如说仅仅是决定它是真还是假. 谓词中的" (Code "AND") ", " (Code "OR") "和"
      (Code "NOT") "操作的结果被" (Q "编码在程序计数器之中") ". 在编译" (Code "AND") ", "
      (Code "OR") "或" (Code "NOT")
      "时, 会向下传递一个标志, 指明它是为了值还是为了控制; 在后一种情形下, "
      "还会向下传递两个标签, 指明成功或失败时的分支目标. (这在 " (Cite "Allen and Cocke")
      " 中被称为" (Q "anchor pointing") ".)")
   (P "在RABBIT中, 这个概念自动地得出, 而不需要任何特殊的处理, 这要归功于" (Code "AND")
      "和" (Code "OR") "被定义为展开为" (Code "IF") "语句的宏. 如果我们还将" (Code "NOT")
      "定义为宏" (CodeB "(NOT x)  =>  (IF x 'NIL 'T)") "那么凭借优化器中的嵌套"
      (Code "IF") "变换, 几乎所有这样的" (Q "为控制而求值") "的特殊情形都将得到处理.")
   (P "有一种应该在优化器中的变换是"
      (CodeB "(IF ((LAMBDA (X Y ...) &lt;body>) A B ...) &lt;con> &lt;alt>)
   =>  ((LAMBDA (X Y ...) (IF &lt;body> &lt;con> &lt;alt>)) A B ...)")
      "如果" (Code "&lt;body>") "本身是一个" (Code "IF")
      ", 那么它可能会是重要的. (这一变换将发生在 (优化器中的) 这样一个时间点, 那时"
      (Code "X") ", " (Code "Y") ", ...与" (Code "&lt;con>") "和" (Code "&lt;alt>")
      "中所用的变量之间不可能发生冲突.)")
   (NoteHead "eval-effect")
   (P "这就是处理为效应而求值的概念的地方 (见" (NoteRef "eval-control")
      "). 它作为为值而求值的一种特殊情形被检测出来, 在这种情形下没有人引用该值! "
      "这可以解释为类Algol语言中在" (Q "语句") "和" (Q "表达式") "之间所作的区分.")
   (NoteHead "full-funarg")
   (P "作为词法作用域和动态作用域之间的差异的例子, 考虑" (Q "funarg问题")
      "的经典案例. 我们已经定义了函数" (Code "MAPCAR") ", 给定一个函数和一个列表, "
      "它产生一个由将该函数应用于给定列表的每个元素的结果构成的新列表:"
      (CodeB "(DEFINE MAPCAR
  (LAMBDA (FN L)
    (IF (NULL L) NIL
        (CONS (FN (CAR L)) (MAPCAR FN (CDR L))))))")
      "现在设在另一个程序中, 我们有一个列表" (Code "X") "和一个数字" (Code "L")
      ", 并且想要将" (Code "L") "加到" (Code "X") "的每个元素上:"
      (CodeB "(MAPCAR (LAMBDA (Z) (+ Z L)) X)")
      "这在诸如SCHEME这样的词法作用域语言中可以正确地工作, 因为函数"
      (Code "(LAMBDA (Z) (+ Z L))") "中的" (Code "L") "指向在该" (Code "LAMBDA")
      "表达式被求值之处" (Code "L") "的值. 在诸如标准LISP这样的动态作用域语言中, "
      (Code "L") "指向" (Code "L") "最近的运行时绑定, 它是" (Code "MAPCAR")
      "的定义中的绑定 (该绑定发生在" (Code "LAMBDA") "表达式被传递给" (Code "MAPCAR")
      "之时与" (Code "LAMBDA") "表达式被调用之时之间).")
   (NoteHead "generalized-labels")
   (P "自从本论文写成以来, 事实上是在 " (Cite "Revised Report") " 发表之后, SCHEME中"
      (Code "LABELS") "的格式得到了推广, 以允许使用 " (Cite "Revised Report") " 中"
      (Code "DEFINE") "所允许的三种格式中的任何一种来定义带标签的函数. "
      "RABBIT已被更新以反映这一变化, 其代码出现在附录之中.")
   (NoteHead "heap-contours")
   (P "RABBIT将堆分配的环境维护为变量值的简单链表. 然而, "
      "所有作为单个集合一次性添加的变量可以被视为Algol意义上的一个新的" (Q "轮廓")
      " (contour). 这样的轮廓可以是堆分配的数组 (向量), "
      "于是一个环境将是由这样的小数组构成的链表. 使用" (Q "display")
      " (一个边缘数组, 其元素指向环境链的相继元素 (轮廓)) 的典型的Algol实现技术, "
      "在这里显然是适用的. RABBIT中实际使用的全部值的列表这种表示的一个优点在于, "
      "空的轮廓自动地不会给环境结构添加任何内容, "
      "这使得之后在代码生成器中更容易识别出, "
      "在仅相差空轮廓的两个环境之间切换时不需要环境调整 (见附录中"
      (Code "ADJUST-KNOWNFN-CENV") "的代码).")
   (NoteHead "loop-unrolling")
   (P "在" (Code "LABELS")
      "被用来实现循环的情形下, 将命名带标签的函数的变量代换为该函数, " "将构成循环展开 "
      (Cite "Allen and Cocke")
      " 的一个实例, 尤其是如果这一代换使得后续的优化 (例如消除死代码) "
      "成为可能的话. 在这里和在其他地方一样, 一种特定的优化技术作为更加一般的" $beta
      "转换技术的后果而自然得出.")
   (NoteHead "multiple-argument-continuations")
   (P "我们可以轻易地定义一种类似SCHEME的语言, "
      "其中延续可以接受不止一个参数 (也就是说, 函数可以返回数个值); 见 "
      (Cite "Declarative") " 中的讨论. 我们选择了不在SCHEME和RABBIT中为此作出准备.")
   (NoteHead "nondet-cps")
   (P "和优化一样, 转换为延续传递风格也涉及在理想情况下可以非确定性地作出的决策. "
      "在这个层次上作出的决策将影响之后涉及寄存器分配等等的决策, "
      "而这些在这个阶段是不容易预见到的.")
   (NoteHead "nondet-optimization")
   (P "为了简化实现, RABBIT只使用一个确定性的 (而且非常保守的) 优化器. "
      "在理想情况下, 优化器在结构上应该是非确定性的; 它可以尝试一种优化, "
      "看看其结果如何与其他优化相互作用, 如果最终结果并不像所想要的那样好, "
      "那么就撤销. 我们已经简短地实验过使用AMORD语言 " (Cite "Doyle")
      " 来构建一个非确定性的编译器, 但是还没有显著的结果.")
   (P "借助这个假想的非确定性实现, 我们可以更加清楚地看到宏和其他优化的根本统一性. "
      "它并不试图提前猜测一个宏展开或者优化是否可取, 而是直接去尝试, "
      "然后衡量结果的效用. 宏和其他优化之间的唯一差异在于, "
      "宏调用是一种全有或全无的情形: 如果由于某种原因它不能被展开, "
      "那么它就具有无穷的负效用, 而如果它可以被展开, 那么它的负效用就是有限的. "
      "这导向了非确定性宏展开的想法, 我们还没有追寻过它.")
   (NoteHead "non-quoted-aset")
   (P "SCHEME解释器允许人们计算变量的名字, 但是出于技术上和哲学上的原因, "
      "RABBIT禁止这样做. 我们将把" (Q (Code "ASET'")) "当作单一的句法对象来处理 (想成"
      (Q (Code "ASETQ")) ").")
   (P "Hewitt (私人通信) 和其他人反对说, " (Code "ASET") "原语是" (Q "危险")
      "的, 因为我们不能预测哪个变量可能会被破坏, "
      "也因为它使人依赖于变量的表示 (既然人们可以" (Q "计算出")
      "一个任意的要被设置的变量). 就编程风格或者编程哲学而言, "
      "第一点是有效的反对意见. (的确, 仅仅基于这一理由, " "后来就决定从SCHEME语言中移除"
      (Code "ASET") ", 在 " (Cite "Revised Report") " 中只留下" (Code "ASET'")
      ".) 第二点只有轻微的正确性; 编译器可以将第一个参数未加引号的" (Code "ASET")
      "当作一种宏来处理. 令" (Code "V1") ", " (Code "V2") ", ..., " (Code "VN")
      "是所讨论的" (Code "ASET")
      "的出现处可访问的约束变量的名字. 这些名字都是不同的, 因为如果有两个是相同的, "
      "那么一个变量就" (Q "遮蔽")
      "了另一个, 于是我们可以省略被遮蔽的 (因而不可访问的) 那个. 那么, "
      "我们可以写下变换:"
      (CodeB "(ASET a b)  =>  ((LAMBDA (Q1 Q2)
                   (COND ((EQ Q1 'V1) (ASET' V1 Q2))
                         ((EQ Q1 'V2) (ASET' V2 Q2))
                         ...
                         ((EQ Q1 'VN) (ASET' VN Q2))
                         (T (GLOBAL-SET P Q1 Q2))))
                 a
                 b)")
      "这一变换要在" $alpha "转换过程之后进行, 该过程会重命名所有的变量; " (Code "Q1")
      "和" (Code "Q2") "是另外两个生成的变量, 保证不会与" (Code "V1") ", ..., "
      (Code "VN") "冲突. 这个展开相当明确地表明了, 我们是在与一个" (Em "符号")
      "的列表作比较, 以决定要修改哪个" (Em "变量")
      ". 变量的实际的运行时表示并没有被利用, 唯一的例外是" (Code "GLOBAL-SET")
      "运算, 它提出了一些关于全局环境的意义以及用户接口的问题, " "我们还没有准备好回答.")
   (P "(亦见" (NoteRef "aset") ".)")
   (NoteHead "old-cps")
   (P "我们在这里重现 " (Cite "Declarative") " 的附录A:")
   (P "我们在这里呈现一集用SCHEME编写的函数, "
      "它们将一个SCHEME表达式从函数式的风格转换为纯粹的延续传递风格. {注: "
      "PLASMA CPS} {译注: 这条注记在 " (Cite "Declarative") " 之中, 本报告没有收录.}"
      (CodeB "(ASET' GENTEMPNUM 0)

(DEFINE GENTEMP
  (LAMBDA (X)
    (IMPLODE (CONS X (EXPLODEN (ASET' GENTEMPNUM (+ GENTEMPNUM 1)))))))")
      (Code "GENTEMP") "创建一个新的唯一的符号, 由给定的前缀和一个唯一的数字构成."
      (CodeB "(DEFINE CPS (LAMBDA (SEXPR) (SPRINTER (CPC SEXPR NIL '#CONT#))))")
      (Code "CPS")
      " (Continuation-Passing Style) 是主函数; 其参数是要被转换的表达式. 它调用"
      (Code "CPC") " (C-P Conversion) 来做真正的工作, 然后为了方便调用" (Code "SPRINTER")
      "来美观打印结果. 符号" (Code "#CONT#")
      "被用来表示将要接收该表达式的值的隐含的延续."
      (CodeB "(DEFINE CPC
  (LAMBDA (SEXPR ENV CONT)
    (COND ((ATOM SEXPR) (CPC-ATOM SEXPR ENV CONT))
          ((EQ (CAR SEXPR) 'QUOTE)
           (IF CONT \"(,CONT ,SEXPR) SEXPR))
          ((EQ (CAR SEXPR) 'LAMBDA)
           (CPC-LAMBDA SEXPR ENV CONT))
          ((EQ (CAR SEXPR) 'IF)
           (CPC-IF SEXPR ENV CONT))
          ((EQ (CAR SEXPR) 'CATCH)
           (CPC-CATCH SEXPR ENV CONT))
          ((EQ (CAR SEXPR) 'LABELS)
           (CPC-LABELS SEXPR ENV CONT))
          ((AND (ATOM (CAR SEXPR))
                (GET (CAR SEXPR) 'AMACRO))
           (CPC (FUNCALL (GET (CAR SEXPR) 'AMACRO) SEXPR) ENV CONT))
          (T (CPC-FORM SEXPR ENV CONT)))))")
      (Code "CPC") "仅仅根据表达式" (Code "SEXPR") "的形式, 分派给若干附属例程之一. "
      (Code "ENV") "表示" (Code "SEXPR") "将在其中被求值的环境; 它是一个变量名的列表. 当"
      (Code "CPS") "最初调用" (Code "CPC") "时, " (Code "ENV") "是" (Code "NIL") ". "
      (Code "CONT") "是将要接收" (Code "SEXPR") "的值的延续. 双引号 (" (Code "\"")
      ") 类似于单引号, 只不过在加了引号的表达式之内, 任何前面带有逗号 (" (Code ",")
      ") 的子表达式都会被求值并代入 (另外, 任何前面带有at符号 (" (Code "@")
      ") 的子表达式都会作为列表片段代入). " (Code "CPC")
      "直接处理的一种特殊情形是加了引号的表达式; " (Code "CPC")
      "还会展开所遇到的任何SCHEME宏."
      (CodeB "(DEFINE CPC-ATOM
  (LAMBDA (SEXPR ENV CONT)
    ((LAMBDA (AT) (IF CONT \"(,CONT ,AT) AT))
     (COND ((NUMBERP SEXPR) SEXPR)
           ((MEMQ SEXPR ENV) SEXPR)
           ((GET SEXPR 'CPS-NAME))
           (T (IMPLODE (CONS '% (EXPLODEN SEXPR))))))))")
      "为了方便, " (Code "CPC-ATOM")
      "将改变全局原子的名字. 数字和环境中的原子不会被改变; 否则, "
      "就使用给定原子的属性表上的一个指定的名字 (下面定义的属性会将" (Q (Code "+"))
      "转换为" (Q (Code "++")) ", 等等); 再否则, 就为该名字加上前缀" (Q (Code "%"))
      ". 一旦名字被转换, 它就被转换为一个对该原子调用延续的形式. "
      "(如果提供的是空延续, 那么就返回该原子本身.)"
      (CodeB "(DEFINE CPC-LAMBDA
  (LAMBDA (SEXPR ENV CONT)
    ((LAMBDA (CN)
       ((LAMBDA (LX) (IF CONT \"(,CONT ,LX) LX))
        \"(LAMBDA (@(CADR SEXPR) ,CN)
           ,(CPC (CADDR SEXPR)
                 (APPEND (CADR SEXPR) (CONS CN ENV))
                 CN))))
     (GENTEMP 'C))))")
      (Code "LAMBDA") "表达式必须在其形参列表上添加一个额外的形参, 即提供给其体的延续. "
      (Code "CN") "保存了这个生成的形参的名字. 一个新的" (Code "LAMBDA")
      "表达式被创建, 其中添加了" (Code "CN")
      ", 并且其体在一个包含新变量的环境中被转换. 然后, 和在" (Code "CPC-ATOM")
      "中一样, 对空的" (Code "CONT") "作出相同的测试."
      (CodeB "(DEFINE CPC-IF
  (LAMBDA (SEXPR ENV CONT)
    ((LAMBDA (KN)
       \"((LAMBDA (,KN)
           ,(CPC (CADR SEXPR)
                 ENV
                 ((LAMBDA (PN)
                    \"(LAMBDA (,PN)
                       (IF ,PN
                           ,(CPC (CADDR SEXPR)
                                 ENV
                                 KN)
                           ,(CPC (CADDDR SEXPR)
                                 ENV
                                 KN))))
                  (GENTEMP 'P))))
         ,CONT))
     (GENTEMP 'K))))")
      "首先, 必须给予" (Code "IF") "的延续一个名字" (Code "KN") " (或者不如说, 保存在"
      (Code "KN")
      "中的名字; 但是为了方便, 我们将继续使用这种歧义, 因为该名字的形式的确是"
      (Code "Kn")
      ", 其中n是某个数字), 因为它将在两个地方被引用, 而我们希望避免重复代码. 然后, "
      "谓词被转换为延续传递风格, 所使用的延续将接收结果并将其称为" (Code "PN")
      ". 接着这个延续会使用一个" (Code "IF")
      "来决定要调用哪个转换后的后件. 每个后件都使用延续" (Code "KN") "来转换."
      (CodeB "(DEFINE CPC-CATCH
  (LAMBDA (SEXPR ENV CONT)
    ((LAMBDA (EN)
       \"((LAMBDA (,EN)
           ((LAMBDA (,(CADR SEXPR))
              ,(CPC (CADDR SEXPR)
                    (CONS (CADR SEXPR) ENV)
                    EN))
            (LAMBDA (V C) (,EN V))))
         ,CONT))
     (GENTEMP 'E))))")
      "这个例程处理如 [Sussman 75] {译注: 即 " (Cite "SCHEME") ".} 中所定义的"
      (Code "CATCH") ", 并在将其转换为延续传递风格时消除" (Code "CATCH")
      "的所有出现. 其想法是给予延续一个名字" (Code "EN") ", 并将" (Code "CATCH")
      "变量绑定到一个延续" (Code "(LAMBDA (V C) ...)") ", 它忽略其延续, 而是通过以其参数"
      (Code "V") "调用" (Code "EN") "来退出该catch. " (Code "CATCH") "的体使用延续"
      (Code "EN") "来转换."
      (CodeB "(DEFINE CPC-LABELS
  (LAMBDA (SEXPR ENV CONT)
    (DO ((X (CADR SEXPR) (CDR X))
         (Y ENV (CONS (CAAR X) Y)))
        ((NULL X)
         (DO ((W (CADR SEXPR) (CDR W))
              (Z NIL (CONS (LIST (CAAR W)
                                 (CPC (CADAR W) Y NIL))
                           Z)))
             ((NULL W)
              \"(LABELS ,(REVERSE Z)
                 ,(CPC (CADDR SEXPR) Y CONT))))))))")
      "这里我们使用了MacLISP中所定义的" (Code "DO") "循环 (" (Code "DO")
      "在SCHEME中实现为宏). 有两趟, 每个" (Code "DO")
      "执行一趟. 第一趟仅仅将所有带标签的" (Code "LAMBDA") "表达式的名字收集在"
      (Code "Y") "中. 第二趟使用空延续以及由" (Code "Y")
      "中所有收集的名字所扩充的环境, 转换所有的" (Code "LAMBDA") "表达式, 并将它们收集在"
      (Code "Z") "中. 最后, 使用" (Code "Z") "中的结果和转换后的" (Code "LABELS")
      "体构造出一个新的" (Code "LABELS") "."
      (CodeB "(DEFINE CPC-FORM
  (LAMBDA (SEXPR ENV CONT)
    (LABELS ((LOOP1
              (LAMBDA (X Y Z)
                (IF (NULL X)
                    (DO ((F (REVERSE (CONS CONT Y))
                            (IF (NULL (CAR Z)) F
                                (CPC (CAR Z)
                                     ENV
                                     \"(LAMBDA (,(CAR Y)) ,F))))
                         (Y Y (CDR Y))
                         (Z Z (CDR Z)))
                        ((NULL Z) F))
                    (COND ((OR (NULL (CAR X))
                               (ATOM (CAR X)))
                           (LOOP1 (CDR X)
                                  (CONS (CPC (CAR X) ENV NIL) Y)
                                  (CONS NIL Z)))
                          ((EQ (CAAR X) 'QUOTE)
                           (LOOP1 (CDR X)
                                  (CONS (CAR X) Y)
                                  (CONS NIL Z)))
                          ((EQ (CAAR X) 'LAMBDA)
                           (LOOP1 (CDR X)
                                  (CONS (CPC (CAR X) ENV NIL) Y)
                                  (CONS NIL Z)))
                          (T (LOOP1 (CDR X)
                                    (CONS (GENTEMP 'T) Y)
                                    (CONS (CAR X) Z))))))))
      (LOOP1 SEXPR NIL NIL))))")
      "这个例程是最为复杂的, 它转换形式 (函数调用). 它也分两趟进行. 第一趟使用"
      (Code "LOOP1") ", 用" (Code "X") "沿着表达式逐步向下, 将数据收集在" (Code "Y") "和"
      (Code "Z") "中. 在每一步, 如果" (Code "X")
      "的下一个元素可以平凡地求值, 那么它就以空延续被转换并添加到" (Code "Y") ", 而"
      (Code "NIL") "被添加到" (Code "Z") ". 否则, 就为该子表达式的结果创建一个临时的名字"
      (Code "TN") "并放进" (Code "Y") ", 而子表达式本身则放进" (Code "Z")
      ". 在第二趟 (那个" (Code "DO") "循环) 中, 最终的延续传递形式在" (Code "F")
      "中由内而外地构造出来. 在每一步, 如果" (Code "Z")
      "的元素非空, 那么就必须创建一个新的延续. (" (Code "CPC-FORM")
      "中实际上有一个bug, 它与受副作用影响的变量有关. 这很容易修复, 只需改变"
      (Code "LOOP1") ", 以使得即便变量可以平凡地求值, 也为变量生成临时变量. 然而, "
      "这只会使下面所呈现的例子变得晦涩, 因此就省略了.)"
      (CodeB "(LABELS ((BAR
          (LAMBDA (DUMMY X Y)
            (IF (NULL X) '|CPS ready to go!|
                (BAR (PUTPROP (CAR X) (CAR Y) 'CPS-NAME)
                     (CDR X)
                     (CDR Y))))))
  (BAR NIL
       '(+  -  *  //   ^  T  NIL)
       '(++ -- ** //// ^^ 'T 'NIL)))")
      "这个循环设置了一些属性, 以使得" (Q (Code "+")) "将翻译为" (Q (Code "++")) "而不是"
      (Q (Code "%+")) ", 等等.")
   (P "现在让我们考察" (Code "CPS") "的作用的一些例子. 首先, 让我们尝试我们的老朋友"
      (Code "FACT") ", 即迭代的阶乘程序."
      (CodeB "(DEFINE FACT
  (LAMBDA (N)
    (LABELS ((FACT1 (LAMBDA (M A)
                      (IF (= M 0) A
                          (FACT1 (- M 1) (* M A))))))
      (FACT1 N 1))))")
      "将" (Code "CPS") "应用于" (Code "FACT") "的" (Code "LAMBDA") "表达式, 产生:"
      (CodeB "(#CONT#
 (LAMBDA (N C7)
   (LABELS ((FACT1
             (LAMBDA (M A C10)
               ((LAMBDA (K11)
                  (%= M 0
                      (LAMBDA (P12)
                        (IF P12 (K11 A)
                            (-- M 1
                                (LAMBDA (T13)
                                  (** M A
                                      (LAMBDA (T14)
                                        (FACT1 T13 T14 K11)))))))))
                C10))))
     (FACT1 N 1 C7))))")
      "作为" (Code "CATCH") "消除的一个例子, 这里有一个例程, 它是对来自 [Sussman 75] 的"
      (Code "SQRT") "例程的改写:"
      (CodeB "(DEFINE SQRT
  (LAMBDA (X EPS)
    ((LAMBDA (ANS LOOPTAG)
       (CATCH RETURNTAG
         (BLOCK
           (ASET' LOOPTAG (CATCH M M))
           (IF ---
               (RETURNTAG ANS)
               NIL)
           (ASET' ANS ===)
           (LOOPTAG LOOPTAG))))
     1.0
     NIL)))")
      "这里我们用" (Q (Code "---")) "和" (Q (Code "==="))
      "作为复杂的 (并且相对无趣的) 算术表达式的省略号. 将" (Code "CPS") "应用于"
      (Code "SQRT") "的" (Code "LAMBDA") "表达式, 产生:"
      (CodeB "(#CONT#
 (LAMBDA (X EPS C33)
   ((LAMBDA (ANS LOOPTAG C34)
      ((LAMBDA (E35)
         ((LAMBDA (RETURNTAG)
            ((LAMBDA (E52)
               ((LAMBDA (M) (E52 M))
                (LAMBDA (V C) (E52 V))))
             (LAMBDA (T51)
               (%ASET' LOOPTAG T51
                       (LAMBDA (T37)
                         ((LAMBDA (A B C36) (B C36))
                          T37
                          (LAMBDA (C40)
                            ((LAMBDA (K47)
                               ((LAMBDA (P50)
                                  (IF P50
                                      (RETURNTAG ANS K47)
                                      (K47 'NIL)))
                                %---))
                             (LAMBDA (T42)
                               ((LAMBDA (A B C41) (B C41))
                                T42
                                (LAMBDA (C43)
                                  (%ASET' ANS %===
                                          (LAMBDA (T45)
                                            ((LAMBDA (A B C44)
                                               (B C44))
                                             T45
                                             (LAMBDA (C46)
                                               (LOOPTAG
                                                LOOPTAG
                                                C46))
                                             C43))))
                                C40))))
                          E35))))))
          (LAMBDA (V C) (E35 V))))
       C34))
    1.0
    'NIL
    C33)))")
      "请注意两个" (Code "CATCH")
      "都已被消除. 验证延续传递的版本正确地反映了原来的语义, 留给读者作为练习.")
   (NoteHead "operations-on-functions")
   (P "当然可以定义函数上的其他运算, 例如确定所需参数的数目, "
      "或者参数和返回值的类型, 等等. (的确, 在本论文写成之后, 就决定在 "
      (Cite "Revised Report") " 中包含这样一个运算" (Code "PROCP")
      ".) 要点在于, 函数不必遵从诸如S-表达式这样的特定表示. 在低层次上, "
      "将调用想成是一个泛型运算可能会是有用的, 它根据特定的表示来分派, "
      "并以恰当的方式来调用函数. 类似地, 一个调试软件包可能需要能够区分各种表示. "
      "然而, 在用户层次上, 或许最好隐藏这个问题, 而对于类型查询仅仅回答" (Q "函数") ".")
   (NoteHead "refinement")
   (P "自从原来的论文写成以来, 我继续改良和改进了RABBIT. "
      "这一努力包括了对于优化器的完全重写, 以使其更加高效, 同时也更加清晰. "
      "它还包括了对于 " (Cite "Revised Report")
      " 中所记录的SCHEME的变化的适应. 这项工作跨越了大约八个月的时间, "
      "因为计算机时间的可用性限制了我每晚只能测试RABBIT一两次. 因此, "
      "为这些改进所花费的实际时间远远少于每周十小时.")
   (NoteHead "side-effect-classes")
   (P "RABBIT中将副作用划分为类, 对于RABBIT的主要目标而言并不是真正必要的, "
      "我们是将其作为一个有趣的实验而进行的, 以增进我们自己的见识. "
      "我们可以轻易地想象出更加复杂的分类法. "
      "一种RABBIT没有处理的特别有意思的情形是, 将" (Code "ASET")
      "副作用划分为每个特定变量的" (Code "ASET") "; 因此对" (Code "FOO") "的"
      (Code "ASET") "将不会影响对变量" (Code "BAR")
      "的引用. 这可以以特设的方式来完成, 但是我们感兴趣的是一种更加一般的方法, "
      "它只与效应和可受影响性的集合打交道.")
   (NoteHead "subroutinization")
   (P "关于如何找出子例程化的候选表达式, 我们什么也没有说. 关于恰当策略的例子, 见 "
      (Cite "Geschke") " 和 " (Cite "Aho, Johnson, and Ullman")
      ". 我们在这里的要点是, 由于词法作用域的性质以及将" (Q "匿名") "函数写成"
      (Code "LAMBDA") "表达式的能力, SCHEME提供了一种表示这种变换的结果的理想方式.")
   (NoteHead "tail-recursive-or")
   (P "自从本论文写成以来, SCHEME语言在 " (Cite "Revised Report")
      " 中被重新定义, 以规定对" (Code "AND") "或" (Code "OR") "中的最后一个形式进行"
      (Q "尾递归") "的解释. 这一要求使得对" (Code "OR") "的重新定义成为必要, 它事实上与"
      (Code "AND") "的定义是对偶的.")
   (H2 "参考文献")
   (Ul
    (Bib "Aho, Johnson, and Ullman"
         "Aho, A.V., Johnson, S.C., and Ullman, J.D. "
         (Q "Code Generation for Expressions with Common Subexpressions.")
         " J. ACM 24, 1 (1977年1月), 146-160.")
    (Bib "Allen and Cocke"
         "Allen, Frances E., and Cocke, John. "
         (Q "A Catalogue of Optimizing Transformations.")
         " In Rustin, Randall (ed.), " (I "Design and Optimization of Compilers")
         ". Proc. Courant Comp. Sci. Symp. 5. Prentice-Hall (Englewood Cliffs, N.J., 1972).")
    (Bib "Bobrow and Wegbreit"
         "Bobrow, Daniel G. and Wegbreit, Ben. "
         (Q "A Model and Stack Implementation of Multiple Environments.")
         " CACM 16, 10 (1973年10月) pp. 591-603.")
    (Bib "Carter"
         "Carter, J. Lawrence. "
         (Q "A Case Study of a New Code Generation Technique for Compilers.")
         " Comm. ACM 20, 12 (1977年12月), 914-920.")
    (Bib "Church"
         "Church, Alonzo. " (I "The Calculi of Lambda Conversion")
         ". Annals of Mathematics Studies Number 6. Princeton University Press (Princeton, 1941). "
         "Reprinted by Klaus Reprint Corp. (New York, 1965).")
    (Bib "Coleman"
         "Coleman, Samuel S. " (I "JANUS: A Universal Intermediate Language")
         ". Ph.D. thesis. University of Colorado (1974).")
    (Bib "DEC"
         "Digital Equipment Corporation. "
         (I "DecSystem 10 Assembly Language Handbook (third edition)")
         ". (Maynard, Mass., 1973).")
    (Bib "Declarative"
         "Steele, Guy Lewis Jr. " (I "LAMBDA: The Ultimate Declarative")
         ". AI Memo 379. MIT AI Lab (Cambridge, 1976年11月).")
    (Bib "Dijkstra"
         "Dijkstra, Edsger W. " (I "A Discipline of Programming")
         ". Prentice-Hall (Englewood Cliffs, N.J., 1976).")
    (Bib "Doyle"
         "Doyle, Jon, de Kleer, Johan, Sussman, Gerald Jay, and Steele, Guy L. Jr. "
         (Q "AMORD: A Dependency-Based Problem-Solving Language.")
         " 已提交给1977 SIGART/SIGPLAN Artificial Intelligence and Programming Languages Conference.")
    (Bib "Geschke"
         "Geschke, Charles M. " (I "Global Program Optimizations")
         ". Ph.D. thesis. Carnegie-Mellon University (Pittsburgh, 1972年10月).")
    (Bib "Gries"
         "Gries, David. " (I "Compiler Construction for Digital Computers")
         ". John Wiley &amp; Sons (New York, 1971), 252-257.")
    (Bib "Hewitt"
         "Hewitt, Carl. "
         (Q "Viewing Control Structures as Patterns of Passing Messages.")
         " AI Journal 8, 3 (1977年6月), 323-364.")
    (Bib "Hewitt and Smith"
         "Hewitt, Carl, and Smith, Brian. "
         (Q "Towards a Programming Apprentice.")
         " IEEE Transactions on Software Engineering SE-1, 1 (1975年3月), 26-45.")
    (Bib "Imperative"
         "Steele, Guy Lewis Jr., and Sussman, Gerald Jay. "
         (I "LAMBDA: The Ultimate Imperative")
         ". AI Memo 353. MIT AI Lab (Cambridge, 1976年3月).")
    (Bib "Johnsson"
         "Johnsson, Richard Karl. " (I "An Approach to Global Register Allocation")
         ". Ph.D. Thesis. Carnegie-Mellon University (Pittsburgh, 1975年12月).")
    (Bib "Landin"
         "Landin, Peter J. "
         (Q "A Correspondence between ALGOL 60 and Church's Lambda-Notation.")
         " CACM 8, 2-3 (1965年2月和3月).")
    (Bib "LISP1.5M"
         "McCarthy, John, et al. " (I "LISP 1.5 Programmer's Manual")
         ". The MIT Press (Cambridge, 1962).")
    (Bib "McKeeman"
         "McKeeman, W.M. " (Q "Peephole optimization.")
         " CACM 8, 7 (1965年7月), 443-444.")
    (Bib "Moon"
         "Moon, David A. " (I "MACLISP Reference Manual, Revision 0")
         ". Project MAC, MIT (Cambridge, 1974年4月).")
    (Bib "Moses"
         "Moses, Joel. " (I "The Function of FUNCTION in LISP")
         ". AI Memo 199, MIT AI Lab (Cambridge, 1970年6月).")
    (Bib "Pratt"
         "Pratt, Vaughan R. "
         (I "CGOL: an Alternative External Representation for LISP Users")
         ". Working Paper 121. MIT AI Lab (Cambridge, 1976年3月).")
    (Bib "Revised Report"
         "Steele, Guy Lewis Jr., and Sussman, Gerald Jay. "
         (I "The Revised Report on SCHEME")
         ". MIT AI Memo 452 (Cambridge, 1978年1月).")
    (Bib "Reynolds"
         "Reynolds, John C. "
         (Q "Definitional Interpreters for Higher Order Programming Languages.")
         " ACM Conference Proceedings 1972.")
    (Bib "Sammet"
         "Sammet, Jean E. " (I "Programming Languages: History and Fundamentals")
         ". Prentice-Hall (Englewood Cliffs, N.J., 1969), 708-709.")
    (Bib "SCHEME"
         "Sussman, Gerald Jay, and Steele, Guy Lewis Jr. "
         (I "SCHEME: An Interpreter for Extended Lambda Calculus")
         ". AI Memo 349. MIT AI Lab (Cambridge, 1975年12月).")
    (Bib "Smith and Hewitt"
         "Smith, Brian C. and Hewitt, Carl. " (I "A PLASMA Primer")
         " (草稿). MIT AI Lab (Cambridge, 1975年10月).")
    (Bib "Standish"
         "Standish, T.A., et al. " (I "The Irvine Program Transformation Catalogue")
         ". University of California (Irvine, 1976年1月).")
    (Bib "Steele"
         "Steele, Guy Lewis Jr. "
         (Q "Debunking the 'Expensive Procedure Call' Myth.")
         " Proc. ACM National Conference (Seattle, 1977年10月), 153-162. "
         "修订为MIT AI Memo 443 (Cambridge, 1977年10月).")
    (Bib "Stoy"
         "Stoy, Joseph E. "
         (I "Denotational Semantics: The Scott-Strachey Approach to Programming Language Theory")
         ". MIT Press (Cambridge, 1977).")
    (Bib "Teitelman"
         "Teitelman, Warren. " (I "InterLISP Reference Manual")
         ". Revised edition. Xerox Palo Alto Research Center (Palo Alto, 1975).")
    (Bib "Wand and Friedman"
         "Wand, Mitchell, and Friedman, Daniel P. "
         (I "Compiling Lambda Expressions Using Continuations")
         ". Technical Report 55. Indiana University (Bloomington, 1976年10月).")
    (Bib "Wulf"
         "Wulf, William A., et al. " (I "The Design of an Optimizing Compiler")
         ". American Elsevier (New York, 1975)."))))
