#lang racket
(provide pcb_layout.html)
(require "dlp_defs.rkt" racket/runtime-path
         (only-in "scheme86_layout.rkt" make-point layout->svg layout->cif nets)
         (only-in "scheme86_layout_examples.rkt" two-chips-20 two-chips-24 chip-row-8))
(define-runtime-path layout.rkt "scheme86_layout.rkt")
(define-runtime-path examples.rkt "scheme86_layout_examples.rkt")
;the code in the text is taken from the program itself
;a form is the line with the given prefix, and the lines below it which are indented more
(define (form path prefix)
  (define (indent line)
    (- (string-length line) (string-length (string-trim line #:right? #f))))
  (define line*
    (dropf (file->lines path)
           (lambda (line) (not (string-prefix? (string-trim line #:right? #f) prefix)))))
  (when (null? line*) (error 'form "no ~s in ~a" prefix path))
  (define n (indent (car line*)))
  (string-join
   (map (lambda (line) (substring line n))
        (cons (car line*)
              (takef (cdr line*) (lambda (line) (> (indent line) n)))))
   "\n"))
(define (Forms path . prefix*)
  (Cb (string-join (map (lambda (prefix) (form path prefix)) prefix*) "\n")))
(define (place structure #:rotate [r 0])
  (structure (make-point 0 0) #:rotate r))
(define (Board instance scale . caption*)
  (apply Fig
         (set-attr* (layout->svg instance #:scale scale)
                    'style "display: block; margin: auto; max-width: 100%; height: auto")
         caption*))
(define (show-net net)
  (string-join (map (lambda (path) (string-join (map ~a path) ".")) net) "  "))
(define (Nets instance)
  (Cb (string-join (map show-net (nets instance)) "\n")))
(define cif-line* (string-split (layout->cif (place two-chips-20)) "\n"))
(define (Paper id . html*)
  (apply Href (string-append "scheme86.html#" id) html*))
(define $p_1 (_ $p $1))
(define $p_2 (_ $p $2))
(define $r_1 (_ $r $1))
(define $r_2 (_ $r $2))
(define pcb_layout.html
  (TnTmPrelude
   #:title "用Racket重现Scheme86的电路板布局系统"
   #:css "styles.css"
   (H1. "用Racket重现Scheme86的电路板布局系统")
   (P "SICP的作者在授课录像 (第9B讲) 中说, MIT的学生Henry Wu将Escher图形语言发展成了一种真正用于布局PC板的语言. "
      "Wu的论文" (Href "scheme86.html" "Scheme86") "有一章描述了他的"
      (Paper "layout-system" "布局系统")
      ". 论文没有提及图形语言, 但这一章所描述的大概就是那个系统. 论文只用文字说明了实现, 并给出了一个例子, 没有附上源代码. "
      "本页根据这些文字用Racket重新写出这个系统, 运行论文的例子, 并用SMathML的SVG画出结果. "
      "本页所有的图和输出, 都是在生成页面时由正文中的程序算出来的.")
   (H2. "从图形语言到布局语言" #:id "from-pictures")
   (P "在SICP的图形语言里, 一个画家是一个过程, 它接受一个框架, 然后在框架里画出自己. 组合画家得到的仍然是画家, "
      "所以组合可以无限地嵌套下去. 布局系统保留了这个想法: 一个结构也是一个过程, 它接受放置的位置, "
      "而由结构组合成的仍然是结构. 变化主要有三处.")
   (Ul
    (Li "框架可以任意拉伸和倾斜, 但芯片的尺寸是固定的. 因此, 这里的变换只有平移和四分之一圈的旋转.")
    (Li "画家画完就结束了, 外面无从得知里面有什么. 而布线需要知道" (Q "U001的第8脚在哪里")
        ", 所以结构的每个部分都有名字, 并且可以按名字查询位置.")
    (Li "图元不只是线段, 还有焊盘, 过孔和某一层上的铜线."))
   (H2. "变换" #:id "transforms")
   (P "长度的单位是密耳 (千分之一英寸), " $y "轴向上. 一个变换" (tu0 $r $p) "先逆时针旋转" $r
      "个四分之一圈, 再平移" $p ". 以" $R "记逆时针旋转四分之一圈, 那么变换的复合是"
      (MB (&= (&compose (tu0 $r_1 $p_1) (tu0 $r_2 $p_2))
              (tu0 (: (@+ $r_1 $r_2) (Mo "mod" #:attr* '((lspace "0.3em") (rspace "0.3em"))) $4)
                   (&+ $p_1 (ap (^ $R $r_1) $p_2))))
          "."))
   (P (Forms layout.rkt "(define (transform" "(define (compose-xfrm"))
   (H2. "实例是闭包" #:id "instances")
   (P "论文说实例实现为闭包, 它记住自己的位置, 所在的层, 以及下级结构和名字的关联列表, 并按照收到的消息来行动. "
      "图元的实例收到" (C "draw") "时, 从当前的设备中取出对应的绘制函数来调用:"
      (Forms layout.rkt "(define ((make-primitive")
      "复合的实例则只是复合变换, 然后让每个下级画出自己. 直到抵达图元, 才有真正的绘制:"
      (Forms layout.rkt "(define (make-compound"))
   (P (C "path") "是一路上经过的名字, 画图时用不着, 后面检查连通性时会用到. 有了这两者, "
      (C "all-of") "就只是一个没有名字的复合:"
      (Forms layout.rkt "(define (all-of"))
   (H2. "结构与符号位置" #:id "structures")
   (P (C "define-structure") "在定义时就对主体求值一次, 收集其中放置的部件, 然后返回一个过程. "
      "这个过程和图元的用法一样, 给它位置就得到实例:"
      (Forms layout.rkt "(define (make-structure" "(define-syntax-rule (define-structure"
             "(define (add-component!"))
   (P (C "(@ (U001 chip pin8))") "表示" (Q "U001里的chip里的pin8的位置") ". 它展开为对" (C "loc")
      "的调用. " (C "loc") "沿着名字逐层向下, 同时复合变换, 因而得到的是外层结构的坐标. "
      "不论中间嵌套了多少层, 转了几次, 布线的代码都不必关心:"
      (Forms layout.rkt "(define-syntax-rule (@" "(define (loc"))
   (P "查找发生在对主体求值之时, 由此有论文提到的两个性质. 一是引用的名字必须已经定义, 否则就报错. "
      "二是重新定义一个结构之后, 先前用到它的结构不会跟着改变, 必须重新求值.")
   (H2. "论文的例子" #:id "two-chips")
   (P "下面是" (Paper "layout-example" "论文的例子") ", 一字未改. 它并排放置两块芯片, 将几个引脚接地, 再从第13脚引出一条线."
      (Forms examples.rkt "(define-structure two-chips"))
   (P "论文假定" (C "bypassed-ud-24") "已经定义, 并说它是一个直立的24引脚DIP封装. 它的定义只能补上: "
      (C "chip") "是封装本身, 旁边是一个跨接电源和地的旁路电容. 我们把引脚数作为参数:"
      (Forms examples.rkt "(define (bypassed-ud"))
   (P "按照24引脚画出来是这样的, 其中红色是元件面的铜线, 蓝色是焊接面的铜线:"
      (Board (place two-chips-24) 0.4 "24引脚的封装"))
   (P "程序正常运行, 但是结果有些奇怪. 第二块芯片的第1脚对齐的是第一块的第20脚, 所以它低了四个引脚; "
      "按注释应该通到芯片顶端的那条线, 也只到了第20脚. 如果换成20引脚的封装, 一切就都吻合了: "
      "第20脚在右上角, 两块芯片对齐, 那条线通到顶端, 而注释里说是接地脚的第10脚, 也正好是这种封装惯常的接地位置:"
      (Board (place two-chips-20) 0.4 "20引脚的封装"))
   (P "所以例子里的引脚号与" (Q "24引脚") "的说法不一致. 很可能例子本来是为20引脚的芯片写的, 不过这只是推测.")
   (H2. "检查连通性" #:id "nets")
   (P "光看图不容易确定哪些引脚连在了一起, 所以我们另外写了一个小检查, 论文里没有这个部分. "
      "它找出所有相互接触的焊盘和铜线, 每一组连通的焊盘列为一行. 对于20引脚的版本, 结果是:"
      (Nets (place two-chips-20)))
   (P "注意第一行里有" (C "U001.chip.pin9") ". 例子只要求把第8脚连到第10脚, 但是直线会经过中间的第9脚. "
      "这可能是有意的, 也可能是原来的" (C "solder-connect") "会绕开, 论文没有说明. "
      "通往第13脚的那条线没有出现, 因为它的另一端还没有接到任何地方.")
   (H2. "更换后端" #:id "devices")
   (P "论文最终要输出的是CIF, 一种交给电路板制造设施的低级图形语言. 它的做法是将每个图元的绘制函数一致地替换为"
      "写出等价CIF命令的过程. 在我们的程序里, 这就是换一张表:"
      (Forms layout.rkt "(define cif-device"))
   (P "SVG后端是另一张表, 里面的函数返回SMathML的" (C "Circle") "和" (C "Polyline") "等元素. "
      "它还需要把" $y "轴翻转过来, 并给元素排序, 使得焊盘盖在铜线之上. 布局程序完全不知道自己会被画成什么. "
      "20引脚的例子输出为CIF, 共有" (number->string (length cif-line*)) "行, 开头和结尾是:"
      (Cb (string-join (append (take cif-line* 5) '("...") (take-right cif-line* 5)) "\n")))
   (P (C "R") "是圆, " (C "W") "是导线, 长度的单位是百分之一微米. 这里已经没有名字, 也没有嵌套, 只剩下坐标.")
   (H2. "用循环来布线" #:id "bus")
   (P "因为布局语言嵌入在Scheme之中, 所以语言的全部设施都可以使用. 论文举的例子是通过迭代来构造总线, "
      "但没有给出代码. 我们来写一个, 让若干芯片的第1至9脚分别连在一起:"
      (Forms examples.rkt "(define (chip-row count)"))
   (P "八块芯片的结果如下:"
      (Board (place chip-row-8) 0.22 "八块芯片共享一条总线"))
   (P "总线的每条线恰好连接各芯片的同一个引脚, 这也可以用上面的连通性检查来确认. 前三条是:"
      (Cb (string-join (map show-net (take (nets (place chip-row-8)) 3)) "\n")))
   (P "结构仍然是过程, 所以旋转整块板子只需要换一个参数, 里面的代码都不用改. 这是20引脚的例子旋转四分之一圈:"
      (Board (place two-chips-20 #:rotate 1) 0.4 "旋转之后的结构"))
   (H2. "哪些是补上的" #:id "additions")
   (P "程序的结构来自论文的描述, 但是论文没有给出的细节只能自己决定:")
   (Ul
    (Li "封装和旁路电容的具体形状与走线.")
    (Li "设计规则的数值: 焊盘和钻孔的大小, 线宽, 间距, 芯片之间的距离.")
    (Li (C "pad-clear") "的确切含义. 我们理解为从焊盘中心出发, 移动若干个刚好满足间距的距离.")
    (Li "CIF里各层的名字. 生成的文件没有用制造软件验证过.")
    (Li "SVG后端, 连通性检查和总线的例子."))
   (P "论文的系统还能交互地显示和放大结构, 这里没有重现. 论文里的微码程序也不在本页的范围之内.")
   (P "完整的程序是"
      (Href "source/scheme86_layout.rkt" "scheme86_layout.rkt") "和"
      (Href "source/scheme86_layout_examples.rkt" "scheme86_layout_examples.rkt") ".")
   ))
