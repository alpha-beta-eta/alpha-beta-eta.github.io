#lang racket
(provide jcc_p4)
(require "jcc_defs.rkt")
(define $~> (Mo "&#8669;"))
(define :larr (Mi "&larr;"))
(define :rarr (Mi "&rarr;"))
(define :darr (Mi "&darr;"))
(define $dagger (Mo "&dagger;"))
(define $monus (Mo "&#8760;"))
(define $div (Mo "&divide;"))
(define $setminus (Mo "&setminus;"))
(define-infix*
  (&~> $~>)
  (&monus $monus)
  (&div $div)
  (&setminus $setminus))
(define (Dag x) (^ x $dagger))
(define (Stores L) (: L (Mtext "-存储")))
(define (Star A) (^ A (Mo "*")))
(define $init (It "init"))
(define $fin (It "fin"))
(define $ell_init (_ $ell $init))
(define $ell_fin (_ $ell $fin))
(define $ell+1 (&+ $ell $1))
(define $m+1 (&+ $m $1))
(define $k+1 (&+ $k $1))
(define $Readin (It "Readin"))
(define $Readout (It "Readout"))
(define $Pfx (It "Pfx"))
(define $bin (It "bin"))
(define (Bin x) (app $bin x))
(define $c_01B (_ $c (Tt "01B")))
(define $c_pr (_ $c (It "pr")))
(define $c_2CM (_ $c :2CM))
(define $nop (It "nop"))
(define (Prime x) (^ x $prime))
(define :S^ (Prime :S))
(define :R^ (Prime :R))
(define :I_ell (_ :I $ell))
(define :I_1 (_ :I $1))
(define :I_2 (_ :I $2))
(define :I_k (_ :I $k))
(define :I_m (_ :I $m))
(define ~I_ell (_ (Oline :I) $ell))
(define (~I i) (_ (Oline :I) i))
(define ~p (Oline :p))
(define ~sigma (Oline $sigma))
(define $01 (setE :0 :1))
(define $01B (setE :0 :1 :B))
;instruction sequences I1;I2;...
(define (InsSeq . x*) (apply : (add-between x* $\;)))
;juxtaposed pieces of a tape
(define Tape (&split 1))
(define (Upd s x v) (: s (bra0 (&\|-> x v))))
(define (St l s) (tu0 l s))
(define (Trans p s t) (: p $vdash (&-> s t)))
(define (Trans* p s t) (: p $vdash (&->* s t)))
(define (Goto . x*) (split2 (Tt "if Xi=0 goto") $ell^ (Tt "else") $ell^^))
(define (When . x*) (apply Txt "若" x*))
(define (Ins x) (&= :I_ell x))
(define-syntax-rule (And) (Mtext "&nbsp;且&nbsp;"))
(define border* '((border "1") (cellpadding "5") (cellspacing "0")))
;grammar rows
(define (Alt . x*) (apply split4 (add-between x* $\|)))
(define :Xi+1 (Tt "Xi := Xi + 1"))
(define :Xi-1 (Tt "Xi := Xi &#8760; 1"))
(define :ifXi (split2 (Tt "if Xi=0 goto") $ell (Tt "else") $ell^))
(define (Rules73 . row*)
  (apply Tab #:attr* '((columnspacing "0.4em 0.4em 1.5em")) "left center left left"
         (map (lambda (r) (list (: :p $vdash (car r)) $-> (cadr r) (caddr r))) row*)))
(define ch7-a
  (list
   (Ch "7" "其他顺序计算模型")
   (P "现在我们定义一些新的机器模型, 它们的体系结构与WHILE或多或少有根本的不同. " (SecRef "7.1")
      "描述这些模型的一些共同特征, " (SecRef "7.2") "至" (SecRef "7.5") "给出每个模型的细节. 新的模型包括:"
      (Ul (Li "GOTO, 一个类似于WHILE的模型, 但是使用跳转而非结构化的循环;")
          (Li :TM ", 源自Turing 1936年论文的" (Em "Turing机器") ";")
          (Li :RAM ", " (Em "随机存取机器") ", 一个计算机机器语言的模型.")
          (Li :CM ", " (Em "计数器机器") ", 一个对于不可判定性的证明有用的简单模型.")))
   (P (B "致读者.") " 本章和" (SecRef "8") "引入了一系列新的计算模型, 不严格地说, 它们基于新的体系结构; 而"
      (SecRef "9") "引入了两个基于语言的模型: 一个用于一阶数据, 另一个是lambda演算, 允许任意的函数作为值.")
   (P "这三章的最终效果和目标是为Church-Turing论题提供证据: " (Em "所有的计算模型都是等价的")
      ". 达成这一目标的手段包括定义若干新的机器类型 (输入输出数据集合, 计算状态, 计算等); "
      "定义它们各种数据类型之间的编码; 以及说明一类机器或程序如何能够模拟其他类的机器或程序. "
      "其中一些构造以后还会再次用到, 那时我们将论证例如多项式时间有界的计算的健壮性.")
   (P "一些已经信服于此的读者可能希望直接跳到" (SecRef "10")
      ", 其内容是自然的不可判定问题. 为了他们, 我们指出本书后面多处用到的两个事实:"
      (Ul (Li "计数器机器, 哪怕只有两个计数器, 并且只有将其中任一个增加或减少1, "
              "或者测试其中任一个是否为零的指令, 也是一个" (Em "通用计算模型")
              ": 任何可计算函数, 在不计某种数据编码的意义下, 都可由某个双计数器程序计算. ("
              (ERef "定理" "8.7.2") ".)")
          (Li "此外, GOTO语言, 其程序本质上是WHILE程序的" (Q "流程图")
              "等价物, 也是一个通用计算模型. 未来的一些构造将基于这种表示.")))
   (Sec "7.1" "GOTO, " :TM ", " :RAM ", " :CM "的共同特征")
   (SSec "7.1.1" "数据: 由一个原子" :nil "构造的树, 由两个符号" :0 ", " :1 "构造的字符串")
   (P "不失一般性, 我们假定" (&= (Data :TM) (Star $01))
      ", 因为具有更大的纸带字母表的Turing机器可以被这样的Turing机器以至多线性的时间损失模拟, "
      "其在编码为" (Star $01) "中的字符串的符号上工作, 将" $k "个符号的字母表中的每个符号编码为"
      (: (Mo "&lceil;") (ap (Mi "log") $k) (Mo "&rceil;")) "个比特的块.")
   (P "我们对于Turing机器的呈现是非经典的, 因为它具有程序化的控制和固定的纸带字母表" $01
      ". 后面关于" (Q "加速定理") "的一节将使用经典模型, 其定义于" (SecRef "7.6") ".")
   (SSec "7.1.2" "控制结构")
   (P "计算模型GOTO, " :TM ", " :RAM ", " :CM "中的每一个都具有命令式的控制结构, 可由一个程序表达, "
      "程序即指令的有限序列: " (&= :p (split4 :I_1 :I_2 $..h :I_m))
      ". 有时这会写成带有显式标号的形式: "
      (&= :p (split4 (: :1 $:) :I_1 (: (Tt "2") $:) :I_2 $..h (: $m $:) :I_m (: $m+1 $:)))
      ". 对于各种机器类型, 每条指令" :I_ell "的确切形式会有所不同. 在其计算中的任何时刻, 程序都会处于一个形如"
      (MB (&= $s (tu0 $ell $sigma)))
      "的" (Em "状态") ", 其中" (∈ $ell (setE $1 $2 $..h $m $m+1)) "是程序标号, 而" $sigma "是" (Em "存储")
      ", 其形式因模型而异. " (Em "终止状态") "具有标号" (&= $ell $m+1) ", 表明计算已经终止. "
      "为了描述计算, 我们使用以下共同的判断形式:"
      (CTable #:attr* '((cellpadding "3"))
              (Row (B "判断形式:") (B "读作:"))
              (Row (&= (app (den :p) :x) :y) (Span :y "是以输入" :x "运行程序" :p "所得的输出"))
              (Row (Trans :p $s $s^) (Span "程序" :p "在一步之内从状态" $s "转移到状态" $s^))
              (Row (Trans* :p $s $s^) (Span "程序" :p "在0步, 1步, 或更多步之内从状态" $s "转移到状态" $s^))))
   (P "重复的控制转移" (Trans* :p $s $s^) "可以用一步转移定义如下, 对于任意的存储"
      (&cm $s $s^ (^ $s (Mo "&Prime;"))) ":"
      (MB (Tab "left left"
               (list (Trans* :p $s $s) "")
               (list (Trans* :p $s $s^)
                     (Txt "若" (Trans :p $s (^ $s (Mo "&Prime;"))) "&nbsp;且&nbsp;"
                          (Trans* :p (^ $s (Mo "&Prime;")) $s^))))))
   (P "在任何一次运行中, 存储都会根据程序的输入初始化, 而程序计算的结果会从最终存储中读出. "
      "细节因机器而异, 故我们假定给定了具有以下类型的函数, 之后再对于每个模型具体说明:"
      (MB (Tab "left center left"
               (list (: $Readin $: (Data :L)) $-> (Stores :L))
               (list (: $Readout $: (Stores :L)) $-> (Data :L)))))
   (P "最后, 我们可以定义以输入" :x "运行程序" :p "的效果: " (&= (app (den :p) :x) :y) ", 如果"
      (Ol (Li (&= (_ $sigma $0) (app $Readin :x)))
          (Li (Trans* :p (tu0 $1 (_ $sigma $0)) (tu0 $m+1 $sigma)) " {原注: 这里" (tu0 $m+1 $sigma)
              "是一个终止状态.}, 并且")
          (Li (&= :y (app $Readout $sigma)))))
   (Sec "7.2" "流程图语言GOTO")
   ((Definition "7.2.1")
    "首先, " (&= (Data :GOTO) $DD) ", 如" (ERef "定义" "9.1.1") "中那样. 令" (Tt "Vars") "是一个可数的变量集合. 我们使用约定"
    (∈ :d :e $DD) "和" (∈ :X :Y :Z (Tt "Vars")) ". 那么" (Progs :GOTO) "就是" (SecRef "7.1")
    "中那样的命令式程序的集合, 其中GOTO指令的非形式句法由以下文法给出:"
    (MB (Tab "left center left"
             (list :I $::= (Alt (Tt "X := nil") (Tt "X := Y") (Tt "X := hd Y") (Tt "X := tl Y")))
             (list "" $\| (Alt (Tt "X := cons Y Z") (split2 (Tt "if X goto") $ell :else $ell^)))))
    :if "语句中的标号" $ell "必须在" $1 "和" $m+1 "之间." (Br)
    "测试" :=? "已被省略, 因为根据" (SecRef "2.3") ", 一般的相等性可以用原子相等性表达; 而且原子只有一个, 即"
    :nil ", 对其的测试可以使用" :if "指令完成.")
   (P "注意到每个表达式至多具有一个运算符, 并且测试必须使用变量而非表达式. GOTO程序的直觉性语义如下. "
      "执行从指令" :I_1 "开始. 赋值的执行与WHILE中一样. 语句" (split2 (Tt "if X goto") $ell :else $ell^)
      "以显然的方式执行: 如果" :X "的值不是" :nil ", 那么执行从指令" :I_ell "继续, 否则就执行指令"
      (_ :I $ell^) ". {译注: 原文此处写作" (_^ :I $ell $prime) ", 应为笔误.}")
   (P "以下是" (Code "reverse") "程序的一个GOTO版本, 其中指令" (split2 :goto $ell) "和"
      (split2 (Tt "if X goto") $ell) "是" (split2 (Tt "if X goto") $ell :else $ell^)
      "的显然特殊情形的缩写. 输入将被读入" :X ", 而输出将从" :X "写出."
      (CodeB "1: Y := nil;
2: if X goto 4;
3: goto 8;
4: Z := hd X;
5: Y := cons Z Y;
6: X := tl X;
7: goto 2;
8: X := Y")
      "请注意" (Code "if") "和" (Code "goto") "的组合是如何模拟" (Code "while") "的效果的.")
   ((Definition "7.2.2")
    "考虑一个程序" (&= :p (split4 :I_1 $..h :I_m)) ". 令"
    (&= (app (Tt "Vars") :p) (setE :X (Tt "Z1") $..h (Tt "Zn")))
    "是" :p "中所有变量的集合, 并令" :X "是特别指定的" (Em "输入输出变量") "."
    (Ol (Li :p "的" (Em "存储") "是一个从" (app (Tt "Vars") :p) "到" $DD "的函数. " :p "的" (Em "状态")
            "是一个序对" (tu0 $ell $sigma) ", 其中" (&<= $1 $ell $m+1) "而" $sigma "是" :p "的一个存储.")
        (Li (&= (app $Readin :d)
                (bra0 (&cm (&\|-> :X :d) (&\|-> (Tt "Z1") :nil) $..h (&\|-> (Tt "Zn") :nil)))) ".")
        (Li (&= (app $Readout $sigma) (app $sigma :X)) ".")
        (Li "GOTO的一步转移规则见" (FigRef "7.1") ".")))
   ((Fig "7.1" "GOTO程序的一步转移规则.")
    (MB (let* ((s (St $ell $sigma))
               (next (lambda (v) (St $ell+1 (Upd $sigma :X v))))
               (Y= (lambda (v) (&= (app $sigma :Y) v)))
               (r (lambda (t . c*) (list s $-> t (apply When c*))))
               (goto2 (split2 (Tt "if X goto") $ell^ :else $ell^^)))
          (Tab #:attr* '((columnspacing "0.5em 0.5em 1.5em")) "left center left left"
               (r (next :nil) (Ins (Tt "X := nil")))
               (r (next (app $sigma :Y)) (Ins (Tt "X := Y")))
               (r (next :d) (Ins (Tt "X := hd Y")) (And) (Y= (Pair :d :e)))
               (r (next :nil) (Ins (Tt "X := hd Y")) (And) (Y= :nil))
               (r (next :e) (Ins (Tt "X := tl Y")) (And) (Y= (Pair :d :e)))
               (r (next :nil) (Ins (Tt "X := tl Y")) (And) (Y= :nil))
               (r (next (Pair :d :e)) (Ins (Tt "X := cons Y Z")) (And)
                  (&cm (Y= :d) (&= (app $sigma :Z) :e)))
               (r (St $ell^ $sigma) (Ins goto2) (And) (&!= (app $sigma :X) :nil))
               (r (St $ell^^ $sigma) (Ins goto2) (And) (&= (app $sigma :X) :nil))))))
   (Sec "7.3" "Turing机器" :TM)
   (P "这个模型是对于Turing对计算过程的分析的直接形式化, 其使用指令序列进行控制.")
   (P "首先, " (&= (Data :TM) (Star $01)) ", 故输入是一个比特串. 一个Turing机器具有一条或多条纸带. "
      "每条纸带是一个双向无限的" (Em "方格") "序列, 其中每个方格包含一个来自有限的" (Em "纸带字母表") $A
      "的符号, " $A "包括" (Q "空白符号") :B ". 在计算过程中, 方格的内容可以被测试或者覆写. "
      "在计算过程中的任何时刻, 任何纸带上都只有有限多个非空白符号.")
   (P "在文献中, 纸带字母表有时可以任意大, 但是我们使用" $01B
      ", 这是为了简单, 也因为这只会给运行时间带来小的常数变化: 与将GOTO语言限制到一个原子" :nil
      "的理由相同.")
   (P "在某一时刻的计算总状态中, 机器的每个" (Em "读写头") "都正在扫描各自纸带上的一个" (Q "当前")
      "方格, 而机器即将执行它的一条程序指令. 这指示机器对于其中一条纸带做以下事情之一: 在纸带上"
      (Em "写") "一个新的符号, 替换先前被扫描的纸带方格的内容; 将其读写头向左或向右" (Em "移动")
      "一个方格; 或者将其被扫描方格的内容与一个固定的符号" (Em "比较")
      ", 然后如果匹配就将控制转移到一条指令, 如果不匹配就转移到另一条指令.")
   ((Fig "7.2" "多带Turing机器.")
    (diagram 560 250
             (:math 20 60 #:anchor "start" #:w 110 "有限状态控制")
             (:math 20 82 #:anchor "start" #:w 110 "(程序)")
             (:rect 30 118 34 34)
             (:math 47 135 #:w 34 :p)
             (:seg 135 22 330 22) (:seg 135 46 330 46)
             (:math 232 34 #:w 190 (Tt "&hellip;B B 0 1 0 1 B B &hellip;"))
             (:math 350 34 #:anchor "start" #:w 200 "纸带1 (输入)")
             (:seg 135 86 330 86) (:seg 135 110 330 110)
             (:math 232 98 #:w 190 (Tt "&hellip;B 1 1 0 0 B B B &hellip;"))
             (:math 350 98 #:anchor "start" #:w 200 "纸带2 (初始为空白)")
             (:math 150 150 #:w 30 $..h)
             (:math 232 150 #:w 30 $..h)
             (:math 400 150 #:w 30 $..h)
             (:seg 135 190 330 190) (:seg 135 214 330 214)
             (:math 232 202 #:w 190 (Tt "&hellip;B 0 0 1 1 1 1 B &hellip;"))
             (:math 350 202 #:anchor "start" #:w 200 (Span "纸带" $k " (初始为空白)"))
             (:seg 64 122 182 49 #:arrow? #t)
             (:seg 64 132 192 113 #:arrow? #t)
             (:seg 64 146 212 187 #:arrow? #t)))
   (P "以下文法给出了指令和数据两者的句法, 从而描述了" (Progs :TM) ". 下标" (&cm $j (&<= $1 $j $k))
      "指明牵涉的是哪条纸带. 对于单带Turing机器, 下标会被省略."
      (MB (Tab #:attr* '((columnspacing "0.8em 0.8em 0.8em")) "left left center left"
               (list (: :I $:) (Tt "Instruction") $::=
                     (Alt (_ (Tt "right") $j) (_ (Tt "left") $j) (split2 (_ (Tt "write") $j) :S)
                          (split2 (_ :if $j) :S :goto $ell :else $ell^)))
               (list (: (&cm :S :S^) $:) (Tt "Symbol") $::= (Alt :0 :1 :B))
               (list (: (&cm :L :R) $:) (Tt "String") $::=
                     (: (Alt (split2 :S (Tt "String")) $epsilon) (Side "(" $epsilon "是空串)")))
               (list (: $sigma $:) (Tt "Tapes") $::= (^ (Tt "Tape") $k))
               (list "" (Tt "Tape") $::= (split2 :L (Uline :S) :R)))))
   (P "一个存储" $sigma "是由" $k "条概念上双向无限的纸带构成的" $k "元组. 为了定义转移规则, "
      "必须有限地表示纸带. 一种方法是包括所有的非空白符号, 于是完整的纸带可由在有限的纸带表示的两端"
      "各附加无限多个空白得到. 完整的存储状态由一个存储构成, 其中被扫描的符号会加上下划线. 因此, 我们定义"
      (MB (&= (Stores :TM)
              (setI (tu0 (Tape (_ :L $1) (_ (Uline :S) $1) (_ :R $1)) $..h
                         (Tape (_ :L $k) (_ (Uline :S) $k) (_ :R $k)))
                    (Txt (&cm (_ :L $i) (_ :S $i) (_ :R $i)) "如上"))))
      "这里的下划线标记了被扫描的符号" (_ :S $i) ", 而" (_ :L $i) "和" (_ :R $i) "是 (可能为空的) 符号串.")
   (P "输入和输出都是" (&= (Data :TM) (Star $01)) "中的字符串, 位于第一条纸带上, "
      "由被扫描符号右侧的所有符号构成, 一直延伸到第一个空白但不包括它. 存储的初始化和结果的读出函数定义如下:"
      (MB (Tab #:attr* '((columnspacing "0.4em 0.4em 1.2em")) "left center left left"
               (list (app $Readin :x) $= (tu0 (Tape (Uline :B) :x) (Uline :B) $..h (Uline :B))
                     (Txt "从输入的左边一格开始"))
               (list (appl $Readout
                           (Tape (_ :L $1) (_ (Uline :S) $1) (_ :R $1))
                           (Tape (_ :L $2) (_ (Uline :S) $2) (_ :R $2)) $..h
                           (Tape (_ :L $k) (_ (Uline :S) $k) (_ :R $k)))
                     $= (app $Pfx (_ :R $1)) (Txt "纸带1, 向右直到第一个" :B))))
      "其中"
      (MB (&= (app $Pfx :R)
              (Choice0
               ($epsilon (Txt "&nbsp;如果" (&= :R $epsilon) "或者" :R "以" :B "开头"))
               ((split2 :S (app $Pfx :R^))
                (Txt "&nbsp;如果" (&= :R (Tape :S :R^)) "且" (&= :S :0) "或" :1))))))
   (P "最后, 单带Turing机器的一步转移的效果由" (FigRef "7.3") "定义, 其中" :I_ell "是即将被执行的指令而"
      (∈ :S :S^ $01B) "是纸带符号. 到多带的扩展是直接的, 但是记号繁琐, 故省略.")
   ((Fig "7.3" "Turing机器的一步转移规则. {译注: 第三条规则的右侧原文写作"
         (tu0 $ell+1 (Tape :L :S^ (Uline :S) :R)) ", 最后一条规则的右侧原文写作"
         (tu0 $ell^ (Tape :L (Uline :S) :R)) ", 均应为笔误.}")
    (MB (let ((t (lambda (l . x*) (tu0 l (apply Tape x*))))
              (S_ (Uline :S)))
          (Rules73
           (list (t $ell :L S_ :S^ :R) (t $ell+1 :L :S (Uline :S^) :R) (When (Ins (Tt "right"))))
           (list (t $ell :L S_) (t $ell+1 :L :S (Uline :B)) (When (Ins (Tt "right"))))
           (list (t $ell :L :S^ S_ :R) (t $ell+1 :L (Uline :S^) :S :R) (When (Ins (Tt "left"))))
           (list (t $ell S_ :R) (t $ell+1 (Uline :B) :S :R) (When (Ins (Tt "left"))))
           (list (t $ell :L S_ :R) (t $ell+1 :L (Uline :S^) :R) (When (Ins (split2 :write :S^))))
           (list (t $ell :L S_ :R) (t $ell^ :L S_ :R) (When (Ins (split2 :if :S :goto $ell^))))
           (list (t $ell :L S_ :R) (t $ell^^ :L S_ :R)
                 (When (Ins (split2 :if :S^ :goto $ell^ :else $ell^^)) (And) (&!= :S :S^)))))))))
(define ch7-b
  (list
   (Sec "7.4" "计数器机器" :CM)
   (P "一个计数器机器程序具有有限数目的" (Em "计数器") " (也称为" (Em "寄存器") "或" (Em "单元")
      ") " (&cm (Tt "X0") (Tt "X1") (Tt "X2") $..h) "作为存储, 其中每个都存有一个自然数. 因此, "
      (&= (Data :CM) $NN) ".")
   (P "程序指令允许测试一个计数器是否为零, 或者将一个计数器的内容增加或减少1 (其中根据定义, 对于"
      (∈ $x $NN) "有" (&= (&monus $0 $1) $0) "而" (&= (&monus (@+ $x $1) $1) $x)
      "). 除了输入之外, 所有计数器的内容初始都是零. 以下文法描述了" :CM "的指令句法, 故而定义了" (Progs :CM) "."
      (MB (Tab "left center left" (list :I $::= (Alt :Xi+1 :Xi-1 :ifXi))))
      "(有时" $monus "中的点会被省略.) 可以添加额外的可计算指令, 例如" (Code "Xi := 0") ", "
      (Code "Xi := Xj") ", " (Code "if Xi = 0 goto " $ell) ", 或者" (Code "goto " $ell)
      ". 然而, 这样的扩展原则上是没有必要的, 因为它们都是以上指令集的特殊情形, 或者可以使用以上指令集模拟.")
   (P "一个存储" $sigma "是以下集合中的函数"
      (MB (&= (Stores :CM) (setI $sigma (func $sigma $NN $NN))))
      "其中对于任意的" (∈ $i $NN) ", " (app $sigma $i) "是计数器" (Tt "Xi")
      "的当前内容. 存储的初始化和结果的读出函数定义如下:"
      (MB (Tab #:attr* '((columnspacing "0.4em 0.4em 1.2em")) "left center left left"
               (list (app $Readin :x) $=
                     (bra0 (&cm (&\|-> $0 $x) (&\|-> $1 $0) (&\|-> $2 $0) $..h)) (Txt "输入在计数器0中"))
               (list (app $Readout $sigma) $= (app $sigma $0) (Txt "输出来自计数器0")))))
   (P "任何一个程序都只能引用一个固定的计数器集合. 因此, 对于执行它所用的任何存储" $sigma ", "
      (&= (app $sigma $i) $0) "对于除了一个固定的有限下标集合之外的所有下标都成立. 最后, 计数器机器的一步转移规则由"
      (FigRef "7.4") "定义.")
   ((Fig "7.4" "计数器机器的一步转移规则.")
    (MB (let ((s (St $ell $sigma)) (si (app $sigma $i)))
          (Rules73
           (list s (St $ell+1 (Upd $sigma $i (&+ $j $1))) (When (Ins :Xi+1) (And) (&= si $j)))
           (list s (St $ell+1 (Upd $sigma $i (&- $j $1)))
                 (When (Ins :Xi-1) (And) (: (&= si $j) $!= $0)))
           (list s (St $ell+1 (Upd $sigma $i $0)) (When (Ins :Xi-1) (And) (&= si $0)))
           (list s (St $ell^ $sigma) (When (Ins (Goto)) (And) (&= si $0)))
           (list s (St $ell^^ $sigma) (When (Ins (Goto)) (And) (&!= si $0)))))))
   (Sec "7.5" "随机存取机器" :RAM)
   (P "这种机器是计数器机器的扩展, 其更接近于当今的机器语言. 它具有若干包含自然数 (未初始化时为零) 的存储寄存器, "
      "以及比计数器机器丰富得多的指令集. 所允许的指令的确切范围因应用而异, 但是几乎总是包括"
      (Ol (Li "将一个寄存器复制到另一个寄存器.")
          (Li "间接寻址或索引. 这允许取出或存入编号由计算得到的寄存器.")
          (Li "一个或多个寄存器上的初等运算, 例如加减1, 以及与零比较.")
          (Li "一个或多个寄存器上的其他运算, 例如加法, 减法, 乘法, 除法, 移位, 或者按位的布尔运算 "
              "(其中寄存器的内容被视为二进制数, 即比特序列).")))
   ((Fig "7.5" "随机存取机器的图示.")
    (let ((reg (lambda (y v label)
                 (G (:rect 200 (- y 13) 28 26)
                    (:math 214 y #:w 28 v)
                    (:math 265 y #:anchor "start" #:w 120 "寄存器" label)))))
      (diagram 420 240
               (:math 20 100 #:anchor "start" #:w 110 "有限状态控制")
               (:math 20 122 #:anchor "start" #:w 110 "(程序)")
               (:rect 128 97 28 28)
               (:math 142 111 #:w 28 :p)
               (reg 20 (Mn "91") "0")
               (reg 54 (Mn "7") "1")
               (reg 88 (Mn "13") "2")
               (:math 214 126 #:w 28 (Mo "&vellip;"))
               (reg 164 (Mn "0") $i)
               (:math 214 206 #:w 28 (Mo "&vellip;"))
               (:math 295 206 #:w 28 (Mo "&vellip;")))))
   (P (Em "后继随机存取机器") :SRAM "只具有以上的指令类型1, 2, 3. 一般的" :RAM
      "运算在文献中各不相同. 尽管在某些方面相当贴近现实, 但相对于实际的机器代码而言, " :SRAM
      "仍然是一个理想化的模型. 一个理由在于, 其对于字长或者内存地址空间没有内置的限制: 它具有潜在无限数目的存储寄存器, "
      "并且每个寄存器都可以包含任意大的自然数. 尽管任何一个程序只能直接寻址常数数目的存储寄存器, "
      "但是间接寻址允许访问无界多的其他寄存器.")
   (P "以下文法描述了" :SRAM "的指令句法."
      (MB (Tab "left center left"
               (list :I $::= (Alt :Xi+1 :Xi-1 :ifXi))
               (list "" $\| (Alt (Tt "Xi := Xj") (Tt "Xi := &lt;Xj&gt;") (Tt "&lt;Xi&gt; := Xj"))))))
   (P "虽然这种机器与计数器机器类似, 但是它更为强大, 因为它允许程序从" (Em "具有计算得到的地址的单元")
      "中取值, 以及将值存入这些单元. " (Code "Xi := &lt;Xj&gt;") "的直觉含义是" (Em "间接取数") ": 寄存器"
      (Tt "Xj") "的内容是某个数" $n "; 而寄存器" (Tt "Xn") "的内容将被复制到寄存器" (Tt "Xi")
      ". 类似地, " (Code "&lt;Xi&gt; := Xj") "的效果是" (Em "间接存数") ": 寄存器" (Tt "Xi")
      "的内容是某个数" $m "; 而寄存器" (Tt "Xj") "的内容将被复制到寄存器" (Tt "Xm") ".")
   (P "这个版本几乎是最小的, 但是对于我们的目的而言已经足够. 在文献中见到的更一般的" :RAM
      "模型往往具有更大的指令集, 包括加法, 乘法, 甚至是在其参数的二进制表示上操作的带输出的有限状态自动机"
      "所计算的所有函数. 我们将论证这样的扩展并不会增大可计算函数的类. 然而, 它们可以影响多项式时间可解问题的类, "
      "因为更强大的指令可以允许在不切实际地小的时间界内构造极大的值.")
   (P :RAM "的存储具有形式"
      (MB (&= (Stores :SRAM) (setI $sigma (func $sigma $NN $NN))))
      "其中" (app $sigma $j) "是寄存器" (Tt "Xj") "的当前内容. 此外,"
      (MB (Tab #:attr* '((columnspacing "0.4em 0.4em 1.2em")) "left center left left"
               (list (app $Readin :x) $=
                     (bra0 (&cm (&\|-> $0 $x) (&\|-> $1 $0) $..h)) (Txt "输入在寄存器" (Tt "X0") "中"))
               (list (app $Readout $sigma) $= (app $sigma $0) (Txt "来自寄存器" (Tt "X0"))))))
   (P "尽管一个程序只能直接引用一个固定的寄存器集合, 但是间接操作允许访问没有出现在程序文本中的寄存器 "
      "(可能无界多). 另一方面, 除了其输入寄存器之外, 存储被初始化为零, 故在计算过程中的任何时刻, "
      "只有有限多个寄存器可以包含非零值. 因此, 机器状态可以被有限地表示 (事实上我们将会看到, 一个" :SRAM
      "可以被Turing机器模拟).")
   (P :SRAM "的一步转移规则由" (FigRef "7.6") "定义.")
   ((Fig "7.6" "后继随机存取机器的一步转移规则.")
    (MB (let* ((s (St $ell $sigma)) (si (app $sigma $i)) (sj (app $sigma $j))
               (u (lambda (x v) (St $ell+1 (Upd $sigma x v)))))
          (Rules73
           (list s (u $i (&+ si $1)) (When (Ins :Xi+1)))
           (list s (u $i (&- si $1)) (When (Ins :Xi-1) (And) (&!= si $0)))
           (list s (u $i $0) (When (Ins :Xi-1) (And) (&= si $0)))
           (list s (u $i $0) (When (Ins (Tt "Xi := 0"))))
           (list s (St $ell^ $sigma) (When (Ins (Goto)) (And) (&= si $0)))
           (list s (St $ell^^ $sigma) (When (Ins (Goto)) (And) (&!= si $0)))
           (list s (u $i sj) (When (Ins (Tt "Xi := Xj"))))
           (list s (u $i (app $sigma sj)) (When (Ins (Tt "Xi := &lt;Xj&gt;"))))
           (list s (u si sj) (When (Ins (Tt "&lt;Xi&gt; := Xj"))))))))))
(define a_1 (_ :a $1)) (define a_k (_ :a $k)) (define a_i (_ :a $i))
(define b_1 (_ :b $1)) (define b_k (_ :b $k)) (define b_i (_ :b $i))
(define M_1 (_ $M $1)) (define M_k (_ $M $k)) (define M_i (_ $M $i))
(define L_i (_ :L $i)) (define R_i (_ :R $i)) (define s_i (_ $sigma $i))
(define L_i^ (_^ :L $i $prime)) (define R_i^ (_^ :R $i $prime)) (define s_i^ (_^ $sigma $i $prime))
(define ktuple
  (tu0 $ell (tu0 a_1 b_1 M_1) $..h (tu0 a_k b_k M_k) $ell^))
(define (ell_ n) (_ $ell n))
(define $1..k (setE $1 $..h $k))
(define ab* (&cm a_1 $..h a_k))
(define (Sub-a . li*)
  (keyword-apply Ol '(#:attr*) '(((type "a"))) li*))
(define (Sub-i . li*)
  (keyword-apply Ol '(#:attr*) '(((type "i"))) li*))
(define nonblank (Star (@ (&setminus $Sigma:normal (setE :B)))))
(define ch7-c
  (list
   (Sec "7.6" "经典Turing机器")
   (P "之后我们会证明一些结果, 对于这些结果, 选择以上的Turing机器表述还是文献中通常采用的经典表述是重要的. "
      "因此, 现在我们简要地回顾经典定义.")
   ((Definition "7.6.1")
    "一个" $k "带经典Turing机器是一个五元组"
    (MB (tu0 $Sigma:normal $Q $ell_init $ell_fin $T))
    "其中"
    (Ol (Li $Sigma:normal "是一个有限字母表, 包含一个特别指定的符号" :B ";")
        (Li $Q "是一个有限的状态集合, 包括" (&cm $ell_init $ell_fin) "; 并且")
        (Li $T "是形如" (MB ktuple) "的元组的集合, 其中"
            (Sub-a (Li (∈ a_1 $..h a_k b_1 $..h b_k $Sigma:normal) ";")
                   (Li (∈ M_1 $..h M_k (setE :larr :darr :rarr)) "; 并且")
                   (Li (∈ $ell $ell^ $Q) "且" (&!= $ell $ell_fin) "."))))
    "这个Turing机器是" (Em "确定性的") ", 如果对于每个" $ell "和" ab* ", 至多存在一组"
    (&cm b_1 $..h b_k) ", " (&cm M_1 $..h M_k) "和" $ell^ "使得" (&in ktuple $T) ".")
   (P "理解这个定义最容易的办法或许是与之前的Turing机器定义进行比较. 之前的定义坚持每个Turing机器都使用相同的纸带字母表"
      $01B ", 而现在的定义允许每个机器具有其自己的纸带字母表" $Sigma:normal
      ". 而且, 之前的Turing机器由带标号的命令的序列控制, 而现在我们则有一个状态集合" $Q "以及这些状态之间的一个转移集合"
      $T ". 粗略地说, 每个状态" (∈ $ell $Q) "对应于之前定义中的一个标号, 而每个转移" (∈ $t $T) "对应于一个命令.")
   (P "例如, 考虑一个具有转移" (MB (tu0 $ell (tu0 :a :b $M) $ell^)) "的单带Turing机器. 这样的转移也可以更简单地写成一个五元组:"
      (MB (tu0 $ell :a :b $M $ell^)))
   (P "这个转移的含义是: 在状态" $ell "下, 如果被扫描的方格包含" :a ", 那么用" :b "覆写这个" :a ", 执行由" $M
      "规定的动作, 然后转到状态" $ell^ ", 其中" $M "的不同的值解释如下:"
      (MB (Tab "right left"
               (list (: $<- $:) (Txt "将读写头向左移动一个方格"))
               (list (: $darr $:) (Txt "不移动读写头"))
               (list (: $-> $:) (Txt "将读写头向右移动一个方格"))))
      "以上全部算作一步.")
   (P "元组" (MB ktuple) "规定了类似的" $k "带Turing机器状态转移: 在状态" $ell "下, 如果对于所有的" (∈ $i $1..k)
      ", 纸带" $i "上被扫描的符号是" a_i ", 那么对于所有的" (∈ $i $1..k) ", " b_i "将被写在" a_i
      "的位置上, 对于所有的" (∈ $i $1..k) ", 纸带" $i "上的读写头根据" M_i "移动, 而新的状态变为" $ell^
      ". 以上全部也算作一步. 注意到如果这个元组适用, 那么所有的" a_i "都会被" b_i "替换; 否则它们都不会被替换.")
   (P "为了将计算形式化, 我们使用" (Em "格局") ". 对于一个单带Turing机器, 格局是一个序对"
      (tu0 $ell (tu0 :L $sigma :R)) ", 其中" $ell "是当前状态, " $sigma "是当前被扫描的符号, 而" :L "和" :R
      "分别是" $sigma "左侧和右侧的纸带内容. 转移如以上所概述的那样修改格局. 计算总是从状态" $ell_init
      "开始, 被扫描的符号是空白, 左侧的纸带是空白, 而输入在右侧. 计算 (如果确实结束的话) 结束于" $ell_fin
      ", 输出在被扫描符号的右侧, 直到第一个空白. 不存在从" $ell_fin "出发的转移.")
   (P "被扫描符号左侧和右侧的纸带在任何时候都是有限的. 在例如向右移动而右侧的纸带为空的情况下, 我们只是添加一个空白.")
   (P "以下的定义将这一切精确化.")
   ((Definition "7.6.2")
    "给定一个" $k "带Turing机器" (&= $M (tu0 $Sigma:normal $Q $ell_init $ell_fin $T)) "."
    (Ol (Li $M "的一个" (Em "格局") "是"
            (&c* $Q (^ (@ (&c* (Star $Sigma:normal) $Sigma:normal (Star $Sigma:normal))) $k)) "的一个元素.")
        (Li "一个格局" $C (Em "导向") "另一个格局" $C^ ", 记作" (&~> $C $C^) ", 如果"
            (MB (Tab "left center left"
                     (list $C $= (tu0 $ell (tu0 (_ :L $1) (_ $sigma $1) (_ :R $1)) $..h
                                      (tu0 (_ :L $k) (_ $sigma $k) (_ :R $k))))
                     (list $C^ $= (tu0 $ell^ (tu0 (_^ :L $1 $prime) (_^ $sigma $1 $prime) (_^ :R $1 $prime)) $..h
                                       (tu0 (_^ :L $k $prime) (_^ $sigma $k $prime) (_^ :R $k $prime))))))
            "并且存在一个转移" (&in ktuple $T) "使得对于所有的" (&= $i (&cm $1 $..h $k)) "都有" (&= s_i a_i)
            ", 并且: {译注: 以上两个格局中的下标" $k "原文写作" $n ", 应为笔误.}"
            (Sub-a
             (Li "如果" (&= M_i :larr) ", 那么"
                 (Sub-i (Li "如果" (&= L_i $epsilon) ", 那么" (&= L_i^ $epsilon) ", " (&= s_i^ :B) ", 并且"
                            (&= R_i^ (Tape b_i R_i)) ";")
                        (Li "如果" (&= L_i (Tape $gamma $sigma)) "而" (∈ $sigma $Sigma:normal) ", 那么" (&= L_i^ $gamma)
                            ", " (&= s_i^ $sigma) ", 并且" (&= R_i^ (Tape b_i R_i)) ".")))
             (Li "如果" (&= M_i :darr) ", 那么" (&= L_i^ L_i) ", " (&= s_i^ b_i) ", 并且" (&= R_i^ R_i) ".")
             (Li "如果" (&= M_i :rarr) ", 那么"
                 (Sub-i (Li "如果" (&= R_i $epsilon) ", 那么" (&= R_i^ $epsilon) ", " (&= s_i^ :B) ", 并且"
                            (&= L_i^ (Tape L_i b_i)) ";")
                        (Li "如果" (&= R_i (Tape $sigma $gamma)) "而" (∈ $sigma $Sigma:normal) ", 那么" (&= R_i^ $gamma)
                            ", " (&= s_i^ $sigma) ", 并且" (&= L_i^ (Tape L_i b_i)) "."))
                 "{译注: 这里的" (Tape L_i b_i) "原文写作" (Tape b_i L_i) ", 应为笔误.}")))
        (Li $C "在" $m "步内导向" $C^ ", 记作" (: $C (^ $~> $m) $C^) ", 如果存在一个格局的序列"
            (&cm (_ $C $1) $..h (_ $C $m+1)) "使得" (&= $C (_ $C $1)) "且" (&= $C^ (_ $C $m+1)) ".")
        (Li "对于" (∈ $x $y nonblank) ", 我们记" (&= (app $M $x) $y) ", 如果对于某个" $m
            (MB (Tab "left left"
                     (list (tu0 $ell_init (tu0 $epsilon :B $x) (tu0 $epsilon :B $epsilon) $..h
                                (tu0 $epsilon :B $epsilon))
                           (^ $~> $m))
                     (list (tu0 $ell_fin (tu0 (_ :L $1) (_ $sigma $1) (Tape $y (_ :R $1)))
                                (tu0 (_ :L $2) (_ $sigma $2) (_ :R $2)) $..h
                                (tu0 (_ :L $k) (_ $sigma $k) (_ :R $k)))
                           "")))
            "其中" (_ :R $1) "要么是" $epsilon ", 要么以" :B "开头.")
        (Li $M (Em "判定") "一个集合" (&sube $L nonblank) ", 如果"
            (MB (&= (app $M $x)
                    (Choice0 (:1 (Txt "&nbsp;对于每个" (∈ $x $L)))
                             (:0 (Txt "&nbsp;对于每个" (∈ $x (&setminus nonblank $L))))))))))
   ((Example "7.6.3")
    "以下是一个单带Turing机器" $M ", 其以一进制数系中的一个数为输入, 返回其后继作为输出, 即对于所有的一进制数" $x "有"
    (&= (app $M $x) (Tape $x :1)) "."
    (Ol (Li (&= $Sigma:normal $01B) ";")
        (Li (&= $Q (setE (ell_ $1) (ell_ $2) (ell_ $3) (ell_ $4))) ";")
        (Li (&= $ell_init (ell_ $1)) ";")
        (Li (&= $ell_fin (ell_ $4)) ";")
        (Li (&= $T (setE (tu0 (ell_ $1) :B :B :rarr (ell_ $2))
                         (tu0 (ell_ $2) :1 :1 :rarr (ell_ $2))
                         (tu0 (ell_ $2) :B :1 :larr (ell_ $3))
                         (tu0 (ell_ $3) :1 :1 :larr (ell_ $3))
                         (tu0 (ell_ $3) :B :B :darr (ell_ $4)))) "."))
    "机器启动时被扫描的符号是" :B ", 左侧是空白纸带, 右侧是输入" (Tape :1 $..c :1)
    ". 因此, 它首先 (第一个转移) 向右移动一步. 然后 (第二个转移), 只要看到的是" :1
    ", 它就向右移动一步. 当它到达这些" :1 "之后的空白时, 它将空白替换为一个额外的" :1
    " (第三个转移). 接着它向左移动, 以回到最初的空白 (第四个转移), 而当它到达时, 它就终止 (第五个转移)." (Br)
    "以下是一个计算相同函数的更加聪明的机器:"
    (Ol (Li (&= $Sigma:normal $01B) ";")
        (Li (&= $Q (setE (ell_ $1) (ell_ $2))) ";")
        (Li (&= $ell_init (ell_ $1)) ";")
        (Li (&= $ell_fin (ell_ $2)) ";")
        (Li (&= $T (setE (tu0 (ell_ $1) :B :1 :larr (ell_ $2)))) ".")))
   (P "注意到每个转移都必须向被扫描的方格写入某些东西. 为了只是移动读写头, 必须向被扫描的方格写入与其中已有的符号相同的符号. 例如,"
      (MB (tu0 (ell_ $1) :B :B :rarr (ell_ $2)))
      "是以上例子中的第一个转移, 其将读写头向右移动一个方格. 令" $nop "是三元组" (tu0 :B :B :darr)
      "的缩写是方便的. 若我们知道被扫描的方格是空白, 那么这个操作既不移动读写头, 也不向纸带写入任何东西" --
      "它执行的是一个" (Q "空操作") ".")
   (H3 "练习")
   ((Ex "7.1") "表明一个带有若干一维数组的程序可以在" :RAM "中模拟.")
   ((Ex "7.2") "表明没有必要假定每个内存单元都初始化为0."
    (Ol (Li "说明给定任意如上定义的" :CM "程序" :p ", 如何构造一个" :CM "程序" :q ", 其具有和" :p
            "相同的输入输出行为, 而不论其内存的初始状态如何. (一个容易的练习.)")
        (Li "* 表明对于任意如上定义的" :RAM "程序" :p ", 这也成立. (一个更微妙的练习.)")))
   ((Ex "7.3")
    (Ol (Li "表明如果以" $x "的二进制表示作为输入, 那么函数" (&+ $x $1) "可由Turing机器计算.")
        (Li "表明给定形如" (Tape :x :B :y) "的输入, 其中" (∈ :y :x (Star $01)) ", Turing机器可以判定是否"
            (&= :x :y) ". 如果方便的话, 可以假定一个比" $01B "更大的字母表.")))
   ((Ex "7.4") "说明如何在如上定义的计数器机器上模拟指令" (Code "Xi := 0") ", " (Code "Xi := Xj") ", "
    (Code "goto " $ell) ", 以及" (Code "if Xi &ne; 0 goto " $ell " else " $ell^) ".")
   ((Ex "7.5") "表明计数器机器可以计算函数" (&cm (&+ $x $y) (&cdot $2 $x) (&/ $x $2)) ".")
   ((Ex "7.6") "* 本练习和下一个练习关心" :SRAM "程序的自解释器的构造. 第1部分: 设计一种恰当的方式将构成一个" :SRAM
    "程序的指令序列表示为内存中的" :SRAM "数据. (提示: 你可能会希望使用多于一个的内存单元来容纳一条指令.)")
   ((Ex "7.7") "* 第2部分: 概述" :SRAM "程序的自解释器的运作. 其可以将被解释的程序存储在奇数内存位置, 并且可以用解释器的内存单元"
    (&cdot $2 (It "loc")) "来表示被解释程序的内存单元" (It "loc") ".")
   ((Ex "7.8") "证明函数" (&= (app $f $x) (Txt "最大的" $u "使得对于某个" $y "有" (&= $x (&cdot (^ $3 $u) $y))))
    "是" :CM "可计算的.")
   (H3 "参考文献")
   (P "GOTO的数据结构非常类似于一阶LISP或Scheme的数据结构, 而其控制结构非常类似于早期的命令式语言, 例如BASIC. "
      "计数器机器和随机存取机器最初由Shepherdson和Sturgis " (Cites 163)
      " 研究, 现在在复杂度理论中非常流行, 例如在Aho, Hopcroft和Ullman的书 " (Cites 2) " 中.")
   (P :SRAM "以及等价的" (Em "存储修改机器") "由Schönhage " (Cites 160) " 研究. Turing机器于 " (Cites 170)
      " 中引入, 并在可计算性理论和复杂度理论中得到了广泛的研究. Papadimitriou的书 " (Cites 138)
      " 对于复杂度理论和计算模型给出了大规模的介绍, 而 " (Cites 173) " 涵盖了更为广阔的范围.")))
(define (Compiled-p end)
  (&= ~p (InsSeq (~I $1) (~I $2) (: $..h (~I $k)))))
(define ch8-a
  (list
   (Ch "8" "可计算性的健壮性")
   (P "在本章中, 我们着手论证Church-Turing论题, 办法是证明前一章引入的所有不同模型都等价于之前引入的WHILE模型. "
      "{原注: 而且是有效地等价: 任意两者之间都有可计算的编译函数.} 结果是, 不限制资源界的可计算性对于以下所有的语言都是等价的: "
      :WHILE ", " :I ", " :GOTO ", " :CM ", " :2CM ", " :RAM ", " :TM
      ". 这意味着关于WHILE的许多结果可以直接搬到其他模型上. 例如, 停机问题对于以上所有的语言都是不可判定的.")
   (P (SecRef "8.1") "呈现了等价性证明的概览. 然后, " (SecRef "8.2") "至" (SecRef "8.7")
      "通过编译和解释的手段证明各种等价性.")
   (Sec "8.1" "概览")
   (P (FigRef "8.1") "给出了本章中的翻译和解释的概览. 图中的标记概括了所用的技术. 等价性的证明有三种变体:"
      (Ol (Li "对于一对语言" (&cm :X :Y) ", 说明如何将任意的" :X "-程序" :p "编译为一个等价的" :Y "-程序" :q
              " (可能伴随着数据表示的改变, 如" (ERef "定义" "3.3.3") ").")
          (Li "对于一对语言" (&cm :X :Y) ", 说明如何用" :Y "编写" :X "的解释器.")
          (Li "其余的带有标记" $sub "的弧是平凡的. 例如, 每个" :2CM "-程序都是一个具有完全相同的计算含义的" :CM "-程序.")))
   (P (FigRef "8.2") "展示了每个计算模型中的数据和存储的形式. 从" :WHILE "到" :I "的编译已在" (SecRef "3.7.1")
      "中处理; 这牵涉到将多变量程序编码为只有一个变量" :X "的程序.")
   ((Fig "8.1" "计算模型之间的等价性.")
    (let ((lab (lambda (x y a . c*) (keyword-apply :math '(#:anchor #:size #:w) (list a 14 180) x y c*)))
          (U (Mi "&cup;")))
      (diagram 640 320
               (:math 96 67 :WHILE) (:math 96 146 :I) (:math 96 262 :F)
               (:math 285 146 :GOTO) (:math 385 67 :TM) (:math 500 67 :RAM)
               (:math 500 146 :SRAM) (:math 500 270 :CM) (:math 605 270 :2CM)
               (:seg 90 80 90 131 #:arrow? #t) (:seg 104 133 104 82 #:arrow? #t)
               (lab 80 106 "end" "编码") (lab 112 106 "start" U)
               (:seg 90 160 90 247 #:arrow? #t) (:seg 104 249 104 162 #:arrow? #t)
               (lab 80 204 "end" "解释") (lab 114 204 "start" "解释")
               (:seg 112 140 258 140 #:arrow? #t) (:seg 260 154 114 154 #:arrow? #t)
               (lab 186 126 "middle" "拆分表达式") (lab 186 168 "middle" "Böhm-Jacopini")
               (:seg 370 78 306 134 #:arrow? #t)
               (lab 325 94 "end" "纸带作为两个列表")
               (:seg 480 67 402 67 #:arrow? #t)
               (lab 441 26 "middle" "序对") (lab 441 46 "middle" "(地址, 内容) 的列表")
               (:seg 500 133 500 82 #:arrow? #t) (lab 488 106 "end" U)
               (:seg 500 256 500 162 #:arrow? #t) (lab 488 206 "end" U)
               (:seg 306 158 482 262 #:arrow? #t)
               (lab 376 224 "end" "元组函数")
               (:seg 516 264 584 264 #:arrow? #t) (:seg 586 278 518 278 #:arrow? #t)
               (lab 551 248 "middle" "配对") (lab 551 296 "middle" $sup))))
   (Sec "8.2" "从GOTO到WHILE以及反方向")
   ((Proposition "8.2.1") "存在一个从WHILE到GOTO的编译函数.")
   ((proof) "使用标准技术; 见练习.")
   (P "以上命题的逆命题也成立. 经典的" (Em "Böhm-Jacopini构造")
      "实际上表明, 通过添加一个额外的" (Q "指令计数器") "变量, 每个程序都可以写成一个while循环的形式 (而没有goto). 例如, "
      (SecRef "7.2") "的" (Code "reverse") "程序的GOTO版本可以转换回" (FigRef "8.3")
      "所示的WHILE程序, 其中我们使用了" (SecRef "2.1.6") "的数字.")
   ((Proposition "8.2.2") "存在一个从GOTO到WHILE的编译函数.")
   ((proof) "见练习.")
   ((Fig "8.2" "数据和存储的形式.")
    (let ((r (lambda (L d s) (Row L d (func $sigma $NN s) (app $sigma $0) (app $sigma $0)))))
      (CTable #:attr* border*
              (Row (Span "语言" :L) (Data :L) (Stores :L) "输入" "输出")
              (Row :TM (Star $01) (&= $sigma (split2 :L (Uline :S) :R)) (split2 (Uline :B) :R) :R)
              (r :GOTO $DD $DD)
              (r (Span :WHILE "和" :I) $DD $DD)
              (r :CM $NN $NN)
              (r :RAM $NN $NN))))
   ((Fig "8.3" "将Böhm-Jacopini构造用于" (Code "reverse") "的结果.")
    (CodeB "read X;
  C := 1;
  while C do
    if (=? C 1) then { Y := nil; C := 2 };
    if (=? C 2) then { if X then C := 4 else C := 3};
    if (=? C 3) then { C := 8 };
    if (=? C 4) then { Z := hd X; C := 5 };
    if (=? C 5) then { Y := cons Z Y; C := 6 };
    if (=? C 6) then { X := tl X; C := 7 };
    if (=? C 7) then { C := 2 };
    if (=? C 8) then { X := Y; C := 0 };
write X"))
   (P "有一个争论, 有时会在本科生的编程课程中遇到, 即在编程中使用goto语句是否可以接受. 人们常常声称GOTO程序是非结构化的, "
      "而WHILE程序是结构良好的. 前面的例子表明, WHILE程序可以与GOTO程序一样地非结构化. "
      "然而在实践中, 使用WHILE程序往往会产生结构更好的程序.")
   (P "前面的定理与Kleene关于递归函数的范式定理 (" (ERef "定理" "13.4.3")
      ") 有关, 因为它表明任何WHILE程序都可以写成形式"
      (CodeB "read X;
  Y := 1;
  while Y do C;
write X")
      "其中" :C "不包含任何while循环 (除了那些宏机制用以编写if语句所需要的).")
   (Sec "8.3" "改变数据的编译")
   (P "剩余的各种机器类型具有不同形式的输入输出数据, 这使得在不同的数据域之间来回转换成为必要. " (FigRef "8.4") "和"
      (FigRef "8.5") "展示了我们将用来表示一种机器类型的数据以供另一种机器类型模拟的编码. (用于" $c_pr "的记号"
      (ang0 (&cm (Mi "_") (Mi "_"))) "很快就会定义.)")
   ((Fig "8.4" "机器模型之间的数据编码.")
    (let ((lab (lambda (x y . c*) (keyword-apply :math '(#:anchor #:w) '("start" 200) x y c*))))
      (diagram 520 270
               (lab 212 30 (&= (Star $01) (Data :TM)))
               (lab 70 140 (&= $DD (Data :GOTO)))
               (lab 350 140 (&= $NN (Data :2CM)))
               (lab 232 250 (&= $NN (Data :RAM) (Data :CM)))
               (:seg 226 46 112 124 #:arrow? #t) (:math 150 74 $c_01B)
               (:seg 112 156 224 238 #:arrow? #t) (:math 150 208 $c_pr)
               (:seg 240 236 240 50 #:arrow? #t) (:math 262 140 $bin)
               (:seg 254 236 368 156 #:arrow? #t) (:math 334 206 $c_2CM))))
   (SSec "8.3.1" "模拟的共同特征")
   (P "所有的模拟都是通过对于程序指令的逐步模拟进行的. 确立可以将模型" :L "的计算正确地嵌入到" :M
      "的计算之中的过程可以总结如下, 其遵循" (ERef "定义" "3.3.3") "的模式:"
      (Ol (Li "定义一个一对一的数据编码" (func $c (Data :L) (Data :M)) ".")
          (Li "定义任意的存储" (∈ $sigma (Stores :L)) "由一个存储" (∈ ~sigma (Stores :M)) "的表示.")
          (Li "定义从一个" :L "-程序" (&= :p (InsSeq :I_1 :I_2 $..h :I_k)) "构造一个" :M "-程序"
              (&= ~p (InsSeq (~I $0) (~I $1) (~I $2) (: $..h (~I $k)) (~I $k+1))) "的方法." (Br)
              "这里的" (~I $0) "和" (~I $k+1) " (如果存在的话) 分别是准备模拟所需的" (Q "初始化")
              "代码, 以及以所需的最终格式交付结果的" (Q "清理") "代码.")
          (Li "证明" ~p "正确地模拟了" :p "的动作.")))
   (P "除了构造并不平凡的场合, 我们基本上会略过正确性问题, 希望读者会觉得其他的构造足够直接, 不需要形式化的证明.")
   ((Fig "8.5" "编码函数. {译注: " $c_pr "定义中的1与" (SecRef "8.6")
         "不一致, 那里假定" (&= (app $c_pr (: (_ :d $1) pair-dot (_ :d $2)))
                                      (&cdot (^ $2 (app $c_pr (_ :d $1))) (^ $3 (app $c_pr (_ :d $2))))) ".}")
    (CTable #:attr* border*
            (Row (B "编码函数" $c) (Span (B $c "的定义")))
            (Row (func $c_01B (Star $01B) $DD)
                 (Span (&= (app $c_01B (Tape a_1 (_ :a $2) $..h a_k))
                           (Lst (_^ :a $1 $dagger) (_^ :a $2 $dagger) $..c (_^ :a $k $dagger)))
                       " (以列表记号)" (Br)
                       "其中" (&= (Dag :B) :nil) ", " (&= (Dag :0) (Pair :nil :nil)) ", "
                       (&= (Dag :1) (Pair :nil (Pair :nil :nil)))))
            (Row (func $c_pr $DD $NN)
                 (Span (&= (app $c_pr :nil) $0) "而"
                       (&= (app $c_pr (: (Tt "d1") pair-dot (Tt "d2")))
                           (&+ $1 (&cdot (^ $2 (app $c_pr (Tt "d1"))) (^ $3 (app $c_pr (Tt "d2"))))))))
            (Row (func $bin $NN (Star $01))
                 (Span (&= (app $bin $v) (Txt $v "的最短二进制表示"))))
            (Row (func $c_2CM $NN $NN)
                 (&= (app $c_2CM $v) (^ $2 $v)))))))
(define $c_23 (_ $c (Mn "23")))
(define $c_24 (_ $c (Mn "24")))
(define dots (Tt "&hellip;"))
(define blk (Tt "B10111B"))
(define rest-blocks (split2 (Bin $c_24) dots :B (Bin (_ $c $k)) :B))
(define ch8-b
  (list
   (Sec "8.4" "将" :RAM "编译到" :TM)
   (P "我们从最复杂的编译开始, 即从最复杂的机器类型 (" :RAM ") 到一个相当简单的机器类型 (Turing机器).")
   (P "首先, 为了简化构造, 我们将" :RAM "的指令缩减为一个可称为RISC或者说" (Q "精简指令集")
      "的版本, 其使用寄存器" (Tt "X0") "作为累加器, 并具有指令形式:"
      (MB (Tab "left center left"
               (list :I $::= (Alt (Tt "X0 := X0 + 1") (Tt "X0 := X0 &#8760; 1") (split2 (Tt "if X0 = 0 goto") $ell)))
               (list "" $\| (Alt (Tt "X0 := Xi") (Tt "Xi := X0") (Tt "X0 := &lt;Xi&gt;") (Tt "&lt;X0&gt; := Xi")))
               (list "" $\| (Txt "其他运算: &nbsp;" (Tt "X0 := X0 Operation Xi"))))))
   (P "显然任何" :RAM "程序都可以被转换为一个等价的精简形式的程序, 其运行时间至多增加到原来的一个小的常数倍.")
   (P "模拟一个RISC " :RAM "程序" :p "的Turing机器将具有如下表所示的4条纸带, 其使用" (FigRef "8.5") "的二进制编码"
      (func $bin $NN (Star $01)) ". 对于每种纸带形式, 我们以下划线标记了" (Q "标准扫描位置")
      ". 这是在模拟任意两条" :RAM "指令之间扫描头所要占据的位置.")
   (P "前两条纸带表示" :RAM "存储"
      (&= $sigma (bra0 (&cm (&\|-> (_ $a $0) (_ $c $0)) $..h (&\|-> (_ $a $k) (_ $c $k)))))
      "中非零条目的位置和值. 第三条纸带是累加器" (Tt "X0") ", 第四条是用于各种目的的辅助" (Q "草稿") "纸带.")
   (P "注意到" (Q "标准扫描位置") "可以很容易地定位: 既然所有的数字编码都至少具有一个比特, 那么它总是任何纸带的非空白内容左侧的第一个"
      (Tt "BB") "中最右边的那个" :B "."
      (CTable #:attr* border*
              (Row (B "纸带编号") (B "纸带名称") (B "纸带形式, 标准扫描位置"))
              (Row "1" "地址"
                   (split2 dots :B (Uline :B) (Bin (_ $a $0)) :B (Bin (_ $a $1)) dots :B (Bin (_ $a $k)) (Tt "BB") dots))
              (Row "2" "内容"
                   (split2 dots :B (Uline :B) (Bin (_ $c $0)) :B (Bin (_ $c $1)) dots :B (Bin (_ $c $k)) (Tt "BB") dots))
              (Row "3" (Span "累加器" (Tt "X0")) (split2 dots (Uline :B) $..c :B dots))
              (Row "4" "草稿" (split2 dots (Uline :B) $..c :B dots))))
   (P (Em "初始化代码") ": " :RAM "程序的输入" (Bin $i) "在纸带1上. 首先将其复制到纸带2, 并在纸带1上放置" :0
      ", 表示单元0包含值" (Bin $i) ". 在此之后, 两个扫描头都向左移动一个位置以处于标准位置. " (Em "终止代码")
      ": 纸带2上的第一个值" (Bin (_ $c $0)) "被复制到纸带1上, 所有其他的信息都被擦除.")
   (P "模拟由三个例子描述; 读者可以补全其余的部分."
      (Ol (Li (Code "X0 := X0 + 1") ":" (Br)
              "找到累加器纸带3 (的非空白部分) 的右端. 只要可能, 就反复地将其上的" :1 "替换为" :0
              ", 并向左移动一个位置. 当遇到" :0 "或" :B "时, 将其改为" :1 ", 并向左移动一格, 以停在标准位置.")
          (Li (Code "X23 := X0") ":" (Br)
              "在纸带1和纸带2上向右扫描, 每次一个" :B "块, 直到到达纸带1的末端, 或者纸带1包含一个块" blk
              ". (注: 10111是二进制记号下的23.)" (Br)
              "如果到达了纸带1的末端, 那么位置23之前没有出现过. 添加它, 办法是在纸带1的末端写上" (Tt "10111")
              ", 并将纸带3 (" (Tt "X0") "的值) 复制到纸带2上; 然后回到标准位置." (Br)
              "然而, 如果在纸带1上找到了" blk ", 那么纸带2上正在扫描的是" (Bin $c_23) ". 在这种情况下, 必须覆写它, 其操作如下:"
              (Ul (Li "将" rest-blocks "复制到草稿纸带4上;")
                  (Li "将纸带3 (" (Tt "X0") "的值) 复制到纸带2上" (Bin $c_23) "的位置;")
                  (Li "写入" :B "并将纸带4复制到纸带2上, 从而在新的" (Bin $c_23) "之后恢复剩余部分"
                      rest-blocks "; 最后")
                  (Li "回到标准位置.")))
          (Li (Code "X0 := &lt;X23&gt;") ":" (Br)
              "从纸带1和纸带2的左端开始, 在两者上向右扫描, 每次一个" :B "块, 直到到达纸带1的末端, 或者纸带1包含一个带有" blk "的块." (Br)
              "如果到达了末端, 那么什么也不做, 因为" (&= $c_23 $0) "而纸带3已经包含了" (_ $c $0) "." (Br)
              "如果在纸带1上找到了" blk ", 那么纸带2上正在扫描的是" (Bin $c_23) ". 将" (Bin $c_23)
              "复制到纸带4上. 如上, 并行地搜索纸带1和纸带2, 直到在纸带1上找到位置" (split2 :B (Bin $c_23) :B)
              ", 或者遇到纸带1的末端. 如果到达了末端, 那么在纸带3上写入" :0 ", 因为" (&= (_ $c $c_23) $0)
              ". {译注: 原文此处写作" (&= (_ $c $c_23) (_ $c $0)) ", 应为笔误.} 否则, 将与纸带1相应的纸带2的块复制到纸带3上, "
              "因为这个纸带2的块包含" (Bin (_ $c $c_23)) ", 然后回到标准位置.")))
   (P "最后, " (Q "其他运算") (Code "X0 := X0 Operation Xi")
      "可以被模拟, 只要它们指称自然数上的Turing可计算函数. 这对于已提出的各种" :RAM "模型中的所有运算都成立.")
   (Sec "8.5" "将" :TM "编译到" :GOTO)
   (P "为了记号上的简单, 我们描述如何将单带Turing机器程序编译为等价的GOTO程序; 到多带的扩展是显然而简单的. 我们遵循"
      (Q "共同模式") ". 将Turing机器的纸带编码为GOTO值使用的是定义于" (FigRef "8.5") "中的编码" $c_01B ".")
   (P "一个Turing机器存储" (&= $sigma (split2 :L (Uline :S) :R)) "将由三个GOTO变量" (&cm (Tt "Lf") :C (Tt "Rt"))
      "表示, 它们的值与纸带的各部分以如下方式相关联: " (&= :C (Dag :S)) " (记号定义于" (FigRef "8.5") "), "
      (&= (Tt "Rt") (app $c_01B :R)) ", 而" (&= (Tt "Lf") (app $c_01B (^^ :L (Mo "&tilde;")))) ", 其中"
      (^^ :L (Mo "&tilde;")) "是反向书写的" :L ", 即最后一个符号在最前.")
   (P "一个Turing机器程序" (&= :p (InsSeq :I_1 :I_2 (: $..h :I_k))) "被编译为一个进行模拟的GOTO程序"
      (Compiled-p #f) ", 其中每个" (~I $i) "都是接下来定义的GOTO命令的序列 (带有一些为了可读性的句法糖)."
      (CTable #:attr* '((cellpadding "6"))
              (Row (B :TM "命令") (B "GOTO代码必须达成"))
              (Row (Code "right")
                   (Span (Code "if (=? Rt nil) then Rt := (nil . nil);") (Br)
                         (Code "Lf := cons C Lf; C := hd Rt; Rt := tl Rt;")))
              (Row (Code "left")
                   (Span (Code "if (=? Lf nil) then Lf := (nil . nil);") (Br)
                         (Code "Rt := cons C Rt; C := hd Lf; Lf := tl Lf;")))
              (Row (Code "write S") (Span (Code "C := d") ", 其中" (&= :d (Dag :S))))
              (Row (Code "if S goto " $ell)
                   (Span (Code "if C = d then goto " $ell) ", 其中" (&= :d (Dag :S))))))
   (P "对于Turing机器输入" (Tape (Uline :B) :R) ", 初始的GOTO存储是"
      (MB (bra0 (&cm (&\|-> (Tt "Rt") (app $c_01B :R)) (&\|-> :C :nil) (&\|-> (Tt "Lf") :nil))) ".")
      "证明" ~p "正确地模拟了" :p "的动作是直接的.")
   (Sec "8.6" "将" :GOTO "编译到" :CM)
   (P :CM "程序的值是自然数, 故我们使用定义于" (FigRef "8.5") "中的" $c_pr "以数字表示" $DD
      "中的树结构. 对于每个具有值" $x "的GOTO变量, 都会有一个相应的具有值" (app $c_pr $x) "的" :CM
      "变量. 因此, 每个" :CM "变量都会具有值" $0 "或者对于某些" (&cm $u $v) "的" (&cdot (^ $2 $u) (^ $3 $v))
      "; 并且" $u "和" $v "两者都会具有相同的性质 (递归地).")
   (P "一个GOTO程序" (&= :p (InsSeq :I_1 :I_2 (: $..h :I_k))) "被编译为一个进行模拟的" :CM "-程序"
      (Compiled-p #f) ", 其中每个" (~I $i) "都是接下来定义的扩展" :CM "命令的序列 (带有一些为了可读性的句法糖)."
      (let ((Xi= (&= (Tt "Xi") (&cdot (^ $2 $u) (^ $3 $v)))))
        (CTable #:attr* '((cellpadding "3"))
                (Row (B "GOTO命令") (B "扩展" :CM "代码"))
                (Row (Code "Xi := nil") (Code "Xi := 0"))
                (Row (Code "Xi := cons Xj Xk") (Span (Code "Xi := ") (&cdot (^ $2 (Tt "Xj")) (^ $3 (Tt "Xk")))))
                (Row (Code "Xi := hd Xj") (Span (Code "Xi := ") $u ", 其中" (&= (Tt "Xj") (&cdot (^ $2 $u) (^ $3 $v)))))
                (Row (Code "Xi := tl Xj") (Span (Code "Xi := ") $v ", 其中" (&= (Tt "Xj") (&cdot (^ $2 $u) (^ $3 $v)))))
                (Row (Code "if Xi = a goto " $ell)
                     (Span (Code "if Xi = ") (app $c_pr :a) (Code " then goto " $ell)))))
      "{译注: 第三行和第四行中的" (Tt "Xj") "原文写作" (Tt "Xi") ", 应为笔误.}")
   (P "证明" ~p "正确地模拟了" :p "的动作是直接的. 剩下的唯一任务是表明这些扩展" :CM "命令实际上都是" :CM "可计算的.")
   ((Definition "8.6.1")
    "函数" (func $f (^ $NN $k) $NNb) "是" :CM (Em "可计算的") ", 当且仅当存在一个带有计数器"
    (&cm (Tt "X1") $..h (Tt "Xk")) "的" :CM "-程序" :q "使得如果"
    (&= (_ $sigma $0) (bra0 (&cm (&\|-> $1 (_ $x $1)) $..h (&\|-> $k (_ $x $k)) (Txt "所有其他的" (&\|-> $i $0)))))
    "且" (∈ $y (_ $x $1) $..h (_ $x $k) $NN) ", 那么"
    (MB (Txt (&= (appl $f (_ $x $1) $..h (_ $x $k)) $y) "&nbsp;当且仅当&nbsp;"
             (Trans* :q (_ $sigma $0) (bra0 (&cm (&\|-> $0 $y) $..h)))))
    "{译注: 这里的" (_ $x $k) "原文有两处写作" (_ $x $n) ", 应为笔误.}")
   ((Lemma "8.6.2")
    "以下函数都是" :CM "可计算的, 其中" $c "是任意的常数: "
    (&= (app $a $x) (&+ $x $c)) ", " (&= (appl $g $x $y) (&+ $x $y)) ", " (&= (appl $h $x $y) (&cdot $x $y)) ", "
    (&= (app $e $x) (^ $c $x)) ", 以及"
    (&= (app $m $x) (ap (Mi "max") (setI $y (: $exists $z (Mo ".") (&= $x (&cdot (^ $c $y) $z)))))) ".")
   ((proof)
    "由" $c "条指令构成的序列" (Code "X1:=X1+1;...;X1:=X1+1") "计算函数" (&= (app $a $x) (&+ $x $c)) ". 函数"
    (&= (appl $g $x $y) (&+ $x $y)) ", " (&= (appl $h $x $y) (&cdot $x $y)) ", 以及" (&= (app $e $x) (^ $c $x))
    "可由以下三个程序计算:"
    (CodeB "X0 := X1; while X2 &ne; 0 do { X0 := X0+1; X2 := X2-1 }")
    (CodeB "X3 := X1; X0 := 0;
while X2 &ne; 0 do { X0 := X0 + X3; X2 := X2-1 }")
    (CodeB "X3 := X1; X0 := 1;
while X2 &ne; 0 do { X0 := X0 &middot; X3; X2 := X2-1 }")
    "这几乎完成了编译中所用的函数都是" :CM "可计算的证明, 只剩下" (app $m $x) ". 这留作" (ExRef "8.1") ".")
   (Sec "8.7" "将" :CM "编译到" :2CM)
   ((Lemma "8.7.1")
    "设" :CM "程序" :p "具有一个输入, 并且包含" $k "个变量" (&cm (Tt "X1") $..h (Tt "Xk")) ", 其中" (&>= $k $3)
    ". 那么, 存在一个只有两个变量" (&cm :Y :Z) "的" :CM "程序" :q ", 使得" (den :p) "可由" (den :q)
    "通过编码" (&= (app $c_2CM $x) (^ $2 $x)) "实现. {原注: 回忆" (ERef "定义" "3.3.2") ".}")
   ((proof)
    :p "的每条命令" :I_ell "都会被" :q "中的一个命令序列" ~I_ell "取代. 变量" (&cm (Tt "X1") $..h (Tt "Xk"))
    "在" :q "中由两个变量" (&cm :Y :Z) "表示. 令" $h "是第" $k "个素数, 我们将维持以下的" (Em "模拟不变量") ":"
    (Blockquote
     "如果在任何" :p "-指令" :I_ell "执行之前, 变量" (&cm (Tt "X1") (Tt "X2") $..h (Tt "Xk")) "分别具有值"
     (&cm (_ $x $1) (_ $x $2) $..h (_ $x $k)) ", 那么在相应的" :q "-指令序列" ~I_ell "执行之前,"
     (MB (&= (app (Rm "Value_of") :Y)
             (&cdot (^ $2 (_ $x $1)) (^ $3 (_ $x $2)) $..h (^ $h (_ $x $k)))))
     "将会成立.")
    "对于模拟方法的解释: 变量" :Z "被用作辅助变量. 假定模拟不变量成立, 那么操作" (Code "X2 := X2 + 1") ", "
    (Code "X2 := X2 - 1") ", 以及" (Code "X2=0?") " (作为例子) 可以分别通过将" $y "替换为" (&cdot $3 $y)
    ", 替换为" (&div $y $3) ", 以及判定" $y "是否可被3整除来实现. 容易看出这些都可以用两个计数器完成; 例如, " (&div $y $3) "可由"
    (CodeB "while Y>0 do { Y:=Y-1; Z:=Z+1 }
while Z &ge; 3 do { Y := Y+1; Z := Z-3 }")
    "计算, 其中测试" (Code "Z &ge; 3") "和操作" (Code "Z := Z-3") "很容易编程实现. {译注: 这里的两处"
    (Code "Z &ge; 3") "原文都写作" (Code "Z &ge; 4") ", 应为笔误.} 其他" (Tt "Xi")
    "上的操作可类似地实现, 这就完成了构造. 最初, " :p "以其输入" $x "作为" (Tt "X1")
    "的值, 而其他每个变量都具有值0. 根据不变量, 这对应于" :Y "的初始" :q "值"
    (&= $y (&cdot (^ $2 $x) (^ $3 $0) (^ $5 $0) $..h) (^ $2 $x)) ". 因此, " :q "是一个双计数器程序, 给定输入"
    (&= $y (^ $2 $x)) ", 其以" (&= $y (&cdot (^ $2 (app $f $x)) (^ $3 $0) (^ $5 $0) $..h) (^ $2 (app $f $x)))
    "终止, 正如所要求的那样.")
   ((Theorem "8.7.2") "任何" :CM "可计算的函数" (app $f $x) "都可以由一个" :2CM "可计算的函数实现.")
   ((Corollary "8.7.3") :2CM "程序的停机问题" (It "HALT-2CM") "是不可判定的.")
   (H3 "练习")
   ((Ex "8.1") "表明对于任何固定的" $c ", 函数"
    (&= (app $m $x) (ap (Mi "max") (setI $y (: $exists $z (Mo ".") (&= $x (&cdot (^ $c $y) $z))))))
    "都可以由一个计数器机器程序计算.")
   ((Ex "8.2") "给出一个从WHILE程序到GOTO程序的编译函数. 用一个小例子说明.")
   ((Ex "8.3") "给出一个从GOTO程序到WHILE程序的编译函数. 用一个小例子说明.")
   ((Ex "8.4") "证明" (ERef "推论" "8.7.3") ".")
   (H3 "参考文献")
   (P "对于Church-Turing论题的其他种类的支持包括Gandy " (Cites 51) ", Kleene " (Cites 100) ", Minsky "
      (Cites 131) ", Rogers " (Cites 155) ", 以及Shepherdson和Sturgis " (Cites 163) " 的工作.")))
(define jcc_p4 (append ch7-a ch7-b ch7-c ch8-a ch8-b))
