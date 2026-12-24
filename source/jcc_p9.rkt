#lang racket
(provide jcc_p9)
(require "jcc_defs.rkt")
;local notation
(define $log (Mi "log"))
(define $201 (Mn "201"))
(define $48 (Mn "48"))
(define $249 (Mn "249"))
(define $mem (Mo "&setminus;"))
(define-infix*
  (&setm $mem)
  (&subne (Mo "&subne;")))
(define $epsv (Mi "&epsiv;"))
(define $TT (Mi "&Tscr;"))
(define $PP^ (Mi "&Pscr;"))
(define Σ $Sigma:normal)
(define $DOWN (Mi "&darr;"))
(define $RIGHT (Mi "&rarr;"))
(define $LEFT (Mi "&larr;"))
(define $nop (It "nop"))
(define $lin (It "lintime"))
(define $linpg (It "lintime-pg-ind"))
(define $poly (It "ptime"))
(define (<=lin a b) (: a (^ $preceq $lin) b))
(define (<=pg a b) (: a (^ $preceq $linpg) b))
(define (<=poly a b) (: a (^ $preceq $poly) b))
(define (==lin a b) (: a (^ $equiv $lin) b))
(define (==poly a b) (: a (^ $equiv $poly) b))
(define (PT L) (^ $PTIME L))
(define (LT L) (^ $LINTIME L))
(define (TI L f) (app (^ $TIME L) f))
(define (tm p L . x) (apply app (Time p L) x))
(define (Vec x) (^^ x (Mo "&rarr;" #:attr* '((stretchy "false")))))
(define $vs (Vec $sigma))
(define $vt (Vec $tau))
(define $vr (Vec $rho))
(define (pi_ n) (_ $pi n))
(define (vpi n) (_ (Vec $pi) n))
(define (sig n) (_ $sigma n))
(define (ta n) (_ $tau n))
(define (ell_ n) (_ $ell n))
(define $init (_ $ell (It "init")))
(define $fin (_ $ell (It "fin")))
(define $eos (_ $ell (It "eos")))
(define $init^ (_^ $ell (It "init") $prime))
(define $fin^ (_^ $ell (It "fin") $prime))
(define $q* (_ $q (Mo "*")))
(define $m-1 (&- $m $1))
(define $l-1 (&- $l $1))
(define $l+1 (&+ $l $1))
(define $j-1 (&- $j $1))
(define $j+1 (&+ $j $1))
(define (ceil x) (: (Mo "&lceil;" #:attr* '((stretchy "false"))) x (Mo "&rceil;" #:attr* '((stretchy "false")))))
(define (over a b) (: a (Mo "/" #:attr* '((lspace "0") (rspace "0"))) b))
(define (leap . x*) (apply : x*))
(define $leads (Mo "&#x21DD;"))
(define :11 (Tt "11"))
(define :1B (Tt "1B"))
(define :tu (Tt "tu"))
(define :tt (Tt "tt"))
(define :diag (Tt "diag"))
(define :diag-b (Tt "diag-b"))
(define :u1var (Tt "u1var"))
(define :STEP (Tt "STEP"))
(define :intIF (Tt "intIF"))
(define :intFI (Tt "intFI"))
(define :Expression (Tt "Expression"))
(define (niln n) (^ :nil n))
(define $bits (^ (setE :0 :1) (Mo "*")))
(define $dots $..h)
(define $1..m (setE $1 $dots $m))
(define $Σm (^ Σ $m))
(define (limi f) (ap (_ $lim (&-> $n (Mi "&infin;"))) f))
(define $inf (Mi "&infin;"))
(define $lam-n (: $lambda $n (Mo "." #:attr* '((lspace "0") (rspace "0.2em")))))
(define (lamn x) (: $lam-n x))
(define $f$n (app $f $n))
(define $g$n (app $g $n))
(define-values (|x| |d| |p|) (values (&abs $x) (&abs :d) (&abs :p)))
(define (UL s) (Span #:attr* '((style "text-decoration: underline")) s))
;M's m-step computation
(define $before
  (tu0 $q (par0 (: :L $vs (ta $1) $dots (ta $j-1) $cm (ta $j) $cm (ta $j+1) $dots (ta $m) $vr :R))))
(define $after
  (tu0 $q^ (par0 (: :L (pi_ $1) $dots (pi_ $l-1) $cm (pi_ $l) $cm (pi_ $l+1) $dots
                    (pi_ (: $3 $m)) :R))))
(define $3sig (tu0 $vs $vt $vr))
(define-syntax-rule (T0 x ...) (tu0 x ...))
(define (nopstep from read write dir to)
  (T0 from $nop (T0 read write dir) to))
(define (step2 dir1 read write dir2)
  (Lines
   (nopstep (T0 $q $j $3sig) (par0 $vt) (par0 (vpi $2)) dir1 (T0 $q* $j $3sig))
   (nopstep (T0 $q* $j $3sig) (par0 read) (par0 write) dir2 (T0 $q^ $l))))
(define (Trans . row*)
  (MB (apply Tab #:attr* '((columnspacing "0.8em 1.5em")) "left left left" row*)))
(define (TT . x*) (MB (apply Lines x*)))
(define part-18
  (list
   (Ch "18" "时间有界计算的健壮性")
   (P "在" (SecRef "8") "中, 术语" (Q "健壮") "有着精确的含义: "
      "可由种类繁多的计算模型所判定的问题类, 撇开无关紧要的数据编码不论, 是不变的. "
      "在资源受限的上下文中进行计算, 又引出了健壮性的一个新侧面. "
      "理想情况下, 资源有界的问题可解性应该:"
      (Ol (Li "相对于机器模型的选择不变;")
          (Li "相对于资源界的大小和种类不变 (例如平方时间, 多项式空间, 等等); 并且")
          (Li "相对于问题的表示不变 (例如, 选择以关联矩阵还是邻接表来表示有向图, 不应该造成复杂度上的差异)."))
      "在本章中, 我们将对于多项式时间界肯定前两点, 而把最后一点留到" (SecRef "25")
      ". 和之前一样, 我们只对可由" (Q "是-否") "回答表达的判定问题感兴趣, 而不关心函数的计算.")
   (Sec "18.1" "按照运行时间对程序进行分类")
   (P "我们首先将一个资源有界的程序类定义为在给定资源界之内运行的" (Em "程序的集合")
      ". 接着, 我们定义可由在这些类之内运行的程序所解决的" (Em "问题") "的集合; 例如, 著名的类"
      $PTIME "在下面被定义为恰好是可由" (^ :WHILE $poly) "中的程序所解决的问题的集合.")
   (P "根据" (SecRef "16.2") "的讨论, 我们假定对于每个语言" :L "都有" (&= (Data :L) $bits)
      ". 回忆一下, " |d| "是数据值" :d "的" (Em "大小") ": 如果" :d "是" $bits
      "中的字符串, 那就是其中的符号数目; 如果" :d "是" $DD "中的树, 那就是叶子的数目.")
   ((Definition "18.1.1")
    "给定编程语言" :L "和一个全函数" (func $f $NN $NN) ", 我们定义三个"
    (Em "时间有界的程序的集合") ":"
    (MB (Tab #:attr* '((columnspacing "0.4em") (rowspacing "1em") (displaystyle "true")) "right center left"
             (list (^ :L (app $time $f$n)) $=
                   (setI (∈ :p (Progs :L))
                         (: (&<= (tm :p :L :d) (app $f |d|))
                            (Side "对于所有" (∈ :d (Data :L))))))
             (list (^ :L $poly) $=
                   (: (__ $Union (Txt $p "是多项式")) (^ :L (app $time (lamn (app $p $n))))))
             (list (^ :L $lin) $=
                   (: (__^^ $Union (&= $k $0) $inf) (^ :L (app $time (lamn (&i* $k $n)))))))))
   (P "相应的可在有限时间内解决的" (Em "判定问题") "的类很容易定义.")
   ((Definition "18.1.2")
    "给定编程语言" :L "和一个全函数" (func $f $NN $NN) ","
    (Ol (Li (Em "可在时间" $f "内" :L "-判定的问题") "的类是:"
            (MB (&= (TI :L $f)
                    (setI (&sube $A $bits)
                          (Txt $A "被某个" (∈ :p (^ :L (app $time $f$n))) "判定")))))
        (Li (Em "可在多项式时间内" :L "-判定的问题") "的类" $PTIME "是:"
            (MB (&= (PT :L)
                    (setI (&sube $A $bits)
                          (Txt $A "被某个" (∈ :p (^ :L $poly)) "判定")))))
        (Li (Em "可在线性时间内" :L "-判定的问题") "的类" $LINTIME "是:"
            (MB (&= (LT :L)
                    (setI (&sube $A $bits)
                          (Txt $A "被某个" (∈ :p (^ :L $lin)) "判定")))))))
   ((Lemma "18.1.3")
    (<=lin :L :M) "蕴涵" (&sube (LT :L) (LT :M)) ", 而" (==lin :L :M) "蕴涵" (&= (LT :L) (LT :M)) ".")
   ((proof)
    "令" (∈ $A (LT :L)) ". 那么, " $A "被某个" :L "-程序" :p "判定, 其满足对于某个" $a "和所有的" :d "有"
    (&<= (tm :p :L :d) (&d* $a |d|)) ". 根据" (ERef "定义" "16.3.1") ", " (<=lin :L :M)
    "蕴涵存在一个" :M "-程序" :q "使得" (&= (den :p :L) (den :q :M)) ", 并且对于某个" $b "和所有的数据" :d "有"
    (&<= (tm :q :M :d) (&d* $b (tm :p :L :d))) ". 将这二者结合起来, 我们得到"
    (MB (&<= (tm :q :M :d) (&d* $b (tm :p :L :d)) (&d* $b $a |d|)) ".")
    "因此" (∈ $A (LT :M)) ", 故" (&sube (LT :L) (LT :M)) "." (Br)
    "如果" (==lin :L :M) ", 那么" (<=lin :L :M) "且" (<=lin :M :L)
    ". {译注: 原文此处将后一式中的" :L "写作" :A ", 应为笔误.} 根据以上推理, 这蕴涵"
    (&sube (LT :L) (LT :M)) "和" (&sube (LT :M) (LT :L)) ", 于是" (&= (LT :L) (LT :M)) ".")
   (Sec "18.2" "多项式时间的健壮性")
   (P "回忆一下" (SecRef "8") "中的几个模拟和构造. 我们现在对其中的一些进行时间分析, 并给出另外一个构造. "
      "回忆" (ERef "定义" "16.3.1") ", 记号" (^ $preceq $linpg)
      "用于具有程序无关的常数因子" $a "的线性时间模拟开销.")
   (SSec "18.2.1" "将TM高效地编译到GOTO")
   ((Theorem "18.2.1") (<=pg :TM :GOTO) ".")
   ((proof)
    "令程序" (&= :p (: (_ :I $1) $dots (_ :I $m))) "是一个使用字母表" (setE :0 :1 :B)
    "的Turing机器程序. 根据" (SecRef "8.5") "的构造, 每条Turing机器指令都被映射为一个无循环的GOTO指令序列. 令"
    $k "是最长的这种指令序列的长度. 因此, 整个GOTO程序的运行时间至多比Turing机器慢" $k "倍. 此外, " $k
    "与程序" :p "无关, 所以我们有一个" (Em "lintime-pg-ind") "模拟.")
   (SSec "18.2.2" "将GOTO高效地编译到SRAM")
   (P "在" (SecRef "8") "中, 我们展示了如何将一个GOTO程序编译为一个等价的CM程序. "
      "然而, 由于若干原因, 那个构造并不能满足我们的需要. 首先, 计数器机器程序的指令集过于有限, "
      "以至于多项式时间没有什么意义. 其次, " (SecRef "8") "的翻译没有考虑数据共享 (如DAG语义中所用的那样), "
      "所以即便第一个问题能够以某种方式克服, 模拟例如" (Code "X:=cons X X") "所用的时间也会高得不切实际.")
   (P "我们将转而展示如何将一个GOTO程序" :p "编译为一个等价的SRAM程序. 想法就是在SRAM模型上实现"
      (SecRef "17.1") "的DAG语义.")
   ((Theorem "18.2.2") (<=pg :GOTO :SRAM) ".")
   ((proof)
    "在" (SecRef "17.2") "中, 我们草绘了GOTO程序的一个类Pascal的实现. 这个实现假定数据存储在寄存器里, "
    "这些寄存器借助于图结构来表示GOTO程序的树结构: SRAM的内存表示一个DAG, "
    "而该DAG又表示被模拟的GOTO程序的一个内存状态. " (SecRef "17.2")
    "中草绘的模拟在模拟任意一条GOTO指令之后都保持这些表示." (Br)
    "显然, 由" (FigRef "17.4") "的构造所得的类Pascal程序的运行时间, 至多比原来的GOTO程序线性地慢一些 "
    "(相差一个程序无关的常数因子). 这个构造可以加以精化, 以产生一个等价的SRAM程序, 见" (ExRef "18.6") "." (Br)
    "给定这些表示, 每个GOTO操作在概念上由DAG上的一个简单操作实现, 而后者可由一个无循环的SRAM操作序列实现. 此外, "
    (ExRef "18.6") "表明, SRAM程序的运行时间至多比原来的GOTO程序慢一个程序无关的线性因子.")
   (SSec "18.2.3" "将SRAM编译到TM")
   ((Theorem "18.2.3") "在单位代价度量之下, " (<=poly :SRAM :TM) ".")
   ((proof)
    "设" (SecRef "8.4") "的构造被应用于一个SRAM程序"
    (&= :p (: (_ (Oline :I) $1) (Mo ";") (_ (Oline :I) $2) (Mo ";") $dots (_ (Oline :I) $m)))
    ", 产生了一个5带的TM程序" :q ", 满足" (&= (den :p :SRAM) (den :q :TM))
    ". 我们将论证, " :q "的运行时间至多比" :p "的运行时间慢一个多项式因子." (Br)
    "回忆一下SRAM的指令句法."
    (CodeB "I  ::=  Xi := Xi + 1 | Xi := Xi &#x2238; 1 | if Xi=0 goto " $ell " else " $ell^ "
    |   Xi := Xj | Xi := &lt;Xj&gt; | &lt;Xi&gt; := Xj")
    "对于长度为" $n "的任意输入" :d ", " :p "的初始存储是"
    (&= (_ $sigma $0) (bra0 (&cm (&\|-> $0 $n) (&\|-> $1 $0) (&\|-> $2 $0) $dots (&\|-> $i $0) $dots)))
    ". 现在设程序" :p "在执行了" (&>= $t $n) "步之后具有存储"
    (MB (&= $sigma
            (bra0 (&cm (&\|-> $0 (_ $v $0)) (&\|-> $1 (_ $v $1)) $dots (&\|-> $k (_ $v $k)) $dots))) ".")
    "我们现在来分析存储" $sigma ". 最初, 每个单元" (Code "Xi") "的值都是0, 除了" (Code "X0")
    ", 其包含" $n ". 地址非零的单元" $i "能够收到非零值的唯一途径是通过直接存储" (Code "Xi := ...")
    "或者间接存储" (Code "&lt;Xi&gt; := Xj") ". 既然在一步之中SRAM程序至多可以将单元" (Code "Xi")
    "的值" (app $sigma $i) "增加1, 在" $t "步之后没有任何值" (_ $v $i) "可以超过"
    (: (&= $t^ (&+ $t $n)) $<= (&i* $2 $t)) ". 此外, 对于所有的" (&> $i $t^) "我们有" (&= (app $sigma $i) $0)
    ", 因为不可能计算出任何大于" $t^ "的地址" $i "." (Br)
    "这蕴涵在Turing机器的模拟中, Address带和Contents带在模拟" $t "步之后的长度至多可为"
    (app $O (: $t (ap $log $t))) "个比特. 相同的长度界也适用于累加器带和草稿带. SRAM程序" :p
    "的一条指令, 在Turing机器上至多由对于各条带的五次扫描和复制来模拟. 因此, SRAM程序" :p
    "的第" $t "个计算步骤至多由"
    (&<= (app $O (: $5 $t (ap $log $t))) (&d* $a (: $t (ap $log $t))))
    "个Turing机器步骤模拟, 其中" $a "是一个合适的常数, 而" $t "是任意的." (Br)
    "现在来做总时间分析: 令" (&= $u (tm :p :SRAM :d)) ". " :p "的任何一步由Turing机器来模拟所需要的时间都不超过"
    (&<= (tm :q :TM :d) (&d* $a (: $u (ap $log $u))))
    ", 而一个模拟步骤至多需要" (&d* $a (: $u (ap $log $u))) "的时间. {译注: 原文如此, 但这里的"
    (tm :q :TM :d) "应该理解为模拟单独一步所用的时间, 而不是" :q "的总运行时间.}" (Br)
    "因此, 整个" $u "步的模拟至多花费" (&d* $a (: (^ $u $2) (ap $log $u))) "个Turing机器步骤的时间. 这就得到了"
    (&= (tm :q :TM :d) (app $O (: (^ $u $2) (ap $log $u)))) ", 其中" (&= $u (tm :p :SRAM :d))
    ". 正如所要求的, 这是多项式有界的.")
   (SSec "18.2.4" "多项式时间健壮性定理")
   ((Theorem "18.2.4") (&= (PT :SRAM) (PT :TM) (PT :GOTO) (PT :WHILE) (PT :I)) ".")
   ((proof)
    "首先, 根据" (ERef "引理" "18.1.3") "和" (ExRef "18.1") ", " (&= (PT :GOTO) (PT :WHILE) (PT :I))
    ". 其次, 根据刚才给出的构造,"
    (MB (: :TM (^ $preceq $linpg) :GOTO (^ $preceq $linpg) :SRAM (^ $preceq $poly) :TM) ".")
    "现在, 一般来说" (<=pg :L :M) "或者" (<=lin :L :M) "蕴涵" (<=poly :L :M) ", 因而特别地, "
    (: :TM (^ $preceq $poly) :GOTO (^ $preceq $poly) :SRAM (^ $preceq $poly) :TM) ". 因此, "
    (: :TM (^ $equiv $poly) :GOTO (^ $equiv $poly) :SRAM (^ $equiv $poly) :TM) "." (Br)
    "由此立即得到" (&= (PT :SRAM) (PT :TM) (PT :GOTO)) ".")
   (P "这个定理为只写" $PTIME "提供了正当理由, 因为如此定义的问题类与用以定义它的 (任何合理的) 计算模型无关. "
      (Em "评注") ": 使用对数代价度量时, 一般的RAM与以上模型是多项式等价的; 见" (ExRef "18.7") ".")
   (Sec "18.3" "线性时间")
   (P "以下的一些结果涉及函数式语言F中的程序, 因此需要定义其时间使用函数" (tm :p :F :d)
      ". 非形式化地说, 这不过是另外一种" (Q "单位代价") "度量, 对于每个操作, 测试或者函数调用都计为1.")
   (SSec "18.3.1" "F程序的运行时间")
   (P "考虑程序" (&= :p (Tt "E0 whererec f(X) = B")) ". 以下使用" (FigRef "9.1") "中所定义的F的语义函数"
      (&: $EE (&-> :Expression :Expression $DD $DDb))
      ". 给定表达式" :E "中的变量" :X "的一个值" :v ", 函数" $TT "将" :E "和" :v "映射到对" :E "求值所花费的时间"
      (∈ (split2 (ap $TT (den :E)) :v) $NN) ". 此外, 函数" $PP^ "将" :p "和" :d "映射到在" :d "上运行" :p "所花费的时间"
      (∈ (split2 (ap $PP^ (den :p)) :d) $NN) ", 即" (&= (split2 (ap $PP^ (den :p)) :d) (tm :p :F :d)) ".")
   (let ()
     (define (Tm* s . x*) (apply split2 (ap $TT (den (Tt s))) (if (null? x*) (list :B :v) x*)))
     (define (Em* s) (split2 (ap $EE (den (Tt s))) :B :v))
     ((Definition "18.3.1")
      "函数" (&: $TT (&-> :Expression :Expression $DD $NNb)) "和"
      (&: $PP^ (&-> (Progs :F) $DD $NNb)) "定义如下:"
      (MB (Tab #:attr* '((columnspacing "0.4em 0.4em 1.5em")) "left center left left"
               (list (split2 (ap $PP^ (den (Tt "E0 whererec f(X) = B"))) :d) $= (Tm* "E0" :B :d) "")
               (list (Tm* "X") $= $1 "")
               (list (Tm* "d") $= $1 "")
               (list (Tm* "hd E") $= (&+ $1 (Tm* "E")) "")
               (list (Tm* "tl E") $= (&+ $1 (Tm* "E")) "")
               (list (Tm* "cons E F") $= (&+ $1 (Tm* "E") (Tm* "F")) "")
               (list (Tm* "if E then E1 else E2") $= (&+ $1 (Tm* "E") (Tm* "E1"))
                     (Txt "如果" (&!= (Em* "E") :nil)))
               (list (Tm* "if E then E1 else E2") $= (&+ $1 (Tm* "E") (Tm* "E2"))
                     (Txt "如果" (&= (Em* "E") :nil)))
               (list (Tm* "f(E)") $= (&+ $1 (Tm* "E") (Tm* "B" :B (par0 (Em* "E")))) "")))
      "{译注: 原文最后一式中的" (Em* "E") "漏掉了" :v ", 应为笔误.}"))
   (SSec "18.3.2" "GOTO, WHILE, I和F的线性时间等价")
   ((Lemma "18.3.2")
    "存在两个程序" :intIF "和" :intFI "以及常数" (&cm $c $d) ", 使得对于任意的" (∈ :p (Progs :I)) ", "
    (∈ :q (Progs :F)) "和所有的" (∈ :d $DD) ":"
    (MB (Tab #:attr* '((columnspacing "1em 1em")) "left left left"
             (list (&= (ap (den :intIF :F) (Pair :p :d)) (app (den :p :I) :d)) (Mtext "并且")
                   (&<= (ap (Time :intIF :F) (Pair :p :d)) (&d* $c (tm :p :I :d))))
             (list (&= (ap (den :intFI :I) (Pair :q :d)) (app (den :q :F) :d)) (Mtext "并且")
                   (&<= (ap (Time :intFI :I) (Pair :q :d)) (&d* $d (tm :q :F :d)))))))
   ((proof)
    "由对于" (ERef "命题" "9.2.1") "和" (ERef "命题" "9.2.2")
    "中的构造的简单时间分析即得此结果. 程序无关性成立, 因为I程序和F程序都只有一个变量.")
   ((Theorem "18.3.3")
    (: :GOTO (^ $equiv $lin) :WHILE (^ $equiv $lin) :I (^ $equiv $lin) :F) ", 所以"
    (MB (&= (LT :GOTO) (LT :WHILE) (LT :I) (LT :F)) ".")
    "根据" (ExRef "18.1") ", 对于刚才列出的语言中的任意两个有" (==poly :L :M) ".")
   ((proof)
    "这部分地可由" (ERef "命题" "8.2.1") "和" (ERef "命题" "8.2.2")
    "中的编译得出. 在每种情形下, 翻译所得的程序" :q "都比原程序" :p "慢一个常数因子. 例如, 在按照"
    (ERef "命题" "8.2.1") "从WHILE到GOTO时, 对于某个" $a "和所有的" :d "有"
    (&<= (tm :q :GOTO :d) (&d* $a (tm :p :WHILE :d))) "." (Br)
    "其余部分由" (ERef "引理" "18.3.2") "得出.")
   (P (ERef "定理" "18.3.3") "陈述了线性时间可判定问题之内的一种健壮性: 对于我们迄今为止所研究的操纵"
      $DD "中的树的那一簇编程语言" :L ", 类" (LT :L) "是稳定的.")
   (P (B "线性时间概念的健壮性") (Br)
      (Q "究竟哪些问题可以在线性时间内解决") "这个问题已经引起了一些争议以及许多意见分歧, "
      "因为它关键性地依赖于所用的确切计算模型 (即它并不像类" $PTIME "那样" (Q "健壮")
      "). 有人或许会希望" (ERef "定理" "18.3.3") "可以扩展, 例如扩展为"
      (MB (&= (LT :TM) (LT :GOTO) (LT :SRAM)) ",")
      "但是这似乎不成立: 可在线性时间内解决的问题类是不健壮的, 因为它看上去随着模型的不同而不同. "
      "特别地, 多带Turing机器模型对于线性时间而言是不自然的, 而且似乎无法在线性时间内解决像SRAM那样多的问题.")
   (Sec "18.4" "线性时间因子对于Turing机器无关紧要")
   (P "收录以下材料是出于历史兴趣, 但其并非我们论述的核心. 初次阅读时大概应该跳过.")
   (P "在经典的Turing机器模型 (描述于" (SecRef "7.6") ") 中, 根据定义每个单步转移的代价都是一个时间单位. "
      "这个定义是不现实的, 因为它忽略了两个重要的程序相关的参数: " (Em "带的数目" $k) ", 以及"
      (Em "带字母表" Σ "的大小") ". 考虑到Alan Turing对于计算的分析, "
      "可以将这两个参数选得任意大的假设也是可疑的, 参照" (ExRef "1.1") ".")
   (P "在本节中我们将表明, 不对这些因素加以计量 {原注: 以及存储带的一维本性.} 蕴涵了著名的"
      (Em "Turing机器常数加速定理") ". 这个定理本质上断言, 对于任何在超线性时间内运行的经典Turing机器, "
      "都存在一个等价的Turing机器, 其运行快了" (Em "任意想要的常数因子")
      ". 证明的核心想法是对于某个可能很大的常数" $m ", 以另一字母表" $Σm "替换带字母表" Σ ".")
   (P "关于如何解读加速定理及其证明, 存在着一些争议. Papadimitriou " (Cites 138) " 宣称"
      (Q "硬件的进步使得常数变得没有意义") ", 因为证明表明, 增加计算机的字长会使得运行时间减少一个常数因子. "
      "说一个程序在" (&d* $2 $n^2) "的时间内运行是没有意义的, 因为尽管这对于今天的计算机可能为真, "
      "该程序在明天的计算机上却可能在" $n^2 "的时间内运行. 相反, 人们应该只是说程序在" (app $O $n^2)
      "的时间内运行, 从而将常数因子抽象掉.")
   (P "然而, 这没有顾及这样的事实, 即在考虑运行于" (Em "同一计算机上")
      "的程序时, 也就是字长固定时, 常数因子可能会造成差异. 的确, 宣称每个超线性程序的运行时间都可以减半显然与日常的编程经验相矛盾. "
      "而且, 从其证明之中也可以看出理论与实践失配的迹象, 因为用实践的话来说, 该证明相当于增加字长. "
      "直觉上讲, 加速是通过" (Em "改变硬件") "获得的" -- "从编程的视角来看这是不现实的. 无论如何, 这种把戏的物理可实现性是可疑的.")
   (P "此外, 即便假定硬件的大小可以按需增加, 这种技术是否可以适用于更为人熟知的机器架构, 也完全不清楚. "
      "事实上, 常数加速定理对于I和F语言不成立: " (ERef "定理" "19.3.1")
      "表明, 对于线性时间界, 增大的常数因子可证明地带来了判定能力的增长, 而" (ERef "定理" "19.5.3")
      "对于一大类所谓的可构造的时间界做了相同的事情. 一个推论在于, 对于可在线性以及许多其他时间界之内解决的问题而言, "
      "经典Turing机器计算模型可证明地不同于I和F. 对此的一种看法是, 相较于经典Turing机器, I和F是计算实践更为忠实的模型.")
   (P "在证明主要结果之前, 先回顾一个简单的例子可能是有用的, 其刻画了加速定理的本质想法.")
   ((Example "18.4.1")
    "以下的Turing机器" $M "判定偶数的一元表示的集合."
    (Ol (Li (&= Σ (setE :0 :1 :B)) ";")
        (Li (&= $Q (setE (ell_ $0) $dots (ell_ $3))) ";")
        (Li (&= $init (ell_ $0)) ";")
        (Li (&= $fin (ell_ $3)) ";")
        (Li (: $T $= (curb (Lines (: (T0 (ell_ $0) :B :B $RIGHT (ell_ $1)) $cm
                                     (T0 (ell_ $1) :1 :B $RIGHT (ell_ $2)) $cm
                                     (T0 (ell_ $1) :B :1 $LEFT (ell_ $3)) $cm)
                                  (: (T0 (ell_ $2) :1 :B $RIGHT (ell_ $1)) $cm
                                     (T0 (ell_ $2) :B :0 $LEFT (ell_ $3))))))))
    "机器首先移动到初始空白的右边, 然后读过若干个" :1 ". 每当其已经读过偶数个" :1 "时, 它处于状态" (ell_ $1)
    "; 每当其已经读过奇数个" :1 "时, 它处于状态" (ell_ $2) ". 因此, 如果在到达输入后面的空白时处于" (ell_ $1)
    ", 那么输入是偶数, 于是输出为" :1 ". 该机器大约需要" |x| "步来计算其结果, 其中" $x "是输入, " |x| "是输入的长度." (Br)
    "现在我们将考虑一个等价的机器" $M^ ", 除了初始的准备阶段之外, 它只用一半的时间运行. "
    "想法在于使用一个字母表, 其允许我们以单独一个符号" :11 "来表达两个相继出现的" :1
    ". 这允许我们在单独一次转移中读过两个" :1 ", 因此新机器将会以两倍的速度运行." (Br)
    "然而, " $M^ "接收输入的形式和" $M "相同, 因而必须首先将其转换为压缩格式. 我们将使用一条额外的带来承载输入的压缩形式. 以下是"
    $M^ ": {原注: 记住" $nop "是" (T0 :B :B $DOWN) "的简写.}"
    (Ol (Li (&= Σ (setE :0 :1 :B :11 :1B)) ";")
        (Li (&= $Q (setE (ell_ $0) $dots (ell_ $5))) ";")
        (Li (&= $init (ell_ $0)) ";")
        (Li (&= $fin (ell_ $5)) ";")
        (Li (: $T $=
               (curb
                (Lines
                 (: (T0 (ell_ $0) (T0 :B :B $RIGHT) $nop (ell_ $1)) $cm)
                 (: (T0 (ell_ $1) (T0 :1 :B $RIGHT) $nop (ell_ $2)) $cm
                    (T0 (ell_ $2) (T0 :1 :B $RIGHT) (T0 :B :11 $RIGHT) (ell_ $1)) $cm)
                 (: (T0 (ell_ $1) (T0 :B :B $DOWN) (T0 :B :B $LEFT) (ell_ $3)) $cm
                    (T0 (ell_ $2) (T0 :B :B $DOWN) (T0 :B :1B $LEFT) (ell_ $3)) $cm)
                 (: (T0 (ell_ $3) $nop (T0 :11 :11 $LEFT) (ell_ $3)) $cm
                    (T0 (ell_ $3) $nop (T0 :B :B $RIGHT) (ell_ $4)) $cm)
                 (: (T0 (ell_ $4) $nop (T0 :11 :B $RIGHT) (ell_ $4)) $cm
                    (T0 (ell_ $4) (T0 :B :0 $LEFT) (T0 :1B :B $DOWN) (ell_ $5)) $cm)
                 (T0 (ell_ $4) (T0 :B :1 $LEFT) (T0 :B :B $DOWN) (ell_ $5)))))))
    "和通常一样, 第一个转移只是跳过初始空白. 下一组转移将输入以压缩形式移动到第二条带上. "
    "如果输入的长度不是偶数, 那么就有必要给最后一个" :1 "填充一个额外的空白, "
    "因为我们是将成对的符号收集为单独的符号. 符号" :1B "即用于此. 第三组转移移动到第二条带上的压缩输入的开头 "
    "(或者, 我们也可以倒着处理输入). 最后, 末一组转移处理压缩后的输入." (Br)
    "最后阶段大约花费" (ceil (over |x| $2)) "步, 因此我们大致将运行时间减少了一半. 所要付出的代价在于, "
    "我们需要压缩输入并回到开头, 而这大约花费" (&+ |x| (ceil (over |x| $2))) "步.")
   (P "在这个例子中, 总代价增加了. 然而, 这只是因为" $M "具有线性运行时间. 如果" $M
      "在超线性时间内运行, 那么为压缩输入所增加的线性时间, 就可能会被超线性运行时间的减半所抵过, 正如下一定理所表明的那样.")
   ((Theorem "18.4.2")
    "令" $M "是一个在时间" $f "内判定集合" $L "的经典Turing机器. 对于任意的" (&> $epsv $0)
    ", 存在一个在时间" $g "内判定" $L "的Turing机器, 其中"
    (&= $g$n (&+ (&d* $epsv $f$n) (&i* $2 $n) $4)) ".")
   ((proof)
    "我们将证明, 如果"
    (MB (&= $M (T0 Σ $Q $init $fin $T)))
    "是一个在时间" $f "内运行的1带Turing机器并且" (&> $epsv $0) ", 那么存在一个2带机器"
    (MB (&= $M^ (T0 (&prime Σ) $Q^ $init^ $fin^ $T^)))
    "在时间" (lamn (&+ (&d* $epsv $f$n) (&i* $2 $n) $4))
    "内运行. 很容易修改这个证明以表明, 如果" $M "是一个" $k "带机器, 其中" (&> $k $1) ", 那么" $M^ "也是一个"
    $k "带机器." (Br)
    "证明的本质想法类似于上面的例子. " $M^ "的每个符号编码了" $M "的若干个符号. 于是, " $M
    "中的若干个相继的转移可由" $M^ "的单独一个转移编码." (Br)
    "更具体地说, 我们将把" $M "的" (&= $m (ceil (over $6 $epsv))) "个符号编码为" $M^ "的单独一个符号 ("
    $m "的这种选择在证明的末尾将会变得清晰). 因此, " (&prime Σ) "包含所有由" $M "的符号构成的" $m
    "元组. 既然" $M^ "必须能够处理给" $M "的输入, " (&prime Σ) "也必须包括" $M "的字母表. 于是:"
    (MB (&= (&prime Σ) (&union Σ $Σm)) ".")
    $M^ "的转移被划分为三个阶段: 压缩阶段, 模拟阶段和解压缩阶段." (Br)
    "在" (Em "压缩阶段") ", " $M^ "从带1上读取输入" $x ", 并将其以长度为" (ceil (over |x| $m))
    "的压缩形式存储于辅助带上, 同时擦除带1. {原注: 注意到在一般情形下, 即" $M "是一个" $k "带机器且"
    (&> $k $1) "时, 这样的辅助带在" $M^ "中已经是可用的了, 其也被赋予了" $k "条带.} 每当从带1上读取了"
    $m "个符号" (∈ (&cm (sig $1) $dots (sig $m)) Σ) ", 单独一个符号"
    (∈ (T0 (sig $1) $dots (sig $m)) $Σm) "就被写到辅助带上. 这可以通过在状态中记住所读取的符号来完成." (Br)
    "更具体地说, 我们在" $M^ "中包括状态"
    (MB (&= $Q^ (&union (^ Σ $0) (^ Σ $1) $dots (^ Σ $m-1))) ",")
    "它们具有以下含义:"
    (MB (Tab #:attr* '((columnspacing "1.5em") (rowlines "solid none")) "left center left"
             (list (Mtext "状态") (Mtext "属于") (Mtext "含义"))
             (list (T0) (^ Σ $0) (Mtext "尚未从带1上读取符号"))
             (list (par0 $sigma) (^ Σ $1) (Txt "从带1上读取了" $sigma))
             (list (T0 (sig $1) (sig $2)) (^ Σ $2) (Txt "从带1上读取了" (&cm (sig $1) (sig $2))))
             (list $..v $..v $..v)
             (list (T0 (sig $1) $dots (sig $m-1)) (^ Σ $m-1)
                   (Txt "从带1上读取了" (&cm (sig $1) $dots (sig $m-1))))))
    "进行压缩的转移见" (FigRef "18.1") ", 以下的编号都是指此图. 只要从带1上读取的符号少于" $m
    "个, 就再读取一个符号, 并将其记录于状态之中 (1). 当从带1上读取了" $m
    "个符号时, 压缩后的符号就被写到带2上, 而控制返回初始状态 (2). 如果整个输入已被读取, 那么压缩阶段结束 (3). "
    "若是输入在一个" $m "元组的中间结束, 就填充额外的空白 (4). 当压缩阶段结束时, 带2上的读写头移动到输入的开头 (5). 所有这些花费"
    (&+ $2 |x| (ceil (over |x| $m))) "步." (Br)
    "然后我们就为" (Em "模拟阶段") "做好了准备, 其中所有操作都发生在第二条带上. 在模拟阶段中, " $M^
    "反复地以至多6个转移来模拟" $M "的" $m "个转移. 这样一次对于" $m "步的模拟被称为一个" (Em "回合")
    ". 在每个回合中, " $M^ "向左移动一个方格, 向右移动两个方格, 然后再向左移动一个方格. 通过在状态中记住所扫描的元组, "
    $M^ "现在具有充分的信息来预测" $M "接下来的" $m "步. 这" $m "步至多可以影响" $m
    "个相继的方格, 至多横跨两个连续的" $m "元组, 因而" $M^ "可以至多用两个转移来实现" $M "接下来的" $m "个转移." (Br)
    "更具体地说, 在每个回合中, " $M^ "从一个状态" (T0 $q $j) "开始, 其中" $q "表示" $M "的状态, 而" $j "是" $M
    "的读写头在" $M^ "当前所扫描的" $m "元组中的位置. 这需要向" $Q^ "进行添加:"
    (MB (&= $Q^ (&union $dots (&c* $Q $1..m))) ".")
    "在最初的回合, 控制必须从压缩阶段传递到模拟阶段 (6). 现在" $M^ "向左移动一个方格 (7), 然后向右移动两个方格 (8-9), "
    "再向左移动一个方格 (10), 并在状态中记住所扫描的" $m "元组. 这需要向" $Q^ "添加:"
    (MB (Tab #:attr* '((columnspacing "0.4em")) "right center left"
             (list $Q^ $= $dots)
             (list "" $union (&c* $Q $1..m $Σm))
             (list "" $union (&c* $Q $1..m (^ Σ (&i* $2 $m))))
             (list "" $union (&c* $Q $1..m (^ Σ (&i* $3 $m))))))
    "在这些移动操作之后, " $M^ "处于状态 {原注: 从现在起, 使用向量记号" (&= $vs (&cm (sig $1) $dots (sig $m)))
    "将是方便的. 我们会稍微有点草率, 例如会写" (∈ $vs $Σm) "而不是更加正确的" (∈ (par0 $vs) $Σm) ".}"
    (MB (T0 $q $j $vs $vt $vr) ",")
    "其表示这样的信息: 此刻" $M "处于状态" $q ", " (ta $j) "是其所扫描的符号, 在带上其左边有"
    (&cm $vs (ta $1) $dots (ta $j-1)) ", 而右边有" (&cm (ta $j+1) $dots (ta $m) $vr)
    ". {译注: 原文将" (ta $m) "写作" (ta $n) ", 应为笔误.} 现在设" $M "具有以下的" $m "步计算 (所有这样的"
    $m "步计算都可以仅由" $M "的定义算出, 无需知晓输入). {原注: " (&cm (sig $i) (ta $j) (_ $rho $l))
    "之中的一些可能是空白; 由空白构成的" $m "元组被当作单独一个空白处理.}"
    (MB (: $before (^ $leads $m) $after) ".")
    "那么, " $M^ "以两步来模拟它, 并根据是否在" $vs ", " $vt "和" $vr "中做出了改变来划分情形 (11)-(15). "
    "如果该计算不足" $m "步, 但是以" $fin "结束, 那么" $M^ "也做类似的转移. 因此, 模拟阶段总共包括至多"
    (&+ (&i* $6 (ceil (over (app $f |x|) $m))) $1) "步." (Br)
    "如果" $M "最终终止, 那么" (Em "解压缩阶段") "就开始了, 其只是在于对输出进行解压缩." (Br)
    "更具体地说, 如果" $M "终止, 那么" $M "的初始格局导向"
    (MB (T0 $fin (par0 (: :L (ta $1) $dots (ta $j-1) $cm (ta $j) $cm (ta $j+1) $dots (ta $m) :R))) ",")
    "其中" (ta $j+1) "要么是" :1 ", 要么是" :0 ". 相应地, " $M^ "终止于格局"
    (MB (T0 (T0 $fin $j) (T0 (&prime :L) $vs (&prime :R)) (T0 :L $vt :R)) ".")
    "因此, " (ta $j+1) "被写到带1上, 而" $M^ "结束于其最终状态" (ell_ $inf)
    " (16). {译注: 原文将" (ta $j+1) "写作" (ta $j) ", 又将 (16) 写作 (17), 应为笔误.} 这只给运行时间增加了一." (Br)
    "于是, 模拟的总运行时间为"
    (MB (&<= (&+ (par0 (&+ $2 |x| (ceil (over |x| $m))))
                 (par0 (&+ (&i* $6 (ceil (over (app $f |x|) $m))) $1)) $1)
             (&+ (&i* $epsv (app $f |x|)) $4 (&i* $2 |x|))) ",")
    "正如所要求的那样.")
   ((Fig "18.1" "加速后的机器中的转移.")
    (P (Em "压缩阶段.") " 对于所有的" (∈ (par0 $vt) $Σm) ", " (∈ (sig $i) Σ) ":")
    (Trans
     (list (Mtext "(1)")
           (T0 (T0 (sig $1) $dots (sig $l)) (T0 $sigma :B $RIGHT) $nop (T0 (sig $1) $dots (sig $l) $sigma))
           (&<= $0 $l $m-1))
     (list (Mtext "(2)")
           (T0 (T0 (sig $1) $dots (sig $m-1)) (T0 $sigma :B $RIGHT)
               (T0 (T0 (sig $1) $dots (sig $m-1) $sigma) :B $RIGHT) (T0)) "")
     (list (Mtext "(3)") (T0 (T0) (T0 :B :B $DOWN) (T0 :B :B $LEFT) $eos) "")
     (list (Mtext "(4)")
           (T0 (T0 (sig $1) $dots (sig $l)) (T0 :B :B $DOWN)
               (T0 (T0 (sig $1) $dots (sig $l) :B $dots :B) :B $LEFT) $eos)
           (&<= $1 $l $m-1))
     (list (Mtext "(5)") (nopstep $eos $vt $vt $LEFT $eos) ""))
    (P (Em "模拟阶段I.") " 对于所有的" (∈ (&cm (par0 $vs) (par0 $vt) (par0 $vr)) (&union $Σm (setE :B)))
       ", " (∈ $q $Q) ", " (∈ $j $1..m) ":")
    (Trans
     (list (Mtext "(6)") (nopstep $eos :B :B $DOWN (T0 $init $m)) "")
     (list (Mtext "(7)") (nopstep (T0 $q $j) $vt $vt $LEFT (T0 $q $j $vt)) "")
     (list (Mtext "(8)") (nopstep (T0 $q $j $vt) $vs $vs $RIGHT (T0 $q $j $vs $vt)) "")
     (list (Mtext "(9)") (nopstep (T0 $q $j $vs $vt) $vt $vt $RIGHT (T0 $q* $j $vs $vt)) "")
     (list (Mtext "(10)") (nopstep (T0 $q* $j $vs $vt) $vr $vr $LEFT (T0 $q $j $vs $vt $vr)) ""))
    (P (Em "模拟阶段II.") " 对于" (∈ (&cm (par0 $vs) (par0 $vt) (par0 $vr)) (&union $Σm (setE :B)))
       ", " (∈ $q $Q) ", " (∈ $j $1..m) ", 满足"
       (MB (: $before (^ $leads $t) $after) ",")
       "其中" (&= $t $m) ", 或者" (&< $t $m) "且" (&= $q^ $fin) ", 并且"
       (&= (vpi $1) (&cm (pi_ $1) $dots (pi_ $m))) ", "
       (&= (vpi $2) (&cm (pi_ (&+ $m $1)) $dots (pi_ (&i* $2 $m)))) ", "
       (&= (vpi $3) (&cm (pi_ (&+ (&i* $2 $m) $1)) $dots (pi_ (&i* $3 $m)))) ":")
    (let ((mid (Txt "如果" (&<= (&+ $m $1) $l-1 (&i* $2 $m)))))
      (MB (Tab #:attr* '((columnspacing "0.8em 1.5em") (rowspacing "0.8em")) "left left left"
           (list (Mtext "(11)") (step2 $LEFT $vs (vpi $1) $DOWN) (Txt "如果" (&<= $1 $l-1 $m)))
           (list (Mtext "(12)") (step2 $RIGHT $vr (vpi $3) $DOWN)
                 (Txt "如果" (&<= (&+ (&i* $2 $m) $1) $l-1 (&i* $3 $m))))
           (list (Mtext "(13)") (step2 $LEFT $vs (vpi $1) $RIGHT)
                 (Lines mid (Txt "且" (&!= (vpi $1) $vs))))
           (list (Mtext "(14)") (step2 $RIGHT $vr (vpi $3) $LEFT)
                 (Lines mid (Txt "且" (&!= (vpi $3) $vr))))
           (list (Mtext "(15)")
                 (nopstep (T0 $q $j $3sig) (par0 $vt) (par0 (vpi $2)) $DOWN (T0 $q^ $l))
                 (Lines mid (Txt "且" (&= (vpi $1) $vs) ", " (&= (vpi $3) $vr)))))))
    (P (Em "解压缩阶段.") " 对于所有的" (∈ (par0 $vs) (&union $Σm (setE :B))) ", " (∈ $j $1..m) ":")
    (Trans
     (list (Mtext "(16)") (T0 (T0 $fin $j) (T0 :B (sig $j+1) $LEFT) (T0 $vs $vs $DOWN) (ell_ $inf)) "")))
   (P "{译注: 原文在 (12) 和 (14) 的第二个转移中将所读取的" $vr "写作" $vs ", 在 (13) 的第二个转移中将所写入的"
      (vpi $1) "写作" (vpi $3) ", 应为笔误: 向右移动之后所扫描的是" $vr ", 向左移动之后应改写的是左边的元组.}")
   (P "读者若是看到前述定理的类似版本, 其中项" (&+ (&i* $2 $n) $4)
      "被替换为某个其他的项, 不应感到惊讶. 这个项对于Turing机器定义中的细小改变是敏感的. "
      "例如, 一些模型只允许机器在单独一步中写入一个符号或者移动一个方格, 而不能二者兼具, 这就造成了差异.")
   (H3 "练习")
   ((Ex "18.1") "表明" (==lin :L :M) "蕴涵" (&= (PT :L) (PT :M)) ".")
   ((Ex "18.2") "表明" (ERef "命题" "9.2.2") "中以WHILE写成的F的解释器" :int
                "至多引起程序无关的常数减速: 给定任意的F程序" :p "和输入" :d ", "
                (&<= (ap (Time :int :WHILE) (Pair :p :d)) (&d* $b (tm :p :F :d))) ".")
   ((Ex "18.3") "通过表明" (ExRef "18.2") "的解释器" :int "可被替换为一个I程序来完成" (ERef "引理" "18.3.2") "的第1部分.")
   ((Ex "18.4") "表明" (ERef "命题" "9.2.1") "中以F写成的I的解释器" :int
                "至多引起常数减速: 对于任意的I程序" :p "和输入" :d ", "
                (&<= (ap (Time :int :F) (Pair :p :d)) (&d* $b (tm :p :I :d)))
                ". {译注: 原文将此命题的编号写作9.2.2, 应为笔误.} 这就完成了" (ERef "引理" "18.3.2") ".")
   ((Ex "18.5") "展示如何模拟一个具有若干数组的类Pascal程序, 使得每个操作的开销时间不超过一个常数. "
                "{译注: 原文句末还有一个孤立的单词RAM, 应为排版残留.}")
   ((Ex "18.6") "* GOTO的类Pascal实现并不完全是一个SRAM程序, 因为它具有若干数组, 还有记录. "
                "证明这等价于一个至多线性地慢一些的SRAM程序. 推论: 任何GOTO程序" :p "都可由一个SRAM程序" :q
                "实现, 其运行时间关于" :p "的运行时间是线性的." (Br)
                "其中的常系数依赖于程序" :p "吗?")
   ((Ex "18.7") "非形式化地论证, 在SRAM计算的对数时间代价度量之下" (<=poly :SRAM :TM)
                ". 表明这蕴涵" (&= $PTIME (PT :SRAM)) ".")
   ((Ex "18.8") "为什么" (ERef "定理" "18.4.2") "的证明方法不能应用于WHILE或者GOTO?")
   (H3 "参考文献")
   (P "随机存取机器由Shepherdson和Sturgis在1963年引入 " (Cites 163)
      ". Aho, Hopcroft和Ullman的书包含了对于多项式时间的健壮性的良好讨论 " (Cites 2)
      ". 这种洞察出自若干作者的工作, 包括Cobham, Edmonds, Cook和Karp " (Cites 25 42 26 95) ".")))
(define $an (&d* $a $n))
(define $abn (&d* $a $b $n))
(define $cke (&+ $c $k $e))
(define $pd (Pair :p :d))
(define $fg-cond
  (Span "设函数" (&cm $f $g) "是时间可构造的, 对于所有的" $n "有" (&>= $f$n $n) "和" (&>= $g$n $n) ", 并且"))
(define part-19
  (list
   (Ch "19" "WHILE程序的线性和其他时间层级")
   (P "一个有趣的问题是: 对于一个给定的编程语言" :L ", " (&< $a $b)
      "是否蕴涵 {原注: 这里的" $n "是程序输入的长度.}"
      (MB (&subne (TI :L $an) (TI :L (&d* $b $n))) "?")
      "换言之: 如果给予" :L "-程序更大的" (Q "运行时间配额")
      ", 那么它们可以解决更多的问题吗? 在本章中我们给出肯定的回答, "
      "方法是证明: 只要将可用的时间增加得足够多, 可解问题的类就的确会增大, 即便是在线性时间界之内.")
   (P "第一个结果关心的是WHILE语言的一个被称为I的小子集, 其中程序被限制于一个变量. 我们证明对于I和F ("
      (SecRef "9.1") "的函数式语言) 而言, 在线性时间界之下" (Em "常数时间因子的确是要紧的")
      ". 这个结果与日常经验相符, 而与由" (ERef "定理" "18.4.2") "所见的Turing机器的情况形成对比.")
   (P "证明的一个关键在于I的一个" (Q "高效") "的自解释器的存在性. 它被用于对角线论证的一个时间有界的版本, "
      "而对角线论证之前曾被用来表明不可计算函数的存在性.")
   (P "我们首先对于I表明这一点, 然后将结果扩展至函数式语言F, 再扩展至超线性的时间界: "
      "当一个时间界函数在极限意义下支配另一个时, 就可以出现真正的增长. 最后, 我们会提到构造层级的一些限度; "
      "那些结果的证明将出现于之后的一章.")
   (P "对于I, 我们具体地表明存在一个常数" $b ", 使得对于任意的" (&>= $a $1) "都存在一个判定问题" $A
      ", 其不能由任何在以" $an "为界的时间内运行的程序解决. "
      (Em "不论一个人有多聪明") " (不论是在编程上, 在问题分析上, 还是兼在二者上), 这一事实都为真.")
   (P "另一方面, 存在一个常数" $b ", 使得问题" $A (Em "可以") "由某个I程序在所有大小为" $n "的输入上以"
      $abn "的时间解决. 换言之, 提供充分多的额外时间可证明地给出了更强的问题解决能力, 即便是在" $LINTIME "之内.")
   (P "Hesselund和Dahl已经在计算机上详细地实施了本质上相同的构造. 通过仔细地检查他们的构造中的常数因子, 他们在 "
      (Cites 31) " 中确立了" (TI :I (&+ (&d* $201 $a $n) $48)) "真包含" (TI :I $an) ", 所以这个结果对于值"
      (&= $b (&+ $201 $48) $249) "成立.")
   (Sec "19.1" "I的一个高效通用程序")
   (P "I程序的运行时间恰如" (SecRef "16.4.3") "中那样定义 (这是合理的, 因为I是WHILE的一个子集). 我们将表明, 在"
      (SecRef "4.1.1") "中所开发的I的通用程序是" (Q "高效") "的, 我们以确定的技术性含义来使用这个术语:")
   (P "所谓" (Q "高效") "的解释器, 是指使用它的代价至多为" (Em "程序无关的线性开销") ", 见" (SecRef "16.3.2")
      ". 注意到下面的常数" $a "是在" :p (Em "之前") "量化的, 所以一个高效的解释器所造成的开销与其所解释的程序无关.")
   ((Definition "19.1.1")
    "一个以" :L "写成的" :S "-解释器" :int "是" (Em "高效的") ", 如果存在一个常数" $a "使得对于所有的"
    (∈ :p (Progs :S)) "和" (∈ :d (Data :S)) ":"
    (MB (&<= (ap (Time :int :L) $pd) (&d* $a (tm :p :S :d))) "."))
   (P (B "构造一个高效的解释器") (Br)
      "回忆一下" (SecRef "4.1.1") "中所构造的单变量WHILE程序的解释器" :u1var ". 它具有形式:"
      (CodeB "read PD;                (* Input (p.d)                       *)
 P  := hd PD;           (* P = ((var 1) c (var 1))           *)
 C  := hd (tl P)        (* C = c         program code is c   *)
 Cd := cons C nil;      (* Cd = (c.nil), Code to execute is c *)
 St := nil;             (* St = nil,     Stack empty         *)
 Vl := tl PD;           (* Vl = d        Initial value of var.*)
 while Cd do STEP;      (* do while there is code to execute *)
write Vl;")
      "其中" :STEP "是" (FigRef "4.1") "的大型" (Code "rewrite") "命令. 很容易看出这个程序" :u1var
      "在上述意义下是高效的:")
   ((Proposition "19.1.2")
    "存在" $a "使得对于所有的" :p "和" :d
    (MB (&<= (ap (Time :u1var :WHILE) $pd) (&d* $a (tm :p :WHILE :d))) "."))
   ((proof)
    "注意到" (FigRef "4.1") "的整个" :STEP "命令是一段固定的无迭代的代码. 对于" :p "的任意一个操作, " :STEP
    "通过匹配控制栈" (Code "Cd") "的栈顶, 在一些情形下还有计算栈" (Code "St")
    "的栈顶, 来寻找要应用的合适规则. 对于任意一个" :p "的操作, 只需花费常数量的时间 (与" :p "和" :d
    "无关) 来寻找合适的重写规则并实现其效果." (Br)
    "被解释程序的任意单独一步, 至多通过应用两次" :STEP "的迭代来实现. 例如, 对于" (Code "while E do C")
    "是否应该第一次执行" :C "的判定, 在" :p "中花费一步 (此外还有对" :E "求值的时间). 解释器通过应用" :STEP
    "两次来实现" (Code "while E do C") "的动作: 一次是在对表达式" :E "求值之前设置代码栈; 另一次是在" :E
    "求值之后, 检查" :E "的值以查看是要进入命令" :C "还是退出" :while "循环." (Br)
    "这蕴涵对于" (Em "所有") "计算, 解释/执行时间之比存在一个一致且程序无关的上界." (Br)
    "被模拟的程序" :p "中的变量访问由" :u1var "中的动作模拟. 既然" :p
    "至多只有一个变量, 这些动作的执行时间就与" :p "无关. 它们" (Em "的确") "依赖于解释器" :u1var
    ", 但是与程序" :p "无关." (Br)
    "然而, 如果允许" :p "是任意的多变量WHILE程序, 那么并不清楚程序无关的上界是否能够存在. "
    "问题在于, 如果被解释的程序具有多个变量, 那么模拟变量访问和存储的动作所花费的时间将依赖于" :p "中变量的数目.")
   (P (Em "评注") ": " :u1var "还满足另一个自然的不等式, 其方向相反: 存在一个常数" $b
      "使得对于每个单变量程序" :p "和输入" :d ":"
      (MB (&<= (tm :p :WHILE :d) (&d* $b (ap (Time :u1var :WHILE) $pd))) ".")
      "这样的界是相当自然的, 因为被解释程序" :p "的每个单独步骤都由" :u1var "的若干个动作 (总是多于一个) 来模拟.")
   (P "尽管自然, 但是这样的常数" $b "并非对于" (Em "所有") "通用程序都存在, "
      "因为存在着无限的程序类, 其中的程序被模拟起来可以比它们自己运行还要快. "
      "做到这一点的一种方式是记住某个子计算之前是否执行过, 如果是的话, 就从内存中取出其结果, 而不是重复计算. "
      "这样的一个例子是Cook的牵涉栈程序的构造 " (Cites 30 6) ".")
   (P (B "I的一个高效自解释器") (Br)
      "然而, 程序" :u1var "并不是一个自解释器, 因为它自身使用了多于一个的变量 (例如" (Code "Cd") "和" (Code "St")
      "). 不过, 它可以被翻译成一个自解释器, 见" (SecRef "3.7.1") ".")
   ((Theorem "19.1.3") (ERef "定理" "4.2.1") "的自解释器" :i "是高效的.")
   ((proof)
    "正确性证明类似于" (ExRef "4.1") "的证明. 被解释程序的每个操作都由程序无关数目的解释器操作来实现.")
   (Sec "19.2" "I的一个高效计时通用程序")
   ((Definition "19.2.1")
    "一个I程序" :tu "是一个" (Em "计时通用程序") ", 如果对于所有的" (∈ :p (Progs :I)) ", " (∈ :d $DD) "和" (&>= $n $1) ":"
    (Ol (Li "如果" (&<= (app (Time :p) :d) $n) ", 那么"
            (&= (ap (den :tu) (par0 (: :p pair-dot :d pair-dot (niln $n)))) (Pair (app (den :p) :d) :nil)) ", 并且")
        (Li "如果" (&> (app (Time :p) :d) $n) ", 那么"
            (&= (ap (den :tu) (par0 (: :p pair-dot :d pair-dot (niln $n)))) :nil) ".")))
   (P (ap (den :tu) (par0 (: :p pair-dot :d pair-dot (niln $n)))) "的效果是将" :p "模拟"
      (appl $min $n (app (Time :p) :d)) "步. 如果" (&<= (app (Time :p) :d) $n) ", 即" :p "在" $n
      "步之内终止, 那么" :tu "产生一个包含" :p "的结果的非" :nil "值. 如果不是这样, 那么就产出值" :nil ", 以表明"
      (Q "超出时间限制") ".")
   (P "类似于解释器的术语, 我们说:")
   ((Definition "19.2.2")
    "一个计时通用I程序" :tu "是" (Em "高效的") ", 如果存在一个常数" $k "使得对于所有的" :p ", " (∈ :d $DD) "和" (&>= $n $1) ":"
    (MB (&<= (ap (Time :tu) (Pair $pd (niln $n))) (&d* $k (appl $min $n (app (Time :p) :d)))) "."))
   (P "现在我们将构造I的一个高效计时通用程序" :tu ".")
   ((Construction "19.2.3")
    "回忆" (SecRef "19.1") "中I的通用程序" :i ". 它是通过将WHILE程序" :u1var " (加上其" :STEP "命令) 翻译为I而构建的." (Br)
    "构造" :tu "的想法是从" :u1var "开始, 添加一个额外的输入: 一个形式为" (niln $n) "的" (Em "时间限制")
    ", 其存储于变量" (Code "Cntr") "之中, 以及一些额外的" (Q "计时") "代码. 每当完成了对于程序输入" :p "在数据输入"
    :d "上的一个操作的模拟, " (Q "计时") "代码就会将" (Code "Cntr") "递减并对其进行测试, 在它达到零时停止. 将所得的程序称为"
    :tt "." (Br)
    "细节: 程序" :tt "见" (FigRef "19.1") ", 其对于成员资格测试使用了一种简写记号. 这很容易转化为实际的I命令. 最后, 令" :tu
    "是按照" (ERef "命题" "3.7.4") "将" :tt "从WHILE翻译为单变量I代码的结果.")
   ((Lemma "19.2.4") :tu "是一个高效计时通用I程序.")
   ((Fig "19.1" "一个高效计时通用程序" :tt ".")
    (CodeB "read X;                       (* X = ((p.d).nil" (Sup (I "n")) ") *)
Cd := cons (hd (hd X)) nil;   (* Code to be executed *)
Vl := tl (hd X);              (* Initial value of simulated X *)
Cntr := tl X;                 (* Time bound *)
St := nil;                    (* Computation stack *)
while Cd do
  if Cntr
  then { if hd (hd Cd) &isin; {" (UL "quote") "," (UL "var") "," (UL "do_hd") "," (UL "do_tl") ",
                           " (UL "do_cons") "," (UL "do_asgn") "," (UL "do_while") "}
         then Cntr := tl Cntr;
         STEP; X := cons Vl nil;}
  else { Cd := nil; X := nil};
write X"))
   ((proof)
    "为了证明" :tu "是高效的, 我们必须找到一个" $k "使得对于所有的" (∈ :p (Progs :I)) ", " (∈ :d $DD) "和" $n
    ", 以下二者都成立:"
    (MB (Calc #:rel $<=
              (list (ap (Time :tu) (Pair $pd (niln $n))) (&d* $k (app (Time :p) :d)))
              (list (ap (Time :tu) (Pair $pd (niln $n))) (&d* $k $n))))
    "由类似于" (ERef "命题" "19.1.2") "的推理, 第一个不等式成立. 第二个不等式由" :tu "的形式立即得到, 因为"
    (Code "Cntr") "随着每次迭代而减小. 如果" (&cm $k_1 $k_2) "分别满足第一个和第二个不等式, 那么"
    (appl $max $k_1 $k_2) "同时满足二者.")
   (Sec "19.3" "I的线性时间层级: 常数时间因子" (Em "的确") "要紧")
   ((Theorem "19.3.1")
    "存在一个" $b "使得对于所有的" (&>= $a $1) ", 存在一个集合" $A "属于" (TI :I $abn) "但不属于" (TI :I $an) ".")
   ((proof)
    "令程序" :diag "如" (FigRef "19.2") "所示. 断言: 对于合适的" $b " (和所有的" $n "), 集合"
    (MB (&= $A (setI :d (&= (app (den :diag :I) :d) :true))))
    "属于" (TI :I $abn) ", 但不属于" (TI :I $an) ". {译注: 原文将语义括号的上标写作" :L
    ", 应为笔误.} 此外, 我们将会看到" $b "与" $a "和" $n "无关."
    ((Fig "19.2" "对角化程序" :diag ".")
     (CodeB "read X;
Timebound := nil" (Sup (I "a") "&sdot;|X|") ";
Arg := cons (cons X X) Timebound;
X := tu Arg;               (* Run X on X for up to " (I "a") "&sdot;|X| steps *)
if hd X then X := false    (* or until Timebound is reduced to zero *)
        else X := true;
write X"))
    "现在我们来分析程序" :diag "在输入" :p "上的运行时间. 既然" $a "是固定的, 对于某个" $c "和所有的" :d ", "
    (niln (&d* $a |d|)) "可在" (&d* $c $a |d|) "的时间内计算. 我们隐含地假定命令"
    (Q (Code "Timebound := nil" (Sup (I "a") "&sdot;|X|"))) "已经被替换为进行这一计算的代码." (Br)
    "由" (ERef "引理" "19.2.4") ", 存在" $k "使得" (FigRef "19.1") "的计时通用程序" :tu "的运行时间满足"
    (&<= (ap (Time :tu) (Pair (Pair :p :p) (niln $n))) (&d* $k (appl $min $n (app (Time :p) :p))))
    ". 因此, 命令" (Q (Code "X := tu Arg")) "花费的时间至多为"
    (MB (&<= (&d* $k (appl $min (&d* $a |p|) (app (Time :p) :p))) (&d* $k $a |p|)) ",")
    "所以在输入" :p "上, 程序" :diag "的运行时间至多为"
    (MB (&+ (&d* $c $a |p|) (&d* $k $a |p|) $e) ",")
    "其中" $c "是用于计算" (&d* $a (&abs :X)) "的常数因子, " $k "来自计时通用程序, 而" $e "计入了计算"
    (Code "Timebound") "和运行" :tu "之外的时间. 现在" (&>= |p| $1) ", 所以"
    (MB (&<= (&+ (&d* $c $a |p|) (&d* $k $a |p|) $e) (&d* $a (par0 $cke) |p|)) ",")
    "这蕴涵" (∈ $A (TI :I $abn)) ", 其中" (&= $b $cke) "." (Br)
    "我们以对角线论证证明" (&!in $A (TI :I $an)) ". 为了导出矛盾, 设" (∈ $A (TI :I $an))
    ". 那么, 存在一个程序" :p ", 其判定" $A "的成员资格, 并且对于所有的" (∈ :d $DD) "满足"
    (&<= (app (Time :p) :d) (&d* $a |d|)) ". 现在考虑以" :p "自身作为输入来运行" :p "的效果, 即计算"
    (app (den :p) :p) ". 事实" (&<= (app (Time :p) :p) (&d* $a |p|)) "蕴涵" (FigRef "19.2") "中的" :tu
    "具有充分的时间来将" :p "在输入" :p "上模拟至完成. 根据" (ERef "定义" "19.2.1") ", 这蕴涵"
    (MB (&= (ap (den :tu) (Pair (Pair :p :p) (niln (&d* $a |p|)))) (Pair (app (den :p) :p) :nil)) ".")
    "{译注: 原文将所援引的定义编号写作19.2.2, 应为笔误.} 如果" (app (den :p) :p) "是" :false ", 那么由" :diag
    "的构造可知" (&= (app (den :diag) :p) :true) ". 如果" (app (den :p) :p) "是" :true ", 那么"
    (&= (app (den :diag) :p) :false) ". 两种情形都与" :p "和" :diag "都判定" $A
    "的成员资格的假设相矛盾. 唯一没有正当理由的假设是" (∈ $A (TI :I $an)) ", 所以它必然是假的.")
   (P (B "两个开放问题.")
      (Ol (Li (ERef "定理" "19.3.1") "对于值" (&= $b (&+ $201 $48) $249) "成立. "
              $b "还能进一步减小吗, 或许甚至对于任意的" (&> $epsv $0) "减小到" (&+ $1 $epsv) "?")
          (Li (ERef "定理" "19.3.1") "对于语言WHILE或者GOTO成立吗?"))
      "这个定理的证明技术可以扩展至SRAM, 尽管会牵涉稍微更复杂的编程.")
   ((Theorem "19.3.2")
    "不论是对于单位代价度量还是对数代价度量, 都存在一个常数" $b "使得对于所有的" (&>= $a $1)
    ", 存在一个判定问题" $A "属于" (TI :SRAM $abn) "但不属于" (TI :SRAM $an) ".")
   ((proof) (ExRef "19.3") "和" (ExRef "19.4") ".")
   (Sec "19.4" "F的线性时间层级")
   ((Theorem "19.4.1")
    (ERef "定理" "19.3.1") "的结果对于单变量单原子的函数式语言F成立.")
   ((proof)
    "根据" (ERef "定理" "19.3.1") ", 对于所有的" $a "有"
    (&subne (TI :I $an) (TI :I (&d* (&i* $a $b) $n))) ". 使用这一点以及" (ERef "引理" "18.3.2") "中的常数" (&cm $c $d)
    ", 我们得到一串包含关系:"
    (MB (: (TI :F $an) $sube (TI :I (&d* (&i* $a $d) $n)) (Mo "&subne;")
           (TI :I (&d* (&i* $a $b $d) $n)) $sube (TI :F (&d* (&i* $a $b $c $d) $n))) ",")
    "所以这个结果以" (&i* $b $c $d) "代替" (ERef "定理" "19.3.1") "中的" $b "而成立.")
   (Sec "19.5" "超线性时间的层级结果")
   (P "我们之前对于语言I和F表明了, 在" (Em "线性") "时间界之内, 增加的时间可证明地给出了更强的判定能力. 证明技术牵涉对角化. "
      "在本节中, 我们将这个主题继续推进, 对于其他计算模型以及其他时间界表明类似的结果. 特别地, 我们将会查看"
      (Em "渐近复杂度") ", 以表明当一个函数时间界在极限意义下比另一个增长得更快时, "
      "存在可在较大的时间界之内解决但不能在较小的时间界之内解决的问题.")
   (P "首先是之前所见构造的一个轻微推广.")
   ((Construction "19.5.1")
    "给定一个I程序" :b ", 考虑" (FigRef "19.3") "中的程序" :diag-b ", 其中" :tu "是" (ERef "引理" "19.2.4")
    "的计时通用程序:"
    ((Fig "19.3" "对角化程序" :diag-b ".")
     (CodeB "read X;
Timebound :=  b X;                     (* Insert body of b here *)
Arg       :=  cons (cons X X) Timebound;
X         :=  tu Arg;       (* run X on input X until it stops, *)
if hd X                 (* or until Timebound is reduced to nil *)
then X := false else X := true;
write X")))
   (P (B "行为:") " 设" (app (den :b) :d) "总是产出形式为" (niln $m) "的值 (在我们的应用中总会如此). 那么, 对于任意满足"
      (&= (app (den :b) :p) (niln $m)) "的输入" (∈ :p $DD) ":"
      (MB (&= (app (den :diag-b) :p)
              (Choice0
               (:true (Txt "如果" (&> (app (Time :p) :p) $m)))
               (:false (Txt "如果" (&<= (app (Time :p) :p) $m) "且" (&!= (app (den :p) :p) :false)))
               (:true (Txt "如果" (&<= (app (Time :p) :p) $m) "且" (&= (app (den :p) :p) :false)))))))
   (P (B "时间分析:") " 令" $k "是计时通用程序" :tu "所招致的解释和计数开销, 而" $e
      "是执行上面最后的测试的时间. 那么, 对于任意的" (∈ :p $DD)
      (MB (Calc #:rel $<=
                (list (app (Time :diag-b) :p)
                      (&+ (app (Time :b) :p)
                          (&d* $k (appl $min (&+ (&abs (app (den :b) :p)) $e) (app (Time :p) :p)))))
                (list #f (&+ (app (Time :b) :p) (&d* $k (&abs (app (den :b) :p))) $e)))))
   (P (B "时间可构造函数") (Br)
      "动机: 一个时间界函数" $f$n "若要有用, 那么在给定大小为" $n "的输入时, 就必须能够"
      (Em "以不超过" $f$n "步的量级的计算") "来弄清楚有多少时间" $f$n "可用.")
   ((Definition "19.5.2")
    "函数" (func $f $NN $NN) "是" (Em "时间可构造的") ", 如果存在一个程序" :b "和一个" (&> $c $0)
    "使得对于所有的" (&>= $n $0) ":"
    (MB (split8 (&= (app (den :b) (niln $n)) (niln $f$n)) (Mtext "并且")
                (&<= (app (Time :b) (niln $n)) (&d* $c $f$n))) "."))
   (P "许多熟悉的单调函数都是时间可构造的, 例如所有的线性函数, 所有的多项式, 以及每当" (&cm $f $g)
      "是时间可构造的时候的" (&cm (&+ $f $g) (&* $f $g) $f^g) " (" (ExRef "19.7")
      "). {译注: 原文将练习编号写作19.8, 应为笔误.}")
   (P "一个更加宽松的定义是令" (app (den :b) (niln $n)) "是" $f$n "的" (Em "二进制")
      "表示. 以下所有内容在这种更广的表述下也行得通; 只有细小的改变是必要的.")
   ((Theorem "19.5.3")
    "设" $f "是时间可构造的, 并且对于所有的" $x "有" (&!= (app $f $x) $0) ". 那么, 存在" (&> $b $0) "使得"
    (&!= (&setm (TI :I (&i* $b $f)) (TI :I $f)) $empty) ".")
   ((proof)
    "设" :b "和" $c "如时间可构造的定义所述, 并令程序" :diag-b "如" (ERef "构造" "19.5.1") "所示. 那么"
    (MB (&<= (app (Time :diag-b) :p)
             (&+ (&d* $c (app $f |p|)) (&d* $k (app $f |p|)) $e)
             (&d* (par0 $cke) (app $f |p|))) ",")
    "所以由" :diag-b "所判定的集合" $A "位于" (app $TIME (&d* (par0 $cke) $f)) "之中." (Br)
    "现在设" (∈ $A (app $TIME $f)) ". 那么, 对于某个程序" :p "有" (&= (den :diag-b) (den :p)) ", 其对于所有的"
    (∈ :d $DD) "满足" (&<= (app (Time :p) :d) (app $f |d|)) ". 查看" :diag-b "在输入" :p "上的行为, 我们看到"
    (Code "Timebound") "被设置为" (niln (app $f |p|)) ", 所以计时通用程序" :tu "具有足够的时间来将" :p "在" :p
    "上模拟至完成. 因此"
    (MB (&= (app (den :p) :p) (app (den :diag-b) :p)
            (Choice0
             (:false (Txt "如果" (&!= (app (den :p) :p) :false)))
             (:true (Txt "如果" (&= (app (den :p) :p) :false))))))
    "这是一个矛盾, 其足以证明定理.")
   (P (B "一些传统定理") (Br)
      "以下定理推广了" (ERef "定理" "19.5.3") ", 因为上时间界和下时间界" (&cm $f $g) "可以是两个相当不同的函数.")
   ((Theorem "19.5.4")
    $fg-cond (&= (limi (over $g$n $f$n)) $0) ". 那么" (&!= (&setm (TI :I $f) (TI :I $g)) $empty) ".")
   ((proof)
    "这与" (ERef "定理" "19.5.3") "的证明非常类似, 但是需要" (Q "填充引理") "即" (ERef "引理" "14.4.4") ".")
   ((Corollary "19.5.5")
    "对于任意的" (&> $epsv $0) "和" (&> $k $0) ", "
    (&!= (&setm (TI :I (lamn (^ $n (&+ $k $epsv)))) (TI :I (lamn (^ $n $k)))) $empty) ".")
   (P "以下定理可由类似于" (ERef "定理" "19.5.3") "的对角线构造直接证明, 尽管更加复杂, 因为对于语言TM或者RAM而言, "
      "自解释器不如对于GOTO那样容易编写. 或者, 也可以使用" (ERef "定理" "19.5.4") "来证明稍弱一些的版本.")
   ((Theorem "19.5.6")
    $fg-cond (&= (limi (over $f$n (par0 (: $g$n (ap $log $g$n))))) $inf) ". 那么"
    (&!= (&setm (TI :TM $f) (TI :TM $g)) $empty) ".")
   ((Theorem "19.5.7")
    $fg-cond (&= (limi (over $f$n $g$n)) $inf) ". 那么"
    (&!= (&setm (TI :SRAM $f) (TI :SRAM $g)) $empty) ".")
   (H3 "练习")
   ((Ex "19.1") "为什么" (ERef "定理" "19.3.1") "的证明方法不能应用于WHILE或者GOTO?")
   ((Ex "19.2") "证明存在可由WHILE程序在" (^ $n $3) "的时间内解决但不能在" $n^2 "的时间内解决的问题. 提示: 使用"
                (ERef "定理" "19.5.4") "的结果, 再加上以I程序模拟WHILE程序的代价界.")
   ((Ex "19.3") "草绘SRAM程序的一个通用程序的构造. 其可以将要被解释的程序存储于奇数内存位置, 并且可以将程序内存单元"
                (It "loc") "表示于解释器的内存单元" (&d* $2 (It "loc"))
                "之中. 在单位代价的假设下, 讨论其运行时间与被解释程序的运行时间之间的关系.")
   ((Ex "19.4") "对于前一练习的解释器, 考虑一种还计入了指令访问代价的对数代价. "
                "因此, 所有时间都如之前给出的SRAM指令时间表中那样, 但是对于执行位置" $ell "处的指令要添加因子"
                (ap $log $ell) "." (Br)
                "表明在这种代价之下, 总的解释时间将以程序无关的常数乘以被解释程序的运行时间为界.")
   ((Ex "19.5") "由" (ExRef "19.3") "证明" (ERef "定理" "19.3.2")
                "的单位代价版本: 如" (ERef "定理" "19.3.1") "中那样, 线性时间SRAM可判定的集合具有一个按照常系数排序的无限层级.")
   ((Ex "19.6") "由" (ExRef "19.4") "证明" (ERef "定理" "19.3.2") "的对数代价版本.")
   ((Ex "19.7") "证明以下函数是时间可构造的:"
                (Ol (Li (&= $f$n (&+ (&i* $a $n) $b)) ", 其中" $a "和" $b "是非负整数常数.")
                    (Li (&+ $f $g) ", 假定" (&cm $f $g) "是时间可构造的.")
                    (Li (&* $f $g) ", 假定" (&cm $f $g) "是时间可构造的.")
                    (Li $f^g ", 假定" (&cm $f $g) "是时间可构造的.")))
   ((Ex "19.8") "我们称一个数值函数" (func $f $NN $NN) "是WHILE可计算的, 如果存在一个WHILE程序, 其在给定"
                (niln $n) "时计算出" (niln $f$n) ". 证明如果" $f "是WHILE可计算的, 那么存在一个函数" $h
                "使得对于所有的" $n "有" (&>= (app $h $n) $f$n) ", 并且" $h "是时间可构造的.")
   (H3 "参考文献")
   (P "关于时间有界层级的最早工作出自1965年, 归功于Hartmanis, Lewis和Stearns " (Cites 64 65)
      ". I语言中线性时间的层级结果于1993年出现在 " (Cites 78)
      " 中. Gurevich和Shelah的论文以及Schönhage的论文包含相关的工作 " (Cites 60 159) ".")))
(define jcc_p9 (append part-18 part-19))
