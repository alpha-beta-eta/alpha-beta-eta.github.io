#lang racket
(provide jcc_p11)
(require "jcc_defs.rkt")
;local notation
(define $log (Mi "log"))
(define (Log x) (ap $log x))
(define (Log^2 x) (ap (^ $log $2) x))
;invisible times with a thin space, for k log n
(define $i*sp (Mo "&it;" #:attr* '((lspace "0") (rspace "0.17em"))))
(define $size (It "size"))
(define $Readin (It "Readin"))
(define $Acc (It "Acc"))
(define $space (It "space"))
(define $MFG (It "MFG"))
(define $end (It "end"))
(define $v_0 (_ $v $0))
(define $v_end (_ $v $end))
(define $r-1 (&- $r $1))
(define $i-1 (&- $i $1))
(define $m-1 (&- $m $1))
(define $graph (tu0 $V $E $v_0 $v_end))
(define $fn (app $f $n))
(define $|d| (&abs :d))
(define $f|d| (app $f $|d|))
(define $Gpd (app (_ $G :p) :d))
(define $01 (setE :0 :1))
(define $01* (&* $01))
(define $DD_01 (_ $DD (: :0 :1)))
(define $GAP (Rm "GAP"))
(define $coGAP (Oline $GAP))
(define $C^ (^ $C $prime))
(define $d_0 (_ :d $0))
(define $conf (tu0 $ell $i $j :W))
(define (BigO . x*) (app $O (apply : x*)))
(define (Path k) (^ $-> k))
(define (Goes x k y) (: x (Path k) y))
(define (sg s) (_ $sigma s))
(define (St l s) (tu0 l s))
(define $lineq (^ $equiv (It "lintime")))
(define $WHro (Tt "WHro"))
(define $GOTOro (Tt "GOTOro"))
(define $F+rotr (Tt "F+rotr"))
(define $CMnoinc (^ :CM (Tt "\\C:=C+1")))
(define $CMvalue (^ :CM (app (It "value") $n)))
(define $CMlogspace (^ :CM (It "logspace")))
(define $CMlogrec (^ :CM (It "logspace+rec")))
(define $subne (Mo "&subne;"))
(define (over L C) (^ C L))
(define (Floor x) (: (Mo "&lfloor;") x (Mo "&rfloor;")))
(define (Ceil x) (: (Mo "&lceil;") x (Mo "&rceil;")))
(define $chain
  (&= (&sube $LOGSPACE $NLOGSPACE $PTIME $NPTIME $PSPACE) $NPSPACE))
(define (BTable . row*)
  (keyword-apply
   CTable '(#:attr*) '(((border "1") (style "margin: auto; border-collapse: collapse") (cellpadding "5")))
   row*))
;code spread over several lines in a table cell
(define (Codes . line*)
  (apply Span (add-between (map (lambda (l) (if (string? l) (Code l) l)) line*) (Br))))
(define ch22
  (list
   (Ch "22" "非确定性计算")
   (P (Em "非确定性程序") "是可以" (Q "猜测") "的程序, 即其下一状态的转移关系是多值的, 而不像迄今为止那样是一个部分函数. "
      "只要添加一种指令形式" $ell (Code ": goto " $ell^ " or " $ell^^)
      ", 就可以将这种能力添加到任何已经见过的命令式计算模型上. "
      "其语义是扩大" (FigRef "7.1") "的状态转移关系, 使其也允许转移"
      (MB (&-> (St $ell $sigma) (St $ell^ $sigma)) (Mtext "&nbsp;和&nbsp;")
          (&-> (St $ell $sigma) (St $ell^^ $sigma)) "."))
   (P "相应地, 为了使" (Code "while") "程序变成非确定性的, 可以添加一个" (Q "选择命令") ", 例如"
      (CodeB "C  ::=  choose C1 or C2")
      "其具有自然的语义: 命令" (Code "C1") "和命令" (Code "C2") "中的任何一个都可以被执行.")
   (P "注意非确定性程序在数学的意义上" (Em "不是") "函数性的: 相同的输入可能引起许多不同的计算, "
      "其中有些可能不会终止, 而有些可能以不同的输出终止.")
   (Sec "22.1" "非确定性接受的定义")
   ((Definition "22.1.1")
    "一个计算" (: :p $vdash (&-> $s_1 $s_2 $..h $s_t)) "是" (Em "接受的") ", 如果其终止并写出输出" :true
    ". 一个输入" (∈ :d (Data :L)) "被非确定性程序" :p (Em "接受") ", 如果" :p "至少有一个接受的计算"
    (: :p $vdash (&-> $s_1 $s_2 $..h $s_t)) ", 其中" (&= $s_1 (tu0 $1 (app $Readin :d)))
    ". 被" :p (Em "接受的集合") (&sube (app $Acc :p) $D) "根据定义是"
    (MB (&= (app $Acc :p) (setI (∈ :d (&* Σ)) (Txt :p "接受" :d))) "."))
   (P "这有时被称为" (Q "天使式非确定性") ": 输入" :d "被接受, 如果存在至少一个" (Q "猜测")
      "的序列导向输出" :true ", 但是定义并没有说明如何才能获得这样一个序列. "
      "我们可以将接受想成是在给定输入上的所有可能的计算构成的树中进行搜索的结果, "
      "这个搜索成功地找到了一条以" (Q "接受") "结尾的分支.")
   (Sec "22.2" "一个简单的例子: 寻找路径")
   (P "问题是, 给定一个有向图" (&= $G (tu0 $V $E $s $t)) ", 其边为"
      (&= $E (setE (tu0 $u_1 $v_1) (tu0 $u_2 $v_2) $..h)) ", 源结点和目标结点为" (&cm $s $t)
      ", 判定是否存在从" $s "到" $t "的路径. 以下的非确定性WHILE程序草案假定输入为" (&cm $s $t)
      ", 并且图" $G "以" $DD "中的一个列表"
      (Lst (Pair $u_1 $v_1) (Pair $u_2 $v_2) $..h (Pair $u_n $v_n)) "给出."
      (CodeB "read S, T, G;
W := S;

while W &ne; T do          (* Repeat until (if ever) T is reached    *)
  Copy := G;
  while Copy do         (* This chooses an edge at random:        *)
     choose
        Copy := tl Copy (* Either omit the first edge of G's copy *)
     or { Edge := hd Copy; Copy := nil };         (* or keep it   *)

  if    W = hd Edge     (* If W = source of chosen edge then      *)
  then  W := tl Edge;   (*   continue from target of chosen edge  *)

write true              (* If it gets here, a path was found      *)")
      "这个直接的非确定性程序就是" (Q "猜测") "一条从" $s "到" $t "的路径.")
   (Sec "22.3" "资源有界的非确定性算法")
   (P "时间和空间的使用也以天使式的方式来解释, 即取所有接受的计算上的最小可能值:")
   ((Definition "22.3.1")
    "给定一个计算" (&= $C (: :p $vdash (&-> $s_1 $s_2 $..h $s_t))) ", 其" (Em "运行时间") "为" $t
    " (即其状态的数目). 计算" $C "的" (Em "空间使用量") "根据定义是"
    (&= (&abs $C) (ap $max (setE (&abs $s_0) (&abs $s_1) $..h (&abs $s_t))))
    ". 程序" :p "在输入" :d "上的" (Em "时间使用量(空间使用量)函数")
    "是任意接受的计算的最短长度 (最小空间):"
    (MB (Tab "right center left"
             (list (app (Time :p) :d) $=
                   (ap $min (setI $t (: :p $vdash (&-> $s_1 $..c $s_t))
                                  (Txt "&nbsp;是在输入" :d "上的一个接受的计算"))))
             (list (app (_ $space :p) :d) $=
                   (ap $min (setI (&abs $C) (&= $C (: :p $vdash (&-> $s_1 $..c $s_t)))
                                  (Txt "&nbsp;是在输入" :d "上的一个接受的计算")))))))
   ((Definition "22.3.2")
    "在下文中, " :L "-程序" :p "可以是非确定性的."
    (MB (Tab "left center left"
             (list (^ $NPTIME :L) $=
                   (setI (app $Acc :p) (Txt (app (Time :p :L) :d) $<= (Txt $|d| "的一个多项式" $p))))
             (list (^ $NPSPACE :L) $=
                   (setI (app $Acc :p) (Txt (app (_^ $space :p :L) :d) $<= (Txt $|d| "的一个多项式" $p))))
             (list (^ $NLOGSPACE :L) $=
                   (setI (app $Acc :p) (Txt (&<= (app (_^ $space :p :L) :d) (: $k $i*sp (Log $|d|)))
                                            ", 对于某个" $k))))))
   (P "以上这些类中的符号N表示非确定性. 注意根据定义, 与之前所定义的确定性计算不同, 如果" :p
      "未能接受一个输入" :d ", 那么它可以进入无限循环 (尽管并不要求其这么做).")
   ((Proposition "22.3.3")
    (&sube (^ $PTIME :L) (^ $NPTIME :L)) ", " (&sube (^ $PSPACE :L) (^ $NPSPACE :L)) ", 并且"
    (&sube (^ $LOGSPACE :L) (^ $NLOGSPACE :L)) ".")
   ((proof)
    "立即可得, 因为每个确定性程序也是非确定性的, "
    "并且其在非确定性度量下使用的时间和空间都不会比在确定性度量下更多.")
   ((Theorem "22.3.4")
    "除了数据编码之外,"
    (Ul (Li (&= (^ $NPTIME :TM) (^ $NPTIME :SRAM) (^ $NPTIME :GOTO)))
        (Li (&= (^ $NPSPACE :TM) (^ $NPSPACE :SRAM) (^ $NPSPACE :GOTO) (^ $NPSPACE :CM)))
        (Li (&= (^ $NLOGSPACE :TM) (^ $NLOGSPACE :CM)))))
   ((proof)
    "之前对于确定性程序所见的构造可以不加修改地应用于非确定性程序.")
   (H3 "练习")
   ((Ex "22.1")
    "证明任何被一个非确定性Turing机器" :p "接受的集合" (&sube $A $01*) "都是递归可枚举的."
    (P "提示: 令" (Em "选择序列") "是一个字符串"
       (&= (Tt "cs") (∈ (: $c_1 $c_2 $..h (_ $c $m)) $01*))
       ". 对于" :p "的计算中的每个时间步骤" $t ", 如果当前要执行的指令是"
       (Code "goto " $ell^ " or " $ell^^) ", 就将" (_ $c $t) "解释为关于取哪条分支的建议: 如果"
       (&= (_ $c $t) $0) ", 那么" :p "应该取分支" $ell^ ", 否则的话取分支" $ell^^ ".")
    (P "考虑函数"
       (MB (&= (appl $f :d (Tt "cs"))
               (Choice0
                (:d (Txt "如果在给定选择序列" (Tt "cs") "时" :p "接受" :d))
                ($bottom (Txt "如果并非如此, 或者" (&< (&abs (Tt "cs")) (app (Time :p) :d)))))))
       "首先, 表明" $f "可由一个普通的确定性Turing机器计算. 然后论证结果可由"
       (ERef "定理" "5.7.2") "得到."))
   (H3 "参考文献")
   (P "关于非确定性空间有界计算的最早工作是Kuroda在1964年完成的 " (Cites 102)
      ", 很快就有了Hartmanis, Lewis和Stearns的后续工作 " (Cites 64 65)
      ". Edmonds从更加实用的观点探索了非确定性算法 " (Cites 42) ".")))
(define ch23a
  (list
   (Ch "23" "对各种问题的复杂度进行分类的一个结构")
   (P "本章引入了一个范围广泛的问题类的序列, 并证明它们是一个层级. "
      "许多熟悉而重要的计算问题都可以在这个层级中精确定位, 因而才有了本章的标题.")
   (P "然而, 目前还不知道以下的包含关系中哪些或者有多少是真包含, 例如是否至少存在一个问题, "
      "其可由非确定性算法在多项式时间内解决, 但不能由任何确定性算法在多项式时间内解决. "
      "{原注: 这就是著名的P = NP?问题.} 我们将要建立的包含关系是:"
      (MB $chain))
   (P (B "此后的计算模型. ") "此后我们提及" $LOGSPACE ", " $PTIME
      "等等时, 不再指明所涉及的计算模型. 在讨论时间界时, 一般会使用" (Em "单带")
      "Turing机器, 因为其简单性, 而" (Q "工作带") "指的就是其仅有的那条纸带. 当牵涉到可能是次线性的空间界时, "
      "模型是" (Em "只读") "Turing机器, 其有一条只读的输入带和一条额外的读写工作带.")
   (P (B "输入格式. ") "Turing机器的输入原则上总是" (&= (&* Σ) $01*)
      "中的字符串. 然而, 有时为了可读性, 将输入表示为某个字母表" (&sup Σ $01)
      "上的字符串会很方便, 例如带有标记或者括号. 任何具有这样的扩展输入带字母表的Turing机器都可由一个仅使用符号"
      (&cm :0 :1) "的Turing机器模拟, 代价是常数倍的减速, 以及空间使用量乘以一个常数.")
   (Sec "23.1" "一些方便的规范化")
   (P "在本章和以下诸章中, 许多构造都从一个接受某集合" (&sube $A $01*) "的Turing机器程序" :p
      "开始, 其可以是确定性的, 也可以是非确定性的. 如果我们可以不失一般性地假定程序" :p
      "已经规范化, 使得对于输入的接受只以某种固定的方式发生, 这些构造在技术上就会变得更加方便. "
      "这种方式没有之前的定义那么一般, 因而在我们的构造中更易处理. 这就是以下命题的内容.")
   ((Proposition "23.1.1")
    "对于任何Turing机器程序" :p ", 存在一个程序" (&= :q (: (_ :I $1) $..h (_ :I $m)))
    "使得对于任何" (∈ :d $01*)
    (Ol (Li :p "有一个接受" :d "的计算当且仅当" :q "有一个计算"
            (MB (&= (app $Readin :d)
                    (&-> (St $0 (sg $0)) $..h (St $m (sg $m)) (St $m (sg $m)) $..h)))
            "其中" (sg $m) "的工作带包含" (: (Uline :1) (Tt "BB") $..h) ".")
        (Li :p "有一个不接受" :d "的计算当且仅当" :q "有一个计算"
            (MB (&= (app $Readin :d)
                    (&-> (St $0 (sg $0)) $..h (St $m-1 (sg $m-1)) (St $m-1 (sg $m-1)) $..h)))
            "其中" (sg $m-1) "的工作带包含" (: (Uline :0) (Tt "BB") $..h) ".")
        (Li "在以上的计算中, " :q "首次到达标号为" $m "或" $m-1 "的格局时, 所使用的空间与" :p
            "在相同输入上所使用的空间相同, 所使用的时间至多比" :p "在相同输入上所使用的时间大一个常数因子.")))
   ((proof)
    "首先, 令" :q "与" :p "相同, 只是在其程序末尾添加一些指令, 用来" (Q "清理")
    "工作带: 除了答案 (" :0 "或" :1 ") 之外, 在所有方格上写上空白, 然后就停在那里. 接着, 给" :q "的末尾添加指令"
    (CodeB "m-1: if 0 goto m-1;
m:   if 1 goto m")
    "于是如果答案为" :0 ", " :q "就在控制点" (Code "m-1") "处无限循环, 否则就在控制点" (Code "m") "处无限循环."
    (P "显然清理代码没有额外的空间开销, 其使用的时间至多为" :p "的工作带的非空白部分的长度, 而这当然以" :p
       "的运行时间为界. 最后的代码只给时间使用量增加了常数大小的量."))
   (Sec "23.2" "程序的状态转移图")
   ((Definition "23.2.1")
    (Em "图的一种具体句法.") " 图" (&= $G $graph) "可以通过列出其顶点, 边, 源, 目标来表示, "
    "即表示为字母表" (&= Σ (setE :0 :1 (Mo "[") (Mo "]") (Mo "(" #:attr* '((stretchy "false"))) (Mo ")" #:attr* '((stretchy "false"))) (Mo ",")))
    "上的以下字符串, 其中每个顶点" (_ :v $i) "由作为二进制数的" $i "表示:"
    (MB (&cm (bra0 (&cm (_ :v $1) $..h (_ :v $r)))
             (bra0 (&cm (tu0 :u (^ :u $prime)) (tu0 :v (^ :v $prime)) $..h (tu0 :w (^ :w $prime))))
             (_ :v $0) (_ :v $end))))
   ((Definition "23.2.2")
    "我们假定给定了一个确定性或非确定性的只读Turing机器程序" :p ", 其有" $m "条指令, 并且像"
    (ERef "命题" "23.1.1") "中那样规范化了; 还有一个输入"
    (&= :d (∈ (: (_ :a $1) (_ :a $2) $..h (_ :a $n)) $01*))
    ". " :p "对于输入" :d "的一个" (Em "格局") "根据定义是一个元组" (&= $C $conf) ", 其中"
    (Ul (Li (&<= $1 $ell $m) "是" :p "中的一个控制点;")
        (Li (&= :W (∈ (: (_ :b $1) (_ :b $2) $..h (_ :b $w)) (&* (setE :0 :1 :B)))) "是" :p "的工作带的内容; 并且")
        (Li (&cm $i $j) "分别是其输入带和工作带上的扫描位置, 于是符号" (_ :a $i) "和" (_ :b $j)
            "被扫描 (如果位于纸带的某一端, 则为空白)."))
    :p "对于输入" :d "的" (Em "状态转移图") $Gpd "是一个有向图" (&= $Gpd $graph)
    ", 具有指定的初始顶点和最终顶点" (&cm $v_0 $v_end) ", 其中"
    (Ol (Li "顶点集" (&= $V (app (_ $V :p) :d)) "等于" :p "的所有格局的集合;")
        (Li "边集" (&= $E (app (_ $E :p) :d)) "等于满足以下条件的所有格局的序对" (tu0 $C $C^)
            " (或者更有提示性地写成" (&-> $C $C^) ") 的集合: 程序" :p "在一个计算步骤中将格局" $C "变为" $C^ ";")
        (Li $Gpd "的初始顶点是" (&= $v_0 (tu0 $1 $0 $0 :B)) ", 故工作带是空的; 并且")
        (Li $Gpd "的最终顶点是" (&= $v_end (tu0 $m $0 $0 :1)) ", 其中" $m "是" :p "中的指令数目.")))
   ((Definition "23.2.3")
    "Turing机器程序" :p "是" $f "-" (Em "有界的") ", 如果对于每个输入" :d
    ", 从对应于" :d "的初始格局可达的每个格局" (&= $C $conf) "都满足"
    (&<= $0 $j (&+ $f|d| $1)) ".")
   (P "一个" $f "-有界的程序" :p "只可能进入有限多个不同的格局. 因为图的顶点集" $V "是格局的" (Em "集合")
      ", 所以对于任何在空间" $f "内运行的程序而言, 其图" (Em "总是有限的") ", 即便" :p "可能有无限长的计算.")
   ((Lemma "23.2.4")
    "设" (&sube $A $01*) "被程序" :p "在空间" $f "内接受, 其中对于所有" $n "有" (&>= $fn (Log $n))
    ". 令" :p "对于输入" :d "的转移图" $Gpd "如上. 那么"
    (Ul (Li (∈ :d $A) "当且仅当" $Gpd "有从" $v_0 "到" $v_end "的路径; 并且")
        (Li $Gpd "的任何顶点都可以在" (BigO $f|d|) "空间内表示.")))
   (P "第一部分是立即的. 至于第二部分, 在任何格局" (&= $C $conf) "中, 我们有" (&<= $0 $i (&+ $n $1)) "和"
      (&<= $0 $j (&+ $fn $1)) ". 因此在二进制记号下, " $i "可以存储在至多"
      (&= (&+ $1 (Log $n)) (BigO $fn)) "个二进制位中, 而" $j "可以存储在至多"
      (&= (app $log (&+ $fn $1)) (BigO $fn)) "个二进制位中. 控制点" $ell "的数目独立于" $n
      ", 并且根据定义有" (&<= (&abs :W) $fn) ".")))
(define ch23b
  (list
   (Sec "23.3" "图搜索的算法")
   (P "以下这个似乎相当特殊的问题将会在建立空间-时间复杂度层级的若干部分时扮演核心角色.")
   (P (B "判定问题GAP") " (图可达性):" (Br)
      (B "输入") ": 一个有向图" (&= $G $graph) ", 以" (ERef "定义" "23.2.1") "的具体句法给出." (Br)
      (B "输出") ": 如果" $G "有一条路径" (&->* $v_0 $v_end) ", 则为" :true ", 否则为" :false ".")
   (P "我们为这个问题呈现不少于四个算法. 前两个是非确定性的, 并且使用对数空间: 一个给出肯定的回答, "
      "另一个给出否定的回答. 其他的是确定性的. 第三个使用线性时间以及线性空间; 最后一个在空间"
      (BigO (Log^2 $n)) "内运行. 对于每个算法, 我们先给出一个非形式化的过程, 然后分析其在Turing机器上的时间或空间使用量.")
   (SSec "23.3.1" "非确定性对数空间中的图可达性")
   ((Theorem "23.3.1")
    "GAP问题在类" (^ $NLOGSPACE :TM) "之中.")
   ((proof)
    "令" (&= $G $graph) "是一个图, 其有指定的起始顶点和结束顶点" (&cm $v_0 $v_end) ", 顶点集为"
    (&= $V (setE $v_1 $..h $v_r)) ". 注意" (&<= $r (app $size $G))
    ". 考虑程序草案 (假定图" $G "作为只读数据给出):"
    (CodeB "w := v" (Sub "0") ";
while w &ne; v" (Sub (I "end")) " do
  choose an arbitrary node x with w &rarr; x &isin; " (I "E") ";
  w := x
write true")
    "这个直接的非确定性程序就是" (Q "猜测") "一条从" $v_0 "到" $v_end
    "的路径. 它在任何时候至多存储两个顶点. 给定" $V "中的" $r "个顶点, 这个算法需要至多"
    (BigO (Log $r)) "个二进制位的存储, 而这至多为" (BigO (Log (app $size $G))) ".")
   (SSec "23.3.2" "非确定性对数空间中的图" (Em "不可达性"))
   (P "令人惊讶的是, 使用非确定性, 这个问题的否定也可以在对数空间内解决.")
   ((Theorem "23.3.2")
    "以下集合在类" (^ $NLOGSPACE :TM) "之中:"
    (MB (&= $coGAP (setI (&= $G $graph) (Txt "图" $G "没有从顶点" $v_0 "到" $v_end "的路径")))))
   ((proof)
    "令" $G "是如上的一个图. 令"
    (MB (&= (_ $n $i) (: (Mo "#" #:attr* '((form "prefix") (lspace "0") (rspace "0")))
                         (setI $u (Goes $v_0 (: $<= $i) $u)))))
    "是从结点" $v_0 "出发可由长度至多为" $i "的路径到达的结点的数目. 我们很快就会表明每个" (_ $n $i)
    "可以如何计算. 不过, 首先我们给出一个非确定性算法, 假定" (_ $n $r-1) "已经预先给出, 它可以回答"
    (Q (Code "Nopath = true")) "当且仅当" (∈ $G $coGAP) ". 考虑" (FigRef "23.1") "的程序草案."
    (P "假定" (_ $n $r-1) "已经正确给出. 对于每个结点" :z ", 这个程序要么可以忽略它, 要么可以"
       (Q "猜测") "存在一条从" (_ :v $0) "到" :z "的路径. 下一步是看这个猜测是否正确, 并在验证的尝试失败时中止. "
       "{原注: 这可由随机游走完成, 恰如" (SecRef "23.3.1") ".} 这种得到验证的猜测的数目" (Code "Count")
       "会被计数. 如果其等于" (_ $n $r-1) ", 那么" (Em "每个") "可达的结点都已经被检查过了.")
    (P "在这种情况下, " (Code "Nopath") "的最终值为" :true "当且仅当不存在从" $v_0 "到" $v_end
       "的路径. 在所有其他情况下, 程序不会终止, 因此只会产生正确的回答.")
    (P "以上的算法使用了若干变量, 每个变量的值要么以常数为界, 要么以" (Log $r)
       "为界, 因此在对数空间内运行 (假定" (_ $n $r-1) "已经预先给出). "
       "{译注: 这里和下文所谓以" (Log $r) "为界, 准确地说是指变量的二进制表示的长度, 变量的值本身以" $r "为界.}")
    ((Fig "23.1" "非确定性的图不可达性算法.")
     (CodeB "Nopath := true;  (* Attempt to scan all and only the nodes   *)
Count := 0;      (* reachable from v" (Sub "0") "                        *)
for z := 1 to r do
   choose        (* Guess whether node z is reachable or not *)
     skip        (* negative guess                           *)
   or            (* positive guess                           *)
     if &exist; path v" (Sub "0") " &rarr;" (Sup "*") " z
     then  Count := Count + 1;    (* One more node reached *)
           if z = v" (Sub (I "end")) " then Nopath := false
     else abort;                   (* e.g. loop infinitely *)
if Count &ne; n" (Sub "r-1") " then abort;
write Nopath"))
    (P "剩下的是要验证" (_ $n $r-1) "可以在对数空间内计算; 这由以下算法完成, 其也是非确定性的. 首先, 注意"
       (&= (_ $n $0) $1) ", 因为从" $v_0 "出发恰有一条长度为" $0 "的路径" (Goes $v_0 $0 $v_0) ".")
    (P "算法的剩余部分基于以下事实: 对于" (&>= $i $1) ", " (Goes $v_0 $i $u) "当且仅当对于某个结点" $w
       ", " (Goes $v_0 $i-1 $w) "并且" (&-> $w $u) "是" $G "的一条边. 对于每个结点" $u
       ", 该算法确定是否存在一条从至少一个满足" (Goes $v_0 $i-1 $w) "的结点" $w "出发的边. 归纳地假定计数"
       (_ $n $i-1) "已知, 这就可以像以上的算法那样完成: 非确定性地选择" (Em "一些") "满足"
       (Goes $v_0 $i-1 $w) "的结点" $w ", 并使用计数" (_ $n $i-1) "来验证" (Em "所有")
       "这样的结点都已经被检查过了. 如果是这样, 那么" (Goes $v_0 $i $u) "当且仅当存在一条边"
       (&-> $w $u) ", 其中" $w "是被检查过的结点之一.")
    (P (FigRef "23.2") "的程序体现了这些想法. 该算法使用了若干变量, 每个变量的值要么以常数为界, 要么以"
       (Log $r) "为界, 因此在对数空间内运行."))
   ((Fig "23.2" "计算" (_ $n $r-1) "的非确定性算法. {译注: 原文的代码中" (Code "Counter") "的初值写作"
         (_ $n $i) ", 应为" (_ $n $i-1) ", 即上一轮循环结束时" (Code "n") "的值; 原文的标题写作" (_ $n $r)
         ", 而循环在" (Code "i = r-1") "时结束, 故算出的是" (_ $n $r-1) ".}")
    (CodeB "n := 1; i := 0;
repeat                            (* Invariant here: n = n" (Sub "i") "  *)
  i := i + 1;
  n := 0;      (* Search for all and only nodes u reachable  *)
  for u := 1 to r do                (* from v" (Sub "0") " in &le;i steps  *)
    Counter := n" (Sub "i-1") ";  (* Find all nodes reachable in &lt;i steps *)
    Foundu := false;
    for w := 1 to r do              (* Examine EVERY node w *)
      choose            (* Guess w unreachable in &lt;i steps  *)
       skip
      or                 (* Guess w reachable in &lt;i steps   *)
       if &exist; path v" (Sub "0") " &rarr;" (Sup "&lt;i") " w
       then Counter := Counter-1; (* w reached in &lt;i steps  *)
            if w &rarr; u then Foundu := true;  (* If reachable *)
       else abort;
    if Counter &ne; 0
       then abort   (* Missed nodes reachable in &lt;i steps   *)
    if Foundu
    then n := n + 1;   (* Another u reachable in &le;i steps   *)
until i = r-1;
  (* End of outermost loop *)
write n"))
   (SSec "23.3.3" "多项式时间中的图可达性")
   ((Lemma "23.3.3")
    "GAP在" $PTIME "之中.")
   (P "证明省略; 它就是" (FigRef "23.3") "的" (Q "深度优先搜索") "算法的正确性. 时间分析, 起初抽象地进行: 初始化"
      (Code "Seenbefore") "的循环花费时间" (BigO (&abs $V)) ". 过程" (Code "Probe") "至多可以递归地调用自身"
      $r "次. 没有边会被探测超过一次, 故" (Code "Probe") "中使用的总时间为"
      (BigO (appl $max (&abs $V) (&abs $E))) ". 结合这些, 算法的总运行时间为"
      (BigO (appl $max (&abs $V) (&abs $E)))
      ". 该算法的Turing机器实现所花费的时间超过线性, 但仍然是一个低次多项式.")
   ((Fig "23.3" "深度优先图搜索.")
    (CodeB "procedure Main: Graph -> Boolean;
begin
  read V, E, v" (Sub "0") ", v" (Sub (I "end")) ";
  forall v in V do Seenbefore[v] := false;
  Probe(v" (Sub "0") ");
  write Seenbefore[v" (Sub (I "end")) "];
end (* Main program *);

procedure Probe(v);  (* Side effect on Seenbefore *)
begin
  if not Seenbefore[v] then {
     Seenbefore[v] := true;
     for every edge v -> v&prime; in E do Probe(v&prime;) }
end"))
   (SSec "23.3.4" (Log^2 $n) "空间中的图可达性")
   ((Lemma "23.3.4")
    "GAP在" (Union $k (app (^ $SPACE :TM) (: $k $i* (^ (@ (Log $n)) $2)))) "之中.")
   ((proof)
    "令" (&= $G $graph) ". 以下算法的正确性基于这样的观察: " (Goes $x $k $y)
    "当且仅当以下三种情况之一成立: " (&= $k $0) "并且" (&= $x $y) "; 或者" (&= $k $1) "并且"
    (∈ (tu0 $x $y) $E) "; 或者" (&> $k $1) "并且对于某个" (∈ $z $V) ", "
    (Goes $x (Ceil (&/ $k $2)) $z) "和" (Goes $z (Floor (&/ $k $2)) $y) "均为真.")
   (P (B "算法. ") "分治搜索.")
   (P "这个算法 (" (FigRef "23.4") ") 使用递归来判定是否存在一条从顶点" $i "到顶点" $j "的长度至多为" $ell
      "的路径. 通过在每次递归调用时将" $ell "除以二, 终止得以保证. 空间界" (Log^2 $r) "应理解为"
      (^ (@ (Log $r)) $2) ".")
   ((Fig "23.4" "分治搜索.")
    (CodeB "procedure Main: Graph -> Boolean;
begin
  read V, E, v" (Sub "0") ", v" (Sub (I "end")) " ;
  r := Number of vertices in V;
  write Path(v" (Sub "0") ", v" (Sub (I "end")) ", r);
end (* Main program *);

procedure Path(i,j," $ell ");
begin      (* Gives true if &exist; path i &rarr;" (Sup "*") " j no longer than " $ell " *)
  if " $ell " = 0 then {return truth of 'is i = j?'};
  if " $ell " = 1 then {return truth of 'is i -> j in E?'};
  for k := 1 to r do {
     " $ell^ " := " $ell " div 2;      (* Integer division *)
     if Path(i, k, " $ell^ ") and Path(k, j, " $ell " - " $ell^ ")
     then return true };
  return false
end"))
   (P (B "空间分析. ") "过程" (Code "Path") "可以递归地调用自身, 深度至多为" (BigO (Log $r)) ", 因为这就是" $r
      "在到达" $1 "之前可以被减半的次数. 因此, 传统实现的" (Q "调用栈") "至多有" (BigO (Log $r))
      "个栈帧, 每个包含" $3 "个介于" $0 "和" $r "之间的数字 (再加上一个常数大小的返回地址). 每个数字可以用"
      (BigO (Log $r)) "个二进制位表示, 因此总的存储需求至多为" (BigO (Log^2 $r))
      "个二进制位. 通过将调用栈存储在纸带上, 在Turing机器上很容易达到这个界.")
   (SSec "23.3.5" "生成状态转移图的时间和空间")
   (P "假定给定了一个工作空间大小的界函数" (func $f $NN $NN) ", 一个有" $m "条指令的" $f "-有界的程序" :p
      ", 以及一个长度为" $n "的输入" :d ". 令" (&= $Gpd $graph) "是" (ERef "定义" "23.2.2") "中的状态转移图.")
   ((Lemma "23.3.5")
    "如果" $f "是空间可构造的, 并且对于所有" $n "有" (&>= $fn (Log $n)) ", 那么对于固定的程序" :p
    ", 存在一个" $c "使得对于所有" :d ", 图" $Gpd "可以在至多" (^ $c $f|d|) "的时间内构造.")
   ((Construction "23.3.6")
    (FigRef "23.5") "的抽象算法将写出" $Gpd ".")
   ((Fig "23.5" "构建状态转移图.")
    (CodeB "read d;
n := length(d); (* Input size *)
z := f(n);      (* Work tape space bound *)
V := {};        (* No vertices initially *)
E := {};        (*  No edges initially *)

for " $ell " := 1 to m+1 do    (* Compute the set of all vertices *)
for i := 0 to n+1 do
for j := 0 to z+1 do
forall strings w &isin; {0,1,B}" (Sup "*") " with |w| &le; z do
     V := V &cup; {(" $ell ",i,j,w)};
write V;

forall c1 &isin; V do forall c2 &isin; V do (* Compute all edges *)
     if c1 &rarr; c2 by program p
     then E := E &cup; {c1 &rarr; c2};
write E;

v" (Sub "0") " := (1,0,0,B); v" (Sub (I "end")) " := (m,0,1,1); (* Initial and final *)

write v" (Sub "0") ", v" (Sub (I "end")) ";"))
   ((proof)
    "首先, 格局具有形式" (&= $C $conf) ". 因为" :p "是" $f "-有界的, 所以其数目至多为"
    (&i* (@ (&+ $m $1)) (@ (&+ $n $2)) (@ (&+ $fn $2)) (^ $3 $fn))
    ". 对于适当的" $g ", 这是" (BigO (^ $g $fn)) ". 因为" $f "是空间可构造的, 所以" (FigRef "23.5")
    "中的步骤" (Code "z := f(n);") "可以在空间" $fn "内执行, 因而对于适当的" $h "可以在时间" (^ $h $fn) "内执行."
    (P "第一组四重嵌套循环所花的时间与格局的数目成正比. 第二组二重嵌套循环所花的时间至多为格局数目的二次方, "
       "这只会增大指数的底数. 测试" (Q (Code "if c1 &rarr; c2")) "可以在时间"
       (BigO (&+ (&abs (Tt "c1")) (&abs (Tt "c2")))) "内完成.")
    (P "在Turing机器上实现这个算法是直接的. 缓慢访问存储在纸带上的数据的唯一效果就是增大了" $c
       "的值. 这就完成了证明."))
   ((Lemma "23.3.7")
    "如果" $f "是空间可构造的, 并且对于所有" $n "有" (&>= $fn (Log $n)) ", 那么对于给定的固定程序" :p
    ", 存在一个" $c "使得对于任何" :d ", 图" $Gpd "可以使用至多" (: $c $i* $f|d|) "的工作空间来构造.")
   ((proof)
    "可以使用" (ERef "构造" "23.3.6") "的一个轻微修改. 一个改变是, " $Gpd
    "的顶点和边不再存储在内存中, 而是在构造出来的同时就写到只写的输出带上. 另一个是要找到避免存储整个" $V "的方法."
    (P "首先, 注意单独一个格局" (&= $C (tu0 $ell $i $j :w)) "所占的空间至多为"
       (MB (BigO (appl $max (app $log (&+ $m $1)) (app $log (&+ $n $1)) (app $log $fn) $fn)))
       "根据假设" (&>= $fn (Log $n)) ", 这具有大小" (BigO $fn) " (回忆一下, " $m
       "是固定的). 第一组嵌套循环需要存储" $ell ", " :i ", " :j "和" :w
       "的值, 它们一起占据一个格局的空间. 算法被修改成一计算出格局就将其写到输出带上, 而不是存储结果.")
    (P "第二组嵌套循环需要同时存储两个格局" (Tt "c1") "和" (Tt "c2") ". 列出" (∈ (Tt "c1") $V)
       "的所有值可以由刚才提及的同样的四重嵌套循环完成, 而" (∈ (Tt "c2") $V)
       "的值可以由另外四重循环生成. 同样, 边一经生成就被写出.")
    (P "刚才所概述的算法的总存储使用量显然是" (BigO $fn) ", 正如所需."))))
(define $f^2 (^ $f $2))
(define $f^2n (^ $fn $2))
(define (sq x) (^ (@ x) $2))
(define ch23c
  (list
   (Sec "23.4" "确定性类和非确定性类之间的一些包含关系")
   (P "我们现在已经完成了以下结果所需的大部分工作, 它强化了" (ERef "定理" "21.5.2") "的结果.")
   ((Theorem "23.4.1")
    "如果" $f "是空间可构造的, 并且对于所有" $n "有" (&>= $fn (Log $n)) ", 那么对于某个常数" $c "有"
    (&sube (app $NSPACE $f) (app $TIME (^ $c $f))) ".")
   ((proof)
    "给定在空间" $f "内运行的" :p ", " (ERef "构造" "23.3.6") "在时间" (BigO (^ $g $fn))
    "内产生其状态转移图" (&= $Gpd $graph) ", 其中" $g "是适当的, 而" (&= $n $|d|) ". 我们已经表明" :p "接受" :d
    "当且仅当" $Gpd "有从" $v_0 "到" $v_end "的路径. 这可以由" (SecRef "23.3")
    "的深度优先图搜索算法在" (^ $g $fn) "的多项式时间内测试, 而这又是" $fn "的指数 (例如"
    (&= (^ (@ (^ $g $fn)) $k) (^ $g (&cdot $k $fn))) ").")
   ((Corollary "23.4.2")
    (&sube $NLOGSPACE $PTIME) ".")
   ((proof)
    (&= (^ $c (: $k $i*sp (Log $n))) (^ $n (: $k $i*sp (Log $c)))) ", 于是"
    (&= (&sube (app $NSPACE (: $k $i*sp (Log $n))) (app $TIME (^ $c (: $k $i*sp (Log $n)))))
        (app $TIME (^ $n (: $k $i*sp (Log $c))))) ".")
   ((Theorem "23.4.3")
    (&sube (app $NSPACE $f) (Union $c (app $SPACE (&cdot $c $f^2)))) ", 只要" $f
    "是空间可构造的, 并且对于所有" $n "有" (&>= $fn (Log $n)) ".")
   ((proof)
    "设" (∈ $A (app $NSPACE $f)) "被程序" :q "接受. 令程序" :p "如" (ERef "命题" "23.1.1") "所述, 并令" $Gpd "是" :p
    "的状态转移图. 如前所观察到的, " (∈ :d $A) "当且仅当" :q "接受" :d ", 故" (∈ :d $A) "当且仅当" $Gpd
    "有从" $v_0 "到" $v_end "的路径. 因此, 只需表明这样一条路径的存在性可以在空间" (BigO $f^2n)
    "内测试, 其中" (&= $n $|d|) ". {译注: 原文此处写作" (@ $f^2n) ", 漏掉了" $O ".}"
    (P "根据" (ERef "引理" "23.3.7") ", 存在一个" $c "使得函数" (&= (app $g :d) $Gpd)
       "可以使用至多" (: $c $i* $f|d|) "的工作空间来构造, 并且图" $Gpd "至多有" (&= $r (^ $c $fn))
       "个结点. 根据" (SecRef "23.3.4") "的结果, 可以在空间" (BigO (sq (Log $r)))
       "内测试这个图是否有从" $v_0 "到" $v_end "的路径. 最终"
       (MB (&= (sq (Log $r)) (sq (app $log (^ $c $fn))) (sq (: $fn $i*sp (Log $c)))
               (: (sq (Log $c)) $i* $f^2n)))
       "因此, 对于从" $v_0 "到" $v_end "的路径的存在性的测试可以在至多" (BigO $f^2n) "的空间内执行."))
   ((Corollary "23.4.4")
    (&= $PSPACE $NPSPACE) ".")
   ((proof)
    "从左到右的包含根据定义是立即的. 相反方向的包含由" (ERef "定理" "23.4.3")
    "得到, 因为任何多项式的平方也是多项式.")
   (Sec "23.5" "一个谜一般的层级")
   ((Theorem "23.5.1")
    $chain ", 并且" (&!= $NLOGSPACE $PSPACE) ".")
   ((proof)
    "这些集合包含是各种复杂度类的定义以及" (ERef "推论" "23.4.2") "和" (ERef "定理" "23.4.3")
    "的直接后果. {译注: 原文将推论23.4.2称为定理.} 此外, " (ERef "定理" "23.4.3") "建立了"
    (MB (&sube $NLOGSPACE (Union (&>= $k $1) (app $SPACE (: $k $i*sp (Log^2 $n))))))
    "对于任何" (&>= $k $1) "我们有"
    (&= (lim $n $inf (&/ (: $k $i*sp (Log^2 $n)) $n)) $0)
    ", 因此根据空间可构造界的层级定理 (" (ERef "定理" "21.7.2") "), 存在这样的问题, 其在" (app $SPACE $n)
    "之中, 但是对于任何" $k "都不在" (app $SPACE (: $k $i*sp (Log^2 $n))) "之中, 因而更加不在" $NLOGSPACE
    "之中. 因为" $n "当然是一个多项式, 所以存在在" $PSPACE "之中但不在" $NLOGSPACE "之中的问题.")
   (P "一个有趣而富有挑战性的事实是, 即便经过了许多年的研究, 我们仍然不知道以上的包含关系中哪些是真包含. "
      "在这几个开放问题之中, 无疑最著名的是" $PTIME "是否等于" $NPTIME ", 其也被称为P=NP?问题.")
   (P "令人沮丧的是, 结果" (: $NLOGSPACE $subne $PSPACE) "意味着在包含关系"
      (MB (&sube $LOGSPACE $NLOGSPACE $PTIME $NPTIME $PSPACE))
      "之中" (Em "至少有一个") "必然是真包含 (事实上, 是最后三个之一, 因为若是这三个都是相等, 就会违背"
      (: $NLOGSPACE $subne $PSPACE) "); 但是我们不知道" (Em "哪些") "是真包含.")
   (P "例如, " $LOGSPACE "和" $NPTIME "之间的计算资源的间隙似乎是巨大的. 一方面, " $NPTIME
      "既允许多项式量的时间, 又允许在此时间内所能消耗的那么多空间, 还允许猜测的能力. 另一方面, " $LOGSPACE
      "只允许确定性的程序, 其四处移动固定数目的指针, 而完全不改变其数据. (这一断言将在" (SecRef "24.1") "中得到证实.)")
   (P "尽管如此, 还没有人能够证明" (&= $LOGSPACE $NPTIME)
      ", 也没有人能够找到一个可在较大的类中解决而可证明在较小的类中不可解决的问题. 存在许多在非常强的意义上可信的候选者, "
      "正如将在之后关于" (Q "完全问题") "的章节里所看到的那样, 但是真包含的问题仍然是开放的.")
   ((Theorem "23.5.2")
    "如果" (∈ $A (app $NSPACE $f)) "并且" (&>= $fn (Log $n)) "是空间可构造的, 那么对于某个" (&> $c $0) "有"
    (∈ (Oline $A) (app $NSPACE (&cdot $c $f))) ", 其中" (Oline $A) "是" $A "的补集.")
   ((proof)
    "设非确定性Turing机器程序" :p "在空间" $f "内接受" $A ". 那么一个任意的输入" :d "在" $A "中当且仅当" :p "对于输入" :d
    "的转移图" $Gpd "中存在一条从" $v_0 "到" $v_end "的路径. 换言之, " (∈ :d $A) "当且仅当" (∈ $Gpd $GAP)
    ". 但这意味着" (∈ :d (Oline $A)) "当且仅当" (∈ $Gpd $coGAP) "."
    (P "根据" (ERef "引理" "23.3.7") ", 存在一个" $c "使得对于所有" :d ", 图" $Gpd "可以使用至多"
       (: $c $i* $f|d|) "的工作空间来构造. 将" $Gpd "的构造与" (ERef "定理" "23.3.2")
       "的算法结合起来, 我们就得到了一个测试" (Oline $A) "的成员资格的非确定性算法.")
    (P "其空间使用量至多为" (Log (app $size $Gpd)) ", 而对于某个" $b "和所有的输入" :d ", " (app $size $Gpd) "至多为"
       (^ $b $f|d|) ". 因此, 该算法使用至多" (&= (Log (^ $b $f|d|)) (BigO $f|d|)) "的空间, 正如所需."))
   (H3 "练习")
   ((Ex "23.1") "估计" (ERef "引理" "23.3.4") "的图搜索算法的运行时间.")
   ((Ex "23.2") "估计" (ERef "定理" "23.3.2") "的状态转移图搜索算法的运行时间.")
   ((Ex "23.3") "仔细证明" (∈ $GAP $NLOGSPACE) ".")
   ((Ex "23.4") "估计" (ERef "定理" "23.3.2") "的用于判定" $coGAP "的成员资格的" $LOGSPACE "算法的运行时间.")
   (H3 "参考文献")
   (P "这里所呈现的" (Q "骨干层级") "是许多研究者的工作的成果. 其中包括: Hartmanis, Lewis和Stearns关于空间有界和时间有界的计算的最初工作 "
      (Cites 64 65) "; Kuroda和Edmonds对于非确定性在理论和实践中所扮演的角色的研究 " (Cites 102 42)
      "; Savitch关于" $LOGSPACE "计算和归约的开创性工作, 以及Meyer, Stockmeyer, Jones和其他人之后的结果 "
      (Cites 157 126 84 75 80) "; 还有Immerman和Szelepcsenyi在1987年对于Kuroda在23年前提出的问题的回答 "
      (Cites 166 71) ".")))
(define ch24a
  (list
   (Ch "24" "用GOTO程序刻画LOGSPACE和PTIME")
   (Sec "24.1" "用无cons的GOTO程序刻画LOGSPACE")
   (P "一个操纵树的程序是" (Em "只读的") ", 如果其从不构造新值, 而只是扫描其输入. "
      "尽管这样的程序的计算能力有限, 但是它们绝非平凡. 例如 (如果配备了只写的输出字符串) " (Q "append")
      "函数是容易编程的, 而算术运算也不难 (见练习). 以下更加精确地定义了这一限制以及另外两种限制:")
   ((Definition "24.1.1")
    "以下的受限语言与之前具有完全相同的语义, 只是它们的程序集合受到了各种方式的限制."
    (Ol (Li "WHro, GOTOro, F+ro此后将分别代表语言WHILE, GOTO, F的只读版本, 意即: 相同的程序和语义, 只是限制程序不能包含"
            :cons ". 不过, F程序可以拥有任意固定数目的变量.")
        (Li "一个" $CMnoinc "程序是没有任何增加计数器的操作的CM程序. 不过, 它可以拥有将一个计数器复制到另一个计数器的指令"
            (Code "Ci := Cj") ".")
        (Li "一个" $CMvalue "程序是这样的CM程序, 如果给定长度为" $n "的输入, 其计算过程中没有计数器的值会超过" $n ".")
        (Li "一个F+程序是" (Em "尾递归的") ", 如果没有函数调用嵌套在另一个操作或者函数调用之中 (不过, 允许嵌套在" :if "表达式的"
            :then "或" :else "分支之中). F+tr此后将代表限制为尾递归程序的F, 而F+rotr此后将代表限制为无" :cons "的尾递归程序的F.")))
   (P "首先是一个容易的结果:")
   ((Proposition "24.1.2")
    (: $WHro $lineq $GOTOro $lineq $F+rotr) ".")
   ((proof)
    (: $WHro $lineq $GOTOro) "由" (ERef "定理" "18.3.3") "的证明立即得到, 因为操作" :cons "在" (ERef "命题" "8.2.1") "和"
    (ERef "命题" "8.2.2") "中没有被使用. " (ExRef "24.1") "的要点就在于证明" (: $GOTOro $lineq $F+rotr) " (直接的).")
   (P "稍微提前一点说, 我们最终将证明, 当应用于来自" $01* "的输入时"
      (Ol (Li "WHro, GOTOro, F+rotr恰好判定" $LOGSPACE "中的问题.")
          (Li "F+ro恰好判定" $PTIME "中的问题 (即便F+ro程序可能运行指数多个步骤!).")))
   (P "只读的尾递归程序恰好就是Wadler的无树变换器 " (Cites 172) " 应用于类型为" (&-> $01* $01)
      "的 (可能是非线性的) 输入程序时所输出的程序. 这是有趣的, 因为无树性的概念是为了" (Q "去森林化")
      "这种程序优化而引入的, 并没有考虑复杂度; 而以上的结果刻画了可以去森林化的程序所能执行的计算.")
   (SSec "24.1.1" "一些核心的模拟引理")
   (P "为了建立以上的第一点, 我们表明以下诸项都定义了相同的可判定问题 (对于GOTOro程序而言, 输入来自" $DD_01 "):"
      (Ul (Li "对于某个" $k ", 在空间" (: $k $i*sp (app $log $|d|)) "内运行的Turing机器程序.")
          (Li "只读的计数器程序, 其中每个计数器的值以" $|d| "为界, 或以" $|d|
              "的一个多项式为界, 甚至是限制为没有计数器可以被增加.")
          (Li "GOTOro程序.")
          (Li "Frotr程序.")))
   (P "证明通过一系列引理进行, 从GOTOro程序一直到" (ERef "推论" "21.3.1") "的计数器长度以对数空间为界的机器.")
   ((Lemma "24.1.3")
    (&sube $A $01*) "可由一个" $CMnoinc "程序判定当且仅当" $A "可由一个GOTOro程序判定.")
   ((Lemma "24.1.4")
    "如果" (&sube $A $01*) "可由一个" $CMvalue "程序判定, 那么" $A "可由一个" $CMnoinc "程序判定.")
   ((Lemma "24.1.5")
    "如果" (&sube $A $01*) "可由一个" $CMlogspace "程序判定, 那么" $A "可由一个" $CMvalue "程序判定.")
   (P "这些引理一起蕴涵以下结果:")
   ((Corollary "24.1.6")
    (&sube $A $01*) "可由一个" $CMlogspace "程序判定当且仅当" $A "可由一个" $CMnoinc "程序判定.")
   ((proof)
    (ERef "推论" "24.1.6") ": " (Q "当") "是立即的, 因为" (&sube $CMnoinc $CMvalue $CMlogspace) ". "
    (Q "仅当") "由" (ERef "引理" "24.1.5") "和" (ERef "引理" "24.1.4") "得到.")
   ((Theorem "24.1.7")
    (&sube $A $01*) "在" (^ $LOGSPACE :TM) "之中当且仅当" $A "可由一个GOTOro程序判定, 当且仅当" $A "可由一个F+rotr程序判定.")
   (P "该定理由" (ERef "推论" "21.3.1") ", " (ERef "推论" "24.1.6") "和" (ERef "命题" "24.1.2") "立即得到.")
   (SSec "24.1.2" "证明模拟引理的构造")
   (P "我们现在必须证明这三个引理. 以下是关于非常受限的计数器机器的一个容易的结果:")
   ((proof)
    (ERef "引理" "24.1.3") ": 我们必须表明任何" $CMnoinc "程序" :p "都等价于某个GOTOro程序, 反之亦然. CM程序的输入是一个字符串"
    (: (_ :a $1) (_ :a $2) $..h (_ :a $n)) ", 对应于GOTOro程序的输入列表"
    (MB (∈ (Lst (_ :a $n) (_ :a (&- $n $1)) $..h (_ :a $k) $..h (_ :a $1)) $DD_01))
    "(使用Lisp的列表记号). 每个" (_ :a $i) "是" :nil "或" (Pair :nil :nil) "."
    (P "设给定了一个" $CMnoinc "程序" :p ". 其计数器" (Tt "Ci") "只能取介于" $0 "和" $n "之间的值. 因此, 任何具有值" $k "的"
       (Tt "Ci") "都可由一个GOTOro程序变量" (Tt "Xi") "表示, 其指向子列表" (Lst (_ :a $k) $..h (_ :a $1))
       " (在" (&= $k $0) "的情况下, 指向输入列表末尾的" :nil ").")
    (P "计数器命令" (Code "Ci := Cj") "显然可由" (Code "Xi := Xj") "模拟. 命令" (Code "Ci := Ci&#8760;1") "可由"
       (Code "Xi := tl Xi") "模拟 (回忆一下, " (&= (app (It "tl") :nil) :nil) "). 命令"
       (Code "if Ci = 0 goto " $ell " else " $ell^) "可由" (Code "if Xi goto " $ell^ " else " $ell)
       "模拟 (测试被反转了, 因为计数器值" $0 "对应于列表的末尾, 其列表值为" (&= :nil :false) "). 命令"
       (Code "if in" (Sub "Ci") " = 0 goto " $ell " else " $ell^) "可由" (Code "if hd Xi goto " $ell^ " else " $ell)
       "模拟 (测试又被反转了, 因为符号" :0 "编码为" (&= :nil :false) ").")
    (P "反过来, 设给定了一个GOTOro程序" :p "和输入列表"
       (∈ (Lst (_ :a $n) (_ :a (&- $n $1)) $..h (_ :a $k) $..h (_ :a $1)) $DD_01)
       ". 我们假定" (&> $n $0) "; 可以添加一个特殊情况以在" (&= $n $0) "时给出正确的回答.")
    (P :p "的变量" :X "只能指向以下三种东西之一: 1) 列表内的一个位置" (Lst (_ :a $i) $..h (_ :a $k) $..h (_ :a $1)) ", 其中"
       (&>= $i $1) "; 或者2) 编码了某个" (&= (_ :a $i) :1) "的" (Pair :nil :nil) "的根; 或者3) 原子" :nil ".")
    (P "因此, 变量" :X "可由两个计数器变量" (Tt "X1") "和" (Tt "X2") "表示. 在情况1) 中, " (Tt "X1") "以" (&>= $i $1)
       "为值. 在情况2) 中, " (Tt "X1") "的值为" $0 ", 而" (Tt "X2") "的值为" $n ". 在情况3) 中, 两个变量的值都为" $0 ".")
    (P "通过枚举GOTOro命令的可能形式, 很容易构造出维持这些表示不变量的计数器代码."))
   ((proof)
    (ERef "引理" "24.1.4") ": 我们必须表明任何" $CMvalue "程序" :p "都等价于某个没有" (Code "C := C+1") "的程序" :q
    ". 根据假设, 所有的计数器都以" $n "为界, 因此我们不需要考虑" (Q "溢出") ". 回忆一下, 计数器" (Tt "C0") "被初始化为输入的长度" $n "."
    (P "我们可以模拟" (Code "C := C+1") " (不用加法!), 方法是使用一个辅助变量" (Code "Tem") "并利用指令" (Code "Tem := C0")
       ", 其将输入长度" $n "赋给" (Code "Tem") ". 令" :C "的初始值为" $i ".")
    (P "以下分两个阶段进行: 首先, 变量" (Code "Tem") "被初始化为" $n ", 然后" :C "和" (Code "Tem") "同步地每次减" $1 ", 直到"
       (&= :C $0) ". 因此, " (Code "Tem") "最终为" (&- $n $i) ", 此时它再次减一, 变为" (&- $n $i $1) ". 对于第二遍, " :C
       "被重置为" $n ", 而" (Code "Tem") "和" :C "再次同步地向下计数, 直到" (&= (Tt "Tem") $0) ". 一旦如此, " :C "就是"
       (&= (&+ $i $1) (&- $n (@ (&- $n $i $1)))) ", 正如所需. 注意如果" (&= :C $n) ", 那么效果是保持" :C "不变."
       (CodeB "Tem := C0;                    (* Tem := n *)
while C &ne; 0 do                (* Tem := n-i and C := 0 *)
   {C := C-1; Tem := Tem-1};
Tem := Tem - 1;               (* Tem := n-i-1 *)
C := C0;                      (* C := n *)
while Tem &ne; 0 do              (* C := i+1 by decreasing Tem to 0 *)
   {C := C - 1; Tem := Tem - 1};")))
   ((proof)
    (ERef "引理" "24.1.5") ": {译注: 原文此处写作推论24.1.5, 应为笔误.} 我们必须表明任何" $CMlogspace "程序" :p "都等价于某个" $CMvalue "程序" :q
    ". 我们分两个阶段来做."
    (P (B "用固定数目的" (: $2 $i* $n) "-有界的计数器来表示一个" (^ $n $2) "-有界的CM计数器. ") "考虑对于自然数序对的传统枚举:"
       (MB (setE (tu0 $0 $0) (tu0 $1 $0) (tu0 $0 $1) (tu0 $2 $0) (tu0 $1 $1) (tu0 $0 $2) (tu0 $3 $0) $..h))
       "正如" (SecRef "A.7") "所描述的那样. {译注: 原文中第二, 三项的次序相反, 最后列出的一项写作" (tu0 $0 $3)
       ", 与下面" $z "的公式以及" (FigRef "24.1") "中的操作不符.} 我们将任何一个值为" $z "的计数器" (Tt "Cz") "用两个值为" (&cm $x $y) "的计数器"
       (Tt "Cx") ", " (Tt "Cy") "来表示, 使得" $z "是序对" (tu0 $x $y) "在这个枚举中的位置. 注意"
       (MB (&= $z
               (&+ (&/ (: (@ (&+ $x $y)) $i* (@ (&+ $x $y $1))) $2) $y)
               (&/ (@ (&+ (^ $x $2) (: $2 $i* $x $i* $y) (^ $y $2) $x (: $3 $i* $y))) $2)))
       "于是" (&<= $0 (&cm (^ $x $2) (^ $y $2)) (: $2 $i* $z)) ". 因此, 如果" (&<= $z (^ $n $2)) ", 那么"
       (&<= (&cm $x $y) (: $2 $i* $n)) ".")
    (P (Tt "Cz") "上的每个CM操作都可由" (Tt "Cx") ", " (Tt "Cy") "上的操作模拟, 如" (FigRef "24.1") "所示. 例如, "
       (Code "Cz:=Cz+1") "牵涉到沿着一条对角线向西北移动一个位置, 除非" (&= $x $0) ", 在那种情况下则移动到下一条对角线的起点.")
    (P "我们之前表明了可以不失一般性地假定测试" (Code "if In" (Sub "C") " = 0 goto " $ell " else " $ell^) "只在" :C "的值" $i
       "满足" (&<= $i $n) "时才会执行. 这更加困难, 因为它牵涉到从" :C "的表示" (Tt "Cx") ", " (Tt "Cy") "重构" $i ". 首先, "
       (Tt "Cx") "和" (Tt "Cy") "被复制到" (Tt "Dx") ", " (Tt "Dy") ", 从而给出了一个我们可以称为" :D "的变量的表示. 通过操纵"
       (Tt "Dx") "和" (Tt "Dy") ", 循环使" :D "不断减少, 直到其到达" $0 "或者已经减少了" $n "次, 与此同时在每次迭代中使变量" :R
       "向上计数" $1 ". 净效果是将" :R "设置为" (&= $i (appl $min $i $n)) ", 然后测试那个输入位置.")
    (P "这将计数器的界从" (^ $n $2) "降低到了" (: $2 $i* $n) "; 以下的技术可以用来将其进一步降低到" $n "."))
   ((Fig "24.1" "用两个" (: $2 $i* $n) "-有界的计数器来模拟一个" (^ $n $2) "-有界的计数器. {译注: 原文表头中的" (Tt "Cx, Cy") "写作"
         (Tt "C1, C2") ", 第三行右侧写作" (Code "if C1 &ne; 0 or C2 &ne; 0 then goto " $ell) ", 第四行的循环条件写作"
         (Code "not(Cz1 = Cz2 = 0)") ", 均与正文不一致, 应为笔误.}")
    (BTable
     (Row (B "在" :C "上的操作") (B "在" (Tt "Cx") ", " (Tt "Cy") "上的模拟"))
     (Row (Code "Cz := Cz+1")
          (Codes "if Cx &ne; 0 then {Cx := Cx-1; Cy := Cy+1}" "else {Cx := Cy+1; Cy := 0}"))
     (Row (Code "Cz := Cz-1")
          (Codes "if Cy &ne; 0 then {Cx := Cx+1; Cy := Cy-1}" "else {Cy := Cx-1; Cx := 0}"))
     (Row (Code "if Cz &ne; 0 goto " $ell)
          (Code "if Cx &ne; 0 or Cy &ne; 0 then goto " $ell))
     (Row (Code "if In" (Sub "C") " &ne; 0 goto " $ell)
          (Codes "R := 0; S := C0; Dx := Cx; Dy := Cy;"
                 "while S &ne; 0 and not(Dx = Dy = 0) do"
                 (Span (Code "{R := R+1; ") (Code "D := D-1") "的代码" (Code "}"))
                 (Code "if In" (Sub "R") " &ne; 0 goto " $ell)))))
   (P "以上的发展支持这样的直觉: " $LOGSPACE "恰是可由只读程序解决的所有问题的类, 这样的程序可以在其输入上四处移动任意固定数目的标记, "
      "但是不能使用任何其他形式的存储. 由GOTO程序给出的刻画尤为优雅, 尽管人们会怀疑, 由于" (Q "回退")
      "以检视已经见过的输入的复杂性, 这样的程序会花费额外的时间.")
   (P (B "用若干" $n "-有界的计数器来表示一个" (: $2 $i* $n) "-有界的CM计数器C. ") "我们用计数器" (Code "Under") "和" (Code "Over") "来表示包含" $x
      "的" :C ", 其中" (Code "Under") "包含" (appl $min $x $n) ", 而" (Code "Over") "在" (&<= $x $n) "时包含" $0
      ", 否则包含" (&- $x $n) ". " :C "上的每个CM操作都可如" (FigRef "24.2") "所示那样模拟. 变量" :N "是计数器" (Tt "C0")
      ", 被初始化为输入长度" $n " (再次假定其为正).")
   ((Fig "24.2" "用" $n "-有界的计数器来模拟一个" (: $2 $i* $n) "-有界的计数器.")
    (BTable
     (Row (B "在" :C "上的操作") (B "模拟"))
     (Row (Code "C := C+1")
          (Codes "if Under = n" "then Over := Over+1 else Under := Under+1"))
     (Row (Code "C := C-1")
          (Codes "if Over = 0" "then Under := Under-1 else Over := Over-1"))
     (Row (Code "if C &ne; 0 goto " $ell)
          (Code "if Over &ne; 0 or Under &ne; 0 then goto " $ell))
     (Row (Code "if In" (Sub "C") " &ne; 0 goto " $ell)
          (Code "if In" (Sub "Under") " &ne; 0 goto " $ell))))
   (SSec "24.1.3" "与函数式程序以及Wadler的无树程序的关系")
   (P "Wadler的" (Q "无树变换器") ", 当应用于一个相当有用的一阶程序的类中的任意程序时, 将会自动产生一个线性时间等价的程序, 其"
      (Em "不构建中间的树结构") " " (Cites 172) ". 这里可以出现" :cons "操作 (还有其他的构造子, 此后忽略); 但是它们唯一的功能是构造输出值, "
      "而不是在程序的一个部分中产生将在另一个部分中被消耗的数据 (函数式世界里" (Q "存储") "的等价物).")
   (P "放宽Wadler的右侧必须是线性的 (不包含对于相同变量的两次引用) 这一要求, 我们就得到了一个与F+rotr相同的语言. "
      "考虑一个只产生常量值作为输出的无树程序. 即便它可能在内部使用" :cons ", 其变换所输出的程序也根本不包含" (Q "cons")
      "操作. 再次放宽右侧的线性要求, 我们就得到了一个与F+rotr本质上相同的语言.")
   ((Theorem "24.1.8")
    "如果没有右侧的线性要求, 那么输入在" $01* "中而输出在" $01 "中的无树程序恰好判定" $LOGSPACE "中的问题.")))
(define $l^ (^ :l $prime))
(define $l^^ (^ :l (Mo "&Prime;")))
(define $t+1 (&+ $t $1))
(define $Instr (Tt "Instr"))
(define $Hd (Tt "Hd"))
(define $Tl (Tt "Tl"))
(define $Exp (Tt "Exp"))
(define $L+rec (^ :L (It "+rec")))
(define $xi (tu0 :f $sigma $bull))
(define $xd (tu0 :f $sigma :d))
(define $sigma^ (^ $sigma $prime))
(define $X1d0 (bra0 (&\|-> (Tt "X1") (@ $d_0))))
(define (When . x*) (apply Txt "如果" (&= (_ $Instr $t) (Tt "l:")) (Mtext "&nbsp;&nbsp;") x*))
(define (Cases . row*) (curl (apply Tab "left left" row*)))
(define (curl x) (: $lc x))
(define ch24b
  (list
   (Sec "24.2" "用无cons的带递归的程序刻画PTIME")
   (P "我们现在证明" $PTIME "等同于可由无" :cons "的带递归的程序解决的问题的集合. 这可与对" $LOGSPACE
      "的内蕴刻画相类比, 其没有提及时间或者存储的界.")
   (SSec "24.2.1" "一个编程语言的递归扩展")
   ((Definition "24.2.1")
    "设" :L "是一个编程语言, 其中每个程序具有形式"
    (CodeB "1:I1 2:I2 ... k:Ik")
    (Em "递归扩展") $L+rec "被定义为, " (Progs $L+rec) "由句法如" (FigRef "24.3") "所示的所有程序构成, 其中每条指令"
    (Code "In") ", " (Code "Jn") "或" (Code "Kn") "可以是:"
    (Ul (Li (Q (Code "call Pr")) ", 其中" (&<= :1 :r :m) "; 或者")
        (Li "任何" :L "-指令 (不受限制, 只是在每个过程" (Tt "Pi") "中, 任何被引用的变量" :X "必须满足"
            (∈ :X (setE (Tt "U1") $..h (Tt "Uu") (Tt "Pi1") (Tt "Pi2") $..h)) ", 即其必须要么是局部的, 要么是全局的)."))
    (P (Em "语义") "正如你所期望的那样, 因此只作简要描述. 一个" (Em "全状态") "是一个序列"
       (tu0 (Tt "l0") (sg $0) (Tt "l1") (sg $1) $..h (Tt "ln") (sg $n) (Tt "exit")) ".")
    (P (Em "存储") ": " (sg $n) "包含全局变量绑定, " (sg $0) "包含最近调用的过程的变量绑定, 而"
       (&cm (sg $1) $..h (sg (&- $n $1))) "包含之前被调用但尚未返回的过程的绑定. 对于变量的获取和赋值只使用"
       (sg $n) "和" (sg $0) "完成.")
    (P (Em "控制") ": " (Tt "l0") "是当前的控制点, " (&cm (Tt "l1") $..h (Tt "ln")) "是返回地址, 而" (Tt "exit") "指明程序终止. "
       (Em "初始状态") "是" (tu0 :1 (bra0 (&\|-> (Tt "U1") (It "input"))) (Tt "exit")) ". 指令"
       (Q (Code "l:call Pi")) "致使" (&cm (Tt "l0") (sg $0)) "被替换为"
       (MB (&cm :1 (sg (It "new")) (&+ (Tt "l0") $1) (sg $0)))
       "这里" :1 "是新过程的初始控制点, 而" (sg (It "new")) "将默认值赋给" (Tt "Pi") "的所有局部变量. 因此, 标号" (Tt "l0+1")
       "扮演了" (Q "返回地址") "的角色 (对于初始的调用则是" (Tt "exit") "). 当一个过程的最后一条指令已经执行之后, 最左边的标号和存储"
       (&cm (Tt "l0") (sg $0)) "被弹出, 控制转移到标号位于栈顶的指令."))
   ((Fig "24.3" "递归程序的句法.")
    (CodeB "globalvariables U1,...,Uu;

procedure P1; localvariables P11,...,P1v;
    1:I1 2:I2 ... i:Ii

procedure P2; localvariables P21,...,P2w;
    1:J1 2:J2 ... j:Jj
   .....
procedure Pm; localvariables Pm1,...,Pmx;
    1:K1 2:K2 ... k:Kk

read U1; 1:call P1; 2: write U1"))
   (SSec "24.2.2" "不用cons来模拟PTIME")
   (P "作为第一步, 我们使用GOTO的利用数组的流程图实现, 如" (SecRef "17.2") "所示. 一个例子出现在" (FigRef "17.5") "中.")
   ((Lemma "24.2.2")
    "给定一个GOTO程序" (&= :p ((&split 4) (: :1 $: (_ :I $1)) (: (Tt "2") $: (_ :I $2)) $..h (: :m $: (_ :I $m))))
    "和一个输入" (∈ :d $DD_01) ". 令"
    (&-> (St (_ $ell $1) (sg $1)) $..h (St (_ $ell $t) (sg $t)) $..h) "是" :p "在" :d "上的 (有限或无限的) 计算, 其中"
    (&= (_ $ell $1) $1) "而" (sg $1) "是对于输入" :d "的初始DAG. 那么对于任何" (&>= $t $0) "和变量" :X ", "
    (FigRef "24.4") "中的方程成立.")
   ((proof)
    "对于" $t "的一个简单归纳, 使用" (FigRef "17.4") "中的定义.")
   ((Fig "24.4" (Tt "Hd") ", " (Tt "Tl") ", " :X "的值之间的一般关系.")
    (MB (Tab #:attr* '((rowspacing "1em")) "right center left"
             (list (_ $Instr $t+1) $=
                   (Cases
                    (list (: $l^ $: (_ :I $l^)) (When (: :goto (Mtext "&nbsp;") $l^)))
                    (list (: $l^ $: (_ :I $l^))
                          (When (split4 (Tt "if X goto") $l^ :else $l^^) ", 且" (&!= (_ :X $t) $0)))
                    (list (: $l^^ $: (_ :I $l^^))
                          (When (split4 (Tt "if X goto") $l^ :else $l^^) ", 且" (&= (_ :X $t) $0)))
                    (list (: (&+ :l $1) $: (_ :I (&+ :l $1))) (Txt "否则"))))
             (list (_ $Hd $t+1) $=
                   (Cases (list (_ :Y $t) (When (Tt "X := cons Y Z")))
                          (list $0 (Txt "否则"))))
             (list (_ $Tl $t+1) $=
                   (Cases (list (_ :Z $t) (When (Tt "X := cons Y Z")))
                          (list $0 (Txt "否则"))))
             (list (_ :X $t+1) $=
                   (Cases (list (_ :Y $t) (When (Tt "X := Y")))
                          (list (_ $Hd (@ (_ :Y $t))) (When (Tt "X := hd Y")))
                          (list (_ $Tl (@ (_ :Y $t))) (When (Tt "X := tl Y")))
                          (list $t+1 (When (Tt "X := cons Y Z")))
                          (list (_ :X $t) (Txt "否则")))))))
   ((Theorem "24.2.3")
    "如果" (&sube $V $DD_01) "可由一个 (递归或非递归的) WHILE程序" :p "在多项式时间内判定, 那么" $V "可由一个" $CMlogrec "程序判定.")
   ((proof)
    "设给定了一个在时间" $fn "内运行的WHILE程序" :p ", 其中" $f "是一个多项式, 以及一个输入" :d ". 各个函数"
    (&cm (_ $Instr $t) (_ $Hd $t) (_ $Tl $t) (_ :X $t)) "都可由相互递归计算, 至少可以往下计算到" (&= $t (&+ $n $3))
    " (即像" (SecRef "17.2.2") "那样构建初始DAG所用的时间). 此外, 对于" (&= $t (&cm $0 $1 $..h (&+ $n $2))) ", "
    (&cm (_ $Hd $t) (_ $Tl $t)) "的值仅由程序的输入" :d "决定, 并且容易计算."
    (P "将" (FigRef "24.4") "中的每个方程看成是单变量" $t "的一个函数的定义. " $t "总是一个介于" $0 "和" (&+ $fn $n $3)
       "之间的整数, 其中" (&= $n $|d|) ".")
    (P "这些调用都会终止, 因为在每个调用中参数" $t "的值都会减小. 现在" $t "以运行时间为界, 而运行时间是" :d "的大小的一个多项式, 因此"
       :p "可由一个递归的计数器机器模拟, 其计数器具有多项式大小的界.")
    (P "因此, 输出变量" :X "的值可以通过" (_ :X (&+ $fn $n $3)) "获得, 例如提供给一个" (Q "打印") "函数."))
   ((Corollary "24.2.4")
    "如果" $A "可在多项式时间内判定, 那么其可由一个F+ro程序判定.")
   ((proof)
    "根据之前在" (SecRef "24.1") "中所见的方法, 该" $CMlogrec "程序可由一个" $|d| "-有界的带递归的计数器机器模拟 (添加递归不要求对构造进行任何改变), "
    "而这又可由一个无" :cons "的F+程序模拟.")
   (P (B "评注. ") "对于这个过程的时间分析揭示出其花费指数时间, 因为值会被重复计算许多次 (例如, " (_ $Instr $t)
      "被一再地重新计算). 因此, 即便解决的是一个多项式时间问题, 求解器也在超多项式时间内运行. 幸运的是, 以下结果给出了逆命题.")
   ((Theorem "24.2.5")
    "如果" (&sube $V $DD_01) "可由一个F+ro程序判定, 那么" $V "可在多项式时间内判定.")
   ((proof)
    "(概要.) 这是通过制表完成的. 设给定了一个F+ro程序" :p "和一个输入" (&= $d_0 (∈ (Lst (_ :a $1) $..h (_ :a $n)) $DD)) "."
    (P "想法是收集一个集合" $MFG " {原注: " $MFG "代表" (Q "最小函数图 (minimal function graph)") ", 如 " (Cites 83)
       " 所述.}, 其由形式为" $xi "或" $xd "的三元组构成, 其中" :f "是" :p "中所定义的一个函数的名字, " $sigma "是" :f
       "的参数的一个元组, 而" (∈ :d $DD) ". 它们的含义如下."
       (Ol (Li (∈ $xi $MFG) ": 出现在程序" :p "中的函数" :f "已经以参数元组" $sigma "被调用. 对于" (app :f $sigma)
               "的值的计算尚未完成.")
           (Li (∈ $xd $MFG) ": 出现在程序" :p "中的函数" :f "已经以参数元组" $sigma "被调用, 并且值" (&= (app :f $sigma) :d)
               "已经被计算出来.")))
    (P "因为" :p "是无" :cons "的, 所以" $sigma "赋给任何变量" :X "的值都必然是指向" $d_0 "的某个部分的指针. 至多有" $n
       "个这样的指针, 于是" $MFG "中至多存在" (&cdot (: $2 $i* $m) (^ $n (&+ $k $1))) "个可能的三元组, 其中" $m "是" :p
       "中所定义的函数的数目.")
    (P "模拟算法:"
       (Ol (Li (&:= $MFG (setE (tu0 (Tt "f1") $X1d0 $bull))) ", 其中" :p "中的第一个函数是" (Tt "f1") ", 其有参数" (Tt "X1") ".")
           (Li "重复步骤3到步骤9, 直到" $MFG "不能再改变.")
           (Li "挑选一个三元组" (∈ $xi $MFG) ", 并找到程序" :p "中的定义" (Code "f(X1,...,Xn) = Exp") ".")
           (Li "尝试在" (Code "X1,...,Xn") "绑定到" $sigma "中的值的情况下对" $Exp "求值.")
           (Li "如果为了对" $Exp "求值需要调用" (Code "g(Exp1,...,Expm)") "的值, 那么尝试对参数" (Code "Exp1,...,Expm")
               "求值以产生一个元组" $sigma^ ".")
           (Li "如果参数求值失败, 那么放弃当前对" $Exp "求值的尝试.")
           (Li "如果参数求值成功, 并且" $MFG "包含一个三元组" (tu0 :g $sigma^ (^ :d $prime)) ", 那么以" (^ :d $prime) "作为调用"
               (Code "g(Exp1,...,Expm)") "的值, 继续对" $Exp "求值.")
           (Li "如果参数求值成功, 但是" $MFG "不包含满足" (∈ (^ :d $prime) $DD) "的三元组" (tu0 :g $sigma^ (^ :d $prime)) ", 那么执行"
               (&:= $MFG (&union $MFG (setE (tu0 :g $sigma^ $bull)))) ", 并放弃当前对" $Exp "求值的尝试.")
           (Li "如果在" (Code "X1,...,Xn") "绑定到" $sigma "中的值的情况下对" $Exp "的求值成功并得到结果值" :d ", 那么将"
               (∈ $xi $MFG) "替换为" (∈ $xd $MFG) ".")
           (Li "如果" (∈ (tu0 (Tt "f1") $X1d0 :d) $MFG) ", 那么" (&= (app (den :p) $d_0) :d) ", 否则"
               (&= (app (den :p) $d_0) $bottom) ".")))
    (P "在模拟程序" :p "时, " $MFG "用于两个目的. 第一个是作为" (Q "谕示") ", 从中获取已经计算过的函数应用的值, 而不是重新计算它们. 第二个是作为"
       (Q "仓库") ", 每当建立了一个新的事实" (&= (app :f $sigma) :d) ", 就将三元组" $xd "放在其中. 如果发生了这种情况, 三元组" $xi
       " (其必然已经在" $MFG "之中) 就被新的" $xd "取代.")
    (P "重复这个过程, 直到" $MFG "不能再增大. 一旦添加了一个三元组" (tu0 (Tt "f1") (bra0 (&\|-> (Tt "X1") $d_0)) :d) ", 那么我们就知道"
       (&= (app (den :p) $d_0) :d) ", 计算就停止了. 可以使整个算法终止, 因为可放入" $MFG "中的可能的三元组的数目是以多项式为界的.")
    (P "有趣的是, 相同的技术在" :p "是非确定性的情况下也适用, 而且如果将函数换成关系, 该方法同样适用."))
   (P (B "进一步的发展. ") "Cook " (Cites 30) " 在" (Q "辅助下推自动机")
      "的框架下证明了类似的结果. 牵涉到高效记忆化的进一步发展导向了这样的结果: 任何2DPDA ("
      (Em "双向确定性下推自动机") ") 都可以在RAM上以线性时间模拟 (" (Cites 27 76 6)
      "). 这又导向了高效的模式匹配算法, 特别是Knuth-Morris-Pratt字符串匹配器" -- "这是一个有趣的例子, 其中对于" (Q "纯理论")
      "的研究导向了一个具有实际意义的算法.")
   (P (B "一个有趣的开放问题. ") "以上的结果可以解释为: 在没有" (Q "cons")
      "的情况下, 函数式程序能够模拟命令式程序; 但是在计算时间上代价惊人, 因为之前计算的结果不能被存储, 而必须重新计算. 本质上, " (Q "堆")
      "可以由" (Q "栈") "取代, 但要付出高昂的时间代价.")
   (P "然而, 我们不知道" (Em "这种代价是否必要") ". 证明其必要 (看来很可能确实如此) 需要证明存在这样的问题, 其可以使用一般的存储在很短的时间内解决, "
      "但是以函数式的方式计算时却需要很长的时间.")
   (P "一个简单但典型的例子是, 对于一个单带无内存的" (Em "双向下推自动机") " " (Cites 30)
      " 解决某个判定问题所需的时间, 建立一个非线性的下界. 一个实例是证明字符串匹配必然花费超线性的时间. 我们猜想这样的结果是可以得到的.")
   (H3 "练习")
   ((Ex "24.1") "证明" (ERef "命题" "24.1.2") "中缺失的部分. (注意需要建立两个包含关系.) {译注: 原文此处写作定理24.1.2.}")
   ((Ex "24.2") "证明从任何GOTOro程序都可以构造出一个等价的WHro程序, 反之亦然. (你可以诉诸之前所见的构造.)")
   ((Ex "24.3") "证明从任何GOTO程序都可以构造出一个等价的Fro程序.")
   ((Ex "24.4") "试着说明如何从任何Fro程序构造出一个等价的GOTOro或WHro程序. 反思你的尝试的结果.")
   ((Ex "24.5") "假定WHro程序允许拥有一个命令" (Q (Code "write X")) ", 其效果是扩展一个只写的输出字符串, 在" :X "的值为" :nil "的情况下添上"
                :0 ", 否则添上" :1 ". 输出字符串起初是空的."
                (P "用" (Oline $x) "表示数字" $x "的二进制表示, 其是一个以逆序写成的二进制位的列表, 即最低有效位在最前面. 编写一个WHro程序, 当给定输入"
                   (Lst (Oline $x) (Oline $y)) "时, 将会写出" (Oline (&+ $x $y)) "."))
   ((Ex "24.6") "假定WHro程序具有如前一个练习中所描述的输出. 编写一个WHro程序, 当给定输入"
                (Lst (_ :a $1) (_ :a $2) $..h (_ :a $n)) "时, 其中每个" (∈ (_ :a $i) $01) ", 将会写出其反转"
                (Lst (_ :a $n) (_ :a (&- $n $1)) $..h (_ :a $1)) ".")
   (H3 "参考文献")
   (P "本章的两个主要结果之前都以其他形式出现过.")
   (P $LOGSPACE "恰由可被多头双向只读Turing机器判定的集合构成, 这早已是一个" (Q "民间定理") ". " (ERef "定理" "24.1.7")
      "的结果蕴涵了这一点, 因为这样一个Turing机器本质上等同于一个" $CMvalue "程序. 我们的结果要稍强一些, 因为" (ERef "定理" "24.1.7")
      "可以读成是在说, 可以限制Turing机器只能将其读头向右移动, 或者将其重置回输入带的起点.")
   (P "超过25年之前, Cook " (Cites 27) " 使用了一个有些不同的框架" (Q "辅助下推自动机") "来刻画" $PTIME ". 本质上这非常接近于我们对于"
      $PTIME "等于可由Fro程序判定的集合的证明, 主要的差别在于, 我们的递归程序有一个隐式的调用栈, 而Cook的非递归自动机则有一个显式的单独的栈. "
      "{译注: 原文此处写作Frotr程序, 应为笔误, 因为尾递归的只读程序刻画的是" $LOGSPACE ".}")
   (P "与这些经典结果相比, 我们的面向程序的版本从编程的观点来看似乎更加自然 (两者都出现在 " (Cites 88)
      " 中, 其总结了本章的结果). 特别地, 就时间和空间之间的关系, 或者函数式语言中" (Q "cons") "的能力而言, 这些结果仍然相当令人感兴趣.")))
(define jcc_p11 (append ch22 ch23a ch23b ch23c ch24a ch24b))
