#lang racket
(provide jcc_p12)
(require "jcc_defs.rkt")
(define (Scr s) (Mi s #:attr* '((mathvariant "script"))))
(define $C:scr (Scr "C"))
(define $D:scr (Scr "D"))
(define $F:scr (Scr "F"))
(define $H:scr (Scr "H"))
(define $P:scr (Scr "P"))
(define $SBP (Scr "SBP"))
(define $REC (Rm "REC"))
(define $RE (Rm "RE"))
(define $NC (Rm "NC"))
(define $Sigma* (^ $Sigma:normal $*))
(define $01* (^ (setE :0 :1) $*))
(define $v_end (_ $v (It "end")))
(define $Fns (It "Fns"))
(define $HALT (It "HALT"))
(define $WFA (It "WFA"))
(define $GAP (Rm "GAP"))
(define $CLIQUE (Rm "CLIQUE"))
(define $SAT (Rm "SAT"))
(define $HORN (Rm "HORN"))
(define $MCV (Rm "MCV"))
(define $GAME (Rm "GAME"))
(define $SbooleComp (Rm "SbooleComp"))
(define $CF!=0 (^ (Rm "CF") (: $!= $empty)))
(define $CF=0 (^ (Rm "CF") $empty))
;reductions
(define (red s) (__ $<= s))
(define $<=rec (red (It "rec")))
(define $<=ptime (red (It "ptime")))
(define $<=logs (red (It "logs")))
(define $<=ltime (red (It "ltime")))
(define $<=Fns (red $Fns))
(define-infix*
  (&<=rec $<=rec)
  (&<=ptime $<=ptime)
  (&<=logs $<=logs)
  (&<=ltime $<=ltime)
  (&<=Fns $<=Fns)
  (&setminus0 (Mo "&setminus;"))
  (&maps (Mo "&map;"))
  (&match (Mo "&vdash;"))
  (&:== (Mo ":&equiv;")))
(define (co A) (&setminus0 $Sigma* A))
(define (&log x) (ap (Mi "log") x))
(define (O x) (app $O x))
(define $pin (app $pi $n))
(define $tt:it (It "true"))
(define $ff:it (It "false"))
(define :Accept (Tt "Accept"))
(define :STEP (Tt "STEP"))
(define :Go (Tt "Go"))
(define (Seq . x*) (apply : (add-between x* $\;)))
(define :I_1 (_ :I $1))
(define :I_m (_ :I $m))
(define :I_i (_ :I $i))
(define :X_i (_ :X $i))
(define :X_j (_ :X $j))
(define :L_l (_ :L $ell))
(define $:I (Oline :I))
(define (TT i a) (_^ :T i a))
(define $v_n (_ $v $n))
(define $T:i (_ :T $i))
(define $T:j (_ :T $j))
(define $X:1 (^ :X $prime))
(define $X:2 (^ :X (Mo "&Prime;")))
(define $P:1 (_ $P $1))
(define $P:2 (_ $P $2))
(define $A1..Ak (&conj $A_1 $A_2 $..h $A_k))
(define $horn (&=> $A1..Ak $A_0))
(define $horn^ (&=> (&conj $A_1 $..h $A_k) $A_0))
(define $BB (tu0 $V $E $v_0 $v_end))
(define $cnf
  (&conj (@ (&disj $A (&neg $B))) (@ (&disj $B $C)) (@ (&disj (&neg $A) (&neg $C)))))
(define (BTable . html*)
  (keyword-apply Table '(#:attr*)
                 '(((border "1") (cellpadding "4")
                    (style "margin: 1em auto; border-collapse: collapse")))
                 html*))
(define fig-25.1
  (let ((vx '((150 . 24) (244 . 88) (198 . 182) (106 . 182) (56 . 88))))
    (define (e i j)
      (define p (list-ref vx (- i 1)))
      (define q (list-ref vx (- j 1)))
      (define d (sqrt (+ (sqr (- (car q) (car p))) (sqr (- (cdr q) (cdr p))))))
      (define ux (/ (- (car q) (car p)) d))
      (define uy (/ (- (cdr q) (cdr p)) d))
      (:seg (+ (car p) (* 14 ux)) (+ (cdr p) (* 14 uy))
            (- (car q) (* 14 ux)) (- (cdr q) (* 14 uy))))
    (apply diagram 300 204
           (append
            (map (lambda (p) (e (car p) (cadr p)))
                 '((1 2) (2 3) (3 4) (4 5) (5 1) (1 4) (2 5)))
            (append*
             (for/list ((p vx) (k (in-naturals 1)))
               (list (:circ (car p) (cdr p) #:r 14)
                     (:math (car p) (cdr p) #:w 24 (Mn (~a k))))))))))
(define matrix-25.1
  (keyword-apply
   Mtable '(#:attr*)
   '(((columnlines "solid none none none none") (rowlines "solid none none none none")))
   (for/list ((row '(("" 1 2 3 4 5) (1 0 1 0 1 1) (2 1 0 1 0 1) (3 0 1 0 1 0)
                                    (4 1 0 1 0 1) (5 1 1 0 1 0)))
              (i (in-naturals)))
     (apply Mtr
            (for/list ((x row) (j (in-naturals)))
              (Mtd (cond ((equal? x "") "")
                         ((or (= i 0) (= j 0)) (Mn (~a x)))
                         (else (Tt (~a x))))))))))
(define fig-25.2
  (let ()
    (define (X x) (* 1.3 (- x 140)))
    (define (Y y) (* 1.3 (- y 54)))
    (define tbl (hash 'nB '(192 70) 'A '(184 129) 'B '(364 70) 'C '(372 129)
                      'nA '(250 221) 'nC '(305 221)))
    (define (e a b)
      (define p (hash-ref tbl a))
      (define q (hash-ref tbl b))
      (:seg (X (car p)) (Y (cadr p)) (X (car q)) (Y (cadr q))))
    (define (box x y x^ y^)
      (:rect (X x) (Y y) (* 1.3 (- x^ x)) (* 1.3 (- y^ y)) #:rx 32))
    (diagram 360 250
             (box 156 60 219 139) (box 336 60 399 139) (box 232 190 323 242)
             (e 'A 'B) (e 'A 'C) (e 'A 'nC)
             (e 'nB 'C) (e 'nB 'nA) (e 'nB 'nC)
             (e 'B 'nA) (e 'B 'nC) (e 'C 'nA)
             (:dot (X 192) (Y 70)) (:dot (X 184) (Y 129)) (:dot (X 364) (Y 70))
             (:dot (X 372) (Y 129)) (:dot (X 250) (Y 221)) (:dot (X 305) (Y 221))
             (:math (X 176) (Y 74) (&neg $B)) (:math (X 175) (Y 119) $A)
             (:math (X 376) (Y 74) $B) (:math (X 381) (Y 119) $C)
             (:math (X 250) (Y 232) (&neg $A)) (:math (X 305) (Y 232) (&neg $C)))))
(define fig-25.3
  (diagram 330 260
           (:rect 80 10 236 236 #:rx 32)
           (:rect 120 52 154 154 #:rx 32)
           (:math 200 26 $H) (:math 98 100 $A) (:math 256 104 $B)
           (:seg 104 92 184 34 #:arrow? #t)
           (:seg 250 94 210 38 #:arrow? #t)
           (:math 34 84 $D:scr) (:seg 46 84 78 84 #:arrow? #t)
           (:math 46 134 $C:scr) (:seg 58 134 118 134 #:arrow? #t)))
(define ch25
  (list
   (PartH "V" "完全问题")
   (Ch "25" "完全性以及一个问题到另一个问题的归约")
   (P "一句老口号: " (Q "如果你不能解决问题, 那么至少还可以给它们分类."))
   (Sec "25.1" "引论")
   (P (ERef "定理" "23.5.1") "中关于"
      (MB (&= (&sube $LOGSPACE $NLOGSPACE $PTIME $NPTIME $PSPACE) $NPSPACE))
      "里的真包含的未解决问题显然相当困难, 因为自20世纪70年代以来, 尽管许多研究者竭尽全力想要解决它们, "
      "它们仍然悬而未决. 这引出了另一种途径: 在判定问题之间定义" (Em "复杂度比较") "关系" $<=
      " (不同的关系将适合于不同的复杂度类).")
   (P "陈述" (&<= $A $B) "可以解释为" (Q "问题" $A "不比问题" $B "更难解决") ", 或者更好的说法是: "
      (Q "给定解决" $B "的好办法, 就能找到解决" $A "的好办法") ". 而且, 我们可以运用这个想法将诸如"
      $NPTIME "这样的问题类分解为" (Em "等价子类") ", 即若" (&<= $A $B) "且" (&<= $B $A) ", 就定义"
      $A "和" $B "具有等价的复杂度.")
   (P "复杂度比较几乎总是通过一个问题到另一个问题的" (Em "归约") "进行的: " (&<= $A $B)
      "意味着可以将一个在给定资源界内解决" $B "的算法高效地变换为一个在类似的资源界内解决" $A "的算法. "
      "{原注: " (SecRef "10") "里已经见过一些例子, 包括" (ERef "定义" "10.1.1")
      ". 在那里, 若干问题通过将停机问题归约到它们而被证明是不可判定的. 直觉上说: 如果认为" $HALT
      "具有无穷的复杂度, 那么证明" (&<= $HALT $B) "就表明" $B "也具有无穷的复杂度.} "
      "两个有趣的事实位于现代复杂度理论的核心, 它们将在后续各章得到证明:"
      (Ol (Li "已经研究过的若干复杂度类" $C:scr "中的每一个都拥有" (Em "完全问题") ". 这样的一个问题 (称其为" $H
              ") 落在类" $C:scr "之中, 并且在如下意义上是其中" (Q "最难的") ": 对于" $C:scr "中的每个问题"
              $A "都有" (&<= $A $H) ". 类" $C:scr "可以有许多最难的问题.")
          (Li "类" $D:scr "的一个完全问题" $H "具有这样的性质: 如果对于" (ERef "定理" "23.5.1") "的层级中的某个更低的类"
              $C:scr "有" (∈ $H $C:scr) ", 那么" (&= $C:scr $D:scr) ", 即这两个类相同. 非形式地说, 层级在这一点上"
              (Em "坍缩") "了.")
          (Li "更有趣的是: 许多" (Em "自然而具有实际动机的") "问题已被证明对于这个或那个复杂度类" $C:scr "是完全的.")))
   (SSec "25.1.1" "归约的形式")
   (P "一个问题到另一个问题的" (Em "归约") "这一想法已被研究多年, 例如在数理逻辑中, 它很早就作为"
      "比较两个不同的不可解问题或不可判定集合的复杂度的工具. 自Emil Post于1944年的开创性工作 " (Cites 143)
      " 以来, 人们设计了许多将一个问题归约到另一个问题的方式.")
   (P "一个归约" (&<= $A $B) " (比如说, 其中" (&sube (&cm $A $B) $DD) ") 可以用好几种方式来定义. 首先, 归约可以是"
      (Em "多一") "的: 通过展示一个全可计算函数" $f "使得对于任意的" (∈ :d $DD) ", " (∈ :d $A) "当且仅当"
      (∈ (app $f :d) $B) ", 来证明" (&<= $A $B) ". 显然, 判定" $B "的成员资格的算法可以用来判定" $A
      "的成员资格. (很快就会给出一个具体的例子.) 一个更强的版本是" (Em "一一") "的, 其中要求" $f "是单射.")
   (P "另一种选择是" (Em "真值表可归约性") ", 此时回答一个问题" (Q (∈ $x $A) "?") "的方式是询问若干问题"
      (Q (&cm (∈ (_ $y $1) $B) $..h (∈ (_ $y $k) $B)) "?")
      ", 然后以某种预先指定的方式组合它们的答案的真值. 还有一个变种是" (Em "Turing可归约性") ", 此时问题"
      (Q (∈ $x $A) "?") "引发一场对话: 一整串关于" $B "的成员资格的问题. 第一个问题仅依赖于" $x
      ". 第二个问题 (如果有的话) 可以既依赖于" $x "也依赖于对第一个问题的回答 (肯定或否定); 如此等等. "
      "对于这样的归约的主要要求在于, 对于每个" $x "和每个答案序列, 这一串问题必须终止.")
   (P "如果研究的是可计算性, 那么唯一本质的要求是归约必须是有效的. 复杂度分类则自然牵涉对于所能询问的问题的复杂度的界, "
      "例如对于用于多一可归约性的函数" $f "的复杂度的界. 比如说, 为了使用多一可归约性研究类" $NPTIME
      ", 自然应该将自己限制于可由确定性算法在关于" (&abs $x) "的多项式时间内计算的问题.")
   (SSec "25.1.2" "三个示例问题")
   (P "附录" (SecRef "A.1") "描述了图以及布尔表达式及其求值. 我们使用术语CNF来代表" (Em "合取范式") ".")
   ((Definition "25.1.1") ""
    (Ol (Li "无向图" $G "中的一个" $k "-团是" $k "个顶点的一个集合, 使得" $G "在该集合中的每对顶点之间都有一条边. "
            (FigRef "25.1") "展示了一个包含两个3-团的图" $G ": 一个具有顶点1, 2, 5, 另一个具有顶点1, 4, 5.")
        (Li "如果一个布尔表达式" $F:scr "没有变量, 则称其是" (Em "封闭") "的. 如果是封闭的, 那么" $F:scr
            "可以根据诸如" (&= (&conj $tt:it $ff:it) $ff:it) "这样熟悉的规则" (Em "求值") ".")
        (Li $F:scr "的一个" (Em "真值赋值") "是一个将变量映射到真值的函数" $theta ", 其使得" (app $theta $F:scr)
            "是一个封闭的布尔表达式. 如果对于某个真值赋值" $theta ", " $F:scr "求值为" $tt:it ", 那么" $F:scr "是"
            (Em "可满足的") ".")
        (Li "根据定义"
            (MB (&= $SAT (setI $F:scr $F:scr (Txt "是一个可满足的布尔CNF表达式"))) ".")))
    "作为可满足性问题的一个例子, CNF表达式" (MB $cnf)
    "被真值赋值" (&= $theta (li0 (&maps $A $ff:it) (&maps $B $ff:it) (&maps $C $tt:it))) "所满足.")
   (P (B "三个组合判定问题. ") "以下是三个典型而有趣的问题, 它们将用于说明若干要点. 特别地, 我们将看到, 在某个非确定性时间或空间类中"
      "所有可解的问题之中, 它们每一个都是完全的, 即最难的问题. 这些问题是:"
      (MB (set-attr*
           (Tab "left"
                (list $GAP $= (setI (tu0 $G $v_0 $v_end)
                                    (Txt "有向图" (&= $G (tu0 $V $E)) "具有一条从顶点" $v_0 "到" $v_end "的路径")))
                (list $CLIQUE $= (setI (tu0 $G $k) (Txt "无向图" $G "具有一个" $k "-团")))
                (list $SAT $= (setI $F:scr $F:scr (Txt "是一个可满足的布尔CNF表达式"))))
           'rowspacing "0.8em")))
   (SSec "25.1.3" "通过归约到仅含布尔变量的程序得到的完全问题")
   (P "在本章和后续各章中, 我们使用一种新颖的方法来证明问题对于各种类的完全性. 设给定了一个判定问题" $H
      ", 我们希望证明它对于复杂度类" $C:scr "是完全的. 最复杂的部分通常是证明" $H "对于" $C:scr "是"
      (Q "难的") ": 也就是使用一个适合于对" $C:scr "中问题进行分类的归约概念" $<= ", 证明对于任意的问题"
      (∈ $A $C:scr) "都有" (&<= $A $H) ". {原注: 证明" (∈ $H $C:scr) "通常要直接得多.}")
   (P "说我们给定了一个任意的问题" (∈ $A $C:scr) ", 通常意味着我们给定了一个" :L "-程序" :p " (对于某种语言" :L
      "), 其在定义问题类" $C:scr "的时间, 空间, 或者其他资源界之内判定" $A "的成员资格. 归约通常以如下方式确立难度: "
      "给定解决" $A "的一个资源有界的程序" (∈ :p (Progs :L)) ", 说明如何构造一个" (Em "归约函数") $f ".")
   (P "这样的一个函数将" $C:scr "中的问题映射到" $C:scr "中的问题, 并且具有这样的性质: 对于任意的输入"
      (∈ :d (Data :L)) ", 问题" (Q :p "接受" :d "吗?") "的答案为" (Q "是") "当且仅当" (∈ (app $f :d) $H)
      ". 我们的方法通常以两个步骤证明问题" $H "对于" $C:scr "是难的:"
      (Ol (Li "将问题" (Q (∈ :d $A) "吗?") "归约到一个牵涉非常简单的程序类" $SBP "的问题, 其中的程序仅含布尔变量.")
          (Li "然后我们进一步将关于" $SBP "中程序的问题归约到牵涉问题" $H "的问题. 典型情况下, " $H
              "是一个简单的数学, 逻辑, 或者组合问题, 其定义完全不提及程序.")))
   ((Fig "25.1" "一个无向图及其关联矩阵.")
    (CTable (Row fig-25.1
                 (Span "关联矩阵:" (MB matrix-25.1)))))
   (Sec "25.2" "问题表示的不变性")
   (P "在比较问题的复杂度之前, 我们必须处理一个疑问: " (Em "问题的呈现方式")
      "会不会显著影响其解法的复杂度? 举一个例子, 数" $n "既可以用二进制记号呈现, 也可以用长得多的一元记号呈现, "
      "例如之前使用的列表形式" (^ :nil $n) ". 另一个例子在于, 一个满足"
      (&= $V (setE (_ $v $1) (_ $v $2) $..h $v_n)) "的有向图或无向图" (&= $G (tu0 $V $E))
      "可以用好几种形式中的任意一种呈现:"
      (Ol (Li "一个" $n "乘" $n "的关联矩阵" $M ", 如果" (∈ (tu0 (_ $v $i) (_ $v $j)) $E) ", 那么"
              (_ $M (&cm $i $j)) "等于1, 否则等于0. " (FigRef "25.1") "包含了一个例子.")
          (Li "对于每个" (∈ $v $V) "的一个邻接表" (tu0 $u (^ $u $prime) (^ $u (Mo "&Prime;")) $..h)
              ", 其包含满足" (∈ (tu0 $v $u) $E) "的所有顶点" $u ". 一个例子是"
              (MB (li0 (&maps $1 (tu0 $2 $4 $5)) (&maps $2 (tu0 $1 $3 $5)) (&maps $3 (tu0 $2 $4))
                       (&maps $4 (tu0 $1 $3 $5)) (&maps $5 (tu0 $1 $2 $4))) "."))
          (Li "以某种顺序列出的所有顶点" (∈ $v $V) "和边" (∈ (tu0 (_ $v $i) (_ $v $j)) $E) "的列表. 例子:"
              (MB (&cm (li0 $1 $2 $3 $4 $5)
                       (li0 (tu0 $1 $2) (tu0 $2 $3) (tu0 $3 $4) (tu0 $4 $5) (tu0 $5 $1) (tu0 $1 $4) (tu0 $2 $5)))
                  ".")
              "或者")
          (Li "在已知图是稀疏的 (即顶点之间的边很少) 情形下, 以一种压缩的格式呈现.")))
   (P "粗略地说, 鉴于我们将复杂度度量为输入长度的函数, 数的一元记号似乎是不自然的, 因为一元记号消耗的空间比二进制记号指数地更多.")
   (P "图的不同表示之间也有差异, 尽管没有那么悬殊. 例如, 关联矩阵必然使用" (^ $n $2) "个比特, 但是稀疏矩阵可以用少得多的空间存储; "
      "而对于稠密图, 即便是看上去经济的邻接表形式也称不上最优, 因为假定顶点的下标以二进制给出, 邻接表可能需要多达"
      (O (: (^ $n $2) (&log $n))) "个比特.")
   (P (B "模去编码的问题等价. ") "人们可以通过" (Q "模去编码") "来考虑问题, 从而绕开许多这样的麻烦. 也就是说, 如果存在可计算函数"
      "将P1问题的实例转换为具有相应解的P2问题的实例, 并且反之亦然, 那么就认为两个问题表示P1和P2是等价的. "
      "理想情况下, 这样的转换函数应该是简单的, 并且可以高效地计算, 于是P1的一个好的解法立即产生P2的一个好的解法, 反之亦然.")
   (P "目前还不知道CLIQUE问题是否属于" $PTIME -- "所有已知的算法在最坏情况下都需要指数时间. 然而稍加思考就会明白, "
      "表示的选择不会影响其地位, 因为可以在多项式时间内在以上表示之间来回转换; "
      "因此, 对于其中一种表示存在多项式时间的CLIQUE算法, 将立即蕴涵对于其他任何一种表示也存在这样的算法.")
   (P "从这种观点来看, 最" (Q "合理") "的问题表示都是等价的, 至少在相差多项式时间可计算的表示变换的意义下是如此. "
      "当转向更低的复杂度类时, 表示的问题变得更加棘手, 对于线性时间计算而言尤其如此.")
   (P "Paige近来关于" (Q "读入问题") "的工作 " (Cites 137) " 表明, 由有限集合通过形成元组, 集合, 关系和多重集而得到的数据, "
      "可以在SRAM上以线性时间放进一种典范且易于操纵的存储形式. {原注: 有时也使用术语" (Q "指针机器")
      ", 但是正如 " (Cites 10) " 所论证的那样, 它是不精确的. 根据大多数定义, 将GOTO程序编译成SRAM代码所得到的程序都是指针程序.} "
      "这保证了许多标准的组合算法独立于问题呈现的确切形式.")
   (Sec "25.3" "用于复杂度比较的归约")
   (P (B "在多项式时间内将SAT归约到CLIQUE. ") "许多表面上相当不同的问题原来是" (Q "骨子里的姐妹")
      ", 意思是每一个都可以高效地归约到另一个. 我们以非形式化的例子证明" (&<=ptime $SAT $CLIQUE)
      ". 这意味着存在一个多项式时间可计算的函数" $f ", 给定任意的CNF布尔表达式" $F:scr ", 其将产生一个序对"
      (&= (app $f $F:scr) (tu0 $G $k)) "使得图" $G "具有一个" $k "-团当且仅当" $F:scr "是一个可满足的表达式.")
   (P "这蕴涵着, 在多项式时间的意义下, CLIQUE至少和SAT一样难以解决: 给定解决CLIQUE的一个多项式时间算法" :p
      ", 可以先计算" (app $f $F:scr) "再对其结果运行" :p ", 从而回答问题" (Q $F:scr "是可满足的吗?") ".")
   ((Construction "25.3.1")
    "给定一个合取范式布尔表达式" (&= $F:scr (&conj $C_1 $..h $C_k)) ", 构造一个图"
    (&= (app $f $F:scr) (tu0 $G $k)) ", 其中图" (&= $G (tu0 $V $E)) "且"
    (Ol (Li (&= $V (Txt $F:scr "中文字的出现的集合")))
        (Li (&= $E (setI (tu0 $a $b) (Txt $a "和" $b "不在" $F:scr "的同一个合取支中, 且谁都不是对方的否定")))))
    "例如, 表达式" (MB $cnf) "将给出" (FigRef "25.2") "中的图" (app $f $F:scr) ". 表达式" $F:scr "被真值赋值"
    (li0 (&maps $A $ff:it) (&maps $B $ff:it) (&maps $C $tt:it)) "所满足, 这对应于3-团"
    (setE (&neg $A) (&neg $B) $C) ". 更一般地说, 如果" $F:scr "有" $n "个合取支, 那么对于每个满足" $F:scr
    "的真值赋值, " (app $f $F:scr) "中都有一个" $n "-团, 并且这些将是" (app $f $F:scr) "中仅有的" $n "-团.")
   ((Fig "25.2" "图" (app $f $cnf) ".") fig-25.2)
   (P "也可以证明" (&<=ptime $CLIQUE $SAT) ", 但是要通过一个不那么直接的构造. 现在我们着手更加形式化地定义这些概念.")
   (SSec "25.3.1" "问题归约的一个一般定义")
   (P "回忆一下, " (Em "问题") "等同于判定一个字符串集合" (&sube $A $Sigma*) "的成员资格, 其中"
      (&= $Sigma:normal (setE :0 :1)) ".")
   ((Definition "25.3.2")
    "令" $<= "是" (&= $Sigma:normal (setE :0 :1)) "上的判定问题之间的一个二元关系. 令"
    (&sube (&cm $C:scr $D:scr) (app $P:scr $Sigma*)) "是两个问题的集合, 满足" (&sube $C:scr $D:scr)
    ". {原注: 例如我们可以有" (&= $C:scr $PTIME) "和" (&= $D:scr $NPTIME) ". 一般来说, " $C:scr "和" $D:scr
    "会是这样的两个类: 我们知道" (&sube $C:scr $D:scr) ", 但不知道包含是不是真的.} 关系" $<= "被称为一个"
    (&cm $C:scr $D:scr) "-" (Em "分类器") ", 如果对于所有的" (&sube (&cm $A $B $C) $Sigma*)
    (MB (Tab #:attr* '((columnspacing "1em 2em")) "right left left"
             (list (Txt "1.") (&<= $A $A) (Txt "归约是自反的"))
             (list (Txt "2.") (Txt (&<= $A $B) "且" (&<= $B $C) "蕴涵" (&<= $A $C)) (Txt "归约是传递的"))
             (list (Txt "3.") (Txt (&<= $A $B) "且" (∈ $B $C:scr) "蕴涵" (∈ $A $C:scr))
                   (Txt $C:scr "在归约下向下封闭"))
             (list (Txt "4.") (Txt (&<= $A $B) "且" (∈ $B $D:scr) "蕴涵" (∈ $A $D:scr))
                   (Txt $D:scr "在归约下向下封闭")))))
   ((Fig "25.3" $D:scr "的一个完全问题" $H ".") fig-25.3)
   ((Definition "25.3.3")
    "给定一个" (&cm $C:scr $D:scr) "-分类器" $<= "和集合" (&sube (&cm $A $B $H) $Sigma*)
    (Ul (Li $A "和" $B "是" $<= "-" (Em "等价") "的, 如果" (&<= $A $B) "且" (&<= $B $A) ".")
        (Li $H "对于" $D:scr "是" $<= "-" (Em "难") "的, 如果对于所有的" (∈ $A $D:scr) "都有" (&<= $A $H) ".")
        (Li $H "对于" $D:scr "是" $<= "-" (Em "完全") "的, 如果" (∈ $H $D:scr) "并且" $H "对于" $D:scr "是"
            $<= "-难的.")))
   (P (FigRef "25.3") "说明了问题" $H "是完全的这一想法: 它位于集合" $D:scr "之中, 并且" $D:scr "或其子集" $C:scr
      "中的每个问题都可归约到" $H ". 以下命题表明了这些想法的用处: 如果一个对于较大的类完全的问题包含于一个较小的类之中 "
      "(在恰当的归约之下), 那么这两个类是相同的.")
   ((Proposition "25.3.4")
    "如果" $<= "是一个" (&cm $C:scr $D:scr) "-分类器, " (&sube $C:scr $D:scr) ", 并且" $H "对于" $D:scr "是"
    $<= "-完全的, 那么" (∈ $H $C:scr) "当且仅当" (&= $C:scr $D:scr) ".")
   ((proof)
    (Q "当") "是平凡的. 对于" (Q "仅当") ", 设" (∈ $H $C:scr) ", 并令" (∈ $A $D:scr) "是任意的. 根据完全性, "
    (&<= $A $H) ", 于是根据分类器的定义, " (∈ $A $C:scr) ". 因此" (&sube $D:scr $C:scr) ", 从而"
    (&= $D:scr $C:scr) ".")
   ((Proposition "25.3.5")
    "如果" $A "对于" $D:scr "是" $<= "-完全的, 并且对于某个" (∈ $B $D:scr) "有" (&<= $A $B) ", 那么" $B "对于"
    $D:scr "也是完全的.")
   ((proof)
    "令" (∈ $D $D:scr) "是任意的. 根据" $A "的完全性, " (&<= $D $A) ". 根据" $<= "的传递性, " (&<= $D $A) "和"
    (&<= $A $B) "蕴涵" (&<= $D $B) ". 因此" $B "是" $D:scr "-难的, 所以" (∈ $B $D:scr) "蕴涵它是" $D:scr "-完全的.")
   (P (B "多一归约. ") "一种常见的分类技巧是通过所谓的多一" (Em "归约函数") ". 一个将" $A "归约到" $B "的函数" $f
      "具有这样的性质: 对于所有的" $x ", " (∈ $x $A) "当且仅当" (∈ (app $f $x) $B) ". 因此, 问题"
      (Q (∈ $x $A) "吗?") "可以通过先计算" (app $f $x) "再询问" (Q (∈ (app $f $x) $B) "吗?")
      "来回答. 只要" $f "计算起来本质上比判定" $A "的成员资格这一问题更简单, 这就给出了一种用回答一个问题来帮助回答另一个问题的方式.")
   ((Definition "25.3.6")
    "给定一个由全函数" (func $f $Sigma* $Sigma*) "构成的类" $Fns ", 定义"
    (MB (Txt (&<=Fns $A $B) "当且仅当"
             (: $exists (∈ $f $Fns)
                (@ $forall (∈ $x $Sigma*) (Mo ".") (Txt (∈ $x $A) "当且仅当" (∈ (app $f $x) $B)))))))
   (P "一般的想法是, " $Fns "是由" (Q "容易") "的" (Em "归约函数")
      "构成的一个类, 可用来通过将一个问题归约到另一个问题而对复杂的问题进行分类. 一个例子是在之前见过的例子里用于将SAT归约到CLIQUE的函数" $f ".")
   ((Lemma "25.3.7")
    $<=Fns "是一个" (&cm $C:scr $D:scr) "-分类器, 只要"
    (Ol (Li "类" $Fns "包含恒等函数" (func (It "id") $Sigma* $Sigma*) ",")
        (Li $Fns "在复合下封闭 (即" (∈ $f $g $Fns) "蕴涵" (∈ (&compose $f $g) $Fns) "),")
        (Li (∈ (func $f $Sigma* $Sigma*) $Fns) "且" (∈ $B $C:scr) "蕴涵"
            (∈ (setI $x (∈ (app $f $x) $B)) $C:scr) ", 并且")
        (Li (∈ (func $f $Sigma* $Sigma*) $Fns) "且" (∈ $B $D:scr) "蕴涵"
            (∈ (setI $x (∈ (app $f $x) $B)) $D:scr) ".")))
   ((proof)
    "条件1蕴涵对于任意的" $A "有" (&<=Fns $A $A) ". 如果借由" $Fns "中的函数" $f "有" (&<=Fns $A $B) ", 并且借由"
    $Fns "中的函数" $g "有" (&<=Fns $B $C) ", 那么根据条件2, 借由" $Fns "中的函数" (&compose $g $f) "有"
    (&<=Fns $A $C) ". 最后, 根据条件3和4, " (&<= $A $B) "和" (∈ $B $C:scr) "蕴涵" (∈ $A $C:scr) ", 而"
    (&<= $A $B) "和" (∈ $B $D:scr) "蕴涵" (∈ $A $D:scr) ".")
   ((Definition "25.3.8")
    "多一分类器的一些特殊情形:"
    (MB (Tab "center center left"
             (list $<=rec (Mo ":")
                   (&= $Fns (cur0 (Txt "全递归函数" (func $f $Sigma* $Sigma*)))))
             (list $<=ptime (Mo ":")
                   (&= $Fns (cur0 (Txt "多项式时间可计算的函数" (func $f $Sigma* $Sigma*)))))
             (list $<=logs (Mo ":")
                   (&= $Fns (cur0 (Txt "对数空间可计算的函数" (func $f $Sigma* $Sigma*))))))))
   ((Theorem "25.3.9")
    "考虑问题类的列表" (&cm $LOGSPACE $NLOGSPACE $PTIME $NPTIME $PSPACE $REC $RE) "."
    (Ol (Li $<=rec "是一个" (&cm $REC $RE) "-分类器.")
        (Li "对于列表中出现在" $PTIME "之后的任意" $D:scr ", " $<=ptime "是一个" (&cm $PTIME $D:scr) "-分类器.")
        (Li "对于列表中出现在" $LOGSPACE "之后的任意" $D:scr ", " $<=logs "是一个" (&cm $LOGSPACE $D:scr)
            "-分类器.")))
   ((proof) "直接验证" (ERef "引理" "25.3.7") "的条件即可.")
   (P "以下定理表明, 只要一个完全问题所在的类在取补集下封闭, 那么该完全问题的补集也是完全的.")
   ((Theorem "25.3.10")
    "设" $D:scr "在取补集下封闭, 即" (∈ $A $D:scr) "蕴涵" (∈ (co $A) $D:scr) ". 如果" $<= "是一个"
    (&cm $C:scr $D:scr) "-分类器, 并且问题" $H "对于" $D:scr "是" $<= "-完全的, 那么" (co $H) "对于" $D:scr "也是"
    $<= "-完全的.")
   ((proof)
    "既然" $H "对于" $D:scr "是" $<= "-完全的, 它就属于" $D:scr ", 这蕴涵" (co $H) "也属于" $D:scr ". 注意到根据" $H
    "的完全性, 我们有" (&<= (@ (co $H)) $H) ". 而且, 对于任意的" (&cm $A $B) ", 立即有" (&<= $A $B) "当且仅当"
    (&<= (@ (co $A)) (@ (co $B))) ". 这蕴涵" (&<= $H (@ (co $H))) "."
    (P "为了证明难度, 考虑任意的问题" (∈ $A $D:scr) ". 那么根据" $H "的难度有" (&<= $A $H) ", 于是根据归约的传递性有"
       (&<= $A (@ (co $H))) ".")
    "因此" (co $H) "对于" $D:scr "是" $<= "-完全的.")
   (SSec "25.3.2" "完全问题的来源")
   (P "我们的各种复杂度类竟然存在完全问题, 这或许令人惊讶. 有趣的是, 之前提到的大多数类 (线性时间除外) 都具有"
      (Em "自然而有趣") "的完全问题. 后续各章将详细讨论其中的几个.")
   (P (B "完全问题的存在性. ") "给定一个类" $D:scr "和一个恰当的问题归约概念" $<= ", 首先要问的问题是" $D:scr
      "是否具有至少一个" $<= "-完全问题, 比如说" $H ". 这在技术上可能是困难的, 因为它牵涉到证明" $D:scr "中的"
      (Em "任意") "问题" $A "都可以归约到" $H ", 即" $H "对于" $D:scr "是" (Q "难的") ". 另一部分, 即证明"
      (∈ $H $D:scr) ", 往往 (尽管并不总是) 相当直接.")
   (P "证明" $H "对于" $D:scr "是" $<= "-难的通常方式是, 从一个任意的Turing机器 (或其他) 程序" :p
      "开始, 它在定义" $D:scr "的资源限制之内判定一个问题" $A ", 然后说明如何对于" :p "的任意输入" :d "构造一个值"
      (app $f :d) "使得" (: (∈ :d $A) $<=> (∈ (app $f :d) $H)) ". 如果" $f "定义了一个" $<=
      "-归约, 那么任务就完成了, 因为已经证明了对于任意的" (∈ $A $D:scr) "有" (&<= $A $H) ".")
   (P "证明这样的问题存在的一种强大而一般的方式是取之前见过的通用程序所接受的集合的变种 (例如, 我们将看到停机问题" $HALT
      "对于递归可枚举集是完全的). 虽然这证明了完全问题的存在性, 但是以这种方式得到的问题往往有些不自然, 也不直观. "
      (SecRef "25.6") "将对于非确定性线性时间给出一个例子.")
   (P (B "证明其他问题是完全的. ") "一旦确立了" $D:scr "的一个" $<= "-完全问题的存在性, 其他问题就可以通过"
      (ERef "命题" "25.3.5") "证明是完全的: 如果" $H "对于" $D:scr "是" $<= "-完全的, 并且" (&<= $H $B) ", 并且"
      (∈ $B $D:scr) ", 那么" $B "对于" $D:scr "也是完全的. 这通常要简单得多, 因为不牵涉对于某个计算模型中任意程序的推理. "
      "自从Cook的开创性工作证明了对于" $NPTIME "而言" $<=ptime "-完全的问题的存在性以来, 这种技巧得到了广泛的使用. "
      "已有数百个问题被证明对于" $NPTIME "和对于" $PTIME "是完全的. 相关的书籍包括 " (Cites 52) " 和 " (Cites 56) ".")
   (P "然而, 要使这种方法有用, 问题" $H "必须选择得当: 陈述简单, 并且" $H "可以容易地归约到许多有趣的问题. 正是出于这个原因, "
      "问题SAT和GAP分别在类" $NPTIME "和" $NLOGSPACE "中扮演了显要的角色. 对于" $PTIME "和" $PSPACE
      ", 我们将看到类似的原型性问题.")
   (P "我们从两个例子开始: 一个由通用构造得到, 另一个由之前使用过的状态转移图得到.")
   (Sec "25.4" "递归归约下" $RE "的完全问题")
   ((Theorem "25.4.1")
    "以下集合对于类" $RE "是" $<=rec "-完全的:"
    (MB (&= $HALT (setI (Pair :p :d) (Txt :p "是一个GOTO程序且" (&!= (app (den :p) :d) $bottom)))) "."))
   ((proof)
    "根据" (ERef "定理" "5.6.1") ", " (∈ $HALT $RE) ". 现在我们需要证明对于任意的" (∈ $A $RE) "有"
    (&<=rec $A $HALT) ". 根据" (ERef "定理" "5.7.2") ", " (∈ $A $RE) "蕴涵存在一个GOTO程序" :p "使得"
    (&= $A (app (It "dom") (den :p))) ". 因此对于任意的" (∈ :d $Sigma*)
    (MB (Txt (∈ :d $A) "当且仅当" (&!= (app (den :p) :d) $bottom) "当且仅当" (∈ (Pair :p :d) $HALT)) ".")
    "于是借由 (显然递归的) 归约函数" (&= (app $f :d) (Pair :p :d)) "有" (&<=rec $A $HALT) ".")
   (P "我们得出结论, " $HALT "是所有递归可枚举问题中一个" (Q "最难的") "问题. 而且, 对于" (SecRef "10")
      "中证明为不可判定的每个问题" $X ", 要么" $X "要么其补集对于" $RE "是" $<=rec "-完全的:")
   ((Theorem "25.4.2")
    "以下集合对于类" $RE "是" $<=rec "-完全的:"
    (Ol (Li (&= (It "HALT-2CM") (setI (Pair :p :d) (Txt :p "是一个2CM程序且" (&!= (app (den :p) :d) $bottom)))) ".")
        (Li "字符串重写问题DERIV.")
        (Li "Post对应问题PCP.")
        (Li (let ((G1 (_ $G $1)) (G2 (_ $G $2)))
              (setI (tu0 G1 G2) (Txt (&cm G1 G2) "是上下文无关文法且"
                                     (&!= (&cap (app $L G1) (app $L G2)) $empty)))) ".")
        (Li (&= (Rm "CFAMB") (setI $G (Txt $G "是一个歧义的上下文无关文法"))) ".")
        (Li (&= (Rm "CFNOTALL") (setI $G (Txt (&!= (app $L $G) (^ $T $*)) ", 其中" $T "是CF文法" $G "的终结符字母表"))) ".")))
   ((proof)
    (SecRef "8") "证明了" (&<=rec $HALT (It "HALT-2CM")) ", 而" (SecRef "10") "对于这个列表中其余的每个集合" $X
    "证明了" (&<=rec $HALT $X) ". 根据" (ERef "定理" "25.4.1") ", 对于任意的" (∈ $A $RE) "有" (&<=rec $A $HALT)
    ", 于是根据" (ERef "定理" "25.3.9") ", " (&<=rec $HALT $X) "蕴涵对于任意的" (∈ $A $RE) "有" (&<=rec $A $X)
    ". 因此以上每个集合" $X "对于" $RE "都是难的."
    (P "而且, 很容易看出以上每个集合" $X "都属于" $RE ", 这就完成了证明."))
   (P "根据Friedberg-Muchnik定理 (证明见 " (Cites 155) "), 存在不可比较的递归可枚举问题, 也就是说, 存在问题" (&cm $A $B)
      "使得" (&<=rec $A $B) "和" (&<=rec $B $A) "都不成立.")
   (Sec "25.5" "对数空间归约下" $NLOGSPACE "的完全问题")
   ((Theorem "25.5.1")
    "以下集合对于类" $NLOGSPACE "是" $<=logs "-完全的:"
    (MB (&= $GAP (setI (&= $G $BB) (Txt "图" $G "具有一条从顶点" $v_0 "到" $v_end "的路径"))) "."))
   ((proof)
    "令" (&= $G $BB) "是一个给定的图, 其具有指定的起始顶点" $v_0 "和终止顶点" $v_end ", 以及顶点集合"
    (&= $V (setE (_ $v $1) $..h (_ $v $r))) ". 注意到对于任何自然的表示有" (&<= $r (app (It "size") $G)) "."
    (P "首先, 根据" (ERef "定理" "23.3.1") "有" (∈ $GAP $NLOGSPACE) ". 现在我们需要证明如果" (∈ $A $NLOGSPACE)
       ", 那么" (&<=logs $A $GAP) ". 令" (&= $A (app (It "Acc") :p)) ", 其中" :p "是一个以对数空间运行的非确定性"
       (Tt "TMro") "-程序.")
    (P (SecRef "23.2") "说明了对于给定的" (Tt "TMro") "-程序" :p "如何从" :d "构造状态转移图"
       (app (_ $G :p) :d) ". 而且, " (ERef "引理" "23.3.7") "的证明表明, " (app (_ $G :p) :d)
       "的顶点和边可以使用至多" (: $k $i* (&log $n)) "的空间列出, 其中" (&= $n (&abs :d)) ". 换言之, 函数"
       (&= (app $f :d) (app (_ $G :p) :d)) "可在对数空间中计算.")
    (P "显然, " (∈ :d $A) "当且仅当" :p "接受" :d ", 而这又当且仅当" (∈ (&= (app $f :d) (app (_ $G :p) :d)) $GAP)
       ". 因此" (&<=logs $A $GAP) ", 所以GAP是" $NLOGSPACE "-难的. 它也属于" $NLOGSPACE ", 所以它对于"
       $NLOGSPACE "是" $<=logs "-完全的."))
   (P "因此GAP是" $NLOGSPACE "中所有问题里一个" (Q "最难的") "问题:")
   ((Corollary "25.5.2") "GAP属于" $LOGSPACE "当且仅当" (&= $LOGSPACE $NLOGSPACE) ".")
   ((Theorem "25.5.3") "正则文法的非空性问题对于" $NLOGSPACE "是" $<=logs "-完全的.")
   ((proof)
    "首先, 它属于" $NLOGSPACE ": 给定正则文法" (&= $G (tu0 $N $T $P $S)) ", 构造一个图, 每当存在产生式"
    (&::= $A (: $x $B)) "时就有一条从" $A "到" $B "的边. 那么" (&!= (app $L $G) $empty) "当且仅当存在一条从" $S
    "到某个" $C "的路径, 其中" (&::= $C $x) "是" $P "中的一个产生式且" (∈ $x (^ $T $*)) ". 在" (SecRef "23.3")
    "中, 我们看到图搜索可由一个非确定性算法在对数空间中完成. 所构造的图的规模不大于文法的规模, 于是这表明正则文法的非空性问题属于"
    $NLOGSPACE "."
    (P "反过来, 既然图可达性问题GAP对于" $NLOGSPACE "是完全的, 根据" (ERef "命题" "25.3.5")
       ", 只需将GAP归约到正则非空性问题即可. 给定图可达性问题的一个实例" (tu0 $G $v_0 $v_end)
       ", 构造一个文法, 其起始符号为" $v_0 ", 对于" $G "的所有边" (&-> $A $B) "都有产生式" (&::= $A $B)
       ", 并且有唯一一个终结产生式" (&::= $v_end (Mi "&epsiv;")) ". 如果" $G "具有一条从" $v_0 "到" $v_end
       "的路径, 那么这个正则文法将生成集合" (setE (Mi "&epsiv;")) ", 而如果没有这样的路径, 则将生成" $empty "."))
   (P "以下推论立即由" (ERef "定理" "25.3.10") "得到.")
   ((Corollary "25.5.4")
    "以下集合对于类" $NLOGSPACE "是" $<=logs "-完全的:"
    (MB (&= (Oline $GAP) (setI (&= $G $BB) (Txt "图" $G "没有从" $v_0 "到" $v_end "的路径"))) "."))
   ((Corollary "25.5.5") "正则文法的空性问题对于" $NLOGSPACE "是" $<=logs "-完全的.")
   (Sec "25.6" $NLINTIME "的一个完全问题")
   (P "现在我们证明, 关于线性时间归约, " $NLINTIME "具有一个" (Q "最难的") "问题. 这个问题是通用程序" :u
      "所接受的集合的一个变种, 而这正是" (SecRef "25.3.2") "提到的完全问题的来源之一.")
   (P (B "一个非确定性通用程序. ") "根据定义, " (∈ $A $NLINTIME) "当且仅当" $A "被一个非确定性程序" :p
      "所接受, 其对于某个" $a "和所有的" (∈ :d $DD) "以" (&cdot $a (&abs :d)) "为界的时间运行.")
   (P "回忆" (SecRef "4") "的通用程序" :u ". 我们通过扩展" (Code "STEP") "宏, 为非确定性程序构造一个通用程序" (Tt "nu")
      ", 具体来说是添加两条规则来解释指令" (Code "choose C1 or C2")
      ", 如下所示. 只需在解释器自身之中使用" (Code "choose") "指令, 就可以简单地实现它们."
      (BTable
       (Row "代码" "计算栈" "值" $=> "代码" "计算栈" "值")
       (Row (Code "(choose C1 C2).Cd") (Code "St") (Code "Vl") $=> (Code "C1.Cd") (Code "St") (Code "Vl"))
       (Row (Code "(choose C1 C2).Cd") (Code "St") (Code "Vl") $=> (Code "C2.Cd") (Code "St") (Code "Vl")))
      "很容易看出" (Tt "nu") "在我们所定义的意义下是高效的, 并且" (Pair :p :d) "被接受当且仅当" :p "接受" :d ".")
   ((Definition "25.6.1")
    (func $f $DD $DD) "是" (Em "线性时间和规模可计算的") ", 如果存在" (&cm $a $b :p) "使得" (&= $f (den :p))
    ", 并且对于所有的" (∈ :d $DD) "有" (&<= (app (Time :p) :d) (&cdot $a (&abs :d))) "和"
    (&<= (&abs (app $f :d)) (&cdot $b (&abs :d))) ".")
   ((Definition "25.6.2")
    "令" (&sube (&cm $L $M) $DD) ". 那么" $L (Em "可归约到") $M " (写作" (&<=ltime $L $M)
    ") 当且仅当存在一个线性时间和规模可计算的函数" $f "使得对于" $DD "中所有的" :d ", " (∈ :d $L) "当且仅当"
    (∈ (app $f :d) $M) "."
    (P "而且, " (&sube $P $DD) "对于" $NLINTIME "是" (Em "完全") "的, 当且仅当" (∈ $P $NLINTIME)
       "并且对于所有的" (∈ $L $NLINTIME) "有" (&<=ltime $L $P) "."))
   ((Lemma "25.6.3") $<=ltime "是一个自反且传递的关系.")
   ((proof)
    "这本质上与" (ERef "引理" "25.3.7") "相同. 恒等函数是线性时间可计算的, 这是显然的. 而且, 任意两个线性时间可计算函数的复合也是线性时间可计算的. "
    "注意到这里需要对于某个" $b "和所有的" (∈ :d $DD) "成立的规模条件" (&<= (&abs (app $f :d)) (&cdot $b (&abs :d)))
    ": 没有规模限制时, 可在线性时间内计算的函数在复合下并不封闭, 因为它们可以构造出规模比其参数指数地更大的值, 例如通过反复执行"
    (Code "X := cons X X") ".")
   ((Lemma "25.6.4") (&<=ltime $L $M) "且" (∈ $M $LINTIME) "蕴涵" (∈ $L $LINTIME) ".")
   ((Corollary "25.6.5")
    "如果" $H "对于" $NLINTIME "是完全的, 那么" (∈ $H $LINTIME) "当且仅当" (&= $NLINTIME $LINTIME) ".")
   ((Theorem "25.6.6")
    $WFA " (无while的接受, while-free acceptance) 对于" $NLINTIME "是完全的, 其中"
    (MB (&= $WFA (setI (Pair :p :d) (Txt :p "是一个无" :while "的" :I "程序, 且" :p "接受" :d))) "."))
   ((proof)
    "为了证明" (∈ $WFA $NLINTIME) ", 将非确定性通用程序" (Tt "nu") "修改如下. 首先, 检查输入" :p "是一个经过编码的无" :while
    "的程序, 然后运行" (Tt "nu") ". 检查可以在关于" (&abs :p) "为线性的时间内完成, 并且无" :while "这一性质蕴涵不论" :d
    "为何都有" (&<=ltime (app (_ $t :p) :d) (&abs :p)) ". 因此, 对于" $DD "中所有的" (&cm :p :d) ", 识别" $WFA
    "所花的时间关于" (&abs (Pair :p :d)) "至多是线性的."
    (P "现在设问题" $A "在时间" (&cdot $a (&abs :d)) "内被" :p "接受. 给定" :d ", 定义" (&= (app $f :d) (Pair :q :d))
       ", 其中" :q "是以下程序, 而" (^ :STEP (&cdot $a (&abs :d))) "代表" (&cdot $a (&abs :d)) "份" (SecRef "4.1.1")
       "的" (Code "STEP") "宏的代码:")
    (CodeB "read X;            (* Input is d                            *)
Cd := cons p nil;  (* Control stack = (p.nil)               *)
Vl := X;           (* The value of X = d                    *)
Stk := nil;        (* Computation stack is initially empty  *)
STEP" (Sup (I "a") "&middot;|d|") ";          (* " (I "a") "&middot;|d| = time bound                    *)
write Vl;          (* Final answer is value of X            *)")
    "显然" $f "是线性时间可计算的. 程序" :q "是无" :while "的, 并且它的工作方式是模拟" :p "在" :d "上运行的" (&cdot $a (&abs :d))
    "步. 这足以产生" :p "的输出, 所以" (∈ :d $A) "当且仅当" (∈ (app $f :d) $WFA) ". {原注: 如果" :p "在少于"
    (&cdot $a (&abs :d)) "步内停止, 这也是可行的, 因为如果" (Code "Cd") "为" :nil ", " (Code "STEP") "宏就不会改变"
    (Code "Vl") ".}")
   (H3 "练习")
   ((Ex "25.1") "证明" (&<=logs $SAT $CLIQUE) ", 即之前描述的归约可以在对数空间中完成.")
   ((Ex "25.2")
    "证明" (&<=logs $GAP (Rm "GAP1")) ", 其中GAP1是所有具有从" $v_0 "到" $v_end "的路径的" (Em "无环")
    "图的集合. 证明GAP1对于类" $NLOGSPACE "也是" $<=logs "-完全的."
    (P "提示: 给定图" (&= $G (tu0 $V $E)) ", 三元组" (tu0 $G $v_0 $v_end) "属于GAP当且仅当" $G "具有一条从" $v_0 "到"
       $v_end "的路径. 这条路径可以取为至多有" $n "个顶点, 其中" (&= $n (&abs $V)) ". {译注: 原文此处写作至多" (&- $n $1)
       "个顶点, 应为笔误; 至多为" (&- $n $1) "的是边的数目.} 说明如何从" $G "构造一个" (Em "无环") "图"
       (&= (^ $G $prime) (tu0 (^ $V $prime) (^ $E $prime))) ", 其具有一条从" (_^ $v $0 $prime) "到"
       (_^ $v (It "end") $prime) "的路径当且仅当" $G "具有一条从" $v_0 "到" $v_end "的路径."))
   ((Ex "25.3")
    "证明" (&<=ptime $CLIQUE (Rm "VERTEXCOVER")) ", 其中VERTEXCOVER是所有这样的三元组" (tu0 $G $S $k) "的集合: "
    $S "是一个包含" $G "的" $k "个结点的子集, 使得" $G "的每条边都以" $S "中的某个结点为端点. 提示: 考虑补图"
    (Oline $G) ", 其具有相同的顶点, 而边恰好是所有" (Em "不是") $G "的边的那些.")
   ((Ex "25.4") "证明" (ERef "定理" "25.3.9") "中的两个部分.")
   (H3 "参考文献")
   (P "从" (SecRef "25") "到" (SecRef "28") "使用的方法, 即将任意的计算归约到仅使用布尔变量的程序的计算, (据我们所知) 最早用于 "
      (Cites 55) ", 并且是Jones和Muchnick的两篇论文 " (Cites 81 82) " 的组织主题.")
   (P "多一归约 (以及其他几种归约) 的概念源于递归函数论. Post于1944年的论文 " (Cites 143) " 非常清晰地解释了它们, "
      "这篇论文也在本质上证明了" $HALT "对于" $RE "是" $<=rec "-完全的.")
   (P "归约在复杂度理论中的使用始于20世纪70年代初在若干地方迸发的一阵活动, 其先驱是Stephen Cook和其学生Walter Savitch的工作. "
      "突破在于Cook于1971年的论文 " (Cites 28) " {译注: 原文此处写作[26], 应为笔误.}, 其中SAT问题首次被证明对于" $NPTIME "是" $<=ptime
      "-完全的. 有趣的是, Levin在1972年独立证明了一个非常相似的结果 " (Cites 106 104)
      ", 但是由于其行文简略且难以获取, 几年间都没有得到认识. Cook和Levin的结果起初并未受到广泛注意, "
      "直到Karp证明了许许多多熟悉的组合问题对于" $NPTIME "也是完全的 " (Cites 95) ", 那时才引起了广泛的兴趣.")
   (P "稍早一些, 在1970年, Savitch已经于 " (Cites 157) " 在本质上证明了GAP问题对于" $NLOGSPACE "是" $<=logs
      "-完全的; 而在1971年, Cook证明了" (Q "路径问题") "对于" $PTIME "是" $<=logs "-完全的 " (Cites 26)
      ". 在1972年, Meyer和Stockmeyer证明了一些有关正则表达式的问题对于" $PSPACE "是完全的 " (Cites 126) ".")
   (P "本书作者1973-77年的论文 " (Cites 84 75 80 79) " 定义了对数空间归约的想法 {原注: 这也由Cook以及Meyer和Stockmeyer在大约相同的时间独立完成.}, "
      "定义了术语" (Q "对于" $NLOGSPACE "完全") "和" (Q "对于" $PTIME "完全") ", 并证明了相当大的一集问题对于"
      $NLOGSPACE "或" $PTIME "是完全的. " (ERef "定理" "25.6.6") "的" $NLINTIME "-完全问题来自 " (Cites 85) ".")
   (P "自20世纪70年代以来, 这个领域已经有了巨大的发展. 对于" $NPTIME "和" $PTIME
      "的完全问题的广泛综述, 可分别见于Garey和Johnson的书以及Greenlaw, Hoover和Ruzzo的书 " (Cites 52 56) ".")))
(define (or* . x*) (apply : (add-between x* (Mo "|" #:attr* '((lspace "0.5em") (rspace "0.5em"))))))
(define (sub-T i) (_ :T i))
(define $-r (&- $r))
(define ch26
  (list
   (Ch "26" $PTIME "的完全问题")
   (P "SAT对于" $NPTIME "是完全的, 这或许是理论计算机科学中最重要的结果. 技术上的突破在于Cook认识到, "
      "关于Turing机器计算的问题可以用命题逻辑的公式, 即布尔表达式来表达.")
   (P "作为一块方便的垫脚石, 我们将首先把关于Turing机器计算的问题归约到关于" (Em "布尔程序")
      "的问题, 然后将关于布尔程序的计算的问题进一步归约到关于命题逻辑的问题. 尽管我们所问的问题类似于停机问题, "
      "因而对于Turing机器而言全都是不可判定的, 但是布尔程序的性质是可判定的, 因为其整个状态空间都可以被计算出来.")
   (P "在本章和接下来的两章里, 我们证明将众所周知的复杂度类与布尔程序的性质联系起来的定理, 然后以它们为基础, "
      "证明若干标准的组合, 逻辑和语言学问题对于各种复杂度类是完全的.")
   ((Definition "26.0.7") "(语言BOOLE及其子语言.)"
    (Ol (Li (Em "布尔程序") "是一个没有输入的程序" (&= :q (: :I_1 $..h :I_m)) ", 其中每条指令" :I "和每个表达式" :E "都具有由以下文法给出的形式:"
            (MB (Tab "left center left"
                     (list :I $::= (or* (&:= :X :E) (Seq :I_1 (_ :I $2)) (split2 :goto $ell)
                                        (split2 :if :E :then :I_1 :else (_ :I $2))))
                     (list :E $::= (let ((E1 (_ :E $1)) (E2 (_ :E $2)))
                                     (or* :X :true :false (&disj E1 E2) (&conj E1 E2) (&neg :E)
                                          (&=> E1 E2) (: E1 $<=> E2))))
                     (list :X $::= (or* (Tt "X0") (Tt "X1") $..h)))))
        (Li "语言SBOOLE (顺序BOOLE) 与之相同, 只是程序不可以包含" (split2 :goto $ell) ".")
        (Li "语言MCIRCUIT (单调BOOLE) 具有" (Em "非常") "受限的指令格式:"
            (MB (Tab "left center left"
                     (list :I $::= (or* (&:= :X :Y) (&:= :X :true) (&:= :X (&disj :Y :Z)) (&:= :X (&conj :Y :Z)))))))
        (Li "布尔程序" :q "是" (Em "单赋值") "的, 如果没有变量出现在两个不同的赋值语句的左边.")))
   (P "我们采取比以前更大的步伐, 省略对于程序的语义和数据表示的形式定义. 非形式地说, 程序的语义正如人们所预期的那样, "
      "其中所有变量在初始存储中都被赋值为" :false ". 既然没有输入, 我们就不使用到目前为止一直使用的形式" (app (den :q) :d)
      ", 而是写" (: (den :q) $darr) "和" (: (den :q) $uarr) "来表明" :q "的计算终止或不终止; 并且假定" (: (den :q) $darr)
      ", 用记号" (den :q) "来表示由" :q "计算的值, 即程序" :q "所执行的最后一次赋值所存储的值 (如果" (: (den :q) $uarr)
      ", 则" (den :q) "无定义).")
   (Sec "26.1" "SBOOLE计算对于" $PTIME "是完全的")
   ((Definition "26.1.1")
    "一个BOOLE程序的" (Em "长度") (&abs :q) "是这样得到的数: 对于" :q "中出现的每个运算符" (Code ":=") ", " (Code ";")
    ", " $..h ", " $<=> "计一, 并且对于变量" (Tt "Xi") "在" :q "中的每次出现加上"
    (&+ $1 (: (Mo "&lceil;" #:attr* '((stretchy "false"))) (ap (Mi "log") (@ (&+ $i $1)))
              (Mo "&rceil;" #:attr* '((stretchy "false"))))) "."
    (P "这与如下假设一致: 变量" (Tt "Xi") "由一个标签 (例如之前使用的" :var ") 连同" :i "的二进制记号的值来表示."))
   ((Lemma "26.1.2") "SBOOLE程序总是终止, 并且可以在关于其长度的多项式时间内执行.")
   ((proof) "立即由稍微扩展" (SecRef "3.4.2") "的算法所得到的简单算法得出.")
   ((Lemma "26.1.3")
    "令Turing机器程序" :p "在长度为" $n "的输入上以多项式时间" $pin "运行. 存在一个对数空间可计算的函数"
    (func $f $01* (cur0 (Txt "SBOOLE程序"))) "使得对于任意的" (∈ :d $01*) ":"
    (MB (Txt :p "接受" :d "当且仅当" (&= (den (app $f :d) :SBOOLE) :true)) "."))
   ((proof)
    "令给定的Turing程序为" (&= :p (: :I_1 $..h :I_m)) ". 根据假设, 对于某个多项式" $pin "和所有的" (∈ :d $01*) "有"
    (&<= (app (Time :p :TM) $d) (app $pi (&abs :d))) "."
    (P "对于固定的" :p ", 我们说明如何从" :d "构造所要的布尔程序" (&= :q (app $f :d)) ". 不失一般性, 我们可以假设" :p "接受" :d
       "当且仅当" :p "在" :d "上的计算终止于程序控制点" (&+ $m $1) ".")
    (P (B "程序" (&= :q (app $f :d)) "的结构. ") (FigRef "26.1") "展示了模拟" :p "在" :d "上的计算的SBOOLE程序" :q
       "的结构. 如果" (&= :d (: (_ :a $1) $..h (_ :a $n))) ", 那么程序" (&= :q (app $f :d)) "总共具有"
       (&+ (: $6 $i* $pin) $m $5) "个布尔变量, 分组如下.")
    (BTable
     (Tr (Td (B "名称")) (Td (B "意图中的解释: " :true "当且仅当")) (Td (B "下标范围")))
     (Row :L_l (Span :p "的指令" $ell "即将被模拟") (&<= $1 $ell (&+ $m $1)))
     (Row (TT $i $a) (Span "TM的方格" $i "包含符号" (∈ $a (setE :B :0 :1))) (&<= (&- $pin) $i $pin))
     (Row :Accept (Span "TM已经接受了输入" :d) ""))
    (P "每条Turing机器指令" :I "都由一个使用这些布尔变量的SBOOLE指令序列" $:I "来模拟, 详见" (FigRef "26.2")
       ". 模拟的安排使得在任何时刻" $t ", 当前的Turing机器指令" $ell "都由" (&= :L_l :true) "和对于"
       (&cm (&!= $k $ell) (&<= $1 $k (&+ $m $1))) "的" (&= (_ :L $k) :false)
       "来描述. Turing机器被扫描的方格由下标0描述, 于是如果 (例如) 符号" :B "位于扫描位置, 那么布尔程序的变量满足"
       (&= (TT $0 :B) :true) "和" (&= (TT $0 :0) (TT $0 :1) :false)
       ". 扫描位置右边的方格类似地由下标1标识, 而左边的方格由下标" $-1 "标识.")
    ((Fig "26.1" "由布尔程序" (&= :q (app $f :d)) "进行的Turing模拟, 其中" (&= :d (: (_ :a $1) $..h (_ :a $n))) ".")
     (MB (Tab #:attr* '((columnspacing "2em")) "left left"
              (list (Seq (&:== (sub-T $1) (_ :a $1)) $..h (: (&:== (sub-T $n) (_ :a $n)) $\;))
                    (Txt "输入" (&= :d (: (_ :a $1) $..h (_ :a $n))) "在方格" (&cm $1 $2 $..h $n) "上;"))
              (list (Seq (&:== (sub-T (&+ $n $1)) :B) $..h (: (&:== (sub-T $pin) :B) $\;))
                    (Txt "右边是空白; 并且"))
              (list (Seq (&:== (sub-T $0) :B) (&:== (sub-T $-1) :B) $..h (: (&:== (sub-T (&- $pin)) :B) $\;))
                    (Txt "左边是空白."))
              (list (Seq (&:= (_ :L $1) :true) (: (&:= :Accept :false) $\;))
                    (Txt "从" :I_1 "开始;&nbsp;" :p "尚未接受" :d "."))
              (list (^ (: :STEP $\;) $pin) (Txt "对" :p "运行" $pin "步."))
              (list (: (&:= :Accept :Accept) $\;)
                    (Txt (&= :Accept :true) "当且仅当" :p "最终接受了" :d ".")))))
    (P "为了管理这些成簇的布尔变量, 我们使用一些缩写:"
       (MB (Tab "left center left"
                (list (: (&:== $T:i :a) $\;) (Txt "代表")
                      (Seq (&:= (TT $i :0) :false) (&:= (TT $i :1) :false) (&:= (TT $i :B) :false)
                           (: (&:= (TT $i :a) :true) $\;)))
                (list (: (&:== $T:i $T:j) $\;) (Txt "代表")
                      (Seq (&:= (TT $i :0) (TT $j :0)) (&:= (TT $i :1) (TT $j :1))
                           (: (&:= (TT $i :B) (TT $j :B)) $\;)))
                (list (: (app (Tt "RIGHT") $r) $\;) (Txt "代表")
                      (Seq (&:== (sub-T $-r) (sub-T (&+ $-r $1))) $..h
                           (&:== (sub-T $-1) (sub-T $0)) (: (&:== (sub-T $0) (sub-T $1)) $\;)))
                (list "" "" (Seq $..h (&:== (sub-T (&- $r $1)) (sub-T $r)) (: (&:== (sub-T $r) :B) $\;)))
                (list (: (app (Tt "LEFT") $r) $\;) (Txt "代表")
                      (Seq (&:== (sub-T $r) (sub-T (&- $r $1))) $..h
                           (&:== (sub-T $1) (sub-T $0)) (: (&:== (sub-T $0) (sub-T $-1)) $\;)))
                (list "" "" (Seq $..h (&:== (sub-T (&+ $-r $1)) (sub-T $-r)) (: (&:== (sub-T $-r) :B) $\;))))))
    (let ((next (list (&:= :L_l :false) (: (&:= (_ :L (&+ $ell $1)) :true) $\;))))
      ((Fig "26.2" "由布尔指令模拟的Turing指令.")
       (BTable
        (Tr (Td (B "Turing指令: " (_ :I $ell))) (Td (B "布尔序列" (_ $:I $ell))))
        (Row (Code "right") (apply Seq (app (Tt "RIGHT") $pin) next))
        (Row (Code "left") (apply Seq (app (Tt "LEFT") $pin) next))
        (Row (Code "write a") (apply Seq (&:== (sub-T $0) :a) next))
        (Row (Code "if a goto " $ell^ " else " $ell^^)
             (Seq (&:= :L_l :false) (&:= (_ :L $ell^) (TT $0 :a))
                  (: (&:= (_ :L $ell^^) (&neg (TT $0 :a))) $\;))))))
    (FigRef "26.1") "包含" $pin "份SBOOLE代码" (Code "STEP") ", 其模拟" :p "在" :d "上的计算的单独一步. 其形式为:"
    (MB (&= :STEP
            (: $lc (Tab "left"
                        (list (split2 :if (_ :L $1) :then (_ $:I $1) :else))
                        (list (split2 :if (_ :L $2) :then (_ $:I $2) $..h))
                        (list (split2 :if (_ :L $m) :then (_ $:I $m) :else (&:= :Accept :true))))))))
   ((Lemma "26.1.4")
    "考虑布尔程序" :q "在恰好第" $t "次执行" (Code "STEP") "中的指令之后的状态, 其中" (&<= $0 $t $pin) ". 那么" :L_l
    "将恰对于一个" $ell "为" :true ", 并且对于每个满足" (&<= (&- $pin) $i $pin) "的" $i ", 布尔变量" (TT $i :a)
    "将恰对于一个" :a "为" :true ".")
   ((proof)
    "回忆一下, 任何未初始化的变量都具有起始值" :false ". 根据" :q "的构造方式, 该结果对于" (&= $t $0) "是显然的. 而且, 检查"
    (FigRef "26.2") "中的各个情形就会发现, 这些性质在从" $t "到" (&+ $t $1) "时得到保持.")
   ((Lemma "26.1.5") "(模拟的正确性) 令"
    (&match :p (&-> (tu0 (_ $ell $1) (_ $sigma $1)) $..h (tu0 (_ $ell $r) (_ $sigma $r))))
    "是TM程序" :p "在输入" :d "上的计算. 对于任意的" (&<= $0 $t $r) ", 令" (&= $sigma_t (: :L (Uline :S) :R)) ", 其中"
    (&= (: (_ :b $0) (_ :b $1) $..h (_ :b $r)) (: :S :R)) "且" (&= (: (_ :b $-r) $..h (_ :b $-1)) :L)
    ". 那么SBOOLE程序" :q "在第" $t "次迭代执行" (Code "STEP") "之后, 将处于这样的状态: " (&= (_ :L (_ $ell $t)) :true)
    ", 并且对于任意满足" (&<= $-r $i $r) "的" $i "有" (&= (TT $i (_ :b $i)) :true)
    ". {译注: 最后一个变量的下标原文写作" $t ", 应为笔误.}")
   ((Corollary "26.1.6") "在执行结束时, " :q "将把" :true "赋值给" :Accept "当且仅当" :p "接受" :d ".")
   ((Lemma "26.1.7") (&= :q (app $f :d)) "可以从" :d "在空间" (O (&log (&abs :d))) "中构造出来.")
   ((proof)
    :q "的构造从生成" $T:i ", " (_ :L $1) "和" :Accept "的初始化代码开始, 这由一个遍历"
    (&= $i (&cm (&- $pin) $..h $pin)) "的循环完成. " (Code "STEP") "的一次出现的代码具有" (O $pin)
    "条SBOOLE指令, 而对于" (&= $ell (&cm $1 $..h $m)) ", 每条Turing机器指令的代码" (_ $:I $ell) "可以在时间"
    (O (: $pin (&log $n))) "内生成. " (Code "STEP") "代码被复制" $pin "次, 之后是生成" (Code "Accept:=Accept")
    ". 这几个循环全都牵涉位于" (&- $pin) "和" $pin "之间的下标" (&cm $i $t) ", 因而可以存储在空间" (O (&log $n)) "之中.")
   (P (ERef "引理" "26.1.2") "蕴涵SbooleComp属于" $PTIME ". 根据这一结果和刚刚证明的难度性质, 我们已经证明了以下定理:")
   ((Theorem "26.1.8")
    "以下集合对于" $PTIME "是" $<=logs "-完全的 {原注: SbooleComp代表" (Q "顺序布尔程序计算 (sequential boolean program computation)") "问题.}:"
    (MB (&= $SbooleComp (setI :p (Txt :p "是一个最后一次赋值产生" :true "的SBOOLE程序"))) "."))
   (Sec "26.2" "单调电路值问题")
   (P "BOOLE的子集MCIRCUIT中的程序如此简单, 以至于它们可以被视为电路. 现在我们证明, 它们也产生了一个对于" $PTIME "完全的判定问题.")
   (P "关键在于证明SBOOLE程序可以通过消除" :if "和" $neg "而进一步归约. 以下引理证明了这一点, 外加另一个我们稍后 (在"
      (ERef "定理" "26.3.3") "中) 将会用到的结果: 没有变量在两个不同的命令中被赋值.")
   ((Lemma "26.2.1")
    "存在一个对数空间可计算的翻译, 将任意的SBOOLE程序" :p "翻译为另一个程序" :q "使得" (&= (den :p) (den :q))
    ", 并且" :q "具有以下每条性质:"
    (Ol (Li :q "中赋值的右边全都具有形式" :X ", " :true ", " (&conj :X :Y) ", " (&disj :X :Y) "或者" (&neg :X) ", 其中"
            (&cm :X :Y) "是变量; 并且" :if "指令只测试变量.")
        (Li "性质1, 外加: " :q "没有" :if "指令, 所以它就只是一个赋值的序列.")
        (Li "性质1和2, 外加: " :q "中没有任何赋值的右边包含" $neg ".")
        (Li "性质1, 2和3, 外加: " :q "具有单赋值性质.")))
   ((proof)
    "我们按照顺序累积地证明这些性质. 第1项相当直接, 只需添加额外的赋值来简化复杂的表达式 (使用以前见过的方法), 并用" $disj "和" $neg
    "来表达运算符" $=> "和" $<=> ". " :false "的任何出现都可以替换为一个未初始化的变量."
    (P "第2项和第3项没有那么平凡. 对于第2项, 设" (&= :p (: :I_1 $..h :I_m)) "是一个SBOOLE程序. 我们定义每条指令" :I
       "的一个无" :if "的翻译" (Uline :I) ", 并令程序" :q "为:"
       (MB (Seq (&:= :Go :true) (: (_ (Uline :I) $1) $..h (_ (Uline :I) $m))) "."))
    (P "翻译" (Uline :I) "由下面给出. 以下的变量" :S "对于" :if "在" :I "中的每次出现都应选为一个新变量, 但是整个" :q
       "都使用相同的" :Go ". 为了可读性, 我们使用了右边具有不止一个运算符的表达式, 但是它们显然可以被消除."
       (MB (Tab "left center left"
                (list (Uline (split2 :if :U :then :I :else :J)) $=
                      (Seq (&:= :S :Go) (&:= :Go (&conj :S :U)) (Uline :I) (&:= :Go (&conj :S (&neg :U)))
                           (Uline :J) (&:= :Go :S)))
                (list (Uline (Seq :I :J)) $= (Seq (Uline :I) (Uline :J)))
                (list (Uline (&:= :X :E)) $= (&:= :X (&disj (@ (&conj :E :Go)) (@ (&conj :X (&neg :Go)))))))))
    (P "评注: 这个翻译的正确性将在" (ExRef "26.1") "中证明. 它对于运行时间确实有不利的影响: 在" (Code "if U then I else J")
       "中, 不是选择执行指令" :I (Em "或者") :J ", 而是翻译后的程序" (Em "两者都") "执行, 但是以这样的方式执行: 其中只有一个具有任何效果 (所以另一个实际上是一个"
       (Q "空操作") ").")
    (P "正确性基于以下断言: 对于任意的简单或复合指令" :I ", 其翻译" (Uline :I)
       (Ul (Li "如果开始执行时" :Go "为" :true ", 那么对于在" :I "中被赋值的变量, 具有与" :I "恰好相同的效果, 并且")
           (Li "如果开始执行时" :Go "为" :false ", 那么对于在" :I "中被赋值的变量, 完全没有效果.")))
    (P "首先, 很容易看出, 如果变量" :Go "为" :false ", 那么" (Code "X:=E") "的翻译不会改变" :X ", 而如果变量" :Go "为" :true
       ", 那么它将实现赋值" (Code "X:=E") ". 其次, 如果开始执行指令" (Code "if U then I else J") "或指令" (Code "I; J")
       "时" :Go "为" :false ", 那么它将保持为" :false "直到结束, 所以" (Uline :I) "没有效果.")
    (P "第三, 假定" :Go "最初为" :true ", 那么" (Code "if U then I else J") "的翻译将执行两个分支的翻译" (Uline :I) "和"
       (Uline :J) ", 并且按照那个顺序; 它也将在应被执行的分支中把" :Go "置为" :true ", 而在另一个分支中置为" :false ".")
    (P "对于第3项: 形式为" (&:= :X (&neg :Y)) "的指令可以通过一个直接的程序变换来消除. 手段是将" :p "的每个变量" :X
       "在其翻译" (^ :p $prime) "中用两个互补的变量" $X:1 "和" $X:2 "来表示. 想法是每一个总是另一个的否定, 并且" :X
       "在" :p "中的值就是" $X:1 "的值. 这一性质在开始时由如下方式保证: 对于" :p "中出现的每个" :X ", 在" (^ :p $prime)
       "的代码前加上指令" (&:= $X:2 :true) " (因为所有变量最初都为假). 最后一步是说明如何在保持这一不变的表示性质的同时模拟" :p
       "的每条指令. 这是容易的, 正如在" (FigRef "26.3") "的表中所见. 最后一行使用了变量" (Tt "Tem") ", 从而赋值"
       (&:= :X (&neg :X)) "不会出错.")
    ((Fig "26.3" "从布尔程序中移除否定.")
     (let ((Y1 (^ :Y $prime)) (Y2 (^ :Y (Mo "&Prime;"))) (Z1 (^ :Z $prime)) (Z2 (^ :Z (Mo "&Prime;"))))
       (MB (Tab #:attr* '((columnspacing "3em 1.5em")) "left left left"
                (list (Txt :p "中的指令") (Txt (^ :p $prime) "中的翻译") "")
                (list (&:= :X :true) (: (&:= $X:1 :true) $\;) (&:= $X:2 (Tt "Freshvariable")))
                (list (&:= :X :Y) (: (&:= $X:1 Y1) $\;) (&:= $X:2 Y2))
                (list (&:= :X (&conj :Y :Z)) (: (&:= $X:1 (&conj Y1 Z1)) $\;) (&:= $X:2 (&disj Y2 Z2)))
                (list (&:= :X (&disj :Y :Z)) (: (&:= $X:1 (&disj Y1 Z1)) $\;) (&:= $X:2 (&conj Y2 Z2)))
                (list (&:= :X (&neg :Y)) (: (&:= (Tt "Tem") Y1) $\;)
                      (Seq (&:= $X:1 Y2) (&:= $X:2 (Tt "Tem"))))))))
    (P "最后, 对于第4项我们必须使" :p "成为单赋值的. 完成这一点的一个对数空间算法将很快得到描述.")
    (P (B "对数空间可计算性. ") "这是直接的; 既然对数空间可计算函数在复合下封闭, 我们只需论证每个单独的变换都可以在对数空间中完成.")
    (P "第1项并不困难; 唯一的窍门是使用计数器来跟踪表达式的嵌套层次 (应该使用完全加括号的具体句法). 第2项也是直接的" -- "只需指派唯一的"
       :S "变量, 而这可以通过用1, 2等等作为其下标来完成. 第3项可以用两遍完成. 第一遍找出" :p "中的所有变量" :X
       ", 并对于每一个生成" (&:= $X:2 :true) "以置于翻译之前. 第二遍如上所述翻译每条指令.")
    (P "最后是第4项 (变量重命名): 给定的" (&= :p (: :I_1 $..h :I_m)) "中的每条指令" :I_i "都是一个赋值; 用"
       (&:= :X_i (_ :E $i)) "来表示它. 然而, 可能有若干赋值具有相同的左边" (&= :X_i :X_j) ", 尽管" (&!= $i $j)
       ". 变换: 将每个" :I_i "替换为" (&:= (^ :X $i) (^ :E $i)) ", 其中" (&cm (^ :X $1) $..h (^ :X $m))
       "是新变量, 而" (^ :E $i) "等同于" (_ :E $i) ", 只是对于" (_ :E $i) "中任意的" :Y "的引用要以如下方式替换:"
       (Ul (Li "从" :I_i "向后追溯, 直到首次找到一条指令" (&= (_ :I $j) (&:= :Y $..h)) ", 或者到达程序的开头.")
           (Li "如果找到了" (&= (_ :I $j) (&:= :Y $..h)) ", 那么将" :Y "替换为" (^ :X $j) ", 否则" :Y "保持不变. {译注: 原文将以上的上标和下标" $j "都写作"
               $i ", 与当前指令的下标相混, 应为笔误.}")))
    "这可以使用三个指针完成: 一个用于当前的" :I_i ", 一个用于向后追溯, 还有一个用来比较变量是否相等.")
   ((Theorem "26.2.2")
    (Em "单调电路值问题") "对于" $PTIME "是" $<=logs "-完全的:"
    (MB (&= $MCV (setI :p (Txt :p "是一个单调电路且" (&= (den :p) :true)))) "."))
   ((proof)
    (ERef "引理" "26.1.2") "蕴涵MCV问题属于" $PTIME " (所需的只是一个额外的程序句法检查). 根据" (ERef "定理" "26.1.8")
    "的构造, 对于任意的问题" (∈ $A $PTIME) "有" (&<=logs $A $SbooleComp) ". 刚刚给出的构造蕴涵" (&<=logs $SbooleComp $MCV)
    ", 这蕴涵" (&<=logs $A $MCV) ", 正如所需.")
   (Sec "26.3" "由Horn子句的可证明性")
   ((Definition "26.3.1")
    (Em "Horn子句") "是一个布尔表达式" (MB $horn)
    "其中每个" $A_i "都是一个布尔变量, 且" (&>= $k $0) ". " (Em "公理") "是一个" (&= $k $0) "的Horn子句. 给定Horn子句的一个合取" $H:scr
    ", 我们以如下方式定义变量" $A "从" $H:scr (Em "可证明") ", 写作" (&match $H:scr $A) ":"
    (Ol (Li $H:scr "中的任何公理都从" $H:scr "可证明.")
        (Li "如果" (∈ $horn $H:scr) "且对于" (&= $i (&cm $1 $2 $..h $k)) "有" (&match $H:scr $A_i) ", 那么"
            (&match $H:scr $A_0) ". {译注: 原文将这里的" (&conj $A_1 $A_2) "写作" (&cm $A_1 $A_2) ", 应为笔误; 后文还有几处类似的情况, 一并改正.}")
        (Li "没有其他变量从" $H:scr "可证明."))
    "(第二种情形包含了第一种情形, 即" (&= $k $0) "的情形.) 将" $horn "读作" (Q "如果" (&cm $A_1 $..h $A_k) "全都为真, 那么"
    $A_0 "为真") "是自然的. " (Em "Horn子句可证明性问题") "定义为"
    (MB (&= $HORN (setI (tu0 $H:scr $A) (&match $H:scr $A))) "."))
   (P "评注: Horn子句" (&= $F:scr $horn) "的" (Em "析取形式") "是"
      (MB (&= (^ $F:scr $prime) (&disj (&neg $A_1) (&neg $A_2) $..h (&neg $A_k) $A_0)) ".")
      "这是一个" (Em "逻辑等价") "的表达式, 意思是表达式" $F:scr "和" (^ $F:scr $prime)
      "在任何真值赋值下都具有相同的值. 因此, Horn子句的一个合取" $H:scr "逻辑等价于一个合取范式的表达式.")
   (P "这样的一个表达式" $H:scr "可以平凡地得到满足, 即将" $tt:it "赋值给每个变量. 以下命题 (" (ExRef "26.2")
      ") 用可满足性这一" (Em "语义") "概念完全刻画了以" (Em "句法") "方式定义的可证明性概念" (&match $H:scr $A) ":")
   ((Proposition "26.3.2") (&match $H:scr $A) "成立当且仅当" (&conj $H:scr (&neg $A)) "是不可满足的.")
   (P "HORN问题以包括" (Q "属性闭包") "在内的几个名称得到过研究, 并且本质上等价于判定一个上下文无关文法是否生成一个非空的字符串集合. "
      "以下结果本质上是说, 如果命题Prolog程序可以在对数空间中执行, 那么" (&= $PTIME $LOGSPACE) ".")
   ((Theorem "26.3.3") "HORN对于" $PTIME "是" $<=logs "-完全的.")
   ((proof)
    (Em "HORN属于") $PTIME ": 考虑以下简单的标记算法. 很容易验证它以多项式 (二次) 时间运行. 事实上, HORN问题在指针机器上可以在线性时间内解决 "
    (Cites 40 10) "."
    (P (Em "算法. ") "给定" (tu0 $H:scr $A) ", 开始时每个布尔变量都未被标记. 然后对于每个具有未被标记的" $A_0 "的Horn子句"
       (∈ $horn $H:scr) ", 如果" (&cm $A_1 $A_2 $..h $A_k) "全都已被标记, 就标记" $A_0 "; 并且重复下去, 直到不能标记更多变量为止.")
    (P "显然, 该算法所花的时间至多为" $H:scr "的规模的平方. " (Em "正确性") "即断言" (&match $H:scr $A) "当且仅当算法终止时" $A
       "已被标记 (它" (Em "确实") "终止, 这是显然的, 因为没有变量会被标记超过一次). 对于" (Q "当")
       ", 我们对于以上算法执行" (Q "对于每个Horn子句...") "的次数使用归纳.")
    (P "注意到所有公理都会首先被标记, 而它们从" $H:scr "是平凡可证明的. 现在考虑" $H:scr "中的" $horn ", 并设刚刚在" $A_0
       "上放置了一个标记. 根据归纳假设, 左边的每个变量都是可证明的, 所以右边也将是可证明的 (根据" (ERef "定义" "26.3.1")
       "). 以这种方式, 每个可证明的变量最终都会被标记, 所以如果算法终止时" $A "已被标记, 那么" (&match $H:scr $A)
       ". {译注: 此处所需的其实是每个被标记的变量都是可证明的.}")
    (P "类似的推理也适用于另一个方向 (" (Q "仅当") "), 使用对于证明的步数的归纳. " $A "为公理的基本情形是显然的. 假设" (&match $H:scr $A)
       "由一个" (&+ $n $1) "步的证明得到, 其最后一步使用了Horn子句" (∈ $horn $H:scr) ". 根据归纳, "
       (&cm $A_1 $A_2 $..h $A_k) "全都已被标记, 所以" $A_0 "将会被标记, 如果尚未被标记的话. 因此, 每个从" $H:scr "可证明的变量都会得到标记.")
    (P (Em "HORN对于") $PTIME (Em "是难的") ": 设" (∈ $A $PTIME) "由TM程序" :p "在多项式时间内判定. 对于给定的输入" :d
       ", 考虑在" (ERef "定理" "26.2.2") "的证明中从" (&cm :p :d) "构造的单赋值MCIRCUIT程序" :q ". 它具有性质: "
       (∈ :d $A) "当且仅当" (&= (den :q) :true) ".")
    (P "由此构造一个Horn问题" $H:scr ", 其具有"
       (Ol (Li "对于" :q "中每个赋值" (&:= :X :true) "的一条公理" (: $=> :X) ".")
           (Li "对于" :q "中每个赋值" (&:= :X :Y) "的一个子句" (&=> :Y :X) ".")
           (Li "对于" :q "中每个赋值" (&:= :X (&conj :Y :Z)) "的一个子句" (&=> (&conj :Y :Z) :X) ".")
           (Li "对于" :q "中每个赋值" (&:= :X (&disj :Y :Z)) "的子句" (&=> :Y :X) "和" (&=> :Z :X) ".")))
    (ExRef "26.3") "是证明这个构造可以在对数空间中完成. 令" $A "是" :q "中最后被赋值的变量, 那么接下来的"
    (ERef "引理" "26.3.4") "表明" (tu0 $H:scr $A) "有解当且仅当" (&= (den :q) :true) ".")
   (P "评注: 单赋值性质对此是本质性的, 因为在应用Horn子句来演绎出新的布尔变量时, 并不存在顺序的概念. 如果应用于一个"
      (Em "任意的") "单调直线BOOLE程序, 那么" $H:scr "可以将程序使之为" :true "的每个" :X "演绎为" :true
      ", 但它也可能演绎出比这些更多的东西, 因为它无需遵循" :q "执行指令的顺序.")
   ((Lemma "26.3.4")
    "令" (&= :q (split2 (: :1 (Mo ":") (&:= (_ :X $1) (_ :E $1))) $..h
                        (: :m (Mo ":") (&:= (_ :X $m) (_ :E $m))))) ", 并令"
    (MB (&match :q (&-> (tu0 $1 $sigma_0) $..h (tu0 (&+ $m $1) $sigma_m))))
    "是" :q "的计算, 其中对于" :q "的每个变量" :X "有" (&= (app $sigma_0 :X) :false) ". 那么对于每个"
    (∈ $i (li0 $0 $m)) ", 我们有" (&match $H:scr :X_i) "当且仅当" (&= (app (_ $sigma (&+ $i $1)) :X_i) :true)
    ". {译注: 按照这里计算的写法, 执行第" $i "条指令之后的存储应为" (_ $sigma $i) "; 引理的结论和以下证明中的下标相当于从"
    (_ $sigma $1) "开始编号存储.}")
   ((proof)
    "这是通过对于" $i "的归纳. 假设陈述对于所有满足" (: $0 $<= $k $< $i $<= $m) "的" $k "成立, 并考虑第" $i "条指令"
    (&:= :X_i (_ :E $i)) "的形式. 如果它是" (&:= :X_i :true) ", 那么" (&= (app (_ $sigma (&+ $i $1)) :X_i) :true)
    "且" (&match $H:scr :X_i) ", 因为" (: $=> :X_i) "是一条公理. 设第" $i "条指令是" (&:= :X_i :X_j)
    "; 那么根据" (ERef "引理" "26.2.1") "所确立的单赋值性质有" (&< $j $i) ". 根据归纳, "
    (&= (app (_ $sigma (&+ $j $1)) :X_j) :true) "当且仅当" (&match $H:scr :X_j) "."
    (P "一个方向: 设" (&= (app (_ $sigma (&+ $i $1)) :X_i) :true) ". 这蕴涵"
       (&= (app (_ $sigma $i) :X_j) (app (_ $sigma (&+ $j $1)) :X_j) :true) ". 那么根据归纳有" (&match $H:scr :X_j)
       ", 这借由子句" (&=> :X_j :X_i) "蕴涵" (&match $H:scr :X_i) ". 另一个方向: 设" (&match $H:scr :X_i) ". 由于" :q
       "的单赋值性质, 这" (Em "只") "能由子句" (&=> :X_j :X_i) "演绎出来, 所以" (&match $H:scr :X_j) "成立, 并且根据归纳有"
       (&= (app (_ $sigma (&+ $j $1)) :X_j) :true) ". 再次根据" :q "的单赋值性质, 这蕴涵"
       (&= (app (_ $sigma $i) :X_j) :true (app (_ $sigma (&+ $i $1)) :X_i)) ".")
    "其他两种情形非常类似, 因而省略.")
   (Sec "26.4" "上下文无关空性以及其他对于" $PTIME "完全的问题")
   ((Corollary "26.4.1")
    "以下集合对于" $PTIME "是" $<=logs "-完全的:"
    (MB (&= $CF!=0 (setI (Txt "上下文无关文法" $G) (&!= (app $L $G) $empty))) "."))
   ((proof)
    "给定" $G ", 很容易通过一个像上面那样的标记算法来判定它是否生成至少一个终结字符串: 首先标记右边仅由终结符号构成的所有产生式, "
    "然后标记右边仅包含已标记符号的所有产生式, 并且重复下去, 直到不能添加更多标记为止. 那么" (∈ $G $CF!=0)
    "当且仅当其起始非终结符已被标记. 因此, 问题" (Q (∈ $G $CF!=0) "吗?") "属于" $PTIME "."
    (P "根据" (ERef "定理" "26.3.3") ", 对于任意的" $A ", " (∈ $A $PTIME) "蕴涵" (&<=logs $A $HORN) ". 因此只需证明"
       (&<=logs $HORN $CF!=0) ", 因为" $<=logs "-归约是传递的. 这是容易的: 给定一个序对" (tu0 $H:scr $B)
       ", 构造一个上下文无关文法" $G ", 其非终结符是" $H:scr "中出现的布尔变量, 其起始符号为" $B ", 并且具有以下产生式:"
       (MB (Tab #:attr* '((columnspacing "2em")) "left left"
                (list (Txt (&::= $A (Mi "&epsiv;")) "&nbsp;(空字符串)") (Txt "如果" (: $-> $A) "是" $H:scr "中的一条公理"))
                (list (&::= $A (: $A_1 $A_2 $..h $A_k))
                      (Txt "如果" (∈ (&-> $A1..Ak $A) $H:scr))))))
    "很容易看出, 如果" (&match $H:scr $B) ", 那么" (&= (app $L $G) (setE (Mi "&epsiv;"))) "; 如果" (&match $H:scr $B)
    "不成立, 那么" (&= (app $L $G) $empty) ". 所以" (∈ (tu0 $H:scr $B) $HORN) "当且仅当" (∈ $G $CF!=0) ".")
   (P "以下推论立即由" (ERef "定理" "25.3.10") "得到.")
   ((Corollary "26.4.2") "补集" $CF=0 "对于" $PTIME "是" $<=logs "-完全的.")
   (P (B "GAME对于" $PTIME "是完全的"))
   ((Definition "26.4.3")
    (Em "双人博弈") "是一个四元组" (&= $G (tu0 $P:1 $P:2 $M $W)) ", 其中" (&cm $P:1 $P:2 $M $W) "是有限集合, 满足"
    (&= (&cap $P:1 $P:2) $empty) ", " (&sube $W (&cup $P:1 $P:2)) ", "
    (&sube $M (&cup (@ (&c* $P:1 $P:2)) (@ (&c* $P:2 $P:1)))) ". " (Em "玩家1的局面") " (相应地, 玩家2的局面) 的集合是"
    $P:1 " (相应地, " $P:2 "), " (Em "走法") "的集合是" $M ", 而" (Em "已胜局面") "的集合是" $W "."
    (P (Em "必胜局面") "的集合归纳地定义如下: 任何已胜局面" (∈ $p $W) "都是必胜的 (如果" (∈ $p $P:1)
       ", 则对于玩家1必胜, 否则对于玩家2必胜). 而且, 如果" (Em "存在") "一个走法" (∈ (tu0 $p $q) $M) "使得" $q
       "对于玩家1是必胜的, 那么局面" (∈ $p $P:1) "对于玩家1是必胜的; 如果" (Em "对于每个") "走法" (∈ (tu0 $p $q) $M)
       ", 局面" $q "对于玩家1都是必胜的, 那么局面" (∈ $p $P:2) "对于玩家1是必胜的. 玩家2的必胜局面以类似的方式定义."))
   ((Theorem "26.4.4")
    "以下问题GAME对于" $PTIME "是完全的: " (Em "给定") "一个双人博弈" (tu0 $P:1 $P:2 $M $W) "和一个起始局面" $s ", "
    (Em "判定") $s "对于玩家1是否是一个必胜局面.")
   ((proof)
    "首先, 根据一个简单的标记算法, GAME属于" $PTIME ": 标记" (&cap $W $P:1)
    "中的每个局面; 然后根据以上定义, 给每个对于玩家1必胜的局面添加标记, 直到不能添加新的标记为止. 如果起始局面" $s "得到标记, 就回答" (Q "是") "."
    (P "其次, 我们将证明一个HORN问题" (tu0 $H:scr $A) "可以归约到GAME. 构造"
       (MB (&= $G (tu0 (It "Vars") $H:scr $M (It "Axioms")) (tu0 $P:1 $P:2 $M $W)))
       "其中" (It "Vars") "是" (tu0 $H:scr $A) "中出现的布尔变量的集合, " (It "Axioms") "是" $H:scr "中形式为" (: $=> $B)
       "的子句的集合, 并且"
       (MB (Tab "right center left"
                (list $M $= (setI (tu0 $A_0 $horn^) (∈ $horn^ $H:scr)))
                (list "" $cup (setI (tu0 $horn^ $A_i) (&<= $1 $i $k))))))
    (P "换言之: 玩家1的局面是一个变量, 而玩家2的局面是" $H:scr "中的一个子句. 玩家1从局面" $A "出发的走法是选择一个蕴涵" $A
       "的子句, 而玩家2从" $horn^ "出发的走法是选择一个要证明的前提" $A_i ".")
    "很容易验证 (" (ExRef "26.4") "), 局面" $A "对于玩家1是必胜的当且仅当" $A "可从" $H:scr "演绎出来, 即"
    (∈ (&= $G (tu0 (It "Vars") $H:scr $M (It "Axioms"))) $GAME) "当且仅当" (∈ (tu0 $H:scr $A) $HORN)
    ". 而且, 很容易看出" $G "可以从" $H:scr "在对数空间中构造出来.")
   (Sec "26.5" "并行计算以及对于" $PTIME "完全的问题")
   (P "在易于使用并行来解决的问题和对于" $PTIME "完全的问题之间, 似乎存在一道明显的鸿沟. 以下是一个概述, 尽管并行超出了本书的范围.")
   (P "类" $NC " (代表" (Q "Nick的类 (Nick's Class)") ") 是所有这样的问题的集合: 假使给定的处理器的数目是" $n
      "的多项式, 并且它们可以瞬时地通信 (一个相当宽松的假设), 那么该问题在规模为" $n "的输入上可以在时间"
      (O (ap (^ (Mi "log") $k) $n)) " (非常快) 内解决. 类似于将" $PTIME
      "等同于所有切实可解的问题的类, 许多研究者将" $NC "等同于所有具有高效并行解法的问题的类. "
      "虽然这一等同并不完美, 但是它给出了一个出发点, 并且在许多研究中得到了使用.")
   (P "很容易看出类" $LOGSPACE "和" $NLOGSPACE "位于" $NC "之内, 而" $NC "当然位于" $PTIME
      "之内. 另一方面, 如果任何对于" $PTIME $<=logs "-完全的问题属于" $NC ", 那么" (&= $PTIME $NC) ", 也就是说, "
      (Em "所有多项式时间可解的问题都具有快速的并行解法") ". 这将是一个非凡的结果, 其重要性可与证明" (&= $PTIME $NPTIME) "相比拟.")
   (P "因此, 要证明某些问题难以并行化, 只需证明它们对于" $PTIME "是完全的. 这一性质在文献中经常使用, 并且是书籍 " (Cites 56)
      " 的一个主要动机. 更多的细节可见于这本书或者Papadimitriou的书 " (Cites 138) ".")
   (H3 "练习")
   ((Ex "26.1") "使用对于程序长度的归纳, 证明" (ERef "引理" "26.2.1") "的翻译的正确性.")
   ((Ex "26.2") "证明" (ERef "命题" "26.3.2") ".")
   ((Ex "26.3") "通过证明函数" $f "可在对数空间中计算来补全" (ERef "定理" "26.3.3") "的证明.")
   ((Ex "26.4") "补充" (ERef "定理" "26.4.4") "的证明中缺失的细节. {译注: 原文此处称之为命题.}")
   ((Ex "26.5")
    (ERef "定义" "26.4.3") "中的双人博弈是在一个有限有向图" (tu0 (&cup $P:1 $P:2) $M)
    "上进行的. 一般来说, 这个图可能包含环. 证明即便限制于DAG, 即无环有向图, GAME对于" $PTIME "也是完全的.")
   ((Ex "26.6")
    "证明当限制于是树的图时, GAME属于" $LOGSPACE ". 提示 (来自Ben-Amram): 这个问题本质上是一个树的遍历问题. 为博弈树选择一种使之方便的数据表示.")
   (H3 "参考文献")
   (P "第一个已知对于" $PTIME "是" $<=logs "-完全的问题是Cook的" (Q "路径问题") ", 其描述见 " (Cites 26)
      ". 电路值问题由Goldschlager于1977年证明对于" $PTIME "是完全的 " (Cites 55) ". 本章其余的问题由Jones证明是完全的 "
      (Cites 79) ". Greenlaw, Hoover和Ruzzo的书 " (Cites 56) " 收集了非常大量的对于" $PTIME "完全的问题, 并且特别强调了并行计算.")))
(define jcc_p12 (append ch25 ch26))
