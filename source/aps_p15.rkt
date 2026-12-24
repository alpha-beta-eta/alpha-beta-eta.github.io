#lang racket
(provide aps_p15)
(require "aps_defs.rkt")
(define $TV (C (@sb (@scr "T") (@scr "V"))))
(define $TF (C (@sb (@scr "T") (@scr "F"))))
;membership test, a question mark above the sign
(define $in? (Mover (Mo "&isin;" #:attr* '((lspace "0") (rspace "0"))) (Mo "?")))
(define $GT (C (@sp G T)))
(define $<=p (Msub (Mo "&le;" #:attr* '((lspace "0") (rspace "0"))) $p))
(define N+ (C (@sbp N G +)))
(define yes "&check;")
(define no "&cross;")
(define (Red . x*)
  (keyword-apply Span '(#:attr*) '(((style "color: red"))) x*))
(define (At x y . x*)
  (keyword-apply :math '(#:w) '(80) x y x*))
;the running example: layout shared by the pictures of the graph
(define dfs-nodes
  '((s 125 22) (a 95 80) (b 153 80) (c 65 142) (d 183 142) (e 35 202) (f 213 202)))
(define (dfs-numbers)
  (list (At 90 22 (C 0 / 13)) (At 58 80 (C 1 / 12)) (At 189 80 (C 8 / 11)) (At 33 142 (C 2 / 7))
        (At 219 142 (C 9 / 10)) (At 3 202 (C 3 / 4)) (At 247 202 (C 5 / 6))))
(define fig-order
  (graph 260 225 #:directed? #t dfs-nodes
         `((s a #:width 2 #:label ,$1 #:at (-13 -8)) (s b)
           (a b #:width 2 #:label ,$5 #:at (0 13))
           (a c #:width 2 #:label ,$2 #:at (-11 -10))
           (b d #:width 2 #:label ,$6 #:at (12 -8))
           (c e #:width 2 #:label ,$3 #:at (-14 -14))
           (c f #:width 2 #:label ,$4 #:at (-18 6))
           (d c) (d f) (d s #:bend -52))))
(define (classified-edges back-label)
  `((s a #:width 2) (a b #:width 2) (a c #:width 2) (b d #:width 2) (c e #:width 2) (c f #:width 2)
    (s b #:color "red" #:dashed? #t #:label ,(Red "前向边") #:at (34 -4))
    (d s #:color "red" #:dashed? #t #:bend -52 #:label ,(Red "回边") #:at ,back-label)
    (d c #:color "red" #:dashed? #t #:label ,(Red "交叉边") #:at (0 -11))
    (d f #:color "red" #:dashed? #t #:label ,(Red "交叉边") #:at (34 -4))))
(define fig-classified
  (graph 560 230
         '()
         '()
         (graph* #:directed? #t dfs-nodes (classified-edges '(4 -34)))
         (graph* #:directed? #t
                 '((s 395 22) (a 395 85) (b 455 135) (c 335 140) (d 455 202) (e 305 202) (f 361 202))
                 `((s a #:width 2) (a b #:width 2) (a c #:width 2) (b d #:width 2) (c e #:width 2) (c f #:width 2)
                   (s b #:color "red" #:dashed? #t #:label ,(Red "前向边") #:at (34 0))
                   (d s #:color "red" #:dashed? #t #:bend -88 #:label ,(Red "回边") #:at (-10 -52))
                   (d c #:color "red" #:dashed? #t #:label ,(Red "交叉边") #:at (12 -13))
                   (d f #:color "red" #:dashed? #t #:label ,(Red "交叉边") #:at (0 15))))))
(define fig-numbers
  (graph 280 225 #:directed? #t '() '()
         (G #:attr* '((transform "translate(16 0)"))
            (graph* #:directed? #t dfs-nodes
                    '((s a) (s b) (a b) (a c) (b d) (c e) (c f) (d c) (d f) (d s #:bend -60)))
            (apply G (dfs-numbers)))))
(define fig-numbers-classified
  (graph 290 225 #:directed? #t '() '()
         (G #:attr* '((transform "translate(16 0)"))
            (graph* #:directed? #t dfs-nodes (classified-edges '(4 -34)))
            (apply G (dfs-numbers)))))
;boxes with two lines of text
(define (:task x y l1 [l2 #f])
  (G (:rect (- x 50) (- y 22) 100 44 #:rx 14 #:fill "white")
     (:math x (if l2 (- y 9) y) #:w 100 l1)
     (if l2 (:math x (+ y 9) #:w 100 l2) (G))))
(define fig-climb
  (diagram 330 610
           (:seg 90 46 90 102 #:arrow? #t)
           (:seg 240 46 240 102 #:arrow? #t)
           (:seg 240 146 240 202 #:arrow? #t)
           (:seg 98 146 150 282 #:arrow? #t)
           (:seg 220 246 180 282 #:arrow? #t)
           (:seg 165 326 165 368 #:arrow? #t)
           (:seg 165 412 165 458 #:arrow? #t)
           (:seg 165 502 165 558 #:arrow? #t)
           (:task 90 24 (Span $A ": 解开") "绳盘")
           (:task 240 24 (Span $B ": 穿上") "腿环")
           (:task 90 124 (Span $C ": 打结"))
           (:task 240 124 (Span $D ": 收紧") "腰带")
           (:task 240 224 (Span $E ": 反扣") "腰带")
           (:task 165 304 (Span $F ": 穿绳"))
           (:task 165 390 (Span $G ": 回穿") "绳结")
           (:task 165 480 (Span $H ": 保护") "检查")
           (:task 165 580 (Span $I ": 开始攀爬"))))
;the graph with three components
(define scc-nodes '((c 65 28) (f 28 82) (d 92 82) (a 175 82) (b 265 28) (e 265 82)))
(define scc-edges
  '((c f) (f d) (d c) (c b) (d a) (a e) (b e #:bend -9) (e b #:bend -9)))
(define scc-back
  (list (:oval 60 63 57 59 #:fill "palegreen")
        (:oval 175 85 42 34 #:fill "palegreen")
        (:oval 266 63 38 59 #:fill "palegreen")
        (:math 65 108 $C_1) (:math 175 106 $C_2) (:math 265 108 $C_3)))
(define fig-scc
  (keyword-apply graph '(#:directed? #:r) '(#t 11) 310 125 scc-nodes scc-edges scc-back))
(define fig-component-dag
  (keyword-apply
   graph '(#:directed? #:r) '(#t 11) 500 125 scc-nodes scc-edges
   (append scc-back
           (list (graph* #:directed? #t
                         `((C1 345 42 #:rx 22 #:ry 17 #:fill "palegreen" #:label ,$C_1)
                           (C2 410 90 #:rx 22 #:ry 17 #:fill "palegreen" #:label ,$C_2)
                           (C3 474 42 #:rx 22 #:ry 17 #:fill "palegreen" #:label ,$C_3))
                         '((C1 C3) (C1 C2) (C2 C3)))))))
(define fig-scc-G
  (graph 295 115 #:directed? #t #:r 11 scc-nodes scc-edges))
(define fig-scc-GT
  (graph 295 115 #:directed? #t #:r 11 scc-nodes
         '((f c) (d f) (c d) (b c) (a d) (e a) (e b #:bend 9) (b e #:bend 9))))
(define (fig-weights w)
  (graph 350 145 #:directed? #t
         '((s 15 72) (a 120 20) (b 228 20) (c 120 125) (d 232 125) (e 335 72))
         `((s a #:label ,$1 #:at (-4 -10)) (a b #:label ,$2) (b e #:label ,$3 #:at (8 -10))
           (b s #:label ,w #:at (22 16)) (s c #:label ,$4 #:at (-6 11)) (c d #:label ,$5 #:at (0 12))
           (d e #:label ,$6 #:at (8 10)))))
(define fig-subpath
  (graph 370 290 #:directed? #t
         '((s 90 142) (a 195 72) (b 195 125) (c 195 178) (d 195 232) (v 345 125))
         `((a v #:label ,$3 #:at (-22 -18)) (b v #:label ,$6 #:at (-22 -10))
           (c v #:label ,$5 #:at (-22 -14)) (v d #:label ,$0 #:at (-22 -4)))
         (:oval 143 142 136 #:dashed? #t)
         (:math 90 58 #:size 24 $X)
         (:path "M 97 130 C 100 95, 122 118, 127 104 C 132 85, 136 78, 150 84 C 162 90, 164 90, 181 79" #:arrow? #t)
         (:path "M 103 137 C 118 125, 122 132, 128 142 C 134 154, 142 146, 150 144 C 160 142, 156 156, 164 154 C 172 152, 172 146, 183 137" #:arrow? #t)
         (:path "M 101 151 C 122 158, 122 164, 124 176 C 128 192, 136 182, 146 186 C 156 192, 152 204, 162 202 C 170 198, 172 196, 182 189" #:arrow? #t)
         (:path "M 96 155 C 112 190, 118 212, 123 230 C 128 246, 138 234, 146 236 C 156 242, 150 256, 162 254 C 170 252, 172 248, 182 242" #:arrow? #t)
         (:rect 158 51 18 18 #:color "red") (:math 167 60 #:color "red" $8)
         (:rect 158 106 18 18 #:color "red") (:math 167 115 #:color "red" $4)
         (:rect 158 165 18 18 #:color "red") (:math 167 174 #:color "red" $7)
         (:rect 158 218 18 18 #:color "red") (:math 167 227 #:color "red" $5)))
(define ch55
  (list
   (Ch "55" "深度优先搜索")
   (P "深度优先搜索 (DFS) 算法是泛用图搜索算法的一个特殊情形, 其中每一轮访问边界中最近被发现的顶点. DFS有许多应用. "
      "例如, 它可以用来解决可达性问题, 找出图中的环, 对有向无环图进行拓扑排序, 找出有向图的强连通分量, "
      "以及检验一个图是否是双连通的. 和BFS不同, DFS本质上是顺序的, 因为它每次只访问一个顶点.")
   (Sec "55.1" "DFS可达性")
   (P "回忆一下, 在图搜索中, 每一轮我们可以选取边界中顶点的任意 (非空) 子集并访问之. 当一个顶点被加入到边界时, 我们说它被"
      (Term "发现") "了. DFS算法是一种特定的图搜索, 它在每一轮选取边界中最近被发现的顶点并访问之.")
   (P "因为DFS在每一轮只访问一个顶点, 所以该顶点的未访问的(出)邻居将在这一轮中被发现, 并且将是最近被发现的. "
      "为了在诸出邻居之间决出先后, 我们假定每个顶点的出边是有序的. 我们允许出邻居的任意次序.")
   ((Algorithm "55.1" "使用栈的DFS")
    "我们可以通过用栈表示边界来实现DFS. 在每一轮中, 我们从栈中弹出顶端的 (第一个) 顶点并访问之. "
    "然后, 我们将这一轮中发现的出邻居按照出邻居的次序压入栈中. 在下面的伪代码中, 我们使用一个序列作为栈, "
    (C nth F 0) "移除边界中的第一个元素, 而序列的append (" (C at) ") 将出邻居压入边界. 和其他图搜索一样, " $X
    "是已访问顶点的集合, 而算法返回" $G "中从" $s "可达的所有顶点."
    (Prog #:n #t
          (0 DFSStack (@tup G s) =)
          (1 let)
          (2 explore X F =)
          (3 if (@par (@abs F) = 0) then X)
          (3 else)
          (4 let)
          (5 u = nth F 0)
          (5 visit u)
          (5 X = X union (@set u))
          (5 F = (@ang v : v elem (@ ,N+ u) \| v notin X) at (@ix F 1 ... (@abs F) - 1))
          (4 in explore X F end)
          (1 in explore (@set) (@seq s) end)))
   ((Algorithm "55.2" "DFS, 递归地")
    "我们可以通过递归更简单地实现DFS. 和往常一样, " $X "是已访问顶点的集合, 由算法返回. 在递归的" (C DFS)
    "中, 紧接在一个顶点" $v "被访问 (即加入到集合" $X ") 之后, 算法在其所有邻居上迭代, 尝试访问它们. "
    "因此, 算法将访问的下一个顶点是" $v "的第一个未访问的出邻居, 如果有的话."
    (Prog
     (0 DFSReach (@tup G s) =)
     (1 let DFS (@tup X v) =)
     (3 if v ,$in? X then X)
     (3 else)
     (4 let X^ = X union (@set v) in)
     (5 iterate DFS X^ (@ ,N+ v))
     (4 end)
     (1 in DFS (@tup (@set) s) end)))
   (Note "记号" (C v ,$in? X) "代表检查" $v "在集合" $X "之中. 如果" $v "在" $X "之中, 那么它返回" (C true)
         ", 否则返回" (C false) ".")
   (Note "和泛用搜索算法以及BFS不同, 该算法并不显式地维护边界. 相反, 边界隐式地表示在递归之中" --
         "也就是说, 当我们从" (C DFS) "返回时, 其调用者将继续在边界中的顶点上迭代.")
   ((Example "55.1")
    "以下是DFS在一个图上的例子, 其中边按逆时针排序, 从左边开始. 表格的每一行对应于对" (C (@ DFS X v))
    "的一次调用的参数, 按照它们被调用的次序排列. 在最后四行中, 顶点已经被访问过了, "
    "所以调用立即返回, 而不会重访这些顶点, 因为它们出现在" $X "之中."
    fig-order
    (GTable
     (list $v $X "访问")
     (list $s (C (@set)) yes)
     (list $a (C (@set s)) yes)
     (list $c (C (@set s a)) yes)
     (list $e (C (@set s a c)) yes)
     (list $f (C (@set s a c e)) yes)
     (list $b (C (@set s a c e f)) yes)
     (list $d (C (@set s a c e f b)) yes)
     (list $c (C (@set s a c e f b d)) no)
     (list $f (C (@set s a c e f b d)) no)
     (list $s (C (@set s a c e f b d)) no)
     (list $b (C (@set s a c e f b d)) no)))
   (Sec "55.2" "DFS树")
   ((Definition "55.3" "DFS中的树边和非树边")
    "考虑从某个源" $s "开始在图" (C G = (@tup V E)) "上执行DFS. 我们称一条边" (C (@tup u v) elem E) "是一条"
    (Term "树边") ", 如果顶点" $v "是在对" $u "的访问期间被发现的. 树边" $T "定义了以" $s "为根的" (Term "DFS树") "."
    (P "我们进一步将非树边分类为回边, 前向边和交叉边."
       (Ul (Li "一条非树边" (C (@tup u v)) "是一条" (Term "回边") ", 如果" $v "是" $u "在DFS树中的祖先.")
           (Li "一条非树边" (C (@tup u v)) "是一条" (Term "前向边") ", 如果" $v "是" $u "在DFS树中的后代.")
           (Li "一条非树边" (C (@tup u v)) "是一条" (Term "交叉边") ", 如果在DFS树中" $v "既不是" $u
               "的祖先, 也不是其后代."))))
   ((Example "55.2")
    "树边 (黑色) 和非树边 (红色虚线), 既在原图上示出, 也画成了一棵树."
    fig-classified)
   ((Exercise "55.1") "表明无向图不可能有任何交叉边.")
   (Proof "我们用反证法证明. 设" (C (@set u v)) "是一条交叉边, 并且不失一般性, 设" $u "先被访问. 那么, 当我们访问" $u
          "的邻居时, 我们会访问" $v ", 这使得该边成为树边" -- "矛盾.")
   (Para "DFS访问, 重访和完成"
         "在应用DFS时, 事实证明, 对于每个顶点" $v "区分算法中的以下时刻是有帮助的:"
         (Ul (Li (Term "访问") ": 当" $v "被 (首次) 访问时,")
             (Li (Term "重访") ": 当" $v "被重访, 或者说被遇到但是没有再次访问时, 以及")
             (Li (Term "完成") ": 当从" $v "可达的所有顶点都已被访问时.")))
   (P "基本上DFS的所有应用都是在初次访问, 重访和完成时做其有趣的工作的. 出于这个原因, 定义"
      (Lnk "alg-55.4" "DFS的一个泛用版本") "是有用的, 它使得在访问, 重访和完成时执行想要的计算成为可能.")
   (Note "在DFS的递归表述中, " $v "的完成对应于" (C iterate) "结束并且算法从" (C DFS (@tup _ v)) "返回之时.")
   ((Algorithm "55.4" "泛用DFS")
    "泛用DFS算法接受一个图, 一个源, 以及一个特定于应用的状态或者结构" (C Sigma) ", 并将" (C Sigma)
    "连同已访问集合" $X "一起贯穿于计算之中. 三个特定于应用的函数" (C visit) ", " (C finish) "和" (C revisit)
    "操纵该状态. 算法返回最终的状态以及已访问的顶点."
    (Prog #:n #t
          (0 DFSGeneric G (@tup (@tup Sigma X) v) =)
          (1 if (@par v ,$in? X) then (@tup (revisit Sigma v) X))
          (1 else let)
          (2 Sigma^ = visit Sigma v)
          (2 X^ = X union (@set v))
          (2 (@tup Sigma^^ X^^) = iterate (@par DFSGeneric G) (@tup Sigma^ X^) (@par (@ ,N+ v)))
          (1 in (@tup (finish Sigma^^ v) X^^) end)))
   (Note "泛用算法接受一个已访问集合" $X "作为参数 (而不是从空集开始). "
         "这允许在同一个图上多次执行DFS, 可能从不同的源开始, 而不会重访先前访问过的顶点.")
   ((Algorithm "55.5" "泛用DFSAll")
    (C DFSAll) "算法在一个图的所有顶点上运行DFS, 每个顶点访问一次."
    (Prog
     (0 DFSAll (@par G = (@tup V E)) Sigma =)
     (1 iterate (@par DFSGeneric G) (@tup Sigma (@set)) V)))
   ((Exercise "55.2") "为什么我们会需要函数" (C DFSAll) "?")
   (Solution "从一个源开始的DFS只访问从该源可达的顶点. 如果存在从该源不可达的顶点, 那么它们不会被访问. 我们可以使用"
             (C DFSAll) "来确保图中的所有顶点都被访问.")
   (Sec "55.3" "DFS编号")
   ((Definition "55.6" "DFS编号")
    "在DFS中, 我们可以给每个顶点赋予两个时间戳: 该顶点运行" (C visit) "的时间 (当首次被访问时), 以及它运行" (C finish)
    "的时间 (当访问完其出邻居时). 它们分别被称为" (Term "访问时间") "和" (Term "完成时间") ". 我们将这些时间戳称为"
    (Term "DFS编号") ".")
   ((Example "55.3")
    "以下展示了一个图及其DFS编号; " (C t_1 / t_2) "表示时间戳, 分别展示了顶点何时被访问以及何时完成. 注意到顶点"
    $a "得到的完成时间为" (C 12) ", 因为直到从其两个出邻居" $c "和" $b "可达的所有顶点都被完全探索之后, 它才完成. 顶点"
    $d ", " $e "和" $f "没有未访问的出邻居, 因此它们的完成时间比访问时间多一."
    fig-numbers)
   (Para "生成DFS编号"
         "我们可以通过使用" (Lnk "alg-55.4" "泛用DFS算法") "以及以下定义来生成访问时间和完成时间:"
         (Aligned "left center left left left"
                  ((Sigma_0) (=) (lp% 0 cm) ((@set) cm) ((@set) rp%))
                  ((visit (@tup i ,$TV ,$TF) v) (=) (lp% i + 1 cm) (,$TV union (@cur v \|-> i) cm) (,$TF rp%))
                  ((finish (@tup i ,$TV ,$TF) v) (=) (lp% i + 1 cm) (,$TV cm) (,$TF union (@cur v \|-> i) rp%))
                  ((revisit Sigma v) (=) (Sigma) () ())))
   (P "状态" (C Sigma) "是一个三元组, 表示" (Term "时间") $i ", 一个将顶点映射到其访问时间的表" $TV
      ", 以及一个将顶点映射到其完成时间的表" $TF ". 时间从" $0 "开始, 而两个表一开始为空. 每次" (C visit) "在" $TV
      "中以当前时间标记" $v ", 而每次" (C finish) "在" $TF "中以当前时间标记" $v ". 它们都递增时间. 函数" (C revisit)
      "什么也不做. 当以如下方式调用时"
      (CB DFSAll G Sigma_0)
      "所得到的表将包括" $G "中所有顶点的访问时间和完成时间.")
   ((Lemma "55.1" "DFS编号")
    "访问时间和完成时间可以用来确定哪些边是交叉边, 前向边和回边. 特别地, 对于所有的非树边" (C (@tup u v) elem E setminus T)
    ", 我们有"
    (MB (C (@tup u v) =)
        (Cases
         (list "交叉边" (: (Txt "如果&nbsp;") (C (@ ,$TV u) > (@ ,$TV v)) (Txt "&nbsp;且&nbsp;") (C (@ ,$TF u) > (@ ,$TF v))))
         (list "前向边" (: (Txt "如果&nbsp;") (C (@ ,$TV u) < (@ ,$TV v)) (Txt "&nbsp;且&nbsp;") (C (@ ,$TF u) > (@ ,$TF v))))
         (list "回边" (: (Txt "如果&nbsp;") (C (@ ,$TV u) > (@ ,$TV v)) (Txt "&nbsp;且&nbsp;") (C (@ ,$TF u) < (@ ,$TF v)))))))
   ((Example "55.4")
    "以下示出了一个从源" $s "开始的DFS的例子, 其树边和非树边, 以及其DFS编号."
    fig-numbers-classified)
   ((Exercise "55.3") "证明" (Lnk "lem-55.1" "DFS编号引理") ".")
   ((Exercise "55.4")
    "考虑一个图上的DFS, 并对于每个顶点" $v "定义其" (Term "探索区间") "为时间区间"
    (C (@lis (@ ,$TV v) (@ ,$TF v))) ". 用探索区间及其重叠来重新陈述" (Lnk "lem-55.1" "DFS编号引理") ".")
   (Sec "55.4" "DFS的代价")
   (P "我们分析DFS的代价, 具体来说是函数" (C DFSAll) "的代价, 它将DFS应用于图中的所有顶点. 因为" (C DFSAll)
      "是泛用的, 代价依赖于状态" (C Sigma) "以及函数" (C visit) ", " (C revisit) "和" (C finish)
      ". 因此, 我们以对于这些函数的调用次数来呈现一个界.")
   ((Lemma "55.2" "DFS调用的界")
    "对于一个具有" $m "条边和" $n "个顶点的图" (C G = (@tup V E)) ", 以及任意的状态" (C Sigma) ", 调用"
    (C DFSAll G Sigma) "对" (C DFS) "进行" (C n + m) "次调用, 对" (C visit) "和" (C finish) "进行" $n
    "次调用, 对" (C revisit) "进行" $m "次调用.")
   (Proof "因为每个顶点在首次被访问时被加入到" $X "之中, 所以每个顶点只会被访问 (和完成) 一次. 每当" (C DFS)
          "被调用但是顶点没有被访问时, 函数" (C revisit) "就会被调用, 即总共" (C m + n - n = m)
          "次. 因为每个顶点恰被访问一次, 所以每条出边也被遍历一次, 引发一次对" (C DFS) "的调用. 还有" $n
          "次直接来自于" (C DFSAll G Sigma) "的对" (C DFS) "的调用. 因此, 对" (C DFS) "的调用总数是" (C n + m) ".")
   (Para "图操作的代价"
         "对" (C DFS) "的每次调用执行一次find操作以检查" (C v ,$in? X) ". 每当算法访问一个顶点时, 它执行一次将" $v
         "插入到" $X "之中的操作 (" (C X union (@set v)) "). 因此, 算法总共执行至多" $n "次插入和" (C m + n)
         "次find操作. 为了在一个顶点的出邻居上进行" (C iterate) ", 算法还必须对每个顶点的邻居进行一次查找.")
   (P "对于集合的基于树的实现以及图的邻接表格表示, 所有的操作都花费" (C (@ O (lg n))) "的功.")
   (P "对于" (C V = (@set 0 ... (n - 1))) "的可枚举图, 我们可以更高效地实现DFS, 办法是对于" $X
      "使用瞬态的数组序列, 而对于图使用邻接序列, 这使得每次操作的功为" (C (@ O 1)) ".")
   ((Algorithm "55.7" "使用数组序列的DFS")
    "以下版本的" (Code "DFS") "使用邻接序列来表示图, 并使用数组序列来跟踪已访问的顶点."
    (Prog (2 DFSSeq : (@par int seq) seq -> alpha times int -> bool seq))
    (Prog #:n #t
          (0 DFSSeq G (@tup Sigma s) =)
          (1 let DFS (@tup (@tup Sigma X) v) =)
          (2 if (@ix X v) then (@tup (revisit Sigma v) X))
          (2 else let)
          (3 Sigma^ = visit Sigma v)
          (3 X^ = (@it "Seq.update") X (@tup v true))
          (3 (@tup Sigma^^ X^^) = iterate DFS (@tup Sigma^ X^) (@par (@ix G v)))
          (2 in (@tup (finish Sigma^^ v) X^^) end)
          (1 in DFS (@tup (@tup Sigma X_0) s) end)))
   ((CostSpec "55.8" "DFS")
    "考虑一个具有" $m "条出边和" $n "个顶点的图上的" (Code "DFS") "算法."
    (P "对于图的邻接表格表示, 以及集合和表的基于树的代价规格, " (C DFS) "以" (C (@ O ((@par m + n) lg n)))
       "的功和跨度运行 (假定" (C visit) ", " (C finish) "和" (C revisit) "都花费" (C (@ O (log n))) "的功).")
    (P "对于使用 (基于数组的) 邻接序列的可枚举图, 以及对于" $X "使用瞬态序列, " (C DFS) "以" (C (@ O (m + n)))
       "的功和跨度运行 (假定" (C visit) ", " (C finish) "和" (C revisit) "都花费常数的功)."))
   (SSec "55.4.1" "并行DFS")
   (Para "并行DFS的困难"
         "乍看之下, 我们或许会认为DFS可以通过并行地搜索出边来并行化. 如果各条出边上的搜索从不" (Q "相遇")
         ", 那么这会奏效, 树就是这种情形. 然而, 一般来说, 当通过出边可达的图的诸部分有共享时, "
         "并行地访问它们会制造麻烦. 这是因为, 每个顶点只被访问一次是重要的, 而在DFS中, "
         "由较早的出边而非较晚的出边访问任何共享的顶点也是重要的. 这使得它非常难以并行化.")
   ((Example "55.5")
    "考虑下面画出的示例图."
    fig-order
    "如果我们并行地搜索" $s "的出边, 那么我们会在访问顶点" $a ", " $c "和" $e "的同时并行地访问" $b ", " $d "和" $f
    ". 这不是DFS次序, 因为在DFS次序中" $b "和" $d "会在" $a
    "之后被访问. 事实上, 它是BFS次序. 此外, 两个并行的搜索还必须同步以避免将某些顶点 (例如" $b ") 访问两次.")
   (Remark #:t (Span "DFS是" (B "P") "-完全的")
           "已知深度优先搜索是" (B "P") "-完全的, 这是一类可以用多项式的功完成, "
           "但是广泛相信并不容许具有多重对数跨度的算法的计算. 对于这一主题的详细讨论超出了本书的范围, "
           "但是这提供了证据表明DFS不太可能是高度并行的.")
   (Sec "55.5" "环检测")
   ((Definition "55.9" "环检测问题")
    (Term "环检测问题") "要求确定一个图中是否存在环.")
   (P "我们可以使用DFS来检测有向图中的环. 为了看出这点, 考虑DFS中不同种类的非树边. 前向边不会创造环, "
      "因为它们从祖先到后代, 因而在顶点之间创造了一条替代的路径, 但是与树边方向相同. 交叉边不会创造环, "
      "因为它们创造了一条从一集顶点到另一集顶点的单向路径. 回边的确会创造环, 因为它使得一个祖先从一个后代可达 "
      "(而该后代从该祖先可达). {译注: 原文括号里写作" (Q "which is reachable from a descendant") ", 应为笔误.}")
   ((Theorem "55.3" "回边蕴涵环")
    "一个有向图" (C G = (@tup V E)) "有环当且仅当" $G "上的" (C DFSAll) "有回边.")
   (Proof "为了证明这个定理, 我们考虑蕴涵的两个方向."
          (P "如果一个图有一条回边" (C (@tup u v)) ", 那么在DFS树中存在一条从" $v "到" $u "的路径, 后面跟着边"
             (C (@tup u v)) ", 因此形成了一个环.")
          (P "考虑一个有环的图, 并在该图上执行DFS. 考虑DFS进入环时的第一个顶点" $v ", 令" $u "为环中" $v
             "之前的那个顶点, 即边" (C (@tup u v)) "在环上. DFS接下来会访问环中的所有顶点, 因为每个顶点从" $v
             "都是可达的, 并且会通过边" (C (@tup u v)) "重访" $v ". 因为" $v "是" $u "在DFS树中的祖先, 所以"
             (C (@tup u v)) "是一条回边."))
   (P "根据" (Lnk "thm-55.3" "上面的定理") ", 我们可以检查有向图中的环, 办法是生成DFS编号, 并检查不存在回边. "
      "或者, 我们也可以直接用DFS检查环, 办法是维护一个祖先的集合, 并检查不存在通往祖先的边.")
   ((Algorithm "55.10" "有向图环检测")
    "定义状态" (C Sigma) "为一个序对, 其包含一个指示是否已经找到环的布尔标志" (C flag) ", 以及一个包含当前顶点的所有祖先的集合"
    (C ancestors) ". 按照如下方式定义初始状态" (C Sigma_0) "以及函数" (C visit) ", " (C finish) "和" (C revisit) "."
    (Aligned "left center left left"
             ((Sigma_0) (=) (lp% false cm) ((@set) rp%))
             ((visit (@tup flag ancestors) v) (=) (lp% flag cm) (ancestors union (@set v) rp%))
             ((finish (@tup flag ancestors) v) (=) (lp% flag cm) (ancestors setminus (@set v) rp%))
             ((revisit (@tup flag ancestors) v) (=) (lp% flag vv (@par v ,$in? ancestors) cm) (ancestors rp%)))
    "定义为"
    (CB cycleDetect G = first (@par DFSAll G Sigma_0))
    "的函数" (C cycleDetect) "返回" (C true) ", 当且仅当" $G "中存在任何有向环. {译注: 原文中" (C finish) "的定义漏掉了" (C ancestors) "之后的右括号.}")
   (P "为了维护" (C ancestors) ", 当我们首次访问一个顶点时将其加入到该集合之中, 而当我们完成它时将其移除. 在重访一个顶点"
      $v "时, 我们只需检查" $v "是否在" (C ancestors) "之中, 如果在, 那么就存在一个环.")
   (Para "无向图中的环检测"
         "我们可以尝试将" (Lnk "alg-55.10" "环检测算法") "应用于无向图, 办法是将一条无向边表示为两条有向边, 每个方向一条. "
         "不幸的是, 这行不通, 因为它会发现每条边" (C (@set u v)) "都形成一个长度为二的环, 从" $u "到" $v "再回到" $u ".")
   ((Exercise "55.5") "为无向图设计一个寻找环的算法.")
   (Sec "55.6" "拓扑排序")
   ((Definition "55.11" "有向无环图 (DAG)")
    "一个" (Term "有向无环图") ", 或者说" (Term "DAG") ", 是一个没有环的有向图.")
   (Para "DAG和偏序"
         "一个元素集合上的偏序" $<=p "是一个二元关系, 其满足"
         (Ul (Li "传递性 (" (C a ,$<=p b) "和" (C b ,$<=p c) "蕴涵" (C a ,$<=p c) "), 以及")
             (Li "反对称性 (对于不同的" $a "和" $b ", " (C a ,$<=p b) "和" (C b ,$<=p a) "不能都为真).")))
   (P "一个偏序允许元素是无序的" -- "即既没有" (C a ,$<=p b) "也没有" (C b ,$<=p a) -- "因此才有术语" (Q "偏") ".")
   (P "在一个图中, 如果我们将" (C a ,$<=p b) "解释为" $b "从" $a
      "可达, 那么传递性对于所有的图都为真, 而反对称性在图中没有环时为真. 如果两个顶点不能到达彼此, 那么它们就是无序的. "
      "因此, DAG中的可达性定义了顶点上的一个偏序. 在本节的剩余部分中, 我们给DAG关联上与可达性相对应的偏序关系.")
   (P "给定一个DAG, 有时将顶点按照一个与偏序一致的全序排列是有用的. 这就是说, 如果在偏序中" (C a ,$<=p b)
      ", 那么在全序中" $a "在" $b "之前. 这总是可能的, 并且被称为拓扑排序. 术语" (Q "拓扑")
      "来源于这样的事实, 即如果我们将顶点从左到右排成一行, 那么图中所有的边都会从左到右.")
   ((Example "55.6" "依赖图")
    "拓扑排序对于" (Term "依赖图") "经常是有用的, 所谓依赖图即这样的有向图, "
    "其中顶点表示要执行的任务, 而边表示它们之间的依赖. 完成几乎任何有一定复杂度的事情都需要执行若干任务, "
    "其中一些依赖于另一些. 例如, 在一个寒冷的冬日早晨, 我们会先穿袜子再穿鞋. 同样, 我们会先穿套头衫再穿外套. "
    "如果我们将这些任务组织为一个图, 那么该图的一个拓扑排序告诉我们如何能够在不破坏依赖的情况下穿好衣服."
    (P "注意依赖图不应该有环, 因为否则的话就不可能满足这些依赖. 因此, 依赖图是DAG."))
   ((Definition "55.12" "DAG的拓扑排序")
    "一个DAG " (C (@tup V E)) "的拓扑排序 (或者说拓扑次序) 是" $V "中顶点的一个全序" (C v_1 < v_2 ... < v_n)
    ", 使得对于任意的有向边" (C (@tup v_i v_j) elem E) ", " (C i < j) "成立. 等价地, 如果" $v_i "可以到达" $v_j
    ", 那么" (C i <= j) ".")
   ((Example "55.7" "攀岩者的排序")
    "作为一个例子, 考虑一名攀岩者在开始攀爬之前必须做什么, 以便在坠落的情况下保护自己. 为了简单起见, "
    "我们只考虑穿戴安全带以及系入绳索的任务. 这个例子能够说明许多需要一集动作或任务, 并且它们之间存在依赖的情况."
    (P "下图呈现了攀岩者在开始攀爬之前必须遵循的任务的一个子集, 以及任务之间的依赖. 该图是一个有向图, 顶点是任务, "
       "而有向边是任务之间的依赖. 执行每个任务并遵守该图中的依赖对于攀岩者的安全至关重要" --
       "任何错误都会将攀岩者及其保护员, 还有其他攀岩者置于严重的危险之中. 尽管说明是清楚的, 遵循它们时的错误却比比皆是.")
    fig-climb
    (P "{译注: 原图在任务旁边还配有绳索, 绳结, 腰带以及攀岩者的素描, 这里略去.}")
    (P "对于这个DAG, 存在许多可能的拓扑次序. 例如, 按照字母顺序遵循任务就产生一个拓扑排序. 从攀岩者的角度来看, "
       "这并不是一个好的次序, 因为它在安全带和绳索之间有太多的切换. 为了最小化错误, 攀岩者偏好先穿上安全带 (任务"
       $B ", " $D "和" $E ", 按此次序), 准备绳索 (任务" $A "和" $C "), 穿绳, 最后完成绳结, 让人检查自己的装备, 然后开始攀爬 (任务"
       $F ", " $G ", " $H "和" $I ", 按此次序). {译注: 准备绳索的任务原文写作" $A "和" $B
       ", 最后的任务原文写作" $F ", " $G "和" $I ", 对照图来看应为笔误.}"))
   (P "DFS编号的以下性质允许我们使用它们来用DFS解决拓扑排序.")
   ((Lemma "55.4" "DAG完成次序")
    "对于DAG " $G "上的" (C DFSAll) ", 如果一个顶点" $u "从" $v "可达, 那么" $u "会在" $v "之前完成.")
   (Proof "我们考虑两种情形."
          (Ol (Li $u "在" $v "之前被访问. 在这种情形下, " $u "必然在" $v "被访问之前完成, 否则就会存在一条从" $u "到" $v
                  "的路径, 因而存在一个环.")
              (Li $v "在" $u "之前被访问. 在这种情形下, 既然" $u "从" $v "可达, 它必然在从" $v
                  "开始搜索的时候被访问, 因此在" $v "完成之前完成.")))
   (P "这个引理意味着, 如果我们按照完成时间对顶点进行排序 (最晚的排在最前), 那么从一个顶点" $v
      "可达的所有顶点都会在次序中出现于" $v "之后. 这恰恰是我们对于拓扑排序所要求的性质. "
      "因此, 我们可以简单地生成DFS编号, 并按照递减的完成时间排序. 我们也可以按照如下方式直接计算次序.")
   ((Algorithm "55.13" "拓扑排序")
    "定义状态" (C Sigma) "为一个顶点的序列, 表示迄今为止已完成的顶点的一个拓扑排序. 按照如下方式定义初始状态"
    (C Sigma_0) "以及函数" (C visit) ", " (C finish) "和" (C revisit) "."
    (Aligned "left center left"
             ((Sigma_0) (=) ((@seq)))
             ((visit Sigma v) (=) (Sigma))
             ((finish Sigma v) (=) ((@seq v) at Sigma))
             ((revisit Sigma v) (=) (Sigma)))
    "定义为"
    (CB decreasingFinish G = first (@par DFSAll G Sigma_0))
    "的函数" (C decreasingFinish) "返回DAG " $G "的所有顶点的一个拓扑次序.")
   (P "DFS的这种特化在每次一个顶点完成时将该顶点加到序列" (C Sigma) "的前面. "
      "这有效地确保了顶点按照其完成时间的递减次序被插入 (最后完成的顶点会是第一个). 函数" (C visit) "和" (C revisit)
      "什么也不做.")
   ((Exercise "55.6")
    "证明对于可枚举图, " (Lnk "alg-55.13" "拓扑排序") "算法的功和跨度能够以" (C (@ O ((@abs V) + (@abs E)))) "为界.")
   (P (B "提示. ") "你需要以这样的方式表示序列, 其确保" (C visit) ", " (C revisit) "和" (C finish) "都只需要常数的功.")
   (Sec "55.7" "强连通分量 (SCC)")
   ((Definition "55.14" "强连通图")
    "一个有向图" (C G = (@tup V E)) "是" (Term "强连通的") ", 如果所有的顶点都可以到达彼此.")
   ((Definition "55.15" "强连通分量")
    "对于一个有向图" (C G = (@tup V E)) ", " $G "的一个子图" $H "是一个" (Term "强连通分量") ", 如果" $H
    "是强连通的, 并且是" (Em "极大的") ", 即将更多来自" $G "的顶点和边加入到" $H "之中会破坏强连通性.")
   ((Definition "55.16" "分量DAG")
    "将一个图中的每个强连通分量收缩为一个顶点, 并消除分量之间的重复边, 就产生一个" (Term "分量DAG")
    ", 其中每个分量由单一的顶点表示.")
   ((Example "55.8")
    "下面左侧示出的图有三个强连通分量. 右侧的分量DAG展示了在我们将每个分量收缩为单一的顶点之后剩下的图."
    fig-component-dag)
   ((Definition "55.17" "SCC问题")
    (Term "强连通分量 (SCC) 问题") "要求找出一个图的强连通分量, 并以拓扑次序返回它们.")
   ((Example "55.9")
    "对于图"
    fig-scc
    "以拓扑次序排列的强连通分量是:"
    (CB (@seq (@set c f d) (@set a) (@set e b))))
   (Para "算法的直觉"
         "为了发展出对于SCC问题的算法的一些直觉, 设想我们为每个分量找到一个代表顶点, "
         "并根据分量DAG对这些代表进行拓扑排序. 我们知道, 如果我们从一个代表顶点" $u "运行一次DFS, 那么我们会找到" $u
         "的连通分量中的所有顶点, 但是也可能更多, 因为另一个分量中的顶点可能是可达的, 这导致了不想要的" (Q "溢出")
         ". 现在注意到, 如果我们到达了一个不在" $u "的分量之中的顶点" $v ", 那么在分量DAG的拓扑排序中, " $v "的分量"
         (Q "后于") $u "的分量, 因为在拓扑次序中分量之间的所有边都是" (Q "从左到右") "流动的.")
   (P "我们可以通过翻转图中每条边的方向来避免这种" (Q "溢出") -- "这被称为对图进行转置. "
      "这并不改变连通分量之内的可达性关系, 但是分量之间的边现在相对于分量DAG的拓扑排序是" (Q "从右到左")
      "流动的. 这意味着, 如果我们从一个分量的代表出发进行搜索, 那么我们会到达该分量中的顶点, 以及处在更早的分量中的 (非该分量的) 顶点.")
   (P "回忆一下, 我们假定了我们的代表是拓扑排序好的. 现在想象从第一个代表开始执行一次DFS, 我们知道不会有溢出. "
      "让我们将这些顶点标记为已访问的, 然后继续到第二个代表, 并执行一次DFS. 我们现在可能会到达来自第一个分量的顶点, "
      "但是这容易检测, 因为我们已经将它们标记为已访问的, 所以不会有溢出. 以这种方式, "
      "我们可以通过对于我们的代表进行一次前向扫视来找出所有的连通分量, 同时在转置的图中做DFS.")
   (P "我们的算法实际上会遵循这一直觉, 但是有个转折: 我们不能对任意的图进行拓扑排序, 特别是有环的图. "
      "因此, 我们会考虑一种放宽, 将图的顶点按照递减的完成时间排序, 办法是使用来自" (ERef "算法" "55.13") "的函数"
      (C decreasingFinish) ". 这就足够了, 因为它会正确地排列不同分量中的顶点.")
   ((Lemma "55.5" "首先被访问的")
    "对于一个有向图" (C G = (@tup V E)) ", 如果" (C u elem V) "是DFS在其分量中访问的第一个顶点, 那么对于所有从" $u
    "可达的" $v ", " (C (@ ,$TF u) > (@ ,$TF v)) ". 回忆一下, " (C (@ ,$TF x)) "是" $x "的完成时间.")
   (Proof "既然" $u "是其分量中首先被访问的, 并且它可以到达其分量中的所有其他顶点, 它会在完成之前访问并完成所有这些顶点. 因此, 如果"
          $v "在相同的分量之中, 那么" $v "会先完成. 如果" $v "在不同的分量之中, 那么有两种情形:"
          (Ol (Li $v "在" $u "之前被访问. 既然" $u "从" $v "不可达, " $v "必然在" $u "被访问之前就已经完成了.")
              (Li $u "在" $v "之前被访问. 在这种情形下, " $u "是" $v "的祖先, 因此必然在" $v "完成之后才完成."))
          "注意这两种情形实际上和" (ERef "引理" "55.4") "中的一样.")
   ((Algorithm "55.18" "强连通分量")
    "算法" (C SCC) "首先使用来自" (ERef "算法" "55.13") "的函数" (C decreasingFinish)
    ", 将图的顶点按照其完成时间递减地排序. 函数" (C DFSReach) "返回从" $v "可达的, 并且还没有被访问过 (由" $X
    "指示) 的所有顶点的集合, 以及一个更新了的" $X ", 其包括了它所访问的顶点. " (C iterate) "按次序遍历" $F "中的顶点. "
    (C if (@abs comp) = 0) "跳过空集, 这在顶点" $v "已经被访问过时出现."
    (Prog
     (0 SCC (@par G = (@tup V E)) =)
     (0 let)
     (1 F = decreasingFinish G)
     (1 ,$GT = transpose G)
     ()
     (1 SCCOne (@tup (@tup X comps) v) =)
     (2 let (@tup X^ comp) = DFSReach ,$GT (@tup X v) in)
     (3 if (@abs comp) = 0 then)
     (4 (@tup X^ comps))
     (3 else)
     (4 (@tup X^ ((@seq comp) at comps)))
     (2 end)
     (0 in)
     (1 iterate SCCOne (@tup (@set) (@seq)) F)
     (0 end))
    "{译注: 原文的说明中写作" (C if (@par (@abs A) = 0)) ", 与代码不符; 代码的第一行漏掉了一个右括号. 另外, "
    (C (@seq comp) at comps) "将后找到的分量放在前面, 得到的是逆拓扑次序, 与" (ERef "例子" "55.10")
    "的输出以及" (ERef "定理" "55.6") "不符, 此处应为" (C comps at (@seq comp)) ".}")
   ((Example "55.10")
    "考虑在以下图" $G "上的" (C SCC) "算法:"
    fig-scc-G
    "如果" (C decreasingFinish) "以字母顺序处理顶点, 那么我们有:"
    (CB F = (@seq c f d a e b) dot)
    "特别地, 当" $a "被访问时, " (C (@seq a e b)) "会被加入, 而当" $c "被访问时, " (C (@seq c f d)) "会被加入. 转置图"
    $GT "是:"
    fig-scc-GT
    "对于" $F "中的每个顶点在" $GT "上进行DFS的" (C iterate) ", 每一步给出:"
    (Aligned "left center left"
             ((DFSReach ,$GT (@tup (@set) c)) (->) ((@set c d f)))
             ((DFSReach ,$GT (@tup (@set c d f) f)) (->) ((@set)))
             ((DFSReach ,$GT (@tup (@set c d f) d)) (->) ((@set)))
             ((DFSReach ,$GT (@tup (@set c d f) a)) (->) ((@set a)))
             ((DFSReach ,$GT (@tup (@set a c d f) e)) (->) ((@set b e)))
             ((DFSReach ,$GT (@tup (@set a b c d e f) b)) (->) ((@set))))
    "所有的空集都被丢弃, 所以最终的输出是:"
    (CB (@seq (@set c d f) (@set a) (@set b e)) dot))
   ((Theorem "55.6" "SCC的正确性")
    (ERef "算法" "55.18") "解决SCC问题.")
   (Proof (B "概要: ") "在一个SC分量" $X "的第一个顶点" $x "上运行" (C DFSReach) "会恰好访问" $X
          "中的顶点, 因为它在" $GT "中可以到达的其他分量 (在" $G "中可以到达它的分量) 都已经被访问过了 (每个分量的第一个顶点在"
          $F "中更早), 并且没有其他分量在" $GT "中从" $x "可达. 这就只剩下" $X ", 它是可达的且未访问的."
          (P (B "完整证明: ") "因为" (ERef "引理" "55.5") ", 每个SC分量的第一个顶点在" $F
             "中出现于它可以到达的所有其他顶点之前. 因此, 当" (C iterate) "遇到一个分量" $X "中的第一个顶点" $x
             "时, 以下条件为真:"
             (Ol (Li $X "中没有顶点被访问过, 因为我们是在图的转置上工作, 而且从" $x "可达的所有顶点在" $F "中都出现于" $x "之后.")
                 (Li $X "中的所有顶点在转置图中从" $x "都是可达的, 因为转置并不影响一个分量之内的可达性.")
                 (Li "可以到达" $X "的所有其他分量先前都已经被访问过了, 因为它们的第一个元素在" $F "中出现于" $x
                     "之前, 而该分量的所有其他顶点从第一个元素都是可达的.")
                 (Li "在" $G "中不能到达" $X "的所有其他分量在转置" $GT "中从" $X "都不可达" -- "边被反转了.")))
          (P "因此, 当在" $x "上运行" (C DFSReach) "时, 我们会恰好访问" $X "中的顶点" --
             "它们没有被访问过 (1) 并且是可达的 (2), 而所有其他的分量要么已经被访问过 (3), 要么是不可达的 (4). "
             "在任何并非其分量中第一个的顶点上运行" (C DFSReach) "会返回空集, 因为其分量已经被访问过了.")
          (P "最后, 分量是以拓扑次序返回的, 因为在" $F "中每个分量的第一个顶点处于拓扑次序之中, 因而会按照那个次序被访问."))
   ((Exercise "55.7")
    "利用" (Lnk "alg-55.4" "泛用DFS算法") "给出" (Lnk "alg-55.18" "SCC算法") "中使用的" (C DFSReach) "的算法.")
   ((Exercise "55.8")
    (Lnk "alg-55.18" "SCC算法") "的功和跨度是什么? 给出你对于图以及其他数据结构 (例如已访问集合) 所使用的表示.")
   (Sec "55.8" "讨论")
   (P "与" (Lnk "sec-54" "BFS") "相比, DFS的劣势在于它是顺序的. 如果我们不坚持以DFS次序访问顶点, 那么将DFS并行化是可能的; "
      "这样的并行无序DFS算法超出了本书的范围. 鉴于BFS暴露出了大量的并行性, 人们或许会问我们到底为什么还需要DFS. 这有几个原因."
      (Ul (Li "BFS和DFS可以有非常不同的空间需求. 对于大多数实际的图, BFS中的边界会显著大于DFS中的边界, "
              "因为大多数图的直径都很小. 在一些情形下, 将BFS的边界保持在内存之中可能会是一个挑战.")
          (Li "在一些应用中, 图是如此之大, 以至于它不可能被直接表示, 而是必须随着我们遍历它而被" (Q "发现")
              ". 在这样的图中, 计算BFS的边界可能是不可行的. 许多表示大型搜索空间的图都有这种性质, "
              "例如博弈搜索树或者(机器人)运动规划中的构形空间. 因为DFS" (Q "向下钻探") "到" (Q "目标") ", 它表现得要好得多.")
          (Li "在一些应用中, 与BFS相比DFS展现出更好的" (Q "数据局部性")
              ". 例如, 许多垃圾回收算法受益于DFS而非BFS, 因为DFS遍历次序与数据布局更加紧密地对应.")))))
(define ch56
  (list
   (PartH "XV" "最短路径")
   (Ch "56" "引论")
   (P "给定一个其边标有权重 (或者说距离) 的图以及一个源顶点, 从该源到某个其他顶点的最短路径是什么? "
      "要求我们回答这种查询的问题被宽泛地称为" (Term "最短路径问题") ".")
   (P "在本章中, 我们定义几种不同的最短路径问题, 并在接下来的三章中描述三种解决它们的算法: "
      (Lnk "sec-57" "Dijkstra算法") ", " (Lnk "sec-58" "Bellman-Ford算法") "以及" (Lnk "sec-59" "Johnson算法")
      ". Dijkstra算法更加高效, 但是它基本上是顺序的, 并且只适用于边权重非负的图. Bellman-Ford算法是一个良好的并行算法, "
      "并且适用于所有的图, 但是执行显著更多的功. Dijkstra算法和Bellman-Ford算法都是找出从单一源开始的最短路径, "
      "Johnson算法将其扩展为找出所有顶点对之间的最短路径. 它也是高度并行的.")
   (Sec "56.1" "路径权重")
   (P "考虑一个加权图" (C G = (@tup V E w)) ", 其中" $V "是顶点的集合, " $E "是边的集合, 而" (C w : E -> RR)
      "是一个将每条边映射到一个实数 (或者说权重) 的函数. 图既可以是有向的, 也可以是无向的. 为了方便起见, 如果"
      (C (@tup u v) notin E) ", 我们定义" (C (@ w u v) = inf) ".")
   ((Definition "56.1" "路径权重")
    "给定一个加权图, 我们将图中" (Term "路径的权重") "定义为沿着该路径的边的权重之和.")
   ((Example "56.1")
    "在以下的图中, 路径" (C (@seq s a b e)) "的权重是" $6 ". 路径" (C (@seq s a b s)) "的权重是" (C 10) "."
    (fig-weights $7))
   ((Definition "56.2" "最短路径和距离")
    "对于一个加权图" (C (@ G V E w)) ", 从顶点" $u "到顶点" $v "的一条" (Term "最短加权路径") ", 或者说" (Term "最短路径")
    ", 是一条从" $u "到" $v "的具有最小权重的路径. 换言之, 一条最短路径是从" $u "到" $v
    "的所有路径之中具有最小权重的那条路径. 注意可能存在多条具有相等权重的路径; 若是如此, 那么它们都是从" $u "到" $v "的最短路径."
    (P "我们将从" $u "到" $v "的" (Term "距离") ", 记作" (C (@ delta_G u v)) ", 定义为从" $u "到" $v
       "的一条最短路径的权重. 如果不存在从" $u "到" $v "的路径, 那么距离就是无穷大, 即" (C (@ delta_G u v) = inf) "."))
   (Note "历史上, 术语" (Q "最短路径") "被用作" (Q "最短加权路径") "的简短形式, 尽管术语" (Q "最短路径") "和术语" (Q "权重")
         "的使用并不一致. 一些作者使用术语" (Q "长度") "而非权重; 这种做法的缺点在于长度通常被认为是非负的.")
   ((Example "56.2")
    "在以下的图中, 从" $s "到" $e "的最短路径是" (C (@seq s a b e)) ", 权重为" $6 "."
    (fig-weights $7))
   (Para "负的边权重"
         "负的边权重对于最短路径具有重大的影响, 因为它们可能导致路径的权重变得非单调: "
         "我们可以通过给路径加上一条负权重的边来减少该路径的权重. 此外, 负权重的边允许总权重为负的环. "
         "这样的环反过来可以导致总权重为" (C - inf) "的最短路径.")
   (P "出于这些原因, 在计算最短路径时, 我们需要小心对待负的边权重. 正如我们将会发现的, 即便没有负权重的环, "
      "负的边权重也使得寻找最短路径更加困难.")
   ((Example "56.3" "负权重和环")
    "在下图中, 环" (C (@seq s a b s)) "的权重为" (C -4) ", 而环" (C (@seq s a b s a b s)) "的权重为" (C -8)
    ". 这意味着从" $s "到" $e "的最短路径的距离是" (C - inf) "."
    (fig-weights (C -7)))
   (Sec "56.2" "最短路径问题")
   (P "最短路径问题有几种不同的类型, 例如单对, 单源和全对问题.")
   ((Problem "56.1" "单对最短路径")
    "给定一个加权图" $G ", 一个源顶点" $s ", 以及一个目标顶点" $t ", " (Term "单对") "最短路径问题是要找出" $G "中从" $s
    "到" $t "的最短加权路径.")
   ((Problem "56.2" "单源最短路径 (SSSP)")
    "给定一个加权图" (C G = (@tup V E w)) "和一个源顶点" $s ", " (Term "单源最短路径 (SSSP) 问题") "是要找出从" $s "到" $V
    "中每个其他顶点的一条最短加权路径.")
   ((Problem "56.3" "全对最短路径")
    "给定一个加权图, " (Term "全对最短路径问题") "是要找出图中所有顶点对之间的最短路径.")
   ((Problem "56.4" (C (@sp (@rm "SSSP") +)))
    "考虑SSSP问题的一个变体, 其中边上的所有权重都是非负的 (即" (C w : E -> (@sp RR +)) "). 我们称其为"
    (B (C (@sp (@bf "SSSP") +)) (Em "问题")) ".")
   (Note "最短路径问题一般只要求找出所考虑的两个顶点之间可能许多条最短路径中的一条. 在一些情形下, 我们只关心距离"
         (C (@ delta_G u v)) ", 而不关心路径本身.")
   (Sec "56.3" "子路径性质")
   ((Definition "56.3" "子路径")
    "一条路径的一条" (Term "子路径") "本身是一条包含于该路径之中的路径.")
   ((Example "56.4")
    "如果" (C p = (@seq a b c e)) "是图中的一条路径, 那么以下是" $p "的一些有效的子路径:"
    (Ul (Li (C (@seq a b c e)) ",")
        (Li (C (@seq a b c)) ",")
        (Li (C (@seq b c)) ", 以及")
        (Li (C (@seq b)) ".")))
   ((Definition "56.4" "子路径性质")
    (Term "子路径性质") "陈述了关于最短路径的一个基本事实: 一条最短路径的任意子路径本身就是一条最短路径. "
    "子路径性质使得从更小的最短路径构造最短路径成为可能. 我们所知的所有高效的最短路径算法都使用了它.")
   ((Example "56.5" "子路径性质")
    "如果从Pittsburgh到San Francisco的一条最短路径经过Chicago, 那么该最短路径包含了从Pittsburgh到Chicago的最短路径, "
    "以及从Chicago到San Francisco的最短路径.")
   (Para "应用子路径性质"
         "为了看出子路径性质如何能够帮助寻找最短路径, 考虑下面展示的图" $G "."
         fig-subpath)
   (P "设一个谕示已经告诉了我们从" $s "到除了顶点" $v "之外的所有顶点的最短路径, 展示在红色方框之中. 我们想要找出到" $v "的最短路径.")
   (P "通过检视该图, 我们知道到" $v "的最短路径经过" $a ", " $b "或" $c "之一. 此外, 根据子路径性质, 我们知道到" $v
      "的最短路径由到" $a ", " $b "或" $c "之一的最短路径以及到" $v "的边构成. 因此, 我们所要做的就是在" $v
      "的入邻居之中找出使得到" $v "的距离最小化的顶点" $u ", 所谓距离即" (C (@ delta_G s u)) "加上到达" $v
      "的额外的边权重. 因此, 到" $v "的最短路径的权重是"
      (CB (@ min ((@ delta_G s a) + 3) ((@ delta_G s b) + 6) ((@ delta_G s c) + 5)) dot)
      "因此, 最短路径经过顶点" $b ", 距离为" (C 10) ", 它使得权重最小化. 我们将在Dijkstra算法和Bellman-Ford算法中都使用这一观察.")
   ((Exercise "56.5") "证明子路径性质是正确的.")
   (Solution "我们用反证法证明这个性质. 考虑一条最短路径" $p ", 设它有一条子路径" $q
             ", 其本身并不是其端点之间的最短路径. 现在将子路径" $q "替换为相同端点之间的一条最短路径. 这导致了一条比" $p "更短的路径" $p^
             ". 但是" $p "本来就是一条最短路径, 所以矛盾.")))
(define aps_p15 (append ch55 ch56))
