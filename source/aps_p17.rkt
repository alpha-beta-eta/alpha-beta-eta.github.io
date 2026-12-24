#lang racket
(provide aps_p17)
(require "aps_defs.rkt")
;vertices of the example graphs are typewriter letters
(define (tt x) (keyword-mi (if (symbol? x) (symbol->string x) x)))
(define a (tt 'a))
(define b (tt 'b))
(define c (tt 'c))
(define d (tt 'd))
(define e (tt 'e))
(define f (tt 'f))
(define heads (tt "heads"))
(define (Vs . x*) (code* `((@set ,@(map tt x*)))))
(define (Arc x y) (code* `((@tup ,(tt x) ,(tt y)))))
(define (Arcs . p*) (code* `((@set ,@(map (lambda (p) (Arc (car p) (cadr p))) p*)))))
;(Maps '(a b) ...) is {a |-> b, ...}
(define (Maps . p*)
  (code* `((@set ,@(map (lambda (p) (list (tt (car p)) '\|-> (tt (cadr p)))) p*)))))
(define nb (Msub $n (Mi "&bull;")))
(define nb^ (Msubsup $n (Mi "&bull;") $prime))
(define $II (Mi "&Iopf;"))
(define Assumption (make-unnumbered "假设" "remark"))
;figures
(define red "#ff6650")
(define green "#5fe85f")
(define orange "#ffa53d")
(define (Colored s color) (Mi s #:attr* `((mathvariant "normal") (mathcolor ,color))))
(define $H (Colored "H" "blue"))
(define $T (Colored "T" "blue"))
;fat rounded stroke through the points, used for blocks and highlights
(define (:blob color width . p*)
  `(path ((d ,(string-append
               "M " (string-join (map (lambda (p) (format "~a ~a" (n2s (car p)) (n2s (cadr p)))) p*) " L ")
               (if (null? (cdr p*)) (format " l 0.01 0") "")))
          (fill "none") (stroke ,color) (stroke-width ,(n2s width))
          (stroke-linecap "round") (stroke-linejoin "round"))))
(define (:cap x y . x*) (apply :math x y #:w 200 x*))
(define (:red x y s) (:math x y #:w 40 (Colored s "red")))
;(dots ox oy k (name x y dx dy opt ...) ...) places labelled dots, scaled by k and moved by (ox, oy)
(define (dots ox oy k . n*)
  (map (lambda (n)
         (match-define (list* s x y dx dy o) n)
         `(,s ,(+ ox (* k x)) ,(+ oy (* k y)) #:shape dot #:label ,(tt s) #:at (,dx ,dy) . ,o))
       n*))
(define (six ox oy k)
  (dots ox oy k
        '(a 40 75 -14 8) '(b 85 30 -10 -13) '(c 85 120 -13 10)
        '(d 130 75 10 15) '(e 230 30 13 -9) '(f 230 75 12 15)))
(define six-edges '((a b) (a c) (b d) (c d) (b e) (d f) (e f)))
(define (six-points ox oy k . s*)
  (define n* (six ox oy k))
  (map (lambda (s) (let ((n (assq s n*))) (list (cadr n) (caddr n)))) s*))
(define (six-blob ox oy k width . s*)
  (apply :blob red width (apply six-points ox oy k s*)))
(define plain-graph
  (graph 280 145 (six 0 0 1) six-edges))
(define (partitioned ox oy k)
  (G (six-blob ox oy k (* k 40) 'b 'a 'c)
     (six-blob ox oy k (* k 40) 'd)
     (six-blob ox oy k (* k 40) 'e 'f)
     (graph* (six ox oy k) six-edges)))
(define partition-figure
  (diagram 310 165
           (partitioned 0 5 1)
           (:red 125 14 "abc") (:red 147 122 "d") (:red 270 58 "ef")))
(define blue-arrow (lambda (x1 y1 x2 y2) (:seg x1 y1 x2 y2 #:arrow? #t #:color "blue" #:width 2)))
(define one-round-figure
  (diagram 740 180
           (partitioned 0 5 1)
           (:red 120 14 "a") (:red 147 122 "d") (:red 268 30 "e")
           (blue-arrow 270 75 330 75)
           (graph* (dots 340 5 1 '(a 20 65 -6 -14) '(e 140 25 13 10) '(d 105 105 14 8))
                   '((a e) (e d) (a d #:bend 14) (a d #:bend -14)))
           (blue-arrow 500 75 560 75)
           (graph* (dots 565 5 1 '(a 20 65 -6 -14) '(e 140 25 13 10) '(d 105 105 14 8))
                   '((a e) (e d) (a d)))
           (:cap 135 165 "划分") (:cap 420 165 "收缩") (:cap 640 165 "删除重复的边")))
(define three-rounds-figure
  (diagram 640 370
           (partitioned 0 5 1)
           (:red 120 14 "a") (:red 147 122 "d") (:red 268 58 "e")
           (:cap 135 170 "第" (C 0) "轮")
           (blue-arrow 285 60 355 60)
           (:blob red 50 '(410 45) '(485 80)) (:blob red 50 '(590 48))
           (graph* (dots 370 5 1 '(a 40 40 -10 14) '(d 115 75 0 15) '(e 220 40 2 15))
                   '((a e) (a d) (d e)))
           (:red 405 8 "a") (:red 590 10 "e")
           (:cap 490 135 "第" (C 1) "轮")
           (blue-arrow 490 155 490 210)
           (:blob red 62 '(430 275) '(550 275))
           (graph* (dots 370 5 1 '(a 60 260 0 15) '(e 180 260 0 15)) '((a e)))
           (:red 430 230 "a")
           (:cap 490 340 "第" (C 2) "轮")
           (blue-arrow 375 275 260 275)
           (graph* (dots 0 0 1 '(a 135 270 0 15)) '())
           (:cap 135 340 "第" (C 3) "轮")))
(define hexagon-figure
  (diagram 270 235
           (:blob red 44 '(62 105) '(110 48))
           (:blob red 44 '(178 48) '(212 100))
           (:blob red 44 '(110 160) '(178 160))
           (graph* (dots 0 0 1 '(a 62 105 -11 11) '(b 110 48 0 -13) '(f 178 48 8 -12)
                         '(e 212 100 13 2) '(d 178 160 0 14) '(c 110 160 0 14))
                   '((a b) (b f) (f e) (e d) (d c) (c a)))
           (:red 55 45 "a") (:red 235 45 "e") (:red 145 205 "c")))
(define matching-figure
  (diagram 620 155
           (graph* (six 0 5 1) '((a b #:width 6) (a c) (b d) (c d) (b e) (d f #:width 6) (e f)))
           (six-blob 330 5 1 34 'a 'b) (six-blob 330 5 1 34 'c)
           (six-blob 330 5 1 34 'd 'f) (six-blob 330 5 1 34 'e)
           (graph* (six 330 5 1) '((a b #:width 6) (a c) (b d) (c d) (b e) (d f #:width 6) (e f)))))
(define (coin-graph ox oy)
  (G (six-blob ox oy 1 34 'a 'b) (six-blob ox oy 1 34 'c)
     (six-blob ox oy 1 34 'd 'f) (six-blob ox oy 1 34 'e)
     (graph* (six ox oy 1)
             `((a b #:width 6 #:label ,$H #:at (-20 -12)) (a c #:label ,$T #:at (-14 8))
               (b d #:label ,$T #:at (13 -6)) (c d #:label ,$T #:at (-8 -9))
               (b e #:label ,$T #:at (0 -12)) (d f #:width 6 #:label ,$H #:at (0 24))
               (e f #:label ,$T #:at (12 0))))))
(define coin-figure (diagram 280 155 (coin-graph 0 5)))
(define cycle-figure
  (diagram 230 200
           (:blob red 34 '(80 40) '(145 40)) (:blob red 34 '(80 155) '(145 155))
           (graph* (dots 0 0 1 '(a 40 97 -14 0) '(b 80 40 -4 -14) '(f 145 40 4 -14)
                         '(e 185 97 14 0) '(d 145 155 4 14) '(c 80 155 -4 14))
                   `((a b #:label ,$T #:at (14 4)) (b f #:label ,$H #:at (0 13)) (f e #:label ,$T #:at (-14 4))
                     (e d #:label ,$T #:at (-14 -4)) (d c #:label ,$H #:at (0 -13)) (c a #:label ,$T #:at (14 -4))))))
(define edge-contraction-figure
  (diagram 640 340
           (coin-graph 0 5)
           (:cap 150 175 "第" (C 0) "轮")
           (:blob red 40 '(420 35) '(420 115)) (:blob red 34 '(550 70) '(575 18))
           (graph* (dots 0 0 1 '(a 420 35 -12 -8) '(c 420 115 -13 6) '(e 575 18 -13 -6) '(d 550 70 4 15))
                   `((a e #:label ,$T #:at (-5 -13)) (a d #:label ,$T #:at (-8 12)) (c d #:label ,$T #:at (0 14))
                     (a c #:label ,$H #:at (-11 0)) (d e #:label ,$H #:at (22 6))))
           (:cap 490 175 "第" (C 1) "轮")
           (:blob red 44 '(445 270) '(535 270))
           (graph* (dots 0 0 1 '(a 445 270 -14 0) '(d 535 270 14 0)) `((a d #:label ,$H #:at (0 -12))))
           (:cap 490 320 "第" (C 2) "轮")
           (graph* (dots 0 0 1 '(a 150 270 -14 0)) '())
           (:cap 150 320 "第" (C 3) "轮")))
(define star-figure
  (apply graph 220 200
         (let ((sat (for/list ((i 8))
                      (define t (* i pi 1/4))
                      `(,i ,(+ 110 (* 85 (cos t))) ,(+ 100 (* 85 (sin t))) #:shape dot #:label #f))))
           (list (append sat `((v 110 100 #:r 5 #:rx 5 #:ry 5 #:fill "red" #:label ,(tt 'v) #:at (-24 14))))
                 (for/list ((i 8)) `(v ,i))))))
(define (seven ox centers?)
  (define (p s x y center?)
    (if (and centers? center?)
        `(,s ,(+ ox x) ,y #:rx 4 #:ry 4 #:fill "white" #:label #f)
        `(,s ,(+ ox x) ,y #:shape dot #:label #f)))
  (list (p 'tl 55 25 #f) (p 'tr 125 25 #f) (p 'l 20 83 #t) (p 'm 90 83 #f)
        (p 'r 160 83 #t) (p 'bl 55 138 #f) (p 'br 125 138 #f)))
(define cut-edges '((tl m) (l m) (bl m) (m tr) (bl br)))
(define star-edges '((l tl) (l bl) (r tr) (r m) (r br)))
(define two-stars-figure
  (diagram 700 235
           (graph* (seven 0 #f) (append cut-edges star-edges))
           (:cap 90 180 "一个图")
           (:blob red 12 '(290 25) '(255 83) '(290 138))
           (:blob green 12 '(360 25) '(395 83) '(360 138)) (:blob green 12 '(395 83) '(325 83))
           (graph* (seven 235 #t) (append cut-edges star-edges))
           (:cap 325 180 "它的两个星 (高亮显示)")
           `(path ((d "M 545 5 C 600 0 600 45 575 55 C 550 65 550 100 575 110 C 600 125 585 160 545 158 C 480 150 480 15 545 5 Z")
                   (fill ,red) (stroke "none")))
           `(path ((d "M 595 5 C 660 5 690 50 685 90 C 680 140 640 170 605 155 C 585 140 600 125 580 108 C 550 95 550 72 580 62 C 610 45 580 25 595 5 Z")
                   (fill ,green) (stroke "none")))
           (graph* (seven 490 #t)
                   (append cut-edges (map (lambda (x) (append x '(#:dashed? #t))) star-edges)))
           (:cap 580 180 "相应的星划分.") (:cap 580 201 "实线边是割边.") (:cap 580 222 "虚线边是内部边.")))
(define (five ox)
  (dots ox 15 1 '(a 20 65 -2 15) '(c 75 20 0 -14) '(d 140 20 0 -14) '(b 75 110 0 15) '(e 140 110 0 15)))
(define (coins ox)
  (G (:math (+ ox 40) 80 $H) (:math (+ ox 57) 21 $T) (:math (+ ox 158) 21 $T)
     (:math (+ ox 57) 140 $H) (:math (+ ox 158) 140 $T)))
(define star-partition-figure
  (diagram 740 200
           (graph* (five 0) '((a c) (a b) (c d) (c b) (c e) (d e) (b e)))
           (coins 0) (:cap 90 185 "掷硬币")
           (blue-arrow 185 80 245 80)
           (:blob red 18 '(280 80)) (:blob orange 18 '(400 35))
           (:blob green 14 '(335 35) '(335 125) '(400 125))
           (graph* (five 260) '((a c) (a b) (c d) (c b #:arrow? #t #:width 2) (c e) (d e) (e b #:arrow? #t #:width 2)))
           (coins 260) (:cap 350 185 "选择星")
           (blue-arrow 445 80 505 80)
           (:oval 538 86 25 31 #:fill red #:color "none") (:oval 660 30 24 28 #:fill orange #:color "none")
           `(path ((d "M 575 14 C 588 -2 622 0 620 30 C 622 75 690 110 695 135 C 690 165 610 170 582 155 C 565 130 565 40 575 10 Z")
                   (fill ,green) (stroke "none")))
           (graph* (five 520) '((a c) (a b) (c d) (c b) (c e) (d e) (b e)))
           (:cap 620 185 "所得的划分")))
(define (two-row-map n1 n2 x y)
  (Div #:attr* `((id ,(string-append "eq-" n1)))
       (MBL (Mtable (Mtr (Mtd (Mtext (format "(~a)" n1)))) (Mtr (Mtd (Mtext (format "(~a)" n2)))))
            (: (Mo "(" #:attr* '((form "prefix")))
               (Mtable #:attr* '((columnalign "left")) (Mtr (Mtd x (Mo ","))) (Mtr (Mtd y)))
               (Mo ")" #:attr* '((form "postfix")))))))
(define edge-set
  (list
   (Aligned "right center left"
            ((V) (=) (,(Vs 'a 'b 'c 'd 'e 'f)))
            ((E) (=)
             (,(let ((r1 '((a b) (b a) (b d) (b e) (e b) (d b) (a c)))
                     (r2 '((c a) (c d) (d c) (d f) (f d) (e f) (f e))))
                 (define (row p*) (add-between (map (lambda (p) (apply Arc p)) p*) (Mo ",")))
                 (: (Mo "{" #:attr* '((form "prefix")))
                    (Mtable #:attr* '((columnalign "left") (rowspacing "0.2em"))
                            (Mtr (apply Mtd (append (row r1) (list (Mo ",")))))
                            (Mtr (apply Mtd (row r2))))
                    (Mo "}" #:attr* '((form "postfix"))))))))
   "{译注: 原文的列表中" (Arc 'd 'f) "重复出现了两次, 这里去掉了一次.}"))
(define contract-edges
  (C E^ = (@cur (@tup (@ix P u) (@ix P v)) : (@tup u v) elem E \| (@ix P u) != (@ix P v))))
(define ch60
  (list
   (PartH "XVI" "图收缩及其应用")
   (Ch "60" "引论")
   (Para "概览"
         "在之前的章中, 我们所涵盖的主要是在顺序算法的背景下发展出来的用于解决图上问题的技术. "
         "我们考虑过的算法有一些是并行的, 而其他的则不是. 例如, 我们看到" (Lnk "sec-54" "BFS")
         "具有一些并行性, 因为每一层都可以并行地探索, 但是" (Lnk "sec-55" "DFS") "没有并行性. "
         (Lnk "sec-57" "Dijkstra算法") "没有并行性, 但是" (Lnk "sec-58" "Bellman-Ford算法") "和"
         (Lnk "sec-59" "Johnson算法") "有充足的并行性.")
   (P "在本书的这一部分, 我们涵盖" (Q "图收缩") "技术. 这一技术是专门为用于并行算法而设计的, "
      "它允许对于某些图问题获得多重对数的跨度. 本章呈现图收缩的概览. 接下来的章呈现图收缩的两种特化, 即"
      (Lnk "sec-61" "边收缩") "和" (Lnk "sec-62" "星收缩") ", 并将该技术应用于" (Lnk "sec-63" "图连通性") ".")
   (Sec "60.1" "预备知识")
   (Note "这里以及后续关于图收缩的章的材料依赖于背景部分中"
         (Lnk "sec-6" "关于图论的那一章") "所引入的图的术语.")
   ((Definition "60.1" "图划分")
    "给定一个图" $G ", " $G "的一个" (Term "图划分") "是一集图"
    (CB H_0 = (@tup V_0 E_0) cm ... cm (@sb H (k - 1)) = (@tup (@sb V (k - 1)) (@sb E (k - 1))) cm)
    "满足" (C (@set V_0 "…" (@sb V (k - 1)))) "是" $V "的一个集合划分, 并且"
    (C H_0 cm ... cm (@sb H (k - 1))) "是" $G "的相对于" (C V_0 cm ... cm (@sb V (k - 1))) "的"
    (Lnk "def-6.19" "顶点诱导子图") "."
    (P "我们将每个子图" (C H_i) "称为" $G "的一个" (Term "块") "或" (Term "部分") "."))
   ((Definition "60.2" "内部边和割边")
    "给定一个图" (C G = (@tup V E)) "的一个划分"
    (C H_0 = (@tup V_0 E_0) cm ... cm (@sb H (k - 1)) = (@tup (@sb V (k - 1)) (@sb E (k - 1))))
    ", 我们定义两种边: 内部边和割边. {译注: 原文此处" (C (@sb V (k - 1))) "写作" (C (@sb V k_1)) ", 应为笔误.}"
    (Ul (Li "我们称一条边" (C (@set v_1 v_2)) "是一条" (Term "内部边") ", 如果" (C v_1 elem V_i) "且"
            (C v_2 elem V_i) ". 注意" (C (@set v_1 v_2) elem E_i) ".")
        (Li "我们称一条边" (C (@set v_1 v_2)) "是一条" (Term "割边") ", 如果" (C v_1 elem V_i) "且"
            (C v_2 elem V_j) "且" (C i != j) ".")))
   ((Exercise "60.1")
    "划分一个图的一种方式是令每个连通分量成为一个块. 在这样的划分中, 内部边和割边是什么?")
   (Solution "划分之间没有割边. 图的所有边都是内部边.")
   ((Definition "60.3" "划分映射")
    "我们有时用一个元组来描述一个图划分, 其由以下构成"
    (Ol (Li "一个由块的标签构成的集合, 以及")
        (Li "一个" (Term "划分映射") ", 其将每个顶点映射至它的块的标签."))
    "标签可以任意选择, 但是使用一个块内的某个顶点作为该块的代表, 通常在概念上和计算上都更容易.")
   ((Example "60.1")
    "顶点" (Vs 'a 'b 'c 'd 'e 'f) "的划分"
    (C (@set ,(Vs 'a 'b 'c) ,(Vs 'd) ,(Vs 'e 'f))) "定义了三个块, 即相应的"
    (Lnk "def-6.19" "顶点诱导子图") "."
    partition-figure
    (P "边" (Vs 'a 'b) ", " (Vs 'a 'c) "和" (Vs 'e 'f) "是内部边, 而边" (Vs 'c 'd) ", " (Vs 'b 'd) ", "
       (Vs 'b 'e) "和" (Vs 'd 'f) "是割边.")
    (P "通过给块贴上标签" (tt "abc") ", " d "和" (tt "ef") ", 我们可以用以下的划分映射来刻画该图划分:")
    (two-row-map "60.1" "60.2" (Vs "abc" "d" "ef")
                 (Maps '(a "abc") '(b "abc") '(c "abc") '(d d) '(e "ef") '(f "ef")))
    (P "我们可以选择一个代表顶点, 而不是给每个块指派一个新鲜的标签. 例如, 通过选取" a ", " d "和" e
       "作为代表, 我们可以使用以下的划分映射来表示上面的划分")
    (two-row-map "60.3" "60.4" (Vs 'a 'd 'e)
                 (Maps '(a a) '(b a) '(c a) '(d d) '(e e) '(f e))))
   (Sec "60.2" "图收缩")
   (P "图收缩是一种用于并行地计算图的性质的" (Lnk "sec-27" "收缩技术")
      ". 作为一种收缩技术, 它被用来解决一个问题实例, 办法是将其归约为同一问题的一个更小的实例.")
   (P "图收缩在并行算法设计中扮演着重要的角色, 因为分而治之可能难以高效地应用于图问题. "
      "分而治之技术通常要求以平衡的方式将图划分为更小的图, 使得割边的数目最小化. "
      "因为图可以是高度不规则的, 它们可能难以划分. 事实上, 图划分问题一般是NP难的.")
   (Para "商图"
         "图收缩背后的关键想法是将输入图收缩为一个更小的" (Term "商图")
         ", 在商图上解决问题, 然后使用这个解来构造输入图的解. "
         "我们可以按照如下方式将这一技术刻画为一种归纳的算法设计技术.")
   ((Definition "60.4" "图收缩技术")
    "图收缩技术具有一个基本情形和一个归纳情形. 归纳步骤的每次应用被称为图收缩的一" (Term "轮")
    ". 在一次图收缩中, 轮被不断重复, 直到图很小为止, 例如图没有剩余的边."
    (P (B "基本情形: ") "如果图很小 (例如, 它没有边), 那么就计算所期望的结果.")
    (P (B "归纳情形: "))
    (Ul (Li (B "收缩步骤: ") "将图收缩为一个更小的商图."
            (Ul (Li "将图划分为块.")
                (Li "将每个块收缩为单个超顶点.")
                (Li "丢弃内部边.")
                (Li "将割边重新路由至相应的超顶点.")))
        (Li (B "递归步骤: ") "递归地对于商图解决该问题.")
        (Li (B "展开步骤: ") "通过使用商图的结果, 计算输入图的结果.")))
   ((Example "60.2")
    "一轮图收缩:"
    one-round-figure
    "在三轮之内将一个图收缩为单个顶点:"
    three-rounds-figure)
   (Para "商图的构造"
         "为了构造一个商图, 我们用一个顶点来表示划分中的每个块, 我们称之为" (Term "超顶点") ". 然后, 我们将图的边"
         (Q "映射") "到商图. 考虑图中的每条边" (C (@tup u v)) "."
         (Ul (Li "如果该边是一条内部边, 那么我们跳过该边.")
             (Li "如果该边是一条割边, 那么我们在代表包含" $u "和" $v "的块的超顶点之间创建一条新的边.")))
   (P "因为两个块之间可以有许多割边, 所以这种方法可能会在两个超顶点之间创建多条边. "
      "我们可以移除重复的边, 也可以将它们留在图中, 在后一种情形下我们就是在处理多重图. "
      "两种方法各有好处, 取决于应用, 其中一种可能会比另一种更可取.")
   (Important "图收缩由一个图划分引导, 其导致了诸顶点不相交的块. 因此, 在商图的构造过程中, "
              "图中的每个顶点都被映射至商图中的一个唯一的顶点.")
   (Para "应用图收缩"
         "图收缩技术的最终目标是在每一轮收缩中将图的大小减少一个常数比例 (可能是在期望意义上). "
         "取决于所感兴趣的图, 可以使用许多不同的图划分技术来达成这一目标. 正如所描述的那样, "
         "图收缩技术对于所使用的图划分的种类而言是泛型的. 在接下来的关于" (Lnk "sec-61" "边收缩") "和"
         (Lnk "sec-62" "星收缩") "的章中, 我们考虑两种技术, 即边划分和星划分, 以及由此产生的图收缩算法.")))
(define half (C (@frac 1 2)))
(define ch61
  (list
   (Ch "61" "边收缩")
   (P "本章描述边划分和边收缩. 边收缩是图收缩的一个实例, 其中被收缩的块对应于边.")
   (Sec "61.1" "边划分")
   ((Definition "61.1" "边划分")
    "一个" (Term "边划分") "是一个" (Lnk "def-60.1" "图划分")
    ", 其中每个块要么是单个顶点, 要么是由一条边连接起来的两个顶点.")
   ((Example "61.1")
    "一个边划分的例子, 其中每个块都由两个顶点和它们之间的一条边构成."
    hexagon-figure)
   ((Exercise "61.1")
    "给出一个例子图, 其边划分总是包含一个由单个顶点构成的块.")
   (Solution "任何具有孤立顶点 (即没有关联边的顶点) 的图都可以.")
   (Para "边划分和顶点匹配"
         "寻找一个图的边划分与寻找一个独立边集或者说顶点匹配的问题紧密相关. "
         "一个图中的顶点匹配是边的一个子集, 其中的边并不共享端点, 即没有两条边关联于相同的顶点. "
         "我们可以从一个顶点匹配构造一个边划分, 办法是为匹配中的每条边构造一个块, "
         "并将所有剩余的顶点放置到它们自己的单元素块之中.")
   ((Definition "61.2" "顶点匹配")
    "一个无向图" (C G = (@tup V E)) "的一个" (Term "顶点匹配") "是边的一个子集" (C M subseteq E)
    ", 满足" $M "中没有两条边关联于相同的顶点. 换言之, " $M "中的每个顶点的度至多为" $1 "."
    (P "寻找一个图的最大的顶点匹配的问题被称为" (Term "最大顶点匹配") "问题."))
   (Para "用于最大顶点匹配的算法"
         "最大顶点匹配是一个被充分研究的问题, 人们已经提出了许多算法, 包括一个可以在"
         (C (@ O ((@sqrt (@abs V)) i* (@abs E)))) "的功内解决该问题的算法.")
   ((Example "61.2" "顶点匹配")
    "一个图的一个顶点匹配 (高亮的边) 以及相应的块."
    matching-figure
    "该顶点匹配定义了四个块 (圈起来的), 其中两个由匹配中的边" (Vs 'a 'b) "和" (Vs 'd 'f)
    "定义, 而另外两个是未匹配的顶点" c "和" e ".")
   (Note "对于边收缩, 我们并不需要一个最大匹配, 而只需要一个足够大的匹配.")
   ((Algorithm "61.3" "贪心顶点匹配")
    "我们可以使用一个贪心算法来构造一个顶点匹配, 办法是迭代诸边, 同时维护一个初始为空的匹配" $M
    ". 该贪心算法考虑每条边, 并按照如下方式进行:"
    (Ul (Li "如果" $M "中还没有边关联于该边的端点, 那么算法将该边添加到" $M "之中,")
        (Li "否则, 算法将该边扔掉.")))
   ((Exercise "61.2") "贪心顶点匹配算法是否总是返回一个最大顶点匹配?")
   (Solution "否.")
   ((Exercise "61.3") "证明贪心算法找到的解与最优解相差不超过两倍.")
   ((Exercise "61.4") "贪心算法是并行的吗?")
   (Solution "贪心算法是顺序的, 因为每个决定都依赖于之前的决定.")
   (Para "随机化的打破对称"
         "为了并行地寻找一个" (Lnk "def-61.2" "顶点匹配") ", 我们想要在每个顶点处独立于其他顶点作出局部且并行的决定. "
         "一种可能是让每个顶点任意地但是以某种确定性的方式选择它的一个邻居. 这样的选择可以并行地作出, "
         "但是有一个问题: 多个顶点可能会选择同一个顶点来匹配.")
   (P "因此, 我们需要一种方式来" (Em "打破") "当两个顶点试图与同一个顶点匹配时所产生的" (Em "对称")
      ". 为此, 我们可以使用随机化. 存在几种不同的使用随机化的方式, 但是它们本质上都是相同的, "
      "并且产生相差一个常数因子的相同的界.")
   ((Algorithm "61.4" "并行顶点匹配")
    "为了计算一个顶点匹配, " (Term "并行顶点匹配算法") "并行地为每条边掷一枚硬币. 然后, 如果边" (C (@tup u v))
    "的硬币掷出正面, 并且关联于" $u "和" $v "的所有边都掷出反面, 那么算法就选择该边并将" $u "和" $v "匹配起来.")
   ((Example "61.3" "并行顶点匹配")
    "并行顶点匹配算法的一次运行的例子."
    coin-figure)
   ((Exercise "61.5")
    "证明该算法产生一个顶点匹配, 即它保证一个顶点至多与一个其他的顶点匹配.")
   (SSec "61.1.1" "并行边划分的分析")
   (P "我们分析并行的" (Lnk "alg-61.4" "边划分算法")
      "在选择由尽可能多的边块 (等价地, 尽可能少的单元素块) 构成的匹配方面的有效性. 我们首先考虑环图, 然后考虑一般的图.")
   (SSSec "61.1.1.1" "环图")
   (Para "选择环中一条边的概率"
         "我们想要确定在一个环中一条边被选择的概率, 其中每个顶点恰好有两个邻居. "
         "因为硬币是独立且随机地掷出的, 并且每个顶点的度为二, 所以一条边选得正面并且它的两条相邻边选得反面的概率是"
         (C ,half cdot ,half cdot ,half = (@frac 1 8)) ".")
   ((Example "61.4" "一个环的边划分")
    "一个由单个环构成的图."
    cycle-figure
    "每条边掷一枚硬币, 其要么是正面 (" (C H) ") 要么是反面 (" (C T)
    "). 我们选择一条边, 如果它掷出正面, 并且关联于其端点的所有其他边都是反面. 在这个例子中, 边"
    (Vs 'c 'd) "和" (Vs 'b 'f) "被选择.")
   (Para "所选择的边的期望数目"
         "为了分析在期望意义上所选择的边 (块) 的数目, 令" (C R_e) "是一个指示随机变量, 其代表" $e
         "是否被选择, 也就是说, 如果" $e "被选择, 那么" (C R_e = 1) ", 否则为" $0
         ". 回忆一下, 指示随机变量的期望等同于其具有值" $1 " (真) 的概率. 因此, 我们有"
         (C (@E R_e) = 1 / 8) ". 于是, 对于所有的边求和, 我们得出所选择的边的期望数目是" (C (@frac m 8))
         " (注意, 在一个环图中" (C m = n) "). 因此, 我们得出在期望意义上, 边的一个常数比例"
         (C (@par (@frac 1 8))) "被选择成为它们自己的块.")
   ((Exercise "61.6") "修改该算法以改进所选择的边的期望数目.")
   (Para "改进期望"
         "存在几种改进所选择的边的数目的方式. 一种方式是让每个顶点选取它的一个邻居, 并且选择一条边"
         (C (@tup u v)) ", 如果它被" $u "和" $v "两者都选取. 在环的情形下, 这将所选择的边的期望数目增加到"
         (C (@frac m 4)) ".")
   (P "另一种方式是令每条边在某个范围内选取一个随机数, 然后选择一条边, 如果它是局部最大值, "
      "即它在所有关联于其端点的边之中选取了最高的数. 这将所选择的边的期望数目增加到" (C (@frac m 3)) ".")
   (SSSec "61.1.1.2" "星图")
   (Para "边划分的局限"
         "尽管我们的边划分算法在环图上运作得相当好, 但是它对于任意的图运作得并不好. 问题在于, 在一个边划分中, "
         "关联于一个顶点的边只有一条可以是它自己的块. 因此, 如果存在一个度很高的顶点, 那么它的边只有一条可以被选择. "
         "星图是这种图的典范例子, 尽管还存在许多其他的例子.")
   ((Definition "61.5" "星图")
    "一个" (Term "星图") (C G = (@tup V E)) "是一个无向图, 其具有"
    (Ul (Li "一个" (Term "中心") "顶点" (C v elem V) ", 以及")
        (Li "一个边的集合" $E ", 其将" $v "直接连接到其余的被称为" (Term "卫星") "的顶点, 即"
            (C E = (@cur (@set v u) : u elem V setminus (@set v))) ".")))
   ((Example "61.5")
    "以下是星图:"
    (Ul (Li "单个顶点, 以及")
        (Li "单条边.")))
   (Sec "61.2" "边收缩")
   ((Algorithm "61.6" "并行边收缩")
    "并行边收缩算法是" (Lnk "def-60.4" "图收缩技术") "的一个特化, 其使用并行的" (Lnk "alg-61.4" "顶点匹配算法")
    "来划分图以进行收缩.")
   ((Example "61.6" "边收缩")
    "一个并行边收缩的例子的图示."
    edge-contraction-figure)
   (Para "边收缩的分析"
         (Lnk "sec-61.1.1.1" "边划分的分析") "确立了, 使用边划分, 如果图是一个环, 那么我们能够在期望意义上选择"
         (C (@frac 1 8)) "的边作为它们自己的块. 因此, 在一轮收缩之后, "
         "一个环中的顶点和边的数目减少一个期望的常数比例.")
   (P "在" (Lnk "sec-35" "随机化算法那一章") "中, 我们表明如果一个算法的每一轮都在期望意义上将大小减少一个常数比例, "
      "并且如果诸轮中的随机选择是独立的, 那么该算法将以高概率在" (C (@ O (lg n))) "轮之内完成. 回忆一下, "
      "我们需要做的只是将各轮之间剩余的期望比例相乘, 然后使用Markov不等式来表明, 在某个" (C k lg n)
      "轮之后, 问题的大小至少为" $1 "的概率是非常小的. 对于一个环图, 这一技术导致了一个用于图收缩的具有线性的功和"
      (C (@ O ((@sp lg 2) n))) "的跨度的算法.")
   (Para "对于星图的分析"
         "边收缩在其他的图 (例如星图) 上运作得相当差, 并且可能导致一个具有许多单元素块的划分. "
         "这是因为在一个边划分中, 关联于一个顶点的边只有一条可以是它自己的块 (" (SecRef "61.1.1.2")
         "), 从而导致一个糟糕的收缩比. 因此, 边收缩对于一般的图而言并不有效.")))
(define ch62
  (list
   (Ch "62" "星收缩")
   (P "本章涵盖星划分和星收缩, 这是一种用于一般的图的高效且并行的" (Lnk "def-60.4" "图收缩技术") ".")
   (Sec "62.1" "星划分")
   (P "在一个" (Lnk "def-61.1" "边划分") "中, 如果关联于一个顶点" $v "的一条边被选择为一个块, 那么关联于" $v
      "的其他边都不能是它们自己的块. 这限制了边划分技术的有效性, 因为它不能显著地收缩具有度很高的顶点的图. "
      "在本节中, 我们描述另一种技术, 星划分, 它没有这种局限.")
   ((Definition "62.1" "星划分")
    "一个图" $G "的一个" (Term "星划分") "是" $G "的一个划分, 其中每个块都是相对于一个" (Lnk "def-61.5" "星图")
    "的顶点诱导子图.")
   ((Example "62.1")
    "考虑具有中心" $v "和八个卫星的星图."
    star-figure
    (Ul (Li "由整个图构成的划分是一个星划分, 其中唯一的块就是由该星图诱导的图自身.")
        (Li "每个块都是一个孤立顶点的划分是一个星划分, 因为每个块都是单个顶点的顶点诱导子图, 而单个顶点是一个星.")))
   ((Example "62.2")
    "考虑下面左侧所示的图. 为了划分这个图, 我们首先找到两个不相交的星, 它们被高亮显示. "
    "每个星诱导一个块, 其由该星的顶点以及图的相应的边构成. 这两个块构成了该图的一个星划分. "
    "注意在一个星划分中, 一个块可能并不是一个星."
    two-stars-figure)
   (Para "构造一个星划分 (顺序)"
         "我们可以顺序地构造一个星划分, 办法是按照如下方式迭代地添加星, 直到顶点耗尽."
         (Ul (Li "从图中选择一个任意的顶点" $v ", 并令" $v "为一个星的中心.")
             (Li "将图中" $v "的所有邻居作为卫星附上.")
             (Li "从图中移除" $v "及其卫星.")))
   (Para "计算一个星划分 (并行)"
         "我们可以并行地构造一个星划分, 办法是为每个顶点作出局部的独立决定, 并使用随机化来打破对称. "
         "一种方法按照如下方式进行."
         (Ul (Li "为每个顶点掷一枚硬币.")
             (Li "如果一个顶点掷出正面, 那么它成为一个星的中心.")
             (Li "如果一个顶点掷出反面, 那么有两种情形."
                 (Ul (Li "该顶点有一个掷出正面的邻居. 在这种情形下, 该顶点选择这个邻居 (任意地打破平局) 并成为一个卫星.")
                     (Li "该顶点没有掷出正面的邻居. 在这种情形下, 该顶点成为一个中心.")))))
   (P "注意如果一个顶点没有邻居 (它是" (Q "孤立") "的), 那么它将总是成为一个中心.")
   ((Definition "62.2" "孤立顶点")
    "我们称一个顶点在一个图中是" (Term "孤立的") ", 如果它没有邻居.")
   (Note "星划分的" (Lnk "sec-62.1" "并行方法")
         "并不是最优的, 因为它可能并不总是创建最小数目的星. 这对于我们来说是可以接受的, "
         "因为我们只需要将图的大小减少某个常数因子.")
   ((Example "62.3" "随机化的星划分")
    "下面的例子说明了我们可以如何使用上面描述的并行星划分算法来划分一个图. 掷出正面的顶点" a "和" b
    "成为中心. 掷出反面的顶点" c "和" e "试图通过在它们的邻居之中寻找一个中心来成为卫星, 并任意地打破平局. "
    "如果一个顶点没有是中心 (掷出正面) 的邻居, 那么它成为一个单元素的星 (例如, 顶点" d ")."
    (P "所得的星划分有三个星: 具有中心" a "的星 (没有卫星), 具有中心" b "的星 (有两个卫星), 以及单元素的星" d
       ". 因此, 该星划分产生了三个块, 它们由每个星诱导的子图定义.")
    star-partition-figure)
   ((Algorithm "62.3" "并行星划分")
    "为了刻画星划分算法, 我们需要一个随机性的来源. 我们假定每个顶点都可以访问一次随机的掷硬币"
    (CB ,heads v : V times ZZ -> BB cm)
    "对于这次划分, 如果顶点" $v "掷出正面, 那么它返回" (C true) ", 否则返回假."
    (P "函数" (C starPartition) " (其伪代码在下面给出) 接受一个图和一个轮数作为参数, 并返回一个图划分, "
       "其由一个中心的集合以及一个从所有顶点到中心的划分映射刻画.")
    (P "该算法首先为每个顶点掷一枚硬币, 并选择从反面指向正面的边" -- "这给出了边的集合" (C TH)
       ". 在这个边的集合中, 可以有多条边来自同一个非中心. 既然我们想要为每个卫星选择一个中心, 我们在第"
       (C 6) "行移除重复, 办法是创建一个单元素表的集合并将它们合并起来, 这为每个卫星选择一个中心. "
       "这就完成了卫星及其中心的选择.")
    (P "接下来, 算法将中心的集合确定为所有的非卫星顶点. 为了完成这个过程, 算法将每个中心映射至其自身 (第" (C 10)
       "行). 这些操作实际上将未匹配的非中心提升为中心, 形成单元素的星, 并将所有的中心与其自身匹配. 最后, "
       "算法通过合并卫星和中心的映射来构造" (Lnk "def-60.3" "划分映射") ".")
    (Prog #:n #t
          (0 starPartition G = (@tup V E) =)
          (1 let)
          (2 "(* 寻找从卫星到中心的弧. *)")
          (2 TH = (@cur (@tup u v) elem E \| neg (@par ,heads u) ^^ (@par ,heads v)))
          (2 "(* 划分映射: 卫星映射至中心 *)")
          (2 P_s = ,(Munder (Mo "&bigcup;") (C (@tup u v) elem TH)) (@cur u \|-> v))
          (2 "(* 中心是非卫星顶点 *)")
          (2 V_c = V setminus (@ domain P_s))
          (2 "(* 将中心映射至其自身 *)")
          (2 P_c = (@cur u \|-> u : u elem V_c))
          (1 in)
          (2 (@tup V_c (P_s union P_c)))
          (1 end)))
   (Note "大多数机器并没有真正的随机性来源, 因此函数" (C (@it "heads"))
         "通常用一个伪随机数生成器或者一个好的散列函数来实现.")
   (P "在该算法中, 第" (C 6) "行创建了一个单元素表的集合并将它们合并起来. "
      "这可以按照如下方式使用集合和表来实现."
      (Aligned "left left"
               (((@it "Set.reduce")) ((@par (@it "Table.union") (@par lambda (@tup x y) dot x))))
               (() (empty))
               (() ((@cur (@cur u \|-> v) : (@tup u v) elem TH))))
      "注意我们提供给" (C (@it "union")) "操作一个函数, 其选择两种可能中的第一种; "
      "这是一个任意的选择, 我们本可以偏向第二种.")
   ((Example "62.4")
    "考虑下面的图以及随机的掷硬币."
    star-partition-figure
    "在这个例子上, 星划分算法按照如下方式进行. 首先, 它计算"
    (CB TH = ,(Arcs '(c a) '(c b) '(e b)) cm)
    "即从卫星到中心的边. 现在, 它将每条边转换为一个单元素表, 并将所有的表合并为一个表, "
    "这个表将成为划分映射的一部分:"
    (CB P_s = ,(Maps '(c b) '(e b)) dot)
    "注意边" (Arc 'c 'a) "已经被移除了, 因为在合并诸表时, 我们对于定义域中的每个键只选择一个元素. "
    "现在, 对于所有剩余的顶点" (C V_c = V setminus (@ domain P_s) = ,(Vs 'a 'b 'd)) ", 我们将它们映射至其自身, 给出:"
    (CB P_c = ,(Maps '(a a) '(b b) '(d d)) dot)
    (C P_c) "中的顶点是中心. 最后, 我们合并" (C P_s) "和" (C P_c) "以获得划分映射"
    (CB P_s union P_c = ,(Maps '(a a) '(b b) '(c b) '(d d) '(e b)) dot)
    "{译注: 原文此例中的" (C (@ domain P_s)) "写作" (C (@ domain P)) ", "
    (Q "合并" (C P_s) "和" (C P_c)) "中的" (C P_s) "也写作" (C P) ", 应为笔误.}")
   (Para "实现"
         "设我们被给予了一个具有" $n "个顶点和" $m "条边的可枚举图. 我们可以使用" (Lnk "sec-52.3.1" "边集表示")
         "来表示该图, 并用序列来表示集合. 这意味着我们有一个顶点的序列和一个边的序列.")
   (P "如下面的伪代码所示, 这种表示使得" (Lnk "alg-62.3" "星划分算法")
      "能够有一个相对干净的实现. 该实现遵循算法的伪代码, 但是能够通过使用序列的" (C inject)
      "操作来紧凑地计算卫星和中心. 该实现首先构造一个顶点序列" (C V^) ", 其中每个顶点都映射至其自身. 然后, "
      "它构造一个由" (Q "更新") "构成的序列" (C TH) ", 这些更新从掷出正面的顶点写入掷出反面的顶点, 并将"
      (C TH) "注入到顶点序列" (C V^) "之中. 所得的序列" $P "将每个掷出反面的顶点映射至一个中心, "
      "如果该顶点有一个掷出正面的邻居的话. 序列" $P "确保一个掷出正面的顶点不受注入的影响, 例如, 如果顶点" $i
      "掷出了正面, 那么" (C (@ix P i) = i) ". 因此, 我们可以通过对于" $P "进行过滤来计算中心的集合, 并使用序列" $P
      "来一并表示卫星和中心的划分映射."
      (Prog
       (0 starPartition (@par G = (@tup V E)) =)
       (1 let)
       (2 V^ = (@ang j : 0 <= j < (@abs V)))
       (2 TH = (@ang (@tup u v) elem E \| neg (@par ,heads u) ^^ (@par ,heads v)))
       (2 P = (@it "Seq.inject") V^ TH)
       (2 V_C = (@ang j elem P \| (@ix P j) = j))
       (1 in (@tup V_C P) end)))
   (Reminder #:t "边集表示"
             "一个图的边集表示由一个顶点的集合和一个边的集合构成, 其中每条无向边都用两条弧来表示, 每个方向一条.")
   ((Example "62.5")
    "一个无向图的边集表示如下所示."
    plain-graph
    (apply Span edge-set))
   (SSec "62.1.1" "星划分的分析")
   ((Theorem "62.1" "星划分的代价")
    "基于序列的基于数组的代价规格, 对于一个具有" $n "个顶点和" $m "条边的图, " (C starPartition) "的代价是"
    (CB (@ O (n + m)))
    "的功和"
    (CB (@ O (lg n)))
    "的跨度.")
   ((Exercise "62.1") "证明该定理.")
   (Para "卫星的数目"
         "让我们也来界定由" (C starPartition) "找到的卫星的数目. 首先注意到在卫星和由算法计算的集合" (C P_s)
         "之间存在一个一一映射. 以下引理确立了在一个具有" $n "个非孤立顶点的图上, 卫星的数目在期望意义上至少为"
         (C n / 4) ". 正如我们将看到的, 这意味着我们可以使用星划分来以对数的跨度执行图收缩.")
   ((Lemma "62.2" "卫星的数目")
    "对于一个具有" nb "个非孤立顶点的图" $G ", 在一次以任意" $i "进行的" (C starPartition (@tup G i))
    "调用中, 卫星的期望数目至少为" (C ,nb / 4) ".")
   (Proof "对于任意的顶点" $v ", 令" (C H_v) "为顶点" $v "掷出正面的事件, " (C T_v) "为它掷出反面的事件, 而"
          (C R_v) "为" (C v elem (@ domain P_s)) " (即它是一个卫星) 的事件. {译注: 原文此处写作" (C (@ domain P))
          ", 应为笔误, 因为划分映射" $P "的定义域是所有的顶点.} 考虑任意的非孤立顶点"
          (C v elem (@ V G)) ". 根据定义, 我们知道一个非孤立顶点" $v "至少有一个邻居" $u ". 所以, 我们知道"
          (C T_v ^^ H_u) "可以推出" (C R_v) ", 因为如果" $v "是反面而" $u "是正面, 那么" $v "必然要么加入" $u
          "的星, 要么加入某个其他的星. 因此, " (C (@P R_v) >= (@P T_v) i* (@P H_u) = 1 / 4)
          ". 根据期望的线性, 卫星的期望数目是"
          (Calc (list (C (@E (@sum (v : v "&nbsp;非孤立")) ,$II (@set R_v))) (C =)
                      (C (@sum (v : v "&nbsp;非孤立")) (@E ,$II (@set R_v))) #f)
                (list #f (C >=) (C ,nb / 4) #f))
          "最后的不等式成立是因为我们有" nb "个非孤立顶点, 并且因为一个指示随机变量的期望等于它取值" $1 "的概率.")
   (Sec "62.2" "星收缩")
   ((Definition "62.4" "星收缩")
    (Term "星收缩") "是图收缩的一个实例, 其使用星划分来收缩图.")
   ((Algorithm "62.5" "星收缩")
    "下面的伪代码给出了一个高阶的星收缩算法. 该算法接受图" $G "和两个函数作为参数:"
    (Ul (Li (C base) "函数刻画了基本情形中的计算, 以及")
        (Li (C expand) "函数从商图计算更大的图的结果."))
    (P "在基本情形中, 图不包含边, 于是函数" (C base) "在顶点集上被调用.")
    (P "在递归情形中, 图通过对于" (Lnk "alg-62.3" "星划分") "的一次调用 (第" (C 6)
       "行) 而被划分, 其返回 (中心) 超顶点的集合" (C V^) "以及" $P ", 即将每个" (C v elem V) "映射至一个"
       (C v^ elem V^) "的" (Lnk "def-60.3" "划分映射") ". 集合" (C V^) "定义了商图的超顶点. 第" (C 7)
       "行计算商图的边, 办法是按照划分映射" $P "所刻画的, 将" $E "中每条边的端点路由至" (C V^)
       "中相应的超顶点. 注意过滤条件" (C (@ix P u) != (@ix P v)) "移除了自边. 然后, 算法在商图" (C (@tup V^ E^))
       "上递归. 最后, 算法通过在递归调用的结果" $R "上调用函数" (C expand) "来计算整个图的结果.")
    (Prog #:n #t
          (0 starContract base expand (@par G = (@tup V E)) =)
          (1 if (@abs E) = 0 then)
          (2 base (@par V))
          (1 else)
          (2 let)
          (3 (@tup V^ P) = starPartition (@tup V E))
          (3 ,contract-edges)
          (3 R = starContract base expand (@tup V^ E^))
          (2 in)
          (3 expand (@tup V E V^ P R))
          (2 end)))
   ((Theorem "62.3" "星收缩的功和跨度")
    "对于一个图" (C G = (@tup V E)) ", 我们可以以" (C (@ O ((@par (@abs V) + (@abs E)) lg (@abs V)))) "的功和"
    (C (@ O ((@sp lg 2) (@abs V)))) "的跨度将该图收缩为若干个孤立顶点.")
   (Para "证明的结构和假定"
         "对于证明, 我们将分别考虑功和跨度, 并假定"
         (Ul (Li "函数" (C base) "具有常数的跨度, 以及关于作为参数传递的顶点数目线性的功, 并且")
             (Li "函数" (C expand) "具有关于收缩的相应步骤处的顶点和边的数目线性的功和对数的跨度.")))
   (Para "星收缩的跨度"
         "令" nb "为非孤立顶点的数目. 在星收缩中, 一旦一个顶点变成孤立的, 它就保持孤立直到最后一轮, "
         "因为收缩只移除边. 令" nb^ "代表在一轮星收缩之后非孤立顶点的数目. 我们可以将星收缩的跨度写成以下的递推."
         (MB (C (@ S ,nb) = ,(Cases (list (C (@ S ,nb^) + (@ O (lg n))) (C "如果&nbsp;" ,nb > 0))
                                    (list (C 1) "否则"))))
         "观察到" (C ,nb^ = ,nb - X) ", 其中" $X "是在收缩的一步中被移除的卫星的数目 (如之前关于"
         (C starPartition) "的引理中所定义的). 因为" (C (@E X) = ,nb / 4) ", 所以" (C (@E ,nb^) = 3 i* ,nb / 4)
         ". {译注: 原文此处写作" (C 3 i* n / 4) ", 应为笔误.} 这是一个熟悉的递推, 我们知道其解在期望意义上为"
         (C (@ O ((@sp lg 2) ,nb))) ", 因而为" (C (@ O ((@sp lg 2) n))) ".")
   (Para "星收缩的功"
         "对于功, 我们会想要表明总体的功是线性的, 因为我们可能希望图的大小在每一轮都减少一个常数比例. "
         "不幸的是, 情况并非如此. 尽管我们已经表明星收缩可以在一轮中移除一个常数比例的非孤立顶点, "
         "但是我们没有界定所移除的边的数目.")
   (P "因为移除一个卫星也会移除将其连接到它的星的中心的边, 所以每一轮移除的边至少和顶点一样多. "
      "但是, 这并不能帮助我们用一个" $m "的线性函数来界定所移除的边的数目, 因为图中可以有多达" (C (@sp n 2)) "条边.")
   (P "为了界定功, 我们将分别考虑非孤立顶点和孤立顶点. 令" nb^
      "代表在一轮星收缩之后非孤立顶点的数目. 对于非孤立顶点, 我们有以下关于功的递推:"
      (MB (C (@ W ,nb m) <= ,(Cases (list (C (@ W ,nb^ m) + (@ O (,nb + m))) (C "如果&nbsp;" ,nb > 1))
                                     (list (C 1) "否则"))))
      "这个递归的解为"
      (CB (@E (@ W ,nb m)) = (@ O (,nb + m lg ,nb)) = (@ O (n + m lg n)) dot)
      "为了界定孤立顶点上的功, 我们注意到在每一轮至多有" $n "个孤立顶点, 因而额外的功是" (C (@ O (n lg n))) ".")
   (P "因此, 我们得出总的功是"
      (CB (@ O ((@par n + m) lg n)) dot))
   (Note "作为一个例子, 考虑一个星收缩, 其中" $n "和" $m "在每一轮具有以下的值."
         (GTable (list "轮" "顶点" "边")
                 (list (C 1) (C n) (C m))
                 (list (C 2) (C n / 2) (C m - n / 2))
                 (list (C 3) (C n / 4) (C m - 3 i* n / 4))
                 (list (C 4) (C n / 8) (C m - 7 i* n / 8)))
         "显然边的数目不会降到" (C m - n) "以下, 所以如果一开始有" (C m > 2 i* n) "条边, 那么总体的功将是"
         (C (@ O (m lg n))) ".")))
(define ch63
  (list
   (Ch "63" "图连通性")
   (P "本章呈现一个使用图收缩 (更具体地说, 星收缩) 的并行图连通性算法.")
   (Sec "63.1" "预备知识")
   ((Definition "63.1" "图连通性问题")
    "给定一个无向图" (C G = (@tup V E)) ", " (Term "图连通性问题") "要求寻找" $G
    "的所有连通分量, 办法是刻画每个分量中的顶点的集合.")
   (Assumption #:t "图的表示"
               "贯穿本章, 我们使用图的边集表示, 其中每条边都被表示为一个顶点的序对, 两种次序都有. "
               "这实际上等价于无向图的一种有向图表示, 其中每条边有两条弧. 和往常一样, 我们使用" $n "和" $m
               "来分别代表顶点和边的数目.")
   ((Example "63.1")
    "一个无向图的边集表示如下所示."
    plain-graph
    (apply Span edge-set))
   (Sec "63.2" "用于连通性的算法")
   (Para "用于连通性的顺序算法"
         "图连通性问题可以按照如下方式使用图搜索来解决."
         (Ul (Li "从任意的顶点开始, 使用DFS或BFS寻找所有从该顶点可达的顶点, 并将它们标记为已访问的. "
                 "这创建了第一个连通分量.")
             (Li "选择另一个顶点, 如果它还没有被访问过, 那么从该顶点搜索以创建第二个分量. "
                 "重复直到所有的顶点都被考虑过.")))
   (P "这种方法导致了完全合理的用于图连通性的顺序算法, 但是所得的算法具有大的跨度, 因此是糟糕的并行算法.")
   (P "DFS是一个纯粹顺序的算法, 具有" (C (@ Omega m)) "的跨度. BFS可以产生一些并行性, "
      "但是BFS的跨度仍然以一个分量的直径为下界, 而直径可以大至" (C n - 1) ", 例如, 一条由" $n "个顶点构成的"
      (Q "链") "具有直径" (C n - 1) ". 即便当图的直径很小时, 跨度也可能很高, 因为我们必须顺序地迭代诸分量. "
      "跨度以分量的数目为下界, 而其可以很大.")
   ((Algorithm "63.2" "分量计数")
    "下面的伪代码展示了一个基于图收缩的算法, 用于确定一个图中的连通分量的数目. 第" (C 6) "行上对于"
    (C starPartition) " (" (ERef "算法" "62.3") ") 的调用返回 (中心) 超顶点的集合" (C V^) "以及一个表" $P
    ", 其将每个" (C v elem V) "映射至一个" (C v^ elem V^) "."
    (P "集合" (C V^) "定义了商图的超顶点. 第" (C 7) "行完成了商图的计算."
       (Ul (Li "它计算商图的边, 办法是将每条边的端点路由至" (C V^) "中相应的超顶点, 这由表" $P "刻画;")
           (Li "它通过过滤条件" (C (@ix P u) != (@ix P v)) "移除所有的自边.")))
    (P "然后, 算法递归地计算商图中的连通分量的数目. 当图不包含边时, 递归触底, 此时分量的数目等于顶点的数目.")
    (Prog #:n #t
          (0 countComponents (@par G = (@tup V E)) =)
          (1 if (@abs E) = 0 then)
          (2 (@abs V))
          (1 else)
          (2 let)
          (3 (@tup V^ P) = starPartition (@tup V E))
          (3 ,contract-edges)
          (3 R = countComponents (@tup V^ E^))
          (2 in)
          (3 R)
          (2 end)))
   ((Example "63.2")
    "考虑" (C countComponents) "的一次执行, 其按照如下方式收缩图."
    three-rounds-figure
    "在每一轮收缩之后" (C V^) ", " $P "和" (C E^) "的值如下所示."
    (Aligned "left right center left"
             (() (V^) (=) (,(Vs 'a 'd 'e)))
             (("第" 1 "轮") (P^) (=) (,(Maps '(a a) '(b a) '(c a) '(d d) '(e e) '(f e))))
             (() (E^) (=) (,(Arcs '(a e) '(e a) '(a d) '(d a) '(d e) '(e d))))
             (() (V^) (=) (,(Vs 'a 'e)))
             (("第" 2 "轮") (P^) (=) (,(Maps '(a a) '(d a) '(e e))))
             (() (E^) (=) (,(Arcs '(a e) '(e a))))
             (() (V^) (=) (,(Vs 'a)))
             (("第" 3 "轮") (P^) (=) (,(Maps '(a a) '(e a))))
             (() (E^) (=) ((@set)))))
   ((Exercise "63.1")
    "通过刻画函数" (Code "base") "和" (Code "expand") ", 用高阶函数" (Code "starContract") " ("
    (ERef "算法" "62.5") ") 表达" (Code "countComponents") ".")
   (Para "计算分量"
         "我们可以修改" (Lnk "alg-63.2" "用于计数分量的算法") "来计算分量自身. "
         "其想法是递归地构造一个从顶点到它们的分量的映射. " (Lnk "alg-63.3" "下面的算法") "实现了这一想法.")
   ((Algorithm "63.3" "图连通性")
    "下面的算法计算输入图" $G "的连通分量, 并返回一个元组, 其由以下构成: 1) 每个分量的一个代表, 以及2) "
    "一个从图中的顶点到它们的分量的代表的映射."
    (Prog #:n #t
          (0 connectedComponents (@par G = (@tup V E)) =)
          (1 if (@abs E) = 0 then)
          (2 (@tup V (@cur v \|-> v : v elem V)))
          (1 else)
          (2 let)
          (3 (@tup V^ P) = starPartition (@tup V E))
          (3 ,contract-edges)
          (3 (@tup V^^ C) = connectedComponents (@tup V^ E^))
          (2 in)
          (3 (@tup V^^ (@cur u \|-> (@ix C v) : (@par u \|-> v) elem P)))
          (2 end)))
   ((Example "63.3")
    "将" (Code "connectedComponents") "应用于以下的图"
    plain-graph
    "可能会返回:"
    (CB (@tup ,(Vs 'a) ,(Maps '(a a) '(b a) '(c a) '(d a) '(e a) '(f a))))
    "这是因为存在单个分量, 而所有的顶点都将映射至该分量的标签. 在这种情形下, " a
    "被选取为代表, 但是任何一个初始的顶点都是一个合法的代表, 在那种情形下所有的顶点都会映射至它.")
   ((Example "63.4")
    "考虑以下的图."
    plain-graph
    "设" (Code "starPartition") "返回:"
    (Aligned "right center left"
             ((V^) (=) (,(Vs 'a 'd 'e)))
             ((P) (=) (,(Maps '(a a) '(b a) '(c a) '(d d) '(e e) '(f e)))))
    "这一配对对应于" a ", " d "和" e "被选择为中心的情形."
    (P "因为图是连通的, 所以递归调用" (C (@tt "connectedComponents") (@tup V^ E^)) "将把" (C V^)
       "中的所有顶点映射至同一个顶点. 让我们说这个顶点是" a ", 这给出:"
       (Aligned "right center left"
                ((V^^) (=) (,(Vs 'a)))
                ((P^) (=) (,(Maps '(a a) '(d a) '(e a))))))
    (P "现在, " (C (@cur u \|-> (@ix P^ v) : (@par u \|-> v) elem P)) "将对于" $P
       "中的每个顶点-超顶点序对, 查找该超顶点在递归调用中被映射至什么. 例如, 顶点" f "在" $P "中映射至顶点" e
       ", 所以我们在" (C P^) "中查找" e ", 这给了我们" a ", 所以我们知道" f "在分量" a "之中. 总体的结果是:"
       (CB ,(Maps '(a a) '(b a) '(c a) '(d a) '(e a) '(f a)) dot)))
   (Note (Lnk "alg-63.2" "用于计数分量的算法") "和" (Lnk "alg-63.3" "用于计算分量的算法")
         "之间仅有的区别是基本情形, 以及" (ERef "算法" "63.3") "的第" (C 10) "行上的" (Q "展开步骤") " ("
         (ERef "定义" "60.4") ")."
         (P "在基本情形中, 不是返回" $V "的大小, 而是返回" $V "中的所有顶点, 以及一个从每个顶点到其自身的映射. "
            "这是一个合法的答案, 因为如果没有边, 那么每个顶点就是它自己的分量. 在归纳情形中, "
            "在从递归返回之前, 第" (C 10) "行构造从顶点到它们的分量的映射" (C C)
            ", 办法是将每个顶点映射至它的超顶点 (由" $P "给出) 所属的分量. 这涉及对于每个"
            (C (@par u \|-> v) elem P) "查找" (C (@ix C v)) ". 如果我们将映射视为函数, 那么展开步骤等价于函数复合, 即"
            (C C compose P) "."))
   ((Exercise "63.2")
    "通过刻画函数" (Code "base") "和" (Code "expand") ", 用高阶函数" (Code "starContract") " ("
    (ERef "算法" "62.5") ") 表达" (Code "countComponents") ".")
   ((Exercise "63.3")
    (Lnk "alg-63.2" "用于计数分量的算法") "的功和跨度是什么? 解释你对于图的表示的选择. "
    "如果你选择一种不同的表示, 会发生什么?")
   ((Exercise "63.4")
    (Lnk "alg-63.3" "用于计算分量的算法") "的功和跨度是什么? 解释你对于图的表示的选择. "
    "如果你选择一种不同的表示, 会发生什么?")))
(define aps_p17 (append ch60 ch61 ch62 ch63))
