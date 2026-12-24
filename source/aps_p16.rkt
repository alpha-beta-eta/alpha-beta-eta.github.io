#lang racket
(provide aps_p16)
(require "aps_defs.rkt")
;notation
(define N+G (C (@sbp N G +)))
(define N-G (C (@sbp N G -)))
(define D_in (C (@sb D (@rm "in"))))
(define dG^ (C (@sb delta G^)))
(define dG+ (C (@sb delta (@sp G +))))
(define dG^k (C (@sbp delta G k)))
(define dG^0 (C (@sbp delta G 0)))
(define dG^k+1 (C (@sbp delta G (k + 1))))
(define W_BF (C (@sb W (@it "BF"))))
(define S_BF (C (@sb S (@it "BF"))))
;underlined part of a listing
(define-syntax-rule (U x ...)
  (Menclose #:attr* '((notation "bottom")) (C x ...)))
;comment at the end of a line
(define (Cm . x*)
  (: (Mspace #:attr* '((width "1.5em"))) (Mtext "(*&nbsp;") (apply Txt x*) (Mtext "&nbsp;*)")))
(define (PQ s) (C (@it ,(string-append "PQ." s))))
(define :deleteMin (PQ "deleteMin"))
(define :insert (PQ "insert"))
;paragraph with an id
(define (PId id . html*)
  (keyword-apply P '(#:attr*) `(((id ,id))) html*))
;figures
(define (boxed x y m #:fill [fill "white"] #:color [color "black"] #:text [text #f] #:w [w 20])
  (G (:rect (- x (/ w 2)) (- y 10) w 20 #:fill fill #:color color #:width 1.3)
     (:math x y #:w w #:color text m)))
(define (red-box x y m) (boxed x y m #:color "red" #:text "red"))
(define (squig d) (:path d #:arrow? #t))
(define fig-bfs
  (graph 325 120 #:directed? #t #:r 15
         `((s 24 95) (a 162 30) (b 299 30))
         `((s a #:label ,(C 1) #:at (-8 -12)) (a b #:label ,(C 1) #:at (0 -11))
           (s b #:label ,(C 3) #:at (6 14)))))
;visited vertices X inside V: a shortest path into Y crosses the frontier
(define fig-cut
  (let ()
    (define (big name x y) (list name x y '#:label #f '#:fill "#bdf0ff"))
    (define (small name x y) (list name x y '#:label #f '#:rx 5.5 '#:ry 5.5))
    (define (thick d) (:path d #:arrow? #t #:width 2))
    (define (dash d) (:path d #:arrow? #t #:dashed? #t))
    (graph 486 280 #:directed? #t #:r 17.5
           (list (big 's 141 157) (big 'a 242 119) (big 'b 332 119) (big 't 421 149)
                 (small 'p1 199 43) (small 'p2 260 33) (small 'p3 286 62) (small 'p4 242 193)
                 (small 'p5 295 206) (small 'p6 182 233) (small 'p7 260 250))
           '((a b #:width 2) (p1 p2 #:dashed? #t) (a p3 #:dashed? #t) (p4 b #:dashed? #t)
             (p4 p5 #:dashed? #t) (p4 p7 #:dashed? #t) (p6 p7 #:dashed? #t))
           (:oval 243 140 240 137 #:fill "#b7eb8f")
           (:oval 178 140 114 #:fill "#e6ffd9")
           (:math 135 73 #:size 24 (C X))
           (:math 372 73 #:w 140 #:size 22 (C Y = V setminus X))
           (thick "M 153 144 C 177 126 177 150 189 146 C 201 138 189 111 225 113")
           (thick "M 344 132 C 354 147 360 150 363 135 C 369 117 378 126 384 135 C 390 141 396 142 403 144")
           (dash "M 135 140 C 135 111 147 112 162 112 C 180 108 185 98 178 84 C 173 69 177 57 194 47")
           (dash "M 154 169 C 168 183 180 189 187 188 C 198 180 207 180 236 190")
           (dash "M 132 172 C 114 207 96 207 81 216 C 72 225 90 231 176 233")
           (dash "M 301 207 C 330 207 336 198 341 183 C 347 168 360 159 403 153"))))
(define fig-frontier
  (graph 470 335 #:directed? #t #:r 15
         '((s 99 150) (a 212 75) (b 212 133) (c 212 191) (d 212 249)
           (v 367 82) (u 367 249) (t 443 178))
         `((a v #:label ,(C 3) #:at (-13 -11)) (b v #:label ,(C 6) #:at (-13 -7))
           (c v #:label ,(C 5) #:at (-13 -4)) (v d #:label ,(C 0) #:at (-10 -1))
           (c u #:label ,(C 3) #:at (-10 -13)) (d u #:label ,(C 4) #:at (-13 -11)))
         (:oval 169 167 160 #:dashed? #t)
         (:math 97 60 #:size 24 (C X))
         (:math 395 27 #:w 140 #:size 22 (C Y = V setminus X))
         (red-box 182 62 (C 8)) (red-box 182 122 (C 4))
         (red-box 182 181 (C 7)) (red-box 182 243 (C 5))
         (squig "M 106 137 C 108 110 118 112 130 114 C 150 117 140 90 160 86 C 180 82 175 92 197 81")
         (squig "M 113 144 C 135 135 140 140 146 155 C 160 165 165 150 172 160 C 180 172 185 155 200 144")
         (squig "M 112 157 C 140 170 125 185 145 190 C 165 190 160 205 170 217 C 180 222 185 208 199 200")
         (squig "M 105 163 L 130 215 C 140 245 135 245 150 247 C 165 240 165 255 172 270 C 180 280 185 268 200 259")
         (squig "M 374 96 C 385 120 385 135 398 125 C 415 105 415 100 422 118 C 430 135 450 90 452 115 C 452 130 448 145 446 162")
         (squig "M 360 97 C 362 130 345 155 370 160 C 405 165 385 175 365 190 C 350 205 375 205 385 215 C 390 225 388 228 379 238")
         (squig "M 433 191 C 410 215 435 225 440 240 C 445 265 425 260 405 255 C 390 290 380 295 374 265")
         (squig "M 358 263 C 340 290 330 310 315 310 C 300 310 290 280 272 290 C 255 320 250 310 240 300 C 235 290 228 275 221 263")))
;one step of Dijkstra's algorithm: visited vertices, entries of X and of Q
(define (dijkstra-step visited X* Q*)
  (define (nd name x y)
    (if (memq name visited) (list name x y '#:fill "cyan") (list name x y)))
  (define (column x title l)
    (cons (:math x 17 title)
          (for/list ((e l) (i (in-naturals 1)))
            (:math x (+ 17 (* 18 i)) e))))
  (keyword-apply
   graph '(#:directed? #:r) '(#t 12)
   350 160
   (list (nd 's 20 53) (nd 'a 108 20) (nd 'b 194 20) (nd 'c 108 86) (nd 'd 194 86) (nd 'e 108 143))
   `((s a #:label ,(C 1) #:at (-6 -12)) (s c #:label ,(C 5) #:at (-6 13))
     (a b #:label ,(C 2) #:at (0 -10)) (b c #:label ,(C 1) #:at (-16 0))
     (b d #:label ,(C 5) #:at (10 0)) (c d #:label ,(C 3) #:at (3 -9))
     (c a #:label ,(C 2) #:at (-10 0)) (e d #:label ,(C 0) #:at (-6 -8)))
   (append (column 255 (C X) X*) (column 312 (C Q) Q*))))
(define fig-dijkstra
  (Div (dijkstra-step '() '() (list (C s at 0)))
       (dijkstra-step '(s) (list (C s at 0)) (list (C a at 1) (C c at 5)))
       (dijkstra-step '(s a) (list (C s at 0) (C a at 1)) (list (C b at 3) (C c at 5)))
       (dijkstra-step '(s a b) (list (C s at 0) (C a at 1) (C b at 3))
                      (list (C c at 4) (C c at 5) (C d at 8)))
       (dijkstra-step '(s a b c) (list (C s at 0) (C a at 1) (C b at 3) (C c at 4))
                      (list (C c at 5) (C a at 6) (C d at 7) (C d at 8)))
       (dijkstra-step '(s a b c) (list (C s at 0) (C a at 1) (C b at 3) (C c at 4))
                      (list (C d at 7) (C d at 8)))
       (dijkstra-step '(s a b c d) (list (C s at 0) (C a at 1) (C b at 3) (C c at 4) (C d at 7))
                      (list (C d at 8)))
       (dijkstra-step '(s a b c d) (list (C s at 0) (C a at 1) (C b at 3) (C c at 4) (C d at 7))
                      '())))
(define (yen s)
  (Mtable #:attr* '((rowspacing "0")) (Mtr (Mtd (Mtext "&yen;"))) (Mtr (Mtd (C (@par (@rm ,s)))))))
(define fig-currency
  (graph 290 225 #:directed? #t #:r 27
         `((e 43 33 #:label ,(Mtext "&euro;")) (d 247 33 #:label ,(Mtext "$"))
           (c 43 187 #:label #f) (j 247 187 #:label #f))
         `((e d #:label ,(C 1.087) #:at (0 -11)) (e c #:label ,(C 7.38) #:at (-21 0))
           (d j #:label ,(C 104.3) #:at (22 0)) (e j #:label ,(C 113.8) #:at (-22 -44))
           (d c #:label ,(C 6.8) #:at (-46 16)) (c j #:label ,(C 15.4) #:at (0 -11)))))
(define fig-currency*
  (append fig-currency
          (list (:math 43 187 #:h 50 (yen "C")) (:math 247 187 #:h 50 (yen "J")))))
(define fig-negative
  (let ()
    (define (nodes dx names fills)
      (map (lambda (n l x y f) (list n (+ dx x) y '#:label (item l) '#:fill f))
           names '(s a b) '(26 174 174) '(82 26 138) fills))
    (define (edges names)
      (match-define (list s a b) names)
      `((,s ,a #:label ,(C 3) #:at (-10 -17)) (,s ,b #:label ,(C 2) #:at (-10 17))
        (,a ,b #:label ,(C -2) #:at (-16 0))))
    (define c "cyan") (define w "white")
    (graph 790 164 #:directed? #t #:r 16
           (append (nodes 0 '(s1 a1 b1) (list c w w))
                   (nodes 297 '(s2 a2 b2) (list c w c))
                   (nodes 593 '(s3 a3 b3) (list c c c)))
           (append (edges '(s1 a1 b1)) (edges '(s2 a2 b2)) (edges '(s3 a3 b3))))))
(define fig-hops
  (graph 400 300 #:directed? #t #:r 18
         '((s 26 131) (a 169 36) (b 169 109) (c 169 182) (d 169 254) (v 374 109))
         `((a v #:label ,(C 3) #:at (-28 -24)) (b v #:label ,(C -6) #:at (-28 -13))
           (c v #:label ,(C 5) #:at (-28 -8)) (v d #:label ,(C -7) #:at (-28 2)))
         (red-box 132 20 (C 8)) (red-box 132 96 (C 4)) (red-box 132 178 (C 7))
         (red-box 131 250 (C 5)) (red-box 374 72 (C 3))
         (squig "M 34 114 C 38 85 45 80 60 84 C 85 90 78 55 92 48 C 110 42 120 65 151 45")
         (squig "M 44 125 C 68 113 75 120 84 138 C 100 150 110 120 122 132 C 127 150 122 155 153 120")
         (squig "M 43 142 C 85 160 65 175 78 190 C 90 195 105 175 110 200 C 118 222 125 218 153 193")
         (squig "M 35 149 L 62 215 C 78 250 65 260 80 262 C 110 245 105 265 113 282 C 120 292 125 285 152 266")))
;one step of Bellman-Ford: distances of s a b c d e, and the vertices that have just changed
(define (bf-step d* changed)
  (define pos '((s 23 62) (a 159 12) (b 292 12) (c 159 191) (d 292 191) (e 159 278)))
  (keyword-apply
   graph '(#:directed? #:r) '(#t 15)
   330 300
   '((s 23 102) (a 159 50) (b 292 50) (c 159 153) (d 292 153) (e 159 240))
   `((s a #:label ,(C 1) #:at (-9 -18)) (s c #:label ,(C 5) #:at (-9 19))
     (a b #:label ,(C -2) #:at (-8 -12)) (b c #:label ,(C 1) #:at (-26 1))
     (b d #:label ,(C 5) #:at (13 0)) (c d #:label ,(C 3) #:at (5 -12))
     (e d #:label ,(C 0) #:at (-9 -9)))
   (for/list ((p pos) (d d*))
     (boxed (cadr p) (caddr p) (item d) #:w 24
            #:fill (if (memq (car p) changed) "#ff8080" "white")))))
(define fig-bf
  (Div (bf-step '(0 inf inf inf inf inf) '())
       (bf-step '(0 1 inf 5 inf inf) '(a c))
       (bf-step '(0 1 -1 5 8 inf) '(b d))
       (bf-step '(0 1 -1 0 4 inf) '(c d))
       (bf-step '(0 1 -1 0 3 inf) '(d))))
;the graph of the Johnson example at (dx, dy), weights in the order ab bd bc ca ac dc
(define (jg names dx dy w*)
  (match-define (list a b c d) names)
  (values
   (map (lambda (n l x y) (list n (+ dx x) (+ dy y) '#:label (item l)))
        names '(a b c d) '(20 99 99 170) '(81 20 141 91))
   (map (lambda (e w) (append e (list '#:label (item w))))
        `((,a ,b #:bend 9 #:at (-10 -11)) (,b ,d #:bend 9 #:at (11 -10))
          (,b ,c #:bend 7 #:at (11 -4)) (,c ,a #:bend -9 #:at (2 -13))
          (,a ,c #:bend -9 #:at (-10 10)) (,d ,c #:bend 9 #:at (10 11)))
        w*)))
(define fig-johnson-1
  (let-values (((n1 e1) (jg '(a1 b1 c1 d1) 0 25 '(-3 -1 3 2 1 3)))
               ((n2 e2) (jg '(a2 b2 c2 d2) 330 25 '(-3 -1 3 2 1 3))))
    (graph 540 215 #:directed? #t
           (append n1 n2 '((s 270 116)))
           (append e1 e2
                   `((s a2 #:bend 4 #:label ,(C 0) #:at (0 14))
                     (s b2 #:bend 34 #:label ,(C 0) #:at (-18 27))
                     (s c2 #:bend -34 #:label ,(C 0) #:at (-28 -20))))
           (:path "M 267 103 C 270 40 320 8 410 8 C 510 8 535 60 509 102" #:arrow? #t)
           (:math 285 30 (C 0)))))
(define fig-johnson-2
  (let-values (((n1 e1) (jg '(a1 b1 c1 d1) 45 40 '(-3 -1 3 2 1 3)))
               ((n2 e2) (jg '(a2 b2 c2 d2) 370 40 '(0 0 1 1 2 0)))
               ((bx) (lambda (x y m) (boxed x y m #:fill "#dfe9e7" #:w 28))))
    (graph 570 240 #:directed? #t
           (append n1 n2) (append e1 e2)
           (bx 144 27 (C -3)) (bx 27 121 (C 0)) (bx 252 131 (C -4)) (bx 144 217 (C -1))
           (:math 40 205 (C (@ w u v))) (:math 350 205 (C (@ w^ u v))))))
(define ch57
  (list
   (Ch "57" "Dijkstra算法")
   (P "Dijkstra算法解决边权重非负的单源最短路径问题, 即" (C (@sp (@rm "SSSP") +))
      "问题. 它使用优先级优先搜索. 它是一个顺序算法.")
   (Sec "57.1" "Dijkstra性质")
   (P "在" (SecRef "54") " (广度优先搜索) 中, 我们看到了如何使用BFS来解决没有边权重 "
      "(或者等价地, 所有边的权重均为" $1 ") 的图上的单源最短路径问题. 然而, BFS对于一般的加权图是行不通的, "
      "因为它忽略了边权重 (可能存在一条边数更多的最短路径).")
   ((Example "57.1")
    "考虑以下具有" $3 "个顶点的有向图."
    fig-bfs
    "在这个图中, BFS在同一轮中访问" $b "和" $a ", 将到两者的最短路径均标记为直接来自" $s ". 然而, 经由" $a "到" $b
    "的路径更短. 既然BFS不会再次访问" $b ", 它就不会找到真正的最短路径.")
   (Para "暴力"
         "让我们从注意到以下事实开始, 既然没有边具有负权重, 那么就不可能存在负权重环. 因此, "
         "人们永远不能通过访问一个顶点两次来使得一条路径更短" -- "也就是说, "
         "一条环绕回某个顶点的路径的权重不可能小于终止于首次访问该顶点处的路径的权重. 当搜索最短路径时, "
         "我们因而只需要考虑" "简单路径, 即没有重复顶点的路径.")
   (P "基于这个观察, 我们可以对于" (C (@sp (@rm "SSSP") +))
      "问题使用一个暴力算法, 对于每个顶点, 它考虑源和目标之间的所有简单路径, 并选择其中最短的. 不幸的是, "
      "任意一对顶点之间都可能存在大量的路径 (顶点数目的指数), 所以任何试图查看所有路径的算法都不太可能扩展到非常小的实例之外.")
   (Para "应用子路径性质"
         "让我们试着减少功. 暴力算法做了多余的功, 因为它没有利用子路径性质, "
         "这一性质允许我们由较小的最短路径构建最短路径.")
   (P "设想我们有一个谕示, 它告诉我们从" $s "到顶点的某个子集" (C X subset V) "的最短路径, 其中" (C s elem X)
      ". 我们再将" $Y "定义为不在" $X "中的顶点, 即"
      (CB Y = V setminus X dot)
      fig-cut
      "现在考虑这样一个问题: 我们能否高效地确定到" $Y "中任意某一个顶点的最短路径? 如果可以, "
      "那么我们就会有一个反复地向" $X "添加新顶点直至完成的算法.")
   (P "为了看出这是否能够做到, 让我们将" (Term "边界") "定义为是" $X "的邻居但不在" $X "中的顶点的集合, 即"
      (C (@ (@sp N +) X) setminus X) " (就像在图搜索中那样). 观察到任何离开" $X
      "的路径在出去的途中必然经过一个边界顶点. 因此, 对于每个" (C v elem Y) ", 从" $s "出发的最短路径必然始于" $X
      ", 因为" (C s elem X) ", 然后经由边界中的一个顶点离开" $X ".")
   (P "现在对于边界" $F "中的每个顶点" $v ", 考虑由一条穿过" $X "的路径再加上一条到" $v "的边构成的最短路径长度, 即"
      (C (@ p v) = (@min (x elem X)) (@par (@ delta_G s x) + (@ w x v)))
      ". 在这些之中, 考虑具有总体最短路径长度" (C (@min (v elem F)) (@ p v)) "的顶点" $v
      ". 观察到" $Y "中没有其他顶点可能比" $v "更靠近源, 因为"
      (Ul (Li "所有到" $Y "的路径在离开" $X "时必须经过边界, 并且")
          (Li "边权重是非负的, 所以子路径不可能比整个路径更长."))
      "因此, 对于非负的边权重, 在所有" (C x elem X) "和" (C v elem F) "上最小化" (C (@ delta_G s x) + (@ w x v))
      "的路径是一条从" $s "到" $Y "的最小长度路径, 即" (C (@min (y elem Y)) (@ delta_G s y))
      ". 可能存在平局. 我们因此回答了我们着手回答的问题: 我们的确可以确定到又一个顶点的最短路径.")
   (P (ERef "引理" "57.1") "更加形式化地确立了这一直觉.")
   ((Example "57.2")
    "在以下的图中, 设我们已经找到了从源" $s "到" $X "中所有顶点的最短路径 (由顶点旁边的数字标记). 经由" $X
    "再加上一条边到边界上任意顶点的总体最短路径, 是经由顶点" $d "到顶点" $u "的路径, 其长度为" (C 5 + 4 = 9)
    ". 如果边权重是非负的, 那么不可能存在任何更短的到达" $u "的方式, 不论从" $v "到" $u
    "的路径长度是多少, 因此我们知道" (C (@ delta s u) = 9) ". 注意到如果边可以是负的, 那么经过" $v
    "可能会更短, 因为从" $v "到" $u "的路径长度可能是负的."
    fig-frontier)
   ((Lemma "57.1" "Dijkstra性质")
    "考虑一个 (有向) 加权图" (C G = (@tup V E w)) ", 以及一个源顶点" (C s elem V) ". 考虑任意将顶点" $V "划分为" $X "和"
    (C Y = V setminus X) "的划分, 其中" (C s elem X) ", 并令"
    (CB (@ p v) = (@min (x elem X)) (@par (@ delta_G s x) + (@ w x v)))
    "那么" (C (@min (y elem Y)) (@ p y) = (@min (y elem Y)) (@ delta_G s y)) ".")
   (Note #:t "用平实的语言解释该引理"
         "从" $s "经由" $X "中的一个顶点直接到" $Y "中的一个邻居 (在边界中) 的总体最短路径权重, 和任何从" $s "到" $Y
         "中任意顶点的路径一样短.")
   (Proof "考虑一个满足" (C (@ delta_G s v_m) = (@min (v elem Y)) (@ delta_G s v)) "的顶点" (C v_m elem Y)
          ", 以及" $G "中一条从" $s "到" (C v_m) "的最短路径. 该路径必然经过一条从某个顶点" (C v_x elem X) "到" $Y "中某个顶点"
          (C v_t) "的边. 既然没有负权重的边, 并且到" (C v_t) "的路径是到" (C v_m) "的路径的一条子路径, "
          (C (@ delta_G s v_t)) "不可能大于" (C (@ delta_G s v_m)) ", 所以必然相等. 因此我们有"
          (CB (@min (y elem Y)) (@ p y) <= (@ delta_G s v_t) = (@ delta_G s v_m)
              = (@min (y elem Y)) (@ delta_G s y) cm)
          "但是最左边的项不可能小于最右边的项, 所以它们必然相等.")
   (P "读者或许已经注意到, 我们在解释Dijkstra算法时使用的术语与图搜索的术语密切相关. 更具体地说, 回忆一下, "
      "优先级优先搜索是一种图搜索, 其中每一轮访问具有最高优先级的边界顶点. 如果和往常一样我们将已访问集合记作" $X
      ", 那么我们可以将边界中的顶点" $v "的优先级" (C (@ p v)) "定义为由一条到" (C x elem X) "的路径再加上一条从" $x "到" $v
      "的边构成的最短路径的权重, 就像" (ERef "引理" "57.1") "中那样. 我们因此可以用图搜索来定义Dijkstra算法.")
   ((Algorithm "57.1" "Dijkstra算法")
    "对于一个加权图" (C G = (@tup V E w)) "和一个源" $s ", Dijkstra算法是" $G "上的优先级优先搜索, 其"
    (Ul (Li "从" $s "开始, 具有" (C (@ d s) = 0) ",")
        (Li "使用优先级" (C (@ p v) = (@min (x elem X)) (@par (@ d x) + (@ w x v))) " (要最小化), 并且")
        (Li "当" $v "被访问时, 设置" (C (@ d v) = (@ p v)) "."))
    "结束时, 返回" (C (@ d v)) ".")
   (Note "Dijkstra算法按照最短路径权重非递减的次序访问顶点, 因为每一轮它访问从" $s
         "出发的最短路径权重最小的未访问顶点.")
   ((Theorem "57.2" "Dijkstra算法的正确性")
    "对于从" $s "可达的" $v ", Dijkstra算法返回" (C (@ d v) = (@ delta_G s v)) ".")
   (Proof "我们证明对于算法中的每一步, 对于所有" (C x elem X) " (已访问集合) 有" (C (@ d x) = (@ delta_G s x))
          ". 这在开始时为真, 因为" (C X = (@set s)) "且" (C (@ d s) = 0) ". 在每一步中, 搜索添加最小化"
          (C (@ p v) = (@min (x elem X)) (@par (@ d x) + (@ w x v))) "的顶点" $v
          ". {译注: 原文此处写作" (C (@ P v)) ", 应为笔误.} 根据我们的假设, 对于" (C x elem X) "我们有"
          (C (@ d x) = (@ delta_G s x)) ". 根据" (ERef "引理" "57.1") ", " (C (@ p v) = (@ delta_G s v))
          ", 这给出了对于新添加的顶点有" (C (@ d v) = (@ delta_G s v)) ", 从而维持了不变量. "
          "和所有的优先级优先搜索一样, 它最终会访问所有可达的" $v ".")
   (Sec "57.2" "使用优先队列的Dijkstra算法")
   (P "按照目前为止的描述, Dijkstra算法没有刻画如何计算或维护优先级. "
      "一种方式是在搜索的每一轮中计算边界的所有优先级. 这实际上就是Dijkstra最初描述该算法的方式. 然而, "
      "用一个优先队列来维护优先级是更高效的. 我们描述并分析一个使用优先队列的Dijkstra算法的实现.")
   ((Algorithm "57.2" "使用优先队列的Dijkstra算法")
    "下面展示了一个使用优先队列来维护" (C (@ p v)) "的Dijkstra算法的实现. 优先队列" (C PQ) "支持" (C deleteMin) "和"
    (C insert) "操作."
    (Prog #:n #t
          (0 dijkstraPQ G s =)
          (0 let)
          (1 dijkstra X Q = ,(Cm (C X) "将顶点映射至距离."))
          (2 case ,(U ,:deleteMin) Q of)
          (3 (@tup (@tt "None") _) => X ,(Cm "队列为空, 结束."))
          (2 \| (@tup ((@tt "Some") (@tup d v)) Q^) =>)
          (4 if ,(U (@tup v _) elem X) then dijkstra X Q^ ,(Cm "已经访问过, 跳过."))
          (4 else)
          (5 let)
          (6 X^ = ,(U X union (@set (@tup v d))) ,(Cm "将" (C v) "的最终距离设置为" (C d) "."))
          (6 relax (@tup Q (@tup u w)) = ,(U ,:insert) (@tup (d + w) u) Q)
          (6 Q^^ = iterate relax Q^ (@par ,(U (@ ,N+G v))) ,(Cm "将邻居添加到" (C Q) "."))
          (5 in dijkstra X^ Q^^ end)
          (1 Q_0 = ,(U ,:insert) (@tup 0 s) ,(PQ "empty") ,(Cm "具有源的初始" (C Q) "."))
          (0 in dijkstra (@set) Q_0 end))
    "我们假定" (C (@ ,N+G v)) "对于每个邻居" $u "返回一个序对" (C (@tup u (@ w v u))) ".")
   (Remark "即便存在多个具有相等距离的顶点, 这个算法每次也只访问一个顶点. 并行地访问所有具有相等的最小距离的顶点也会是正确的. "
           "事实上, BFS可以被想成是整个边界都具有相等距离的Dijkstra算法的特殊情形.")
   ((Example "57.3")
    "Dijkstra算法的一次示例运行. 注意到在访问" $s ", " $a "和" $b "之后, 队列" $Q "包含" $c
    "的两个距离, 对应于迄今为止所发现的从" $s "到" $c "的两条路径. 算法取最短的距离并将其添加到" $X ". 当访问" $c
    "时出现了类似的情况, 但是这次是对于" $d ". 注意到当访问" $c "时, " $a
    "的一个额外的距离被添加到了优先队列之中, 尽管它已经被访问过了. 接下来在访问" $d
    "之前, 两者的多余条目都会被移除. 顶点" $e "从未被访问, 因为从" $s "出发它是不可达的. 最后, 注意到" $X "中的距离从不减少."
    fig-dijkstra
    "{译注: 原文的第一幅图漏画了从" $c "到" $a "的权重为" $2 "的边, 这里已补上.}")
   (P "该算法将已访问集合" $X "维护为一个表, 其将每个已访问的顶点" $u "映射至" (C (@ d u) = (@ delta_G s u))
      ". 它也维护了一个优先队列" $Q ", 其根据从" $s "直接经由" $X "中的顶点的最短距离来保持边界的优先级次序. 在每一轮中, "
      "算法选择优先队列中具有最小距离" $d "的顶点" $x ", 如果其尚未被访问, 那么通过将" (C (@par x \|-> d))
      "添加到已访问顶点的表中来访问它, 然后将其所有邻居" $v "以优先级" (C (@ d x) + (@ w x v)) " (即穿过" $x "到" $v
      "的距离) 添加到" $Q "中.")
   (P "注意到一个邻居可能已经在" $Q "中了, 因为它可能已经由它的另一个入邻居添加过了. 因此, " $Q
      "可能包含同一个顶点的具有不同优先级的重复条目, 但是重要的是最小距离总是会被首先取出. "
      "第7行检查从优先队列中取出的顶点是否已被访问过, 如果是的话就丢弃它. "
      "这个算法只是先前描述的Dijkstra算法的一个具体实现.")
   (Remark "使用优先队列的Dijkstra算法还有其他几个变体. 一个变体在" (C relax) "函数内部检查" $u "是否已经在" $X
           "中, 如果是的话就不将其插入到优先队列之中. 这不影响渐近的功的界, 但是在实践中可能会带来一些改进."
           (P "另一个变体减小邻居的优先级, 而不是向优先队列添加重复条目. 这需要一个更强大的支持" (C decreaseKey)
              "函数的优先队列."))
   (Sec "57.3" "Dijkstra算法的代价分析")
   (Para "数据结构"
         "为了分析上面展示的基于优先队列的Dijkstra算法实现的功和跨度, 让我们首先考虑我们所用的优先队列ADT. "
         "对于优先队列, 我们假定" :insert "和" :deleteMin "具有" (C (@ O (lg n)))
         "的功和跨度. 我们可以将从已访问顶点到其距离的映射表示为一个表, 并将输入图表示为一个邻接表格.")
   (Para "分析"
         "为了分析功, 我们计算每个重要操作的功, 并将它们加起来以求得总的功. 每个顶点只被访问一次, "
         "因而每条出边只被访问一次. 下表总结了诸操作的代价, 以及对于每个操作的调用次数. 和往常一样, 我们使用"
         (C n = (@abs V)) "和" (C m = (@abs E)) "."
         (GTable
          (list "操作" "行" "调用次数" "PQ" "树表")
          (list :deleteMin "4" $m (C (@ O (lg m))) $-)
          (list :insert "11" $m (C (@ O (lg m))) $-)
          (list (C find) "7" $m $- (C (@ O (lg n))))
          (list (C insert) "10" $n $- (C (@ O (lg n))))
          (list (C (@ ,N+G v)) "12" $n $- (C (@ O (lg n))))
          (list (Em "总计") $- (C (@ O (m lg n))) (C (@ O (m lg n))) (C (@ O (m lg n)))))
         "因此功是"
         (CB (@ W n m) = (@ O (m lg n)) dot)
         "既然该算法是顺序的, 跨度就和功一样.")
   (Para "减小键操作"
         "我们可以通过使用支持" (C decreaseKey) "操作的优先队列来改进该算法的功. 这导致所有优先队列操作总共为"
         (C (@ O (m + n log n))) "的功.")
   ((Exercise "57.1")
    "给出一个使用" (C decreaseKey) "操作的" (Lnk "alg-57.2" "Dijkstra算法") "的版本.")
   (Remark "对于可枚举图, 可以通过对于图使用邻接序列, 以及对于线性地使用的距离表使用瞬态或单线程的序列, 来改进树表的代价. "
           "这不会改进" (Lnk "alg-57.2" "Dijkstra算法") "总体的渐近的功, 因为优先队列操作的代价" (C (@ O (m log n)))
           "占主导地位."
           (P "在算法的" (C decreaseKey) "版本中, 优先队列操作的代价为" (C (@ O (m + n log n)))
              ". 在这种情形下, 对于图使用序列仍然没有帮助, 因为" (C (@ O (n log n)))
              "这一项占主导地位. 但是, 从顶点到距离的映射的一个更高效的结构可能会有所帮助."))))
(define ch58
  (list
   (Ch "58" "Bellman-Ford算法")
   (P "Bellman-Ford算法解决边权重任意的单源最短路径问题, 并且具有显著的并行性.")
   (Sec "58.1" "具有负边权重的图")
   (P "负的边权重可能看起来不自然. 例如, 在一个" (Q "地图")
      "图中, 其表示路口以及它们之间的道路, 我们感兴趣的量, 例如两个顶点之间的旅行时间或道路长度, 是非负的. 然而, "
      "当我们考虑更复杂的性质以及当我们将其他问题归约为最短路径时, 负权重确实会出现.")
   ((Example "58.1" "将货币兑换归约为最短路径")
    "考虑以下的" (Term "货币兑换") "问题: 给定一个货币的集合以及它们之间的一个汇率的集合, 找出从货币" $u "得到货币" $v
    "的兑换序列, 使得收益最大. 以下是一个例子:"
    fig-currency*
    "从欧元到日元的最佳兑换序列是经过美元和人民币."
    (P "我们现在将其归约为最短路径问题. 给定一单位的货币" $u ", 一条从" $u "到" $v "的兑换路径, 其汇率为"
       (C r_0 cm ..h cm r_l) ", 将会产生" (C r_0 times ..h times r_l) "单位的货币" $v
       ". 这是一个乘积, 但是我们可以使用对数函数将其转换为和. 想法是对于每个汇率" (C (@ r u v)) ", 包括一条边"
       (C (@tup u v)) ", 其权重为" (C (@ w u v) = - (@ lg (@ r u v)))
       ". 权重可以是负的. 现在对于一条权重为" (C w_0 cm ... cm w_l) "的路径" $P ", 我们有"
       (Calc (list (C (@ w P)) (C =) (C w_0 + ..h + w_l))
             (list #f (C =) (C - (@par (@ lg r_0) + ..h + (@ lg r_l))))
             (list #f (C =) (C - (@ lg (r_0 times ..h times r_l)))))
       "因此, 通过找到最短路径, 我们就会找到具有最大收益的路径, 此外收益将是" (C (@sp 2 (- (@ w P)))) "."))
   ((Exercise "58.1")
    "在货币兑换的例子中, 负权重环意味着什么?")
   (Para "负权重对于最短路径的影响"
         "考虑一个具有负边权重的图. 这个图上的最短路径总是良定义的吗?")
   (P "为了回答这个问题, 考虑两种情形."
      (Ul (Li "首先, 假定该图没有任何总权重为负的环, 即对于任意的环, 该环上边的权重之和不小于零. 在这种情形下, "
              "我们可以得出结论, 任意两个顶点之间都存在一条简单的 (即不包含环的) 最短路径.")
          (Li "其次, 假定该图有一个总权重为负的环. 在这种情形下, 任何经过这个环中某个顶点的最短简单路径, "
              "都可以通过用该环扩展路径而变得更短. 此外, 这个过程可以重复, 最终允许我们证明最短路径是" (C - inf) ".")))
   (P "基于这一分析, 我们期望一个最短路径算法在遇到负权重环时提醒我们. 换言之, 如果存在一个相关的负权重环, "
      "那么算法应该终止并指示这样一个环的存在, 否则的话, 算法应该按照期望计算最短路径.")
   ((Exercise "58.2")
    "证明: 如果一个图没有负权重环, 那么任意两个顶点之间都存在一条简单的最短路径.")
   (Para "负权重下的Dijkstra算法"
         "回忆一下, Dijkstra算法假定 (边) 权重非负. 这一假定允许算法只考虑 (没有环的) 简单路径, "
         "并且迭代地由较短的最短路径构造更长的最短路径. 没有负权重对于这一方法是至关重要的, 而支撑该方法的"
         (Lnk "lem-57.1" "Dijkstra性质") "在负权重存在时并不成立.")
   ((Example "58.2")
    "为了看出Dijkstra性质在负边权重的情况下于何处失败, 考虑以下例子."
    fig-negative
    "Dijkstra算法会访问" $b "然后访问" $a ", 从而让" $b "留有距离" $2 "而不是正确的距离" $1
    ". 问题在于当Dijkstra算法访问" $b "时, 它没有考虑到存在一条从" $a "到" $b
    "的更短路径的可能性 (而这在边权重非负时是不可能的).")
   (Sec "58.2" "Bellman-Ford算法")
   (Para "Bellman-Ford背后的直觉"
         "为了发展一些关于在具有负边权重的图中寻找最短路径的直觉, 让我们回忆最短路径的子路径性质. "
         "这个性质陈述了最短路径的任何子路径都是 (其端点之间的) 最短路径. 不论边权重如何, 子路径性质都成立.")
   (P "Dijkstra算法利用这个性质, 办法是由较短的路径构建更长的路径, 即按照非递减的次序构建最短路径. "
      "在负边权重的情况下, 这不再行得通了, 因为路径可能随着我们添加边而变得更短.")
   (P "存在另一种利用同一性质的方式: 构建包含越来越多的边的路径. 为了看出如何做到, "
      "设我们已经找到了从一个源到所有顶点的具有" $k "条或更少的边 (或者说" (Q "跳")
      ") 的最短路径. 我们可以由" $k "跳或更少跳的最短路径计算" (C (@par k + 1))
      "跳或更少跳的最短路径, 办法是如果将路径扩展一条边会导致更短的路径就这么做, 否则就保持不变. "
      "如果图没有任何负权重环, 那么所有最短路径都是简单的, 因而包含" (C (@abs V) - 1)
      "条或更少的边. 因此, 我们只需要重复这个过程顶点数目那么多次. 这就是" (Lnk "alg-58.2" "Bellman-Ford算法")
      "背后的基本想法, 其细节将在本章的剩余部分给出.")
   ((Definition "58.1" $k "跳距离")
    "对于一个图" $G ", " (Term $k "跳距离") " (记作" (C (@ ,dG^k u v)) ") 是在只考虑至多具有" (C k >= 0) "条边的路径时, 从" $u "到" $v
    "的最短路径. 如果不存在这样的具有" $k "条或更少的边的路径, 那么" (C (@ ,dG^k u v) = inf) ".")
   (P (B "计算" $k "跳距离. ")
      "给定" (C G = (@tup V E)) ", 现在设我们已经计算了到所有顶点" (C v elem V) "的" $k "跳距离" (C (@ ,dG^k s v))
      ". 为了求得到" $v "的" (C (@par k + 1)) "跳距离, 我们考虑" $v "的入边, 并挑选到该顶点的这样的最短路径, 其使用" $k
      "条边到达一个入邻居" $u ", 即" (C (@ ,dG^k s u)) ", 然后走边" (C (@tup u v)) ", 即"
      (CB (@ (@sp delta (k + 1)) v)
          = (@ min (@ (@sp delta k) v)
               ((@min (x elem (@ (@sp N -) v))) (@par (@ (@sp delta k) x) + (@ w x v))))
          dot)
      "回忆一下, " (C (@ (@sp N -) v)) "指示顶点" $v "的入邻居.")
   ((Example "58.3")
    "在以下的图" $G "中, 设我们已经找到了从源" $s "到诸顶点的使用" $k "条或更少的边的最短路径. 每个顶点" $u "都标记以其到" $s "的"
    $k "距离, 记作" (C (@ ,dG^k s u)) ". 使用" (C k + 1) "条或更少的边到" $v "的最短路径的权重是"
    (MB (C (@ min ,(Mtable #:attr* '((columnalign "left"))
                           (Mtr (Mtd (C (@ ,dG^k s v) cm)))
                           (Mtr (Mtd (C (@ min ((@ ,dG^k s a) + 3) ((@ ,dG^k s b) - 6) ((@ ,dG^k s c) + 5)))))))))
    "至多具有" (C k + 1) "条边的最短路径的权重为" (C -2) ", 并且经过顶点" $b "."
    fig-hops)
   (Para "迭代地计算最短路径"
         "既然我们知道了" (Lnk "eg-58.3" "如何构造具有更多跳的最短路径")
         ", 我们可以迭代这一方法以得到一个计算" (C G = (@tup V E)) "中从源" (C s elem V) "出发的最短路径的算法, 如下."
         (Ul (Li "从确定所有" (C v elem V) "的" (C (@ ,dG^0 s v)) "开始. 既然除了源之外没有其他顶点能够以长度为" $0
                 "的路径到达, 我们有:"
                 (Ul (Li (C (@ ,dG^0 s s) = 0) ", 以及")
                     (Li "对于所有" (C v != s) "有" (C (@ ,dG^0 s v) = inf) ".")))
             (Li "接着, 迭代地对于每一轮" (C k > 0) ", 使用诸" (C (@ ,dG^k s cdot)) "并行地对于每个顶点计算"
                 (C (@ ,dG^k+1 s v)) ", 正如" (Lnk "eg-58.3" "上文所述") ".")))
   (P "剩下的唯一问题是何时停止迭代. 注意到因为一个顶点的" (C (@par k + 1)) "跳距离是根据" $k
      "跳距离计算的, 如果所有顶点的" (C (@par k + 1)) "跳距离相对于" $k "跳距离保持不变, 那么" (C k + 2)
      "跳距离也会是一样的. 因此, 当一次迭代没有使得顶点的距离产生变化时, 我们就可以停止.")
   (P "但是, 我们能保证停止吗? 如果我们有从源可达的负权重环, 那么就不能, 因为这样一个环在每次迭代中都会减小某些顶点的距离. "
      "但是, 我们可以检测负环, 办法是检查距离在" (C (@abs V)) "次迭代之后没有收敛, 因为图中的一条简单 (无环) 路径可以包括至多"
      (C (@abs V) - 1) "条边, 并且在没有负权重环的情况下, 总是存在一条简单的最短路径.")
   ((Algorithm "58.2" "Bellman-Ford算法")
    "下面的伪代码展示了用于在加权图中计算最短路径的Bellman-Ford算法, 其中边权重可以是负的. 该算法终止, "
    "并且要么返回所有从源" $s "可达的顶点的最短路径的权重, 要么指示该图具有一个负权重环."
    (P "该算法运行直至收敛, 或者直至已经执行了" (C (@abs V)) "次迭代. 如果在" (C (@abs V))
       "次迭代之后距离没有收敛, 那么算法得出结论, 存在一个从源顶点可达的负权重环, 并返回" (Code "None")
       " (第8行). {译注: 原文此处写作第9行, 应为笔误.}")
    (Prog #:n #t
          (0 BellmanFord (@par G = (@tup V E)) s =)
          (1 let)
          (2 BF D k =)
          (3 let)
          (4 (@ ,D_in v) = (@min (u elem (@ ,N-G v))) (@par (@ix D u) + (@ w u v)) ,(Cm "最小的入距离."))
          (4 D^ = (@cur v \|-> (@ min (@ix D v) (@ ,D_in v)) : v elem V) ,(Cm "新的距离."))
          (3 in)
          (4 if (@par k = (@abs V)) then (@tt "None") ,(Cm "负环, 退出."))
          (4 else if (@par all (@cur (@ix D v) = (@ix D^ v) : v elem V)) then)
          (5 (@tt "Some") D ,(Cm "没有变化, 所以返回距离."))
          (4 else BF D^ (@par k + 1) ,(Cm "重复."))
          (3 end)
          (2 D_0 = (@cur v \|-> inf : v elem V setminus (@set s)) union (@cur s \|-> 0) ,(Cm "初始距离."))
          (1 in BF D_0 0 end)))
   ((Example "58.4")
    "下面展示了Bellman-Ford算法的若干步骤. 方框中的数字指示当前的距离, 并且突出显示了在每一步中发生变化的那些距离."
    fig-bf)
   ((Theorem "58.1" "Bellman-Ford的正确性")
    "给定一个有向加权图" (C G = (@tup V E w)) ", " (C w : E -> RR) ", 以及一个源" $s ", " (C BellmanFord)
    "算法要么对于所有从" $s "可达的顶点返回" (C (@ delta_G s v)) ", 要么指示" $G "中存在一个从" $s "可达的负权重环.")
   (Proof "根据对于路径中边的数目" $k "的归纳. 基本情形是正确的, 因为" (C D_s = 0) ". 对于所有" (C v elem V setminus s)
          ", 在每一步中, 一条至多具有" (C k + 1) "条边的最短" (C (@tup s v)) "路径必然由一条至多具有" $k "条边的最短"
          (C (@tup s u)) "路径后跟单独一条边" (C (@tup u v)) "构成. 因此, 如果我们取这些的最小值, "
          "我们就会得到至多具有" (C k + 1) "条边的总体最短路径. 对于源, 自边会维持" (C D_s = 0)
          ". 该算法只有在存在可达的负权重环时才能进行到" $n "轮. 否则的话, 到每个" $v
          "的最短路径都是简单的, 并且可以由至多" $n "个顶点构成, 因而有" (C n - 1) "条边.")
   (Sec "58.3" "代价分析")
   (PId "bf-data" (B "数据结构. ")
         "为了分析Bellman-Ford的代价, 我们首先确定算法中每个结构的表示. 对于距离结构" $D
         ", 我们使用一个将顶点映射至其距离的表. 对于图, 我们考虑两种不同的表示, 一种使用表, 另一种使用序列. 在每种情形下, "
         "我们都将图表示为一个从每个顶点" $v "到另一个内层映射的映射, 该内层映射从每个入邻居" $u "映射至" (C (@ w u v))
         ". 相应地, 我们用一个表或一个序列来表示该映射.")
   (PId "bf-table-cost" (B "使用表的代价. ")
         "考虑" (Lnk "alg-58.2" "Bellman-Ford算法") "一轮的代价, 即对于" (C BF)
         "的一次调用, 排除递归调用. 唯一非平凡的计算在第5, 6, 9行.")
   (P "第5行和第6行在顶点上进行" (C tabulate) ". 如" (Lnk "cost-42.5" "使用BST的表的代价规格") "所示, 在顶点上进行" (C tabulate)
      "的代价是每个顶点的功之和, 以及跨度的最大值加上" (C (@ O (lg n))) ".")
   (P "现在考虑第5行."
      (Ul (Li "第一, 算法使用" (C find G v) "找到图中的邻居. 这需要" (C (@ O (lg (@abs V)))) "的功和跨度.")
          (Li "第二, 算法在入邻居上执行一次" (C map) ". " (C map) "的每个位置都需要一次在距离表中对于" (C (@ix D u))
              "的查找, 一次在权重表中对于" (C (@ w u v)) "的查找, 以及一次加法. 查找操作花费" (C (@ O (lg (@abs V)))) "的功和跨度.")
          (Li "第三, 算法在入邻居上进行归约以确定经过一个入邻居的最短路径. 这需要" (C (@ O (1 + (@abs (@ ,N-G v))))) "的功和"
              (C (@ O (lg (@abs (@ ,N-G v))))) "的跨度. {译注: 原文前一处写作" (C (@ N_G v)) ", 漏掉了上标.}")))
   (P "第6行执行一次" (C tabulate) ", 对于每个顶点取" (C (@ix D v)) "和" (C (@ ,D_in v))
      "的最小值, 这对于每个顶点需要常数的功. 使用" (C n = (@abs V)) "和" (C m = (@abs E)) ", 我们可以将第5行和第6行的功写成"
      (Calc (list (C (@ ,W_BF n m)) (C =)
                  (C (@ O ((@sum (v elem V))
                           (@par lg n + (@abs (@ ,N-G v)) + (@sum (u elem (@ ,N-G v))) (@par 1 + lg n))))))
            (list #f (C =) (C (@ O ((@par n + m) lg n)))))
      "第一项是用于查询当前距离的, 第二项是用于归约的, 而第三项是在邻居上进行映射的代价.")
   (P "类似地, 我们可以通过将顶点上的和替换为最大值来写出跨度:"
      (Calc (list (C (@ ,S_BF n m)) (C =)
                  (C (@ O ((@max (v elem V))
                           (@par lg n + lg (@abs (@ ,N-G v)) + (@max (u elem (@ ,N-G v))) (@par 1 + lg n))))))
            (list #f (C =) (C (@ O (lg n)))))
      "第9行执行一次" (C tabulate) "和一次" (C reduce) ", 因此需要" (C (@ O (n lg n))) "的功和" (C (@ O (lg n))) "的跨度.")
   (P "因为轮数 (对于" (C BF) "的调用次数) 以" $n
      "为界, 并且因为诸轮是顺序的, 我们将每一轮的功和跨度乘以调用次数来计算总的功和跨度, 假定" (C m >= n) ", 它们是"
      (Calc (list (C (@ ,W_BF n m)) (C =) (C (@ O (n i* m lg n))))
            (list (C (@ ,S_BF n m)) (C =) (C (@ O (n lg n))))))
   (Para "使用序列的代价"
         "如果我们假定图是可枚举的, 那么顶点由整数" (C (@set 0 1 ... ((@abs V) - 1)))
         "标识, 我们可以使用序列来表示图. 因此, 我们可以使用序列而非表来表示算法所用的" (Lnk "bf-data" "三个映射")
         ". 特别地, 我们可以对于图和入邻居使用一个" (Lnk "sec-52.3.3" "邻接序列")
         ", 并对于距离使用一个数组序列. 这将查询入邻居或距离的功从" (C (@ O (log n))) "改进到了" (C (@ O 1))
         ". 重走" (Lnk "bf-table-cost" "先前分析") "的步骤并使用改进后的代价, 我们得到:"
         (Calc (list (C (@ ,W_BF n m)) (C =)
                     (C (@ O ((@sum (v elem V))
                              (@par 1 + (@abs (@ ,N-G v)) + (@sum (u elem (@ ,N-G v))) 1)))))
               (list #f (C =) (C (@ O (n + m))))
               (list (C (@ ,S_BF n m)) (C =)
                     (C (@ O ((@max (v elem V))
                              (@par 1 + lg (@abs (@ ,N-G v)) + (@max (u elem (@ ,N-G v))) 1)))))
               (list #f (C =) (C (@ O (lg n)))))
         "因此, 假定" (C m >= n) ", 使用序列的" (C BellmanFord) "的总体复杂度是"
         (Calc (list (C (@ W n m)) (C =) (C (@ O (n i* m))))
               (list (C (@ S n m)) (C =) (C (@ O (n lg n)))))
         "因此, 使用数组序列将功减少了一个" (C (@ O (lg n))) "因子.")))
(define ch59
  (list
   (Ch "59" "Johnson算法")
   (P "Johnson算法解决全对最短路径 (APSP) 问题. 它允许负权重, 并且比简单地从每个源运行Bellman-Ford算法显著地更高效. "
      "它使用了一个巧妙的技巧来调整权重并消除负权重, 而不改变最短路径.")
   (Para "由单源到全对"
         "解决APSP问题的一种方式是从每个顶点运行Bellman-Ford算法. 对于一个具有" $n "个顶点和" $m
         "条边的图, 这给出了一个总的功为"
         (CB (@ W n m) = (@ O (m i* n)) times n = (@ O (m i* (@sp n 2))))
         "的算法.")
   (P "Johnson算法对此进行了改进, 它使用Dijkstra算法来寻找从每个源顶点出发的最短路径, 并使用更昂贵的Bellman-Ford算法来调整权重. "
      "Johnson算法分两个阶段进行."
      (Ol (Li "第一阶段运行Bellman-Ford算法, 并使用其结果来更新边上的权重并消除所有的负权重.")
          (Li "第二阶段并行地从每个顶点运行Dijkstra算法.")))
   (P "对于一个具有" $n "个顶点和" $m "条边的图, Johnson算法具有以下代价:"
      (GTable
       (list "" "功" "跨度")
       (list (Span (C 1 times) " Bellman-Ford") (C (@ O (m i* n))) (C (@ O (n log n))))
       (list (Span (C n times) " Dijkstra") (C n times (@ O (m log n))) (C (@ O (m log n))))
       (list "总计" (C (@ O (m i* n log n))) (C (@ O (m log n)))))
      "其功比朴素的" (C (@ O (m i* (@sp n 2)))) "的界改进了一个" (C n / log n)
      "因子, 而跨度不超过单独一次Dijkstra. 因此并行度是" (C (@ Theta n)) ", 这是显著的.")
   (Para "势"
         "为了更新图上的权重, 我们会使用Bellman-Ford来给每个顶点" $v "赋予一个" (Q "势") (C (@ p v))
         ". 然后我们加上和减去每条边的端点上的势以得到新的权重. 这一调整改变了图中路径的权重, "
         "但是它不会改变任意两个顶点之间的最短路径 (即其边的序列). 以下引理更形式化地确立了这一性质.")
   ((Lemma "59.1" "路径势")
    "考虑一个加权图" (C G = (@tup V E w)) ", 以及任意的赋值" (C (@ p v) : V -> RR) ". 对于"
    (CB (@ w^ u v) = (@ w u v) + (@ p u) - (@ p v) cm)
    "以及" (C G^ = (@tup V E w^)) ", 我们有:"
    (CB (@ delta_G u v) = (@ ,dG^ u v) - (@ p u) + (@ p v) dot))
   (Proof (B "概要: ") "沿着任意的路径, 除了第一个和最后一个之外, 所有的势都抵消了, 因为每个势都从进入的边中减去, 并加到离开的边上. "
          "因此, 一条路径的总权重是原来的权重" (C + (@ p u) - (@ p v)) ". 既然这只依赖于" $u "和" $v ", 哪条路径是从" $u "到" $v
          "的最短路径并不改变, 而权重上的变化 (" (C (@ p u) - (@ p v)) ") 可以被减掉."
          (P (B "完整证明: ") "考虑任意一条从" $u "到" $v "的边的路径" (C P = (@seq (@tup h_0 t_0) ..h (@tup h_l t_l)))
             ". 这里" $h "和" $t "指的是每条边的头和尾, 因而" (C h_0 = u) ", " (C t_l = v) ", 并且对于" (C 0 <= i < l) "有"
             (C t_i = (@sb h (i + 1))) ". 在原来的图中, 路径长度是"
             (CB (@ w P) = (@sum (i = 0) l) (@ w h_i t_i) dot)
             "在修改后的图中, 路径长度是"
             (Calc (list (C (@ w^ P)) (C =) (C (@sum (i = 0) l) (@par (@ w h_i t_i) + (@ p h_i) - (@ p t_i))))
                   (list #f (C =) (C (@ w P) + (@sum (i = 0) l) (@ p h_i) - (@sum (i = 0) l) (@ p t_i))))
             "现在如果我们看右边的两个和, 并且给定" (C (@sb h (i + 1)) = t_i)
             ", 那么除了第一个和的第一项以及第二个和的最后一项之外, 其余所有项都成对抵消. 这只剩下了"
             (C (@ p h_0) - (@ p t_l) = (@ p u) - (@ p v)) ". 因此"
             (CB (@ w^ P) = (@ w P) + (@ p u) - (@ p v) dot)
             "既然" (C (@ p v)) "和" (C (@ p u)) "对于任何从" $u "到" $v "的路径都是相同的, 这并不改变从" $u "到" $v
             "的哪条 (或哪些) 路径是最短的, 而只是改变该路径的权重. 因此"
             (CB (@ ,dG^ u v) = (@ delta_G u v) + (@ p u) - (@ p v) cm)
             "这给出了"
             (CB (@ delta_G u v) = (@ ,dG^ u v) - (@ p u) + (@ p v) dot)))
   ((Algorithm "59.1" "Johnson算法")
    "Johnson算法的伪代码如下所示. 它首先向图中添加一个虚拟的源顶点" $s ", 以及源和所有其他顶点之间的零权重边. 然后, "
    "它在这个图上运行" (Lnk "alg-58.2" "Bellman-Ford算法") ", 并使用计算得到的最短路径来调整权重. 如" (ERef "引理" "59.2")
    "所确立的, 这一调整从图中消除了所有的负权重. 最后, 它对于每个顶点" $u "运行" (Lnk "alg-57.2" "Dijkstra算法") ", 并返回从" $u
    "到所有其他 (可达的) 顶点的距离."
    (Prog
     (0 JohnsonAPSP (@par G = (@tup V E w)) =)
     (0 let)
     (1 (@sp G +) = ,(Txt "向" (C G) "添加一个虚拟顶点" (C s) ","))
     (4 ,(Txt "以及从" (C s) "到所有" (C v elem V) "的零权重边."))
     (1 D = (@ BellmanFord (@sp G +) s))
     (1 (@ w^ u v) = (@ w u v) + (@ix D u) - (@ix D v) ,(Cm (C (@ w^ u v) >= 0)))
     (1 G^ = (@tup V E w^))
     ()
     (1 Dijkstra^ u =)
     (2.5 let (@sb Delta u) = Dijkstra G^ u)
     (2.5 in (@cur (@tup u v) \|-> (@par d - (@ix D u) + (@ix D v)) : (@par v \|-> d) elem (@sb Delta u)) end)
     (0 in ,(Munder (Mo "&bigcup;" #:attr* '((movablelimits "true"))) (C u elem V)) (@par Dijkstra^ u) end)))
   ((Example "59.1")
    "作为Johnson算法的一个例子, 考虑左边的图."
    fig-johnson-1
    "在右边我们展示了添加源" $s "以及从它到所有其他顶点的边之后的图."
    (P "我们现在在这个图上运行Bellman-Ford算法. 它给出了下面左图方框中所展示的距离.")
    fig-johnson-2
    "在右边我们展示了权重被更新以使得" (C (@ w^ u v) = (@ w u v) + (@ix D u) - (@ix D v)) "之后的图. 这个图没有负权重环."
    (P "例如, 为了计算从" $a "到" $d "的距离, 我们可以使用"
       (C (@ delta_G a d) = (@ ,dG^ a d) - (@ix D a) + (@ix D d)) ", 这给出了正确的距离" (C 0 + 0 + (@par -4) = -4) ".")
    (P "所有的" (C (@ ,dG^ u v)) "都是使用Dijkstra算法计算的."))
   ((Lemma "59.2" "非负权重")
    "对于" (C (@ p v) = (@ ,dG+ s v)) ", 所有的边权重" (C (@ w^ u v) = (@ w u v) + (@ p u) - (@ p v)) "都是非负的.")
   (Proof (B "概要: ") "对于一条权重为" (C - a) "的原来的边" (C (@tup u v)) ", 到" $v "的距离必然比到" $u "的距离至少小" $a
          ". 这一差值" (C (@ p u) - (@ p v) >= a) "会抵消掉负边."
          (P (B "完整证明: ") "子路径性质告诉我们:"
             (CB (@ ,dG+ s v) <= (@ ,dG+ s u) + (@ w u v) dot)
             "既然最短路径不可能比经过" $u "的最短路径更长, 我们有:"
             (Calc (list (C 0) (C <=) (C (@ ,dG+ s u) + (@ w u v) - (@ ,dG+ s v)))
                   (list #f (C =) (C (@ w u v) + (@ ,dG+ s u) - (@ ,dG+ s v)))
                   (list #f (C =) (C (@ w u v) + (@ p u) - (@ p v))))
             "{译注: 原文在这个完整证明中将" dG+ "均写作" dG^ ", 应为笔误.}"))
   (Note "注意到" (Lnk "alg-59.1" "Johnson算法") "中的" (C Dijkstra)
         "函数重新调整了路径权重, 以消去势的影响. 这一重新调整保证了最终的距离是正确的距离.")
   (Remark "尽管我们将从" (Q "虚拟") "源到每个顶点的权重设置为零, 但是对于每条边的任意有限权重都是可以的. 事实上, "
           "重要的只是从源到" (C G^) "中所有顶点的距离是非无穷的. 因此, 如果在原来的图" $G
           "中存在一个可以到达所有其他顶点的顶点, 那么我们可以将其用作源, 而没有必要添加一个新的源.")))
(define aps_p16 (append ch57 ch58 ch59))
