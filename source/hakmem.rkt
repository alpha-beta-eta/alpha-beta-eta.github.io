#lang racket
(provide hakmem.html)
(require "hakmem_defs.rkt"
         "hakmem_p1.rkt" "hakmem_p2.rkt" "hakmem_p3.rkt"
         "hakmem_p4.rkt" "hakmem_p5.rkt" "hakmem_p6.rkt")
(define (People where . str*)
  (P where (Ul (Li (string-append* str*)))))
(define front
  (list
   (P "M. Beeler, R. W. Gosper, R. Schroeppel. 原文标题为" (Q "HAKMEM")
      ", 麻省理工学院人工智能实验室, A.I. Memo No. 239, 1972年2月.")
   (H2 "翻译术语对照")
   (CTable #:attr* '((cellpadding "3"))
    (Row (B "英文") (B "中文"))
    (Row "item" "条目")
    (Row "hacker" "黑客")
    (Row "recurrence" "递推")
    (Row "discriminant" "判别式")
    (Row "continued fraction" "连分数")
    (Row "approximant" "渐近分数")
    (Row "regular (continued fraction)" "正则")
    (Row "homographic function" "单应函数")
    (Row "forward difference" "前向差分")
    (Row "multinomial coefficient" "多项式系数")
    (Row "partition" "分拆")
    (Row "amicable pair" "亲和数对")
    (Row "prime decade" "素数十元组")
    (Row "squared square, squared rectangle" "完美正方形, 完美矩形")
    (Row "dissection" "剖分")
    (Row "polyomino, pentomino" "多联方块, 五联方块")
    (Row "hexiamond" "六联三角形")
    (Row "peg solitaire" "孔明棋")
    (Row "indicator (of a position)" "(局面的) 指标")
    (Row "flow" "流")
    (Row "iterated function" "迭代函数")
    (Row "spacefilling curve" "空间填充曲线")
    (Row "parity number" "奇偶数")
    (Row "arithmetic-geometric mean" "算术几何平均")
    (Row "loop detector" "循环检测器")
    (Row "display hack" "显示技巧")
    (Row "to bum" "抠")
    (Row "normalize" "规格化")
    (Row "one-shot" "单稳电路"))
   (H2 "序言")
   (P "编撰本文, 是希望记录下人们在这里做的各种随机的事情, 从而能够省去一些重复的努力" --
      "除非是为了好玩.")
   (P "以下是一些鲜为人知的数据, 计算机黑客可能会感兴趣. 这些条目和例子是如此粗略, "
      "以至于要解读它们, 可能需要比非黑客所能鼓起的更多的诚意和好奇心. 毫无疑问, 其中很少有新的东西, "
      "但是如今这很难说. 所以我们必须满足于给你一点洞察, 或者为你节省一些周期, 并且欢迎更多的条目投稿, 不论新旧.")
   (P "条目到各章的分类甚至比必要的还要不合逻辑. 这是因为后来的阐述往往会改变看待许多条目的视角, "
      "而且 (但愿) 这种阐述在出版之后还会继续下去, 因为这份文本以" (Q "机器可处理")
      "的形式保存着. 我们预先原谅任何被这糟糕的排版吓退的人.")
   (People "文中提到的人, 来自A. I. 实验室:"
           "Marvin Minsky, Bill Gosper, Michael Beeler, John Roe, Richard Stallman, Jerry Freiberg, "
           "Rich Schroeppel, Michael Speciner, Gerald Sussman, Joe Cohen, David Waltz, David Silver")
   (People "曾经在A. I. 实验室, 但现在在别处:"
           "Jan Kok, Rici Liknaitzky, Peter Samson, Roger Banks, Mike Paterson, "
           "William Henneman, George Mitchell, Stuart Nelson, Rollo Silver")
   (People "在Digital Equipment Corporation:"
           "Jud Lenard, Ben Gurley (已故), Dave Plumer, Steve Root")
   (People "在M.I.T.的其他地方:"
           "Gene Salamin, Eric Jensen, Edward Fredkin, PDP-1黑客们, Frances Yao")
   (People "曾经在M.I.T., 但现在在别处:"
           "Jackson Wright, Malcolm Rayfield, Steve Brown")
   (People "在法国:" "Marco Schutzenberger, Henry Cohen")
   (People "在Computer Corporation of America:" "Bill Mann")
   (People "在BBN:" "Robert Clements")
   (P (B "告诫: ") "有些材料是非常圈内的" -- "许多读者将不得不原谅那些隐晦的提及.")
   (P "标签" (Q "问题") "并不总是意味着练习; 如果没有给出解答, 那就意味着我们没能解决它. "
      "如果你解决了这里的某个问题, 请告诉我们.")
   (P "除非另有说明, 所有的计算机程序都是用PDP-6/10汇编语言写的.")))
(define hakmem.html
  (apply TnTmPrelude
         #:title "HAKMEM"
         #:css "styles.css"
         (H1. "HAKMEM")
         (append front hakmem_p1 hakmem_p2 hakmem_p3 hakmem_p4 hakmem_p5 hakmem_p6)))
