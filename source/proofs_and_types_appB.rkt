#lang racket
(provide proofs_and_types_appB)
(require SMathML "proofs_and_types_defs.rkt")
(define $1:bold (Mn "1" #:attr* '((mathvariant "bold"))))
(define $0:bold (Mn "0" #:attr* '((mathvariant "bold"))))
(define $simeq (Mo "&simeq;"))
(define $_A (Seq $A))
(define $_B (Seq $B))
(define $_D (Seq $D))
(define $_E (Seq $E))
(define $_A^ (Seq $A^))
(define $_B^ (Seq $B^))
(define $A- (Dual $A))
(define $B- (Dual $B))
(define $C- (Dual $C))
(define $AxB (&tensor $A $B))
(define $AxBxC (&tensor (@ $AxB) $C))
(define $A-pB- (&par $A- $B-))
(define $W? (: (Sf "W") (Rm "?")))
(define $C? (: (Sf "C") (Rm "?")))
(define $D? (: (Sf "D") (Rm "?")))
;in display style the operator &oplus; would be enlarged
(define (Small x) (Mstyle #:attr* '((displaystyle "false")) x))
;several lines of rules or equations
(define (Stack . x*)
  (apply Tab #:attr* '((rowspacing "0.8em")) "center" (map list x*)))
(define $or-to (Mtext "或者"))
;a rule with a double bar, standing for several structural rules
(define (DRule x y)
  (Mtable #:attr* '((rowspacing "0"))
          (Mtr (Mtd x #:attr* '((style "padding: 0 0 0.15em 0"))))
          (Mtr (Mtd y #:attr* '((style "border-top: 3px double; padding: 0.15em 0 0 0"))))))
;a proof without the heading
(define (Pf0 . html*)
  (keyword-apply Div '(#:attr*) '(((class "proof"))) (append html* (list Q.E.D.))))
;proof nets, drawn in absolute coordinates; (x, y) is the upper left corner
(define (net x y w h . svg*)
  (diagram w h
           (apply G #:attr* `((transform ,(format "translate(~a, ~a)" (- x) (- y)))) svg*)))
;the invisible strut gives all labels the same height and depth, hence the same baseline
(define $strut
  (Mpadded #:attr* '((width "0"))
           (Mphantom $lp0 $A-)))
(define (lab x y e) (:math x y #:w 180 #:h 36 #:size 16.6 (: $strut e)))
;the letter of a negative atom, rather than the whole label, is centred at x
(define (neg x y e) (lab (+ x 5) y e))
(define (bar x1 x2 y) (:seg x1 y x2 y))
(define (dots x y) (:math x y #:w 40 #:h 36 #:size 16.6 $..v))
(define (link . d*)
  (:path (let iter ((d (cddr d*)) (r (format "M ~a ~a" (car d*) (cadr d*))) (v? #t))
           (if (null? d)
               r
               (iter (cdr d) (format "~a ~a ~a" r (if v? "V" "H") (car d)) (not v?))))))
;(x, y) is the centre of the topmost formula A
(define (tree x y)
  (list (lab x y $A) (lab (+ x 30) y $B)
        (bar (- x 8) (+ x 38) (+ y 15))
        (lab (+ x 15) (+ y 29) $AxB) (lab (+ x 71) (+ y 29) $C)
        (bar (- x 11) (+ x 81) (+ y 44))
        (lab (+ x 35) (+ y 58) $AxBxC)))
(define cut-net
  (apply net 170 205 540 150
         (append
          (tree 185 268)
          (list (link 185 256 236 421 318) (link 215 256 216 464 318)
                (link 256 285 268 338 318)
                (link 507 318 275 689 318) (link 539 318 295 610 318)
                (neg 338 328 $C-) (lab 447 328 $A-pB-) (lab 522 328 $AxB)
                (bar 415 546 344)
                (neg 610 328 $B-) (neg 689 328 $A-)))))
(define proofs_and_types_appB
  (list
   (App "B" "什么是线性逻辑?")
   (P "Yves Lafont著")
   (P "线性逻辑最初是在coherence语义中被发现的 (见第" (SecRef "12") "章). 现在它看起来是对于证明论和计算机科学中"
      "所出现的基本问题的一种很有前途的进路.")
   (P "在通常的 (经典或者直觉主义) 逻辑中, 你可以想用一个假设多少次就用多少次: 这一特性由相继式演算的" (Em "削弱")
      "和" (Em "收缩") "规则所表达. 有很好的理由去考虑一种没有这些规则的逻辑:"
      (Ul (Li "从证明论的角度来看, 它除去了经典逻辑的病态情况 (见下一节), 并引入了一种新的不变量 (证明网).")
          (Li "从计算机科学的角度来看, 它给出了对于惰性, 副作用和内存分配等问题的一种新的进路 "
              (Cite* "GirLaf" "Laf87" "Laf88") ", 而且在并行方面有着很有前途的应用.")))
   (Sec "B.1" "经典逻辑不是构造性的")
   (P "直觉主义逻辑被称为" (Em "构造性的") ", 是因为证明和算法之间的对应 (Curry-Howard同构, 第" (SecRef "3")
      "章). 所以, 例如, 如果我们证明了一个公式" (Exi (&in $n $NN) (app $P $n))
      ", 那么我们就可以给出一个满足性质" $P "的整数" $n ".")
   (P "对于经典逻辑, 这样一种解释是不可能的: 不存在把证明看成算法的合理方式. 事实上, 经典逻辑" (Em "没有指称语义")
      ", 除了那个将相同类型的所有证明都等同起来的平凡语义. 这与切消的" (Em "非确定性") "行为有关 (第"
      (SecRef "13") "章).")
   (P "的确, 我们有两种不同的方式来归约一个切"
      (MB (LRule Cut (&\|- $_A (&cm $C $_B)) (&\|- (&cm $_D $C) $_E)
                 (&\|- (&cm $_A $_D) (&cm $_B $_E))))
      "其中公式" $C "在两侧都是由削弱 (或者收缩) 引入的. 例如, 一个证明"
      (MB (LRule Cut
                 (LRule RW (Ded (&\|- $_A $_B)) (&\|- $_A (&cm $C $_B)))
                 (LRule LW (Ded (&\|- $_D $_E)) (&\|- (&cm $_D $C) $_E))
                 (&\|- (&cm $_A $_D) (&cm $_B $_E))))
      "归约为"
      (MB (split32 (DRule (Ded (&\|- $_A $_B)) (&\|- (&cm $_A $_D) (&cm $_B $_E)))
                   $or-to
                   (DRule (Ded (&\|- $_D $_E)) (&\|- (&cm $_A $_D) (&cm $_B $_E)))))
      "(其中双横线是一连串的削弱和交换), 这取决于我们先看左侧还是先看右侧.")
   (P "特别地, 如果我们有同一个公式" $B "的两个证明" $pi "和" $pi^ ", 而" $C "是任意的公式, 那么证明"
      (MB (LRule RC
                 (LRule Cut
                        (LRule RW (Ded #:from $pi (\|- $B)) (\|- $C $B))
                        (LRule LW (Ded #:from $pi^ (\|- $B)) (&\|- $C $B))
                        (\|- $B $B))
                 (\|- $B)))
      "归约为"
      (MB (split32 (DRule (Ded #:from $pi (\|- $B)) (\|- $B))
                   $or-to
                   (DRule (Ded #:from $pi^ (\|- $B)) (\|- $B))))
      "其中双横线是一次削弱 (在第一种情形下还带有一次交换) 后面跟着一次收缩.")
   (P "但是你肯定会承认, 在两种情形下,"
      (MB (DRule (\|- $B) (\|- $B)))
      "本质上什么也不是. 所以" $pi "和" $pi^ "是通过归约同一个证明而得到的, 它们在指称上必然是相等的.")
   (P "更一般地, 一个给定的相继式" (&\|- $_A $_B) "的所有证明都被等同了起来. 所以经典逻辑是" (Em "不一致的")
      ", 这不是从" (Em "逻辑") "的角度来看的 (" $bottom "不是可证明的), 而是从" (Em "算法")
      "的角度来看的. 这也由以下事实 (由Joyal注意到) 所表达: "
      (Em "任何带有初始对象" (: $0) "且满足" (: (^ $0 (^ $0 $A)) $simeq $A) "的Cartesian闭范畴都是一个偏序集")
      " (见" (Cite* "LamSco") "第67页).")
   (P "当然, 我们的例子表明, 相继式演算中的切消不满足Church-Rosser性质: 它甚至是以最糟糕的方式发散的! "
      "有两种选择来消除这种病态:"
      (Ul (Li "使演算变得不对称: 这导向" (Em "直觉主义逻辑") ";")
          (Li "禁止结构规则, 除了无害的" (Em "交换") ": 这导向" (Em "线性逻辑") ".")))
   (Sec "B.2" "线性相继式演算")
   (P "我们直接丢弃" (Em "削弱") "和" (Em "收缩") ". " (Em "交换") ", " (Em "恒等") "和" (Em "切")
      "保持不变, 但是逻辑规则需要一些调整: 例如, " $conj "的规则现在是不合适的 (因为第" (SecRef "13.1")
      "节中的切消需要削弱). 事实上, 我们需要" (Em "两个") "合取: 一个" (Em "张量积") " (或者说"
      (Em "累积合取") ")"
      (MB (split32
           (LRule (L: $tensor:label)
                  (&\|- (&cm $_A $C $D) $_B)
                  (&\|- (&cm $_A (&tensor $C $D)) $_B))
           (LRule (R: $tensor:label)
                  (&\|- $_A (&cm $C $_B)) (&\|- $_A^ (&cm $D $_B^))
                  (&\|- (&cm $_A $_A^) (&cm (&tensor $C $D) $_B $_B^)))))
      "以及一个" (Em "直积") " (或者说" (Em "择一合取") "):"
      (MB (split32
           (LRule (: $Lr $1 $with:label)
                  (&\|- (&cm $_A $C) $_B)
                  (&\|- (&cm $_A (&with $C $D)) $_B))
           (LRule (: $Lr $2 $with:label)
                  (&\|- (&cm $_A $D) $_B)
                  (&\|- (&cm $_A (&with $C $D)) $_B))
           (LRule (R: $with:label)
                  (&\|- $_A (&cm $C $_B)) (&\|- $_A (&cm $D $_B))
                  (&\|- $_A (&cm (&with $C $D) $_B))))))
   (P "对偶地, 我们将会有一个" (Em "张量和") $par " (" $tensor "的对偶) 和一个" (Em "直和") $oplus " (" $with
      "的对偶), 带有对称的规则: 左变成右, 反之亦然. 有一种简单的办法来避免这种无聊的重复, 即使用不对称的相继式.")
   (P "为此, 我们引入" (Em "线性否定") ":"
      (Ul (Li "每个原子公式都以两种形式给出: 正的 (" $A ") 和负的 (" $A- "). 根据定义, " $A "的线性否定是" $A-
              ", 反之亦然.")
          (Li "线性否定由" (Em "de Morgan") "律扩展至复合公式:"
              (MB (split32
                   (Calc (list (Dual (@ $AxB)) $= $A-pB-)
                         (list (Dual (@par $A $B)) $= (&tensor $A- $B-)))
                   (Calc (list (Dual (@with $A $B)) $= (&oplus $A- $B-))
                         (list (Dual (@oplus $A $B)) $= (&with $A- $B-))))))))
   (P "线性否定自身不是一个联结词: 例如, 如果" $A "和" $B "是原子公式, 那么" (Dual (@tensor $A $B-))
      "只是" (&par $A- $B) "的一个元记号, 后者按照惯例也写成" (&lpop $A $B) " (" (Em "线性蕴涵")
      "). 注意到" (^ $A (: $bottom $bottom)) "总是" (Em "等于") $A ".")
   (P "一个双侧的相继式"
      (MB (&\|- (&cm $A_1 $..h (_ $A $n)) (&cm $B_1 $..h (_ $B $m))))
      "被替换为:"
      (MB (\|- (_^ $A $1 $bottom) $..h (_^ $A $n $bottom) $B_1 $..h (_ $B $m)))
      "特别地, 恒等公理变成" (\|- $A- $A) ", 而切变成:"
      (MB (LRule Cut (\|- $C $_A) (\|- $C- $_B) (\|- $_A $_B)))
      "当然, 唯一的结构规则是"
      (MB (LRule (Sf "X") (\|- $_A $C $D $_B) (\|- $_A $D $C $_B)))
      "而逻辑规则现在由以下表达:"
      (MB (Stack
           (split32
            (LRule $tensor:label (\|- $C $_A) (\|- $D $_B) (\|- (&tensor $C $D) $_A $_B))
            (LRule $par:label (\|- $C $D $_A) (\|- (&par $C $D) $_A)))
           (split32
            (LRule $with:label (\|- $C $_A) (\|- $D $_A) (\|- (&with $C $D) $_A))
            (LRule (: $1 $oplus:label) (\|- $C $_A) (\|- (&oplus $C $D) $_A))
            (LRule (: $2 $oplus:label) (\|- $D $_A) (\|- (&oplus $C $D) $_A)))))
      "这个约定没有什么深刻之处: 这只是一个节约的问题!")
   (P "单位元 (" $tensor "的" $1:bold ", " $par "的" $bottom ", " $with "的" $top "和" $oplus "的" $0:bold
      ") 也被引入:"
      (MB (Stack
           (split32 (&= (Dual $1:bold) $bottom) (&= (Dual $bottom) $1:bold)
                    (&= (Dual $top) $0:bold) (&= (Dual $0:bold) $top))
           (split32 (LRule $1:bold $ (\|- $1:bold))
                    (LRule $bottom (\|- $_A) (\|- $bottom $_A))
                    (LRule $top $ (\|- $top $_A))
                    (Txt "(" $0:bold "没有规则)")))))
   (P "最后, 失去的结构规则披着逻辑的外衣回来了, 这是通过模态" (Ofc $A) " (" (Em "of course " (: $A)) ") 和"
      (Whynot $A) " (" (Em "why not " (: $A)) "):"
      (MB (Stack
           (split32 (&= (Dual (@ (Ofc $A))) (Whynot $A-)) (&= (Dual (@ (Whynot $A))) (Ofc $A-)))
           (split32
            (LRule $ofc:label (\|- $B (Whynot $_A)) (\|- (Ofc $B) (Whynot $_A)))
            (LRule $W? (\|- $_A) (\|- (Whynot $B) $_A))
            (LRule $C? (\|- (Whynot $B) (Whynot $B) $_A) (\|- (Whynot $B) $_A))
            (LRule $D? (\|- $B $_A) (\|- (Whynot $B) $_A)))))
      "最后一条规则被称为" (Em "弃置 (dereliction)") ": 它等价于公理" (&lpop $B (Whynot $B)) ", 或者对偶地, "
      (&lpop (Ofc $B) $B) ".")
   (P "这允许我们通过以下定义在线性逻辑中表示直觉主义公式"
      (MB (split32 (&= (&conj $A $B) (&with $A $B))
                   (&= (&disj $A $B) (Small (&oplus (Ofc $A) (Ofc $B))))
                   (&= (&=> $A $B) (&lpop (Ofc $A) $B))
                   (&= (&neg $A) (&lpop (Ofc $A) $0:bold))))
      "以使得一个直觉主义公式是有效的, 当且仅当它的翻译在线性相继式演算中是可证明的 (所以, 例如, 弃置表达了"
      (&=> $B $B) "). 这个翻译事实上被用于类型化lambda演算的coherence语义 (第" (SecRef "8") ", "
      (SecRef "9") ", " (SecRef "12") "章和附录" (SecRef "A") ").")
   (P "添加 (一阶和二阶) 量词也是可能的, 但是线性逻辑的主要特征已经包含在命题片段之中了.")
   (Sec "B.3" "证明网")
   (P "这里, 我们将会专注于线性逻辑的所谓" (Em "乘性") "片段, 即联结词" $tensor ", " $1:bold ", " $par "和"
      $bottom ". 在这个片段中, 规则对于上下文是" (Em "保守的") ": 结论中的上下文是诸前提的上下文的无交并. "
      $with "和" $top "的规则则不是这样, 而如果我们放弃这些联结词, 那么我们必须放弃它们的对偶" $oplus "和"
      $0:bold ".")
   (P "从算法的角度来看, 这个片段非常" (Em "缺乏表达力") ", 但是如果我们想要循序渐进地处理问题, 那么这种限制是必要的. "
      "而且, 乘性的联结词和规则可以得到推广, 以构成一种真正的编程语言. {原注: 想法在于使用一种可扩展的逻辑, "
      "而不是一种固定的逻辑. 程序声明其自己的联结词 (即多态类型) 和规则 (即构造子和析构子), 并描述转换 (即程序). "
      "切消实际上就是" (Em "进程之间的并行通信") ". 在这种语言中, 逻辑不保证" (Em "终止性") ", 而是保证"
      (Em "没有死锁") ".}")
   (P "相继式证明包含着大量的冗余: 在诸如"
      (MB (LRule $par:label (\|- $C $D $_A) (\|- (&par $C $D) $_A)))
      "这样的规则中, 扮演被动角色的上下文" $_A "被毫无改变地重写了一遍. 通过驱逐所有这些无聊的上下文, 我们就得到了证明的"
      (Em "精髓 (substantifique moelle)") ", 其被称为" (Em "证明网") ".")
   (P "例如, 证明"
      (MB (LRule $par:label
                 (DRule
                  (LRule $tensor:label
                         (LRule $tensor:label (\|- $A $A-) (\|- $B $B-) (\|- $AxB $A- $B-))
                         (\|- $C $C-)
                         (\|- $AxBxC $A- $B- $C-))
                  (\|- $A- $B- $AxBxC $C-))
                 (\|- $A-pB- $AxBxC $C-)))
      "变成了"
      (apply net 220 808 425 138
             (append
              (tree 242 870)
              (list (link 242 858 838 568 889) (link 272 858 818 607 889) (link 313 887 870 430 920)
                    (neg 430 931 $C-) (neg 568 901 $A-) (neg 607 901 $B-)
                    (bar 558 626 917) (lab 592 931 $A-pB-))))
      "它也可以来自于:"
      (MB (LRule $tensor:label
                 (DRule
                  (LRule $par:label
                         (DRule
                          (LRule $tensor:label (\|- $A $A-) (\|- $B $B-) (\|- $AxB $A- $B-))
                          (\|- $A- $B- $AxB))
                         (\|- $A-pB- $AxB))
                  (\|- $AxB $A-pB-))
                 (\|- $C $C-)
                 (\|- $AxBxC $A-pB- $C-)))
      "本质上, 我们丢失了规则的 (非本质的) 应用顺序.")
   (P "到了这里, 我们需要精确的定义. 一个" (Em "证明结构") "就是一个由以下组件构建起来的图:"
      (Ul (Li (Em "链接") ":"
              (net 415 584 80 54
                   (link 435 612 590 470 612) (lab 435 624 $A) (neg 470 624 $A-)))
          (Li (Em "切") ":"
              (net 415 716 75 38
                   (lab 432 733 $A) (neg 461 733 $A-) (bar 424 478 749)))
          (Li (Em "逻辑规则") ":"
              (net 250 862 402 62
                   (lab 270 881 $A) (lab 300 881 $B) (bar 262 308 896) (lab 285 910 $AxB)
                   (lab 398 881 $A) (lab 428 881 $B) (bar 390 436 896) (lab 413 910 (&par $A $B))
                   (bar 518 537 891) (lab 527 905 $1:bold)
                   (bar 620 641 891) (lab 630 905 $bottom)))))
   (P "每个公式都必须恰好是一条规则的结论, 而且至多是一条规则的前提. 不是前提的公式被称为" (Em "证明结构的结论")
      ": 这些结论是没有顺序的. 链接和切是对称的.")
   (P (Em "证明网") "是根据线性相继式演算的规则所构造的证明结构:"
      (Ul (Li "链接是证明网.")
          (Li "如果" $A "是一个证明网" $nu "的一个结论, 而" $A- "是一个证明网" $nu^ "的一个结论, 那么"
              (net 405 314 95 78
                   (lab 423 328 $nu) (dots 423 350) (lab 423 371 $A)
                   (lab 471 328 $nu^) (dots 471 350) (neg 471 371 $A-)
                   (bar 416 487 387))
              "是一个证明网.")
          (Li "如果" $A "是一个证明网" $nu "的一个结论, 而" $B "是一个证明网" $nu^ "的一个结论, 那么"
              (net 405 504 95 98
                   (lab 428 518 $nu) (dots 428 540) (lab 428 560 $A)
                   (lab 475 518 $nu^) (dots 475 540) (lab 475 560 $B)
                   (bar 420 483 575) (lab 452 589 $AxB))
              "是一个证明网.")
          (Li "如果" $A "和" $B "是同一个证明网" $nu "的结论, 那么"
              (net 405 688 95 102
                   (lab 452 702 $nu) (dots 428 727) (dots 475 727)
                   (lab 428 748 $A) (lab 475 748 $B)
                   (bar 414 490 763) (lab 452 777 (&par $A $B)))
              "是一个证明网.")
          (Li (Rule $ $1:bold) "是一个证明网.")
          (Li "如果" $nu "是一个证明网, 那么"
              (net 405 917 95 78
                   (lab 452 931 $nu) (bar 444 460 966) (lab 452 981 $bottom))
              "是一个证明网.")))
   (P "有一个有趣的正确性判据 (" (Em "长行程") "条件, 见" (Cite* "Gir87")
      "), 它在证明结构之中刻画了证明网. 例如, 以下证明结构"
      (net 340 276 196 76
           (link 355 326 282 419 299) (link 449 299 282 513 326)
           (lab 419 311 $A) (lab 449 311 $B) (bar 411 457 326) (lab 434 340 (&par $A $B))
           (neg 355 340 $A-) (neg 513 340 $B-))
      "不是一个证明网, 而且的确不满足长行程条件. 不幸的是, 这个判据只对于逻辑的"
      (tu0 $tensor:label $par:label $1:bold) "片段管用 (对于" $bottom "则不行).")
   (Sec "B.4" "切消")
   (P "证明网为描述切消提供了一个非常漂亮的框架.")
   (P "转换是纯粹局部的:"
      (net 170 586 530 262
           ;an axiom link against a cut
           (link 265 616 592 296 616)
           (lab 265 628 $A) (dots 265 651) (neg 296 628 $A-) (dots 345 606) (lab 345 628 $A)
           (bar 288 353 644)
           (lab 442 628 $~>)
           (dots 525 606) (lab 525 628 $A) (dots 525 651)
           ;tensor against par
           (dots 187 695) (dots 235 695) (lab 187 716 $A) (lab 235 716 $B)
           (bar 179 243 731) (lab 211 745 $AxB)
           (dots 284 695) (dots 341 695) (neg 284 716 $A-) (neg 341 716 $B-)
           (bar 276 358 731) (lab 317 745 $A-pB-)
           (bar 187 350 760)
           (lab 442 728 $~>)
           (dots 536 709) (dots 584 709) (lab 536 730 $A) (neg 584 730 $A-) (bar 528 600 746)
           (dots 624 709) (dots 673 709) (lab 624 730 $B) (neg 673 730 $B-) (bar 616 689 746)
           ;units
           (bar 297 309 808) (lab 303 822 $1:bold) (bar 342 356 808) (lab 349 822 $bottom)
           (bar 297 357 838)
           (lab 442 824 $~>)
           (:math 563 824 #:w 120 "(什么也没有)")))
   (Prop "转换保持作为证明网的性质.")
   (Pf0 "为了证明这一点, 你可以表明证明网的转换反映了相继式证明的转换, 或者换一种方式, 你可以利用长行程条件.")
   (Prop "任何证明网都归约为一个 (唯一的) 无切的证明网.")
   (P "例如, 证明网"
      cut-net
      "归约 (经过三步) 为"
      (apply net 225 386 425 134
             (append
              (tree 242 446)
              (list (link 242 434 394 627 495) (link 272 434 414 548 495) (link 313 463 445 430 495)
                    (neg 430 506 $C-) (neg 548 506 $B-) (neg 627 506 $A-)))))
   (Pf0 "为了证明该命题, 只要看出" $~> "定义了一个" (Em "终止的") "且" (Em "合流的")
        "关系, 并且一个规范形式必然是无切的, 除非它包含"
        (net 400 604 75 60
             (link 415 631 610 455 631) (neg 415 643 $A-) (lab 455 643 $A) (bar 407 463 659))
        "而这在证明网中是不可能的. " (Em "终止性") "是显然的 (每一步大小都会减小), 而" (Em "合流性")
        "来自于转换是纯粹局部的这一事实, 唯一可能的冲突是:"
        (net 200 750 480 64
             (link 218 779 757 257 779) (link 297 779 757 336 779)
             (lab 218 791 $A) (neg 257 791 $A-) (lab 297 791 $A) (neg 336 791 $A-)
             (bar 249 305 807)
             (:math 434 791 "和")
             (dots 529 769) (neg 529 791 $A-) (link 577 779 757 611 779)
             (lab 577 791 $A) (neg 611 791 $A-) (dots 656 769) (lab 656 791 $A)
             (bar 521 585 807) (bar 603 664 807))
        "读者可以轻易地检查这两种情形下的合流性.")
   (P "注意到切是以任意的顺序被消去的, 这一点很重要: 切消是一个" (Em "并行") "的过程.")
   (P "一个链接"
      (net 365 946 150 54
           (link 395 971 952 474 971) (lab 395 983 $AxB) (lab 474 983 $A-pB-))
      "总是可以被替换为"
      (net 365 172 150 98
           (link 380 216 198 450 216) (link 410 216 178 490 216)
           (lab 380 228 $A) (lab 410 228 $B) (bar 372 418 243) (lab 395 257 $AxB)
           (neg 450 228 $A-) (neg 490 228 $B-) (bar 440 509 243) (lab 475 257 $A-pB-))
      "对于" $1:bold "和" $bottom "也是类似的. 所以我们也可以将链接限制于" (Em "原子") "公式.")
   (P "现在考虑一个具有固定结论的无切的证明网. 既然逻辑规则忠实地遵循着这些结论的结构, 那么我们的证明网就由它的"
      "(原子)链接完全确定. 所以我们的第一个例子就变成"
      (net 220 380 425 96
           (link 245 448 407 567 448) (link 277 448 387 608 448) (link 316 448 427 430 448)
           (lab 277 460 $AxBxC) (neg 430 460 $C-) (lab 592 460 $A-pB-))
      "而这就是一个对合置换, 它将一个原子 (的一次出现) 送到其否定 (的一次出现).")
   (P "切自身在这些置换的层面上有一种自然的解释. 我们不在"
      cut-net
      "中消去它, 而是将这些置换连接起来"
      (net 170 750 540 124
           (link 188 819 776 421 819) (link 220 819 757 464 819) (link 259 819 796 338 819)
           (link 507 819 776 689 819) (link 539 819 796 610 819)
           (link 421 844 855 507 844) (link 464 844 867 539 844)
           (lab 220 831 $AxBxC) (neg 338 831 $C-) (lab 447 831 $A-pB-) (lab 522 831 $AxB)
           (neg 610 831 $B-) (neg 689 831 $A-))
      "以通过迭代得到规范形式:"
      (net 170 908 540 124
           (link 188 976 934 421 1013 507 934 689 976)
           (link 220 976 914 464 1025 539 954 610 976)
           (link 259 976 954 338 976)
           (lab 220 988 $AxBxC) (neg 338 988 $C-) (neg 610 988 $B-) (neg 689 988 $A-)))
   (P "这种" (Em "涡轮切消 (turbo cut elimination)") "机制是将证明网推广至非乘性联结词的基本想法 ("
      (Em "交互几何 (geometry of interaction)") ").")
   (Sec "B.5" "证明网和自然演绎")
   (P "公平地说, 证明网就是线性逻辑的自然演绎, 但是有两个显著的不同之处:"
      (Ul (Li "多亏了线性性, 不需要" (Em "假设包") ".")
          (Li "多亏了线性否定, 不需要" (Em "解除") ", 也不需要" (Em "消去规则") ".")))
   (P "例如, 如果我们遵循直觉主义蕴涵" (&=> $A $B) "和线性蕴涵" (&= (&lpop $A $B) (&par $A- $B))
      "之间的显然类比, 那么引入"
      (MB (LRule $=>I (Ded #:from (bra0 $A) $B) (&=> $A $B)))
      "对应于"
      (net 395 599 80 120
           (link 411 665 605 459 624)
           (lab 459 636 $A) (dots 459 657) (lab 459 678 $B) (neg 411 678 $A-)
           (bar 403 467 693) (lab 435 707 (&par $A- $B)))
      "而消去 (modus ponens)"
      (MB (LRule $=>E (Ded (&=> $A $B)) (Ded $A) $B))
      "对应于"
      (net 330 864 205 100
           (dots 367 921) (lab 367 943 (&par $A- $B))
           (dots 435 893) (lab 435 914 $A) (neg 474 914 $B-) (link 474 902 870 521 931)
           (bar 427 491 929) (lab 460 943 (&tensor $A $B-))
           (bar 338 489 958) (lab 521 943 $B))
      "这表明modus ponens被写得上下颠倒了!")
   (P "所以, 线性逻辑并不只是又一种奇异的逻辑: 它为那些曾经似乎已经永远固定下来的基本概念给出了新的洞见.")
   ))
