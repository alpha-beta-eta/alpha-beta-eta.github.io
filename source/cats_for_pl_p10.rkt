#lang racket
(provide cats_for_pl_p10)
(require "cats_for_pl_defs.rkt")
;local notation
(define $Fam (Sf "Fam"))
(define $Alg (Sf "Alg"))
(define $Ob (Rm "Ob"))
(define $FamSet (app $Fam $Set))
(define (Fam_ x) (_ $FamSet x))
(define $FamSet_A (Fam_ $A))
(define $FamSet_B (Fam_ $B))
(define $F:hat
  (Mover #:attr* '((accent "true")) $F (Mo "&Hat;" #:attr* '((stretchy "false")))))
(define $F:hat_A (_ $F:hat $A))
(define $F^alpha (^ $F $alpha))
(define $_ (Mi "_"))
(define $AP (tu0 $A $P))
(define $BQ (tu0 $B $Q))
(define $NP (tu0 $NN $P))
(define $P_Even (_ $P (Pid "Even")))
(define $comp:op (cur0 $dummy))
(define $pi_AP (_ $pi $AP))
(define $pi_NP (_ $pi $NP))
(define $Sigma_f (_ $Sigma $f))
(define $Sigma_alpha (_ $Sigma $alpha))
(define $Sigma_fAP (appl $Sigma_f $A $P))
(define $f^~ (^ $f (Mo "&sim;" #:attr* '((lspace "0") (rspace "0")))))
(define $g^~ (^ $g $~))
(define $h^~ (^ $h $~))
;the default display style of &oplus; is too large
(define $oplus (Mo "&oplus;" #:attr* '((largeop "false"))))
(define-infix* (&oplus $oplus))
(define $pull (Mi "*"))
(define (&* f) (^ f $pull))
(define $f^* (&* $f))
(define $f^*Alg (^ $f (: $pull $Alg)))
(define $U^Alg (^ $U $Alg))
(define $muF (: $mu $F))
(define $FA (: $F $A))
(define $AlgF (_ $Alg $F))
(define $AlgFh (_ $Alg $F:hat))
(define $AlgFa (_ $Alg $F^alpha))
(define $AlgFh_alpha (_ (@ $AlgFh) $alpha))
(define $AlgFh_beta (_ (@ $AlgFh) $beta))
(define $in_F (_ (Sf "in") $F))
(define $in_Fh (_ (Sf "in") $F:hat))
(define (Cata x)
  (: (Mo "&#10631;" #:attr* '((stretchy "false") (lspace "0") (rspace "0")))
     x
     (Mo "&#10632;" #:attr* '((stretchy "false") (lspace "0") (rspace "0")))))
(define $cata (Cata $alpha))
(define (SigmaAlg x) (_^ $Sigma x $Alg))
(define $id_1 (Id $1))
(define $id_A (Id $A))
(define $id_B (Id $B))
(define-font* Sf
  ($inl "inl")
  ($inr "inr"))
(define-font* Pid
  ($succ "succ")
  ($rec "rec")
  ($fold "fold")
  ($map "map")
  ($app "app")
  ($length "length")
  ($max:pl "max")
  ($bh "bh")
  ($Nat "Nat")
  ($ExtNat "ExtNat")
  ($RBTree "RBTree"))
(define $flip:iso (Sf "flip"))
(define (Fun s) (_ $F (Pid s)))
(define $F_Nat (Fun "Nat"))
(define $F_BitList (Fun "BitList"))
(define $F_RBTree (Fun "RBTree"))
(define $F_SelfTree (Fun "SelfTree"))
(define (Inl x) (split2 $inl x))
(define (Inr x) (split2 $inr x))
(define $inl:unit (Inl (tu0)))
(define $ell (Mi "&ell;"))
(define $m_l (_ $m $ell))
(define $p_l (_ $p $ell))
(define $e_z (_ $e (Pid "z")))
(define $e_s (_ $e (Pid "s")))
(define $e_i (_ $e (Pid "i")))
(define $rec:e (app $rec (: $x $. $e_1)))
(define (when-n x) (Txt "如果&nbsp;" x))
(define $otherwise (Mtext "否则"))
(define $and (Mtext "&nbsp;且&nbsp;"))
(define $or (Mtext "&nbsp;或&nbsp;"))
(define (Branch . row*) (pare (apply Tab "left left" row*)))
(define (refine x) (setI (∈ $x $muF) (&= x $a)))
;{t : T | rec_A(f)(t) = a}
(define $recA:f (app (_ $rec (Pid "A")) (Pid "f")))
(define $T-refine
  (setI (&: (Pid "t") (Pid "T"))
        (&= (app $recA:f (Pid "t")) (Pid "a"))))
;the overview pictures of a fibration, figures 20.1, 20.2 and 20.3
;cx centre, R half width of the big ellipse, d offset of the fibers, rx their half width,
;r half width of the base ellipse, b offset of the base objects, v offset of the outer vertical arrows
(define (fibration-picture #:w w #:cx cx #:R R #:d d #:rx rx #:r r #:b b #:v v
                           #:total total #:base base #:fibers fibers
                           #:left left #:right right #:base-left A #:base-right B
                           #:base-arrow [bw 14] #:base-label-dx [bdx 32] . svg*)
  (define ry 55)
  (define-values (xl xr) (values (- cx d) (+ cx d)))
  (define (dash p q) (G #:attr* '((stroke-dasharray "4 3")) (:line p q)))
  (apply diagram w 340
         (:ellipse cx 122 R 100)
         (:ellipse xl 130 rx ry) (:ellipse xr 130 rx ry)
         (:ellipse cx 302 r 30)
         (:math (+ cx (* 3/4 R)) 26 #:w 100 total)
         (:math (+ cx r bdx) 304 #:w 60 base)
         (:math xl 61 #:w 100 (car fibers)) (:math xr 61 #:w 100 (cadr fibers))
         (:math xl 118 #:w 150 (car left)) (:math xl 143 #:w 150 (cadr left))
         (:math xr 118 #:w 150 (car right)) (:math xr 143 #:w 150 (cadr right))
         (:math (- cx b) 302 #:w 60 A) (:math (+ cx b) 302 #:w 60 B)
         (:arrow (pt (- cx bw) 302) (pt (+ cx bw) 302))
         (:math cx 289 #:w 30 #:h 22 $f)
         (dash (pt (+ xl 20) 183) (pt (- cx b) 291))
         (dash (pt (- xr 20) 183) (pt (+ cx b) 291))
         svg*))
(define (families-picture . svg*)
  (keyword-apply
   fibration-picture
   '(#:R #:b #:base #:base-left #:base-right #:cx #:d #:fibers #:left #:r #:right #:rx #:total #:v #:w)
   (list 220 32 $Set $A $B 260 110 (list $FamSet_A $FamSet_B)
         (list $AP (tu0 $A $P^)) 90 (list $BQ (tu0 $B $Q^)) 55 $FamSet 85 520)
   (:arrow (pt 175 216) (pt 175 288)) (:math 161 250 #:w 24 $U)
   (:arrow (pt 260 272) (pt 260 224)) (:math 248 252 #:w 24 $top)
   (:arrow (pt 345 216) (pt 345 288)) (:math 366 250 #:w 40 $comp:op)
   svg*))
(define cats_for_pl_p10
  (list
   (H3. #:id "sec-20.3" "构造精化的翻译")
   (P "将" $T-refine "翻译为索引归纳类型, 我们的基本配方如下:"
      (Ol (Li "将" $Set "上的自函子" $F "提升为" $FamSet_A "上的自函子" $F:hat_A ".")
          (Li "将我们的提升所产生的族限制到那些被" $recA:f "映射到恰当的值的元素."))
      "这个配方需要若干辅助构造, 我们现在就着手给出它们.")
   (H4. #:id "sec-20.3.1" "族的另一种观点")
   (P "对于本章给出的某些构造, 心中有一个看待" $FamSet "的替代视角会很有帮助. "
      "这个视角受到了命题与类型之间的Curry-Howard对应的启发.")
   (P "回忆一下, Curry-Howard对应提示了另一种解释索引归纳类型的方式: 将其解释为用作索引的类型上的"
      (Em "谓词") ". 例如, 我们可以通过声明一个由偶性的" (Em "证明")
      "构成的类型来定义一个自然数是偶数是什么意思:")
   (CodeB "inductive Even : Nat -> Type where
  | evZero : Even 0
  | evSucc : {n : Nat} -> Even n -> Even (succ (succ n))")
   (P "自然数" (Code "n") "是偶数, 如果类型" (Code "Even n") "是有居留元的 (inhabited). "
      "相应地, 可以认为将这个归纳类型解释为集合族" (tu0 $NN $P_Even)
      "就是在自然数上定义了一个" (Em "谓词") $P_Even ". 在这种解释下, 我们认为族" $AP
      "包含的是所表示的谓词对于元素" (∈ $a $A) "成立的证明" (app $P $a)
      ". 特别地, 如果" (app $P $a) "是有居留元的, 那么该谓词对于" $a
      "成立; 如果它是空的, 那么该谓词不成立.")
   (P "一旦采纳由Curry-Howard对应所提示的对于族的逻辑视角, 那么考虑表示给定集合上恒为真的谓词的族就是自然的, "
      "这被称为该集合的" (Em "真谓词") " (truth predicate).")
   ((Def "108" "真谓词与真函子")
    "给定集合" $A ", " $A "的" (Em "真谓词") "是族" (tu0 $A (&\|-> $a $1)) ", 其中" $1 "是" $Set
    "中的终对象 (即" (setE $star) "). 真谓词是" $FamSet_A "中的终对象." (Br)
    "函子" (func $top $Set $FamSet) "将集合送至它们的真对象 (并通过将态射与" (&\|-> $_ $id_1)
    "配对来映射态射), 它被称为族纤维化的" (Em "真函子") " (truth functor).")
   (H4. #:id "sec-20.3.2" "概括与重索引")
   (P "回到我们先前的" (Q "配方") ", 我们的首要任务是, 给定一个具有始代数的自函子" (func $F $Set $Set)
      ", 定义一个自函子" (func $F:hat_A $FamSet_A $FamSet_A)
      ", 其始代数的载体表示一个" $A "-索引类型, 它" (Q "看起来像") "由" $F "刻画的归纳类型.")
   (P "为了定义" $Set "和" $FamSet "之间的翻译, 我们需要能够在这两个范畴之间移动. "
      "我们已经在每个方向上都见过了一个函子: 真谓词" (func $top $Set $FamSet)
      "将集合映射到其上的平凡族, 而族纤维化" (func $U $FamSet $Set)
      "丢弃与索引集合相关联的族. 我们现在将沿着反方向再引入一个函子, 它利用" $Set
      "的无类型性将" $FamSet "中的族" (Q "坍缩") "为" $Set "中的单一对象.")
   ((Def "109" "概括函子")
    "族" $AP "的" (Em "概括") " (comprehension), 记作" (cur0 $AP) ", 是集合"
    (sum (∈ $a $A) (app $P $a)) ". 相应地, 我们定义" (Em "概括函子")
    (func $comp:op $FamSet $Set) ", 它将族送至其概括, 将态射的序对送至序对上的态射.")
   (P "概括函子" $comp:op "和遗忘函子" $U "由自然变换" (&: $pi (&=> $comp:op $U))
      "联系起来, 其态射将索引从一个 (" (Q "被概括的") ") 索引族的元素中投影 "
      "(projection, 这是记号" $pi "的由来) 出来:"
      (MB (&= (appl $pi_AP $a $p) $a)))
   (P "我们还将需要对于不同的索引集合" $A "和" $B "在" $FamSet_A "和" $FamSet_B
      "之间进行映射的手段. 直觉上说, 这是因为我们将索引归纳类型解释为仅在特定纤维上的自函子, "
      "所以我们需要在纤维之间移动, 才能够 (例如) 将一个索引归纳类型折叠到一个不同的输出类型. "
      "这将用另一个函子来完成, 它被称为" (Em "op-重索引函子") " (op-reindexing functor).")
   ((Def "110" "索引余积")
    "令" (func $f $A $B) "是一个函数, 并令" $AP "是一个集合族. " (Em $AP "沿" $f "的索引余积")
    ", 记作" $Sigma_fAP ", 被定义为"
    (MB (tup $B (&\|-> $b (sum (∈ $a $A) (&c* (@ (&= $b (app $f $a))) (app $P $a))))))
    "其中" (@ (&= $b (app $f $a))) "是一个集合, 如果等式成立则它有居留元, 不成立则没有居留元." (Br)
    "这个定义诱导出" (Em "op-重索引函子") (func $Sigma_f $FamSet_A $FamSet_B)
    ", 它在态射上的作用将函数提升为作用于元组的相关分量:"
    (MB (&= (appl $Sigma_f $id_A $g^~)
            (tu0 $id_B (&\|-> $b (tu0 $a $h $p) (tu0 $a $h (app (app $g^~ $a) $p)))))))
   (P "换言之, " $Sigma_fAP "将" $f "的像中给定的" $b "映射到族" $P "在" $b
      "的原像的每个元素处的成员. 的确, " $Sigma_fAP "的一个同构的 (并且或许更符合直觉的) 刻画由"
      (MBN "20.6" (: (tup $B (&\|-> $b (sum (∈ $a (: (inv $f) (bra0 (setE $b)))) (app $P $a)))) "."))
      "给出.")
   (P "我们在下面的图中总结本节的进展: 族范畴位于集合范畴" (Q "之上")
      ", 其中每个纤维坐落在其对应的索引集合上方. 如前所述, 我们有沿着" (Q "正交")
      "方向的函子, 其中" (&cm $U $top) "和" $comp:op "在" $FamSet "和" $Set
      "之间映射, 而" $Sigma_f "在纤维之间重索引. 之后我们对于这个图还会有更多要说的.")
   (Fig "20.1" "我们的翻译中将用到的函子的总结."
        (families-picture
         (:arrow (pt 205 130) (pt 315 130)) (:math 260 114 #:w 40 $Sigma_f)
         (:line (pt 341 234) (pt 183 234)) (:line (pt 341 238) (pt 183 238))
         (:path "M 186 230 L 179 236 L 186 242")
         (:math 288 252 #:w 24 #:h 22 $pi)))
   ((Ex "20.7")
    "固定一个族" $AP ". 令" (func $f $A $B) "是一个函数. 考虑以下的图, 其中"
    (func $psi $AP $Sigma_fAP) "以直接的方式作用:"
    (CD 320 150
        `((a . ,(N 70 26 (cur0 $AP) #:w 64)) (b . ,(N 240 26 (cur0 $Sigma_fAP) #:w 84))
          (c . ,(N 70 120 $A #:w 20)) (d . ,(N 240 120 $B #:w 20)))
        (E 'a 'b (cur0 $psi)) (E 'a 'c $pi_AP #:side 1 #:d 28)
        (E 'b 'd (_ $pi $Sigma_fAP) #:side -1 #:d 36) (E 'c 'd $f #:side 1))
    (Ol (Li "证明这个图交换.")
        (Li "证明" (cur0 $psi) "是一个同构. (这表明族纤维化具有" (Em "非常强的余积") ".)")))
   (H4. #:id "sec-20.3.3" "提升")
   (P "现在, 我们有了定义从" $Set "上的自函子" $F "到" $FamSet "上的自函子" $F:hat
      "的提升所需的全部工具, 之后我们可以将其限制到" $FamSet_A ". (我们能够" (Q "一路") "提升到"
      $FamSet ", 而不仅仅是某个特定的纤维" $FamSet_A
      ", 这是合理的, 因为我们正在提升其自函子的那个类型并不依赖于某个特定的索引.) "
      "不过, 在我们试图定义这样的提升之前, 我们应该先列出我们期望这样的构造满足的要求.")
   (P "作为一条基本的准则, 我们应当期望由我们" (Q "提升") "的自函子" $F:hat
      "所产生的索引集合就是将" $F "应用于原本的索引集合所得到的集合. "
      "的确, 我们现在可以去掉引号了: 这正是将自函子提升到" $FamSet "的定义.")
   ((Def "111" "提升")
    "自函子" (func $F $Set $Set) "的一个" (Em "提升") "是一个自函子" (func $F:hat $FamSet $FamSet)
    ", 满足" (&= (&compose $F $U) (&compose $U $F:hat)) ".")
   (P "然而, 这条准则完全没有谈到由" $F:hat "产生的" (Em "族")
      "本身的行为. 再次采纳逻辑的观点, 我们可以表述一条这样的准则: " $F:hat "应该" (Q "尊重真")
      ". 也就是说, 如果我们认为 (给定某个" $A ") " (app $F $A)
      "隐式地定义了一个谓词 (即对于其所有元素都成立的谓词), 那么当" (Q "应用于") $A "时, " $F:hat
      "应该产生相同的谓词" -- "即它应该产生一个对于相同的值成立的谓词. "
      "当然, 这种直觉性的说法并不能通过类型检查: " (app $F $A) "不是谓词 (它是集合), 而" $F:hat
      "不能应用于" $A " (因为" $A "不是族). 但是, 我们可以填补一些直接的强制转换来使这个定义" --
      "它刻画了所谓的" (Em "保真") " (truth-preserving) 提升" -- "变得精确: 为了将" $F
      "的陪域中的对象当作谓词, 我们后复合真函子; 为了允许" $F:hat
      "作用于集合, 我们前复合真函子; 而这两个函子总是产生" (Q "相同的谓词")
      "这一想法, 则由自然同构来刻画.")
   ((Def "112" "保真提升")
    "令" (func $F $Set $Set) "是一个自函子. " $F "的一个提升是" (Em "保真的")
    ", 如果存在自然同构" (&cong (&compose $top $F) (&compose $F:hat $top)) ".")
   ((Ex "20.8")
    "验证"
    (MB (eqn* ((appl $F:hat $A $P) $= (tu0 $FA (&\|-> $_ $1)))
              ((appl $F:hat $f $f^~) $= (tu0 (: $F $f) (&\|-> $_ $id_1)))))
    "定义了" (func $F $Set $Set) "的一个平凡的保真提升.")
   (P "然而, 上述的保真提升是退化的, 因为它完全忘记了原本的族的结构. 因此, 我们转而定义以下的保真提升: "
      (Note "提升在态射上的作用的描述, 以及它是保真的证明, 可以在 " (Cites 13) " 中找到.")
      (MB (&= (appl $F:hat $A $P)
              (: (_ $Sigma (: $F $pi_AP)) (app $top (: $F (cur0 $AP)))))))
   (P "不同于练习中的做法, 我们将" $F "应用于原本的族的" (Em "概括") ", 以此纳入了" (Q $P "在" $F "下的结构")
      ". 然后, 我们沿着" (: $F $pi_AP) "取索引余积, 从而重新分离出" (Q "在" $F "下") "的索引集合" $FA
      "和相关联的族. 因此, 所得的族可以被看成是包含了那些" (Q "将" $P "的结构包裹在" $F "中")
      "的元素 (或者, 从逻辑的视角来看, 所得的谓词仅对" $FA "中那些在" $A "里的" (Q "内容") "得到" $P
      "确认的元素成立). 展开定义使得这些直觉更为明显:"
      (MB (Tab "right center left"
               (list (appl $F:hat $A $P) $=
                     (: (_ $Sigma (: $F $pi_AP)) (app $top (: $F (cur0 $AP)))))
               (list $ $= (appl (_ $Sigma (: $F $pi_AP)) (: $F (cur0 $AP)) (&\|-> $_ $1)))
               (list $ $= (tup $FA (&\|-> $x (sum (∈ $y (: $F (cur0 $AP)))
                                                  (&c* (@ (&= (app (: $F $pi_AP) $y) $x)) $1)))))
               (list $ $cong (tu0 $FA (&\|-> $x (setI (∈ $y (: $F (cur0 $AP)))
                                                      (&= (app (@ (: $F $pi_AP)) $y) $x))))))))
   (P "作为一个具体的例子, 考虑" $F_Nat "的保真提升:"
      (let (($Fh_Nat (_ $F:hat $Nat))
            ($Fpi (: $F_Nat $pi_AP)))
        (MB (Tab "right center left"
                 (list (appl $Fh_Nat $A $P) $=
                       (: (_ $Sigma $Fpi) (app $top (: $F_Nat (cur0 $AP)))))
                 (list $ $= (appl (_ $Sigma $Fpi) (&oplus $1 (cur0 $AP)) (&\|-> $_ $1)))
                 (list $ $cong
                       (tup (&oplus $1 $A)
                            (&\|-> $b (sum (∈ $a (: $F_Nat (_^ $pi $AP $-1) (bra0 (setE $b)))) $1))))
                 (list $ $cong
                       (tup (&oplus $1 $A)
                            (: $lc (Tab "left"
                                        (list (&\|-> $inl:unit (setE $inl:unit)))
                                        (list (&\|-> (Inr $a)
                                                     (setI (Inr (tu0 (tu0 $a $p) $star))
                                                           (∈ $p (app $P $a)))))))))
                 (list $ $cong
                       (tup (&oplus $1 $A)
                            (&\|-> $b
                                   (&oplus (Branch (list $1 (when-n (&= $b $inl:unit)))
                                                   (list $empty:set (when-n (&= $b (Inr $a)))))
                                           (Branch (list $empty:set (when-n (&= $b $inl:unit)))
                                                   (list (&c* (setE $a) (app $P $a))
                                                         (when-n (&= $b (Inr $a))))))))))))
      (TNote "原文第一行右侧写作"
             (: (_ $Sigma $F_Nat) (app $top (: (_ $F:hat $Nat) (cur0 $AP))))
             ", 第四行第一个分支写作" (&\|-> $inl:unit $inl:unit) ", 应为笔误."))
   (P "最后, 既然我们的目标终究是获得" $FamSet_A "上 (而不是" $FamSet "上) 的自函子, 我们定义函子"
      $F:hat_A "为" $F:hat "到" $FamSet_A "的限制. 细心的读者可能注意到这并不是一个自函子: " $F:hat_A
      "从纤维" $FamSet_A "映射到纤维" (Fam_ $FA)
      ". 然而, 它是将会产生我们想要的自函子的构造的前一半; 在下一节里, 我们将填补剩下的那一块, 它将我们带回"
      $FamSet_A ".")
   (H4. #:id "sec-20.3.4" "翻译精化")
   (P "回忆我们原本的目标" -- "将类型的精化翻译为索引归纳类型" --
      "我们可以看出保真提升让我们离目标只剩一半路程: 它们将刻画简单归纳类型的自函子转换为族上类似的自函子. "
      "但我们的目标并不是产生一个对应于无限制的简单归纳类型的索引归纳类型, 而是对应于它的某个精化. "
      "这个精化的翻译是我们必须发展的最后一块.")
   (P "事实上, 我们已经拥有做这件事所需要的工具: op-重索引. "
      "回忆一下, 索引余积 (或者更一般地, op-重索引函子) 让我们取一个族并对其重索引, "
      "使得所得的族只包含那些被重索引函数映射到其陪域中给定的值的元素. 这恰恰就是我们精化一个数据类型时所做的事情: 给定"
      (func (Pid "P") (Pid "T") (Pid "A")) ", 类型"
      (setI (&: (Pid "t") (Pid "T")) (&= (app (Pid "P") (Pid "t")) (Pid "a")))
      "是一个" (Pid "A") "-索引类型, 它在给定的索引" (Pid "a") "处由" (Pid "T") "中使得" (Pid "P")
      "产生值" (Pid "a") "的元素构成. 换言之, 沿" $f "的op-重索引恰好对应于由" $f "进行的精化.")
   (P "因此, 我们一直以来所构筑的构造终于可以写成下面这样:")
   ((Def "113" "精化的翻译")
    "令" (func $F $Set $Set) "是刻画归纳类型" $muF "的自函子. 令" (tu0 $A (func $alpha $FA $A))
    "是一个" $F "-代数. 我们将由族"
    (MB (tu0 $A (&\|-> $a (refine (app (_ $cata $F) $x)))))
    "刻画的精化类型的翻译定义为由满足"
    (MB (&= $F^alpha (&compose $Sigma_alpha $F:hat_A)))
    "的自函子" (func $F^alpha $FamSet_A $FamSet_A) "所刻画的索引归纳类型" (: $mu $F^alpha) ".")
   (P "再一次, 展开这个函子在对象上的作用富有启发性:"
      (Div #:attr* '((id "eq-20.7"))
           (MB (Tab "right center left right"
                    (list (appl $F^alpha $A $P) $= (appl (@ (&compose $Sigma_alpha $F:hat_A)) $A $P) $)
                    (list $ $cong
                          (appl $Sigma_alpha $FA
                                (&\|-> $x (setI (∈ $y (: $F (cur0 $AP)))
                                                (&= (app (@ (: $F $pi_AP)) $y) $x))))
                          (Mtext "(同前)"))
                    (list $ $=
                          (tup $A
                               (&\|-> $a
                                      (sum (∈ $x $FA)
                                           (&c* (@ (&= $a (app $alpha $x)))
                                                (setI (∈ $y (: $F (cur0 $AP)))
                                                      (&= (app (@ (: $F $pi_AP)) $y) $x))))))
                          $)
                    (list $ $cong
                          (tu0 $A (&\|-> $a (setI (∈ $y (: $F (cur0 $AP)))
                                                  (&= (app $alpha (app (@ (: $F $pi_AP)) $y)) $a))))
                          (Mtext "(20.7)")))))
      (TNote "原文第一行右侧的" $Sigma_alpha "写作" (_ $Sigma $A) ", 应为笔误."))
   (P "至少粗略看来, 这个族的一般形状应该显得合理: 它是" $A "-索引的, 其元素取自一个由"
      (Q $F "形状的对象") "构成的集合, 并被限制到那些 (在某个投影之后) " $alpha "在其上取值为" $a
      "的对象. 为了更完整地领会这个最终表达式的意义, 在看过以下的例子之后再回到它或许会有帮助.")
   (P "我们用开头的例子来实际说明这个构造: 从列表按长度的精化导出长度索引向量的类型. "
      "为了简化, 我们将只考虑布尔值的列表, 并试图导出之前的类型" (Code "BitVec") ".")
   (P "首先, 令" (&cong $2 (&oplus $1 $1)) "是布尔类型所指称的对象, 我们回忆一下" (func $F_BitList $Set $Set)
      "的定义以及其上的代数" (tu0 $NN $length) ":"
      (MB (eqn* ((app $F_BitList $X) $= (&oplus $1 (&c* $2 $X)))
                ((app $F_BitList $f) $= (&oplus $id_1 (@ (&c* (Id $2) $f))))))
      (MB (eqn* ((split2 $length (@ $inl:unit)) $= $0)
                ((split2 $length (@ (Inr (tu0 $b $ell)))) $= (app $succ $ell)))))
   (P "我们现在计算相应的索引归纳类型. 注意到, 我们使用了" (EqRef "20.7") "中" $F^alpha
      "的同构展开, 以避免再次展开定义:"
      (MB (Tab "right left"
               (list $ (appl (_^ $F (Pid "BitList") $length) $NN $P))
               (list $cong
                     (tu0 $NN (&\|-> $n (setI (∈ $y (: $F_BitList (cur0 $NP)))
                                              (&= (app $length (app (@ (: $F_BitList $pi_NP)) $y)) $n)))))
               (list $=
                     (tup $NN
                          (&\|-> $n
                                 (curb
                                  (: (∈ $y (&oplus $1 (&c* $2 (cur0 $NP))))
                                     (Mo "|" #:attr* '((stretchy "true") (symmetric "true")))
                                     (Tab "left"
                                          (list (: (@ (: (&= $y $inl:unit) $and (&= $0 $n))) $or))
                                          (list (@ (: (&= $y (Inr (tu0 $b (tu0 $n_1 $p)))) $and
                                                      (&= (app $succ $n_1) $n))))))))))
               (list $=
                     (tup $NN
                          (: $lc (Tab "left"
                                      (list (&\|-> $0 (setE $inl:unit)))
                                      (list (&\|-> (app $succ $n_1)
                                                   (setI (Inr (tu0 $b (tu0 $n_1 $p)))
                                                         (: (∈ $b $2) $cm (∈ $p (app $P $n_1))))))))))
               (list $=
                     (tup $NN
                          (&\|-> $n
                                 (&oplus (Branch (list $1 (when-n (&= $n $0)))
                                                 (list $empty:set $otherwise))
                                         (Branch (list $empty:set (when-n (&= $n $0)))
                                                 (list (&c* $2 (@ (&c* (setE $n_1) (app $P $n_1))))
                                                       (when-n (&= $n (app $succ $n_1)))))))))))
      (TNote "原文第三行中的" (cur0 $NP) "写作" $NP ", 应为笔误."))
   (P "在同构的意义下 (具体来说, 需要对右边的和项稍作重排和重新结合), 这恰是" (EqRef "20.5") "中导出的函子"
      (Fun "BitVec") "!")
   ((Ex "20.9")
    "考虑以下的结点带颜色的树的归纳类型 (在行文中, 我们避免将其称为" (Q "红黑树")
    ", 因为它们不必维持相关的不变量):"
    (CodeB "inductive RBList (A : Type) where
  | leaf  : RBTree
  | red   : A -> RBTree -> RBTree -> RBTree
  | black : A -> RBTree -> RBTree -> RBTree")
    (TNote "代码第一行中的" (Code "RBList") "应为" (Code "RBTree") ".")
    (Ol (Li "定义自函子" (func $F_RBTree $Set $Set) ", 使得"
            (&cong (deno $RBTree) (: $mu $F_RBTree)) ".")
        (Li "定义一个" $F_RBTree "-代数" $bh ", 它计算" $RBTree "的" (Em "黑高度")
            " (black height), 即从根到叶的路径上黑色结点的最大数目. 你可以假定存在一个函数"
            (func $max:pl (&c* $NN $NN) $NN) ".")
        (Li "使用上述内容, 计算" (func (_^ $F $RBTree $bh) (Fam_ $NN) (Fam_ $NN))
            ", 并从这个表达式读出一个以黑高度为索引的带颜色的树的索引归纳类型. "
            "验证你的定义与你从头开始凭直觉定义这个类型的方式相符.")))
   (H3. #:id "sec-20.4" "正确性")
   (P "这些说明性的例子很有说服力, 但我们还没有证明前述的构造总是刻画了我们感兴趣的索引归纳类型. "
      "首先, 我们甚至不知道函子" $F^alpha "究竟是否具有始代数, 也不知道" -- "如果有的话" --
      "这个代数的载体是否真的同构于" $muF "由" $alpha "进行的精化的朴素子集表述. "
      "在本节里, 我们将概述这些事实的证明, 更多的细节请读者参考Atkey等人的论文 " (Cites 2) ".")
   (H4. #:id "sec-20.4.1" "预备")
   (P "我们从证明所需的几个辅助引理和定义开始. 首先, 回忆一下我们在上一节里的观察, 即函子"
      (func $top $Set $FamSet) "和" (func $U $FamSet $Set)
      "沿着相反的方向映射. 事实上, 我们可以说得更多: 它们构成一个伴随对.")
   ((Env "引理" "20.4.1")
    "函子" (&dashv $U $top) "构成一个伴随对.")
   (Proof
    "我们必须证明" (&cong (appl $Set (appl $U $A $P) $B) (appl $FamSet $AP (: $top $B))) ", 即"
    (MB (&cong (appl $Set $A $B) (appl $FamSet $AP (tu0 $B (&\|-> $_ $1)))) ".")
    "右边的集合的元素是态射的序对"
    (tu0 (func $f $A $B) (&: $f^~ (prod (∈ $a $A) (&-> (app $P $a) $1))))
    ". 但是, 由终对象的性质, " $f^~ "永远只有一种选择, 所以右边同构于函数" (func $f $A $B) "的集合, 即"
    (appl $Set $A $B) ". 自然性是直接的.")
   (P "原来" $top "也是" (Em "左") "伴随, 具体而言是概括函子" $comp:op
      "的左伴随, 但我们不会用到这个事实.")
   (P "和之前一样, 我们现在从" $FamSet "和" $Set "之间 (即族与其索引集合之间) 的函子转向纤维" $FamSet_A
      "和" $FamSet_B "之间 (即具有不同索引集合的族之间) 的函子. 尽管我们在上一节里的构造只需要op-重索引函子"
      $Sigma_f ", 但以下另一种重索引的手段对于我们的证明会有用.")
   ((Def "114" "重索引函子")
    "令" (func $f $A $B) "是一个 (集合的) 函数. " (Em "重索引函子") (func $f^* $FamSet_B $FamSet_A) "由"
    (MB (eqn* ((appl $f^* $B $Q) $= (tu0 $A (&compose $Q $f)))
              ((appl $f^* $id_B $g^~) $= (tu0 $id_A (&compose $g^~ $f)))))
    "定义.")
   (P "注意到, 与" $Sigma_f "不同, 这个函子是反变的: " $f^* "的定义域是" $f "的陪域上的纤维, 反之亦然. "
      "(这就是" (Q "op-重索引") "中的" (Q "op") "前缀的由来.) 因此, 给定函数" (func $f $A $B)
      ", 我们可以产生在" $FamSet_B "和" $FamSet_A "之间沿着两个方向的函子. 此外, 这些函子是伴随的.")
   ((Env "引理" "20.4.2")
    "给定函数" (func $f $A $B) ", 函子" (&dashv $Sigma_f $f^*) "构成一个伴随对.")
   (Proof
    "我们证明"
    (MB (&cong (appl $FamSet_B $Sigma_fAP $BQ) (appl $FamSet_A $AP (appl $f^* $B $Q))) ".")
    "回忆一下, 这些纤维中的态射由其第二个分量 (即它们在族上的映射) 完全刻画, 所以, 展开定义 (并使用"
    (EqRef "20.6") "中索引余积的同构表示), 只需要证明"
    (MB (&cong (curb (&: $g (prod (∈ $b $B)
                                  (&-> (sum (∈ $a (: (inv $f) (bra0 (setE $b)))) (app $P $a))
                                       (app $Q $b)))))
               (curb (&: $h (prod (∈ $a $A) (&-> (app $P $a) (app $Q (app $f $a))))))))
    "并满足自然性. 可以直接验证, 以下定义的" $iota " (从左到右映射) 及其假定的逆的确构成这些集合之间的这样一个同构:"
    (MB (eqn* ((app $iota $g) $= (&\|-> $a $p (appl (app $g (app $f $a)) $a $p)))
              ((app (inv $iota) $h) $= (&\|-> $b (tu0 $a $p) (app (app $h $a) $p))))))
   (P "我们还将用到一个刻画了到重索引后的族的态射的引理: 它们同构于到原本的族的态射中那些按照" $f
      "来映射索引集合的态射.")
   ((Env "引理" "20.4.3")
    "令" $AP "和" $BQ "是" $FamSet "中的对象. 令" (func $f $A $B) "是一个函数. 那么, 在满足"
    (&= (: $U $h) $f) "的" $FamSet "-态射" (func $h $AP $BQ) "的集合与" $FamSet_A "-态射"
    (&-> $AP (appl $f^* $B $Q)) "的集合之间存在一个同构:"
    (MB (&cong (setI (∈ $h (appl $FamSet $AP $BQ)) (&= (: $U $h) $f))
               (appl $FamSet_A $AP (appl $f^* $B $Q)))))
   ((Ex "20.10")
    "证明" (ERef "引理" "20.4.3") ".")
   (P "我们现在可以更新" (FigRef "20.1") "以总结这些额外的结果:")
   (Fig "20.2" (list (FigRef "20.1") "的修订版, 现在带有伴随关系和重索引函子 (为清晰起见, 移除了" $pi ").")
        (families-picture
         (:arrow (pt 202 108) (pt 318 108)) (:math 260 93 #:w 40 $Sigma_f)
         (:math 260 121 #:w 30 #:h 22 (Mo "&perp;"))
         (:arrow (pt 318 152) (pt 202 152)) (:math 260 139 #:w 40 #:h 22 $f^*)
         (:math 226 252 #:w 24 $dashv) (:math 288 252 #:w 24 $dashv)))
   (H4. #:id "sec-20.4.2" "正确性的证明")
   (P "我们想要证明, 给定" $Set "上具有始代数的自函子" $F ", " $FamSet_A "上的自函子" $F^alpha
      "也具有始代数: 也就是说, 我们必须在" $AlgFa "中找到一个始对象. 既然我们已经有了" $AlgF
      "中的始对象, 将" $AlgFa "与这个范畴联系起来就会有用. 效仿" $F^alpha
      "本身的构造, 我们将分两个阶段来做这件事: 首先, 我们将考虑" (func $F:hat $FamSet $FamSet)
      "上的代数, 并将其与" $F "上的代数联系起来; 然后, 我们将注意力限制在" $F:hat "-代数的一种"
      (Q "基于" $alpha "的限制") "上.")
   (P $F:hat "上的代数是范畴" $AlgFh "的元素. 既然" $FamSet (Q "坐落在" $Set "之上")
      " (意即族" $P "位于其索引集合" (: $U $P) (Q "之上") "), 范畴" $AlgFh "同样" (Q "坐落在" $AlgF "之上")
      ", 这一事实由以下的" (Em "代数纤维化") " (algebras fibration) 所见证.")
   ((Def "115" "代数纤维化")
    "由族纤维化" $U "诱导的" (Em "代数纤维化") $U^Alg "是由"
    (MB (eqn* ((appl $U^Alg $P (func $k (: $F:hat $P) $P)) $= (tu0 (: $U $P) (: $U $k)))
              ((app $U^Alg (func $f (tu0 $P $k) (tu0 $Q $k^))) $=
               (func (: $U $f) (tu0 (: $U $P) (: $U $k)) (tu0 (: $U $Q) (: $U $k^))))))
    "定义的函子" (func $U^Alg $AlgFh $AlgF) ".")
   (P "值得停下来对这个定义进行类型检查, 为了简洁, 我们在其中采取了一些记号上的捷径. 回忆一下, "
      (func $U $FamSet $Set) "将族映射到其索引集合. 既然" $F:hat "是" (Em "族") "上的自函子, " $P
      "就包含了一个由某个集合索引的族; " $k "是族的态射, 即函数的序对; 而" $f
      "是族上的自函子上的代数态射 (如" (DefRef "104")
      "所定义), 因而也是族的态射 (满足某个交换性条件). 因此, " $U "在其中的每一个上都有作用.")
   (P $F:hat "上的代数从" $F "上的代数那里继承了另一条有用的性质: 具体来说, 如果" $F "具有始代数, 那么" $F:hat
      "也具有始代数: " (TNote "原文句首的" $F:hat "写作" $F ", 应为笔误."))
   ((Env "定理" "20.4.4")
    "设" $F "具有始代数. 那么, " $F:hat "也具有始代数, 并且其载体为" (app $top $muF) ".")
   (Proof
    "这个证明的关键洞察在于, 载体为" (cur0 $AP) "的" $F "-代数与载体为" $AP "的" $F:hat
    "-代数可以相互导出. Ghani等人 " (Cites 13) " 给出了这个事实的一个证明; 我们不会在这里给出. "
    "使用这个事实, 结果几乎立即可得: 始" $F "-代数的载体" $muF "作为集合同构于"
    (sum (∈ $t $muF) (setE (@ (&\|-> $_ $star))))
    ", 因为和项是一个单元素集. 这个集合恰好是" (cur0 (app $top $muF))
    ", 于是根据前述的可相互导出的事实, " (app $top $muF) "是始" $F:hat "-代数的载体.")
   (P "然而, 既然" $F^alpha "是" $F:hat "由代数" (tu0 $A $alpha)
      "的值进行的限制, 我们想要考察的是相应的受限的代数范畴, 而不是整个" $AlgFh ". 因此, 我们将范畴" $AlgFh
      "限制到我们的精化代数上的恰当的" (Em "纤维") ". 下面给出的这个定义与" $FamSet
      "上的纤维的定义直接类似; 不过, 我们的表述略有不同, 以提示这种构造的一般性. (读者或许会发现, 对下面取值为元组的变量进行"
      (Q "模式匹配") ", 并展开" $U^Alg "和" $U
      "的定义, 从而更直接地看出这种对应, 是值得一做的.) 注意到, 我们现在还采用了将" (tu0 $A $alpha)
      "简单地缩写为" $alpha "的约定.")
   ((Def "116" (list "代数纤维化在" $alpha "上的纤维"))
    "代数纤维化在" $alpha "上的" (Em "纤维") ", 或者等价地说, " (Em $alpha "上的" $F:hat "-代数的范畴")
    ", 记作" $AlgFh_alpha ", 被定义如下:"
    (Ul (Li "对象是满足" (&= (appl $U^Alg $P $k) $alpha) "的" $F:hat "-代数" (tu0 $P $k) ".")
        (Li "态射是满足" (&= (: $U $f) (Id $alpha)) "的" $F:hat "-代数态射"
            (func $f (tu0 $P $k) (tu0 $Q $k^)) ".")))
   (P "再一次, 值得简要地对这个定义进行类型检查. 例如, 对象上的准则是良定义的: " (&= $k (tu0 $k_1 $k_2))
      "是一个态射" (&-> (: $F:hat $P) $P) ", 这是将索引集合显式写出的" (&-> (appl $F:hat $A $P) $AP)
      "的缩写. 根据" $FamSet "的定义, " $k_1 "在载体之间映射; 既然按照定义" (appl $F:hat $A $P) "的载体为"
      $FA ", 我们因而有" (func $k_1 $FA $A) ". 并且, 既然"
      (&= (appl $U^Alg $P $k) (appl $U^Alg $AP (tu0 $k_1 $k_2)) (tu0 $A $k_1)) ", 这与" $alpha
      "具有相同的类型, 即与" (tu0 $A (func $alpha $FA $A)) "具有相同的类型.")
   (P "此外, 原来" $AlgFh_alpha "与" $AlgFa "是相同的范畴, 只不过以" $F:hat "和" $alpha "的" (Q "分解")
      "来描述.")
   ((Env "引理" "20.4.5")
    "令" (tu0 $A $alpha) "是一个" $F "-代数. 那么, 存在范畴的同构"
    (MB (&cong $AlgFh_alpha $AlgFa) "."))
   (Proof
    "观察到" $AlgFh_alpha "的对象是一个族和一个" $FamSet "-态射的序对" -- "即满足" (&= (: $U $k) $alpha)
    "的元组" (tu0 $AP (func $k (appl $F:hat $A $P) $AP)) ". 根据" (ERef "引理" "20.4.3")
    ", 我们可以通过重索引函子将这样的" $FamSet "-态射刻画为" (Fam_ $FA) "-态射, 于是对象等价地表达为"
    (tu0 $AP (func $k^ (appl $F:hat $A $P) (appl (&* $alpha) $A $P))) ". 进而, 我们观察到, 根据"
    (ERef "引理" "20.4.2") ", 态射" (func $k^ (appl $F:hat $A $P) (appl (&* $alpha) $A $P)) "自身与"
    $FamSet_A "-态射" (func (&Prime $k) (: $Sigma_alpha (appl $F:hat $A $P)) $AP) "处于同构之中. 回忆"
    $F^alpha "的定义, 我们可以将其重写为" (func (&Prime $k) (appl $F^alpha $A $P) $AP)
    ". 因此, 我们可以再次等价地将对象重写为" (tu0 $AP (func (&Prime $k) (appl $F^alpha $A $P) $AP))
    ", 这恰是" $AlgFa "中的对象. 沿着相应的同构变换的序列搬运态射, 就产生了所需的在态射上的作用.")
   (P "为了使用范畴的这个新的表述, 我们将为" $AlgFh_alpha
      "复现几个结果, 它们类似于我们对族纤维化所证明的那些结果. 以下的引理是" (ERef "引理" "20.4.2") "和"
      (ERef "引理" "20.4.3") "的类似物; 它们的证明是技术性的, 但并不过分困难, 所以我们将其省略.")
   ((Env "引理" "20.4.6")
    "令" $f "是一个" $F "-代数态射" (&-> (tu0 $A $alpha) (tu0 $B $beta)) ". 那么, 存在函子"
    (func (SigmaAlg $f) $AlgFh_alpha $AlgFh_beta) "和" (func $f^*Alg $AlgFh_beta $AlgFh_alpha) ", 使得"
    (&dashv (SigmaAlg $f) $f^*Alg) ", 并且对于任意的" $F:hat "-代数" (tu0 $AP $k) "和" (tu0 $BQ $k^) ","
    (Ul (Li $F:hat "-代数" (appl (SigmaAlg $f) $AP $k) "的载体为" $Sigma_fAP ", 以及")
        (Li $F:hat "-代数" (appl $f^*Alg $BQ $k^) "的载体为" (appl $f^* $B $Q) ".")))
   ((Env "引理" "20.4.7")
    "令" (tu0 $A $alpha) "和" (tu0 $B $beta) "是" $F "-代数. 固定" $AlgFh_alpha "中的对象" (tu0 $AP $k)
    "和" $AlgFh_beta "中的对象" (tu0 $BQ $k^) ". 令" (func $f (tu0 $A $alpha) (tu0 $B $beta)) "是一个" $F
    "-代数态射. 那么, 在满足" (&= (: $U^Alg $h) $f) "的" $AlgFh "-态射" (func $h $k $k^) "的集合与态射"
    (&-> $k (app $f^*Alg $k^)) "的集合之间存在一个同构:"
    (MB (&cong (setI (∈ $h (appl $AlgFh $k $k^)) (&= (: $U^Alg $h) $f))
               (appl $AlgFh_alpha $k (app $f^*Alg $k^))) ".")
    (TNote "原文将" (tu0 $A $alpha) "和" (tu0 $B $beta) "称为" $F:hat "-代数, 将" $f "称为" $F:hat
           "-代数态射, 并且将公式右侧写作" (appl $AlgFh $k (app $f^*Alg $k^)) ", 应为笔误."))
   (P "我们现在可以为代数纤维化画一个类似于" (FigRef "20.2")
      "的图. 注意到, 我们暂时放弃了族和代数的缩写记号, 以使这个图更好地类比于族纤维化的那个图.")
   (Fig "20.3" "代数纤维化的构造的总结."
        (fibration-picture
         #:w 660 #:cx 330 #:R 300 #:d 160 #:rx 90 #:r 125 #:b 62 #:v 0
         #:total $AlgFh #:base $AlgF #:fibers (list $AlgFh_alpha $AlgFh_beta)
         #:left (list (tu0 $AP (tu0 $alpha $k)) (tu0 (tu0 $A $P^) (tu0 $alpha $k^)))
         #:right (list (tu0 $BQ (tu0 $beta $j)) (tu0 (tu0 $B $Q^) (tu0 $beta $j^)))
         #:base-left (tu0 $A $alpha) #:base-right (tu0 $B $beta) #:base-arrow 24
         (:arrow (pt 256 108) (pt 404 108)) (:math 330 90 #:w 50 #:h 32 (SigmaAlg $f))
         (:math 330 121 #:w 30 #:h 22 (Mo "&perp;"))
         (:arrow (pt 404 154) (pt 256 154)) (:math 330 139 #:w 60 #:h 24 $f^*Alg)
         (:arrow (pt 330 222) (pt 330 270)) (:math 308 246 #:w 40 $U^Alg)))
   (P "具备了这些中间结果, 我们现在终于可以证明我们一开始打算证明的东西: " $F^alpha
      "具有始代数, 并且其载体同构于精化的" (Q "朴素") "解释. 我们作一个简短的观察: 我们可以使用真函子和op-重索引函子将先前由"
      (func $cata $muF $A) "进行的精化的" (Q "朴素") "解释重写如下:"
      (MB (&cong (tu0 $A (&\|-> $a (refine (app $cata $x))))
                 (: (_ $Sigma $cata) (app $top $muF))) "."))
   (P "使用这个表述, 我们现在陈述我们的主要定理.")
   ((Env "定理" "20.4.8")
    "自函子" $F^alpha "具有始代数, 并且其载体为" (: (_ $Sigma $cata) (app $top $muF)) ".")
   (Proof
    "我们将首先在" $AlgFh_alpha "中构造一个候选的代数, 然后证明它是始的. 注意到, 根据"
    (ERef "引理" "20.4.5") ", 这等价于找出一个" $F^alpha "-代数并证明其在" $AlgFa "中的始性." (Br)
    "由" (ERef "定理" "20.4.4") ", 我们得到" $AlgFh "中的始代数" (tu0 (app $top $muF) $in_Fh)
    ". 我们将用它来构造" $alpha "上的纤维中的始对象. 效仿" $F^alpha
    "的构造, 我们应用代数纤维化的op-重索引函子" (SigmaAlg $cata) "以得到"
    (MB (tup (: (SigmaAlg $cata) (app $top $muF))
             (func (: (SigmaAlg $cata) $in_Fh)
                   (app $F:hat (app $top $muF)) (app $top $muF))) ".")
    "我们的目标是证明这个对象就是我们想要的" $AlgFh_alpha "中的始对象." (Br)
    "首先, 观察到根据" (ERef "引理" "20.4.6") ", 我们有"
    (MB (&cong (: (SigmaAlg $cata) (app $top $muF)) (: (_ $Sigma $cata) (app $top $muF))) ",")
    "即这个代数的载体就是我们的朴素精化编码. 于是, 只剩下证明这个代数的确是始的." (Br)
    "我们直接从定义证明始性: 我们证明在" (: (SigmaAlg $cata) $in_Fh) "和任意的" $F:hat "-代数"
    (func $k (appl $F:hat $A $P) $AP)
    "之间恰有一个态射 (此后, 我们将仅以结构映射来表示所讨论的每个代数). 我们考虑一系列hom集的同构:"
    (MB (Tab "right left left"
             (list $ (ap $AlgFh_alpha (tup (: (SigmaAlg $cata) $in_Fh) $k)) $)
             (list $cong (appl (_ (@ $AlgFh) $in_F) $in_Fh (app (&* $cata) $k))
                   (Mtext "(引理20.4.6的伴随部分)"))
             (list $cong (setI (∈ $h (appl $AlgFh $in_Fh $k)) (&= (: $U^Alg $h) $cata))
                   (Mtext "(引理20.4.7)"))))
    "注意到, 这最后一个集合是从始对象出发的态射的一个子集, 所以它至多可以有一个元素 (即" (Cata $k)
    "). 如果它要成为一个单元素集, 那么它必须的确包含" (Cata $k) ", 所以具体来说必然有"
    (MB (&= (: $U^Alg (Cata $k)) $cata) ".")
    "回忆一下, " $U^Alg "是左伴随, 所以它保持余极限: 上述的 (从始对象出发的态射的) 等式因而成立." (Br)
    "相应地, 代数" (: (SigmaAlg $cata) $in_Fh) "的确在" $AlgFh_alpha "中是始的, 从而完成了证明.")
   (P "在结束本节之前, 值得注意的是, 这里给出的构造可以以各种方式扩展, 例如支持由并非直接表达为折叠的函数所定义的精化. "
      "细节请读者参考Atkey等人 " (Cites 2) ".")
   (P "最后, 让我们盘点一下我们所做的事情. 我们从将简单归纳类型解释为自函子" $F "的始代数"
      (tu0 $muF (_ (Sf "in") $muF)) "开始. 在这种解释下, 由折叠定义的从数据类型出发的映射就是由始性保证的" $F
      "-代数同态" $cata ". 接着, 我们以" (Em "族")
      "上的自函子的始代数给出了索引归纳类型的范畴语义, 在其中我们给出了精化"
      (setI (&: $x $muF) (&= (app $cata $x) $a)) "的一个" (Q "朴素")
      "子集解释. 为了找出对应于这个语义解释的索引归纳类型, 我们使用刻画了未精化的简单归纳类型的函子" $F "的一个"
      (Em "提升") "构造了族上的自函子" $F^alpha
      ". 最后, 我们证明了这个构造产生了一个始代数, 其载体就是我们在朴素翻译中所找出的载体.")
   (H3. #:id "sec-20.5" "一份通往纤维范畴论的(字面意义上的)邀请")
   (P "贯穿本章, 我们追随Atkey等人 " (Cites 2) ", 小心地呈现材料以使其容许推广到抽象的" (Em "纤维化")
      "语言, 并且在本章的过程中逐渐将我们的呈现调整为以纤维化的构造来进行的更抽象的表述. 遗憾的是, 我们在这里没有篇幅来呈现完整的推广"
      -- "一个可以在任意的" (Em "具有非常强的余积的完全笛卡尔Lawvere范畴") "中实施的构造" --
      "或者就纤维化本身来讨论纤维化.")
   (P "取而代之, 我们为读者指出以下的资料. Atkey等人 " (Cites 2)
      " 对于这份材料的原始发展进一步示意了它的推广, 此外还提供了几个其他的构造, 它们将更广泛的精化类翻译为索引归纳类型. Ghani等人的论文 "
      (Cites 13) " 包含了我们在本文中使用的保真提升" $F:hat
      "的原始的抽象推导. 一些相关的背景也可以在Jacobs关于概括范畴 (comprehension category) 的论文 "
      (Cites 16) " 中找到, 而同一作者的教科书" (I "Categorical Logic and Type Theory") " " (Cites 17)
      " 提供了对于纤维范畴论的阐述和若干应用. 从这些资料之中选取一些材料, 应该就能提供充分的背景, "
      "从而在一般的纤维化背景下解释本章, 由此刻画统一精化类型和索引类型所需的精确的范畴结构.")
   (P (B "练习解答"))
   ((Sol "20.1")
    "取" (&= (deno $true) $inl) "和" (&= (deno $false) $inr) ", 分别为到余积的左注入和右注入, 并取"
    (&= (deno (appl $if $t $e)) (li0 $t $e)) ". 交换性和递归子的唯一性可由余积的泛性质立即得到. "
    (TNote "原文此处写作" (&= (deno (appl $if $t $e)) (tupa0 $t $e)) ", 应为笔误."))
   ((Sol "20.2")
    "既然没有显式给出" $ExtNat "的递归子, 我们首先导出其定型规则 (其等式定律类似于普通的自然数递归子的等式定律):"
    (MB (Rule #f
              (!- (&: $e_z $tau)) (!- (&: $x $tau) (&: $e_s $tau)) (!- (&: $e_i $tau))
              (!- (&: $n $ExtNat)
                  (&: (app (appl $rec $e_z (: $x $. $e_s) $e_i) $n) $tau))))
    (TNote "原文的结论写作" (!- (&: (appl $rec $e_z (: $x $. $e_s) $e_i) $tau)) ", 漏掉了递归子的主前提.")
    "正如提示所暗示的, 这个例子不同于前面的例子, 因为有三个而不是两个构造子, 从而在我们的图里产生了第三个方块; 它是一个"
    (Q "旋转门") "而不是一对方块. 它看起来如下:"
    (let (($r (appl (_ $rec $ExtNat) $e_z (: $x $. $e_s) $e_i)))
      (CD 660 320
          `((a . ,(N 60 20 $1 #:w 16)) (b . ,(N 60 112 $1 #:w 16))
            (c . ,(N 60 206 $1 #:w 16)) (d . ,(N 60 298 $1 #:w 16))
            (e . ,(N 240 112 (deno $ExtNat) #:w 78)) (t . ,(N 240 206 (deno $tau) #:w 30))
            (e2 . ,(N 480 112 (deno $ExtNat) #:w 78)) (t2 . ,(N 480 206 (deno $tau) #:w 30)))
          (E 'a 'b $id_1 #:side 1 #:d 16) (E 'c 'd $id_1 #:side 1 #:d 16)
          (E 'a 'e (Pid "inf") #:d 18) (E 'b 't $e_i #:pos 1/4 #:d 14)
          (E 'c 'e (Pid "zero") #:pos 1/4 #:d 22) (E 'd 't $e_z #:side 1 #:d 16)
          (E 'e 't $r #:d 78 #:lw 150 #:dashed? #t) (E 'e2 't2 $r #:d 78 #:lw 150 #:dashed? #t)
          (E 'e2 'e $succ #:side 1) (E 't2 't $e_s))))
   ((Sol "20.3")
    (Ol (Li $F_SelfTree "在对象和态射上的作用给出如下:"
            (MB (eqn* ((app $F_SelfTree $X) $= (&oplus $1 (&c* $A (^ $X $A))))
                      ((app $F_SelfTree $e) $=
                       (&oplus $id_1 (@ (&c* $id_A (app $lambda (&compose $e $app)))))))))
        (Li "相关的代数是"
            (MB (&= (&: (_ $alpha (Pid "selfHeight"))
                        (&-> (split2 $F_SelfTree (deno $Nat)) (deno $Nat)))
                    (li0 $0 (&compose $succ $app $flip:iso))) ".")
            "我们用" (func $flip:iso (&c* $A (^ $X $A)) (&c* (^ $X $A) $A)) "表示见证了积的交换性的同构.")))
   ((Sol "20.4")
    "固定对象" (&cm $A $B) "并考虑它们的指数对象. 既然" (func $app (&c* (^ $B $A) $A) $B)
    ", 我们就被引导着定义自函子" (&= (app $F $X) (&c* (^ $X $A) $A)) ", 其在态射上的作用由"
    (&= (app $F $e) (&c* (app $lambda (&compose $e $app)) $id_A))
    "给出. (注意到, 尽管" $app "的类型提到了两个对象, 但自函子只有一种可能的选择: 如果我们试图定义关于" $A
    "的函子, 那么它将会是反变的.)" (Br)
    "我们断言始对象" $0 "的恒等态射就是始" $F "-代数. 为了明白其原因, 首先观察到"
    (: (&= (app $F $0) (&c* (^ $0 $A) $A)) $cong (&cong (&c* $0 $A) $0)) ", 于是始代数的选择"
    (func (Id $0) (app $F $0) $0) " (沿着相关的同构搬运) 通过了类型检查. 此外, 其始性可由" $0
    "是始对象这一事实立即得到." (Br)
    "因此, 根据Lambek引理, 我们有" (&cong $muF $0) ", 于是这个函子所刻画的归纳类型是空的. 我们可以读出相应的"
    (Code "inductive") "定义:"
    (CodeB "inductive Empty' (A : Type) : Type where
  | mk : (A -> Empty' A) -> Empty' A -> Empty' A")
    (TNote "根据" (&= (app $F $X) (&c* (^ $X $A) $A)) ", 构造子" (Code "mk") "的第二个参数的类型应为"
           (Code "A") ", 而不是" (Code "Empty' A") "."))
   (let* (($muF:d (deno $muF)) ($rho:d (deno $rho)) ($F-rho (split2 $F $rho:d))
          ($comb (: $t $. $tau)) ($Frec (app $F $rec:e)) ($beta-rec (^ $beta $rec)) ($eta-rec (^ $eta $rec))
          (square
           (lambda (dashed?)
             (CD 380 150
                 `((a . ,(N 120 24 (app $F $muF) #:w 52)) (b . ,(N 270 24 $muF:d #:w 36))
                   (c . ,(N 120 122 $F-rho #:w 44)) (d . ,(N 270 122 $rho:d #:w 30)))
                 (E 'a 'b $fold) (E 'a 'c $Frec #:side 1 #:d 56 #:lw 100)
                 (E 'b 'd $rec:e #:d 40 #:lw 90 #:dashed? dashed?) (E 'c 'd $e_1)))))
     ((Sol "20.5")
      "我们依次翻译每条规则."
      (Ul (Li (RLabel "T-fold") ": 如前所述, 这条规则的正性假设类似于由" $comb "所指称的自函子" $F
              "具有始代数的要求. 替换" (Subst $tau (: $mu $comb) $t) "对应于为" (app $F $t) "中的函子变量" $t
              "代入" (deno (: $mu $comb)) ": 它就是函子在对象上的作用. "
              (TNote "代入的对象原文写作" (deno $tau) ", 应为笔误.")
              "因此, 规则的结论诱导出以下的态射:"
              (CD 260 40
                  `((a . ,(N 56 24 (deno (app $F $muF)) #:w 70)) (b . ,(N 210 24 $muF:d #:w 36)))
                  (E 'a 'b $fold)))
          (Li (RLabel "T-rec") ": 既然我们知道了如何解释类型变量的替换, 这个翻译就可以机械地进行: 规则的假设是说, 我们有一个态射"
              (func $e_1 $F-rho $rho:d) ", 而结论用它来产生一个态射" (&-> $muF $rho:d) ": "
              (TNote "原文此处写作" (func $e_1 $rho:d $F-rho) ", 应为笔误.")
              (CD 380 150
                  `((b . ,(N 270 24 $muF:d #:w 36))
                    (c . ,(N 120 122 $F-rho #:w 44)) (d . ,(N 270 122 $rho:d #:w 30)))
                  (E 'b 'd $rec:e #:d 40 #:lw 90) (E 'c 'd $e_1)))
          (Li $beta-rec ": 现在我们必须应对函数" (app $map $e) ". 观察到规则" (RLabel "T-map") "中有"
              (&: $e (Subst (@ $comb) $rho $t)) ", 所以我们知道" $e "的类型指称了函子应用" $F-rho
              ". 关键的洞察" -- "通过查看这个函数的样例" $beta "规则最容易观察到" -- "在于函数" (app $map $e)
              "恰好指称了" $F "在" (Em "态射") " (即项) 上的作用. 因此, 我们将" (app $map $e) "翻译为态射作用"
              (app $F $dummy) "." (Br)
              "我们现在可以解释" $beta-rec "规则了. 左边对应于态射" (&compose $rec:e $fold)
              ". 右边变成了 (为清晰起见移除显式的点" $y ", 并回忆起替换变成了态射复合) "
              (&compose $e_1 (deno (app (app $map $e_2) $rec:e))) ", 它展开为" (&compose $e_1 $Frec)
              ". 既然这条规则是等式性的, 我们就有这两个态射相等, 即"
              (MB (&= (&compose $rec:e $fold) (&compose $e_1 $Frec)))
              "这只是在说, 如果我们将前两条规则的图缝合在一起, 所得的方块交换:"
              (square #f))
          (Li $eta-rec ": 这条规则的假设翻译为"
              (MB (&= (&compose $e $fold) (&compose $e_1 $Frec)))
              "而其结论翻译为"
              (MB (&= $e $rec:e) ".")
              "换言之, 任何满足来自" $beta "规则的等式的态射" $e "必然等于递归子; 也就是说, 递归子是唯一的. "
              "我们在上面的图中反映这一点:"
              (square #t)))
      "观察到 (将" $fold "重命名为" $c ", 将" $e_1 "重命名为" $f_c ", 并将" $rho "重命名为" $A
      ") 我们现在已经到达了先前的翻译中所导出的同一个图!"))
   ((Sol "20.6")
    (MB (&= (appl (Fun "Fin") $NN $P)
            (tup $NN
                 (: $lc (Tab "left"
                             (list (&\|-> $0 $empty:set))
                             (list (&\|-> (app $succ $n) (&oplus $1 (app $P $n))))))))))
   ((Sol "20.7")
    "首先, 注意到" (Q "直接的") "态射" $psi "具体来说是"
    (MB (&= $psi (tu0 $f (&\|-> $a $p (tu0 $a $p)))) ".")
    (TNote "原文左侧写作" (appl $psi $a $p) ", 应为笔误.")
    "(注意到, 我们使用了" (EqRef "20.6") "中给出的索引余积的同构表述以尽量减少繁文缛节.)"
    (let (($pi_S (_ $pi $Sigma_fAP)) ($psi:c (cur0 $psi)))
      (Ol (Li "展开定义, 我们发现"
              (MB (&= (appl (@ (&compose $f $pi_AP)) $a $p) (app $f $a)))
              "以及"
              (MB (&= (appl (@ (&compose $pi_S $psi:c)) $a $p)
                      (appl $pi_S (app $f $a) $a $p)
                      (app $f $a)))
              "于是"
              (MB (&= (&compose $f $pi_AP) (&compose $pi_S $psi:c)))
              "正如所要求的那样.")
          (Li "定义" $psi:c "的假定的逆为" (func $iota (cur0 $Sigma_fAP) (cur0 $AP)) ", 由"
              (MB (&= (appl $iota $b (tu0 $a $p)) (tu0 $a $p)))
              "给出. 然后观察到"
              (MB (&= (app $psi:c (appl $iota $b (tu0 $a $p)))
                      (appl $psi:c $a $p)
                      (tu0 (app $f $a) (tu0 $a $p))
                      (tu0 $b (tu0 $a $p))))
              "其中最后一个等式由" $Sigma_fAP "的定义得出, 此外"
              (MB (&= (app $iota (appl $psi:c $a $p))
                      (appl $iota (app $f $a) (tu0 $a $p))
                      (tu0 $a $p)))
              "于是" $psi:c "的确是一个同构, 其逆为" $iota "."))))
   ((Sol "20.8")
    "这显然是一个提升, 因为"
    (MB (&= (app $F (appl $U $A $P)) $FA (appl $U $FA (&\|-> $_ $1)) (app $U (appl $F:hat $A $P))))
    "并且"
    (MB (&= (app $F (appl $U $f $f^~)) (: $F $f) (appl $U (: $F $f) (&\|-> $_ $id_1))
            (app $U (appl $F:hat $f $f^~))) ".")
    "此外, 它是保真的, 这由自然同构"
    (MB (&= (_ $eta $AP) (_ $id $AP)))
    "所见证, 因为注意到"
    (MB (&= (app $top (app $F $A)) (tu0 $FA (&\|-> $_ $1)) (app $F:hat (app $top $A))))
    "以及"
    (MB (&= (app $top (app $F $f)) (tu0 (: $F $f) (&\|-> $_ $id_1)) (app $F:hat (app $top $f))))
    "可知以下的方块平凡地交换: "
    (TNote "上面的第二个和第五个公式中的" (: $F $f) ", 原文在作为序对的第一个分量时均写作" $f ", 应为笔误.")
    (let (($l (@ (&compose $top $F))) ($r (@ (&compose $F:hat $top))))
      (CD 480 160
          `((a . ,(N 130 28 (app $l $A) #:w 86)) (b . ,(N 340 28 (app $r $A) #:w 86))
            (c . ,(N 130 128 (app $l $B) #:w 86)) (d . ,(N 340 128 (app $r $B) #:w 86)))
          (E 'a 'b (_ $eta (tu0 $A (&\|-> $_ $1))) #:d 16)
          (E 'c 'd (_ $eta (tu0 $B (&\|-> $_ $1))) #:side 1 #:d 16)
          (E 'a 'c (app $l $f) #:side 1 #:d 48) (E 'b 'd (app $r $f) #:d 48))))
   ((Sol "20.9")
    (let* (($NPc (cur0 $NP))
           ($pairs (&c* $A (@ (&c* $NPc $NPc))))
           ($X2 (@ (&c* $A (@ (&c* $X $X)))))
           ($e2 (@ (&c* $id_A (@ (&c* $e $e)))))
           ($arg (tu0 $a (tu0 (tu0 $m_l $p_l) (tu0 $m_r $p_r))))
           ($max:m (appl $max:pl $m_l $m_r))
           ($kids (&c* $A (@ (&c* (@ (&c* (setE $m_l) (app $P $m_l)))
                                  (@ (&c* (setE $m_r) (app $P $m_r))))))))
      (Ol (Li "自函子" $F_RBTree "在对象和态射上具有以下的作用:"
              (MB (eqn* ((app $F_RBTree $X) $= (&oplus $1 (@ (&oplus $X2 $X2))))
                        ((app $F_RBTree $e) $= (&oplus $id_1 (@ (&oplus $e2 $e2)))))))
          (Li "想要的" $F_RBTree "-代数是"
              (MB (&= (_ $alpha $bh)
                      (li0 $0 (li0 (&compose $succ $max:pl $pi_2) (&compose $max:pl $pi_2))))))
          (Li "我们计算如下:"
              (MB (Tab "right left"
                       (list $ (appl (_^ $F $RBTree $bh) $NN $P))
                       (list $cong
                             (tu0 $NN
                                  (&\|-> $n
                                         (setI (∈ $y (: $F_RBTree $NPc))
                                               (&= (app $bh (app (@ (: $F_RBTree $pi_NP)) $y)) $n)))))
                       (list $=
                             (tup $NN
                                  (&\|-> $n
                                         (curb
                                          (Tab "left"
                                               (list (: (∈ $y (&oplus $1 (@ (&oplus (@ $pairs) (@ $pairs)))))
                                                        $\|))
                                               (list (Ind 2 (@ (: (&= $y $inl:unit) $and (&= $0 $n))) $or))
                                               (list (Ind 2 (@ (: (&= $y (Inr (@ (Inl $arg)))) $and
                                                                  (&= $n (app $succ $max:m))))
                                                          $or))
                                               (list (Ind 2 (@ (: (&= $y (Inr (@ (Inr $arg)))) $and
                                                                  (&= $n $max:m)))))))))) 
                       (list $=
                             (tup $NN
                                  (&\|-> $n
                                         (Tab "left"
                                              (list (: (Branch (list $1 (when-n (&= $n $0)))
                                                               (list $empty:set $otherwise))
                                                       $oplus))
                                              (list (pare
                                                     (Tab "left"
                                                          (list (: (Branch
                                                                    (list $kids (when-n (&= $n (app $succ $max:m))))
                                                                    (list $empty:set $otherwise))
                                                                   $oplus))
                                                          (list (Branch (list $kids (when-n (&= $n $max:m)))
                                                                        (list $empty:set $otherwise)))))))))))) 
              (TNote "原文第二行和第三行中的" $NPc "均写作" $NP ", 第三行的" $m_l "和" $m_r "在" $max:pl
                     "的参数中写作" (_ $n $ell) "和" (_ $n $r) ", 并且第二个和第三个析取项之间漏掉了" (Q "或")
                     ", 应为笔误.")
              "可以验证, 这同构于以下归纳类型的翻译:"
              (CodeB "inductive BHRBTree : Nat -> Type where
  | leaf : BHRBTree 0
  | red  : {m n : Nat} -> A -> BHRBTree m -> BHRBTree n -> BHRBTree (succ (max m n))
  | red  : {m n : Nat} -> A -> BHRBTree m -> BHRBTree n -> BHRBTree (max m n)")
              (TNote "代码中的前一个" (Code "red") "应为" (Code "black")
                     ", 因为只有黑色结点才使黑高度增加. 相应地, 上面的计算将和的前一项当作了黑色结点的情形, "
                     "这与练习中先" (Code "red") "后" (Code "black") "的顺序相反.")))))
   ((Sol "20.10")
    "回忆一下, 从" $AP "到" $BQ "的" $FamSet "-态射是序对"
    (MB (tup (func $h $A $B) (&: $h^~ (prod (∈ $a $A) (&-> (app $P $a) (app $Q (app $h $a)))))) ".")
    "引理陈述中左边的集合是将这样的序对限制到第一个元素为" $f "的那些, 所以它们具有形式"
    (MB (tup $f (&: $h^~ (prod (∈ $a $A) (&-> (app $P $a) (app $Q (app $f $a)))))) ".")
    "根据" $FamSet_A "和" $f^* "的定义, 右边的集合中的态射是序对"
    (MB (tup $id_A (&: $f^~ (prod (∈ $a $A) (&-> (app $P $a) (app $Q (app $f $a)))))) ".")
    "既然任一集合中每个序对的第一个分量都是固定的, 两个集合都同构于类型为"
    (MB (prod (∈ $a $A) (&-> (app $P $a) (app $Q (app $f $a)))))
    "的函数的集合, 因而彼此同构.")
   ))
