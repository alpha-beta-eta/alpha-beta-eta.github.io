#lang racket
(provide hott_rijke_p9)
(require SMathML "hott_rijke_defs.rkt")
;local notation
(define-sf*
  ($hom "hom")
  ($count "count")
  ($Prop "Prop")
  ($is-surj "is-surj")
  ($is-emb "is-emb")
  ($is-inj "is-inj")
  ($is-decidable "is-decidable")
  ($is-empty "is-empty")
  ($is-finite "is-finite")
  ($star-value "star-value")
  ($htpy-eq "htpy-eq")
  ($Ssf "S"))
(define $im (Rm "im"))
(define $hole (Mi "&minus;"))
(define $is-finite^ (&prime $is-finite))
(define $hom_X (_ $hom $X))
(define $U0 (_ $Universe $0))
(define $Prop_U (_ $Prop $Universe))
(define $PS_U (_ $P:script $Universe))
(define $emb (Mo "&#8618;"))
(define $emb_d (_ $emb (Rm "d")))
(define $surj (Mo "&#8608;"))
(define-infix*
  (&emb $emb)
  (&embd $emb_d)
  (&surj $surj))
(define (ImOf f) (app $im f))
(define (Fib f x) (app (_ $fib f) x))
(define (Hom f g) (appl $hom_X f g))
(define (Trunc x) (&norm x))
(define (TruncB x) (dver x))
(define (Fin k) (_ $Fin k))
(define (BS k) (_ (It "BS") k))
(define (Fall n m) (_ (@ n) m))
(define (Stir m n) (curb (Mfrac #:attr* '((linethickness "0")) m n)))
(define (Exi b B) (: (_ $exist (@ b)) B))
(define (All b B) (: (_ $forall (@ b)) B))
(define (Arr l) (^^ $--> l))
(define (PreC f) (&circ $hole f))
;diagrams
(define (lab x) (and x (sm x)))
;commuting triangle a -top-> b, both over x
(define (Tri a b x top l r #:wa [wa 20] #:wb [wb 20] #:dx [dx 100] #:dashed? [dashed? #f])
  (define ax (+ 20 (/ wa 2)))
  (define bx (+ ax dx))
  (CD (+ bx (/ wb 2) 20) 105
      `((a . ,(N ax 25 a #:w wa)) (b . ,(N bx 25 b #:w wb)) (x . ,(N (/ (+ ax bx) 2) 85 x #:w 20)))
      (E 'a 'b (lab top) #:dashed? dashed?)
      (E 'a 'x (lab l) #:side 1)
      (E 'b 'x (lab r))))
;two triangles side by side
(define (Tri2 a b x top l r a2 b2 x2 top2 l2 r2)
  (CD 360 105
      `((a . ,(N 40 25 a #:w 20)) (b . ,(N 140 25 b #:w 20)) (x . ,(N 90 85 x #:w 20))
        (a2 . ,(N 220 25 a2 #:w 20)) (b2 . ,(N 320 25 b2 #:w 20)) (x2 . ,(N 270 85 x2 #:w 20)))
      (E 'a 'b (lab top)) (E 'a 'x (lab l) #:side 1) (E 'b 'x (lab r))
      (E 'a2 'b2 (lab top2)) (E 'a2 'x2 (lab l2) #:side 1) (E 'b2 'x2 (lab r2))))
;commuting square; ws = widths of tl tr bl br
(define (Sq tl tr bl br top left right bottom
            #:w w #:h [h 110] #:lx lx #:rx rx #:ws ws #:nh [nh 30]
            #:dl [dl 13] #:dr [dr 13] #:lw [lw 140] #:up? [up? #f])
  (CD w h
      `((tl . ,(N lx 20 tl #:w (list-ref ws 0) #:h nh))
        (tr . ,(N rx 20 tr #:w (list-ref ws 1) #:h nh))
        (bl . ,(N lx (- h 20) bl #:w (list-ref ws 2) #:h nh))
        (br . ,(N rx (- h 20) br #:w (list-ref ws 3) #:h nh)))
      (E 'tl 'tr (lab top) #:lw lw)
      (E 'tl 'bl (lab left) #:side 1 #:d dl #:lw lw)
      (if up?
          (E 'br 'tr (lab right) #:side 1 #:d dr #:lw lw)
          (E 'tr 'br (lab right) #:d dr #:lw lw))
      (E 'bl 'br (lab bottom) #:side 1 #:lw lw)))
(define $SigBx (Sigma (Ty $x $A) (app $B $x)))
(define $PiBx (Pi (Ty $x $A) (app $B $x)))
(define (FinX k X) (&simeq (Fin k) X))
(define (SigFin X) (Sigma (Ty $k $NN) (FinX $k X)))
(define hott_rijke_p9
  (list
   ;chapter 15
   (H2. "像分解" #:id "ch-15")
   (P "映射" (Ty $f (&-> $A $X)) "的像可以看作" $X "的包含" $f
      "的所有值的最小子类型. 更确切地说, " $f "的像是一个嵌入"
      (Ty $i (&emb (ImOf $f) $X)) ", 它处在一个交换三角形"
      (Tri $A (ImOf $f) $X $q $f $i #:wb 40)
      "中, 并且满足" $f "的像的" (Em "泛性质") ". 这个泛性质是说, 如果一个子类型"
      (&emb $B $X) "包含" $f "的所有值, 那么它也包含" $f "的像.")
   (H3. "映射的像" #:id "sec-15.1")
   (H4 "像的泛性质")
   (P "回忆在" (ExRef "13.15") "中我们作过如下定义:")
   ((Definition #:id "e-15.1.1")
    "设" (Ty $f (&-> $A $X)) "和" (Ty $g (&-> $B $X)) "是映射. 一个"
    (B $X "上从" $f "到" $g "的态射") "由一个映射" (Ty $h (&-> $A $B))
    "以及一个同伦" (Ty $H (&htpy $f (&circ $g $h))) "组成, 这个同伦见证了三角形"
    (Tri $A $B $X $h $f $g)
    "交换. 因此, 我们定义类型"
    (MB (&:= (Hom $f $g) (Sigma (Ty $h (&-> $A $B)) (&htpy $f (&circ $g $h)))) ".")
    $X "上的态射的复合定义为"
    (MB (&:= (&circ (tu0 $k $K) (tu0 $h $H))
             (tu0 (&circ $k $h) (&cdot $H (@ (&cdot $K $h))))) "."))
   ((Definition #:id "e-15.1.2")
    "考虑一个交换三角形"
    (Tri $A $I $X $q $f $i)
    "其中" (Ty $H (&htpy $f (&circ $i $q))) ", 并且" $i "是一个嵌入. 如果对每个嵌入"
    (Ty $m (&emb $B $X)) ", 前复合函数"
    (MB (Ty (PreC (tu0 $q $H)) (&-> (Hom $i $m) (Hom $f $m))))
    "都是一个等价, 我们就说" $i "满足" (B $f "的像的泛性质") ".")
   ((Lemma #:id "e-15.1.3")
    "对任意" (Ty $f (&-> $A $X)) "和任意嵌入" (Ty $m (&-> $B $X))
    ", 类型" (Hom $f $m) "是一个命题.")
   ((proof)
    "回忆在" (ExRef "13.15") "中, 类型" (Hom $f $m) "等价于类型"
    (MB (Pi (Ty $a $A) (Fib $m (app $f $a))) ".")
    "此外, 回忆" (Ref "e-12.2.3") "说的是, 一个映射是嵌入当且仅当它的纤维都是命题. "
    "因此我们看到类型" (Pi (Ty $a $A) (Fib $m (app $f $a)))
    "是命题的乘积, 从而由" (Ref "e-13.1.5") "它是一个命题.")
   ((Proposition #:id "e-15.1.4")
    "考虑一个交换三角形"
    (Tri $A $I $X $q $f $i)
    "其中" (Ty $H (&htpy $f (&circ $i $q))) ", 并且" $i "是一个嵌入. 那么以下几条是等价的:"
    (Enum "i"
          (Li "嵌入" $i "满足" $f "的像包含的泛性质.")
          (Li "对每个嵌入" (Ty $m (&-> $B $X)) ", 都有一个映射"
              (MB (&-> (Hom $f $m) (Hom $i $m)) "."))))
   ((proof)
    "由于对每个嵌入" (Ty $m (&-> $B $X)) ", " (Hom $f $m)
    "都是一个命题, 由" (Ref "e-14.1.2") "中所作的观察立即得到这一断言.")
   (H4 "像的存在性")
   (P "映射" (Ty $f (&-> $A $X)) "的像可以用命题截断来定义.")
   ((Definition #:id "e-15.1.5")
    "对任意映射" (Ty $f (&-> $A $X)) ", 我们把" $f "的" (B "像") "定义为类型"
    (MB (&:= (ImOf $f) (Sigma (Ty $x $X) (Trunc (Fib $f $x)))) ".")
    "此外, 我们定义"
    (Enum "i"
          (Li (B "像包含")
              (MB (Ty $i_f (&-> (ImOf $f) $X)))
              "为投影" $pr_1 ",")
          (Li "映射"
              (MB (Ty $q_f (&-> $A (ImOf $f))))
              "为由" (&:= (app $q_f $x) (tu0 (app $f $x) (appl $eta $x (_ $refl (app $f $x)))))
              "给出的映射, 以及")
          (Li "同伦" (Ty $I_f (&htpy $f (&circ $i_f $q_f))) "见证三角形"
              (Tri $A (ImOf $f) $X $q_f $f $i_f #:wb 40)
              "交换, 我们把它定义为由" (&:= (app $I_f $x) (_ $refl (app $f $x))) "给出.")))
   ((Proposition #:id "e-15.1.6")
    "任意映射" (Ty $f (&-> $A $X)) "的像包含" (Ty $i_f (&-> (ImOf $f) $X)) "是一个嵌入.")
   ((proof)
    "由" (Ref "e-12.2.4") "直接得到这一断言, 因为对每个" (Ty $x $X) ", 类型"
    (Trunc (Fib $f $x)) "都是一个命题.")
   ((Theorem #:id "e-15.1.7")
    "任意映射" (Ty $f (&-> $A $X)) "的像包含" (Ty $i_f (&-> (ImOf $f) $X))
    "满足" $f "的像包含的泛性质.")
   ((proof)
    "考虑一个嵌入" (Ty $m (&emb $B $X)) ". 注意我们有一个交换方块"
    (Sq (Hom $i_f $m) (Hom $f $m)
        (pare (Pi (Ty $x $X) (&-> (Fib $i_f $x) (Fib $m $x))))
        (pare (Pi (Ty $x $X) (&-> (Fib $f $x) (Fib $m $x))))
        #f #f #f (&\|-> $h (Lam $x (&circ (_ $h $x) (_ $phi $x))))
        #:w 640 #:lx 135 #:rx 505 #:ws '(90 90 230 220) #:nh 36)
    "其中四个类型都是命题, 并且竖直的映射都是等价. 因此只需构造一个映射"
    (MB (&-> (pare (Pi (Ty $x $X) (&-> (Fib $f $x) (Fib $m $x))))
             (pare (Pi (Ty $x $X) (&-> (Fib $i_f $x) (Fib $m $x))))))
    "纤维" (Fib $i_f $x) "等价于命题截断" (Trunc (Fib $f $x))
    ", 而由" $m "是嵌入的假设, 类型" (Fib $m $x)
    "是一个命题. 因此我们由命题截断的泛性质得到所需的映射.")
   (H4 "像的唯一性")
   (P "现在我们来证明, 像的泛性质蕴涵像在相差一个等价的意义下是唯一确定的.")
   ((Theorem #:id "e-15.1.8")
    "设" $f "是一个映射, 考虑两个交换三角形"
    (Tri2 $A $B $X $q $f $i $A $B^ $X $q^ $f $i^)
    "其中" (Ty $I (&htpy $f (&circ $i $q))) ", " (Ty $I^ (&htpy $f (&circ $i^ $q^)))
    ", 并且假定" $i "和" $i^ "都是嵌入. 那么, 如果以下三条性质中的任意两条成立, 第三条也成立:"
    (Enum "i"
          (Li "嵌入" $i "满足" $f "的像包含的泛性质.")
          (Li "嵌入" $i^ "满足" $f "的像包含的泛性质.")
          (Li "由等价" (Ty $e (&simeq $B $B^)) "以及一个见证三角形"
              (Tri $B $B^ $X $e $i $i^ #:dx 120)
              "交换的同伦构成的类型是可缩的.")))
   ((proof)
    "首先, 我们证明如果 (i) 和 (ii) 成立, 那么 (iii) 成立. 注意, 由于假定了"
    $i^ "是嵌入, 类型" (Hom $i $i^) "是一个命题. 因此只需证明使三角形"
    (Tri $B $B^ $X $h $i $i^)
    "交换的那个唯一的映射" (Ty $h (&-> $B $B^)) "是一个等价. 为此, 注意由"
    (ExRef "13.15") ", 只需证明在纤维上的作用"
    (MB (&-> (Fib $i $x) (Fib $i^ $x)))
    "对每个" (Ty $x $X) "都是等价. 这由" $i^
    "的泛性质得出, 因为我们类似地得到一族以" (Ty $x $X) "为指标的映射"
    (MB (&-> (Fib $i^ $x) (Fib $i $x)) ",")
    "并且由" $i "和" $i^ "是嵌入的假设, 类型" (Fib $i $x) "和" (Fib $i^ $x)
    "都是命题."
    (Br)
    "现在我们证明, 由 (iii) 可以推出: (i) 成立当且仅当 (ii) 成立. 我们假设有一个态射"
    (Ty (tu0 $e $H) (Hom $i $i^)) ", 其中映射" $e "是一个等价. 此外, 考虑一个嵌入"
    (Ty $m (&-> $C $X)) ". 那么 (i) 成立当且仅当 (ii) 成立这一事实由等价"
    (MB (&simeq (@ (&-> (Hom $f $m) (Hom $i $m)))
                (@ (&-> (Hom $f $m) (Hom $i^ $m)))))
    "得出.")
   (H3. "满射" #:id "sec-15.2")
   (P "如果对每个" (Ty $b $B) "都有一个" (Em "未指定的") "元素" (Ty $a $A)
      "被映到" $b ", 就说映射" (Ty $f (&-> $A $B))
      "是满射的. 我们用命题截断来定义这一性质.")
   ((Definition #:id "e-15.2.1")
    "称映射" (Ty $f (&-> $A $B)) "是" (B "满射的") ", 如果存在类型"
    (MB (&:= (app $is-surj $f) (Pi (Ty $b $B) (Trunc (Fib $f $b)))))
    "的一个元素.")
   ((Example #:id "e-15.2.2")
    "任何等价都是满射映射, 因为它的纤维是可缩的. 更一般地, "
    "任何具有截面的映射都是满射的. 这样的映射有时被称为" (B "分裂满态射")
    ". 注意, 具有截面比满射性更强, 因为一般来说我们没有函数"
    (&-> (Trunc (Fib $f $b)) (Fib $f $b)) ".")
   (P "在" (ExRef "14.4") "中, 我们证明了命题截断的依赖泛性质: 一个到命题"
      $B "中的映射" (Ty $f (&-> $A $B)) "满足命题截断的泛性质, 当且仅当对"
      $B "上的每个命题族" $P ", 前复合映射"
      (MB (Ty (PreC $f) (&-> (pare (Pi (Ty $b $B) (app $P $b)))
                             (pare (Pi (Ty $a $A) (app $P (app $f $a)))))))
      "都是一个等价. 在下面的命题中我们证明, 如果去掉" $B "是命题这一条件, 那么"
      $f "满足这个依赖泛性质当且仅当" $f "是满射的.")
   ((Proposition #:id "e-15.2.3")
    "考虑一个映射" (Ty $f (&-> $A $B)) ". 那么以下几条是等价的:"
    (Enum "i"
          (Li "映射" (Ty $f (&-> $A $B)) "是满射的.")
          (Li "映射" (Ty $f (&-> $A $B)) "满足" (B "满射映射的依赖泛性质")
              ": 对" $B "上任意的命题族" $P ", 前复合映射"
              (MB (Ty (PreC $f) (&-> (pare (Pi (Ty $y $B) (app $P $y)))
                                     (pare (Pi (Ty $x $A) (app $P (app $f $x)))))))
              "都是一个等价. 换言之, " $B "的任何包含所有形如" (app $f $x)
              "的元素的子类型都包含" $B "的所有元素.")
          (Li "对任意" (&>= $k (Mn "&minus;2")) ", 以及" $B "上任意由"
              (@ (&+ $k $1)) "-截断的类型构成的族" $P ", 前复合映射"
              (MB (Ty (PreC $f) (&-> (pare (Pi (Ty $y $B) (app $P $y)))
                                     (pare (Pi (Ty $x $A) (app $P (app $f $x)))))))
              "都是一个" $k "-截断映射.")))
   ((proof)
    "为了证明 (i) 蕴涵 (ii), 首先假设" $f "是满射的, 并考虑交换方块"
    (Sq (pare (Pi (Ty $y $B) (app $P $y)))
        (pare (Pi (Ty $x $A) (app $P (app $f $x))))
        (pare (Pi (Ty $y $B) (&-> (Trunc (Fib $f $y)) (app $P $y))))
        (pare (Pi (Ty $y $B) (&-> (Fib $f $y) (app $P $y))))
        (PreC $f)
        (&\|-> $h (Lam $y (_ $const (app $h $y))))
        (&\|-> $h (Lam $x (appl $h (app $f $x) (tu0 $x $refl))))
        (&\|-> $h (&circ (app $h $hole) $eta))
        #:w 680 #:lx 140 #:rx 520 #:ws '(100 120 200 180) #:nh 36
        #:dl 62 #:dr 80 #:up? #t)
    "在这个方块中, 由" (ExRef "13.12") "以及" (Fib $f $y)
    "的命题截断的泛性质, 底部的映射是一个等价. 由" (ExRef "13.15" "(a)")
    ", 右边的映射是一个等价. 此外, 由" (ExRef "13.7") "和" (ExRef "13.12")
    ", 左边的映射是一个等价, 因为由" $f "是满射的假设, 类型"
    (Trunc (Fib $f $y)) "是可缩的. 因此顶部的映射是一个等价, "
    "这就完成了 (i) 蕴涵 (ii) 的证明."
    (Br)
    "(ii) 蕴涵 (iii) 的证明是对" $k "归纳. 基础情形由假设成立. 对于归纳步骤, 由"
    (Ref "e-12.4.7") ", 只需证明对任意" (Ty (&cm $g $h) (Pi (Ty $y $B) (app $P $y)))
    ", " (_ $ap (PreC $f)) "都是" $k "-截断的. 注意我们有一个交换方块"
    (Sq (@ (&= $g $h))
        (@ (&= (&circ $g $f) (&circ $h $f)))
        (Pi (Ty $y $B) (&= (app $g $y) (app $h $y)))
        (Pi (Ty $x $A) (&= (app $g (app $f $x)) (app $h (app $f $x))))
        (_ $ap (PreC $f)) $htpy-eq $htpy-eq (PreC $f)
        #:w 560 #:lx 120 #:rx 430 #:ws '(50 90 130 180) #:nh 36
        #:dl 30 #:dr 30)
    "由函数外延性, 左右两边的竖直映射都是等价, 而由归纳假设, 底部的映射是"
    $k "-截断的. 这蕴涵" (_ $ap (PreC $f)) "是" $k "-截断的."
    (Br)
    "为了证明 (iii) 蕴涵 (i), 注意 (iii) 中的假设蕴涵前复合函数"
    (MB (Ty (PreC $f) (&-> (pare (Pi (Ty $y $B) (Trunc (Fib $f $y))))
                           (pare (Pi (Ty $x $A) (Trunc (Fib $f (app $f $x))))))))
    "是一个等价. 因此只需对每个" (Ty $x $A) "构造类型" (Trunc (Fib $f (app $f $x)))
    "的一个元素. 这很容易, 因为我们有"
    (MB (Ty (appl $eta $x (_ $refl (app $f $x))) (Trunc (Fib $f (app $f $x)))) "."))
   (P "作为推论, 我们得到任何到命题中的满射映射都满足命题截断的泛性质.")
   ((Corollary #:id "e-15.2.4")
    "对任意到命题" $P "中的映射" (Ty $f (&-> $A $P)) ", 以下几条是等价的:"
    (Enum "i"
          (Li "映射" $f "满足" $A "的命题截断的泛性质.")
          (Li "映射" $f "是满射的.")))
   (P "利用" (Ref "e-15.2.3") "中对满射映射的刻画, 我们还可以给出映射的像的一个新的刻画.")
   ((Theorem #:id "e-15.2.5")
    "考虑一个交换三角形"
    (Tri $A $B $X $q $f $m)
    "其中" $m "是一个嵌入. 那么以下几条是等价的:"
    (Enum "i"
          (Li "嵌入" $m "满足" $f "的像包含的泛性质.")
          (Li "映射" $q "是满射的.")))
   ((proof)
    "首先假设" $m "满足" $f "的像包含的泛性质, 并考虑复合函数"
    (MB (: (pare (Sigma (Ty $y $B) (Trunc (Fib $q $y)))) (Arr $pr_1) $B (Arr $m) $X) ".")
    "注意" (&circ $m $pr_1) "是嵌入的复合, 所以它是一个嵌入. 由" $m
    "的泛性质, 存在唯一的映射" $h "使得三角形"
    (Tri $B (Sigma (Ty $y $B) (Trunc (Fib $q $y))) $X $h $m (&circ $m $pr_1)
         #:wb 100 #:dx 150 #:dashed? #t)
    "交换. 现在注意" (&circ $pr_1 $h) "是一个满足"
    (&htpy (&circ $m (@ (&circ $pr_1 $h))) $m)
    "的映射. 恒等函数是另一个满足" (&htpy (&circ $m $id) $m)
    "的映射, 所以由唯一性得到" (&htpy (&circ $pr_1 $h) $id)
    ". 换言之, 映射" $h "是投影映射的一个截面. 因此由" (Ref "e-13.2.3")
    "我们得到一个依赖函数"
    (MB (Pi (Ty $b $B) (Trunc (Fib $q $b))) ",")
    "这表明" $q "是满射的."
    (Br)
    "反过来, 假设" $q "是满射的. 为了证明" $m "满足" $f
    "的像分解的泛性质, 只需对任意嵌入" (Ty $m^ (&-> $B^ $X)) "构造一个映射"
    (MB (&-> (Hom $f $m^) (Hom $m $m^)) ".")
    "为了看出存在这样一个等价, 我们作如下计算"
    (MB (Tab #:attr* '((columnspacing "0.3em 0.3em 2em"))
             "right center left right"
             (list (Hom $m $m^) $simeq (Pi (Ty $b $B) (Fib $m^ (app $m $b))) (Txt "(由练习13.15)"))
             (list "" $simeq (Pi (Ty $a $A) (Fib $m^ (app $m (app $q $a)))) (Txt "(由命题15.2.3)"))
             (list "" $simeq (Pi (Ty $a $A) (Fib $m^ (app $f $a))) (Txt "(由" (&htpy $f (&circ $m $q)) ")"))
             (list "" $simeq (Hom $f $m^) (Txt "(由练习13.15)")))))
   ((Corollary #:id "e-15.2.6")
    "每个映射都可以唯一地分解为一个满射映射后接一个嵌入.")
   ((proof)
    "考虑一个映射" (Ty $f (&-> $A $X)) ", 以及" $f "的两个分解"
    (Tri2 $A $B $X $q $f $i $A $B^ $X $q^ $f $i^)
    "其中" $i "和" $i^ "是嵌入, 而" $q "和" $q^
    "是满射的. {译注: 原文此处及下一句把" $i "和" $i^ "写作" $m "和" $m^
    ", 与图和后文不符, 应为笔误.} 那么由" (Ref "e-15.2.5") ", " $i "和" $i^
    "都满足" $f "的像分解的泛性质. 现在由" (Ref "e-15.1.8")
    "可知, 由其中" $e "是等价的" (Ty (tu0 $e $H) (Hom $i $i^))
    "以及" (Hom $f $i^) "中的一个identification"
    (MB (&= (&circ (tu0 $e $H) (tu0 $q $I)) (tu0 $q^ $I^)))
    "构成的类型是可缩的.")
   (H3. "Cantor的对角线论证" #:id "sec-15.3")
   (P "既然我们已经引入了满射映射, 我们就可以给出Cantor著名的对角线论证了, "
      "他用这个论证证明了存在不同基数的无穷集合. "
      "对角线论证证明了不存在从" $X "到它的幂集" (app $P:script $X)
      "的满射映射. 一个类型" $X "的幂集当然是相对于一个宇宙" $Universe
      "定义的, 它是由" $Universe "中以" $X "为指标的命题族构成的类型.")
   ((Definition #:id "e-15.3.1")
    "考虑一个类型" $X "和一个宇宙" $Universe ". 我们把" $X "的"
    (B $Universe "-幂集") "定义为"
    (MB (&:= (app $PS_U $X) (&-> $X $Prop_U)) "."))
   ((Theorem #:id "e-15.3.2")
    "对任意类型" $X "和任意宇宙" $Universe ", 不存在满射函数"
    (MB (Ty $f (&-> $X (app $PS_U $X))) "."))
   ((proof)
    "考虑一个函数" (Ty $f (&-> $X (@ (&-> $X $Prop_U)))) ", 并假设" $f
    "是满射的. 按照Cantor的对角线论证, 我们定义子集" (Ty $P (&-> $X $Prop_U)) "为"
    (MB (&:= (app $P $x) (&neg (@ (appl $f $x $x)))) ".")
    "我们的目标是导出矛盾, 而" $f "被假定为满射的. 因此只需证明"
    (MB (&-> (TruncB (Sigma (Ty $x $X) (&= (app $f $x) $P))) $emptyT) ".")
    "空类型是一个命题, 所以由命题截断的泛性质, 这等价于证明"
    (MB (&-> (pare (Sigma (Ty $x $X) (&= (app $f $x) $P))) $emptyT) ".")
    "考虑一个元素" (Ty $x $X) "以及一个identification" (&= (app $f $x) $P)
    ". 我们的目标是构造空类型的一个元素, 即导出矛盾. 由identification"
    (&= (app $f $x) $P) "可知"
    (MB (&<-> (appl $f $x $y) (app $P $y)))
    "对所有" (Ty $y $X) "成立. 特别地, 有" (&<-> (appl $f $x $x) (app $P $x))
    ". 然而, 由于" (app $P $x) "被定义为" (&neg (@ (appl $f $x $x)))
    ", 我们得到" (&<-> (appl $f $x $x) (&neg (@ (appl $f $x $x))))
    ". 由" (ExRef "4.3" "(a)") ", 这就给出了所需的矛盾.")
   (H3 "习题")
   ((Ex "15.1")
    "考虑一个交换三角形"
    (Tri $A $B $X $h $f $g)
    "其中" $g "是一个嵌入."
    (Enum "a"
          (Li "证明如果有一个" $X "上的态射"
              (Tri $B $A $X $k $g $f)
              "那么" $g "满足" $f "的像的泛性质.")
          (Li "证明如果" $f "是一个嵌入, 那么" $g "满足" $f "的像的泛性质当且仅当"
              $h "是一个等价. {译注: 原文此处写作" (Q "the universal property of f")
              ", 漏掉了" (Q "the image of") ".}")))
   ((Ex "15.2")
    (Enum "a"
          (Li "证明对任意命题" $P ", 常值映射"
              (MB (Ty (_ $const $star) (&-> $P $unit)))
              "是一个嵌入. 利用这一事实构造一个等价"
              (MB (&simeq (pare (Sigma (Ty $A $Universe) (&emb $A $unit))) $Prop_U) "."))
          (Li "考虑一个到命题" $P "中的映射" (Ty $f (&-> $A $P)) ". 证明以下几条是等价的:"
              (Enum "i"
                    (Li "映射" $f "是" $A "的一个命题截断.")
                    (Li "常值映射" (&-> $P $unit) "满足常值映射" (&-> $A $unit)
                        "的像的泛性质.")))))
   ((Ex "15.3")
    "考虑一个映射" (Ty $f (&-> $A $B)) ". 证明以下几条是等价的:"
    (Enum "i"
          (Li $f "是一个等价.")
          (Li $f "既是满射的, 又是一个嵌入.")))
   ((Ex "15.4")
    "考虑一个交换三角形"
    (Tri $A $B $X $h $f $g)
    "其中" (Ty $H (&htpy $f (&circ $g $h))) "."
    (Enum "a"
          (Li "证明如果" $f "是满射的, 那么" $g "是满射的.")
          (Li "证明如果" $g "和" $h "都是满射的, 那么" $f "是满射的.")
          (Li "作为" (ExRef "12.11") "的逆, 证明如果" $f "和" $h "是" $k
              "-截断的, 那么" $g "也是" $k "-截断的.")))
   ((Ex "15.5")
    "证明" (B "Lawvere不动点定理") ": 对任意两个类型" $A "和" $B
    ", 如果有一个满射映射" (Ty $f (&-> $A (^ $B $A))) ", 那么对任意"
    (Ty $h (&-> $B $B)) ", 都存在一个" (Ty $x $B) "使得" (&= (app $h $x) $x)
    ", 即证明"
    (MB (&-> (pare (Exi (Ty $f (&-> $A (@ (&-> $A $B)))) (app $is-surj $f)))
             (pare (All (Ty $h (&-> $B $B)) (Exi (Ty $b $B) (&= (app $h $b) $b))))) "."))
   ;chapter 16
   (H2. "有限类型" #:id "ch-16")
   (H3. "类型论中的计数" #:id "sec-16.1")
   (P "当有人数一个有限集合" $A "的元素时, 他会逐个地过一遍" $A
      "的元素, 并在每个阶段记下到目前为止已经数过了多少个元素. 这个过程得出集合"
      $A "的元素个数" (&abs $A) ", 而且它还给出一个从有" (&abs $A)
      "个元素的标准有限集合出发的双射. 换言之, 数" $A
      "的元素就是给出一个从某个标准有限集合到集合" $A
      "的等价. 我们把这一点变成一个定义.")
   ((Definition #:id "e-16.1.1")
    "对每个类型" $A ", 我们定义类型"
    (MB (&:= (app $count $A) (Sigma (Ty $k $NN) (@ (FinX $k $A)))) ".")
    (app $count $A) "的元素被称为" $A "的" (B "计数") ". 当我们有"
    (Ty (tu0 $k $e) (app $count $A)) "时, 我们也说" $A (B "有" $k "个元素") ".")
   (P "注意, 类型" (app $count $A) "常常不是一个命题. 例如, 类型"
      (FinX $k (Fin $k)) "的不同的等价诱导出类型" (app $count (Fin $k)) "的不同的元素.")
   ((Example #:id "e-16.1.2")
    "由计数的定义立即得到, 每个标准有限类型都可以以一种典范的方式被计数: 对任意"
    (Ty $k $NN) ", 我们有" (Ty (tu0 $k $id) (app $count (Fin $k)))
    ". 由计数的定义也立即得到, 带有计数的类型在等价下封闭.")
   ((Example #:id "e-16.1.3")
    "假设" $A "带有一个计数" (Ty (tu0 $k $e) (app $count $A)) ". 那么"
    (&= $k $0) "当且仅当" $A "是空的. 事实上, " $e "的逆是一个映射"
    (Ty (Inv $e) (&-> $A $emptyT)) ". 反过来, 如果我们有" (Ty $f (app $is-empty $A))
    ", 那么映射" (Ty $f (&-> $A $emptyT)) "自动是一个等价. 这表明"
    (FinX $k $emptyT) ", 再对" $k "作一个简短的归纳论证就得到" (&= $k $0) ".")
   ((Example #:id "e-16.1.4")
    "一个类型" $A "有一个元素当且仅当它是可缩的. 事实上, 类型" (Fin $1)
    "是可缩的, 所以由可缩类型的3-for-2性质 (" (ExRef "10.2") ") 可知, 存在等价"
    (FinX $1 $A) "当且仅当" $A "是可缩的.")
   ((Example #:id "e-16.1.5")
    "一个命题" $P "带有计数当且仅当它是可判定的. 为了看出这一点, 注意对任意类型"
    $X ", 如果我们有" (Ty (tu0 $k $e) (app $count $X)) ", 那么" $X
    "是可判定的. 这是对" $k "归纳证明的. 在" (&= $k $0) "的情形下, " $X
    "是空的, 因而" $X "是可判定的. 在" $k "是后继的情形下, 双射"
    (Ty $e (FinX $k $X)) "给出元素" (Ty (app $e $star) $X) ". 我们同样得出"
    $X "是可判定的."
    (Br)
    "反过来, 如果" $P "是可判定的, 那么我们可以通过对" (Ty $d (&+ $P (&neg $P)))
    "作情形分析来构造" $P "的一个计数. 如果" $P "成立, 那么它是可缩的, 因而等价于"
    (Fin $1) ". 如果" (&neg $P) "成立, 那么" $P "等价于" (Fin $0) ".")
   ((Remark #:id "e-16.1.6")
    "我们还注意到, 任何带有计数" (Ty $e (FinX $k $A)) "的类型" $A
    "都具有可判定相等. 这由" (Ref "e-8.1.8") "得出, 我们在那里证明了对任意"
    (Ty $k $NN) ", " (Fin $k) "都具有可判定相等.")
   ((Theorem #:id "e-16.1.7")
    "关于计数, 我们有以下断言:"
    (Enum "i"
          (Li "考虑两个类型" $A "和" $B ". 以下几条是等价的:"
              (Enum "a"
                    (Li $A "和" $B "都带有计数.")
                    (Li "余积" (&+ $A $B) "带有计数.")))
          (Li "考虑一个以类型" $A "为指标的类型族" $B ". 考虑以下三个条件:"
              (Enum "a"
                    (Li "类型" $A "带有计数.")
                    (Li "对每个" (Ty $x $A) ", 类型" (app $B $x) "带有计数.")
                    (Li "类型" $SigBx "带有计数."))
              "如果 (a) 成立, 那么 (b) 成立当且仅当 (c) 成立. 此外, 如果 (b) 和 (c) 都成立, 并且"
              $B "带有一个截面" (Ty $f $PiBx) ", 那么 (a) 成立."
              (Br)
              "因此, 如果" $P "是一个带有计数的类型" $A "的子类型, 那么我们有"
              (MB (&<-> (app $count (pare (Sigma (Ty $x $A) (app $P $x))))
                        (Pi (Ty $x $A) (app $is-decidable (app $P $x)))) "."))))
   ((proof)
    "我们先证明 (i) 的正向. 然后我们证明 (ii) 中的两个断言, 最后证明断言 (i) 的反向."
    (Br)
    "对于断言 (i) 的正向, 假设我们有等价" (Ty $e (FinX $k $A)) "和"
    (Ty $f (FinX $l $B)) ". 通过" (ExRef "9.6") "和" (ExRef "9.8")
    ", 等价" $e "和" $f "诱导出一个复合等价"
    (MB (: (&+ $A $B) (Arr $simeq) (&+ (Fin $k) (Fin $l)) (Arr $simeq) (Fin (&+ $k $l))) ",")
    "由此我们得到类型" (app $count (&+ $A $B)) "的一个元素."
    (Br)
    "接下来, 我们证明 (ii) 中第一个断言的正向, 即我们将证明, 如果" $A
    "带有一个等价" (Ty $e (FinX $k $A)) ", 并且" $B "是" $A "上的一个类型族, 带有"
    (MB (Ty $f (Pi (Ty $x $A) (app $count (app $B $x)))) ",")
    "那么全空间" $SigBx "也有一个计数. 证明是对" $k "归纳. 注意在" (&= $k $0)
    "的基础情形中, 类型" $SigBx "是空的, 所以它有一个计数. 对于归纳步骤, 注意"
    Σ "从右边对余积分配. 这给出一个等价"
    (MB (Tab "right center left"
             (list $SigBx $simeq (Sigma (Ty $x (Fin (&+ $k $1))) (app $B (app $e $x))))
             (list "" $simeq (&+ (pare (Sigma (Ty $x (Fin $k)) (app $B (app $e (app $inl $x)))))
                                 (app $B (app $e (app $inr $star)))))))
    "类型" (Sigma (Ty $x (Fin $k)) (app $B (app $e (app $inl $x))))
    "由归纳假设有一个计数, 而类型" (app $B (app $e (app $inr $star)))
    "由假设有一个计数. 因此全空间" $SigBx "有一个计数."
    (Br)
    "现在我们证明 (ii) 中第一个断言的反向. 假设" $A "带有"
    (Ty $e (FinX $k $A)) ", 并且" $SigBx "带有" (Ty $f (FinX $l $SigBx))
    ". 由" (Ref "e-16.1.5") ", 只需证明对于" (Ty $a $A) ", 类型" (app $B $a)
    "是" $SigBx "的一个可判定子类型. 考虑由" (&\|-> $b (tu0 $a $b)) "给出的映射"
    (MB (Ty $i (&-> (app $B $a) $SigBx)) ".")
    "对于" (Ty (tu0 $x $y) $SigBx) ", 我们有等价"
    (MB (Tab "right center left"
             (list (appl (_ $fib $i) $x $y) $simeq
                   (Sigma (Ty $b (app $B $a)) (&= (tu0 $a $b) (tu0 $x $y))))
             (list "" $simeq (Sigma (Ty $b (app $B $a))
                                    (Sigma (Ty $p (&= $a $x)) (&= (appl (_ $trp $B) $p $b) $y))))
             (list "" $simeq (Sigma (Ty $p (&= $a $x)) (app (_ $fib (app (_ $trp $B) $p)) $y)))
             (list "" $simeq (&= $a $x))))
    "这里我们用到了" (app (_ $trp $B) $p) "是一个等价, 因而具有可缩的纤维. 现在注意, 由"
    (Ref "e-16.1.6") ", 类型" (&= $a $x) "是一个可判定命题."
    (Br)
    "接下来, 我们证明 (ii) 中的第二个断言. 假设" $B "是" $A "上的一个族, 带有截面"
    (Ty $b $PiBx) ", 并假设每个" (app $B $x) "都有一个计数, 而且全空间" $SigBx
    "有一个计数. 那么我们有一个由" (&\|-> $a (tu0 $a (app $b $a))) "给出的映射"
    (MB (Ty $g (&-> $A $SigBx)) ".")
    $g "的纤维可以由以下等价计算:"
    (MB (Tab "right center left"
             (list (appl (_ $fib $g) $x $y) $simeq
                   (Sigma (Ty $a $A) (&= (tu0 $a (app $b $a)) (tu0 $x $y))))
             (list "" $simeq (Sigma (Ty $a $A)
                                    (Sigma (Ty $p (&= $a $x)) (&= (appl (_ $trp $B) $p (app $b $a)) $y))))
             (list "" $simeq (&= (appl (_ $trp $B) $p (app $b $x)) $y))))
    "注意, 由" (Ref "e-16.1.6") ", 类型" (&= (appl (_ $trp $B) $p (app $b $x)) $y)
    "是一个可判定命题. 现在由 (ii) 中第一个断言的正向可知" $A "有一个计数."
    (Br)
    "剩下的是证明 (i) 的反向. 注意, (ii) 中第一个断言的正向蕴涵一个类型" $X
    "上的计数诱导出" $X "的任何可判定子类型上的计数. 注意" $A "和" $B
    "都是余积" (&+ $A $B) "的可判定子类型. 因此" (&+ $A $B)
    "的任何计数都诱导出" $A "的计数和" $B "的计数.")
   ((Corollary #:id "e-16.1.8")
    "考虑两个类型" $A "和" $B ". 我们有两个断言:"
    (Enum "i"
          (Li "如果" $A "和" $B "都带有计数, 那么积" (&c* $A $B) "有一个计数.")
          (Li "如果积" (&c* $A $B) "带有计数, 那么我们有两个函数"
              (MB (Lines (&-> $B (app $count $A))
                         (&-> $A (app $count $B)))))))
   ((proof)
    "第一个断言由" (Ref "e-16.1.7") "中的 (ii)(a) 得出, 第二个断言由"
    (Ref "e-16.1.7") "中的 (ii)(b) 得出.")
   (H3. "类型论中的双重计数" #:id "sec-16.2")
   (P "在组合学中, 计数论证常常是通过证明两个有限集合同构来进行的 -- "
      "或者用类型论的语言说, 通过证明两个有限类型等价. 这里的想法当然是, "
      "当我们正确地把一个类型的元素数两遍时, 两次计数必定得出同一个数. "
      "然而, 这是我们在使用它之前必须证明的东西. 换言之, 我们必须证明, 对任意两个自然数"
      $k "和" $l ", 都有"
      (MB (&-> (@ (FinX $k (Fin $l))) (@ (&= $k $l))) ".")
      "我们将把这一断言作为以下一般事实的推论来证明.")
   ((Proposition #:id "e-16.2.1")
    "对任意两个类型" $X "和" $Y ", 都有一个映射"
    (MB (&-> (@ (&simeq (&+ $X $unit) (&+ $Y $unit))) (@ (&simeq $X $Y))) "."))
   ((proof)
    "我们分四步证明这一断言. 我们把" (Ty $inl (&-> $X (&+ $X $unit))) "和"
    (Ty $inl (&-> $Y (&+ $Y $unit))) "都记作" $i ", 并把"
    (Ty (app $inr $star) (&+ $X $unit)) "和" (Ty (app $inr $star) (&+ $Y $unit))
    "都记作" $star "."
    (Enum "i"
          (Li "我们首先证明, 对任意等价" (Ty $e (&simeq (&+ $X $unit) (&+ $Y $unit)))
              "以及任意带有identification" (Ty $p (&= (app $e (app $i $x)) $star))
              "的" (Ty $x $X) ", 都有一个元素"
              (MB (Ty (appl $star-value $e $x $p) $Y))
              "以及一个identification"
              (MB (Ty $alpha (&= (app $i (appl $star-value $e $x $p)) (app $e $star))) ".")
              "为了看出这一点, 注意映射" $e "是单射. 元素" (app $i $x) "和" $star
              "是不同的, 所以元素" (app $e (app $i $x)) "和" (app $e $star)
              "是不同的. 特别地, 我们有" (&!= (app $e $star) $star)
              ". 因此存在一个元素" (Ty $y $Y) "以及一个identification"
              (&= (app $i $y) (app $e $star)) ".")
          (Li "接下来, 对每个等价" (Ty $e (&simeq (&+ $X $unit) (&+ $Y $unit)))
              ", 我们构造一个映射" (Ty $f (&-> $X $Y)) ", 它带有identification"
              (MB (Lines (Ty $beta (Pi (Ty $y $Y) (&-> (@ (&= (app $e (app $i $x)) (app $i $y)))
                                                       (@ (&= (app $f $x) $y)))))
                         (Ty $gamma (Pi (Ty $p (&= (app $e (app $i $x)) $star))
                                        (&= (app $f $x) (appl $star-value $e $x $p))))))
              "为了构造映射" (Ty $f (&-> $X $Y)) ", 我们首先构造一个依赖函数"
              (MB (Ty $f^ (Pi (Ty $x $X) (Pi (Ty $u (&+ $Y $unit))
                                             (@ (&-> (@ (&= (app $e (app $i $x)) $u)) $Y))))) ".")
              "这个函数通过对" $u "模式匹配定义如下:"
              (MB (Tab "right center left"
                       (list (appl $f^ $x (app $i $y) $p) $:= $y)
                       (list (appl $f^ $x $star $p) $:= (appl $star-value $e $x $p))))
              "然后我们定义" (&:= (app $f $x) (appl $f^ $x (app $e (app $i $x)) $refl))
              ". 由" $f^ "的定义可知, 对任意" (Ty $y $Y) "和"
              (Ty $p (&= (app $e (app $i $x)) (app $i $y))) ", 我们有一个identification"
              (MB (Tab "right center left"
                       (list (app $f $x) $jeq (appl $f^ $x (app $e (app $i $x)) $refl))
                       (list "" $= (appl $f^ $x (app $i $y) $p))
                       (list "" $jeq $y)))
              "并且对任意" (Ty $p (&= (app $e (app $i $x)) $star)) ", 我们有一个identification"
              (MB (Tab "right center left"
                       (list (app $f $x) $jeq (appl $f^ $x (app $e (app $i $x)) $refl))
                       (list "" $= (appl $f^ $x $star $p))
                       (list "" $jeq (appl $star-value $e $x $p)))))
          (Li "逆函数" (Ty $g (&-> $Y $X)) "的构造方式与函数" (Ty $f (&-> $X $Y))
              "相同, 只是使用等价" (Ty (Inv $e) (&simeq (&+ $Y $unit) (&+ $X $unit)))
              ". 这个函数带有"
              (MB (Lines (Ty $delta (Pi (Ty $x $X) (&-> (@ (&= (app (Inv $e) (app $i $y)) (app $i $x)))
                                                        (@ (&= (app $g $y) $x)))))
                         (Ty $epsilon (Pi (Ty $p (&= (app (Inv $e) (app $i $y)) $star))
                                          (&= (app $g $y) (appl $star-value (Inv $e) $y $p)))))))
          (Li "剩下的是证明" $f "和" $g "互逆. " $g "是" $f "的收缩的证明与" $g "是" $f
              "的截面的证明类似, 所以我们只证明后者. 换言之, 我们将对任意" (Ty $y $Y)
              "构造一个identification"
              (MB (&= (app $f (app $g $y)) $y) ".")
              "证明是对"
              (&+ (@ (&= (app (Inv $e) (app $i $y)) $star)) (@ (&!= (app (Inv $e) (app $i $y)) $star)))
              "作情形分析. 在" (Ty $p (&= (app (Inv $e) (app $i $y)) $star))
              "的情形下, 我们有identification"
              (MB (Ty (app $epsilon $p) (&= (app $g $y) (appl $star-value (Inv $e) $y $p))) ".")
              "此外, 我们有identification"
              (MB (Ty (app $gamma $q) (&= (app $f (app $g $y)) (appl $star-value $e (app $g $y) $q))) ",")
              "其中" (Ty $q (&= (app $e (app $i (app $g $y))) $star)) "是以下identification的复合"
              (MB (Tab "right center left"
                       (list (app $e (app $i (app $g $y))) $=
                             (app $e (app $i (appl $star-value (Inv $e) $y $p))))
                       (list "" $= (app $e (app (Inv $e) $star)))
                       (list "" $= $star)))
              "利用identification" (app $gamma $q) ", 我们得到"
              (MB (Tab "right center left"
                       (list (app $i (app $f (app $g $y))) $=
                             (app $i (appl $star-value $e (app $g $y) $q)))
                       (list "" $= (app $e $star))
                       (list "" $= (app $e (app (Inv $e) (app $i $y))))
                       (list "" $= (app $i $y))))
              "由于" (Ty $i (&-> $Y (&+ $Y $unit))) "是单射, 可知"
              (&= (app $f (app $g $y)) $y) ".")))
   ((Theorem #:id "e-16.2.2")
    "对任意两个自然数" $k "和" $l ", 都有一个映射"
    (MB (&-> (@ (FinX $k (Fin $l))) (@ (&= $k $l))) "."))
   ((proof)
    "证明是对" $k "和" $l "归纳. 在" $k "和" $l
    "都是零的基础情形中, 断言是显然的. 如果" $k "是零而" $l
    "是后继, 那么我们有" (Ty $0 (Fin $l)) ". 现在任何等价"
    (Ty $e (FinX $k (Fin $l))) "都给出元素"
    (MB (Ty (app (Inv $e) $0) $emptyT) ",")
    "这当然是荒谬的. 类似地, 如果" $k "是后继而" $l "是零, 我们得到"
    (Ty (app $e $0) $emptyT) ", 这同样是荒谬的. 如果" $k "和" $l
    "都是后继, 那么由" (Ref "e-16.2.1") "我们有复合"
    (MB (: (@ (FinX (&+ $k $1) (Fin (&+ $l $1)))) $-->
           (@ (FinX $k (Fin $l))) $--> (@ (&= $k $l)) $-->
           (@ (&= (&+ $k $1) (&+ $l $1)))) "."))
   (H3. "有限类型" #:id "sec-16.3")
   (P "所有有限类型的类型是基础宇宙" $U0 "的一个子类型, 它由所有这样的类型" $X
      "组成: 对某个" (Ty $k $NN) ", 存在一个未指定的等价" (FinX $k $X) ".")
   ((Definition #:id "e-16.3.1")
    "如果一个类型" $X "带有类型"
    (MB (&:= (app $is-finite $X) (TruncB (SigFin $X))))
    "的一个元素, 就说它是" (B "有限的") ". 所有有限类型的类型" $FF "定义为"
    (MB (&:= $FF (Sigma (Ty $X $U0) (app $is-finite $X))) ".")
    "换言之, 有限类型的类型" $FF "是映射" (Ty $Fin (&-> $NN $U0))
    "的像. 我们还把" (B $k "-元素类型") "的类型" (BS $k) "定义为"
    (MB (&:= (BS $k) (Sigma (Ty $X $U0) (Trunc (FinX $k $X)))) "."))
   ((Remark #:id "e-16.3.2")
    "由有限性的定义直接得到, 任何带有计数的类型" $X "都是有限的. 特别地, 任何"
    (Fin $k) "都是有限的. 此外, 还可以得到, 如果" $X "等价于一个有限类型" $Y
    ", 那么" $X "也是有限的. 事实上, 我们可以利用命题截断的函子性, 从一个映射"
    (&-> (pare (SigFin $Y)) (pare (SigFin $X))) "得到一个函数"
    (MB (&-> (TruncB (SigFin $Y)) (TruncB (SigFin $X))) ".")
    "给定一个等价" (Ty $e (&simeq $X $Y)) ", 这样一个映射就由映射族"
    (&\|-> $f (&circ (Inv $e) $f)) "在全空间上诱导出的映射给出."
    (Br)
    "类似地, 可以得到任何有限类型都具有可判定相等, 并且每个有限类型都是一个集合.")
   (P "在下面的命题中, 我们将证明每个有限类型都可以被赋予一个唯一的基数.")
   ((Theorem #:id "e-16.3.3")
    "对任意类型" $X ", 考虑类型" (app $is-finite^ $X) ", 其定义为"
    (MB (&:= (app $is-finite^ $X) (Sigma (Ty $k $NN) (Trunc (FinX $k $X)))) ".")
    "那么类型" (app $is-finite^ $X) "是一个命题, 并且有一个等价"
    (MB (&<-> (app $is-finite $X) (app $is-finite^ $X)) ".")
    "如果" $X "是一个有限类型, 那么使" (Trunc (FinX $k $X))
    "成立的那个唯一的数" $k "就是" $X "的" (B "基数") ". 我们把" $X
    "的基数记作" (&abs $X) ".")
   ((proof)
    "我们先证明类型" (app $is-finite^ $X) "是一个命题这一断言. 换言之, 我们需要证明, "
    "对于任意两个自然数" $k "和" $k^ ", 如果分别有类型" (Trunc (FinX $k $X))
    "和" (Trunc (FinX $k^ $X)) "的元素, 那么" $k "和" $k^ "可以被等同."
    (Br)
    "由于自然数的类型是一个集合, 类型" (&= $k $k^)
    "是一个命题. 因此, 我们可以假设我们有等价" (FinX $k $X) "和" (FinX $k^ $X)
    ". 于是我们有一个等价" (FinX $k (Fin $k^)) ". 现在由" (Ref "e-16.2.2")
    "可知" (&= $k $k^) "."
    (Br)
    "第二个断言是命题" (app $is-finite $X) "和" (app $is-finite^ $X)
    "等价, 我们将通过构造来回的函数来证明这一点. 由于我们已经证明了类型"
    (app $is-finite^ $X) "是一个命题, 我们可以通过命题截断的泛性质, 从由"
    (&\|-> (tu0 $k $e) (tu0 $k (app $eta $e))) "给出的映射"
    (MB (&-> (pare (SigFin $X)) (Sigma (Ty $k $NN) (Trunc (FinX $k $X)))))
    "得到一个映射" (&-> (app $is-finite $X) (app $is-finite^ $X)) "."
    (Br)
    "为了构造一个映射" (&-> (app $is-finite^ $X) (app $is-finite $X))
    ", 只需对每个" (Ty $k^ $NN) "构造一个映射"
    (MB (&-> (Trunc (FinX $k^ $X)) (TruncB (SigFin $X))) ".")
    "同样由命题截断的泛性质, 我们从由" (&\|-> $e (appl $eta $k^ $e))
    "给出的函数"
    (MB (&-> (@ (FinX $k^ $X)) (TruncB (SigFin $X))))
    "得到这个映射.")
   ((Corollary #:id "e-16.3.4")
    "存在一个等价"
    (MB (&simeq $FF (Sigma (Ty $k $NN) (BS $k))) "."))
   ((proof)
    "这个等价可以通过复合以下等价得到"
    (MB (Tab "right center left"
             (list (Sigma (Ty $X $U0) (app $is-finite $X)) $simeq
                   (Sigma (Ty $X $U0) (Sigma (Ty $k $NN) (Trunc (FinX $k $X)))))
             (list "" $simeq (Sigma (Ty $k $NN) (Sigma (Ty $X $U0) (Trunc (FinX $k $X))))))))
   (P "现在我们的目标是推广" (Ref "e-16.1.7") ", 以得到有限类型的一些封闭性质. "
      "在这样做之前, 我们先证明" (B "有限选择原理") ".")
   ((Proposition #:id "e-16.3.5")
    "考虑有限类型" $A "上的一个类型族" $B ". 那么有一个" (B "有限选择") "映射"
    (MB (&-> (pare (Pi (Ty $x $A) (Trunc (app $B $x)))) (TruncB $PiBx))))
   ((proof)
    "注意类型" (TruncB $PiBx) "是一个命题. 因此我们可以假设类型" $A
    "带有一个计数" (Ty $e (FinX $k $A)) ". 借助这个等价, 只需证明对于"
    (Fin $k) "上的每个类型族" $B ", 都有一个映射"
    (MB (&-> (pare (Pi (Ty $x (Fin $k)) (Trunc (app $B $x))))
             (TruncB (Pi (Ty $x (Fin $k)) (app $B $x)))) ".")
    "我们对" $k "归纳. 在基础情形中, " (Fin $k) "是空的, 因此类型"
    (Pi (Ty $x (Fin $k)) (app $B $x)) "是可缩的. 因此所断言的函数存在."
    (Br)
    "对于归纳步骤, 注意由余积的依赖泛性质 (" (ExRef "13.8") "), 我们有等价"
    (MB (Lines
         (&simeq (pare (Pi (Ty $x (Fin (&+ $k $1))) (Trunc (app $B $x))))
                 (&c* (pare (Pi (Ty $x (Fin $k)) (Trunc (app $B (app $i $x)))))
                      (Trunc (app $B $star))))
         (&simeq (TruncB (Pi (Ty $x (Fin (&+ $k $1))) (app $B $x)))
                 (TruncB (&c* (pare (Pi (Ty $x (Fin $k)) (app $B (app $i $x))))
                              (app $B $star))))))
    "{译注: 原文第二行左边写作" (TruncB (Pi (Ty $x (Fin $k)) (app $B $x)))
    ", 应为笔误.} 回忆在" (ExRef "14.3") "中证明过, 对任意两个类型" $X "和" $Y
    ", 有" (&simeq (Trunc (&c* $X $Y)) (&c* (Trunc $X) (Trunc $Y)))
    ". 这一事实与归纳假设一起完成了证明.")
   ((Theorem #:id "e-16.3.6")
    (Enum "i"
          (Li "对任意两个类型" $X "和" $Y ", 以下几条是等价的:"
              (Enum "a"
                    (Li $X "和" $Y "都是有限的.")
                    (Li "余积" (&+ $X $Y) "是有限的.")))
          (Li "对任意两个类型" $X "和" $Y ", 我们有两个断言:"
              (Enum "a"
                    (Li "如果" $X "和" $Y "都是有限的, 那么笛卡尔积" (&c* $X $Y) "是有限的.")
                    (Li "如果类型" (&c* $X $Y) "是有限的, 那么我们有两个函数"
                        (MB (Lines (&-> $Y (app $is-finite $X))
                                   (&-> $X (app $is-finite $Y)))))))
          (Li "考虑" $A "上的一个类型族" $B ", 并考虑以下三个条件:"
              (Enum "a"
                    (Li "类型" $A "是有限的.")
                    (Li "对每个" (Ty $x $A) ", 类型" (app $B $x) "是有限的.")
                    (Li "类型" $SigBx "是有限的."))
              "如果 (a) 成立, 那么 (b) 等价于 (c). 此外, 如果 (b) 和 (c) 成立, 那么 (a) 成立当且仅当"
              $A "是一个集合并且类型" (Sigma (Ty $x $A) (&neg (app $B $x)))
              "是有限的. 再者, 如果 (b) 和 (c) 成立并且" $B "有一个截面, 那么 (a) 成立.")))
   ((proof)
    "为了证明断言 (i), 首先假设" $X "和" $Y "都是有限的. 由于类型"
    (app $is-finite (&+ $X $Y)) "是一个命题, 我们可以假设" $X "和" $Y
    "带有计数. 由" (Ref "e-16.1.7") "可知" (&+ $X $Y)
    "有一个计数, 所以它是有限的. 反过来, 假设类型" (&+ $X $Y) "是有限的. 由于类型"
    (app $is-finite $X) "和" (app $is-finite $Y) "都是命题, 我们可以假设余积"
    (&+ $X $Y) "带有一个计数. 同样由" (Ref "e-16.1.7") "可知类型" $X "和" $Y
    "有计数, 所以它们是有限的."
    (Br)
    "断言 (ii) 的证明与断言 (i) 的证明类似, 因此我们省略它."
    (Br)
    "剩下的是证明断言 (iii). 首先, 假设类型" $A "是有限的, 并且每个" (app $B $x)
    "都是有限的. 由" (Ref "e-16.3.5") ", 我们有一个映射"
    (MB (&-> (pare (Pi (Ty $x $A) (app $is-finite (app $B $x))))
             (TruncB (Pi (Ty $x $A) (app $count (app $B $x))))) ".")
    "由于我们的目标是构造一个命题的元素, 因此我们可以假设每个" (app $B $x)
    "都带有一个计数. 我们也可以假设" $A "带有一个计数. 由" (Ref "e-16.1.7")
    "可知类型" $SigBx "有一个计数, 所以它是有限的."
    (Br)
    "接下来, 假设" $A "是有限的并且类型" $SigBx "是有限的, 并设" (Ty $a $A)
    ". 类型" (app $is-finite (app $B $a)) "是一个命题, 所以我们可以假设类型" $A
    "和" $SigBx "带有计数. 由" (Ref "e-16.1.7") "可知" (app $B $a)
    "有一个计数, 所以它是有限的."
    (Br)
    "最后一个断言有两部分. 首先, 假设每个" (app $B $x) "都是有限的, 类型" $SigBx
    "是有限的, 并且类型族" $B "有一个截面" (Ty $f $PiBx) ". 那么由"
    (&\|-> $x (tu0 $x (app $f $x))) "给出的映射"
    (MB (&-> $A $SigBx))
    "是一个可判定嵌入, 因为这个映射在" (tu0 $x $y) "处的纤维等价于" (app $B $x)
    "中的相等类型" (&= (app $f $x) $y) ", 而后者是一个可判定命题. 由 (a) 和 (b) 合起来蕴涵 (c) 这一事实可知"
    $A "是有限的."
    (Br)
    "对于最后一个断言的剩余部分, 假设" $A "是一个集合. 注意, 每个" (app $B $x)
    "都是有限的这一假设蕴涵每个" (app $B $x) "要么是有居留元的, 要么是空的. 由此可知我们有一个等价"
    (MB (&simeq $A (&+ (pare (Sigma (Ty $x $A) (Trunc (app $B $x))))
                       (pare (Sigma (Ty $x $A) (&neg (app $B $x)))))) ".")
    "我们假设类型" (Sigma (Ty $x $A) (&neg (app $B $x))) "是有限的. 因此, 为了证明"
    $A "是有限的, 只需证明类型" (Sigma (Ty $x $A) (Trunc (app $B $x)))
    "是有限的. 不失一般性, 我们假设每个" (app $B $x)
    "都是有居留元的. 为了完成证明, 只需利用假设"
    (Pi (Ty $x $A) (Trunc (app $B $x))) "证明有类型"
    (MB (TruncB $PiBx))
    "的一个元素. 为了构造这样一个元素, 我们可以假设有一个计数"
    (Ty $e (FinX $k $SigBx)) ". 我们断言有一个函数"
    (MB (&-> (Trunc (app $B $a)) (app $B $a)) ",")
    "即对每个" (Ty $a $A) ", 类型" (app $B $a) "满足" (Ref "e-14.4.2")
    "中的全局选择原理. 回忆" (Ref "e-14.4.1") "中说过, " (Fin $k)
    "的可判定子类型满足全局选择. 因此" $SigBx
    "的可判定子类型也满足全局选择. 于是, 只需证明" (app $B $x) "是" $SigBx
    "的一个可判定子类型."
    (Br)
    "由" (ExRef "12.13") ", " $A "是集合这一假设蕴涵对每个" (Ty $a $A)
    ", 纤维包含" (Ty $i_a (&-> (app $B $a) $SigBx))
    "都是一个嵌入. 此外, 我们注意到有如下计算" $i_a "在" (tu0 $x $y)
    "处的纤维的等价:"
    (MB (&simeq (pare (Sigma (Ty $z (app $B $a)) (&= (tu0 $a $z) (tu0 $x $y))))
                (@ (&= $a $x))) ".")
    "左边的类型是可判定的, 所以类型" $A "具有可判定相等. 我们得出结论: 每个"
    (app $B $a) "都是" $SigBx "的一个可判定子类型.")
   (H3 "习题")
   ((Ex "16.1")
    (Enum "a"
          (Li "构造一个等价" (FinX (^ $n $m) (@ (&-> (Fin $m) (Fin $n))))
              ". 由此得出, 如果" $A "和" $B "是有限类型, 那么" (&-> $A $B) "是有限的.")
          (Li "构造一个等价" (FinX (&fact $n) (@ (FinX $n (Fin $n))))
              ". 由此得出, 如果" $A "是有限的, 那么" (&simeq $A $A) "是有限的.")))
   ((Ex "16.2")
    "假设" $A "是" $B "的一个收缩核. 证明"
    (&-> (app $count $B) (app $count $A)) ". 由此得出"
    (&-> (app $is-finite $B) (app $is-finite $A)) ".")
   ((Ex "16.3")
    (Enum "a"
          (Li "考虑一族以有限类型" $I "为指标的可判定类型" $A_i ". 证明依赖积"
              (MB (Pi (Ty $i $I) $A_i))
              "是可判定的.")
          (Li "证明对有限类型之间的任意映射" (Ty $f (&-> $I $J)) ", "
              (app $is-emb $f) "是可判定的.")
          (Li "证明对有限类型之间的任意映射" (Ty $f (&-> $I $J)) ", "
              (app $is-surj $f) "是可判定的.")
          (Li "证明对有限类型之间的任意映射" (Ty $f (&-> $I $J)) ", "
              (app $is-equiv $f) "是可判定的.")))
   ((Ex "16.4")
    "考虑一个满射映射" (Ty $f (&-> $A $B)) ", 并假设" $A
    "是有限的. 证明以下几条是等价的:"
    (Enum "i"
          (Li "类型" $B "具有可判定相等.")
          (Li "类型" $B "是有限的.")))
   ((Ex "16.5")
    "考虑" $A "上的一个类型族" $B "."
    (Enum "a"
          (Li "证明如果" $A "是有限的并且每个" (app $B $x) "都是有限的, 那么类型"
              (MB $PiBx)
              "是有限的.")
          (Li "证明如果" $A "是有限的并且" $PiBx "是有限的, 那么我们有"
              (MB (&-> (pare (Pi (Ty $x $A) (Trunc (app $B $x))))
                       (pare (Pi (Ty $x $A) (app $is-finite (app $B $x))))) "."))
          (Li "证明如果" $PiBx "是有限的并且每个" (app $B $x) "都是有限的, 那么" $A
              "是有限的当且仅当以下三个条件成立:"
              (Enum "i"
                    (Li $A "具有可判定相等.")
                    (Li "类型"
                        (MB (Sigma (Ty $x $A) (&<= (&abs (app $B $x)) $1)))
                        "是有限的.")
                    (Li "类型"
                        (MB (Pi (Ty $x $A) (&-> (@ (&<= $2 (&abs (app $B $x)))) (app $B $x))))
                        "是有限的.")))))
   ((Ex "16.6")
    "考虑两个有限类型" $X "和" $Y ", 它们分别有" $m "个和" $n
    "个元素, 并设" (Ty $f (&-> $X $Y)) "是一个映射."
    (Enum "a"
          (Li "证明"
              (MB (&-> (app $is-inj $f) (@ (&<= $m $n))) "."))
          (Li "证明" (B "鸽巢原理") ", 即证明"
              (MB (&-> (@ (&> $m $n))
                       (Exi (Ty (&cm $x $x^) $X)
                            (&c* (@ (&!= $x $x^)) (@ (&= (app $f $x) (app $f $x^)))))) ".")
              "{译注: 原文此处的前提写作" (&> $n $m) ", 与 (a) 不符, 应为笔误.}")
          (Li "证明对任意" (Ty $k $NN) ", 都不存在嵌入" (&emb $NN (Fin $k)) ".")))
   ((Ex "16.7")
    "考虑一个有限类型" $X "."
    (Enum "a"
          (Li "证明任意嵌入" (Ty $f (&-> $X $X)) "都是一个等价. 每个嵌入"
              (&emb $X $X) "都是等价的那些集合" $X "也被称为"
              (B "Dedekind有限的") ".")
          (Li "证明任意满射映射" (Ty $f (&-> $X $X)) "都是一个等价.")))
   ((Ex "16.8")
    "考虑两个任意的类型" $A "和" $B ". 对任意2-元素类型" $X ", 构造一个等价"
    (MB (&simeq (^ (@ (&+ $A $B)) $X)
                (&+ (^ $A $X) (&c* $X (@ (&c* $A $B))) (^ $B $X))) "."))
   ((Ex "16.9")
    (Enum "a"
          (Li "考虑一个集合" $A "和一个任意的类型" $B ". 证明任意嵌入" (&emb $A $B)
              "都唯一地穿过由" (&\|-> $e (app $e $star)) "给出的嵌入"
              (&emb (@ (&emb $unit $B)) $B) "分解.")
          (Li "如果对所有" (Ty $b $B) ", 类型" (Fib $f $b) "都是可判定的, 就说映射"
              (Ty $f (&-> $A $B)) "是" (B "可判定的") ". 我们把从" $A "到" $B
              "的可判定嵌入的类型记作" (&embd $A $B) ". 证明对任意具有可判定相等的类型"
              $A "和任意的类型" $B ", 任意可判定嵌入" (&embd $A $B) "都唯一地穿过嵌入"
              (&emb (@ (&embd $unit $B)) $B) "分解.")
          (Li "(Escardó) 对任意两个类型" $A "和" $B ", 构造一个等价"
              (MB (&simeq (@ (&simeq (@ (&+ $A $unit)) (@ (&+ $B $unit))))
                          (&c* (@ (&embd $unit (@ (&+ $B $unit)))) (@ (&simeq $A $B)))) "."))))
   ((Ex "16.10")
    (Enum "a"
          (Li "对任意两个类型" $A "和" $B ", 构造一个等价"
              (MB (&simeq (@ (&embd (@ (&+ $A $unit)) (@ (&+ $B $unit))))
                          (&c* (@ (&embd $unit (@ (&+ $B $unit)))) (@ (&embd $A $B)))) "."))
          (Li "构造一个等价" (FinX (Fall $n $m) (@ (&emb (Fin $m) (Fin $n))))
              ", 其中" (Fall $n $m) "是" $n "的" (B "第" $m "个下降阶乘")
              ", 它递归地定义为"
              (MB (Tab #:attr* '((columnspacing "0.3em 0.3em 3em 0.3em 0.3em"))
                       "right center left right center left"
                       (list (Fall $0 $0) $:= $1 (Fall $0 (&+ $m $1)) $:= $0)
                       (list (Fall (&+ $n $1) $0) $:= $1
                             (Fall (&+ $n $1) (&+ $m $1)) $:= (&i* (@ (&+ $n $1)) (Fall $n $m)))))
              "由此得出, 如果" $A "和" $B "是有限的, 基数分别为" $m "和" $n
              ", 那么类型" (&emb $A $B) "是有限的, 基数为" (Fall $n $m) ".")))
   ((Ex "16.11")
    (Enum "a"
          (Li "考虑一个任意的类型" $A "和一个具有可判定相等的类型" $B ". 构造一个等价"
              (MB (&simeq (@ (&surj (@ (&+ $A $unit)) (@ (&+ $B $unit))))
                          (&+ (&c* (@ (&+ $B $unit)) (@ (&surj $A $B)))
                              (@ (&surj $A (&+ $B $unit))))) "."))
          (Li "构造一个等价" (FinX (appl $Ssf $m $n) (@ (&surj (Fin $m) (Fin $n))))
              ", 其中" (appl $Ssf $m $n) "递归地定义为"
              (MB (Tab "right center left"
                       (list (appl $Ssf $0 $0) $:= $1)
                       (list (appl $Ssf $0 (&+ $n $1)) $:= $0)
                       (list (appl $Ssf (&+ $m $1) $0) $:= $0)
                       (list (appl $Ssf (&+ $m $1) (&+ $n $1)) $:=
                             (&+ (&i* (@ (&+ $n $1)) (appl $Ssf $m $n))
                                 (appl $Ssf $m (&+ $n $1))))))
              "由此得出, 如果" $A "和" $B "是有限的, 基数分别为" $m "和" $n
              ", 那么类型" (&surj $A $B) "是有限的, 基数为" (appl $Ssf $m $n)
              ". 注: 数" (appl $Ssf $m $n) "等于" (&i* (&fact $n) (Stir $m $n))
              ", 其中" (Stir $m $n) "是" (tu0 $m $n) "处的"
              (B "第二类Stirling数") ".")))
   ))
