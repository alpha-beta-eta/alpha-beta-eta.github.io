#lang racket
(provide cats_for_pl_p2)
(require "cats_for_pl_defs.rkt")
;local notation
(define $Void (Pid "Void"))
(define $absurd (Pid "absurd"))
(define $app (Sf "app"))
(define $Span (Sf "Span"))
(define $Formula (Sf "Formula"))
(define $Mods (Sf "Mods"))
(define $interior (Sf "int"))
(define $gcd (Sf "gcd"))
(define $pre:id (Mi "&pre;"))
(define $12 (Mn "12"))
(define $16 (Mn "16"))
(define $X^ (&prime $X))
(define $X^^ (&Prime $X))
(define $T^ (&prime $T))
(define $f^^ (&Prime $f))
(define $g^^ (&Prime $g))
(define $alpha^ (&prime $alpha))
(define $TB (setE $top $bottom))
(define $O:R (app $O:script $RR))
(define $NN:pre (tu0 $NN $pre:id))
(define $-inf (: (Mo "&minus;" #:attr* '((form "prefix") (lspace "0") (rspace "0"))) $inf))
(define $A*B (&c* $A $B))
(define $B*A (&c* $B $A))
(define $DA (deno $A))
(define $DB (deno $B))
(define $DM (deno $M))
(define $DN (deno $N))
(define $DG (deno Γ))
(define $DA*B (deno $A*B))
(define $DB^DA (^ $DB $DA))
(define $B^A (^ $B $A))
(define $V^U (^ $V $U))
(define $fst- (deno (Fst $dummy)))
(define $snd- (deno (Snd $dummy)))
(define $lam:M (: $lambda $DM))
(define $lam:f (: $lambda $f))
(define $lam:f_1 (: $lambda $f_1))
(define $not:a-or-b (&disj (&neg $alpha) $beta))
(define (SpanC A B) (appl (_ $Span $CCCC) A B))
(define (&!sube a b) (: a (Mo "&nsube;") b))
(define (@setminus a b) (@ (&setminus a b)))
(define $R-U:V (&union (@setminus $RR $U) $V))
(define $0-inf (: $lb0 (&cm $0 $inf) $rp0))
(define $3k (: $3 $i* $k))
(define (Interior x) (app $interior x))
(define (Gcd a b) (appl $gcd a b))
(define (UniqueH a b)
  (@ (Mtext "使得&nbsp;") a (Mtext "&nbsp;且&nbsp;") b (Mtext "&nbsp;的唯一的&nbsp;") $h))
;several equations sharing one display, each with its own number
(define (MBN* n* body)
  (define (labels id?)
    (apply Tab "right"
           (map (lambda (n)
                  (list (if id?
                            (Mtext #:attr* `((id ,(string-append "eq-" n))) (format "(~a)" n))
                            (Mtext (format "(~a)" n)))))
                n*)))
  (MB (Mtable #:attr* '((columnalign "left center right") (displaystyle "true") (width "100%"))
              (Mtr (Mtd (Mphantom (labels #f))) (Mtd body) (Mtd (labels #t))))))
;a numbered diagram; the number is put to the right of the picture
(define (CDN n w h node-alist . edge*)
  (Div #:attr* `((id ,(string-append "eq-" n)))
       (apply CD (+ w 90) h
              (cons (cons 'number (N (+ w 65) (/ h 2) (format "(~a)" n) #:w 40)) node-alist)
              edge*)))
;the two outer arrows of a product cone seen from above
(define (ArcL from to label #:bend [bend 34] #:d [d 14])
  (E from to label #:bend bend #:side 1 #:d d))
(define (ArcR from to label #:bend [bend 34] #:d [d 14])
  (E from to label #:bend (- bend) #:side -1 #:d d))
(define (:shape tag attr* fill stroke)
  `(,tag (,@(map (lambda (a) (list (car a) (n2s (cadr a)))) attr*)
          (fill ,fill) (stroke ,stroke) (stroke-width "1.3"))))
(define (venn-ellipse x y rx ry fill)
  (:shape 'ellipse `((cx ,x) (cy ,y) (rx ,rx) (ry ,ry)) fill "#3b6a8f"))
(define venn1
  (diagram
   260 260
   (:shape 'rect '((x 10) (y 10) (width 240) (height 240)) "none" "#3b6a8f")
   (:shape 'ellipse '((cx 190) (cy 147) (rx 56) (ry 17)) "#b5d5a4" "#3e7a37")
   (venn-ellipse 99 130 60 84 "none")
   (venn-ellipse 175 133 60 84 "none")
   (:math 227 25 $Omega) (:math 89 64 $alpha) (:math 178 66 $beta) (:math 192 147 $gamma)))
(define venn2
  (diagram
   260 260
   (:shape 'rect '((x 10) (y 10) (width 240) (height 240)) "#5b9b37" "#3b6a8f")
   (venn-ellipse 99 130 60 84 "white")
   ;the intersection of the two ellipses
   (let ((clip '(clipPath ((id "p2-venn-clip"))
                          (ellipse ((cx "99") (cy "130") (rx "60") (ry "84"))))))
     (G clip
        `(ellipse ((cx "175") (cy "133") (rx "60") (ry "84") (fill "#85b76c")
                   (clip-path "url(#p2-venn-clip)")))))
   (venn-ellipse 99 130 60 84 "none")
   (venn-ellipse 175 133 60 84 "none")
   (:math 227 25 $Omega) (:math 89 64 $alpha) (:math 178 66 $beta)))
(define divisibility-hasse
  (let ((num (lambda (k) (Mn (number->string k)))))
    (apply
     CD 320 270
     (append
      (list (cons 't (N 160 18 (num 0) #:w 14 #:h 18)) (cons 'b (N 160 252 (num 1) #:w 14 #:h 18)))
      (for*/list (((row j) (in-indexed '((8 12 20 30 u3) (4 6 10 15 u2) (2 3 5 7 u1))))
                  ((k i) (in-indexed row)))
        (cons k (N (+ 40 (* 60 i)) (+ 78 (* 60 j)) (if (number? k) (num k) $..c) #:w 20 #:h 18))))
     (append
      (map (lambda (e) (E (car e) (cadr e) #:head? #f))
           '((8 4) (12 4) (12 6) (20 4) (20 10) (30 6) (30 10) (30 15)
             (4 2) (6 2) (6 3) (10 2) (10 5) (15 3) (15 5)
             (2 b) (3 b) (5 b) (7 b) (u1 b)))
      (map (lambda (e) (E (car e) (cadr e) #:head? #f #:dashed? #t))
           '((t 8) (t 12) (t 20) (t 30) (t u3)
             (u3 4) (u3 6) (u3 10) (u3 15) (u3 u2)
             (u2 2) (u2 3) (u2 5) (u2 7) (u2 u1)))))))
(define cats_for_pl_p2
  (list
   (H2. #:id "ch-3" "泛构造I: 积")
   (P "我们一直在暗示, 知道范畴中含有某些特殊的对象是很有用的. "
      "例如, 如果我们想要给出一个范畴, 使我们能够验证编程语言的等式, "
      "那么这个范畴就需要能够表示程序可能拥有的许多特性: 积, 和, 函数, 等等. "
      "这里我们将引入" (B "泛构造") "这一基本想法, 它刻画了范畴何时包含这些特殊的对象.")
   (H3. #:id "sec-3.1" "终对象和单位类型")
   (P "回忆一下, 在为编程语言设计范畴语义时, 我们将类型和定型上下文与范畴中的对象联系起来, "
      "将项与态射联系起来. 具体来说, 如果我们有一个良类型的项" (G!- (&: $e $A))
      ", 那么它的解释" (deno (G!- (&: $e $A))) "是一个态射" (Func $DG (deno $e) $DA)
      ". 之前, 我们展示了如何用" $FinSet "来给出" $Calc
      "程序的解释, 方法是将像单位类型" $Unit "这样的类型与特殊的集合联系起来, 例如只包含单独一个元素的集合"
      (setE $star) ". 但是, 如果我们想要知道" $FinSet "以外的范畴能否给出" $Unit "的一个合理的解释呢?")
   (P "为了继续下去, 让我们在范畴" $CCCC "中选取一个特定的对象" (deno $Unit)
      ", 并探索它需要具有什么性质才能是" (Q "像" $Unit "一样") "的:"
      (Ul (Li (B "事实1, 引入规则") ": 在任何定型上下文中都必须能够产生一个类型为" $Unit
              "的值. 这告诉我们, 对于任意的上下文" Γ ", 必定存在一个" $CCCC "-态射"
              (&-> $DG (deno $Unit)) ". 例如, 必有"
              (Func $DG (deno $unit) (deno $Unit)) ".")
          (Li (B "事实2, 等式定律") ": 既然" $Calc "没有副作用, 那么如果"
              (G!- (&: $e $Unit)) ", 则它与项" $unit "不可区分. 这称为" (B "eta相等")
              ", 我们将其记作" (&equiv $e $unit) ". "
              (Note "符号" (Q $equiv) "的意思是" (Q "在等式理论下等于") ".")
              "eta相等是一条等式定律, 它刻画了一个" $Unit "项必须如何表现. 现在有一个洞见: "
              (Em "这些等式定律被翻译为态射的相等") ". 对于任意的态射"
              (Func $DG (deno $e) (deno $Unit)) ", 必定有" (&= (deno $e) (deno $unit))
              ". 换言之, 态射" (Func $DG (deno $unit) (deno $Unit)) "必须是唯一的. "
              (TNote "原文此处的陪域写作" $Unit ", 漏掉了语义括号."))))
   (P "这两条性质可以打包成一个漂亮简洁的定义:")
   ((Def "5" "终对象")
    "令" $T "是范畴" $CCCC "中的一个对象. " $CCCC "中的对象" $T "被称为一个终对象, 如果"
    (Ul (Li "对于" $CCCC "中的每个对象" Γ ", 存在一个态射" (Func Γ $unit $T) ";")
        (Li "对于每个态射" (Func Γ $f $T) ", 都有" (&= $f $unit) ".")))
   (P "让我们停下来谈一谈终对象" $T "的三种范畴论解释:"
      (Ul (Li "从图的角度看, 一个对象是终对象, 如果 (1) 从每个其他对象都有一个箭头指向它, 并且 (2) 它"
              (Q "使所有平行的箭头变瘦") ", 意思是说, 如果对于任意的态射"
              (&cm (Func $X $f $T) (Func $X $g $T)) "我们有像下面这样的情形:"
              (CD 120 110
                  `((t . ,(N 60 18 $T #:w 20)) (x . ,(N 60 92 $X #:w 20)))
                  (E 'x 't $f #:shift -8 #:bend -16 #:side -1)
                  (E 'x 't $g #:shift 8 #:bend 16 #:side 1))
              "那么我们就知道" (&= $f $g) ". 换言之, 对于每个" Γ "都存在唯一的态射" (&-> Γ $T) ":"
              (CD 160 40
                  `((a . ,(N 25 26 $A #:w 20)) (t . ,(N 135 26 $T #:w 20)))
                  (E 'a 't $!in:exists)))
          (Li "序论的视角是, 终对象是范畴中的" (Q "最大对象") ".")
          (Li "代数的视角是说, 对于每个对象" Γ ", 等式" (&= $f $f) "对于未知量"
              (Func Γ $f $T) "有唯一解.")))
   (P "如果范畴中有一个对象是终对象, 我们就说该范畴" (B "具有终对象")
      ". 这是我们的第一个" (B "泛构造") "的例子, 泛构造是范畴中由映入它们的态射所刻画的特殊对象. "
      "我们将会看到如何用泛构造来给出我们迄今为止见过的所有类型形成子的解释. "
      "但是, 我们已经可以看到它们的用处: 一个特定的范畴是否容许某些泛构造, "
      "会立即告诉我们该范畴是否适合建模某些语言性质.")
   (H4. #:id "sec-3.1.1" $FinSet "具有终对象, 同构")
   (P "我们在之前的讲座中看到, 可以使用单元素集" (setE $star) "来给出" $Unit "在" $FinSet
      "中的解释. 我们可以轻易地证明" (setE $star) "是一个终对象:")
   ((Env "定理" "3.1.1")
    "单元素集" (setE $star) "是" $FinSet "中的终对象.")
   (Proof
    (Ul (Li "存在性: 映射" (&\|-> (Mi "_") $star) "具有所要求的类型. "
            (TNote "原文此处写作" (&\|-> (Mi "_") (setE $star)) ", 应为笔误."))
        (Li "唯一性: 设我们有两个态射" (Func $A $f (setE $star)) "和" (Func $A $g (setE $star))
            ". 那么根据函数外延性, 我们立即得到作为集合函数" (&= $f $g)
            ", 因而它们作为" $FinSet "的态射也相等.")))
   (P "现在你可以观察以上的证明, 并看出它对于单元素集的" (Em "任意")
      "选择都立即成立: 这意味着" $FinSet "具有" (Em "许多终对象") "吗? 是, 也不是. "
      (Em "是") ", 其意义在于终对象的确有许多合法的选择; 但又" (Em "不是")
      ", 其意义在于选择本身其实并不 (" (Em "也不应该") "!) 重要. 我们用同构的概念来捕获这一点:")
   ((Def "6" "对象的同构")
    "范畴" $CCCC "中的两个对象" $A "和" $B "是同构的, 如果存在态射" (Func $A $f $B) "和"
    (Func $B $g $A) "满足 (1) " (&= (&compose $g $f) (Id $A)) "和 (2) "
    (&= (&compose $f $g) (Id $B)) ".")
   (P "我们可以立即看出" $FinSet "中任意两个单元素集都是同构的: 这个证明是直接的. "
      "或许令人惊讶的是, 这个事实对于所有的终对象都成立:")
   ((Env "定理" "3.1.2")
    "终对象在同构的意义下唯一.")
   (Proof
    "令" $X "和" $Y "是某个范畴" $CCCC "中的终对象. 那么它们之间存在一对唯一的态射:"
    (CD 180 100
        `((x . ,(N 25 50 $X #:w 20)) (y . ,(N 155 50 $Y #:w 20)))
        (E 'x 'y (: $! $f) #:shift -6 #:bend -20 #:side -1)
        (E 'y 'x (: $! $g) #:shift -6 #:bend -20 #:side -1))
    "由于" $X "和" $Y "是终对象, 它们也必定具有唯一的恒等态射" (Id $X) "和" (Id $Y)
    ". 于是根据恒等态射的唯一性, 我们有" (&= (&compose $g $f) (Id $X)) "和"
    (&= (&compose $f $g) (Id $Y)) ".")
   (P "这提供了一些证据, 说明终对象的选择并不重要. 但我们完事了吗? 设我们有两个终对象" $T "和" $T^
      ". 根据上面的论证, 我们知道这两个对象是同构的. 但是现在又出现了另一个潜在的选择: 要是" $T "和" $T^
      "之间有多个不同的" (Em "同构") "呢? 那么使用" $T "而不是" $T^
      "的选择, 可能会隐含地附带着对于特定同构的选择.")
   (P "幸运的是, 终对象满足一条更强的性质, 它保证了一个人对终对象的选择真正无关紧要.")
   ((Env "命题" "3.1.3")
    "终对象在" (Em "唯一") "同构的意义下唯一. 也就是说, 如果" $T "和" $T^
    "都是终对象, 那么" $T "和" $T^ "之间恰有一个同构"
    (tu0 (func $f $T $T^) (func $g $T^ $T)) ".")
   (Proof
    "在" (ERef "定理" "3.1.2") "的证明中构造的" $f "和" $g "分别是仅有的可能的态射"
    (&-> $T $T^) "和" (&-> $T^ $T) ". 因此, 它们一起构成了" $T "和" $T^ "之间仅有的同构.")
   (P "以后, 当我们有了相应的语言时, 我们将会证明所有的泛构造都像这样在唯一同构的意义下唯一, "
      "从而无需做出非典范的选择.")
   (H3. #:id "sec-3.2" "积")
   (P "接下来我们想要解释积类型" $A*B ". 和之前的单位类型一样, 积的定型规则迫使某些态射存在, "
      "而积的等式理论迫使某些态射相等. 描述如何创建新的积的引入规则是:"
      (MB (Rule "T-Pair" (G!- (&: $M $A)) (G!- (&: $N $B)) (G!- (&: (Cons $M $N) $A*B))))
      "将积拆开的消去规则是:"
      (MB (Rules (Rule "T-Fst" (G!- (&: $M $A*B)) (G!- (&: (Fst $M) $A)))
                 (Rule "T-Snd" (G!- (&: $M $A*B)) (G!- (&: (Snd $M) $B))))))
   (P "这些规则蕴涵了若干态射的存在, 它们刻画了一个特殊的对象" $DA*B "是积意味着什么. 从规则中直接读出:"
      (Ul (Li "规则" (RLabel "T-Pair") "是说, 如果有两个态射" (Func $DG $DM $DA) "和"
              (Func $DG $DN $DB) ", 那么就有一个态射"
              (Func $DG (deno (Cons $M $N)) $DA*B) ".")
          (Li "规则" (RLabel "T-Fst") "是说, 如果有一个态射" (Func $DG $DM $DA*B)
              ", 那么就有一个态射" (Func $DG $fst- $DA) ". "
              (Note "注意: 我们给这些态射起的名字是" (Em "暗示性的") ". 定型规则只是迫使某些态射"
                    (Em "存在") ": 它们并没有告诉我们任何关于这些态射如何表现的信息."))
          (Li "规则" (RLabel "T-Snd") "是说, 如果有一个态射" (Func $DG $DM $DA*B)
              ", 那么就有一个态射" (Func $DG $snd- $DB) ".")))
   (P "我们可以将这些态射打包成以下的图:"
      (CDN "3.1" 420 190
           `((g . ,(N 210 22 $DG #:w 30)) (p . ,(N 210 95 $DA*B #:w 60))
             (a . ,(N 40 168 $DA #:w 30)) (b . ,(N 380 168 $DB #:w 30)))
           (E 'g 'p (deno (Cons $M $N)) #:d 38)
           (ArcL 'g 'a $DM #:bend 64 #:d 20) (ArcR 'g 'b $DN #:bend 64 #:d 20)
           (E 'p 'a $fst- #:side -1 #:d 22) (E 'p 'b $snd- #:side 1 #:d 22)))
   (P "接下来, 积的等式理论将断言某些态射的相等. 我们从" (Em $beta "规则")
      "开始, 它们给出了引入之后消去的等式行为:"
      (MB (Rules (Rule (_^ $beta $1 $c*) (G!- (&: $M $A)) (G!- (&: $N $B))
                       (G!- (&: (&equiv (Fst (Cons $M $N)) $M) $A)))
                 (Rule (_^ $beta $2 $c*) (G!- (&: $M $A)) (G!- (&: $N $B))
                       (G!- (&: (&equiv (Snd (Cons $M $N)) $N) $B)))))
      "将这些等式翻译为态射的相等:"
      (Ul (Li $beta_1 "迫使" (EqRef "3.1") "中有"
              (&= $DM (&compose $fst- (deno (Cons $M $N)))) ".")
          (Li $beta_2 "迫使" (EqRef "3.1") "中有"
              (&= $DN (&compose $snd- (deno (Cons $M $N)))) ".")))
   (P "因此, " $beta "规则合在一起迫使" (EqRef "3.1")
      "中的图交换. 接下来, 我们考虑积的等式理论的第二部分, 它描述了消去之后引入的行为, 有时称为"
      (Em $eta "规则") ":"
      (MB (Rule (^ $eta $c*) (G!- (&: $M $A*B))
                (G!- (&: (&equiv $M (Cons (Fst $M) (Snd $M))) $A*B)))))
   (P "这条定律断言了任意两个形成序对的操作的外延相等. 翻译成态射的话, 它是说任何形如"
      (Func $DG $DM $DA*B) "的态射都等于一个典范的态射"
      (Func $DG (deno (Cons (Fst $M) (Snd $M))) $DA*B)
      ". 换一种说法: 存在唯一的态射" (&-> $DG $DA*B) "使得上图" (B "交换") ". "
      (Note "形式地说, 一个图是" (B "交换") "的, 如果图的每个面都是" (Q "被填满的")
            ", 意思是说所有起点相同且终点相同的路径作为态射都相等."))
   (H4. #:id "sec-3.2.1" "将直觉打包成定义")
   (P "现在, 正如终对象的情形一样, 我们可以给出对积的更为一般的描述, "
      "它不那么特定于程序的等式理论的情形:")
   ((Def "7" "积")
    "令" $A "和" $B "是范畴" $CCCC "的两个对象. " (Em $A "和" $B "的积") "是一个元组"
    (tu0 $P $pi_A $pi_B) ", 其中"
    (Ul (Li $P "是" $CCCC "的一个对象.")
        (Li $pi_A "是一个从" $P "到" $A "的态射, 称为" (Em "到" $A "上的投影") ".")
        (Li $pi_B "是一个从" $P "到" $B "的态射, 称为" (Em "到" $B "上的投影") "."))
    "满足"
    (Ul (Li "对于任意的对象" Γ "以及任意两个态射" (func $f Γ $A) "和" (func $g Γ $B)
            ", 存在一个态射" (func (Cons $f $g) Γ $P) "使得以下等式成立:"
            (MBN* '("3.2" "3.3")
                  (eqn* ((&compose $pi_A (Cons $f $g)) $= $f)
                        ((&compose $pi_B (Cons $f $g)) $= $g))))
        (Li "对于任意的态射" (func $h Γ $P) ", 以下等式成立:"
            (MBN "3.4" (&= $h (Cons (&compose $pi_A $h) (&compose $pi_B $h)))))))
   ((Env "命题" "3.2.1")
    "令" $A "和" $B "是有限集合. 元组" (tu0 $A*B $pi_A $pi_B) "是" $FinSet
    "中的一个积, 其中" $pi_A "是态射" (tu0 $A*B $pi_A $A) ", 而" $pi_B "是态射"
    (tu0 $A*B $pi_B $B) ".")
   ((Env "命题" "3.2.2")
    "令" $A "和" $B "是范畴" $CCCC "的两个对象. 一个元组" (tu0 $P $pi_A $pi_B) "是" $A "和" $B
    "的积, 当且仅当以下" (B "泛性质") "成立: 对于任意的对象" Γ "以及任意两个态射"
    (func $f Γ $A) "和" (func $g Γ $B) ", 存在唯一的态射" (func $h Γ $P) "满足"
    (&= (&compose $pi_A $h) $f) "和" (&= (&compose $pi_B $h) $g) ".")
   (Proof
    "设" (tu0 $P $pi_A $pi_B) "是" $A "和" $B "的积. 根据积的定义, 对于任意的" Γ "以及态射"
    (func $f Γ $A) "和" (func $g Γ $B) ", 态射" (func (Cons $f $g) Γ $P) "满足"
    (&= (&compose $pi_A (Cons $f $g)) $f) "和" (&= (&compose $pi_B (Cons $f $g)) $g) ". "
    (TNote "第二个等式中的" $pi_B "原文写作" $pi_A ", 应为笔误.")
    "这个态射是唯一这样的态射, 因为如果有任何态射" (func $h Γ $P) "满足"
    (&= (&compose $pi_A $h) $f) "和" (&= (&compose $pi_B $h) $g) ", 那么必定有"
    (MBN "3.5" (&= $h (Cons (&compose $pi_A $h) (&compose $pi_B $h)) (Cons $f $g)) ".")
    "反过来, 如果" (tu0 $P $pi_A $pi_B) "是任意一个满足上述泛性质的元组, 那么可以将"
    (Cons $dummy $dummy) "定义为这样一个函数, 它将每对态射" (func $f Γ $A) "和" (func $g Γ $B)
    "送至唯一的满足" (&= (&compose $pi_A $h) $f) "和" (&= (&compose $pi_B $h) $g) "的" $h ". "
    (TNote "第二个等式中的" $pi_B "原文写作" $pi_A ", 应为笔误."))
   (P "从代数上说, 这个泛性质可以表述为, 以下的方程组对于未知量" (func $h Γ $P) "恰有一个解."
      (MBN* '("3.6" "3.7")
            (eqn* ((&compose $pi_A $h) $= $f)
                  ((&compose $pi_B $h) $= $g)))
      "从图的角度说, 它可以表述为, 存在唯一的虚线箭头填满下图中的所有三角形."
      (CDN "3.8" 260 180
           `((g . ,(N 25 90 Γ #:w 20)) (p . ,(N 125 90 $P #:w 20))
             (a . ,(N 235 20 $A #:w 20)) (b . ,(N 235 160 $B #:w 20)))
           (E 'g 'p $h #:dashed? #t)
           (E 'g 'a $f #:bend -42 #:side -1) (E 'g 'b $g #:bend 42 #:side 1)
           (E 'p 'a $pi_A #:side 1) (E 'p 'b $pi_B #:side -1))
      "从序论的角度说, " $A "和" $B "的积是以下形状的" (Q "最大的图")
      ", 其中问号要由" $CCCC "的具体的对象和态射来填充:"
      (CD 200 110
          `((q . ,(N 100 18 $? #:w 20)) (a . ,(N 25 92 $A #:w 20)) (b . ,(N 175 92 $B #:w 20)))
          (E 'q 'a $? #:side 1) (E 'q 'b $? #:side -1))
      "我们将在" (SecRef "3.6") "中使这种视角更加精确.")
   (P "最后, 和终对象的情形一样, 我们说一个范畴" (B "具有积") ", 如果对于范畴中任意两个对象" $A "和" $B
      ", 都存在一个满足积的泛性质的对象" $A*B ". "
      (TNote "原文此处写作" (Q "universal property of objects") ", 应为笔误."))
   (H3. #:id "sec-3.3" "预序范畴中的积")
   (P "泛性质是识别数学对象之间的类比的有力工具. 积的本质由" (EqRef "3.1")
      "阐明: 它是一种将两份数据" (Q "并排") "放置的手段, 同时还附带着在两份数据被打包之后将其提取出来的方法, "
      "而不会丢失关于这两份数据的任何信息. 透过泛性质的镜头来看, "
      "我们就开始明白取两份数据的积这个想法可以有多么一般.")
   (P "让我们来看一个范畴的例子, 它的积有趣且有些令人惊讶: 按整除关系排序的自然数的范畴. "
      "按整除关系排序的自然数构成一个预序, 可由以下的Hasse图来可视化:"
      divisibility-hasse)
   (P "集合" $NN:pre "构成了一个预序. 那么, 将" $NN:pre "视为范畴, 其中的积是什么样子呢? 让我们考虑"
      $12 "和" $16 "的积这个具体的实例. 让我们考虑" $12 "和" $16 "的积" -- "我们称其为" $X --
      "的三种可能的解释, 以理解它在这里的含义: "
      (Note "它在什么意义上表现得像一个交集?")
      (Ul (Li "图论的图景将积放在一个图中. 设有某个自然数" $Y "满足" (&pre $Y $12) "和" (&pre $Y $16)
              ". 那么, 对于积" $X "的图形描绘断言了唯一的态射" (&-> $Y $X) "的存在性:"
              (CD 240 170
                  `((y . ,(N 120 18 $Y #:w 20)) (x . ,(N 120 82 $X #:w 20))
                    (a . ,(N 30 150 $12 #:w 24)) (b . ,(N 210 150 $16 #:w 24)))
                  (E 'y 'x #:dashed? #t)
                  (E 'y 'a #:bend 40) (E 'y 'b #:bend -40)
                  (E 'x 'a) (E 'x 'b)))
          (Li "序论的解释告诉我们, " $X "是偏序中同时小于" $12 "和" $16
              "的最大元素" -- "也就是说, 它是最大下界. 在这个特定的偏序的情形下, "
              "这个对象有一个特别的名字: 它是最大公约数.")))
   (P "最后, 与终对象类似, 我们说一个范畴" $CCCC (B "具有积") ", 如果对于" $CCCC
      "中任意两个对象" $A "和" $B ", 都存在一个满足积的泛性质的对象" $A*B ".")
   (H3. #:id "sec-3.4" "熟悉积的使用")
   (P "尽管我们是通过积类型的" $beta "和" $eta "定律得到积的定义的, 但泛性质才被视为首要的, "
      "因为它才是能够推广到其他类型形成子的那一个. 这条性质有三个关键的部分. 令" (&cm Γ $A $B)
      "是对象, 且" (func $f Γ $A) "而" (func $g Γ $B) ". 那么以下三个事实成立:"
      (Ol (Li "存在一个态射" (func $h Γ $P) ".")
          (Li "态射" $h "满足" (&= (&compose $pi_1 $h) $f) "和" (&= (&compose $pi_2 $h) $g) ".")
          (Li "态射" $h "是满足性质 (2) 的" (Em "唯一") "的态射. 这可以如下精确地表述: 如果有任何态射"
              (func $h^ Γ $P) "满足" (&= (&compose $pi_1 $h^) $f) "和"
              (&= (&compose $pi_2 $h^) $g) ", 那么" (&= $h^ $h) ". "
              (TNote "原文此处的两个等式写作" (&= (&compose $pi_1 $h) $f) "和"
                     (&= (&compose $pi_2 $h) $g) ", 漏掉了撇号.")))
      "合在一起, 这三点是说特殊的态射" $h (Em "由") "性质" (&= (&compose $pi_1 $h) $f) "和"
      (&= (&compose $pi_2 $h) $g) (Em "所定义")
      ". 许多涉及这条泛性质的证明都在这些特殊的态射" $h "上进行等式推理. 以下是一个例子:")
   ((Env "命题" "3.4.1")
    "对于所有的" (func $p $X $Y) "和" (func $f $Y $Z) "和" (func $g $Y $W) "以及" $Z "和" $W
    "的积" (tu0 $P $pi_1 $pi_2) ", 以下成立."
    (MB (Tab "left left"
             (list $ (&compose (UniqueH (&= (&compose $pi_1 $h) $f) (&= (&compose $pi_2 $h) $g)) $p))
             (list $= (UniqueH (&= (&compose $pi_1 $h) (&compose $f $p))
                               (&= (&compose $pi_2 $h) (&compose $g $p)))))))
   (P "另一个例子:")
   ((Env "命题" "3.4.2")
    "令" (tu0 $P $pi_1 $pi_2) "是范畴" $CCCC "中" $A "和" $B "的积. 那么"
    (MB (&= (UniqueH (&= (&compose $pi_1 $h) $pi_1) (&= (&compose $pi_2 $h) $pi_2)) (Id $P)) "."))
   (P "到处都写" (Q "使得" (&= (&compose $pi_1 $h) $f) "且" (&= (&compose $pi_2 $h) $g) "的唯一的" $h)
      "有点累人. 所以范畴论学家对此使用一种方便的记号缩写: 尖括号表达式" (Cons $f $g) ". "
      (Note "请注意, 这种记号约定隐藏了一些数据: 特别地, 它隐藏了" (Cons $f $g)
            "的陪域. 在实践中, 这种记号约定相当有用, 因为正如我们稍后将要证明的那样 (在"
            (ERef "命题" "3.6.2") "中), 积在唯一同构的意义下唯一, 所以隐藏究竟使用了积对象的哪个特定选择是稳妥的. "
            (TNote "原文此处引用的编号是3.6.1, 应为笔误.")
            "在整个范畴论中, 这种审慎的记号可以用来 (也会被混淆地用来!) 简化论证, "
            "但知道一种记号选择为什么是合法的始终很重要.")
      "使用这种记号, 上述命题读起来就是以下的代数恒等式:"
      (MBN* '("3.9" "3.10")
            (eqn* ((Cons $pi_1 $pi_2) $= $id)
                  ((&compose (Cons $f $g) $p) $= (Cons (&compose $f $p) (&compose $g $p))))))
   (P "然后, 这些代数恒等式可以用来证明关于积的更为复杂的事实.")
   ((Env "命题" "3.4.3")
    "令" $CCCC "是一个具有积的范畴. 那么对于" $CCCC "的任意对象" (&cm $A $B) ", 有"
    (&cong $A*B $B*A) ".")
   (Proof
    "既然这是我们的第一个有趣的证明, 我们将给出一个完全用图表达的论证. "
    "为了证明对象的同构, 我们必须找到两个态射:"
    (CD 230 100
        `((x . ,(N 40 50 $A*B #:w 50)) (y . ,(N 190 50 $B*A #:w 50)))
        (E 'x 'y $f #:shift -8 #:bend -20 #:side -1)
        (E 'y 'x $g #:shift -8 #:bend -20 #:side -1))
    "满足" (&cm (&= (&compose $g $f) (Id $A*B)) (&= (&compose $f $g) (Id $B*A)))
    ". 我们只有两种方法来证明两个态射彼此相等: 从交换图中读出等式, "
    "或者证明两个态射满足相同的泛性质. 让我们首先证明" (Id $A*B) "和两个态射的复合"
    (&compose $g $f) "满足相同的泛性质. 我们将非常缓慢地进行. 让我们从积" $A*B "的泛性质开始:"
    (CD 240 110
        `((p . ,(N 120 18 $A*B #:w 50)) (a . ,(N 25 92 $A #:w 20)) (b . ,(N 215 92 $B #:w 20)))
        (E 'p 'a $pi_1 #:side 1) (E 'p 'b $pi_2 #:side -1))
    "积的泛性质是说, 对于范畴的任意对象" $X ", 如果它有态射" (&-> $X $A) "和" (&-> $X $B)
    ", 那么就存在唯一的态射" (Func $X $h $A*B)
    "使得图交换. 我们的证明将通过为" $X "仔细地选取不同的对象来进行. 首先, 我们选取"
    (&= $X $A*B) ":"
    (CD 400 180
        `((x . ,(N 200 18 $A*B #:w 50)) (p . ,(N 200 90 $A*B #:w 50))
          (a . ,(N 40 160 $A #:w 20)) (b . ,(N 360 160 $B #:w 20)))
        (E 'x 'p (Cons $pi_1 $pi_2) #:d 32)
        (ArcL 'x 'a $pi_1 #:bend 60) (ArcR 'x 'b $pi_2 #:bend 60)
        (E 'p 'a $pi_1 #:side -1) (E 'p 'b $pi_2 #:side 1))
    (Em "但是") ", 还有另一个态射满足这同样的泛性质: 恒等态射!"
    (CDN "3.11" 400 180
         `((x . ,(N 200 18 $A*B #:w 50)) (p . ,(N 200 90 $A*B #:w 50))
           (a . ,(N 40 160 $A #:w 20)) (b . ,(N 360 160 $B #:w 20)))
         (E 'x 'p (Id $A*B) #:d 28)
         (ArcL 'x 'a $pi_1 #:bend 60) (ArcR 'x 'b $pi_2 #:bend 60)
         (E 'p 'a $pi_1 #:side -1) (E 'p 'b $pi_2 #:side 1))
    "注意" (Id $A*B) "是如何也使这个图交换的. 这就确立了" (&= (Id $A*B) (Cons $pi_1 $pi_2))
    " (也就是说, 它是" (EqRef "3.9") "的一个图形证明)." (Br)
    "现在, 让我们找到态射" (&compose $g $f) ", 使其和" (Id $A*B)
    "满足相同的泛性质. 我们可以通过构造一条积的链来做到这一点:"
    (CDN "3.12" 460 260
         `((x . ,(N 230 18 $A*B #:w 50)) (m . ,(N 230 90 $B*A #:w 50)) (p . ,(N 230 162 $A*B #:w 50))
           (a . ,(N 40 235 $A #:w 20)) (b . ,(N 420 235 $B #:w 20)))
         (E 'x 'm (Cons $pi_2 $pi_1) #:d 32 #:pos 0.65) (E 'm 'p (Cons $pi_2 $pi_1) #:d 32)
         (ArcL 'x 'a $pi_1 #:bend 100) (ArcR 'x 'b $pi_2 #:bend 100)
         (E 'm 'a $pi_2 #:bend 46 #:side -1) (E 'm 'b $pi_1 #:bend -46 #:side 1)
         (E 'p 'a $pi_1 #:side -1) (E 'p 'b $pi_2 #:side 1))
    "仔细看: 在上图中, " (&compose (Cons $pi_2 $pi_1) (Cons $pi_2 $pi_1)) "和" (EqRef "3.11")
    "中的" (Id $A*B) "满足相同的泛性质. 所以, 根据积的泛性质, 我们有"
    (&= (&compose (Cons $pi_2 $pi_1) (Cons $pi_2 $pi_1)) (Id $A*B)) ". "
    (TNote "原文这两处的复合都写作" (&compose (Cons $pi_2 $pi_1) (Cons $pi_1 $pi_2))
           ", 与上图不符, 应为笔误.")
    "于是, 我们就找到了我们的" $f "和" $g
    ". 同构的另一半可以通过在图的序列中选取积的另一种顺序来证明.")
   (P "接下来是一个形状很眼熟的定理, 如果将积想成熟悉的整数乘积的概念, "
      "并将终对象想成表现得像乘积的单位元的话:")
   ((Env "命题" "3.4.4")
    "令" $CCCC "是一个具有积和终对象的范畴. 那么对于" $CCCC "的任意对象" $A ", 有"
    (&cong (&c* $1 $A) $A) ".")
   ((Def "8" "三元积")
    "令" (&cm $A $B $C) "是范畴" $CCCC "的对象. " (&cm $A $B $C) "的一个" (Em "三元积") "是一个元组"
    (tu0 $P $pi_A $pi_B $pi_C) ", 其中" (func $pi_A $P $A) "和" (func $pi_B $P $B) "和"
    (func $pi_C $P $C) ", 并且以下的泛性质成立: 对于任意的对象" Γ "以及态射"
    (func $f Γ $A) "和" (func $g Γ $B) "和" (func $h Γ $C) ", 存在唯一的态射" (func $k Γ $P)
    "满足" (&= (&compose $pi_A $k) $f) "和" (&= (&compose $pi_B $k) $g) "和"
    (&= (&compose $pi_C $k) $h) ".")
   ((Env "命题" "3.4.5")
    "令" (&cm $A $B $C) "是一个具有积的范畴" $CCCC "中的对象. 元组"
    (tu0 (&c* $A (@c* $B $C)) $pi_A (&compose $pi_B (_ $pi (&c* $B $C)))
         (&compose $pi_C (_ $pi (&c* $B $C))))
    "是" (&cm $A $B $C) "的一个三元积.")
   ((Def "9" "有限积")
    "一个范畴具有" (B "有限积") ", 如果它具有积 (" (DefRef "7") ") 和终对象 (" (DefRef "5") ").")
   (H3. #:id "sec-3.5" "始对象和对偶性")
   (P "范畴论的视角可以将你推向你可能未曾想到过的新想法. 这里有一个例子: 给定一个被想成是图的范畴" $CCCC
      ", 人们可以做一件自然的事情: " (Em "将所有箭头的方向翻转为相反的方向")
      ". 这个新的范畴称为" (B "对偶范畴") " (opposite category), 记作" (op $CCCC) ". " $CCCC
      "的性质和其对偶范畴" (op $CCCC) "的性质之间的关系被宽泛地称为" (B "对偶性") ".")
   (P "对偶性可以是免费想法的一个来源. 例如, 让我们考虑终对象的对偶概念, 其中我们翻转箭头的方向:")
   ((Def "10" "始对象")
    "令" $I "是范畴" $CCCC "中的一个对象. " $CCCC "中的对象" $I "被称为一个始对象, 如果对于" $CCCC
    "中的每个其他对象" $A ", 都存在唯一的态射" (&-> $I $A) ". "
    (TNote "原文此处写作" (&-> $I $C) ", 应为笔误.")
    "用图来说,"
    (CD 160 40
        `((i . ,(N 25 26 $I #:w 20)) (a . ,(N 135 26 $A #:w 20)))
        (E 'i 'a $!in:exists)))
   (P "注意, " $CCCC "中的终对象必定是" (op $CCCC)
      "中的始对象, 反之亦然: 正是这一点刻画了终对象是始对象的对偶.")
   (P "既然我们现在有了一个" (Q "免费") "的泛构造, 自然会问: "
      (Em "有没有一个有趣的类型对应于这个特殊的始对象") "? 的确有: 始对象对应于没有居留元的"
      $Void "类型. 它具有以下的定型规则:"
      (MB (Rule #f (G!- (&: $M $Void)) (G!- (&: (App $absurd $M) $A))))
      (TNote "原文此处的前提写作" (&: $M $Void) ", 漏掉了上下文" Γ "."))
   (P "直觉上, " $Void "类型表示逻辑上的荒谬, 或者" (Q "无效的程序状态")
      ". 一些编程语言具有用于处理空类型和荒谬的构造: Haskell有void, 它用" $absurd "来消去.")
   (H3. #:id "sec-3.6" "作为终对象的积 (*)")
   (P (Note "标有*的章节是选读的, 不会在课堂上讲.")
      "图的形式暗示了对积的一种基于序的直觉: 积" (tu0 $P $p $q) "在某种意义上是那种形状的"
      (Q "最大") "的元组, 其泛性质表明, 任何其他同样形状的元组都由于虚线态射的存在而"
      (Q "小于等于") "它.")
   ((Def "11" "有根span的范畴")
    "令" $A "和" $B "是范畴" $CCCC "的对象. " (Em $CCCC "中以" $A "和" $B "为根的span")
    "的范畴, 记作" (SpanC $A $B) ", 是这样一个范畴:"
    (Ul (Li "对象是元组" (tu0 $X $f $g) ", 其中" $X "是" $CCCC "的一个对象, "
            (func $f $X $A) ", 而" (func $g $X $B) ". 用图来说:"
            (CD 150 140
                `((x . ,(N 25 70 $X #:w 20)) (a . ,(N 125 18 $A #:w 20)) (b . ,(N 125 122 $B #:w 20)))
                (E 'x 'a $f) (E 'x 'b $g #:side 1)))
        (Li "态射是元组" (tu0 (tu0 $X $f $g) $alpha (tu0 $X^ $f^ $g^)) ", 其中" (tu0 $X $f $g) "和"
            (tu0 $X^ $f^ $g^) "是对象, 而" (func $alpha $X $X^) "是" $CCCC "的一个态射, 满足"
            (&= (&compose $f^ $alpha) $f) "和" (&= (&compose $g^ $alpha) $g) ". 用图来说:"
            (CD 260 180
                `((g . ,(N 25 90 $X #:w 20)) (p . ,(N 125 90 $X^ #:w 24))
                  (a . ,(N 235 20 $A #:w 20)) (b . ,(N 235 160 $B #:w 20)))
                (E 'g 'p $alpha)
                (E 'g 'a $f #:bend -42 #:side -1) (E 'g 'b $g #:bend 42 #:side 1)
                (E 'p 'a $f^ #:side 1) (E 'p 'b $g^ #:side -1 #:d 17)))
        (Li "复合由"
            (MBN* '("3.13" "3.14")
                  (Tab "left left"
                       (list $ (&compose (tu0 (tu0 $X^ $f^ $g^) $alpha^ (tu0 $X^^ $f^^ $g^^))
                                         (tu0 (tu0 $X $f $g) $alpha (tu0 $X^ $f^ $g^))))
                       (list $= (tu0 (tu0 $X $f $g) (&compose $alpha^ $alpha) (tu0 $X^^ $f^^ $g^^)))))
            "定义. 用图来说:"
            (CDN "3.15" 320 200
                 `((x . ,(N 25 100 $X #:w 20)) (y . ,(N 145 100 $X^ #:w 24)) (z . ,(N 285 100 $X^^ #:w 26))
                   (a . ,(N 285 20 $A #:w 20)) (b . ,(N 285 180 $B #:w 20)))
                 (E 'x 'y $alpha) (E 'y 'z $alpha^)
                 (E 'x 'a $f #:bend -52 #:side -1) (E 'x 'b $g #:bend 52 #:side 1)
                 (E 'y 'a $f^ #:side -1) (E 'y 'b $g^ #:side 1)
                 (E 'z 'a $f^^ #:side 1) (E 'z 'b $g^^ #:side -1))
            (TNote "原文图中最左边的结点写作" $X^ ", 应为笔误."))
        (Li (tu0 $X $f $g) "处的恒等态射是" (tu0 (tu0 $X $f $g) (Id $X) (tu0 $X $f $g)) "."))
    (SpanC $A $B) "中的结合律和恒等律继承自" $CCCC "中相应的定律.")
   (P "这个或许看起来有些牵强的范畴有一个很有价值的用途: 它精确地说明了积" (tu0 $P $p $q)
      "在什么意义上是这样的元组中" (Q "最大") "的.")
   ((Env "命题" "3.6.1")
    "令" $A "和" $B "是范畴" $CCCC "的对象. 一个元组" (tu0 $P $p $q) "是" $A "和" $B
    "的积, 当且仅当它是" (SpanC $A $B) "的终对象.")
   (P "从范畴作为元语言的视角来拆解这句话的含义: " $CCCC "所体现的元语言中" $A "和" $B
      "的积, 是" (SpanC $A $B) "所体现的元语言的单位类型. 从这里可以看出范畴论的一些威力:"
      (Ul (Li "可以用范畴上的构造来从旧的" (Q "元语言") "快速地构建非平凡的新" (Q "元语言") ". ("
              (SpanC $A $B) "作为一门传统的语言到底会是什么样子呢?)")
          (Li "范畴论会" (Q "吃掉自己") ": 终对象的范畴论概念阐明了积的范畴论概念, "
              "只要人们知道该去看哪个范畴."))
      "为了说明这种视角的好处, 我们得到了一个证明, 它表明积就像终对象一样具有合适的唯一性, 仅仅因为它们"
      (Em "就是终对象") ":")
   ((Env "命题" "3.6.2")
    "积在唯一同构的意义下唯一.")
   (Proof
    "积是终对象, 而终对象在唯一同构的意义下唯一. "
    (Note "呼! 多么漂亮的简短证明!"))
   (H2. #:id "ch-4" "泛构造II: 指数")
   (P "现在, 让我们转向我们的语言特性库的下一个主要的补充: 第一级函数和函数类型. "
      "让我们回忆一下带有函数类型的语言的规则. 首先, 我们有构造函数类型的项的规则:"
      (MB (Rule "T-Lam" (!- Γ (&: $x $A) (&: $M $B)) (G!- (&: (Lam $x $M) (&-> $A $B)))))
      "接下来, 我们有使用函数类型的项的消去规则:"
      (MB (Rule "T-App" (G!- (&: $M (&-> $A $B))) (G!- (&: $N $A)) (G!- (&: (App $M $N) $B))))
      "最后, 我们有" $beta "和" $eta "定律, 它们陈述了应用一个函数对应于替换, "
      "以及每个函数类型的项都等价于一个" $lambda "表达式."
      (MB (Tab #:attr* '((rowspacing "1em")) "center"
               (list (Rule (^ $beta $->) (!- Γ (&: $x $A) (&: $M $B)) (G!- (&: $N $A))
                           (G!- (&: (&equiv (App (@Lam $x $M) $N) (Subst $M $N $x)) $B))))
               (list (Rule (^ $eta $->) (G!- (&: $M (&-> $A $B)))
                           (G!- (&: (&equiv $M (Lam $x (App $M $x))) (&-> $A $B))))))))
   (P "我们在这里的展开将会仿照迄今为止对积类型和单位类型的展开: 我们将识别出范畴中的一个特殊的对象, "
      "它由一些态射的相等和一条泛性质来刻画, 使得它能够验证" $lambda "表达式的等式理论.")
   (P "让我们指定范畴中的一个特殊的对象来表示函数类型的解释. 这个对象将被称为" (B "指数对象") ":"
      (MBN "4.1" (&= (deno (&-> $A $B)) $DB^DA))
      "直觉上, 这个指数对象必须概括所有从" $A "到" $B "的态射. 和积类型以及单位类型一样, "
      "这个特殊的对象将由一条泛性质唯一地刻画. 让我们逐步得到那条泛性质是什么. 我们可以从填入" $lambda
      "形成的语义开始, 我们知道它必定看起来像:"
      (MBN "4.2" (&: (deno (G!- (&: (Lam (&: $x $A) $M) (&-> $A $B)))) (&-> $DG $DB^DA)))
      "我们正在收集线索: 上式告诉我们, 必定存在某个从" $DG "到特殊的对象" $DB^DA
      "的态射. 让我们暗示性地将这个态射称为" (Func $DG $lam:M $DB^DA) ":"
      (MBN "4.3" (&= (deno (G!- (&: (Lam (&: $x $A) $M) (&-> $A $B)))) (Func $DG $lam:M $DB^DA)))
      (TNote "原文此处左边的类型写作" $B ", 应为笔误."))
   (P "态射" $lam:M "的用途是计算" $M "的闭包: 它必须将lambda的体" $M
      "打包成某种表示, 以便之后可以调用. 现在, 为了解释应用, 我们需要另一个称为" $app
      "的特殊态射, 它表示将闭包应用于其参数:"
      (MBN "4.4" (Func (&c* $DB^DA $DA) $app $DB)))
   (P "有了这个特殊的态射, 我们就可以给出应用的解释:"
      (MBN "4.5"
           (&= (&db (Rule #f (G!- (&: $M (&-> $A $B))) (G!- (&: $N $A)) (G!- (&: (App $M $N) $B))))
               (Func $DG (Cons $DM $id) (&c* $DB^DA $DG)
                     (Cons $pi_1 (&compose $DN $pi_2)) (&c* $DB^DA $DA) $app $DB)))
      (TNote "原文此处第一个箭头写作" (Cons $lam:M $id) ". 但这里的" $M "本身就具有函数类型, 即"
             $DM "已经是到" $DB^DA "的态射, 故应为笔误."))
   (P "现在, 闭包态射" $lam:M "和应用态射" $app "需要满足等式定律. 我们可以将这些定律打包成一个必须交换的图:"
      (CD 380 120
          `((g . ,(N 150 22 (&c* $DG $DA) #:w 70)) (e . ,(N 150 96 (&c* $DB^DA $DA) #:w 90))
            (b . ,(N 330 96 $DB #:w 30)))
          (E 'g 'e (Cons (&compose $lam:M $pi_1) $pi_2) #:side 1 #:d 60 #:lw 110)
          (E 'g 'b $DM #:d 18) (E 'e 'b $app #:side 1)))
   (P "让我们来拆解这个图. 首先, 态射" (Func (&c* $DG $DA) $DM $DB) "是给出开项"
      (!- Γ (&: $x $A) (&: $M $B)) "的语义的态射. 这个图是说, " $DM
      "应该与首先形成闭包然后将闭包应用于相同的参数相交换. 最后, " $eta "定律断言了形成闭包的态射" $lam:M
      "的唯一性. 现在我们可以将所有这些直觉打包成一个泛性质的定义:")
   ((Def "12" "指数对象的泛性质")
    "令" $A "和" $B "是具有积的范畴" $CCCC "的对象. " (Em $B "对于" $A "的指数") "是一个序对"
    (tu0 $B^A $app) ", 由" $CCCC "的一个对象" $B^A "和一个从" (&c* $B^A $A) "到" $B "的态射" $app
    "构成, 使得以下成立: 对于任意的对象" Γ "和任意的态射" (func $f (&c* Γ $A) $B)
    ", 存在唯一的态射" (func $lam:f Γ $B^A) "满足"
    (&= (&compose $app (Cons (&compose $lam:f $pi_1) $pi_2)) $f) ".")
   (P "一个范畴" (B "具有指数") ", 如果对于任意两个对象" $A "和" $B ", 都存在" $A "对于" $B
      "的指数. 具有指数的范畴有一个特别的名字: 它们称为" (B "笛卡尔闭范畴") ".")
   (H3. #:id "sec-4.1" "指数对象的例子")
   (H4. #:id "sec-4.1.1" $FinSet "中的指数")
   (P "让我们像往常一样, 从在我们熟悉的范畴中观察泛性质的例子开始. 我们将从有限集合的范畴" $FinSet
      "开始. 对于两个有限集合" $A "和" $B ", 指数" $B^A "是一个对象, 它表示所有从" $A "到" $B
      "的函数的集合. 例如, 设" (&= $A (setE $a $b)) ", " (&= $B (setE $c $d)) ", 并令"
      (&= Γ (setE $star)) ". 那么, 这两个集合之间有4个可能的函数:"
      (MB (eqn* ((appl $f_1 $gamma $x) $= $c)
                ((appl $f_2 $gamma $x) $= (Cases (list $c (Txt "如果&nbsp;" (&= $x $a)))
                                                 (list $d (Txt "如果&nbsp;" (&= $x $b)))))
                ((appl $f_3 $gamma $x) $= (Cases (list $d (Txt "如果&nbsp;" (&= $x $a)))
                                                 (list $c (Txt "如果&nbsp;" (&= $x $b)))))
                ((appl $f_4 $gamma $x) $= $d))))
   (P "关键的想法在于, 这4个态射的集合本身可以被表示为一个有限集合. 回忆一下, 函数" (func $f $A $B) "的"
      (Em "图像") " (graph) 是序对" (tu0 $a $b) "的集合, 其中" $a "是输入, 而" $b "是" $f
      "的输出. 那么, 指数对象" $B^A "就是" (Em "从" $A "到" $B "的函数的所有图像的有限集合")
      ". 所以, 例如, 集合" (^ (setE $c $d) (setE $a $b)) "是:"
      (MB (curb (Lines (: (&cm (setE (tu0 $a $c) (tu0 $b $c)) (setE (tu0 $a $d) (tu0 $b $d))) $cm)
                       (&cm (setE (tu0 $a $c) (tu0 $b $d)) (setE (tu0 $a $d) (tu0 $b $c))))))
      "使用它, 我们可以将闭包" $lam:f "定义为将一个函数映射至其图像. 例如: "
      (Note "注意在这个例子中, 既然" (&= Γ (setE $star)) ", 参数" $gamma "在这个定义中被忽略了. 如果" Γ
            "更有趣一些, 那么对于不同的上下文就可能会返回不同的图像.")
      (MB (eqn* ((app $lam:f_1 $gamma) $= (setE (tu0 $a $c) (tu0 $b $c)))
                ((app (: $lambda $f_2) $gamma) $= (setE (tu0 $a $c) (tu0 $b $d)))
                ((app (: $lambda $f_3) $gamma) $= (setE (tu0 $a $d) (tu0 $b $c)))
                ((app (: $lambda $f_4) $gamma) $= (setE (tu0 $a $d) (tu0 $b $d)))))
      (TNote "最后一行的" $f_4 "原文写作" $f_3 ", 应为笔误."))
   (P "接下来, 指数对象与一个态射" $app "配对, 它在一个参数上调用闭包. 我们可以通过选取图像中与参数对应的条目来实现函数" $app
      ". 例如, " (&= (&compose $app (Cons $lam:f_1 $a)) $c) ".")
   (P "指数对象必须满足性质" (&= (&compose $app (Cons $lam:f $A)) $f)
      ". 这当然是成立的, 因为将一个函数的图像应用于参数" $a "必定与在" $a "上调用" $f
      "相一致. 最后, 唯一性由函数外延性得出: 任何满足这条性质的" $lam:f "的行为都必定与" $f
      "的图像完全相同. 总结一下:")
   ((Env "命题" "4.1.1")
    $FinSet "是笛卡尔闭的.")
   (Proof
    "我们已经证明了" $FinSet "具有积 (有限集合的笛卡尔积). 令" (&cm $A $B)
    "是有限集合. 那么, 我们需要证明, 对于任意带有态射" (Func (&c* Γ $A) $f $B) "的有限集合" Γ
    ", 存在唯一的态射" $lam:f "使得以下的图交换:"
    (CD 340 120
        `((g . ,(N 140 22 (&c* Γ $A) #:w 50)) (e . ,(N 140 96 (&c* $B^A $A) #:w 60))
          (b . ,(N 290 96 $B #:w 20)))
        (E 'g 'e (Cons (&compose $lam:f $pi_1) (&compose $id $pi_2)) #:side 1 #:d 64 #:lw 120)
        (E 'g 'b $f) (E 'e 'b $app #:side 1))
    "为了满足这一点, 我们将" $B^A "定义为函数" (&-> $A $B) "的所有图像的集合. 然后, 我们定义"
    (appl $app $f $a) "为选取图像" $f "中对应于" (∈ $a $A) "的分量." (Br)
    "现在让我们证明这个选择验证了泛性质. 令" Γ "是任意的集合, " $f "是一个函数" (&-> (&c* Γ $A) $B)
    ". 那么, 存在一个函数" (func $lam:f Γ $B^A) "使得图交换: 它是将每个" (∈ $gamma Γ) "送至图像"
    (setI (tu0 $a $b) (&= (appl $f $gamma $a) $b)) "的函数, 这个图像表示" $f "对于" $gamma "的"
    (Q "部分应用") ". 观察到, 根据函数外延性, " $lam:f "是唯一使得图交换的函数, 这就完成了证明.")
   (H4. #:id "sec-4.1.2" $Formula "中的指数")
   (P "回忆一下作业1中的范畴" $Formula ", 其对象是逻辑公式, 其态射表示公式的蕴涵. 公式由以下的语法描述:"
      (MBN "4.6" (&::= (&cm $varphi $psi)
                       (Alt $x (&conj $varphi $psi) (&disj $varphi $psi) (&neg $psi))))
      "固定一个全局的有限变量名集合" $Omega ", 并假定" (∈ $x $Omega)
      ". 那么, 我们可以借助替换来给出布尔公式的语义. 一个替换" $gamma "是一个函数" (&-> $Omega $TB)
      ", 它将每个变量映射至一个真值. 然后, 我们可以归纳地定义公式的语义:"
      (MB (eqn* ((app (deno $x) $gamma) $= (app $gamma $x))
                ((app (deno (&conj $varphi $psi)) $gamma) $=
                 (Cases (list $top (Txt "如果&nbsp;" (&= (app (deno $varphi) $gamma) $top) $cm
                                        (&= (app (deno $psi) $gamma) $top)))
                        (list $bottom (Txt "否则"))))
                ((app (deno (&disj $varphi $psi)) $gamma) $=
                 (Cases (list $bottom (Txt "如果&nbsp;" (&= (app (deno $varphi) $gamma) $bottom) $cm
                                           (&= (app (deno $psi) $gamma) $bottom)))
                        (list $top (Txt "否则"))))
                ((app (deno (&neg $varphi)) $gamma) $=
                 (Cases (list $top (Txt "如果&nbsp;" (&= (app (deno $varphi) $gamma) $bottom)))
                        (list $bottom (Txt "如果&nbsp;" (&= (app (deno $varphi) $gamma) $top))))))))
   (P (Em "模型的集合") ", 记作" (app $Mods $varphi) ", 是所有求值为" $top "的替换的集合, 即"
      (&= (app $Mods $varphi) (setI $gamma (&= (app (deno $varphi) $gamma) $top)))
      ". 我们说公式" $varphi (Em "语义蕴涵") "公式" $psi ", 记作" (&entail $varphi $psi)
      ", 如果" (&sube (app $Mods $varphi) (app $Mods $psi)) ". 范畴" $Formula
      "是对象为布尔公式而态射表示公式蕴涵的范畴:"
      (Ul (Li "令对象的集合" $O "是由上述语法生成的所有句法布尔公式的集合.")
          (Li "态射的集合" $M "由满足" (&entail $varphi $psi) "的序对" (tu0 $varphi $psi) "构成.")
          (Li "定义" (&cm (&= (appl $dom $varphi $psi) $varphi) (&= (appl $cod $varphi $psi) $psi)) ".")
          (Li "恒等由" (&= (app $id $varphi) (tu0 $varphi $varphi)) "定义.")
          (Li "复合由" (&= (appl $comp (tu0 $psi $xi) (tu0 $varphi $psi)) (tu0 $varphi $xi)) "定义.")))
   (P "在作业中, 你证明了这个范畴具有积, 并且积表示公式的逻辑合取. 现在, 让我们研究指数对象在这个范畴中的含义.")
   (P "设" $alpha "和" $beta "是逻辑公式, 并令" $gamma "是另外某个逻辑公式, 满足"
      (&entail (&conj $gamma $alpha) $beta) ". 我们可以用Venn图来画出这种关系:"
      venn1)
   (P "令" (deno $alpha) "表示" $alpha "的所有模型的集合. 为了证明" (&entail (&conj $alpha $gamma) $beta)
      ", 必须要有" (&sube (&cap (deno $alpha) (deno $gamma)) (deno $beta))
      ". 这种关系在上图中显然成立.")
   (P "从序论的视角来看, 指数对象" (^ $beta $alpha) "是" $Omega "的满足"
      (&sube (&cap (deno $alpha) (deno (^ $beta $alpha))) (deno $beta)) "的" (Em "最大子集") ". "
      (TNote "前文中" $Omega "是变量的集合, 而从这里开始, " $Omega "表示的是所有替换的集合.")
      " 我们可以用绿色画出这个子集:"
      venn2)
   (P "现在的问题是: 这个模型的集合可以表示为一个逻辑公式吗? 的确可以: 它对应于逻辑公式" $not:a-or-b
      ", 也称为 (经典的) 逻辑蕴涵" (&rArr $alpha $beta) ".")
   (P "所以, 我们就有了一个候选的指数对象. 现在, 让我们检查它满足泛性质: 我们必须证明, 对于任意的公式"
      $alpha "和" $beta ", 对于任意带有态射" (&-> (&c* $alpha $gamma) $beta) "的公式" $gamma
      ", 存在一个对象" $not:a-or-b "满足:"
      (Ol (Li "存在一个态射" (&-> $gamma $not:a-or-b) ". 这个态射表示" (Em $gamma "的逻辑弱化") ".")
          (Li "存在一个态射" (&-> (&c* (@ $not:a-or-b) $alpha) $beta) ". 这个态射表示"
              (Em "肯定前件") " (modus ponens)."))
      "首先我们证明 (1):")
   (Proof
    "我们需要证明, 如果" (&entail (&conj $alpha $gamma) $beta) ", 那么" (&entail $gamma $not:a-or-b)
    ". 为了导出矛盾, 设" (&!sube (deno $gamma) (deno $not:a-or-b)) ". 那么, 存在一个"
    (∈ $x $Omega) "满足" (∈ $x (deno $gamma)) "和" (&!in $x (deno $not:a-or-b))
    ". 根据De Morgan律, 我们有" (∈ $x (deno (&conj $alpha (&neg $beta))))
    ". 这表明" (∈ $x (deno (&conj $gamma $alpha))) "且" (&!in $x (deno $beta)) ", 矛盾.")
   (P "第 (2) 点是命题逻辑中一个众所周知的事实, 称为肯定前件, 我们不会在这里证明它. "
      "既然这是一个瘦范畴, 就没有必要检查唯一性. 这就确立了" $Formula "具有指数对象, 因而是一个笛卡尔闭范畴.")
   (H4. #:id "sec-4.1.3" "一个来自拓扑学的例子")
   (P "范畴论是数学的许多分支之间的一座桥梁, 透过不同的数学子领域的镜头来看范畴论的定义, "
      "我们能够获得对于它们的重要洞见. 范畴论的许多重要发展源自拓扑学, 所以我们在这里探索一些拓扑学的基础知识.")
   (P "在上一节中, 我们将指数画成了一个Venn图. 那时, 指数就是满足约束" (&sube (&cap $A $C) $B)
      "的最大阴影区域" $C ". 这种空间直觉可以形式化.")
   ((Def "13" "开集")
    "实数" $RR "的一个子集" $U "是" (B "开") "的, 如果它是开区间的 (可能无限的) 并, 其中开区间" (tu0 $a $b)
    "是" $a "和" $b "之间不包括" $a "和" $b "的实数的集合, 即" (setI $r (: $a $< $r $< $b)) ". "
    (Note "定义开集的一种等价方式是, 它是实数的一个子集" $U ", 满足对于任意的" (∈ $x $U) ", " $x
          "周围的一个" $epsilon "-球也包含于" $U ". 也就是说, 存在一个" (&> $epsilon $0) "使得"
          (&sube (tu0 (&- $x $epsilon) (&+ $x $epsilon)) $U) "."))
   (P $RR "的所有开子集的集合, 记作" $O:R ", 在子集包含关系下构成一个偏序, 因而也构成一个瘦范畴 ("
      (ERef "构造" "2.2.3") "). 作为一个范畴, " $O:R "具有有限积: 终对象是" $RR
      "的最大的开子集, 即整个空间" $RR ", 而两个开子集" $U "和" $V "的积是它们的交集" (&cap $U $V) ".")
   ((Env "命题" "4.1.2")
    $O:R "是笛卡尔闭的.")
   (Proof
    "遵循两个对象" $U "和" $V "的指数是满足" (&sube (&cap $U $W) $V) "的最大对象" $W
    "这一直觉, 我们定义"
    (MBN* '("4.7" "4.8")
          (eqn* ($V^U $= (Txt $RR "的满足&nbsp;" (&sube (&cap $U $W) $V) "&nbsp;的最大的开子集&nbsp;" $W))
                ($ $= (Txt $RR "的包含于&nbsp;" $R-U:V "&nbsp;的最大的开子集&nbsp;" $W))))
    "这个最大的开子集有一个名字: 它称为" $R-U:V "的" (B "内部") ", 记作" (Interior $R-U:V)
    ". 直觉上, 取一个集合的内部是一种通过删除其所有的边界点来" (Q "迫使")
    "其成为开集的方式. 例如, 一个闭区间的内部是相应的开区间: "
    (&= (ap $interior (li0 $0 $1)) (tu0 $0 $1)) ". 从这个视角来看, 定义指数" $V^U "的子集"
    (Interior $R-U:V) "是包含于" $R-U:V "的最大的开集, 它对应于" $R-U:V "的Venn图 ("
    (SecRef "4.1.2") "). "
    (TNote "最后的" $R-U:V "原文写作" (&union (@setminus $RR $W) $V) ", 应为笔误."))
   (P "作为一个例子, 让我们计算" (&= $U (tu0 $-inf $0)) "和" (&= $V $empty:set)
      "时的指数. 在这种情形下,"
      (MBN "4.9" (&= $V^U (Interior (&union $0-inf $empty:set)) (ap $interior $0-inf) (tu0 $0 $inf)) ".")
      "注意在最后一步中, 内部算子的使用是如何将闭区间" $0-inf (Q "磨圆") "为开区间" (tu0 $0 $inf) "的. "
      (TNote "原文此处的闭区间写作" (li0 $0 $inf) ", 应为笔误."))
   (P "如果将指数" (^ $empty:set $U) "想成是" $U "的" (Q "补") "或者" (Q "否定") ", 那么这就是在说"
      (tu0 $-inf $0) "在" $O:R "中的补是" (tu0 $0 $inf) ". 注意" $RR (Em "不是") $U "和它的补的并:"
      (MB (&!= (&= (&union $U (^ $empty:set $U)) (&union (tu0 $-inf $0) (tu0 $0 $inf))
                   (&setminus $RR (setE $0)))
               $RR) ".")
      "这展示的是排中律在" $O:R "中失效: " $RR "的开子集构成了直觉主义命题逻辑的一个模型, 它反驳了"
      (&= (&disj $A (&neg $A)) $top)
      ". 这是几何和逻辑之间的一座有些令人惊讶的桥梁, 如果有时间的话, 我们稍后将会探索它.")
   (H4. #:id "sec-4.1.4" "一个非例子: 自然数和整除性")
   (P "探索" (Em "不") "具有指数对象的范畴的例子也是值得的. 这方面的一个好例子是范畴" $NN:pre
      ", 即以整除关系为态射的自然数的范畴.")
   (P "让我们看看为什么是这样. 具体来说, 我们将证明" $2 "和" $3 "没有指数.")
   (P "设" (Em "真的") "存在一个指数" $k ". 那么我们就会有两样东西."
      (Ol (Li "一个态射" (Func (&c* $k $2) $app $3) ".")
          (Li "对于任意的" $k^ "和任意的态射" (&-> (&c* $k^ $2) $3) ", 存在唯一的态射" (&-> $k^ $k)
              "使得一个三角形交换."))
      "拆解第 (1) 点, 我们有" (Gcd $k $2) "整除" $3
      " (因为这个范畴中的积是最大公约数, 而态射是整除关系). 拆解第 (2) 点, 我们有, 对于任意满足"
      (Gcd $k^ $2) "整除" $3 "的" $k^ ", 都有" $k^ "整除" $k ". 态射" (&-> $k^ $k)
      "是唯一使得给定的三角形交换的态射, 这个事实在这里没有多大意义, 因为我们的范畴是瘦的: 一旦我们知道态射"
      (&-> $k^ $k) "存在, 我们也就知道它必定是唯一的这样的态射.")
   (P "关于假想的指数对象" $k ", 这两个条件告诉了我们什么呢? 直觉上, 它们是说" $k "是"
      (Q "满足" (Gcd $k $2) "整除" $3 "的最大的数" $k) ". 存在最大的这样的数是很可疑的: 对于任意的" $k
      ", " (&= (Gcd $k $2) (Gcd $3k $2)) ", 所以如果" (Gcd $k $2) "整除" $3 ", 那么" (Gcd $3k $2)
      "也是如此. 简而言之, 我们总是可以通过乘以" $3 "来不断增大" $k ", 所以不可能存在最大的这样的数.")
   (P "我们可以将这个直觉性的论证转化为如下的严格论证. 我们将展示上述第 (2) 点的一个反例. 置"
      (&= $k^ $3k) ". 我们有" (&= (Gcd $3k $2) (Gcd $k $2)) ", 而" (Gcd $k $2) "整除" $3 ", 所以"
      (Gcd $3k $2) "也整除" $3 ". 这满足了第 (2) 点的前提条件. 于是, 第 (2) 点的结论告诉我们" $3k
      "整除" $k ". 但这是不可能的.")
   (P "既然我们从一个满足 (1) 和 (2) 的" $k "的任意选择出发导出了矛盾, 这个论证就表明不可能有任何" $k
      "满足指数" (^ $3 $2) "的泛性质, 因而" $NN:pre "不是笛卡尔闭的.")
   ))
