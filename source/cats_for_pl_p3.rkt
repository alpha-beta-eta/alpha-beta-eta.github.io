#lang racket
(provide cats_for_pl_p3)
(require "cats_for_pl_defs.rkt")
;local notation
(define-font* Sf
  ($fst:m "fst")
  ($snd:m "snd")
  ($app:m "app")
  ($gcd "gcd")
  ($Ob "Ob")
  ($Fst "Fst")
  ($Snd "Snd")
  ($Pair "Pair"))
(define-font* Pid
  ($X:pl "X")
  ($Y:pl "Y")
  ($Z:pl "Z")
  ($f:pl "f")
  ($g:pl "g")
  ($h:pl "h")
  ($id:pl "id"))
(define $prime (Mo "&prime;"))
(define $fst:m^ (&prime $fst:m))
(define $snd:m^ (&prime $snd:m))
(define $Fst^ (&prime $Fst))
(define $Snd^ (&prime $Snd))
(define $Pair^ (&prime $Pair))
(define Γ^ (&prime Γ))
(define Γ_1 (_ Γ $1))
(define Γ_2 (_ Γ $2))
(define Γ_3 (_ Γ $3))
(define $tilde (Mo "&sim;"))
(define-infix* (&tilde $tilde))
(define $squig (Mo "&zigrarr;"))
(define $=IH (^^ $= (Mtext "IH")))
(define $ast (Mi "*"))
(define $=* (^^ $= (@ $ast)))
(define $=! (^^ $= (@ $!)))
(define $c*:id (Mi "&times;"))
(define $pre:id (Mi "&pre;"))
(define $equiv:id (Mi "&equiv;"))
(define $tilde:id (Mi "&sim;"))
(define $beta_1 (_^ $beta $1 $c*:id))
(define $beta_2 (_^ $beta $2 $c*:id))
(define $eta_* (^ $eta $c*:id))
(define $eta_Unit (^ $eta $Unit))
(define $pi_x (_ $pi $x))
(define $A*B (&c* $A $B))
(define $B*A (&c* $B $A))
(define $X*Y (&c* $X $Y))
(define $Y*X (&c* $Y $X))
(define $Y*Z (&c* $Y $Z))
(define $XYZ (&c* (@c* $X $Y) $Z))
(define $X*Y:pl (&c* $X:pl $Y:pl))
(define $Y*X:pl (&c* $Y:pl $X:pl))
(define $x:A (&: $x $A))
(define $x^:A^ (&: $x^ $A^))
(define $db:M (deno $M))
(define $db:N (deno $N))
(define $db:N_1 (deno $N_1))
(define $db:N_2 (deno $N_2))
(define $db:A (deno $A))
(define $db:B (deno $B))
(define $db:Γ (deno Γ))
(define $db:Δ (deno Δ))
(define $pi_Γ (_ $pi $db:Γ))
(define $pi_Δ (_ $pi $db:Δ))
(define $M:pi_Γ (&compose $db:M $pi_Γ))
;<pi_Γ, [[M]] o pi_Γ, pi_Δ>
(define $sub (tupa0 $pi_Γ $M:pi_Γ $pi_Δ))
(define $id:M (tupa0 (Id $db:Γ) $db:M))
(define (Sub N) (Subst N $M $x))
(define $ΓxAΔ (&cm Γ $x:A Δ))
(define $Δx^A^ (&cm Δ $x^:A^))
(define $pi_Δx^A^ (_ $pi (deno $Δx^A^)))
(define (Hm X Y) (appl $CCCC X Y))
(define $idAB (Id $A*B))
(define (Fst_ X . x*) (apply appl (_ $Fst X) x*))
(define (Snd_ X . x*) (apply appl (_ $Snd X) x*))
(define (Pair_ X . x*) (apply appl (_ $Pair X) x*))
;coloured text and arrows; with a control point (cx, cy) the arrow is curved
(define (Clr c x) (Mstyle #:attr* `((mathcolor ,c)) x))
(define $=: (Mo "=:"))
(define (CArrow c x1 y1 x2 y2 [cx (/ (+ x1 x2) 2)] [cy (/ (+ y1 y2) 2)])
  (define u (vec-normalize (pt- (pt x2 y2) (pt cx cy))))
  (define n (vec (- (vec-y u)) (vec-x u)))
  (define back (pt+ (pt x2 y2) (vec* -7 u)))
  (define l (pt+ back (vec* 4 n)))
  (define r (pt+ back (vec* -4 n)))
  (G (:path (format "M ~a ~a Q ~a ~a ~a ~a" (n2s x1) (n2s y1) (n2s cx) (n2s cy) (n2s x2) (n2s y2)) #:color c)
     (:path (format "M ~a ~a L ~a ~a L ~a ~a" (n2s (pt-x l)) (n2s (pt-y l)) (n2s x2) (n2s y2)
                    (n2s (pt-x r)) (n2s (pt-y r))) #:color c)))
;several rules below each other
(define (RuleStack . r*)
  (MB (apply Tab #:attr* '((rowspacing "0.8em")) "center" (map list r*))))
;derivations with an elided subtree
(define (Der j) (&rule $..v j))
(define (Der1 c . p*) (apply &rule (append (map Der p*) (list c))))
;aligned equations, each row with its own number: (n lhs rel rhs)
(define (EqnsN . row*)
  (define side '((style "width: 50%")))
  (MB
   (apply
    Mtable #:attr* '((columnalign "left right center left right")
                     (displaystyle "true")
                     (width "100%"))
    (map (match-lambda
           ((list n l r x)
            (Mtr #:attr* `((id ,(string-append "eq-" n)))
                 (Mtd #:attr* side $) (Mtd l) (Mtd r) (Mtd x)
                 (Mtd #:attr* side (Mtext (format "(~a)" n))))))
         row*))))
(define (Ref-C n) (ERef "构造" n))
(define $T501 (ERef "定理" "5.0.1"))
(define $L502 (ERef "引理" "5.0.2"))
(define $L503 (ERef "引理" "5.0.3"))
(define cats_for_pl_p3
  (list
   (H2. #:id "ch-5" "从范畴到语言")
   (P "考虑" (ChRef "1") "中" $Calc "的一个变体, 它带有一个单位类型, 并以一集基类型" $b
      "和一集常量" $c "为参数."
      (MBL (: (Mo "(") $Calc (Mo ")"))
           (Gram (list (&cm $M $N) $::=
                       (Alt (Let $x $M $N) $x $unit (Cons $M $N) (Fst $M) (Snd $M)))
                 (list (&cm $A $B) $::= (Alt $A*B $Unit $b))))
      "本章唯一的目标就是证明以下定理.")
   ((Env "定理" "5.0.1")
    $Calc "可以在任何具有有限积的范畴 (" (DefRef "9") ") 中得到解释, "
    "前提是提供了合适的解释, 将每个基类型" $b "解释为一个对象, 将每个常量" $c "解释为一个态射.")
   (Proof
    "令" $CCCC "是一个具有积和终对象的范畴. 我们将构建一个解释函数" (deno $dummy)
    ", 它将" $Calc "的每种判断映射到" $CCCC "之中:"
    (Ul (Li "类型" $A "将成为" $CCCC "的对象" $db:A ".")
        (Li "上下文" Γ "将成为" $CCCC "的对象" $db:Γ ".")
        (Li (G!- (&: $M $A)) "的推导将成为态射" (Func $db:Γ $db:M $db:A) ".")
        (Li (G!- (&: (&equiv $M $N) $A)) "的推导将成为等式:"
            (CD 260 120
                `((g . ,(N 40 60 $db:Γ #:w 36)) (a . ,(N 220 60 $db:A #:w 36)))
                (E 'g 'a $db:M #:shift -8 #:bend -40)
                (E 'g 'a $db:N #:side 1 #:shift 8 #:bend 40)
                (Draw (:line (pt 128 54) (pt 128 66)) (:line (pt 132 54) (pt 132 66))))))
    "其中每一项都将通过归纳来定义. "
    (Note "警告: 这会花上一些时间.")
    (P "首先, 让我们来解释" $Calc "的类型. 我们假定已经给定了基类型的解释, 每个基类型" $b
       "都指称" $CCCC "的某个选定的对象" (deno $b)
       ". 由这个解释出发, 可以通过归纳得到所有类型的解释:"
       (EqnsN (list "5.1" (deno $Unit) $= $1)
              (list "5.2" (deno $A*B) $= (&c* $db:A $db:B)))
       "这些等式看起来就像" (SecRef "1.1") "中给出的对类型的解释" (EqRef "1.1")
       ". 但它们的含义非常不同. 之前运算符" $c*:id "用来表示有限集合的笛卡尔积, "
       "而在这里它表示任意一个范畴" $CCCC "的对象" $db:A "和" $db:B
       "的范畴论积. 类似地, " $1 "表示" $CCCC "中的终对象, 而不是单元素集" (setE $star) ".")
    (P $Calc "上下文的解释同样直接. 空上下文被解释为终对象, 而上下文扩展通过积来解释"
       -- "再次说明, 我们用同样的符号来表示抽象的范畴论定义, 而不是集合论的定义."
       (EqnsN (list "5.3" (deno $emptyCtx) $= $1)
              (list "5.4" (deno (&cm Γ $x:A)) $= (&c* $db:Γ $db:A))))
    (P "接下来是定型推导的解释. 从这里开始事情变得有趣起来. "
       "每条定型规则都对应一种情况. 作为热身, 以下是" $unit "的定型规则的解释."
       (MBN "5.5" (&= (&db (&rule (G!- (&: $unit $Unit)))) (_ $unit $db:Γ)))
       "用话来说: " $unit "相对于定型上下文" Γ "的解释是从" $db:Γ "到" (deno $Unit)
       "的唯一态射" (_ $unit $db:Γ) ", 它保证存在, 因为" (deno $Unit) "是" $CCCC "的终对象. "
       (TNote "原文这句话里的两处" (deno $Unit) "均写作" (deno $unit) ", 应为笔误."))
    (P $unit "的解释比较特殊, 因为它的定型规则没有前提. "
       "更一般地说, 其他定型规则的解释将归纳地依赖于前提的解释. 例如, 以下是"
       (Fst $M) "的定型规则的解释."
       (MBN "5.6"
            (&= (&db (Der1 (G!- (&: (Fst $M) $A)) (G!- (&: $M $A*B))))
                (&compose $pi_1 (&db (Der (G!- (&: $M $A*B)))))))
       (Note (B "待办") ": 真希望我知道怎么修好这里的间距.")
       "用话来说: 要解释上面所示的" (Fst $M) "的定型推导, 首先解释确立了"
       (G!- (&: $M $A*B)) "的子推导, 以得到一个态射" (Func $db:Γ $db:M (deno $A*B))
       ", 然后将这个态射与投影" (Func (deno $A*B) $pi_1 $db:A)
       "复合, 该投影保证存在, 因为" (deno $A*B) "是" $db:A "和" $db:B "的积.")
    (P (Snd $M) "的定型规则的解释是类似的."
       (MBN "5.7"
            (&= (&db (Der1 (G!- (&: (Snd $M) $B)) (G!- (&: $M $A*B))))
                (&compose $pi_2 (&db (Der (G!- (&: $M $A*B))))))))
    (P "序对形成规则使用积的泛性质来解释."
       (MBN "5.8"
            (&= (&db (Der1 (G!- (&: (Cons $M $N) $A*B)) (G!- (&: $M $A)) (G!- (&: $N $B))))
                (tupan (&db (Der (G!- (&: $M $A)))) (&db (Der (G!- (&: $N $B))))))))
    (P "最后是变量和let绑定的定型规则. 我们把这些规则留到最后, "
       "是因为它们突显了关于定型上下文" Γ "上的操作的范畴论解释的一些有趣之处.")
    (P "首先让我们来看如何解释变量. 因为定型上下文" Γ
       "被解释为迭代的积, 所以变量被解释为投影:"
       (MBN "5.9" (&= (&db (&rule (∈ (@ $x:A) Γ) (G!- $x:A))) $pi_x))
       "用话来说: " $pi_x "是典范投影" (&-> $db:Γ $db:A) ", 它从用来定义" $db:Γ
       "的迭代的积中提取出" (Q "第" $x "个分量") ".")
    (P "你可能会觉得这种对变量的解释不能令人满意: 这个" (Q "典范") "投影究竟是什么, 取"
       (Q "第" $x "个分量") "又是什么意思? 以下是使之精确的一种方式. "
       "诀窍在于用两条更基本的规则来重新表述变量的定型规则:"
       (MB (Rules (Rule "Hit" (G!- $x:A $x:A))
                  (Rule "Miss" (G!- $x:A) (G!- (&: $y $B) $x:A))))
       "这两条规则合在一起, 可以被想成是定义了一个过程, 用来检查给定的绑定" (@ $x:A)
       "是否位于给定的定型上下文" Γ "之中. 规则" (RLabel "Hit") "涵盖了" (@ $x:A)
       "与定型上下文最末尾的变量匹配的情况. 规则" (RLabel "Miss")
       "则涵盖了不匹配, 因而必须继续向" Γ "的深处寻找的情况.")
    (P "变量规则的这种重新表述使得我们能够给含糊的" $pi_x "一个精确的定义."
       (EqnsN (list "5.10" (&db (Rule "(Hit)" (G!- $x:A $x:A))) $= $pi_2)
              (list "5.11" (&db (Rule "(Miss)" (Der (G!- $x:A)) (G!- (&: $y $B) $x:A))) $=
                    (&compose (&db (Der (G!- $x:A))) $pi_1)))
       "使用这两条规则, 我们可以看出" $pi_x "实际上是一个复合, 由一串" $pi_1 "后跟一个" $pi_2
       "构成, 这一串的长度取决于" $x "出现在" Γ "中的什么位置. 例如,"
       (EqnsN (list "5.12" $ $ (&db (Der (!- $x:A (&: $y $B) (&: $z $C) $x:A))))
              (list "5.13" $ $= (&compose (&db (Der (!- $x:A (&: $y $B) $x:A))) $pi_1))
              (list "5.14" $ $= (&compose (&db (Der (!- $x:A $x:A))) $pi_1 $pi_1))
              (list "5.15" $ $= (: (&compose $pi_2 $pi_1 $pi_1) ".")))
       "注意, 这个复合中有两个" $pi_1 ". 这对应于以下事实: " $x "在上下文"
       (&cm $x:A (&: $y $B) (&: $z $C)) "中的de Bruijn索引为二. "
       (Note "你现在已经走完了" $T501 "的证明的三分之一."))
    (P "变量处理完了, 现在让我们转向let绑定. "
       "它们也展示了定型上下文上的操作与范畴论积之间的一种有趣的相互作用."
       (MB (deriv^
            (&db (Der1 (G!- (&: (Let $x $M $N) $B)) (G!- (&: $M $A)) (G!- $x:A (&: $N $B))))
            (&compose (&db (Der (G!- $x:A (&: $N $B))))
                      (tupan (Id $db:Γ) (&db (Der (G!- (&: $M $A))))))))
       "让我们稍微拆解一下. 根据归纳, " $M "指称一个态射" (&-> $db:Γ $db:A) ", 而" $N
       "指称一个态射" (&-> (&= (deno (&cm Γ $x:A)) (&c* $db:Γ $db:A)) $db:B) ". "
       (Let $x $M $N) "的解释将它们复合在一起. 其中的曲折之处在于, 因为" Γ "中的变量由" $M "和" $N
       "共享, 所以对象" $db:Γ "也必须一并传递. 这由态射"
       (tupa0 (Id $db:Γ) (deno (G!- (&: $M $A)))) "完成, 积的泛性质保证了它的存在.")
    (P "在实践中, 像我们上面所做的那样, 将解释函数明确地写成推导上的函数, 是相当费力的. "
       "所以人们倾向于将更冗长的" (&db (Der (G!- (&: $M $A)))) "简写为" $db:M
       ". 以这种方式书写, 前面的讨论可以总结为以下等式."
       (MB (eqn* ((deno $unit) $= $unit)
                 ((deno (Fst $M)) $= (&compose $pi_1 $db:M))
                 ((deno (Snd $M)) $= (&compose $pi_2 $db:M))
                 ((deno (Cons $M $N)) $= (tupa0 $db:M $db:N))
                 ((deno $x) $= $pi_x)
                 ((deno (Let $x $M $N)) $= (&compose $db:N $id:M))))
       "这种等式定义就是你在使用范畴语义的论文里通常会遇到的那种定义. "
       (Note "在某些情况下, 我们希望有一个直接作用于项而非推导的解释函数, "
             "因为推导可能包含项中不存在的额外信息. 在这些情况下会出现一个棘手的问题: 为了让"
             (deno $dummy) "成为项上的函数, 项的指称必须不依赖于证明其良类型的具体方式. "
             "检查这个" (Em "相干条件") " (coherence condition) 涉及证明: 对于任意的项" $M ", " $M
             "的所有定型推导的指称都是相等的 " (Cites 33) ". 在我们的情况下, " $Calc
             "满足以下性质: 当每个约束变量都标注了类型时, 每个项至多有一个定型推导, "
             "所以我们不会太担心这件事."))
    (P "我们现在已经看到了如何解释" $Calc "的类型, 定型上下文, 以及定型推导. 只剩下一个任务: 解释"
       (G!- (&: (&equiv $M $N) $A)) "的推导. 有五组规则需要解释."
       (Ol (Li "首先是陈述" $equiv:id "是良类型的项上的等价关系的规则."
               (RuleStack
                (Rules (Rule "Refl" (G!- (&: $M $A)) (G!- (&: (&equiv $M $M) $A)))
                       (Rule "Sym" (G!- (&: (&equiv $M $N) $A)) (G!- (&: (&equiv $N $M) $A))))
                (Rule "Trans" (G!- (&: (&equiv $M $N) $A)) (G!- (&: (&equiv $N $O) $A))
                      (G!- (&: (&equiv $M $O) $A)))))
           (Li "接下来是" (Em "同余规则") ", 之所以这样称呼, 是因为它们陈述了" $equiv:id "对于" $Calc
               "的每个项形成子来说都是一个同余. "
               (Note "一般来说, 集合" $X "上的一个等价关系" $tilde:id "对于函数" (func $f $X $X) "来说是一个"
                     (Em "同余") ", 如果" (&tilde $x $x^) "蕴涵" (&tilde (app $f $x) (app $f $x^)) ".")
               (RuleStack
                (Rule "Cong-Pair" (G!- (&: (&equiv $M $M^) $A)) (G!- (&: (&equiv $N $N^) $B))
                      (G!- (&: (&equiv (Cons $M $N) (Cons $M^ $N^)) $A*B)))
                (Rule "Cong-Fst" (G!- (&: (&equiv $M $M^) $A*B))
                      (G!- (&: (&equiv (Fst $M) (Fst $M^)) $A)))
                (Rule "Cong-Snd" (G!- (&: (&equiv $M $M^) $A*B))
                      (G!- (&: (&equiv (Snd $M) (Snd $M^)) $B)))
                (Rule "Cong-Let" (G!- (&: (&equiv $M $M^) $A)) (G!- $x:A (&: (&equiv $N $N^) $B))
                      (G!- (&: (&equiv (@Let $x $M $N) (@Let $x $M^ $N^)) $B))))
               (TNote "原文" (RLabel "Cong-Snd") "的结论中的类型写作" $A ", 应为笔误."))
           (Li "然后是" (Em $beta "律") ", 它们描述了对于给定的类型形成子, "
               "先应用引入形式再应用消去形式时会发生什么."
               (MB (Rules (Rule $beta_1 (G!- (&: $M $A)) (G!- (&: $N $B))
                                (G!- (&: (&equiv (Fst (Cons $M $N)) $M) $A)))
                          (Rule $beta_2 (G!- (&: $M $A)) (G!- (&: $N $B))
                                (G!- (&: (&equiv (Snd (Cons $M $N)) $N) $B)))))
               (TNote "原文" $beta_2 "的结论中的" $snd "写作" $fst ", 应为笔误."))
           (Li "然后是" (Em $eta "律") ", 它们描述了先应用消去形式再应用引入形式时会发生什么."
               (MB (Rules (Rule $eta_* (G!- (&: $M $A*B))
                                (G!- (&: (&equiv (Cons (Fst $M) (Snd $M)) $M) $A*B)))
                          (Rule $eta_Unit (G!- (&: $M $Unit))
                                (G!- (&: (&equiv $unit $M) $Unit))))))
           (Li "最后但同样重要的是, let绑定等价于替换的定律."
               (MB (Rule "Let-Sub" (G!- (&: $M $A)) (G!- $x:A (&: $N $B))
                         (G!- (&: (&equiv (@Let $x $M $N) (Sub $N)) $B)))))))
    (P "让我们逐一处理这些组.")
    (P "第(1)组中的规则容易解释: 它们直接对应于态射相等的自反性, 对称性和传递性. 例如, "
       (RLabel "Sym") "规则成立, 因为如果对于某些良类型的项" $M "和" $N "有" (&= $db:M $db:N)
       ", 那么也有" (&= $db:N $db:M) ". "
       (Note "较真的人可能想知道, 我们怎么知道这里的" $M "和" $N "是良类型的, 毕竟" (RLabel "Sym")
             "的前提里只有" (&equiv $M $N) ". 事实证明" $equiv:id "满足以下性质: 如果"
             (G!- (&: (&equiv $M $N) $A)) ", 那么" (G!- (&: $M $A)) "且" (G!- (&: $N $A))
             ". 这个事实可以通过对" (G!- (&: (&equiv $M $N) $A)) "的推导进行归纳来确立, 我们就不多说了. 在"
             $equiv:id "的整个定义中维持这个良类型性不变量的一种更巧妙的方式, 是让良类型性成为判断"
             (G!- (&: (&equiv $M $N) $A)) "的一个" (Em "预设") " (presupposition) " (Cites 27) "."))
    (P "第(2)组中的规则也相对容易. 在每种情况下, 证明都归结为表明态射上的某个给定的运算尊重相等性. 例如, 规则"
       (RLabel "Cong-Pair") "归结为以下这个为真的陈述: 如果" (&= $db:M (deno $M^)) "且"
       (&= $db:N (deno $N^)) ", 那么" (&= (tupa0 $db:M $db:N) (tupa0 (deno $M^) (deno $N^)))
       ". 其他情况同样直接.")
    (P "第(3)组中的规则可由范畴论积的定义得出. 定律" $beta_1 "归结为表明"
       (&= (&compose $pi_1 (tupa0 $db:M $db:N)) $db:M) ". 定律" $beta_2 "是类似的.")
    (P "第(4)组中的规则可由范畴论积和终对象的定义得出. 首先, 定律" $eta_Unit
       "可由任意两个到终对象的态射相等这一事实得出. 定律" $eta_* "归结为表明, 对于任意的态射"
       (func $db:M $db:Γ (&c* $db:A $db:B)) ", 都有"
       (&= $db:M (tupa0 (&compose $pi_1 $db:M) (&compose $pi_2 $db:M)))
       ". 这可由一个唯一性论证得出. 根据定义, " (tupa0 (&compose $pi_1 $db:M) (&compose $pi_2 $db:M))
       "是满足" (&= (&compose $pi_1 $f) (&compose $pi_1 $db:M)) "和"
       (&= (&compose $pi_2 $f) (&compose $pi_2 $db:M)) "的唯一态射" $f ". "
       (TNote "原文第二个等式的右边写作" (&compose $pi_2 $db:N) ", 应为笔误.")
       "但是" $db:M "也满足同样的性质. 因此"
       (&= $db:M $f (tupa0 (&compose $pi_1 $db:M) (&compose $pi_2 $db:M))) ".")
    (P "剩下的只有" (RLabel "Let-Sub") -- "陈述let绑定等价于替换的规则. "
       "验证这条规则归结为证明以下引理:")
    ((Env "引理" "5.0.2" (list (Q "let即替换")))
     "对于所有的上下文" Γ ", 类型" (&cm $A $B) "以及项" $M "和" $N ", 如果" (G!- (&: $M $A)) "且"
     (G!- $x:A (&: $N $B)) ", 那么" (&= (deno (Sub $N)) (&compose $db:N $id:M)) ".")
    (P "这个引理本质上将" (Q "把" $M "替换到" $N "中") "这一语法操作与" (Q "将态射" $db:N "与" $id:M "复合")
       "这一语义操作联系了起来.")
    (P "这里可以尝试的一个自然的证明策略是对" $N " (的定型推导) 进行归纳, 因为替换操作" (Sub $N)
       "就是在其上递归定义的. 但是这种方法会遇到一个问题: 所得到的归纳假设不够强. 有问题的情况是"
       (&= $N (@Let $x^ $N_1 $N_2)) "时. 在这种情况下, 我们有"
       (Ol (Li "对于某个类型" $A^ ", 有" (G!- $x:A (&: $N_1 $A^)))
           (Li (G!- $x:A $x^:A^ (&: $N_2 $B))))
       "而目标是证明"
       (MBN "5.16" (&= (deno (Sub (@Let $x^ $N_1 $N_2)))
                       (&compose (deno (Let $x^ $N_1 $N_2)) $id:M)) ".")
       "根据替换的定义, 我们有"
       (MB (&= (Sub (@Let $x^ $N_1 $N_2)) (@Let $x^ (Sub $N_1) (Sub $N_2))) ".")
       "乍看之下, 这个等式似乎完全可以由上述假设证明, "
       (Note "你现在已经走完了" $T501 "的证明的三分之二.")
       "只要将归纳假设应用于项" (Sub $N_1) "和" (Sub $N_2)
       ", 然后进行一些代数操作即可. 但仔细一看就会发现, " (Sub $N_2)
       "实际上并不符合应用归纳假设所要求的形状. 这是因为我们的归纳假设只适用于将" $M
       "替换到在上下文" (&cm Γ $x:A) "中良类型的项里. 而另一方面, " (Sub $N_2) "是将"
       (G!- (&: $M $A)) "替换到" (G!- $x:A (Clr "red" $x^:A^) (&: $N_2 $B))
       "之中. 定型上下文中这个额外的红色条目与我们的归纳假设的形状不匹配.")
    (P "这里发生的事情是, " $L502 "的陈述只适用于具有形式" (Sub $N) "的项, 其中" $x "是用来给" $N
       "定型的上下文中最右边的变量. 但是在执行替换" (Sub $N) "时, 由于let绑定的存在, 我们会递归地将" $M
       "替换到" $x (Em "不再") "是最右边的变量的子项之中. "
       "因此, 替换函数的递归结构与我们的归纳论证的形状之间存在着不匹配.")
    (P "我们可以通过将" $L502 "加强为以下陈述来补救, 它适用于" $x "可以出现在上下文中任何位置的项" (Sub $N) ".")
    ((Env "引理" "5.0.3" (list "加强" $L502))
     "对于所有的上下文" Γ "和" Δ ", 类型" $A ", 以及项" $M "和" $N ", 如果" (G!- (&: $M $A)) "且"
     (!- $ΓxAΔ (&: $N $B)) ", 那么" (&= (deno (Sub $N)) (&compose $db:N $sub)) ".")
    (P $L503 "的陈述需要一些澄清.")
    (P "首先, 它涉及态射" (Func (deno (&cm Γ Δ)) $pi_Γ $db:Γ) "和" (Func (deno (&cm Γ Δ)) $pi_Δ $db:Δ)
       ". 这些态射由以下事实定义, 该事实可以通过对" Δ "进行归纳来证明: 对于所有的" Γ "和" Δ ", "
       (deno (&cm Γ Δ)) "都是" $db:Γ "和" $db:Δ "的积. 态射" $pi_Γ "和" $pi_Δ "就是从这个积出发的投影.")
    (P "其次, 我们使用了一个三元尖括号运算符来形成态射" $sub
       ". 这个记号的合理性由以下事实保证, 该事实也可以通过对" Δ "进行归纳来证明: 对于所有的" Γ ", " $A "和" Δ ", "
       (deno $ΓxAΔ) "都是" $db:Γ ", " $db:A "和" $db:Δ
       "的三元积. 于是, 三元尖括号就表示由这个三元积的泛性质给出的唯一态射.")
    (P "我们现在已经准备好证明" $L503 "了.")
    (Proof #:name (Span $L503 "的证明")
     "对" (!- $ΓxAΔ (&: $N $B)) "的推导进行归纳. "
     (TNote "原文此处的类型写作" $A ", 应为笔误.")
     "我们从最棘手的情况开始:"
     (Ul
      (Li "设对于某个" (!- $ΓxAΔ (&: $N_1 $A^)) "和某个" (!- $ΓxAΔ $x^:A^ (&: $N_2 $B)) "有"
          (&= $N (@Let $x^ $N_1 $N_2)) ". 那么, 所要的等式的左边和右边都化简为同一个表达式. 一方面, 我们有"
          (let* ((idΓΔ (Id (deno (&cm Γ Δ))))
                 (tri (tupa0 $pi_Γ $M:pi_Γ $pi_Δx^A^)))
            (MB (set-attr*
                (deriv^0
                 (deno (Sub (@Let $x^ $N_1 $N_2)))
                 $= (deno (Let $x^ (Sub $N_1) (Sub $N_2)))
                 $= (&compose (deno (Sub $N_2)) (tupa0 idΓΔ (deno (Sub $N_1))))
                 $=IH (&compose (@compose $db:N_2 tri) (tupa0 idΓΔ (deno (Sub $N_1))))
                 $=IH (&compose (@compose $db:N_2 tri) $p)
                 $ (Ind 1 (Txt "其中&nbsp;") (&= $p (tupa0 idΓΔ (&compose $db:N_1 $sub))))
                 $= (&compose $db:N_2 (tupa0 (&compose $pi_Γ $p) (&compose $db:M $pi_Γ $p)
                                             (&compose $pi_Δx^A^ $p)))
                 $= (&compose $db:N_2 (tupa0 $pi_Γ $M:pi_Γ (&compose $pi_Δx^A^ $p)))
                 $= (&compose $db:N_2 (tupa0 $pi_Γ $M:pi_Γ
                                             (tupa0 $pi_Δ (&compose $db:N_1 $sub)))))
                'rowspacing "0.7em")))
          (TNote "原文在这段推导中有几处笔误: 第三行的" (Id (deno (&cm Γ Δ))) "写作" (_ $pi (deno $ΓxAΔ))
                 ", 第四行和" $p "的定义中的" (Id (deno (&cm Γ Δ))) "写作" (Id (deno $ΓxAΔ)) ", 倒数第三行的" $A^ "写作"
                 (^ $A (: $prime $prime)) ", 最后一行的括号不配对.")
          "而另一方面, 我们有"
          (MB (deriv^
               (&compose (deno (Let $x^ $N_1 $N_2)) $sub)
               (&compose $db:N_2 (tupa0 (Id (deno $ΓxAΔ)) $db:N_1) $sub)
               (&compose $db:N_2 (tupa0 $sub (&compose $db:N_1 $sub)))))
          "这两个态射的相等归结为"
          (MB (tupa0 $pi_Γ $M:pi_Γ (tupa0 $pi_Δ (&compose $db:N_1 $sub))))
          "和"
          (MB (tupa0 $sub (&compose $db:N_1 $sub)))
          "的相等. 这个等式可由一个唯一性论证得出: 这两个态射都是满足以下四条性质的唯一的"
          (func $f (deno (&cm Γ Δ)) (deno (&cm $ΓxAΔ $x^:A^))) ":"
          (Ol (Li (&= (&compose $pi_Γ $f) $pi_Γ))
              (Li (&= (&compose (_ $pi $db:A) $f) $M:pi_Γ))
              (Li (&= (&compose $pi_Δ $f) $pi_Δ) " "
                  (TNote "原文的右边写作" (&compose $db:M $pi_Δ) ", 应为笔误."))
              (Li (&= (&compose (_ $pi (deno $A^)) $f) (&compose $db:N_1 $sub))))
          "这就完成了" (&= $N (@Let $x^ $N_1 $N_2)) "这一情况的证明."))
     "其他情况要容易得多."
     (Ul
      (Li "设" (&= $N $unit) ". 那么"
          (MB (deriv (deno (Sub $unit))
                     (&= (deno $unit) $unit (&compose $unit $sub))
                     (&compose (deno $unit) $sub))))
      (Li "设对于某个" (!- $ΓxAΔ (Fst $N^)) "有" (&= $N (Fst $N^)) ". 那么"
          (MB (deriv0 (deno (Sub (@ (Fst $N^))))
                      $= (&= (deno (Fst (@ (Sub $N^)))) (&compose $pi_1 (deno (Sub $N^))))
                      $=IH (&compose $pi_1 (deno $N^) $sub)
                      $= (&compose (deno (Fst $N^)) $sub))))
      (Li (&= $N (Snd $N^)) "的情况是类似的.")
      (Li "设对于某些满足" (&= $B (&c* $B_1 $B_2)) ", " (!- $ΓxAΔ (&: $N_1 $B_1)) "和"
          (!- $ΓxAΔ (&: $N_2 $B_2)) "的" (&cm $B $N_1 $N_2) "有" (&= $N (Cons $N_1 $N_2)) ". 那么"
          (MB (deriv^0
               (deno (Sub (Cons $N_1 $N_2)))
               $= (deno (Cons (Sub $N_1) (Sub $N_2)))
               $= (tupa0 (deno (Sub $N_1)) (deno (Sub $N_2)))
               $=IH (: (tupa0 (&compose $db:N_1 $p) (&compose $db:N_2 $p))
                       (Side "其中&nbsp;")
                       (&= $p (tupa0 $pi_Γ (&compose (deno (G!- (&: $M $A))) $pi_Γ) $pi_Δ)))
               $= (&compose (tupa0 $db:N_1 $db:N_2) $p)
               $= (&compose (deno (Cons $N_1 $N_2)) $p))))
      (Li "设" (&= $N $x) ". 对于这种情况, 明确写出解释一个项时所处的定型上下文以消除歧义, 会很有帮助:"
          (MB (deriv^0
               (deno (!- Γ Δ (&: (Sub $x) $A)))
               $= (deno (!- Γ Δ (&: $M $A)))
               $=* (&compose (deno (G!- (&: $M $A))) $pi_Γ)
               $= (&compose $pi_x $sub)))
          "标有" (@ $ast) "的步骤可以作为一个单独的引理, 通过对定型推导进行归纳来证明.")
      (Li "设对于某个满足" (!- $ΓxAΔ $x^:A^) "的" (&!= $x^ $x) "有" (&= $N $x^) ". 那么"
          (MB (deriv^
               (deno (!- Γ Δ (&: (Sub $x^) $A^)))
               (deno (!- Γ Δ $x^:A^))
               (_ $pi $x^)
               (&compose (deno (!- $ΓxAΔ $x^:A^)) $sub)))))
     "这就结束了归纳, 完成了" $L503 "的证明.")
    $L502 "现在可以作为推论得出, 只需设" (&= Δ $emptyCtx) ". 这又确立了等式规则" (RLabel "Let-Sub")
    "的有效性, 从而完成了" $Calc "的所有等式公理的解释, 因此也就结束了" $T501 "的证明. "
    (Note "你没听错" -- $T501 "证完了. 你自由了! 能走到这里, 干得漂亮."))
   (H3. #:id "sec-5.1" "在内语言中工作")
   (P "呼! 这证明可真够长的. 你可能会想: 花了这么多精力来证明" $T501 ", 我们得到了什么? 从PL的视角来看, "
      $T501 "并不是特别令人激动" -- $Calc "是一个玩具编程语言. 但是, " $T501
      "对于做范畴论来说极有帮助. 这是因为它提供了一种方便的语言, 可以用来处理任意一个具有有限积的范畴.")
   (P "让我们来看一个例子. 回忆一下自然数的因子格" (tu0 $NN $pre:id) ", 其中添加了一个终对象 (数字" $0
      "). 我们之前证明了这个范畴具有积, 并且这些积可以被解释为最大公约数. 因此, " $T501
      "适用于这个范畴, 而我们可以用它来证明以下关于最大公约数的看似非平凡的事实:")
   ((Env "命题" "5.1.1")
    "令" (&cm $X $Y $Z) "是自然数. 那么, " (appl $gcd (appl $gcd $X $Y) $Z) "整除" (appl $gcd $Y $Z) ".")
   (Proof
    "回忆一下, 在这个范畴中, " (appl $gcd $X $Y) "是范畴论积" $X*Y
    ", 而整除性对应于态射的存在. 因此, 证明策略是使用" $T501 "来证明具有正确类型的态射的存在."
    (P "首先, 我们需要一种在" $Calc "中谈论范畴的任意对象的方式. 为此, 我们用对应于范畴中三个任意对象的类型形成子来扩展"
       $Calc "类型的语法:"
       (MB (&::= $A (Alt $..c $X $Y $Z))))
    (P "然后, 我们定义这三个新类型的指称为" (&cm (&= (deno $X) $X) (&= (deno $Y) $Y) (&= (deno $Z) $Z))
       ". 现在, 证明就相当于使用" $T501 "来表明存在一个态射" (&-> $XYZ $Y*Z) ", "
       (TNote "原文此处的陪域写作" (tu0 $Y $Z) ", 应为笔误.")
       "这意味着我们必须给出一个类型为" (&-> $XYZ $Y*Z)
       "的项. 如果你曾用函数式编程语言编过程, 那么这样的项很容易找到:"
       (MB (!- (&: $p $XYZ) (&: (Cons (Snd (@ (Fst $p))) (Snd $p)) $Y*Z)))
       (TNote "原文此处的第一个分量写作" (Fst (@ (Snd $p))) ", 应为笔误."))
    "这就完成了证明.")
   (P "直觉上, " $T501 "允许我们像在函数式程序中熟悉的那样对范畴论积进行推理: "
      "我们可以从中投影, 将它们与其他投影复合, 等等. "
      "这个定理的一个更精细的应用, 是使用" $Calc "的等式理论来确立某些态射的相等:")
   ((Env "命题" "5.1.2")
    "令" $CCCC "是一个具有积的范畴. 那么, 对于" $CCCC "的任意对象" (&cm $X $Y) ", 都有" (&cong $X*Y $Y*X) ".")
   (Proof
    "以下论证对于范畴" $CCCC "中对象" $X "和" $Y "的任意选择都成立. 对于每个这样的序对, 用新的基类型扩展"
    $Calc "类型的语法:"
    (MB (&::= $A (Alt $..c $X:pl $Y:pl)) ".")
    "将这些新类型解释为范畴" $CCCC "的对象" $X "和" $Y ":"
    (MB (eqn* ((deno $X:pl) $= $X)
              ((deno $Y:pl) $= $Y)))
    "现在, 通过" (&:= $M (Cons (Snd $p) (Fst $p))) "定义" (!- (&: $p $X*Y:pl) (&: $M $Y*X:pl))
    ", 并类似地通过" (&:= $N (Cons (Snd $q) (Fst $q))) "定义" (!- (&: $q $Y*X:pl) (&: $N $X*Y:pl))
    ". 根据" $T501 ", 我们有态射" (func $db:M $X*Y $Y*X) "和" (func $db:N $Y*X $X*Y)
    ". 那么, 简单的等式推理表明"
    (EqnsN (list "5.17" (&: $p $X*Y:pl) $vdash (&: (&equiv (Subst $N $M $q) $p) $X*Y:pl))
           (list "5.18" (&: $q $Y*X:pl) $vdash (&: (&equiv (Subst $M $N $p) $q) $Y*X:pl)))
    "根据" $T501 ", 这蕴涵" (&= (&compose $db:N $db:M) (Id $X*Y)) "和"
    (&= (&compose $db:M $db:N) (Id $Y*X)) ", 而这正是证明" (&cong $X*Y $Y*X) "所需要的. "
    (Note "熟悉Curry-Howard对应的人可能会在这里注意到一些东西: 内语言中的等式就是模型范畴中等式的证明, "
          "所以证明模型范畴中的等式感觉就像是在操纵证明项."))
   (P "这种证明风格被笼统地称为" (Em "在范畴的内语言中工作")
      ". 你可能听说过范畴的其他内语言; 其中最著名的或许是弦图, 我们之后可能会回到它.")
   (P "在" (ERef "命题" "5.1.2") "的证明中, 我们用新的基类型" $X:pl "和" $Y:pl "扩展了" $Calc
      ", 以建模范畴" $CCCC "的对象" $X "和" $Y ". 通过进一步的扩展, 我们可以让" $Calc "能够访问" $CCCC
      "中的其他对象. 将这个想法推到极致, 我们可以用" $CCCC "中的" (Em "所有") "对象以及所有态射来扩展" $Calc
      ". 对" $Calc "的这种扩展称为" $CCCC "的" (B "内语言") ", 而在其中编程则称为"
      (Q "在" $CCCC "内部工作") ".")
   ((Def "14" "有限积的内语言")
    "令" $CCCC "是一个具有有限积的范畴. " $CCCC "的" (B "内语言") "是" $Calc "的语法扩展, 它添加了以下内容:"
    (Ul (Li "对于" $CCCC "的每个对象" $X ", 一个原始类型" $X:pl ".")
        (Li "对于每个态射" (Func $X $f $Y) ", 一个项形成子" (app $f:pl $M) ", 其定型规则为:"
            (MB (&rule (G!- (&: $M $X:pl)) (G!- (&: (app $f:pl $M) $Y:pl)))))
        (Li "对于" $CCCC "的每个对象" $X ", 一条等式定律:"
            (MB (&rule (G!- (&: $M $X:pl)) (G!- (&: (&equiv (app $id:pl $M) $M) $X:pl))))
            "这里" $id:pl "表示对应于" (Id $X) "的项形成子.")
        (Li "对于" $CCCC "中所有满足" (&= (&compose $f $g) $h) "的态射" (func $f $Y $Z) ", " (func $g $X $Y) "和"
            (func $h $X $Z) ", 一条等式定律:"
            (MB (&rule (G!- (&: $M $X:pl))
                       (G!- (&: (&equiv (app $f:pl (app $g:pl $M)) (app $h:pl $M)) $Z:pl)))))))
   ((Env "命题" "5.1.3")
    "任何具有有限积的范畴" $CCCC "都以显然的方式成为其自身的内语言的模型.")
   (P "正是内语言在形式上使得范畴表现得像PL的" (Q "元语言") ". 元语言的特性对应于额外的结构: "
      "随着课程的推进, 我们会遇到一些泛构造, 它们建模了更丰富的语言, "
      "其特性包括记录, 模式匹配与结构递归, 高阶函数, 以及精化类型.")
   (H3. #:id "sec-5.2" "CCC是简单类型lambda演算的模型")
   (P "笛卡尔闭范畴提供了我们解释简单类型lambda演算程序所需要的全部结构. 回忆一下语言" $stlc ":"
      (MBL (: (Mo "(") $stlc (Mo ")"))
           (Gram (list (&cm $A $B) $::= (Alt $Unit $A*B (&-> $A $B)))
                 (list (&cm $M $N) $::=
                       (Alt $unit (Cons $M $N) (Fst $M) (Snd $M) (Lam $x $M) (App $M $N) $x)))))
   (P "我们在笛卡尔闭范畴" $CCCC "中给出" $stlc "的以下解释. 首先, 我们解释类型:"
      (MB (eqn* ((deno $Unit) $= $One)
                ((deno $A*B) $= (&c* $db:A $db:B))
                ((deno (&-> $A $B)) $= (^ $db:B $db:A)))))
   (P "然后, 我们将项解释为态射:"
      (MB (eqn* ((deno $unit) $= $unit)
                ((deno (Fst $M)) $= (&compose $pi_1 $db:M))
                ((deno (Snd $M)) $= (&compose $pi_2 $db:M))
                ((deno (Cons $M $N)) $= (tupa0 $db:M $db:N))
                ((deno $x) $= $pi_x)
                ((deno (Lam $x $M)) $= (split2 $lambda $db:M))
                ((deno (App $M $N)) $= (&compose $app:m (tupa0 $db:M $db:N))))))
   (P "这些态射满足简单类型lambda演算的等式理论:")
   ((Env "定理" "5.2.1")
    "每个笛卡尔闭范畴都是简单类型lambda演算的一个模型.")
   (P "我们就不拿细节来烦你了; 如果好奇, 可以查阅一些标准的参考文献 " (Cites 20 9) ".")
   (H2. #:id "ch-6" "Yoneda I: 内部与外部")
   (P "本章标志着一段漫长旅程的开始, 旅程的终点是Yoneda引理的陈述和证明. "
      "与范畴论中的任何重要概念一样, Yoneda引理可以通过多种视角来理解. "
      "在这份讲义中, 我们将探索一个感觉与PL最相关的特定视角: Yoneda引理是一种将"
      (Q "内部") "与" (Q "外部") "联系起来的手段.")
   (P "例如, 考虑积的情况. 在前面的章节中, 我们已经给出了范畴论标准教科书中最常见的积的定义. "
      "这个定义具有一种" (Q "内部") "的特征, 因为它纯粹用" $CCCC (Em "内部") "的其他对象和态射来定义范畴" $CCCC "中的积.")
   (P "但还有另一种定义积的方式. 回想一下" $T501 ", 它展示了如何在任意一个具有有限积的范畴" $CCCC
      "中解释一个简单的编程语言. " $T501 "的证明给出了一个在" $CCCC "中解释编程语言的每种判断的配方. "
      "按照这个配方, 每条定型规则都变成了" (Em "态射上的函数") ". 例如, 投影出序对的第一个分量的定型规则"
      (MB (Rule "T-Fst" (G!- (&: $M $A*B)) (G!- (&: (Fst $M) $A))))
      "被解释为一个函数"
      (MB (&--> (cur0 (: (Mtext "从") $db:Γ (Mtext "到") (deno $A*B) (Mtext "的态射")))
                (cur0 (: (Mtext "从") $db:Γ (Mtext "到") $db:A (Mtext "的态射")))) ",")
      "即将" $db:M "的解释送至" (deno (Fst $M)) "的解释的函数.")
   (P "事实证明, 我们可以将这个配方提升为积的一个" (Em "定义") ". 与教科书中用" $CCCC
      "的对象和态射给出的定义不同, 这个定义用态射的" (Em "集合") "之间的" (Em "函数")
      "来刻画积. 这赋予了它一种" (Q "外部") "的特征, 因为它用生活在" $CCCC (Em "外部")
      "的集合论对象 (集合与函数) 来定义积.")
   (P "首先, 我们必须精确说明, 这种用态射上的函数来定义积的" (Q "外部") "定义是什么意思. 为了形式化"
      (Q "态射之间的映射") "这个想法, 有以下这个我们已经推迟了很久的定义会很有用.")
   ((Def "15" "hom集")
    "令" $X "和" $Y "是范畴" $CCCC "的对象. " $CCCC "在" $X "和" $Y "处的" (Em "hom集") ", 记作" (Hm $X $Y)
    ", 是从" $X "到" $Y "的态射的集合:"
    (MB (&:= (Hm $X $Y) (setI $f (&cm (&= (app $dom $f) $X) (&= (app $cod $f) $Y)))) "."))
   (P (Note (Q "hom") "这个词是" (Q "homomorphism (同态)")
            "的缩写, 而hom集这个名称来自以下事实: 最初激发范畴概念的许多例子中, 态射都是代数结构之间的同态.")
      "例如,"
      (Ul (Li "在有限集合与集合函数的范畴" $FinSet "中, hom集" (appl $FinSet (setE $a $b) (setE $1 $2 $3))
              "是从" (setE $a $b) "到" (setE $1 $2 $3) "的所有函数的集合.")
          (Li "hom集可以为空. 在整除范畴" (tu0 $NN $pre:id) "中, hom集" (&= (appl $NN $3 $4) $empty:set)
              ", 而" (&= (appl $NN $3 $6) (setE $top)) "."))
      "这个定义让我们能够正式地陈述, 像" (RLabel "T-Fst") "这样的推理规则指称一个从态射到态射的函数, 是什么意思. 我们说"
      (RLabel "T-Fst") "的解释是一族函数" (_ (@ (_ $Fst Γ)) (∈ Γ $CCCC)) ", 由周遭的上下文" Γ "索引, 其类型如下:"
      (MB (func (_ $Fst Γ) (Hm Γ $A*B) (Hm Γ $A)))
      "我们可以将这族函数可视化如下:"
      (Div #:attr* '((id "eq-6.1"))
           (CD 520 265
               `((g1 . ,(N 50 35 (Clr "red" Γ_1))) (g2 . ,(N 50 115 (Clr "blue" Γ_2)))
                 (g3 . ,(N 50 195 (Clr "darkorange" Γ_3))) (d . ,(N 50 245 $..h))
                 (p . ,(N 192 115 $A*B)) (a . ,(N 332 195 $A)) (n . ,(N 480 130 "(6.1)")))
               (Draw (CArrow "red" 68 46 164 101) (:math 122 63 #:color "red" $f)
                     (CArrow "red" 70 35 328 180 300 40) (:math 262 60 #:color "red" $f^)
                     (CArrow "blue" 70 115 160 115) (:math 115 103 #:color "blue" $g)
                     (CArrow "blue" 70 123 314 189) (:math 228 151 #:color "blue" $g^)
                     (CArrow "darkorange" 68 184 164 129) (:math 92 154 #:color "darkorange" $h)
                     (CArrow "darkorange" 70 195 314 195) (:math 190 208 #:color "darkorange" $h^))))
      "作为使用这个函数的一个例子, 我们有" (&= (Fst_ Γ_1 $f) $f^) ".")
   (P "除了上面所示的基本类型以外, 我们还将要求" $Fst "关于" Γ "是" (Em "自然的") ". 直觉上, 这意味着" $Fst
      "在某种意义上" (Q "关于" Γ "是多态的") ". 正如System F中的多态函数对于它们所多态的类型变量尊重"
      (Q "表示的改变") " " (Cites 32) ", 我们将要求函数族" (_ (@ (_ $Fst Γ)) (∈ Γ (app $Ob $CCCC))) "尊重"
      (Q Γ "的改变") ". 具体来说, 这意味着如果上图所示的任何输入" $f "通过某个态射" (func $s Γ^ Γ) "被改变为"
      (&compose $f $s) ", 那么" (Fst_ Γ $f) "必须也通过" $s "被改变为" (Fst_ Γ^ (&compose $f $s))
      ". 正式地说, 以下" (Em "自然性条件") "必须对于任何这样的" $f "和" $s "成立: "
      (Note "我们把自然性的正式的抽象定义留到以后.")
      (MB (&= (&compose (Fst_ Γ $f) $s) (Fst_ Γ^ (&compose $f $s))))
      "对这个条件的另一种直觉来自以下要求: 编程语言的解释应该" (Em "在替换下稳定") ". 例如, 我们知道" (Fst $M)
      "在某个 (可能是多路的) 替换" $s "下是不变的:"
      (MB (&equiv (: (@ (Fst $M)) (bra0 $s)) (Fst (@ $M (bra0 $s)))))
      "这个程序等式直接对应于上面给出的自然性条件.")
   (P "将上述分析应用于定型规则" (RLabel "T-Snd") ", 就给出了一个提取序对第二个分量的类似函数:"
      (MB (Lines (: (&rule (G!- (&: $M $A*B)) (G!- (&: (Snd $M) $B))) $squig
                    (func (_ $Snd Γ) (Hm Γ $A*B) (Hm Γ $B)))
                 (: (Mtext "使得&nbsp;")
                    (&cm (: $forall (func $s Γ^ Γ))
                         (&= (&compose (Snd_ Γ $f) $s) (Snd_ Γ^ (&compose $f $s)))))))
      "形成序对的规则" (RLabel "T-Pair") "变成了这样一个函数, 它接受两个态射, 并将它们捆绑在一起, 成为一个到积的态射:"
      (MB (Lines (: (&rule (G!- (&: $M $A)) (G!- (&: $N $B)) (G!- (&: (Cons $M $N) $A*B))) $squig
                    (func (_ $Pair Γ) (&c* (Hm Γ $A) (Hm Γ $B)) (Hm Γ $A*B)))
                 (: (Mtext "使得&nbsp;")
                    (&cm (: $forall (func $s Γ^ Γ))
                         (&= (&compose (Pair_ Γ $f $g) $s)
                             (Pair_ Γ^ (&compose $f $s) (&compose $g $s)))))))
      (TNote "原文在以上两处的等式右边写作" (_ $Snd Γ) "和" (_ $Pair Γ) ", 应为笔误.")
      "最后, " $beta "律和" $eta "律变成了函数" $Fst ", " $Snd "和" $Pair "的嵌套应用之间的等式."
      (MB (Tab #:attr* '((columnspacing "1.5em") (rowspacing "0.6em")) "right center left"
               (list (&rule (G!- (&: $M $A)) (G!- (&: $N $B)) (G!- (&equiv (Fst (Cons $M $N)) $M)))
                     $squig (&= (Fst_ Γ (Pair_ Γ $f $g)) $f))
               (list (&rule (G!- (&: $M $A)) (G!- (&: $N $B)) (G!- (&equiv (Snd (Cons $M $N)) $N)))
                     $squig (&= (Snd_ Γ (Pair_ Γ $f $g)) $g))
               (list (&rule (G!- (&: $M $A*B)) (G!- (&equiv $M (Cons (Fst $M) (Snd $M)))))
                     $squig (&= (Pair_ Γ (Fst_ Γ $f) (Snd_ Γ $f)) $f))))
      (TNote "原文在最后一条规则的结论末尾多出了" (: $equiv:id $N) ", 应为笔误.")
      "将所有这些约束打包成一个定义: "
      (Note "我们选择将这个概念命名为" (Q "PL-积") ", 因为它是由编程语言中积类型的定型规则推导而来的."))
   ((Def "16" "PL-积")
    "令" $A "和" $B "是范畴" $CCCC "的对象. " $A "和" $B "的一个" (Em "PL-积") "由以下内容构成:"
    (Ul (Li "一个对象" $A*B)
        (Li $CCCC "-索引函数:"
            (MB (Tab "right center left"
                     (list (_ $Fst Γ) $: (&-> (Hm Γ $A*B) (Hm Γ $A)))
                     (list (_ $Snd Γ) $: (&-> (Hm Γ $A*B) (Hm Γ $B)))
                     (list (_ $Pair Γ) $: (&-> (&c* (Hm Γ $A) (Hm Γ $B)) (Hm Γ $A*B)))))))
    "满足成为" $CCCC "-索引函数所必需的性质, 即:"
    (let ((all1 (: (Mtext "对于所有&nbsp;") (Func Γ $f $A*B)))
          (all2 (: (Mtext "对于所有&nbsp;") (Func Γ $f $A) (Mtext "&nbsp;和&nbsp;") (Func Γ $g $B)))
          (sp '((columnspacing "0.5em 0.5em 2em"))))
      (Ul (Li $Fst ", " $Snd "和" $Pair (Q "尊重替换") ": 对于所有" (Func Γ^ $s Γ) ","
              (MB (Tab #:attr* sp "right center left left"
                       (list (&compose (Fst_ Γ $f) $s) $= (Fst_ Γ^ (&compose $f $s)) all1)
                       (list (&compose (Snd_ Γ $f) $s) $= (Snd_ Γ^ (&compose $f $s)) all1)
                       (list (&compose (Pair_ Γ $f $g) $s) $=
                             (Pair_ Γ^ (&compose $f $s) (&compose $g $s)) all2))))
          (Li $beta "律和" $eta "律的类似物成立:"
              (MB (Tab #:attr* sp "right center left left"
                       (list (Fst_ Γ (Pair_ Γ $f $g)) $= $f all2)
                       (list (Snd_ Γ (Pair_ Γ $f $g)) $= $g all2)
                       (list (Pair_ Γ (Fst_ Γ $f) (Snd_ Γ $f)) $= $f all1)))))))
   (P "现在我们可以陈述一个重要的定理.")
   ((Env "定理" "6.0.1")
    "PL-积与普通的积等价.")
   (P "这个定理分解为多个部分."
      (Ol (Li "每个PL-积都可以变成一个范畴论积.")
          (Li "每个范畴论积都可以变成一个PL-积.")
          (Li "构造(1)和(2)往返一趟得到恒等."))
      "证明将分别处理每个部分.")
   ((Env "构造" "6.0.2")
    $A "和" $B "的每个PL-积都可以变成一个范畴论积. "
    (Note "一般来说, 我们会用" (Q "构造") "一词来表示证明细节在之后会用到的引理. 在这种情况下, "
          "我们之后将需要PL-积如何变成范畴论积的精确定义, 以证明我们所做的两个构造往返一趟得到恒等."))
   (Proof
    "设你有" (tu0 $A*B (_ $Fst Γ) (_ $Snd Γ) (_ $Pair Γ)) ". 记住, " (_ $Fst Γ)
    " (以及所有这些其他函数) 表现得像多态函数, 而我们需要找到一个像这样的图:"
    (CD 240 105
        `((p . ,(N 120 18 $A*B)) (a . ,(N 25 85 $A #:w 22)) (b . ,(N 215 85 $B #:w 22)))
        (E 'p 'a $fst:m #:side 1 #:d 18) (E 'p 'b $snd:m #:d 18))
    (P "我们如何得到态射" $fst:m "? 关键在于" $Fst "关于" Γ "是多态的, 所以我们可以在那里代入" $A*B
       ", 以得到具有所需类型的东西:"
       (MB (func (_ $Fst $A*B) (Hm $A*B $A*B) (Hm $A*B $A)))
       "现在我们需要得到一个具有" $fst:m "所需的类型的态射. 从这里开始, 我们可以玩" (Q "类型俄罗斯方块")
       ": 我们用一个满足类型约束的态射来调用" (_ $Fst $A*B) ", 也就是恒等态射!"
       (MB (: (Fst_ $A*B $idAB) $=: $fst:m))
       "我们可以做同样的事情来得到态射" $snd:m "."
       (MB (: (Snd_ $A*B $idAB) $=: $snd:m)))
    (P "现在的问题是: 这是否满足积的泛性质?")
    (P "首先, 让我们证明存在一个" $h "使得下图交换:"
       (CD 280 180
           `((c . ,(N 140 15 $C #:w 20)) (p . ,(N 140 90 $A*B #:w 48))
             (a . ,(N 30 160 $A #:w 20)) (b . ,(N 250 160 $B #:w 20)))
           (E 'c 'p $h #:d 10)
           (E 'p 'a $fst:m #:side 1 #:d 16) (E 'p 'b $snd:m #:d 16)
           (Draw (:path "M 124 20 Q 40 45 31 144" #:arrow? #t) (:math 46 50 $f)
                 (:path "M 156 20 Q 240 45 249 144" #:arrow? #t) (:math 234 50 $g))))
    (P "我们可以在哪里找到" $h "呢? 我们可以令" (&= $h (Pair_ $C $f $g)) ".")
    (P "我们需要证明这个图交换. 左边的三角形交换, 这由以下等式论证得出:"
       (MB (Tab #:attr* '((columnspacing "0.5em 0.5em 2em")) "right center left left"
                (list (&compose $fst:m $h) $= (&compose (Fst_ $A*B $idAB) (Pair_ $C $f $g)) (Mtext "展开定义"))
                (list $ $= (Fst_ $C (&compose $idAB (Pair_ $C $f $g))) (: $Fst (Mtext "的自然性")))
                (list $ $= (Fst_ $C (Pair_ $C $f $g)) (Mtext "恒等律"))
                (list $ $= $f $beta)))
       "右边的三角形类似地交换.")
    (P "最后, 我们需要证明" (Pair_ $C $f $g) "是使得上图交换的唯一的" $h ". 为此, 我们使用" $eta "律. 设" $h^ "满足"
       (&= (&compose $fst:m $h^) $f) "和" (&= (&compose $snd:m $h^) $g) ". "
       (TNote "原文的这两个等式中的" $h^ "写作" $h ", 应为笔误.")
       "那么, 以下计算使用" $eta "律来确立" (&= $h^ $h) "."
       (let ((step (lambda (h) (Pair_ Γ (&compose (Fst_ $A*B $idAB) h) (&compose (Snd_ $A*B $idAB) h)))))
         (MB (Tab #:attr* '((columnspacing "0.5em 0.5em 2em")) "right center left left"
                  (list $h^ $= (Pair_ Γ (Fst_ Γ $h^) (Snd_ Γ $h^)) $eta)
                  (list $ $= (step $h^) (Mtext "替换"))
                  (list $ $= (Pair_ Γ (&compose $fst:m $h^) (&compose $snd:m $h^)) $)
                  (list $ $= (Pair_ Γ $f $g) (Mtext "假设"))
                  (list $ $= (Pair_ Γ (&compose $fst:m $h) (&compose $snd:m $h)) (Mtext "上面已证"))
                  (list $ $= (step $h) $)
                  (list $ $= (Pair_ Γ (Fst_ Γ $h) (Snd_ Γ $h)) (Mtext "替换"))
                  (list $ $= $h $eta))))
       (TNote "这段计算中的" Γ "就是上图中的" $C ".")))
   (P "我们也可以往另一个方向走: 通常的范畴论意义上的每个积都可以变成一个PL-积.")
   ((Env "构造" "6.0.3")
    "任何积都可以变成一个PL-积.")
   (Proof
    "前一个构造为如何做这个构造提供了一个强烈的提示. 给定一个积" (tu0 $A*B $fst:m $snd:m) ", 对于所有的态射"
    (Func Γ $f $A*B) ", 定义"
    (MB (eqn* ((Fst_ Γ $f) $= (&compose $fst:m $f))
              ((Snd_ Γ $f) $= (&compose $snd:m $f))))
    "而对于所有的态射" (Func Γ $f $A) "和" (Func Γ $g $B) ", 定义"
    (MB (&= (Pair_ Γ $f $g) (tupa0 $f $g)) ".")
    $Fst "和" $Snd "尊重替换这一事实归结为以下等式:"
    (MB (eqn* ((&compose (@compose $fst:m $f) $s) $= (&compose $fst:m (@compose $f $s)))
              ((&compose (@compose $snd:m $f) $s) $= (&compose $snd:m (@compose $f $s)))))
    $Pair "尊重替换这一事实归结为" (ERef "命题" "3.4.1") "."
    (P $beta "律可由等式" (&= (&compose $fst:m (tupa0 $f $g)) $f) "和"
       (&= (&compose $snd:m (tupa0 $f $g)) $g) "得出, 而" $eta "律可由" (tupa0 $f $g) "的唯一性性质得出."))
   (P "最后, 我们证明刚才描述的两个构造往返一趟得到恒等.")
   ((Env "命题" "6.0.4")
    (Ref-C "6.0.2") "和" (Ref-C "6.0.3") "是互逆的.")
   (Proof
    "我们证明两个往返都是恒等. 首先, 设有" $A "和" $B "的一个范畴论积, 因而有一个满足积的泛性质的元组"
    (tu0 $A*B $fst:m $snd:m) ". 应用" (Ref-C "6.0.3") "得到一个PL-积" (tu0 $A*B $Fst $Snd $Pair) ", 其中"
    (MB (eqn* ((Fst_ Γ $f) $= (&compose $fst:m $f))
              ((Snd_ Γ $f) $= (&compose $snd:m $f))
              ((Pair_ Γ $f $g) $= (tupa0 $f $g))))
    "接下来, 将" (Ref-C "6.0.2") "应用于这个PL-积, 得到一个元组" (tu0 $A*B $fst:m^ $snd:m^) ", 其中"
    (MB (eqn* ($fst:m^ $= (Fst_ $A*B $idAB))
              ($snd:m^ $= (Snd_ $A*B $idAB))))
    "现在的目标是证明" (&= $fst:m $fst:m^) "和" (&= $snd:m $snd:m^)
    ". 这可由直接的计算得出. 我们只展示" (&= $fst:m $fst:m^) "的证明; " $snd:m "的情况是类似的."
    (MB (deriv $fst:m^ (Fst_ $A*B $idAB) (&compose $fst:m $idAB) $fst:m))
    (TNote "原文最后两行中的" $fst:m "写作" (_ $fst:m $A*B) ", 应为笔误.")
    (P "现在来看另一个往返. 设有一个PL-积" (tu0 $A*B $Fst $Snd $Pair) ". 将" (Ref-C "6.0.2")
       "应用于这个PL-积, 得到积元组" (tu0 $A*B $fst:m $snd:m) ", 其中"
       (MB (eqn* ($fst:m $= (Fst_ $A*B $idAB))
                 ($snd:m $= (Snd_ $A*B $idAB))))
       "然后, 将" (Ref-C "6.0.3") "应用于这个积, 得到" (tu0 $A*B $Fst^ $Snd^ $Pair^) ", 其中"
       (MB (eqn* ((appl (_^ $Fst Γ $prime) $f) $= (&compose $fst:m $f))
                 ((appl (_^ $Snd Γ $prime) $f) $= (&compose $snd:m $f))
                 ((appl (_^ $Pair Γ $prime) $f $g) $= (tupa0 $f $g))))
       (TNote "原文这三个等式的左边漏掉了撇号.")
       "注意, 在最后一个等式中, " (tupa0 $f $g) "由" (Ref-C "6.0.2") "中确立的" (tu0 $A*B $fst:m $snd:m)
       "的泛性质保证存在.")
    (P "现在的目标是证明" (&= $Fst $Fst^) ", " (&= $Snd $Snd^) "和" (&= $Pair $Pair^)
       ". 根据函数外延性, 只需证明这些函数对于任意的对象" Γ "和从" Γ "出发的态射都相等. 首先, 我们有"
       (MB (&= (appl (_^ $Fst Γ $prime) $f) (&compose $fst:m $f)
               (&compose (Fst_ $A*B $idAB) $f) (Fst_ Γ $f)) ".")
       $Snd "的情况是类似的. 然后, 我们有"
       (MB (&= (appl (_^ $Pair Γ $prime) $f $g) (tupa0 $f $g)) $=! (Pair_ Γ $f $g) ".")
       "注意, 标有" (@ $!) "的等式可由以下事实得出: 在" (Ref-C "6.0.2") "的证明中, 使得涉及" $f "和" $g
       "的相关积图交换的唯一中介映射" $h "是用" $Pair "构建的. "
       (Note "不翻查" (Ref-C "6.0.2") "的证明也可以确立" (@ $!) ", 只需诉诸态射" (tupa0 $f $g) "的唯一性性质.")))
   ))
