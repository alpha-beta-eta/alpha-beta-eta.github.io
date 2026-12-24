#lang racket
(provide sts_p4)
(require "sts_defs.rkt")
;local notation
(define Σ^ (&prime Σ))
(define $Heap (Rm "Heap"))
(define $Inv (It "Inv"))
(define $State (It "State"))
(define $World (Rm "World"))
(define $CVal (It "CVal"))
(define $++ (Mo "++"))
(define $sup:ext (Mo "&#x2292;"))
(define (Ext W1 . W*) (apply (make-infix $sup:ext 'Ext) W1 W*))
(define $h^^^ (^ $h (Mo "&#x2034;")))
(define $e^^^ (^ $e (Mo "&#x2034;")))
(define $W^^^ (^ $W (Mo "&#x2034;")))
(define $j^^ (ppr $j))
(define $W_1 (_ $W $1))
(define $W_2 (_ $W $2))
(define (W_ i) (_ $W (if (number? i) (Mn (number->string i)) i)))
(define (h_ i) (_ $h (if (number? i) (Mn (number->string i)) i)))
(define (e_ i) (_ $e (if (number? i) (Mn (number->string i)) i)))
(define $h_n+1 (_ $h (&+ $n $1)))
(define $e_ctr (_ $e (Rm "ctr")))
(define $e_inc (_ $e (Rm "inc")))
(define $e_get (_ $e (Rm "get")))
(define $e_id (_ $e (Rm "id")))
(define $h_ctr (_ $h (Rm "ctr")))
(define $H_ctr (_ $H (Rm "ctr")))
(define $ell_1 (_ $ell $1))
(define $ell_2 (_ $ell $2))
(define $ell_c (_ $ell $c))
(define $W_f (_ $W $f))
(define $2:n (Num 2))
(define $3:n (Num 3))
(define $4:n (Num 4))
(define $one:n $1:n)
(define $Phi:n (Rm "&Phi;"))
(define $H:n (Rm "H"))
(define $c:n (Rm "c"))
(define $anyk (Mo "&minus;" #:attr* '((form "prefix"))))
(define $MUTBIT (Rm "MUTBIT"))
(define $MyMutBit (Rm "MyMutBit"))
(define $COUNTER (Rm "COUNTER"))
(define $SafeCounter (Rm "SafeCounter"))
(define $STACK (Rm "STACK"))
(define $MyStack (Rm "MyStack"))
(define $SYMBOL (Rm "SYMBOL"))
(define $Symbol (Rm "Symbol"))
(define $TWIN (Rm "TWIN"))
(define $Twin (Rm "Twin"))
(define $SUM (Rm "SUM"))
(define $MySum (Rm "MySum"))
(define $list (Sf "list"))
(define $nil (Sf "nil"))
(define $hd (Sf "hd"))
(define $val (Sf "val"))
(define $flip (Rm "flip"))
(define $get (Rm "get"))
(define $inc:s (Sf "inc"))
(define $get:s (Sf "get"))
(define $cnt (Rm "cnt"))
(define $knot (It "knot"))
(define $mkSym (Sf "mkSym"))
(define $check (Sf "check"))
(define $mkRed (Rm "mkRed"))
(define $mkBlue (Rm "mkBlue"))
(define $check:r (Rm "check"))
(define $setA (Sf "setA"))
(define $setB (Sf "setB"))
(define $getA (Sf "getA"))
(define $getB (Sf "getB"))
(define $c1 (: $c $1))
(define $c2 (: $c $2))
(define $v1 (: $v $1))
(define $v2 (: $v $2))
(define $Fmu! (^ $F (: $mu (Mo "!" #:attr* '((lspace "0") (rspace "0"))))))
(define $1->1 (&-> $One $One))
(define $11->1 (&-> (@ $1->1) $One))
(define $refa (RefT $a))
(define $refA (RefT $A))
(define $refB (RefT $B))
;configurations and typing under a heap typing
(define (Cf h e) (&sc h e))
(define $he (Cf $h $e))
(define $he^ (Cf $h^ $e^))
(define (SGTy S D G e A) (Vd (&sc S D G) (&: e A)))
(define (STy S e A) (SGTy S $empty $empty e A))
(define (STyF e A) (SGTy Σ Δ Γ e A))
(define (SCTy S K A B) (Vd S (&: K (&=> A B))))
(define (HTy h S) (&: h S))
(define (Hs h W) (&: h W))
(define (Tr3 k W v) (tu0 k W v))
(define $kWv (Tr3 $k $W $v))
(define (_W W e) (tu0 $blank W e))
(define (InV k W v A) (&in (Tr3 k W v) (VV A)))
(define (InE k W v A) (&in (Tr3 k W v) (EE A)))
(define (InVd k W v A) (&in (Tr3 k W v) (VVd A)))
(define (InEd k W v A) (&in (Tr3 k W v) (EEd A)))
(define (Down k c1 c2) (&~>k k c1 c2))
(define $~>j (^ $~> $j))
(define (pt l v) (&\|-> l v))
(define (hp . x*) (bra0 (apply &cm x*)))
(define (LetIn x e) (split2 $let:k (&= x e) $in:k))
(define (Any e) (Lam $blank e))
(define (At W i) (Look W i))
(define (Dot x f) (: x (Mo "." #:attr* '((lspace "0") (rspace "0"))) f))
(define (Phi W) (Dot (At W $i) $Phi:n))
(define (H: W) (Dot (At W $i) $H:n))
(define (c: W) (Dot (At W $i) $c:n))
(define $1..n (: $1 $..h $n))
(define (hsum . x*) (apply &uplus x*))
;records: rows are (list field op body)
(define (Recd #:pre [pre $] #:post [post $] . row*)
  (: pre (curb (apply Tab "right center left" row*)) post))
(define (AssEq l n) (Assert (&== (Deref l) n)))
(define (Ass01 l) (Assert (&disj (&== (Deref l) $0) (&== (Deref l) $1))))
(define (FlipB l) (Seq (Ass01 l) (Store l (&- $1:n (Deref l)))))
(define (GetB l) (Seq (Ass01 l) (&> (Deref l) $0)))
(define (MutBit:rec l)
  (Recd (list $flip $:= (: (Lam $y (FlipB l)) (Mo ",")))
        (list $get $:= (Lam $y (GetB l)))))
(define $MyMutBit:def
  (Defs (list $MyMutBit $:= (LetIn $x (New $0:n)))
        (list $ $ (MutBit:rec $x))))
(define $01heaps (cur0 (&cm (hp (pt $ell $0:n)) (hp (pt $ell $1:n)))))
(define $1-h (Num (&- $1 (app $h^^ $ell))))
(define (SubG . row*)
  (Tr (Td #:attr* '((colspan "2") (style "padding: 0.4em 0 0.4em 1em;"))
          (Div #:attr* '((style "border-left: 2px solid; padding-left: 0.5em;"))
               (apply Outline row*)))))
(define (Subc n . x*)
  (Div #:attr* '((style "margin: 0.4em 0 0.4em 1.5em;"))
       (B "子情形" n) " " (apply Span x*)))
(define (Cs n . x*)
  (Div #:attr* '((style "margin: 0.6em 0;")) (Case n) (apply Span x*)))
(define (IncB l) (Lam $y (Seq (Store l (&+ (Deref l) $1)) (Deref l))))
(define (hl n) (Upd $h $ell (Num n)))
(define $knot4 (Seq (Ap $f $unit) (AssEq $x $4)))
(define (vAss) (Seq (Ap $v $unit) (AssEq $ell $4:n)))
(define $1->COUNTER (&-> $One $COUNTER))
(define (Ty4 e) (Defs (list $e $:= (LetIn $x (New e)))))
(define $e:prog3
  (Defs (list $e $:= (LetIn $x (New $3:n)))
        (list $ $ (Lam $f (Seq (Store $x $4:n) (Ap $f $unit) (AssEq $x $4))))
        (list $ $: $11->1)))
(define (ValRel refrow)
  (Defs
   (list (VVd $alpha) $:= (app $delta $alpha))
   (list (VVd $int) $:= (cur0 (Tr3 $k $W $n:n)))
   (list (VVd (&c* $A $B)) $:=
         (setI (Tr3 $k $W (Pair $v_1 $v_2))
               (&conj (InVd $k $W $v_1 $A) (InVd $k $W $v_2 $B))))
   (list (VVd (&-> $A $B)) $:=
         (curb (Lines
                (: (Tr3 $k $W (Lam $x $e)) $\|
                   (&conj (&in (@ (Lam $x $e)) $CVal)
                          (∀ (&<= $j $k) (Ext $W^ $W) $v $)))
                (Ind 2 (&=> (InVd $j $W^ $v $A) (InEd $j $W^ (Subst $e $v $x) $B))))))
   refrow
   (list (VVd (∀ $alpha $A)) $:=
         (curb (Lines
                (: (Tr3 $k $W (LAM $e)) $\|
                   (&conj (&in (@ (LAM $e)) $CVal) (∀ (&in $tau $SemType) $)))
                (Ind 2 (&in (Tr3 $k $W $e) (: (EE $A) (par0 (&cm $delta (pt $alpha $tau)))))))))
   (list (VVd (∃ $alpha $A)) $:=
         (setI (Tr3 $k $W (Pack $v))
               (∃ (&in $tau $SemType)
                  (&in $kWv (: (VV $A) (par0 (&cm $delta (pt $alpha $tau))))))))
   (list (VVd (Mu $alpha $A)) $:=
         (setI (Tr3 $k $W (Roll $v))
               (∀ (&< $j $k) (InVd $j $W $v (Subst $A (Mu $alpha $A) $alpha)))))))
(define (sn . x*) (_ $s (apply &cm x*)))
(define $s_3 (sn $3))
(define $s_4 (sn $4))
(define $n^:m (&prime $n))
(define (DTy1 e A) (DTys Δ Γ e A))
(define $m1 (&- $1))
(define $W^^^:pick
  (&= $W^^^ (: $W^^ $++ (cur0 (: (hp (pt $ell (^^ $v (Mo "^")))) $\| (Ty (^^ $v (Mo "^")) $a))))))
(define sts_p4
  (list
   (H2. "可变状态" #:id "sec-4")
   (P "在本章中, 我们用引用来扩展语言. 我们添加引用上的通常操作: 分配, 解引用, 赋值. "
      "有趣的是, 我们不需要在源项中谈论位置 (可以将其想成地址)" --
      "正如我们的代码中通常没有原始的地址一样. 只有在我们定义分配操作归约到什么时, 我们才需要引入位置. "
      "因此, 它们不出现在源项之中, 而且在Church风格的定型关系中没有定型规则."
      (MB (Gram
           (list "位置" $ell $ $)
           (list "堆" $h $in (&fin (It "Loc") (It "Val")))
           (list "类型" (&cm $A $B) (Alt $..h $refA))
           (list "源项" $E (Alt $..h (New $E) (Deref $E) (Store (_ $E $1) (_ $E $2))))
           (list "运行时项" $e (Alt $..h $ell (New $e) (Deref $e) (Store $e_1 $e_2)))
           (list "(运行时)值" $v (Alt $..h $ell))
           (list "求值上下文" $K (Alt $..h (New $K) (Deref $K) (Store $e $K) (Store $K $v))))))
   (P (RI "上下文操作语义") "我们需要用堆 (在文献中也称为存储) 来扩展我们的归约关系. 堆是从位置到值的有限部分函数, "
      "它跟踪已分配的位置及其内容. 我们用" $empty "来记空堆. 大多数基本归约规则都以预期的方式提升到新的判断: "
      "它们对任意堆都成立, 并且不会改变堆; 例如, " $beta "归约的规则现在读作"
      (MB (&~>b (Cf $h (Ap (@ (Lam $x $e)) $v)) (Cf $h (Subst $e $v $x))) ".")
      "然而, 分配, 解引用以及赋值的基本归约规则会与堆交互:")
   (JHead "基本归约" (&~>b (Cf (h_ 1) $e_1) (Cf (h_ 2) $e_2)))
   (Rules
    $..h
    (Rule "new" (&!in $ell (app $dom $h)) (&~>b (Cf $h (New $v)) (Cf (Upd $h $ell $v) $ell)))
    (Rule "deref" (&= (app $h $ell) $v) (&~>b (Cf $h (Deref $ell)) (Cf $h $v)))
    (Rule "assign" (&in $ell (app $dom $h))
          (&~>b (Cf $h (Store $ell $v)) (Cf (Upd $h $ell $v) $unit))))
   (JHead "归约" (&~> (Cf (h_ 1) $e_1) (Cf (h_ 2) $e_2)))
   (Rules
    (Rule "ctx" (&~>b $he $he^) (&~> (Cf $h (Plug $K $e)) (Cf $h^ (Plug $K $e^)))))
   (P "注意, 如果我们说" (&= (app $h $ell) $v) ", 那么这也隐式地断言了" (&in $ell (app $dom $h))
      ". 此外, 观察到" (RN "new") "是我们的第一条非确定性的归约规则: 对于" $ell
      "有许多 (事实上有无穷多) 可能的选择.")
   (JHead "Church风格的定型" (DGTy Δ Γ $E $A))
   (Rules
    $..h
    (Rule "new" (DGTy Δ Γ $E $A) (DGTy Δ Γ (New $E) $refA))
    (Rule "deref" (DGTy Δ Γ $E $refA) (DGTy Δ Γ (Deref $E) $A))
    (Rule "assign" (DGTy Δ Γ (_ $E $1) $refA) (DGTy Δ Γ (_ $E $2) $A)
          (DGTy Δ Γ (Store (_ $E $1) (_ $E $2)) $One)))
   (P "源项的定型规则是直接的, 因为位置不会在源语言中出现.")
   (P "为了给运行时项定型, 我们用一个堆定型上下文来扩展定型规则"
      (MB (Gram (list "堆定型" Σ (Alt $empty (&cm Σ (&: $ell $refA))))))
      "其跟踪位置的类型. (其他规则只是携带着" Σ ", 除此之外没有变化.)")
   (JHead "Curry风格的定型" (STyF $e $A))
   (Rules
    $..h
    (Rule "new" (STyF $e $A) (STyF (New $e) $refA))
    (Rule "assign" (STyF $e_1 $refA) (STyF $e_2 $A) (STyF (Store $e_1 $e_2) $One))
    (Rule "deref" (STyF $e $refA) (STyF (Deref $e) $A))
    (Rule "loc" (&in (&: $ell $refA) Σ) (STyF $ell $refA)))
   (H3. "例子" #:id "sec-4.1")
   (P (RI "计数器") "考虑以下程序, 其使用引用和局部变量来有效地隐藏一个计数器的实现细节. "
      "这也表明, 即便是类型中根本没有提到引用的值, 例如类型为" (&-> $One $int)
      "的值, 现在也可以具有以前不可能产生的外部行为" -- "也就是说, 该函数在每次调用时返回一个不同的值. "
      "最后, 我们先前用求值上下文定义从右到左的求值顺序时所花的心思现在真正得到了回报: 有了堆, 表达式归约的顺序"
      (Em "确实") "是重要的. {译注: 原文此处写作从左到右, 但是按照求值上下文的定义以及下面的执行过程, 求值顺序是从右到左.}"
      (MB (Defs
           (list $p $:= (: $let:k (Ind 0.4 $cnt) $= (LetIn $x (New $0:n))))
           (list $ $ (Ind 6 (IncB $x)))
           (list $ $ $in:k)
           (list $ $ (&+ (Ap $cnt $unit) (Ap $cnt $unit)))))
      "为了说明新引入的操作的操作语义, 我们考察这个程序在任意一个堆" $h "之下的执行:"
      (MB (Defs
           (list (Cf $h $p) $~>* (Cf (hl 0) (&+ (Ap (@ (IncB $ell)) $unit) (Ap (@ (IncB $ell)) $unit)))
                 (: $quad (&!in $ell (app $dom $h))))
           (list $ $~>* (Cf (hl 0) (&+ (Ap (@ (IncB $ell)) $unit) (@ (Seq (Store $ell $1) (Deref $ell))))))
           (list $ $~>* (Cf (hl 1) (&+ (@ (Seq (Store $ell $2) (Deref $ell))) (@ $1:n))))
           (list $ $~>* (Cf (hl 2) (&+ (@ (Deref $ell)) $1:n)))
           (list $ $~>* (Cf (hl 2) (&+ $2:n $1:n)))
           (list $ $~> (Cf (hl 2) $3:n)))))
   ((Exercise* #:id "ex-45")
    "我们要将以下的Java类 (粗略地) 翻译到我们的语言中:"
    (CodeB "class Stack&lt;T> {
  private ArrayList&lt;T> l;
  public Stack() { this.l = new ArrayList&lt;T>(); }
  public void push(T t) { l.add(t); }
  public T pop() {
    if l.isEmpty() { return null; } else { return l.remove(l.size() - 1) }
  }
}")
    "为此, 我们首先将该类所提供的接口 (即所提供的一切公开的东西) 翻译为一个存在类型:"
    (MB (&:= (app $STACK $A)
             (: $exists $beta $.
                (Recd (list (Sf "new") $: (: (&-> $unit $beta) (Mo ",")))
                      (list (Sf "push") $: (: (&-> $beta $A $unit) (Mo ",")))
                      (list (Sf "pop") $: (&-> $beta (&+ $One $A)))))))
    (P "就像这个Java类一样, 我们将用列表来实现这个接口, 但是我们会隐藏这一事实, 并确保客户只能以类似于栈的方式使用这个列表. "
       "我们假定已经提供了通常的函数式列表的类型" (Ap $list $A) ", 其带有" $nil ", " (Sf "cons") "和" (Sf "listcase") ".")
    (P "定义" (app $MyStack $A) "使得以下的项是良类型的, 其类型为" (∀ $alpha (app $STACK $alpha))
       ", 并且其行为与该Java类相像 (即像一个命令式的栈)."
       (MB (LAMT $alpha (PackT (RefT (Ap $list $alpha)) (app $MyStack $alpha) (app $STACK $alpha))))
       "(当然, 你不必考虑上述Java类的实现细节.)"))
   ((Exercise* #:id "ex-46")
    (B "[混淆的代码] ") "有了引用, 我们的语言现在有了一个新的特性: 混淆的代码!"
    (P "在空堆中执行以下程序, 并给出其结果. 你不必写下每一个归约步骤, 但是要确保整体的执行行为是清晰的."
       (MB (Defs
            (list $E $:= (LetIn $x (New (@ (LamT $x $int (&+ $x $x))))))
            (list $ $ (LetIn $f (@ (LamT $g (&-> $int $int)
                                         (Let $f (Deref $x) (Seq (Store $x $g) (Ap $f (Num 11))))))))
            (list $ $ (&+ (Ap $f (@ (LamT $x $int (Ap $f (@ (LamT $y $int $x))))))
                          (Ap $f (@ (LamT $x $int (&+ $x (Num 9)))))))))))
   ((Exercise* #:id "ex-47")
    (B "[并非什么大挑战] ") "使用引用, 可以写出一个 (句法上) 良类型的封闭项, 其不使用" $roll:k "或者" $unroll:k
    ", 并且会发散. 找到这样一个项.")
   (H3. "经由状态的递归" #:id "sec-4.2")
   (P "在上一章中, 我们已经看到如何使用递归类型来得到递归. 然而, 有了状态, 还有另外一种定义递归函数的方式. "
      "在简单类型lambda演算和System F中, 递归是不可能的, 因为对于递归调用而言, 函数需要处于其自身的上下文之中. "
      "实现这一点的唯一方式是将函数作为参数传递给其自身. 然而, 这不能以类型安全的方式完成. 递归类型解决了这个问题, "
      "其做法是允许将函数的类型" $roll:k "进某个递归类型变量" $alpha ", 然后就可以将其接受为参数.")
   (P "有了状态, 就有了另一种选择: 我们根本不需要函数处于上下文之中, 而只需要能够经由引用访问它. 因此不存在定型的问题. "
      "当然, 这仍然留下了一个问题, 即我们如何在当前正试图定义的递归函数之中使用存储着该递归函数的引用. "
      "原来有这样一个技巧: 首先在引用中存储一个哑函数. 一旦我们定义好了函数, 我们就可以用我们实际上想要使用的函数来更新这个引用. "
      "以这种方式, 我们可以像下面这样定义一个递归地计算从" $0 "到函数参数" $n "的和的函数:"
      (MB (Lines
           (LetIn $x (New (Lam $x $0:n)))
           (LetIn $f (Lam $n (If (&= $n $0:n) $0:n
                                 (&+ $n (Ap (@ (Deref $x)) (@ (&+ $n (@ (Num $m1)))))))))
           (Seq (Store $x $f) $f))))
   (P "这行得通, 但是每次都必须手动处理引用相当恼人. 幸运的是, 可以将其提取为一个单独的函数. 这种实现递归的方法称为"
      (Em "Landin之结") "."
      (MB (Defs
           (list $knot $:= (Lam $f $))
           (list $ $ (LetIn $x (New (Lam $x $0:n))))
           (list $ $ (LetIn $g (Ap $f (@ (Lam $y (Ap (@ (Deref $x)) $y))))))
           (list $ $ (Seq (Store $x $g) $g))))
      "现在我们可以用" $knot "来定义上面的求和函数."
      (MB (Ap $knot (Lam (: $f $n) (If (&= $n $0:n) $0:n (&+ $n (Ap $f (@ (&+ $n (@ (Num $m1))))))))))
      "注意, 在" $knot "的定义中, 我们使用的是" (Lam $y (Ap (@ (Deref $x)) $y))
      ". 一个显然的问题是, 我们能否只使用" (Deref $x) ", 因为它已经是一个具有相同类型的函数了. "
      "我们来自纯函数式编程的直觉会提示, 使用一个函数还是使用其" $eta "展开的确应该无关紧要. 然而, 在存在副作用的情况下, 这并不成立. "
      "如果我们只使用" (Deref $x) ", 那么解引用将立即执行, 于是我们会在哑函数被替换为实际的函数之前就查找到它. " $lambda
      "抽象是一个守卫, 它将查找推迟到使用该函数的时候. 到了那时, 哑函数就已经被替换为正确的函数了.")
   (P "于是有人可能会问, 为什么我们没有在第一个程序中用" $lambda "来守卫对" $x "的访问. 原因是, 该访问已经被" $f
      "的定义中外层的" $lambda "所守卫了.")
   ((Exercise* #:id "ex-48")
    "编写一个计算第" $n "个Fibonacci数的函数. 不要使用递归类型或者Church数码.")
   ((Exercise* #:id "ex-49")
    "在课堂上你已经看到了如何实现一个简单的计数器. 给出一个计数器的定义, 其可以用函数"
    (&: (It "reset") $1->1) "重置为" $0 ".")
   (H3. "类型安全性" #:id "sec-4.3")
   (P "我们需要做少许工作来将我们的句法类型安全性证明扩展到状态.")
   (P "我们的上下文定型判断现在必须跟踪位置的类型:")
   (JHead "上下文定型" (SCTy Σ $K $A $B))
   (MB (&:= (@ (SCTy Σ $K $A $B))
            (∀ $e Σ^ (&=> (&sube Σ Σ^) (Vd Σ^ (&: $e $A)) (Vd Σ^ (&: (Plug $K $e) $B)))))
       ".")
   (P "现在我们可以带着堆上下文来重新证明复合与分解.")
   ((Lemma* #:id "e-55")
    (B "[复合] ") "如果" (STy Σ $e $B) "且" (SCTy Σ $K $B $A) ", 那么" (STy Σ (Plug $K $e) $A) ".")
   ((Lemma* #:id "e-56")
    (B "[分解] ") "如果" (STy Σ (Plug $K $e) $A) ", 那么对于某个" $B "有" (STy Σ $e $B) "且"
    (SCTy Σ $K $B $A) ".")
   (P "我们对于保持的证明将需要两条弱化引理, 它们允许我们考虑更大的堆上下文.")
   ((Lemma* #:id "e-57")
    (B "[" Σ "弱化] ") "如果" (STyF $e $A) "且" (&supe Σ^ Σ) ", 那么" (SGTy Σ^ Δ Γ $e $A) ".")
   ((Lemma* #:id "e-58")
    (B "[上下文" Σ "弱化] ") "如果" (SCTy Σ $K $A $B) "且" (&supe Σ^ Σ) ", 那么" (SCTy Σ^ $K $A $B) ".")
   (P "为了使进展和保持行得通, 我们需要一个重大的改变. 让我们先将堆和堆上下文添加到我们原来的保持的表述中:")
   (Blockquote (P "如果" (STy Σ $e $A) "且" (&~> $he $he^) ", 那么" (STy Σ $e^ $A) "."))
   (P "注意, 堆上下文" Σ "没有变化: 这一表述没有考虑到分配! 修正的办法是证明" $e^ "相对于某个可能更大的堆上下文"
      Σ^ "是良类型的:")
   (Blockquote (P "如果" (STy Σ $e $A) "且" (&~> $he $he^) ", 那么存在" (&supe Σ^ Σ) "使得"
                  (STy Σ^ $e^ $A) "."))
   (P "还剩下一个问题. 由于" (Em "解引用") ", 我们必须确保" (Em "已有的")
      "位置仍留在堆定型之中, 并且保持它们的类型. 如果我们有一个判断" (HTy $h Σ)
      ", 其以某种方式将堆中的值与堆上下文中的类型联系起来, 那么我们就可以将保持表述为")
   (Blockquote (P "如果" (STy Σ $e $A) "且" (HTy $h Σ) "且" (&~> $he $he^) ", 那么存在" (&supe Σ^ Σ) "使得"
                  (STy Σ^ $e^ $A) "且" (HTy $h^ Σ^) "."))
   (P "于是我们的证明就会行得通. 那么, 让我们来定义这一堆定型判断.")
   (JHead "堆定型" (HTy $h Σ))
   (MB (&:= (@ (HTy $h Σ)) (∀ (&in (&: $ell $refA) Σ) (STy Σ (app $h $ell) $A))) ".")
   (P "注意, 存储在堆中的值可以使用" (Em "整个") "堆来证成它们是良类型的. 特别地, 存储在某个位置" $ell
      "的值自身可以引用" $ell ", 因为它是在一个包含" $ell "的堆定型之下进行类型检查的.")
   (P "为了重新表述进展, 我们假定初始的堆是良类型的. 此外, 现在我们 (当然) 对于走一步之后得到的堆进行存在量化 "
      "(正如我们对于所归约到的表达式进行存在量化一样):")
   ((Lemma* #:id "e-59")
    (B "[进展] ") "如果" (STy Σ $e $A) "且" (HTy $h Σ) ", 那么" $e "是一个值, 或者存在" (&cm $e^ $h^) "使得"
    (&~> $he $he^) ".")
   ((proof)
    "通过对于" $e "的定型推导进行归纳. 已有的情况没有变化."
    (Cs "1:" (&= $e $ell) ". " $ell "是一个值.")
    (Cs "2:" (&= $e (New $e^)) "且" (&= $A $refB) "且" (STy Σ $e^ $B) ". 根据归纳, 我们有"
        (Subc "1:" (&~> (Cf $h $e^) (Cf $h^ $e^^)) "." (Br)
              "根据反演, " (&~>b (Cf $h $e_1^) (Cf $h^ (_^ $e $1 (Mo "&Prime;")))) "且" (&= $e^ (Plug $K $e_1^)) "且"
              (&= $e^^ (Plug $K (_^ $e $1 (Mo "&Prime;")))) "." (Br)
              "因此" (&= $e (Plug (@ (New $K)) $e_1^)) ", 并且根据" (RN "ctx") "我们有"
              (&~> $he (Cf $h^ (Plug (@ (New $K)) (_^ $e $1 (Mo "&Prime;"))))) ".")
        (Subc "2:" $e^ "是一个值." (Br)
              "因为" $h "是有限的, 我们可以选取" (&!in $ell (app $dom $h)) "." (Br)
              "因此根据" (RN "new") ", " (RN "ctx") "有" (&~> (Cf $h (New $e^)) (Cf (Upd $h $ell $e^) $ell)) "."))
    (Cs "3:" (&= $e (Deref $e^)) "且" (STy Σ $e^ $refA) ". 根据归纳, 我们有"
        (Subc "1:" (&~> (Cf $h $e^) (Cf $h^ $e^^)) "." (Br)
              "根据反演, " (&~>b (Cf $h $e_1^) (Cf $h^ (_^ $e $1 (Mo "&Prime;")))) "且" (&= $e^ (Plug $K $e_1^)) "且"
              (&= $e^^ (Plug $K (_^ $e $1 (Mo "&Prime;")))) "." (Br)
              "因此" (&= $e (Plug (@ (Deref $K)) $e_1^)) ", 并且根据" (RN "ctx") "我们有"
              (&~> $he (Cf $h^ (Plug (@ (Deref $K)) (_^ $e $1 (Mo "&Prime;"))))) ".")
        (Subc "2:" $e^ "是一个值." (Br)
              "根据对于" (STy Σ $e^ $refA) "的反演 (或者典范形式), " (&= $e^ $ell) "且" (&in (&: $ell $refA) Σ) "." (Br)
              "根据" (HTy $h Σ) "有" (&in $ell (app $dom $h)) "." (Br)
              "因此根据" (RN "deref") ", " (RN "ctx") "有" (&~> (Cf $h (Deref $e^)) (Cf $h (app $h $ell))) "."))
    (Cs "4:" (&= $e (@ (Store $e_1 $e_2))) "且" (STy Σ $e_1 $refB) "且" (STy Σ $e_2 $B) ". 根据归纳, 我们有"
        (Subc "1:" (&~> (Cf $h $e_2) (Cf $h^ $e_2^)) "." (Br)
              "根据反演, " (&~>b (Cf $h (e_ 3)) (Cf $h^ (pr_ $e $3))) "且" (&= $e_2 (Plug $K (e_ 3))) "且"
              (&= $e_2^ (Plug $K (pr_ $e $3))) "." (Br)
              "因此" (&= $e (Plug (@ (Store $e_1 $K)) (e_ 3))) ", 并且根据" (RN "ctx") "我们有"
              (&~> $he (Cf $h^ (Plug (@ (Store $e_1 $K)) (pr_ $e $3)))) ".")
        (Subc "2:" $e_2 "是一个值且" (&~> (Cf $h $e_1) (Cf $h^ $e_1^)) "." (Br)
              "根据反演, " (&~>b (Cf $h (e_ 3)) (Cf $h^ (pr_ $e $3))) "且" (&= $e_1 (Plug $K (e_ 3))) "且"
              (&= $e_1^ (Plug $K (pr_ $e $3))) "." (Br)
              "因此" (&= $e (Plug (@ (Store $K $e_2)) (e_ 3))) ", 并且根据" (RN "ctx") "我们有"
              (&~> $he (Cf $h^ (Plug (@ (Store $K $e_2)) (pr_ $e $3)))) ".")
        (Subc "3:" $e_1 "和" $e_2 "都是值." (Br)
              "根据对于" (STy Σ $e_1 $refB) "的反演 (或者典范形式), " (&= $e_1 $ell) "且" (&in (&: $ell $refB) Σ) "." (Br)
              "根据" (HTy $h Σ) "有" (&in $ell (app $dom $h)) "." (Br)
              "因此根据" (RN "assign") ", " (RN "ctx") "有" (&~> $he (Cf (Upd $h $ell $e_2) $unit)) ".")))
   ((Lemma* #:id "e-60")
    (B "[基本保持] ") "如果" (STy Σ $e $A) "且" (HTy $h Σ) "且" (&~>b $he $he^) ", 那么存在" (&supe Σ^ Σ) "使得"
    (HTy $h^ Σ^) "且" (STy Σ^ $e^ $A) ".")
   ((proof)
    "对于" $he "的归约分情况讨论. 已有的情况大体上没有变化. (我们有" (&= $h^ $h) ", 并取" (&= Σ^ Σ)
    ".) 我们将新的归约规则的基本保持留作练习.")
   ((Exercise* #:id "ex-50") "证明针对" $new:k ", " (Mo "!") "和" $<-: "的基本保持.")
   ((Lemma* #:id "e-61")
    (B "[保持] ") "如果" (STy Σ $e $A) "且" (HTy $h Σ) "且" (&~> $he $he^) ", 那么存在" (&supe Σ^ Σ) "使得"
    (HTy $h^ Σ^) "且" (STy Σ^ $e^ $A) ".")
   ((proof)
    (Outline
     $G0
     (G (Ls (STy Σ $e $A) (Span (HTy $h Σ) ", " (&~> $he $he^)))
        (∃ (&supe Σ^ Σ) (&conj (HTy $h^ Σ^) (STy Σ^ $e^ $A))))
     (N "根据反演, " (&~>b (Cf $h $e_1) (Cf $h^ $e_1^)) "且" (&= $e (Plug $K $e_1)) "且" (&= $e^ (Plug $K $e_1^)) ".")
     (N "根据分解 (" (Ref "e-56") "), " (STy Σ $e_1 $B) "且" (SCTy Σ $K $B $A) ".")
     (N "根据基本保持 (" (Ref "e-60") "), " (&supe Σ^ Σ) "且" (HTy $h^ Σ^) "且" (STy Σ^ $e_1^ $B) ".")
     (G (Span "取" Σ^) (STy Σ^ (Plug $K $e_1^) $A))
     (G "" (Span "根据复合 (" (Ref "e-55") "), " (SCTy Σ^ $K $B $A)))
     (N "根据弱化 (" (Ref "e-58") "), 我们就完成了证明.")))
   (H3. "弱多态与值限制" #:id "sec-4.4")
   (P "隐式多态 (正如ML所实现的那样) 与引用的组合存在一个问题. 考虑以下示例程序 (采用SML句法)."
      (MB (Tab #:attr* '((columnspacing "4em")) "left left"
               (list (split2 $let:k $val (&= $x (split2 $ref:k $nil)))
                     (&: $x (∀ $alpha (split2 $alpha $list $ref:k))))
               (list (Ind 1 (split2 $in:k (: (&:= $x (li0 $5 $6)) (Mo ";"))))
                     (&: $x (split2 $int $list $ref:k)))
               (list (Ind 1 (Ap (@ (Ap $hd (@ (Deref $x)))) (@ $7)))
                     (&: $x (split2 (@ (&-> $int $int)) $list $ref:k)))))
      $x "最初的定型源于隐式的let多态. 接下来的定型都是该类型的有效实例化. 然而, 这个程序显然不应该是良类型的, "
      "因为最后一行会将一个整数作为函数来调用.")
   (P "对这一问题最初的回应是一个称为弱多态的研究领域. 我们在此不讨论这些努力. 作为替代, 我们想要提及Andrew Wright在1995年的一篇题为"
      (Q "Simple Imperative Polymorphism")
      "的论文中给出的一个实际的解决方案. {译注: 原文将标题误写作\"Simple Impredicative Polymorphism\".} 这一解决方案称为"
      (Em "值限制") ", 因为它将隐式的let多态限制于值. 为了明白这为什么解决了问题, 考虑将上述例子翻译到带有引用的System F中."
      (MB (Tab #:attr* '((columnspacing "4em")) "left left"
               (list (split2 $let:k (&= $x (LAM (split2 $ref:k $nil))))
                     (&: $x (∀ $alpha (RefT (@ (Ap $list $alpha))))))
               (list (Ind 1 (split2 $in:k (: (Store (TAp $x) (li0 $5 $6)) (Mo ";"))))
                     (&: (TAp $x) (RefT (@ (Ap $list $int)))))
               (list (Ind 1 (Ap (@ (Ap $hd (@ (Deref (@ (TAp $x)))))) (@ $7)))
                     (&: (TAp $x) (RefT (@ (Ap $list (@ (&-> $int $int)))))))))
      "{译注: 原文最后一行的类型中漏掉了" (&-> $int $int) "外面的括号.} "
      "现在我们可以看出为什么原来的程序可能被认为是良类型的. 注意, 其语义不同于最初的程序看上去所具有的语义. 特别地, 在System F版本中" $x
      "是一个thunk, 因此每次实例化都会生成一个新的, 不同的空列表.")
   (P "然而, 在值的情况下, thunk总会求值到相同的值. 原来程序的" (Q "预期") "语义与翻译的语义一致, 因此可以可靠地应用let多态.")
   (H3. "通过局部状态的数据抽象" #:id "sec-4.5")
   (P "引用, 更具体地说是局部引用, 给了我们又一种确保数据抽象的方式. 考虑以下针对可变布尔值的签名以及相应的实现."
      (MB (Defs
           (list $MUTBIT $:= (cur0 (&cm (&: $flip $1->1) (&: $get (&-> $One $bool)))))
           (list $MyMutBit $:= (LetIn $x (New $0:n)))
           (list $ $ (Recd (list $flip $:= (: (Lam $y (Store $x (&- $1:n (Deref $x)))) (Mo ",")))
                           (list $get $:= (Lam $y (&> (Deref $x) $0)))))))
      "与先前的例子一样, 我们想要维持关于" $x "的值的一个不变量, 即其内容要么是" $0 "要么是" $1
      ". 局部引用所提供的抽象将保证没有客户代码能够违反这一不变量. 和以前一样, 我们将用相应的" $assert:k
      "语句来扩展该实现, 以确保如果不变量被违反, 那么程序就会" (Em "崩溃")
      ". 因此, 通过证明程序不会崩溃, 我们就表明了不变量得到了维持."
      (MB $MyMutBit:def)
      "一旦我们扩展了语义模型以处理引用, 我们就能够证明这段代码是语义上良类型的, 即不会崩溃" --
      "因此, 我们知道这些断言总是成立.")
   (H3. "语义模型" #:id "sec-4.6")
   (P "我们用" (Q "可能世界") "的概念来扩展我们先前的语义模型. 这些世界旨在编码物理状态的可能形状, "
      "即我们的程序在其执行过程中会产生的堆的可能形状. 当我们分配新的引用时, 我们被允许添加额外的不变量, "
      "它们将在剩余的执行过程中得到保持. 这是证成上一节的例子的关键推理原理: 我们可以拥有关于堆的部分的不变量, 例如关于上面用于"
      $x "的位置的不变量."
      (MB (Gram
           (list "不变量" $Inv $:= (app $P:script $Heap))
           (list "世界" $W $in (: (_ $Cup $n) (^ $Inv $n)))
           (list "世界扩展" (@ (Ext $W^ $W)) $:=
                 (∃ $n (&conj (&>= (&abs $W^) (&abs $W)) (&= (&abs $W) $n)
                              (∀ (&in $i $1..n) (&= (At $W^ $i) (At $W $i))))))
           (list "世界满足" (@ (Hs $h $W)) $:=
                 (∃ $n (&conj (&= (&abs $W) $n)
                              (∃ (: (h_ 1) $..h (h_ $n)) (&supe $h (hsum (h_ 1) $..h (h_ $n)))) $)))
           (list "" $ $ (Ind 2 (∀ (&in $i $1..n) (&in (h_ $i) (At $W $i)))))))
      "我们针对状态更新步索引终止判断.")
   (JHead "步索引终止" (Down $k $he $he^))
   (Rules
    (Rule #f (∀ $h^ $e^ (: $he (Mo "&#x21DD;&#x338;") $he^)) (Down $0 $he $he))
    (Rule #f (&~> $he $he^) (Down $k $he^ (Cf $h^^ $e^^)) (Down (&+ $k $1) $he (Cf $h^^ $e^^))))
   (JHead "语义类型" (&in $tau $SemType))
   (MB (&:= $SemType
            (curb (: (&in $tau (app $P:script (&c* $NN $World $CVal))) $\|
                     (Lines (∀ (&in $kWv $tau) (∀ (&<= $k^ $k) (Ext $W^ $W) $))
                            (Ind 1 (&in (Tr3 $k^ $W^ $v) $tau)))))))
   (P "注意, 语义类型必须对于" (Em "更小的") "步索引和" (Em "更大的") "世界封闭.")
   (P (RI "一阶引用") "在进入模型的核心, 即值关系之前, 我们必须对我们的语言施加一个重要的限制. 从现在开始, 我们的语言只有一阶引用. "
      "换一种说法, 堆不允许包含函数, 多态或者存在类型, 或者引用. 如果堆包含这些高阶类型, 那么下面呈现的语义模型就不会奏效.")
   (JHead "一阶类型" $a)
   (MB (Gram
        (list "一阶类型" $a (Alt $int $bool (&+ $a_1 $a_2) (&c* $a_1 $a_2)))
        (list "类型" $A (Alt $..h $refa))))
   (JHead "值关系" (VVd $A))
   (MB (ValRel
        (list (VVd $refa) $:=
              (setI (Tr3 $k $W $ell)
                    (∃ $i (&= (At $W $i) (setI (hp (pt $ell $v)) (Ty $v $a))))))))
   (JHead "表达式关系" (EEd $A))
   (MB (&:= (EEd $A)
            (curb (Lines
                   (: (Tr3 $k $W $e) $\| (∀ (&< $j $k) (Ext $W^ $W) $e^ (Hs $h $W^) $h^ $))
                   (Ind 2 (&=> (Down $j $he $he^)
                               (∃ (Ext $W^^ $W^)
                                  (&conj (Hs $h^ $W^^) (InVd (&- $k $j) $W^^ $e^ $A)))))))))
   (P $ref:k "情况的定义乍看之下可能显得奇怪. 更具体地说, 有人可能会问, 我们为什么要引用句法定型判断. "
      "以下引理解释了为什么这一特定的定义是合理的.")
   ((Lemma* #:id "e-62")
    (B "[一阶类型是简单的] ") (&<=> (Ty $v $a) (InVd $k $W $v $a)) ".")
   (P "换言之, 对于一阶类型, 句法上的良类型与语义上的良类型是一致的. 此外, 步索引和世界是无关紧要的.")
   (P (RI "例子") "回忆一下我们对于签名" $MUTBIT "的实现:"
      (MB $MyMutBit:def)
      "现在我们将证明这一实现相对于该签名是安全的.")
   ((Theorem* #:id "e-63")
    (∀ $k $W (InE $k $W $MyMutBit $MUTBIT)) ".")
   ((proof)
    "令" (MB (&= (app $e_0 $ell) (MutBit:rec $ell)))
    (Outline
     $G0
     (G "" (InE $k $W $MyMutBit $MUTBIT))
     (N "设" (&< $j $k) ", " (Ext $W_1 $W) ", " (Hs $h $W_1) ", " (Down $j (Cf $h $MyMutBit) $he^) ".")
     (G "" (∃ (Ext $W_2 $W_1) (&conj (Hs $h^ $W_2) (InV (&- $k $j) $W_2 $e^ $MUTBIT))))
     (N "我们有" (&= $j $2) ", " (&= $h^ (hl 0)) " (对于某个" (&!in $ell (app $dom $h)) "), 以及"
        (&= $e^ (app $e_0 $ell)) ".")
     (G "" (∃ (Ext $W_2 $W_1) (&conj (Hs $h^ $W_2) (InV (&- $k $2) $W_2 (app $e_0 $ell) $MUTBIT))))
     (N "令" (&:= $n (&abs $W_1)) ". 取" (&:= $W_2 (: $W_1 $++ $01heaps)) ".")
     (SubG
      (G "" (Ext $W_2 $W_1))
      (N "平凡."))
     (SubG
      (G "" (Hs $h^ $W_2))
      (N "{译注: 原文此处写作" (Hs $h^ $W^) ", 应为笔误.}")
      (N "由" (Hs $h $W_1) ", 我们有" (&= $h (hsum (h_ 1) $..h (h_ $n))) ".")
      (N "因为" (&!in $ell (app $dom $h)) ", 我们有" (∀ (&in $i $1..n) (&!in $ell (app $dom (h_ $i)))) ".")
      (N "因此" (: $h^ $= (hsum $h $h_n+1) $supe (hsum (h_ 1) $..h (h_ $n) $h_n+1)) ", 其中"
         (&:= $h_n+1 (hp (pt $ell $0:n))) ".")
      (G "" (∀ (&in $i (: $1 $..h (&abs $W_2))) (&in (h_ $i) (At $W_2 $i))))
      (G (Span "根据" (Hs $h $W_1)) (&in $h_n+1 (At $W_2 (&+ $n $1))))
      (G "" (&in (hp (pt $ell $0:n)) $01heaps))
      (N "平凡."))
     (SubG
      (G "" (InV (&- $k $2) $W_2 (app $e_0 $ell) (&c* (@ $1->1) (@ (&-> $One $bool)))))
      (N "在这里我们只处理" $flip "的情况.")
      (G "" (InV (&- $k $2) $W_2 (Lam $y (FlipB $ell)) $1->1))
      (N "设" (&<= $j (&- $k $2)) ", 且" (Ext (W_ 3) $W_2) ".")
      (G "" (InE $j (W_ 3) (FlipB $ell) $One))
      (N "设" (&< $j^^ $j) ", " (Ext (W_ 4) (W_ 3)) ", " (Hs $h^^ (W_ 4)) ", 且"
         (Down $j^^ (Cf $h^^ $e^^) (Cf $h^^^ $e^^^)) ".")
      (G "" (∃ (Ext (W_ 5) (W_ 4)) (&conj (Hs $h^^^ (W_ 5)) (InV (&- $j $j^^) (W_ 5) $e^^^ $One))))
      (N "由" (Hs $h^^ (W_ 4)) ", " (&supe $h^^ (hsum (h_ 1) $..h (h_ $n) $h_n+1 (_ $h (&+ $n $2)) $..h (h_ $n^:m)))
         ", 其中" (∀ (&in $i (: $1 $..h $n^:m)) (&in (h_ $i) (At (W_ 4) $i))) ".")
      (N "因为" (Ext (W_ 4) (W_ 3) $W_2) ", 我们有" (&= $h_n+1 (hp (pt $ell $0:n))) "或者"
         (&= $h_n+1 (hp (pt $ell $1:n))) ".")
      (N "因此" (&= (app $h^^ $ell) $0:n) "或者" (&= (app $h^^ $ell) $1:n) ".")
      (N "所以" (&= $h^^^ (Upd $h^^ $ell $1-h)) ", " (&= $e^^^ $unit) ".")
      (G "" (∃ (Ext (W_ 5) (W_ 4)) (&conj (Hs $h^^^ (W_ 5)) (InV (&- $j $j^^) (W_ 5) $unit $One))))
      (N "我们取" (: (W_ 5) $= (Ext (W_ 4) (W_ 4))) ".")
      (G "" (&conj (Hs $h^^^ (W_ 5)) (InV (&- $j $j^^) (W_ 5) $unit $One)))
      (SubG
       (G "" (InV (&- $j $j^^) (W_ 5) $unit $One))
       (N "平凡."))
      (SubG
       (G "" (Hs $h^^^ (W_ 5)))
       (G "" (Span "由" (Hs $h^^ (W_ 4)) ", 只需证明" (&in (hp (pt $ell $1-h)) (At (W_ 4) (&+ $n $1)))))
       (G "" (&in (hp (pt $ell $1-h)) $01heaps))
       (N "这由" (&= (app $h^^ $ell) $0:n) "或者" (&= (app $h^^ $ell) $1:n) "得出.")))))
   (P "和以前一样, 表达式关系" (EEd $A) "和值关系" (VVd $A) "对于步索引是单调的 (向下封闭的):"
      (Ul (Li "如果" (InVd $k $W $v $A) ", 那么" (∀ (&<= $j $k) (InVd $j $W $v $A)) ".")
          (Li "如果" (InEd $k $W $e $A) ", 那么" (∀ (&<= $j $k) (InEd $j $W $e $A)) "."))
      "此外, 它们对于世界是单调的 (向上封闭的):"
      (Ul (Li "如果" (InVd $k $W $v $A) ", 那么" (∀ (Ext $W^ $W) (InVd $k $W^ $v $A)) ".")
          (Li "如果" (InEd $k $W $e $A) ", 那么" (∀ (Ext $W^ $W) (InEd $k $W^ $e $A)) ".")))
   ((Lemma* #:id "e-64")
    (B "[步索引终止的分解] ") "如果" (Down $k (Cf $h (Plug $K $e)) $he^) ", 那么"
    (MB (∃ (&<= $j $k) $e^^ $h^^
           (&conj (Down $j $he (Cf $h^^ $e^^)) (Down (&- $k $j) (Cf $h^^ (Plug $K $e^^)) $he^)))
        "."))
   ((Exercise* #:id "ex-51")
    "证明绑定引理. 你可以使用步索引终止的分解引理.")
   ((Lemma* #:id "e-65")
    (B "[绑定] ") "如果" (InEd $k $W $e $A) ", 并且"
    (MB (∀ (&<= $j $k) (∀ (Ext $W^ $W) (∀ $v (&=> (InVd $j $W^ $v $A) (InEd $j $W^ (Plug $K $v) $B))))) ",")
    "那么" (InEd $k $W (Plug $K $e) $B) ".")
   ((Exercise* #:id "ex-52") "证明展开之下的封闭性.")
   ((Lemma* #:id "e-66")
    (B "[展开之下的封闭性] ") "如果" $e "在任意堆之下都确定性地归约" $j "步, 并且如果"
    (∀ $h (: $he $~>j (Cf $h $e^))) "且" (InEd $k $W $e^ $A) ", 那么" (InEd (&+ $k $j) $W $e $A) ".")
   ((Exercise* #:id "ex-53")
    "考虑以下计数器的接口"
    (MB (&:= $COUNTER (Recd (list $inc:s $: (: $1->1 (Mo ",")))
                            (list $get:s $: (&-> $One $int)))))
    "以及以下格外安全的计数器实现, 它将当前计数存储了" (Em "两次")
    ", 只为确保它不会计错数或者因宇宙辐射而失效:"
    (MB (Defs
         (list $SafeCounter $: $1->COUNTER)
         (list $SafeCounter $:= (Any (split2 (LetIn $c1 (New $0:n)) (LetIn $c2 (New $0:n)))))
         (list $ $ (Ind 2 (Recd
                           (list $inc:s $= (Any (Seq (Store $c1 (&+ (Deref $c1) $1:n))
                                                     (Store $c2 (&+ (Deref $c2) $1:n)))))
                           (list $get:s $= (Any (split2 (LetIn $v1 (Deref $c1)) (LetIn $v2 (Deref $c2)))))
                           (list $ $ (Ind 1 (Seq (Assert (&== $v1 $v2)) $v1))))))))
    "证明" $SafeCounter "是语义上良类型的. 换言之, 证明"
    (∀ $k $W (InV $k $W $SafeCounter $1->COUNTER)) ".")
   (P (RI "证明约定") "作为约定, 我们省略这些证明的一些琐碎细节. 特别地, 我们省略所有的步索引. 我们也省略对不变量名字的记账. "
      "此外, 我们使用不交并来表达堆, 这使得关于世界满足的推理容易得多. 下面, 我们展示针对" $SafeCounter "的" $inc:s "情况的证明.")
   ((proof)
    (Outline
     $G0
     (N (&= $e_ctr (split2 (LetIn $c1 (New $0:n)) (LetIn $c2 (New $0:n)) $..h)))
     (G (W_ 0) (&in (_W (W_ 0) (Any $e_ctr)) (VV $1->COUNTER)))
     (G (Ls (Ext $W_1 (W_ 0)) (&in (_W $W_1 $v_1) (VV $One))) (&in (_W $W_1 $e_ctr) (EE $COUNTER)))
     (G (Ls (Ext $W_2 $W_1) (Hs (h_ 1) $W_2) (Down $anyk (Cf (h_ 1) $e_ctr) (Cf (h_ 2) $e_2)))
        (∃ (Ext (W_ 3) $W_2) (&conj (Hs (h_ 2) (W_ 3)) (&in (_W (W_ 3) $e_2) (VV $COUNTER)))))
     (N (&= (h_ 2) (hsum (h_ 1)
                         (^^ (^^ (hp (pt $ell_1 $0:n) (pt $ell_2 $0:n)) (Mo "&OverBrace;")) $h_ctr))))
     (N (&= $e_2 (cur0 (&cm (&= $inc:s (Any $e_inc)) (&= $get:s (Any $e_get))))))
     (N (&:= $e_inc (Seq (Store $ell_1 (&+ (Deref $ell_1) $1:n)) (Store $ell_2 (&+ (Deref $ell_2) $1:n)))))
     (N (&:= $e_get (split2 (LetIn $v1 (Deref $ell_1)) (LetIn $v2 (Deref $ell_2))
                            (Seq (Assert (&== $v1 $v2)) $v1))))
     (N "取带有新的不变量" $i "的" (W_ 3) ":")
     (N (&:= (At (W_ 3) $i) $H_ctr
             (setI $h (∃ $n (&= (app $h $ell_1) (app $h $ell_2) $n:n)))))
     (G "" (Span (Hs (h_ 2) (W_ 3)) " (由" (&in $h_ctr $H_ctr) "完成)"))
     (G "" (&in (_W (W_ 3) $e_2) (VV $COUNTER)))
     (Sub (Span "情形" $inc:s ":")
          (G "" (&in (_W (W_ 3) (Any $e_inc)) (VV $1->1)))
          (G (Ext (W_ 4) (W_ 3)) (&in (_W (W_ 4) $e_inc) (EE $One)))
          (G (Ls (Ext (W_ 5) (W_ 4)) (Hs (h_ 3) (W_ 5)) (Down $anyk (Cf (h_ 3) $e_inc) (Cf (h_ 4) (e_ 4))))
             (∃ (Ext (W_ 6) (W_ 5)) (&conj (Hs (h_ 4) (W_ 6)) (&in (_W (W_ 6) (e_ 4)) (VV $One)))))
          (N "根据世界满足: " (&= (At (W_ 5) $i) $H_ctr))
          (N (&= (h_ 3) (hsum (pr_ $h $3)
                              (__ (__ (hp (pt $ell_1 $n:n) (pt $ell_2 $n:n)) (Mo "&UnderBrace;"))
                                  (: $in $H_ctr)))))
          (N "根据归约, 我们知道代码可以安全地执行, 并且我们得到"
             (&= (e_ 4) $unit) ", "
             (&= (h_ 4) (hsum (pr_ $h $3) (hp (pt $ell_1 (Num (&+ $n $1))) (pt $ell_2 (Num (&+ $n $1)))))) ".")
          (N "取" (&:= (W_ 6) (W_ 5)))
          (G "" (Span (Hs (h_ 4) (W_ 6)) " (根据" $H_ctr "的定义完成)"))
          (G "" (Span (&in (_W (W_ 6) $unit) (VV $One)) " (平凡)")))))
   (P (RI "语义可靠性") "我们再一次重新确立语义可靠性. 在这里我们只对实际的程序感兴趣, 所以我们将假定" $e
      "不包含任何位置. 首先, 我们补上缺失的定义:")
   (JHead "上下文关系" (GGd Γ))
   (MB (&:= (GGd Γ)
            (setI (Tr3 $k $W $gamma)
                  (&conj (&= (Dom $gamma) (Dom Γ))
                         (∀ (&in (&: $x $A) Γ) (InVd $k $W (app $gamma $x) $A)))))
       ".")
   (JHead "语义定型" (DTy1 $e $A))
   (MB (&:= (@ (DTy1 $e $A))
            (∀ $k $W (∀ $delta (∀ $gamma (&=> (&in (Tr3 $k $W $gamma) (GGd Γ))
                                               (InEd $k $W (app $gamma $e) $A))))))
       ".")
   (P "现在我们可以证明核心定理.")
   ((Theorem* #:id "e-67")
    (B "[语义可靠性] ") "如果" (DGTy Δ Γ $e $A) ", 那么" (DTy1 $e $A) ".")
   ((proof)
    "和以前一样, 我们通过对于" $e "的定型推导进行归纳, 并在每种情况下应用相容性引理. 我们在课上证明了解引用的相容性, 并在下面证明"
    $new:k "的相容性. 我们将赋值的相容性留作练习.")
   ((Lemma* #:id "e-68")
    (B "[一阶分配的相容性 (参见" (RN "new") ")] ")
    (Rules (Rule #f (DTy1 $e $a) (DTy1 (New $e) $refa))))
   ((proof)
    (Outline
     $G0
     (G (Span "(i) " (DTy1 $e $a)) (DTy1 (New $e) $refa))
     (G (Span "令" $delta ", " (&in (Tr3 $k $W $gamma) (GGd Γ))) (InEd $k $W (app $gamma (New $e)) $refa))
     (G "" (InEd $k $W (New (app $gamma $e)) $refa))
     (N "根据 (i), " (InEd $k $W (app $gamma $e) $a))
     (G (Ls (Span (&<= $j $k) ", " (Ext $W^ $W) ", " (InVd $j $W^ $v $a))
            (Span "根据取" (&= $K (New $hole)) "的绑定 (" (Ref "e-65") ")"))
        (InEd $j $W^ (New $v) $refa))
     (N (&< (&prime $j) $j) ", " (Ext $W^^ $W^) ", " (Hs $h $W^^) ", "
        (Down (&prime $j) (Cf $h (New $v)) (Cf $h^ $e^^)))
     (G "" (∃ (Ext $W^^^ $W^^) (&conj (Hs $h^ $W^^^) (InVd (&- $j (&prime $j)) $W^^^ $e^^ $refa))))
     (N "根据反演, " (&= (&prime $j) $1) ", " (&= $h^ (Upd $h $ell $v)) ", " (&= $e^^ $ell) ", "
        (&!in $ell (app $dom $h)))
     (G "" (∃ (Ext $W^^^ $W^^) (&conj (Hs $h^ $W^^^) (InVd (&- $j $1) $W^^^ $ell $refa))))
     (N "取" $W^^^:pick ".")
     (SubG (G "" (Ext $W^^^ $W^^))
           (N "平凡."))
     (SubG (G "" (Hs $h^ $W^^^))
           (N "这由" (Hs $h $W^^) ", 我们关于" $v "的假设, 以及" (Ref "e-62") "得出."))
     (SubG (G "" (InVd (&- $j $1) $W^^^ $ell $refa))
           (N "根据" (VV $refa) "的定义."))))
   ((Exercise* #:id "ex-54") "证明一阶赋值的相容性.")
   ((Lemma* #:id "e-69")
    (B "[一阶赋值的相容性] ")
    (Rules (Rule #f (DTy1 $e $refa) (DTy1 $e^ $a) (DTy1 (Store $e $e^) $One))))
   ((Exercise* #:id "ex-55") "证明一阶解引用的相容性.")
   ((Lemma* #:id "e-70")
    (B "[一阶解引用的相容性] ")
    (Rules (Rule #f (DTy1 $e $refa) (DTy1 (Deref $e) $a))))
   ((Exercise* #:id "ex-56")
    "在课堂上我们已经看到, 以朴素的方式扩展引用的值关系以允许高阶状态是行不通的, 因为它破坏了单调性. "
    "以下是朴素方法的一个略有不同的版本:"
    (MB (&:= (VVd $refA)
             (setI (Tr3 $k $W $ell)
                   (∃ $i (&sube (At $W $i) (setI (hp (pt $ell $v)) (InVd $k $W $v $A))))))
        ".")
    "这一改变保持单调性吗? 如果是, 那么它是引用的逻辑关系的一个合理的定义吗?")
   (H3. "协议" #:id "sec-4.7")
   (P "虽然上面呈现的模型让我们能够证明有趣的例子, 但是现在我们将看到其局限. 考虑以下程序."
      (MB (Defs (list $e $:= (LetIn $x (New $4:n)))
                (list $ $ (Lam $f $knot4))
                (list $ $: $11->1)))
      "选取以下不变量允许我们证明这个程序是安全的."
      (MB (cur0 (hp (pt $ell $4:n))) ".")
      "现在考虑以下程序."
      (MB $e:prog3)
      "虽然这两个程序本质上相似, 但是我们却难以想出一个在整个执行过程中保持为真, 并且仍然允许我们证明程序安全的不变量.")
   (P "为了解决这个问题, 我们可以用一个更强的不变量概念来扩展我们的模型, 我们称之为" (Q "协议") "或者" (Q "状态迁移系统")
      ". 我们以一个任意的状态集合" $State "来参数化我们的模型. 对于世界中的每个岛 (" (Q "不变量")
      "将不再是合适的术语), 我们存储这一抽象状态空间上的合法迁移, 当前的状态, 以及在每个抽象状态下所强制的堆不变量. "
      "世界扩展关系确保不变量和迁移永不改变, 但是当前的状态可以依照迁移而改变. "
      "于是, 世界满足就强制了由所有岛的当前状态所给出的不变量."
      (MB (Gram
           (list "不变量" $Inv $:=
                 (curb (Tab "right center left"
                            (list $Phi:n $: (Txt (app $P:script (&c* $State $State)) "&nbsp;(" $Phi:n "自反, 传递),"))
                            (list $c:n $: (: $State (Mo ",")))
                            (list $H:n $: (&-> $State (app $P:script $Heap))))))
           (list "世界" $W $in (: (_ $Cup $n) (^ $Inv $n)))
           (list "世界扩展" (@ (Ext $W^ $W)) $:=
                 (&conj (&>= (&abs $W^) (&abs $W)) (&= (&abs $W) $n)
                        (∀ (&in $i $1..n) $)))
           (list "" $ $
                 (Ind 2 (Lines (&= (Phi $W^) (Phi $W))
                               (: $conj (&= (H: $W^) (H: $W)))
                               (: $conj (&in (tu0 (c: $W) (c: $W^)) (Phi $W))))))
           (list "世界满足" (@ (Hs $h $W)) $:=
                 (&conj (&= (&abs $W) $n)
                        (∃ (: (h_ 1) $..h (h_ $n)) (&supe $h (hsum (h_ 1) $..h (h_ $n))))))
           (list "" $ $
                 (Ind 2 (: $conj (∀ (&in $i $1..n) (&in (h_ $i) (app (H: $W) (c: $W))))))))))
   ((Lemma* #:id "e-71")
    (B "[世界扩展是一个预序] ") $sup:ext "是自反和传递的.")
   (JHead "值关系" (VVd $A))
   (MB (ValRel
        (list (VVd $refa) $:=
              (curb (Lines
                     (: (Tr3 $k $W $ell) $\| (∃ $i (&= (At $W $i) $)))
                     (Ind 2 (cur0 (&cm (&:= $Phi:n (sup* $empty)) (&:= $c:n (sn $0))
                                       (&:= $H:n (Lam $blank (setI (hp (pt $ell $v)) (Ty $v $a)))))))
                     )))))
   (P "对于引用类型的情况, 我们断言存在一个不变量, 其确保该位置总是包含恰当类型的数据. 为此, 我们假定存在某个固定的状态" (sn $0)
      ", 这一不变量将处于该状态之中, 并且迁移关系是空关系的自反传递闭包" -- "换言之, 状态不能改变.")
   (P "其余的定义 (表达式关系, 上下文关系, 语义定型) 没有变化.")
   ((Exercise* #:id "ex-57")
    (B "[在" $Fmu! "+STS中] ") "本练习在" $Fmu! "中进行, 即System F" -- "全称类型和存在类型" -- "加上递归类型 (" $mu
    ") 以及状态 (" (Mo "!") "). 此外, 我们使用基于状态迁移系统 (STS) 的语义模型."
    (P "证明针对一阶引用的情况的相容性引理: " (New $e) ", " (Deref $e) ", " (Store $e_1 $e_2) "."))
   (P "这一模型现在足够强, 足以证明上面的例子以及许多有趣的真实程序的安全性.")
   ((Lemma* #:id "e-72")
    "回忆一下上面我们用来为引入状态迁移系统提供动机的示例程序."
    (MB $e:prog3)
    "现在我们可以证明" (&in (_W $W $e) (EE $11->1)) ".")
   ((proof)
    (Outline
     $G0
     (G "" (&in (_W $W_1 $e) (EE $11->1)))
     (G (Ls (Span (Ext $W_2 $W_1) ", " (Hs $h $W_2)) (Down $anyk $he (Cf (h_ 0) $e_0)))
        (∃ (Ext (W_ 3) $W_2) (&conj (Hs (h_ 0) (W_ 3)) (&in (_W (W_ 3) $e_0) (VV $11->1)))))
     (N (&!in $ell (app $dom $h)))
     (N (&= (h_ 0) (hsum $h (hp (pt $ell $3:n)))))
     (N (&= $e_0 (Lam $f (Seq (Store $ell $4:n) (Ap $f $unit) (AssEq $ell $4:n)))))
     (N "取以一个新的不变量" $i "扩展" $W_2 "的" (W_ 3) ":")
     (N (&:= (At (W_ 3) $i)
             (cur0 (&cm (&:= $Phi:n (sup* (cur0 (tu0 $s_3 $s_4)))) (&:= $c:n $s_3)
                        (&:= $H:n (Lam (sn $n) (cur0 (hp (pt $ell $n:n)))))))) ".")
     (N "{译注: 原文此处写作" (hp (pt $ell $n)) ", 漏掉了数码" $n:n "的上划线.}")
     (G "" (Span (Ext (W_ 3) $W_2) " (平凡)"))
     (G "" (Span (Hs (h_ 0) (W_ 3)) " (由" (&in (hp (pt $ell $3:n)) (app (H: (W_ 3)) $s_3)) "完成)"))
     (G "" (&in (_W (W_ 3) $e_0) (VV $11->1)))
     (SubG
      (N (Ext (W_ 4) (W_ 3)))
      (N (&in (_W (W_ 4) $v) (VV $1->1)))
      (G (Span "令" (&:= $e_1 (Seq (Store $ell $4:n) (Ap $v $unit) (AssEq $ell $4:n))))
         (&in (_W (W_ 4) $e_1) (EE $One)))
      (G (Ls (Span (Ext (W_ 5) (W_ 4)) ", " (Hs (h_ 1) (W_ 5))) (Down $anyk (Cf (h_ 1) $e_1) (Cf (h_ 2) $e_2)))
         (∃ (Ext $W_f (W_ 5)) (&conj (Hs (h_ 2) $W_f) (&in (_W $W_f $e_2) (VV $One)))))
      (N "为了选取" $W_f ", 我们需要知道" (h_ 2) "和" $e_2 "可能是什么, 所以我们需要符号地执行" $e_1 ".")
      (N "由" (Ext (W_ 5) (W_ 4) (W_ 3)) ", " (&= (At (W_ 5) $i) (At (W_ 3) $i)) ", 只是" (c: (W_ 5)) "可能是" $s_4 ".")
      (N "由" (Hs (h_ 1) (W_ 5)) "和不变量" $i ", " (&in $ell (app $dom (h_ 1))) ".")
      (N "所以" (&~>* (Cf (h_ 1) $e_1) (Cf (Upd (h_ 1) $ell $4:n) (@ (vAss)))))
      (N "且 (i) " (Down $anyk (Cf (Upd (h_ 1) $ell $4:n) (@ (vAss))) (Cf (h_ 2) $e_2)) ".")
      (N "现在, 我们需要执行" (vAss) ". 为此, 我们需要想出一个新的世界.")
      (N "令" (&= (At (W_ 6) $i) (At (W_ 5) $i)) ", 但" (&:= $c:n $s_4))
      (N "(ii) " (Hs (Upd (h_ 1) $ell $4:n) (W_ 6)))
      (N "根据" (Ref "e-73") ", 连同 (i) 和 (ii), 我们得到"
         (∃ (Ext (W_ 7) (W_ 6)) (&conj (Hs (h_ 2) (W_ 7)) (&in (_W (W_ 7) $e_2) (VV $One)))) ".")
      (N "取所给出的" (W_ 7) ".")
      (N "根据" $sup:ext "的传递性, " (Ext (W_ 7) (W_ 5)) "."))))
   ((Lemma* #:id "e-73")
    (B "[辅助" (Q "引理") "] ") (&in (_W (W_ 5) (@ (vAss))) (EE $One)) ". {译注: 这里漏掉了前提"
    (&= (c: (W_ 5)) $s_4) ", 下面的证明用到了它. 在" (Ref "e-72") "的证明中, " (c: (W_ 5)) "也可能是" $s_3
    ", 此时这一陈述一般不成立. 因此, 这里以及下面证明中的" (W_ 5) "应理解为那里的" (W_ 6) ", 那里的应用正是针对" (W_ 6) "的.}")
   ((proof)
    (Outline
     $G0
     (N "由" (&in (_W (W_ 4) $v) (VV $1->1)) ", 根据单调性, " (&in (_W (W_ 5) $v) (VV $1->1)) ".")
     (G "" (&in (_W (W_ 5) (@ (vAss))) (EE $One)))
     (N "根据假设以及" (VV $1->1) "的定义, " (&in (_W (W_ 5) (Ap $v $unit)) (EE $One)) ".")
     (N "我们以" (&:= $K (Seq $hole (AssEq $ell $4:n))) "应用" (Ref "e-65") " (绑定引理).")
     (G "" (∀ (Ext (W_ 6) (W_ 5)) (&in (_W (W_ 6) (AssEq $ell $4:n)) (EE $One))))
     (SubG
      (N (Ext (W_ 7) (W_ 6)) ", " (Ext (W_ 6) (W_ 5)))
      (N (Hs (h_ 4) (W_ 7)))
      (G (Down $anyk (Cf (h_ 4) (AssEq $ell $4:n)) (Cf (h_ 5) (e_ 5)))
         (∃ (Ext (W_ 8) (W_ 7)) (&conj (Hs (h_ 5) (W_ 8)) (&in (_W (W_ 8) (e_ 5)) (VV $One)))))
      (N (&= (app (h_ 5) $ell) $4:n) ", 因为" (Ext (W_ 7) (W_ 5)) "且" (&= (c: (W_ 5)) $s_4) ".")
      (N (&conj (&= (h_ 5) (h_ 4)) (&= (e_ 5) $unit)))
      (G "" (∃ (Ext (W_ 8) (W_ 7)) (&conj (Hs (h_ 4) (W_ 8)) (&in (_W (W_ 8) $unit) (VV $One)))))
      (N "通过取" (&:= (W_ 8) (W_ 7)) ", 这是平凡的."))))
   (H3. "状态与存在类型" #:id "sec-4.8")
   (P "我们呈现几个例子, 它们将引用和存在类型结合起来以编码有状态的抽象数据类型.")
   (H4. "Symbol ADT" #:id "sec-4.8.1")
   (P "考虑以下签名以及相应的 (有状态的) 实现."
      (MB (Defs
           (list $SYMBOL $:=
                 (: $exists $alpha $.
                    (Recd (list $mkSym $: (: (&-> $One $alpha) (Mo ",")))
                          (list $check $: (&-> $alpha $One)))))
           (list $Symbol $:= (LetIn $c (New $0:n)))
           (list $ $
                 (split2 $pack:k
                         (angb (: $int (Mo ",")
                                  (Recd (list $mkSym $:=
                                              (: (Any (split2 (LetIn $x (Deref $c))
                                                              (Seq (Store $c (&+ $x $1)) $x)))
                                                 (Mo ",")))
                                        (list $check $:= (Lam $x (Assert (&< $x (Deref $c))))))))
                         $as:k $SYMBOL))))
      "直觉上, 函数" $check "保证只有" $mkSym "可以生成类型为" $alpha "的值.")
   (P $Symbol "的安全性证明展示了语义类型和不变量如何能够以有趣的方式协同工作. 我们不去完整地走一遍证明, 而是给出将会与对应于引用"
      $c "的位置" $ell_c "相关联的不变量, 以及针对类型变量" $alpha "的语义类型."
      (MB (Defs
           (list (At $W $i) $:=
                 (Recd (list $Phi:n $:= (: (setI (tu0 (sn $n_1) (sn $n_2)) (@ (&>= $n_2 $n_1))) (Mo ",")))
                       (list $c:n $:= (: (sn $0) (Mo ",")))
                       (list $H:n $:= (Lam (sn $n) (cur0 (hp (pt $ell_c $n:n)))))))
           (list $alpha $\|->
                 (setI (tu0 $blank $W $n:n)
                       (&conj (&<= $0 $n) (&= (c: $W) (sn $m)) (&< $n $m))))))
      "{译注: 原文的" $H:n "中写作" (hp (pt $ell_c $n)) ", 漏掉了数码" $n:n "的上划线, 下一小节亦然.} "
      "注意, 指派给" $alpha "的语义类型是依据支配" $ell_c "的迁移系统来定义的. 因此, 随着" $ell_c
      "中的值增加, 该语义类型会随时间增长. 这之所以可能, 是因为当我们定义" $alpha
      "的解释时, 我们已经选取了新的世界, 于是我们知道我们的岛将具有哪个索引. 这类似于当我们定义岛时, 我们已经知道程序所选取的实际位置"
      $ell_c ".")
   (P "在" $Symbol "的安全性证明中, 我们知道" $mkSym "和" $check
      "都只会在我们确立不变量的那个世界的未来世界中被调用. 因此, 我们可以依赖于我们所建立的迁移的存在. "
      "我们所采取的迁移反映了程序中对" $c "的改变.")
   (P (RI "证明概要") "我们将上述内容称为一个" (Em "证明概要")
      ". 在这样的概要中, 我们只给出所选取的不变量, 语义类型的解释, 以及我们如何更新STS的状态.")
   (H4. "孪生抽象" #:id "sec-4.8.2")
   (P "以下签名表示一个可以生成两种不同类型的值 (红色和蓝色) 的ADT. " $check:r "函数保证来自不同" (Q "颜色")
      "的值永远不会相等. 有趣的是, 该ADT的实现方式是从同一个不断增加的计数器中选取红色和蓝色的值."
      (MB (Defs
           (list $TWIN $:=
                 (: $exists $alpha $. $exists $beta $.
                    (Recd (list $mkRed $: (: (&-> $One $alpha) (Mo ",")))
                          (list $mkBlue $: (: (&-> $One $beta) (Mo ",")))
                          (list $check:r $: (&-> (tu0 $alpha $beta) $One)))))
           (list $Twin $:= (LetIn $c (New $0:n)))
           (list $ $
                 (split2 $pack:k $pack:k
                         (Recd (list $mkRed $:=
                                     (: (Any (split2 (LetIn $x (Deref $c)) (Seq (Store $c (&+ $x $1)) $x))) (Mo ",")))
                               (list $mkBlue $:=
                                     (: (Any (split2 (LetIn $x (Deref $c)) (Seq (Store $c (&+ $x $1)) $x))) (Mo ",")))
                               (list $check:r $:= (Lam (tu0 $x $y) (Assert (&!= $x $y)))))))))
      "注意该实现并没有跟踪各个数被指派给了红色类型还是蓝色类型. 尽管如此, 我们仍能够证明这一实现是语义上安全的. "
      "我们不能完全依赖于物理状态来保证红色类型和蓝色类型的分离, 这也许并不令人惊讶. 我们使用所谓的" (Q "幽灵状态")
      ", 即仅存在于程序的验证之中的辅助状态.")
   (P "除了计数器的值" $n "之外, 我们的迁移系统还必须跟踪两个集合, 我们颇具暗示性地将其称为" $R "和" $B
      ". 这两个集合是不交的, 分别表示所生成的值 (在" $0 "和" $n "之间) 中属于红色类型和蓝色类型的部分.")
   (P "再一次, 我们将" $alpha "和" $beta "的语义类型与迁移系统联系起来, 以确保它们的解释可以随时间增长. "
      "然而, 这一次我们额外要求这些语义类型中的值分别属于" $R "或者" $B "."
      (MB (Defs
           (list (At $W $i) $:=
                 (Recd (list $Phi:n $:=
                             (: (curb (: (tu0 (sn $n $R $B) (sn $n^:m (&prime $R) (&prime $B))) $\|
                                         (Lines (&= (&uplus $R $B) (cur0 (: $0 $..h (&- $n $1))))
                                                (&= (&uplus (&prime $R) (&prime $B)) (cur0 (: $0 $..h (&- $n^:m $1))))
                                                (&cm (&<= $n $n^:m) (&sube $R (&prime $R)) (&sube $B (&prime $B))))))
                                (Mo ",")))
                       (list $c:n $:= (: (sn $0 $empty $empty) (Mo ",")))
                       (list $H:n $:= (Lam (sn $n $R $B) (cur0 (hp (pt $ell_c $n:n)))))))
           (list $alpha $\|->
                 (setI (tu0 $blank $W $n:n) (&conj (&= (c: $W) (sn $m $R $B)) (&in $n $R))))
           (list $beta $\|->
                 (setI (tu0 $blank $W $n:n) (&conj (&= (c: $W) (sn $m $R $B)) (&in $n $B))))))
      "给定这些定义, 证明" $Twin "的安全性是直接的. 当我们给出一个红色的值时, 我们更新我们状态的" $R
      "分量. 相应地, 当我们给出一个蓝色的值时, 我们更新" $B ". 在两种情况下, 我们都将" $n "分量增加一.")
   ((Exercise* #:id "ex-58")
    (B "[在" $Fmu! "+STS中] ") "考虑以下有状态的抽象数据类型. 我们假定给定了某些" (Em "一阶") "类型" $a "和" $b "."
    (MB (Defs
         (list $SUM $:=
               (: $exists $beta $.
                  (Recd (list $setA $: (: (&-> $a $beta) (Mo ",")))
                        (list $setB $: (: (&-> $b $beta) (Mo ",")))
                        (list $getA $: (: (&-> $beta (&+ $One $a)) (Mo ",")))
                        (list $getB $: (&-> $beta (&+ $One $b))))))
         (list $MySum $:= (Any (LetIn $x (New (Pair $1:n $1:n)))))
         (list $ $
               (Ind 2 (split2 $pack:k
                       (Recd (list $setA $:= (: (Lam $y (Store $x (Pair $1:n $y))) (Mo ",")))
                             (list $setB $:= (: (Lam $y (Store $x (Pair $2:n $y))) (Mo ",")))
                             (list $getA $:= (Any (LetIn (tu0 $c $d) (Deref $x))))
                             (list $ $ (Ind 1 (: (If (&== $c $1:n) (Inj $2 $d) (Inj $1 $unit)) (Mo ","))))
                             (list $getB $:= (Any (LetIn (tu0 $c $d) (Deref $x))))
                             (list $ $ (Ind 1 (If (&== $c $2:n) (Inj $2 $d) (Inj $1 $unit)))))))))
        )
    (P "客户只有在调用了两个setter之一以后才能得到" $beta "的一个元素. 这意味着getter可以依赖于数据已经被初始化这一事实.")
    (P "证明这一实现是语义上良类型的:"
       (MB (∀ $k $W (InV $k $W $MySum (&-> $One $SUM))) ".")
       "只给出一个证明" (Em "概要") " (即只给出不变量, 为" $beta "选取的语义类型, 以及STS如何更新)."))
   ((Exercise* #:id "ex-59")
    (B "[在" $Fmu! "+STS中] ") "考虑以下代码:"
    (MB (Defs
         (list $e_ctr $:= (LetIn $c (New $0:n)))
         (list $ $ (Ind 1 (Lam $n (: (If (&> $n (Deref $c)) (Store $c $n) $unit) (Mo ";")))))
         (list $ $ (Ind 2 (Any (Assert (&>= (Deref $c) $n)))))))
    "直觉上, 这个函数允许任何人将计数器" (Em "增加") "到他们所选择的值. 在每次增加之后, 都会返回一个小小的存根, 它断言计数器再也不会低于给定的"
    $n "."
    (P "证明" $e_ctr "是安全的:"
       (MB (∀ $k $W (InE $k $W $e_ctr (&-> $int (@ $1->1)))) ".")
       "遵循先前描述的约定 (其中步索引被忽略), 给出一个证明" (Em "大纲") ", 而不是证明概要."))
   ((Exercise* #:id "ex-60")
    (B "[在" $Fmu! "+Inv中] ") "本练习在" $Fmu! "以及带有普通不变量 (即没有STS) 的语义模型中进行."
    (P "当我们开始为带有状态的语言构建语义模型时, 我们限制了" (Em "类型系统")
       ", 使其只允许将一阶数据存储到堆中. 这对于模型的语义可靠性证明是必要的. 然而, 我们没有改变语言的操作语义: "
       "我们仍然可以编写使用高阶状态的程序, 只是我们不会自动得到它们的安全性. "
       "不过, 在某些特定的情况下, 高阶状态的使用实际上可以在我们的模型中得到证成.")
    (P "考虑以下简单的程序:"
       (MB (&:= $e_id (Lam $f (Let $x (New $f) (Lam $y (Ap (Deref $x) $y))))) ".")
       "证明" $e_id "是语义上良类型的: 对于任意的封闭类型" (&cm $A $B) ", 证明"
       (MB (∀ $k $W (InV $k $W $e_id (&-> (@ (&-> $A $B)) (@ (&-> $A $B))))) ".")
       "遵循先前描述的约定 (其中步索引被忽略), 给出一个证明" (Em "大纲") ", 而不是证明概要."))
   (H3. "语义上良类型的表达式是安全的" #:id "sec-4.9")
   (P "以下定理告诉我们, 为了证明一个封闭的表达式是安全的" -- "或者用我们以前的说法, " (Em "可进展的") --
      "证明该表达式是语义上良类型的就" (Em "足够充分") "了.")
   ((Theorem* #:id "e-74")
    (B "[充分性] ") "如果" (: $vDash (&: $e $A)) ", 那么对于所有满足" (&~>* $he $he^) "的" (&cm $h $e^ $h^)
    ", 要么" $e^ "是一个值, 要么" $he^ "可以走一步. {译注: 原文将归约的结果写作" (Cf $e^ $h^)
    ", 下面的证明亦然, 应为笔误.}")
   ((proof)
    (Outline
     $G0
     (N "(i) " (: $vDash (&: $e $A)))
     (G (&~>* $he $he^) (Span $e^ "是一个值, 或者" $he^ "可以走一步"))
     (G (Span "设" $he^ "不能再走任何一步.") (Span $e^ "是一个值"))
     (N "(在这里我们利用了归约关系" $~> "是可判定的这一事实.)")
     (N "所以" (Down $j $he $he^) ".")
     (N "由 (i), 有" (∀ $k $W (InE $k $W $e $A)) ".")
     (N "我们以" (&:= $k (&+ $j $1)) "和" (&:= (&cm $W $W^) (bra0 (Mspace #:attr* '((width "0.3em"))))) "来实例化它.")
     (N "平凡地可以看出" (Hs $h $W) ".")
     (N "所以我们有某个" $W^^ "使得" (&conj (Ext $W^^ $W^) (Hs $h^ $W^^) (InV $1 $W^^ $e^ $A)) ".")
     (N "因此" $e^ "是一个值.")))))
