#lang racket
(provide cats_for_pl_p9)
(require "cats_for_pl_defs.rkt")
;local notation
;in display style Firefox would enlarge the default &oplus;
(define $oplus (Mo "&oplus;" #:attr* '((largeop "false"))))
(define-infix* (&oplus $oplus))
(define-font* Pid
  ($Nat "Nat")
  ($List "List")
  ($BitVec "BitVec")
  ($zero "zero")
  ($succ "succ")
  ($rec "rec")
  ($map "map")
  ($fold "fold")
  ($pos "pos")
  ($not "not")
  ($even "even")
  ($length "length")
  ($case "case")
  ($of "of")
  ($inl:pl "inl")
  ($inr:pl "inr")
  ($A:pl "A")
  ($D:pl "D")
  ($T:pl "T")
  ($a:pl "a")
  ($b:pl "b")
  ($c:pl "c")
  ($f:pl "f")
  ($n:pl "n")
  ($t:pl "t")
  ($xs:pl "xs"))
(define-font* Sf
  ($inl "inl")
  ($inr "inr")
  ($Fam "Fam")
  ($Alg "Alg"))
(define $Ob (Mi "Ob"))
(define $ell (Mi "&ell;"))
(define $xs (It "xs"))
(define $f_even (_ (Pid "f") $even))
(define $f_length (_ (Pid "f") $length))
(define $alpha_even (_ $alpha $even))
(define $alpha_not (_ $alpha $not))
(define $alpha_length (_ $alpha $length))
(define $rec_Nat (_ $rec $Nat))
(define $rec_A (_ $rec $A:pl))
(define $c_1:pl (_ $c:pl $1))
(define $c_2:pl (_ $c:pl $2))
(define $e_z (_ $e $z))
(define $e_s (_ $e $s))
(define $f_z (_ $f $z))
(define $f_s (_ $f $s))
(define $f_c (_ $f $c))
(define $f~ (^ $f (Mo "&sim;" #:attr* '((lspace "0") (rspace "0")))))
(define $u_f (_ $u (&cm $f_1 $f_2)))
(define $FA (: $F $A))
(define $FB (: $F $B))
(define $muF (: $mu $F))
(define $AlgF (_ $Alg $F))
(define $F_Nat (_ $F $Nat))
(define $F_Bool (_ $F $Bool))
(define $F_List (_ $F (_ $List $A:pl)))
(define $F_SelfTree (_ $F (Pid "SelfTree")))
(define $in_F (_ (Sf "in") $F))
(define $Fin_F (split2 $F $in_F))
(define $FamSet (app $Fam $Set))
(define $FamSet_A (_ $FamSet $A))
(define $1+1 (&oplus $1 $1))
(define (⊢ x) (: $vdash x))
(define (dot x e) (: x $. e))
(define $mut.tau (: $mu $t $. $tau))
(define $t.tau (dot $t $tau))
(define $x.e_s (dot $x $e_s))
(define $x.e_1 (dot $x $e_1))
(define $x.e^ (dot $x $e^))
(define (IfR t e) (appl $if t e))
(define (RecNat . x*) (apply appl $rec_Nat x*))
(define $recNat (RecNat $e_z $x.e_s))
(define $rec.e_1 (app $rec $x.e_1))
(define (Map a b) (app (app $map a) b))
(define $e_1:map (Subst $e_1 (Map $e_2 (dot $y (app $rec.e_1 $y))) $x))
(define $F_BitVec (_ $F $BitVec))
(define $unit:pl (Mi "()"))
(define (Stack . r*)
  (apply Tab #:attr* '((rowspacing "1em")) "center" (map list r*)))
;banana brackets
(define $lban (Mo "&#x2987;" #:attr* '((form "prefix") (stretchy "false") (lspace "0") (rspace "0"))))
(define $rban (Mo "&#x2988;" #:attr* '((form "postfix") (stretchy "false") (lspace "0") (rspace "0"))))
(define (ban x) (: $lban x $rban))
(define (banF x) (_ (ban x) $F))
(define $ban_in (ban $Fin_F))
(define $Fban_in (: $F $ban_in))
(define $A:in (tu0 $A $in_F))
(define $FA:Fin (tu0 $FA $Fin_F))
;numbered diagram
(define (CDN n cd)
  (Div #:attr* `((id ,(string-append "eq-" n)) (style "position: relative"))
       cd
       (Div #:attr* '((style "position: absolute; right: 0; top: 50%; transform: translateY(-50%)"))
            (format "(~a)" n))))
(define (DRef n) (link (string-append "eq-" n) (format "图(~a)" n)))
;highlighted (blue) edge between two nodes
(define ((BE from to label #:side [side -1] #:d [d 13] #:pos [pos 1/2]) tbl)
  (define a (hash-ref tbl from))
  (define b (hash-ref tbl to))
  (define p (pt (node-x a) (node-y a)))
  (define q (pt (node-x b) (node-y b)))
  (define u (vec-normalize (pt- q p)))
  (define n (vec (- (vec-y u)) (vec-x u)))
  (define start (pt+ p (vec* (box-gap a u) u)))
  (define end (pt+ q (vec* (- (box-gap b u)) u)))
  (define back (pt+ end (vec* -8 u)))
  (define lp (pt+ (pt-lerp start end pos) (vec* (* side d) n)))
  (G (G #:attr* '((stroke "blue") (stroke-width "1.6"))
        (:line start end)
        (:line (pt+ back (vec* 5 n)) end)
        (:line (pt+ back (vec* -5 n)) end))
     (:math (pt-x lp) (pt-y lp) #:w 90 #:h 24 #:color "blue" label)))
;the two squares in the proof of Lambek's lemma
(define (lambek-squares diagonal?)
  (apply CD 400 190
         `((a . ,(N 50 30 $FA #:w 30)) (b . ,(N 200 30 (app $F $FA) #:w 50)) (c . ,(N 350 30 $FA #:w 30))
           (a^ . ,(N 50 125 $A #:w 20)) (b^ . ,(N 200 125 $FA #:w 30)) (c^ . ,(N 350 125 $A #:w 20)))
         `(,(E 'a 'b $Fban_in) ,(E 'b 'c $Fin_F)
           ,(BE 'a 'a^ $in_F #:side 1 #:d 18)
           ,(E 'b 'b^ $Fin_F #:d 24)
           ,(E 'c 'c^ $in_F #:d 18)
           ,(BE 'a^ 'b^ $ban_in #:side 1 #:d 15) ,(E 'b^ 'c^ $in_F)
           ,(Draw (:path "M 62 136 Q 200 190 338 136" #:arrow? #t)
                  (:math 200 177 (Id $A)))
           ,@(if diagonal? (list (BE 'a 'b^ (Id $FA) #:d 14)) '()))))
(define cats_for_pl_p9
  (list
   (H2. #:id "ch-20" "类型精化作为索引归纳类型")
   (P (Note "本章由Joseph Rotella撰写.")
      "在用简单类型语言编写代码的过程中, "
      "人们可能会发现自己希望基于一个类型的值的某种" (Q "特征") "来约束这些值. "
      "例如, 当编写列表或者树上的函数时, 我们或许想要对输入的长度或高度施加约束, "
      "或者确保其所存储的值符合某个前置条件. "
      "一个经典的例子是列表的" (Code "zip") "操作: "
      "这个函数的作者可能希望强制要求其参数具有相同的长度.")
   (P (Em "精化类型") " (refinement type) 丰富了简单类型系统, 使得程序员能够表达这样的约束. "
      "例如, 长度为" (Code "n") "的列表的类型可以写成"
      (MB (setI (&: $xs:pl (split2 $List $A:pl)) (&= (app $length $xs:pl) $n:pl))))
   (P "在依赖类型语言中, 这样的精化类型可以朴素地翻译为依赖序对, "
      "将列表满足长度约束的证明附加在列表之上:"
      (MB (: (__ $sum (&: $xs (split2 $List $alpha))) (&= (app $length $xs) $n))))
   (P "然而, 依赖类型容许一种更优雅的编码: 这样的约束可以经由类型索引直接"
      (Q "烘焙进") "归纳类型的定义之中, 从而保证所有居留于该类型的值都是由构造保证正确的. "
      "例如, 我们上面的例子会产生长度索引的向量的类型: "
      (Note "在本章里, 我们会用一种类似于Lean 4的语法来编写代码片段, "
            "不过我们假定所有的构造子都位于全局命名空间之中. "
            "熟悉Agda的读者可以将" (Code "inductive") "读作" (Code "data")
            ", 将" (Code "Type") "读作" (Code "Set") ".")
      (CodeB "inductive Vector (A : Type) : Nat -> Type
  | vnil  : Vector A 0
  | vcons : {n : Nat} -> A -> Vector A n -> Vector A (succ n)"))
   (P "类型" (Code "Vector") "自然地将简单类型设定下的" (Code "length") "精化内化了. "
      "在本章中, 我们将使用一种范畴论的构造来将这种变换推广至任意的归纳类型和一大类精化. "
      "换言之, 我们回答以下问题: 简单类型语言中的一个类型的精化, "
      "如何能够被翻译为依赖类型语言中的一个索引归纳类型?")
   (P "尽管这个问题充当了我们的动机, 但本章的实际目标有三:"
      (Ul (Li "给出归纳类型和索引归纳类型的一种范畴语义的说明;")
          (Li "以上述翻译的形式来展示这些工具的一个应用; 以及")
          (Li "为" (Em "纤维化") "的研究提供启发性的直觉, 遗憾的是我们在此没有篇幅来讨论它.")))
   (P "本章的内容很大程度上基于Atkey, Johann和Ghani的工作 " (Cites 2)
      ". 关于归纳类型的第一节的内容还借鉴了Wadler的" (Q "Recursive Types for Free!") " "
      (Cites 36) ", 以及New对于类似材料的讲授的听课笔录 " (Cites 28) ".")
   (H3. #:id "sec-20.1" "范畴化归纳类型")
   (P "我们首先为我们的范畴论工具箱增添一个新的编程语言特性: 归纳数据类型的定义.")
   (H4. #:id "sec-20.1.1" "为何需要更多的构造?")
   (P "让我们先来考虑一下, 为什么我们现有的语义发展所提供的设施不足以在完全的一般性下表达归纳类型定义. "
      "这一点或许不是一目了然的: 例如, 正如我们之前所看到的, 布尔的数据类型"
      (CodeB "inductive Bool : Type where
  | true  : Bool
  | false : Bool")
      "的元素同构于" (&oplus $Unit $Unit) "的元素, 而后者我们在范畴上解释为" $1+1
      ". 我们甚至可以建模有限的参数化数据类型: option数据类型"
      (CodeB "inductive Option (A : Type) : Type where
  | some : A -> Option A
  | none : Option A")
      "的元素同构于" (&oplus $A:pl $Unit) "的元素, 而后者我们解释为"
      (&oplus (deno $A:pl) $1) " (假定我们能够解释" $A:pl
      "). 更一般地, 要解释一个给定的归纳类型的元素, "
      "我们可以将构造子的每个参数当作积中的一项, 然后将各个构造子的表示加在一起. "
      "那么, 问题出在哪里呢?")
   (P "你也许注意到了, 我们上面的措辞" -- "解释由定义诱导的" (Q "类型的元素")
      ", 而非" (Q "定义") "本身" -- "有点兜圈子: 这是有意为之的. "
      "一个归纳类型不仅仅由其基础居留元所刻画, 也由" (Em "映入") "该类型的映射 "
      "(即其构造子形式) 所刻画. "
      "一个归纳类型还配备有一个" (Em "递归子") " (recursor) (也被称为"
      (Em "迭代子") " (iterator) 或者" (Em "折叠") " (fold)), "
      "它使得该类型上的递归定义成为可能. "
      "上面的说明只描述了类型本身所指称的对象, 并没有直接刻画归纳定义的这些方面.")
   (P "此外" -- "也是更成问题的" -- "我们目前还缺乏相应的设施来为无限的归纳类型提供一般性的范畴论说明, "
      "例如自然数的类型"
      (CodeB "inductive Nat : Type where
  | zero : Nat
  | succ : Nat -> Nat")
      "或者列表的类型"
      (CodeB "inductive List (A : Type) : Type where
  | nil  : List A
  | cons : A -> List A -> List A")
      "因为我们之前用来给出lambda演算的语义的那些工具" -- "(有限)(余)积, 指数对象, 以及始对象和终对象"
      -- "并不容许构造元数无界的和与积. "
      "为了给出一般归纳定义的完整说明, 我们将需要开发一些新的工具 (并给一些旧的工具派上新的用场).")
   (P "我们将使用把PL概念翻译到范畴论的标准方法来引出我们对于归纳数据类型的翻译: 翻译推理规则. "
      "具体来说, 我们会将布尔和自然数的推理规则翻译为范畴论的构造, "
      "然后观察出一些模式, 它们使得我们能够将这些翻译推广至任意的归纳类型.")
   (H4. #:id "sec-20.1.2" "范畴化布尔")
   (P "首先, 我们回到类型" $Bool "的例子. 其构造子由以下定型规则刻画:"
      (MB (Rules (Rule "T-true" (⊢ (&: $true $Bool)))
                 (Rule "T-false" (⊢ (&: $false $Bool))))))
   (P "注意, 我们写下的这些规则带有空的上下文, 而不是任意的" $Gamma
      ". 回忆一下, 空上下文由终对象" $1 "表示, 因而这些规则对应于两个" (Em "全局元素")
      (&: (&cm $true $false) (&-> $1 (deno $Bool))) "的存在.")
   ((Def "101" "全局元素")
    "在一个具有终对象的范畴中, 对象" $A "的一个" (Em "全局元素") " (global element) 是一个态射"
    (&-> $1 $A) ". 它是对象" $A "的一个" (Q "元素") "的范畴论解释.")
   (P "在这里, 我们对于全局元素的使用对应于这样的事实, 即" $true "和" $false
      "是由" $Bool "所指称的" (Q "集体") "中的特异成员. 上面的规则翻译为以下的图:"
      (CD 320 50
          `((a . ,(N 30 32 $1 #:w 10)) (b . ,(N 160 32 (deno $Bool) #:w 52)) (c . ,(N 290 32 $1 #:w 10)))
          (E 'a 'b $true) (E 'c 'b $false #:side 1)))
   (P "然而, 我们也想要能够从我们的归纳类型" (Em "映出") ". 为了做到这一点, "
      "我们必须定义布尔类型的递归子, 它的标准名称是" $if ": "
      (Note "我们将采用这样的约定, 即把递归子的" (Em "主前提") " (major premise) (也就是"
            (Q "在其上进行递归") "的那个值) 写作最后一个参数. "
            "这与函数式编程中的通常记号相反, 但与范畴论的表述更为契合.")
      (MB (Rule "T-if" (⊢ (&: $t $tau)) (⊢ (&: $e $tau))
                (!- (&: $b $Bool) (&: (app (IfR $t $e) $b) $tau)))))
   (P "递归子在操作上由" $beta "律和" $eta "律刻画. " $beta "律是说, " $if
      "应该" (Q "正确地分情形") ": 对于输入" $true ", 它应该求值至其" (Q "then")
      "分支; 而对于输入" $false ", 它应该求值至其" (Q "else") "分支. 与此同时, " $eta
      "律是说, " (Q "行为像" $if "的东西在判断上等于" $if)
      "; 人们可以将其想成是函数外延性的一种受限形式:"
      (MB (Stack
           (Rules (Rule (_^ $beta $1 $if) (⊢ (&: $t $tau)) (⊢ (&: $e $tau))
                       (⊢ (&: (&equiv (app (IfR $t $e) $true) $t) $tau)))
                 (Rule (_^ $beta $2 $if) (⊢ (&: $t $tau)) (⊢ (&: $e $tau))
                       (⊢ (&: (&equiv (app (IfR $t $e) $false) $e) $tau))))
           (Rule (^ $eta $if)
                 (!- (&: $x $Bool) (&: $d $tau))
                 (⊢ (&: (&equiv (Subst $d $true $x) $t) $tau))
                 (⊢ (&: (&equiv (Subst $d $false $x) $e) $tau))
                 (!- (&: $x $Bool) (&: (&equiv $d (app (IfR $t $e) $x)) $tau))))))
   (P "正如我们之前对于等式定律的翻译一样, " $beta "律对应于态射的相等, 而" $eta
      "律则是一个唯一性判准. 特别地, " $beta "律要求, 如果我们有态射"
      (&: (&cm $t $e) (&-> $1 (deno $tau))) ", 那么" (&= (&compose (IfR $t $e) $true) $t)
      "且" (&= (&compose (IfR $t $e) $false) $e) ". 与此同时, " $eta
      "律是说, 如果我们有某个表达式" $d ", 使得它可以替换前面两个等式中的" (IfR $t $e) " "
      (Note "回忆一下, 我们将替换解释为态射的复合.")
      -- "即" (&equiv (&compose $d $true) $t) "且" (&equiv (&compose $d $false) $e)
      -- "那么它就等于递归子: 换言之, 递归子指称满足这些等式的唯一态射. "
      "将这些放在一起, 我们就得到了以下这对交换三角形:"
      (CD 320 145
          `((a . ,(N 30 32 $1 #:w 10)) (b . ,(N 160 32 (deno $Bool) #:w 52)) (c . ,(N 290 32 $1 #:w 10))
            (d . ,(N 160 125 (deno $tau) #:w 26)))
          (E 'a 'b $true) (E 'c 'b $false #:side 1)
          (E 'a 'd $t #:side 1) (E 'c 'd $e)
          (E 'b 'd (IfR $t $e) #:dashed? #t #:side 1 #:d 31 #:pos 2/5)))
   (P "出于一些很快就会明了的理由, 将这些三角形展开为方块会有所帮助:"
      (CDN "20.1"
           (CD 320 145
               `((a . ,(N 30 32 $1 #:w 10)) (b . ,(N 160 32 (deno $Bool) #:w 52)) (c . ,(N 290 32 $1 #:w 10))
                 (a^ . ,(N 30 125 $1 #:w 10)) (d . ,(N 160 125 (deno $tau) #:w 26)) (c^ . ,(N 290 125 $1 #:w 10)))
               (E 'a 'b $true) (E 'c 'b $false #:side 1)
               (E 'a 'a^ (Id $1) #:side 1 #:d 16) (E 'c 'c^ (Id $1) #:d 16)
               (E 'a^ 'd $t) (E 'c^ 'd $e #:side 1)
               (E 'b 'd (IfR $t $e) #:dashed? #t #:side 1 #:d 31))))
   ((Ex "20.1")
    "验证" $1+1 "是" (deno $Bool) "的一个合适选择. " (&cm $true $false) "和"
    (IfR $t $e) "的指称是什么?")
   (H4. #:id "sec-20.1.3" "范畴化自然数")
   (P "现在我们对自然数执行类似的翻译. 类型" $Nat "有两个构造子, " $zero "和" $succ
      ", 并且配备有一个递归子" (app (appl $rec $e_z $x.e_s) $n) ". 注意, 与" $if "不同, " $Nat
      "的递归子在后继的情形里绑定了一个变量: 它将会是在" $n
      "的子结构上对递归子求值所得的递归结果. 定型规则如下所示:"
      (MB (Stack
           (Rules (Rule "T-zero" (⊢ (&: $zero $Nat)))
                 (Rule "T-succ" (!- (&: $n $Nat) (&: (app $succ $n) $Nat))))
           (Rule "T-natrec" (⊢ (&: $e_z $tau)) (!- (&: $x $tau) (&: $e_s $tau))
                 (!- (&: $n $Nat) (&: (app $recNat $n) $tau)))))
      (TNote "在最后一条规则以及下面的两条" $beta "规则中, 前提" (!- (&: $x $tau) (&: $e_s $tau))
             "原文均写作" (!- (&: $x $Nat) (&: $e_s $tau)) ", 应为笔误, 因为" $x "绑定的是类型为" $tau "的递归结果."))
   (P "递归子的" $beta "规则表达了其作为自然数的结构上的折叠的行为: "
      "将递归子应用于零会求值至第一个分支, 而将其应用于一个后继则会将" $x
      "绑定到在其前驱上进行折叠的递归结果, 然后求值" $e_s ":"
      (MB (Stack
           (Rule (_^ $beta $z $rec_Nat) (⊢ (&: $e_z $tau)) (!- (&: $x $tau) (&: $e_s $tau))
                (⊢ (&: (&equiv (app $recNat $zero) $e_z) $tau)))
           (Rule (_^ $beta $s $rec_Nat)
                 (⊢ (&: $e_z $tau)) (!- (&: $x $tau) (&: $e_s $tau)) (⊢ (&: $n $Nat))
                 (⊢ (&: (&equiv (app $recNat (app $succ $n))
                                 (Subst $e_s (app $recNat $n) $x))
                         $tau))))))
   (P "最后, " $eta "规则是说, 任何满足以上等式的表达式" $e "都等于相应的递归子应用:"
      (MB (Rule (^ $eta $rec_Nat)
                (Tab "center"
                     (list (split8 (!- (&: $y $Nat) (&: $e $tau))
                                   (⊢ (&: (&equiv (Subst $e $zero $y) $e_z) $tau))))
                     (list (!- (&: $n $Nat)
                               (&: (&equiv (Subst $e (app $succ $n) $y) (Subst $e_s (Subst $e $n $y) $x)) $tau))))
                (!- (&: $y $Nat) (&: (&equiv $e (app $recNat $y)) $tau))))
      (TNote "第三个前提中的" (Subst $e_s (Subst $e $n $y) $x) "原文写作" (Subst $e_s $e $x)
             ", 应为笔误, 因为该前提的上下文中没有" $y "."))
   (P "和布尔的情况一样, 对于自然数的规则进行范畴化会产生一个表示类型" $Nat
      "的对象, 每个构造子各对应一个态射, 以及对于每对与构造子" (Q "平行") "的"
      (Q "组合函数") "态射, 都有唯一一个由递归子指称的态射. "
      (Note "注意到, 通过回忆替换被解释为复合, 我们从" $eta "律得到了唯一性条件. 和" $Bool
            "的相应条件一样, 这个唯一性条件是说, 任何满足" $beta "等式" (&= (&compose $e $zero) $e_z)
            "和" (&= (&compose $e $succ) (&compose $e_s $e)) "的态射" $e "都等于相应的递归子态射. "
            (TNote "后一个等式原文写作" (&= (&compose $e $succ) $e_s) ", 应为笔误."))
      "不过, 在自然数的情形下, 所得到的构造有一个特殊的名字: " (Em "自然数对象") ".")
   ((Def "102" "自然数对象")
    "笛卡尔闭范畴" $CCCC "中的一个" (Em "自然数对象") " (natural numbers object) 由以下部分构成:"
    (Ul (Li $CCCC "的一个对象" $N ", 以及")
        (Li "态射" (func $z $1 $N) "和" (func $s $N $N) ","))
    "使得对于" $CCCC "的每个对象" $A "和每对态射" (func $f_z $1 $A) "和" (func $f_s $A $A)
    ", 都存在唯一的态射" $u "使得以下的图交换:"
    (CD 300 140
        `((a . ,(N 30 30 $1 #:w 10)) (b . ,(N 150 30 $N #:w 16)) (c . ,(N 270 30 $N #:w 16))
          (b^ . ,(N 150 120 $A #:w 16)) (c^ . ,(N 270 120 $A #:w 16)))
        (E 'a 'b $z) (E 'c 'b $s #:side 1) (E 'a 'b^ $f_z #:side 1)
        (E 'b 'b^ $u #:dashed? #t) (E 'c 'c^ $u #:dashed? #t)
        (E 'c^ 'b^ $f_s #:side 1))
    (TNote "原文的图中将" $f_z "和" $f_s "写作" $e_z "和" $e_s ", 应为笔误."))
   (P "在这里, " $u "是" $recNat ". 和之前一样, 转而将这个图看成一对方块会有所帮助:"
      (CDN "20.2"
           (CD 480 145
               `((a . ,(N 60 32 $1 #:w 10)) (b . ,(N 210 32 (deno $Nat) #:w 44)) (c . ,(N 360 32 (deno $Nat) #:w 44))
                 (a^ . ,(N 60 125 $1 #:w 10)) (b^ . ,(N 210 125 (deno $tau) #:w 26)) (c^ . ,(N 360 125 (deno $tau) #:w 26)))
               (E 'a 'b $zero) (E 'c 'b $succ #:side 1)
               (E 'a 'a^ (Id $1) #:side 1 #:d 16)
               (E 'b 'b^ $recNat #:dashed? #t #:side 1 #:d 61 #:lw 120)
               (E 'c 'c^ $recNat #:dashed? #t #:d 61 #:lw 120)
               (E 'a^ 'b^ $e_z) (E 'c^ 'b^ $e_s #:side 1))))
   ((Ex "20.2")
    "给出" (Em "扩展自然数") "的类型的一个范畴论解释, 所谓扩展自然数, "
    "即自然数的类型扩展以一个额外的表示无穷的元素, 其定义如下:"
    (CodeB "inductive ExtNat : Type where
  | zero : ExtNat
  | succ : ExtNat -> ExtNat
  | inf  : ExtNat")
    (Em "提示:") " 所得的图看起来会与前面两个例子略有不同.")
   (H4. #:id "sec-20.1.4" "归纳类型的一般性范畴化")
   (P "现在让我们来盘点前面的例子, 并推广我们所看到的东西. 在上面的每个翻译中, 我们都做了以下的事情:"
      (Ul (Li "首先, 将归纳类型的构造子解释为从构造子的定义域的解释到类型的指称的态射. 也就是说, " $T:pl
              "的一个构造子" (func $c:pl $D:pl $T:pl) "变为一个态射"
              (Func (deno $D:pl) $c:pl (deno $T:pl)) ".")
          (Li "然后, 将递归子解释为, 对于每集映入" $A "的" (Q "与构造子平行") "的态射, 都有唯一一个态射"
              (&-> (deno $T:pl) $A) ". 所谓与构造子平行的态射, 即从第" $i "个构造子的定义域 (其中" (deno $T:pl)
              "已被替换为" $A ") 映入" $A "的态射" $t_i ". 例如, 如果" $T:pl "有两个构造子"
              (MB (func $c_1:pl $Bool $T:pl) (Mtext "&nbsp;和&nbsp;")
                  (func $c_2:pl (&c* $T:pl $Nat) $T:pl) ",")
              "那么其递归子被解释为, 对于所有的对象" $A "和态射"
              (MB (func $f_1 (deno $Bool) $A) (Mtext "&nbsp;和&nbsp;")
                  (func $f_2 (&c* $A (deno $Nat)) $A) ",")
              "都有唯一一个态射" (func $u_f (deno $T:pl) $A) ", 使得以下方块交换: "
              (Note "给定态射" (func $f $X $Z) "和" (func $g $Y $W) ", 我们用" (&c* $f $g) "来表示态射"
                    (&: (tupa0 (&compose $f $pi_1) (&compose $g $pi_2))
                        (&-> (&c* $X $Y) (&c* $Z $W))) ".")
              (CD 520 145
                  `((a . ,(N 80 32 (deno $Bool) #:w 52)) (b . ,(N 220 32 (deno $T:pl) #:w 26))
                    (c . ,(N 370 32 (&c* (deno $T:pl) (deno $Nat)) #:w 84))
                    (a^ . ,(N 80 125 (deno $Bool) #:w 52)) (b^ . ,(N 220 125 $A #:w 20))
                    (c^ . ,(N 370 125 (&c* $A (deno $Nat)) #:w 78)))
                  (E 'a 'b $c_1) (E 'c 'b $c_2 #:side 1)
                  (E 'a 'a^ (_ $id (deno $Bool)) #:side 1 #:d 32)
                  (E 'b 'b^ $u_f #:dashed? #t #:d 26)
                  (E 'c 'c^ (&c* $u_f (_ $id (deno $Nat))) #:d 56 #:lw 120)
                  (E 'a^ 'b^ $f_1) (E 'c^ 'b^ $f_2 #:side 1))
              (TNote "图中右下角的对象原文写作" (&c* $A (deno $Bool)) ", 应为笔误."))))
   (P "这个过程是一种有用的启发式方法, 但还不是对于归纳类型的精确的范畴论说明. "
      "例如, 第二步中所执行的" (Q "替换") "仅仅是一个句法操作. 现在我们要使得这个范畴论翻译更加精确.")
   (P "我们从合并我们的交换方块开始. 观察到, 任何具有多个构造子的归纳类型都可以等价地表达为只具有单独一个构造子, "
      "其定义域是原来的各个构造子的定义域之和. 也就是说, 构造子"
      (&cm (func $c_1 $A $T) (func $c_2 $B $T)) "和" (func $c_3 $C $T)
      "可以等价地由单独一个构造子" (func $c (&oplus $A $B $C) $T) "表示. 于是, 递归子由单独一个与构造子"
      (Q "平行") "的态射参数化, 这个态射从一个" $A "上的类似的余积映入" $A ".")
   (P "将这种改写应用于" (DRef "20.2") "中所描绘的" $Nat "数据类型, 我们得到"
      (CD 500 160
          `((a . ,(N 180 32 (&oplus $1 (deno $Nat)) #:w 76)) (b . ,(N 340 32 (deno $Nat) #:w 44))
            (a^ . ,(N 180 125 (&oplus $1 $A) #:w 44)) (b^ . ,(N 340 125 $A #:w 20)))
          (E 'a 'b (li0 $z $s)) (E 'a^ 'b^ (li0 $f_z $f_s) #:side 1 #:d 15)
          (E 'a 'a^ (&oplus (Id $1) (RecNat (li0 $f_z $f_s))) #:side 1 #:d 77 #:lw 170)
          (E 'b 'b^ (RecNat (li0 $f_z $f_s)) #:dashed? #t #:d 58 #:lw 130))
      "并且类似的变换也对" (DRef "20.1") "发生. "
      (Note "在上文以及下文中, 我们使用记号" (li0 $f $g) "来表示由余积的泛性质所得到的唯一态射. "
            "如果将态射想成是函数, 那么" (li0 $f $g) "对其输入进行分情形处理, 使用" $f
            "来映射左边的和项的元素, 并使用" $g "来映射右边的和项的元素. 与" (&c* $f $g) "类比, 我们将"
            (li0 (&compose $inl $f) (&compose $inr $g)) "写作" (&oplus $f $g) "."))
   (P "左上角看起来应该很眼熟: 它是定义自然数的递归类型等式的主体. 也就是说, 使用最小不动点算子" $mu
      ", 我们会写下"
      (MB (&def= $Nat (: $mu $t $. (&oplus $1 $t))) ",")
      "于是" $Nat "是满足类型同构"
      (MB (&cong $Nat (&oplus $1 $Nat)))
      "的(最小)类型. 类似地, " (DRef "20.1") (Q "合并") "为单独一个方块, 其构造子的定义域为" $1+1 ":"
      (CD 440 160
          `((a . ,(N 130 32 $1+1 #:w 44)) (b . ,(N 310 32 (deno $Bool) #:w 52))
            (a^ . ,(N 130 125 $1+1 #:w 44)) (b^ . ,(N 310 125 $A #:w 20)))
          (E 'a 'b (li0 $true $false) #:lw 110) (E 'a^ 'b^ (li0 $t $e) #:side 1 #:d 15)
          (E 'a 'a^ (&oplus (Id $1) (Id $1)) #:side 1 #:d 34)
          (E 'b 'b^ (app $if (li0 $t $e)) #:dashed? #t #:d 36))
      (TNote "图中上方的态射原文写作" (li0 $z $s) ", 应为笔误."))
   (P "经过这样的合并, 现在每个归纳类型都翻译为单独一个对象 (方块的左上角), "
      "单独一个态射 (构造子), 以及一个翻译了递归子的泛性质. 交换方块的左手边的对象的" (Q "形状")
      "由归纳类型的" (Q "形状") "决定. 更精确地说, 利用前一段中的观察, 这个" (Q "形状")
      "恰由归纳类型的不动点等式" $mut.tau "之中的表达式" $tau "决定.")
   (P "采取范畴论的视角, 我们可以观察到, 一个表达式" $t.tau "定义了从一个类型" $t
      "到由其参数化的某个类型" $tau "的映射. 在我们的范畴论解释里, 类型构成了一个范畴; "
      "因此, 这样一个从类型到类型的映射应该对应于一个函子. 更具体地说, 既然我们是从一个(类型的)范畴映射到其自身, "
      "这是一个" (Em "自函子") ". 与自然数的类型相关联的自函子由下式定义:"
      (eqn* ((app $F_Nat $X) $= (&oplus $1 $X))
            ((app $F_Nat (func $f $X $Y)) $=
             (&: (&oplus (Id $1) $f) (&-> (&oplus $1 $X) (&oplus $1 $Y))))))
   (P "当然, 映射" $t.tau "本身并不是一个类型; 实际上, 我们应用最小不动点算子" $mu
      "以得到一个归纳类型. 我们应该期望在范畴的世界里有一个相应的手法: 我们将一个归纳类型解释为我们的语义论域上的一个自函子"
      $F "的" (Em "最小不动点") $muF ", 即满足" (&= (app $F $muF) $muF) "的" (Q "最小") "对象" $muF ".")
   (P "这自然引出了以下问题: 在缺乏对象上的" (Em "先验") "的序的情况下, 我们如何使得" $muF "应该是" $F
      "的不动点之中" (Q "最小") "的这一事实精确化呢? 诉诸我们的范畴论直觉, 我们应该期望这是某种始性或者余极限的性质 "
      "(回忆一下, 使用我们的序论视角, 我们将始对象想成是" (Q "极小") "的). "
      "并且, 事实上, 正如我们现在要展示的, 我们已经在布尔和自然数的例子中见过这样的性质了!")
   (P "关键在于回忆起, 一个归纳类型不仅由一个对象定义, 也由一个表示其构造子的态射定义, 这个态射告诉我们如何"
      (Q "映入") "该类型. 因此, 我们不应该仅仅考虑" $F "的不动点之中" (Q "最小") "的对象, 而应该考虑由一个" $F
      "不动点" (Em "和") "其相应的构造子态射构成的" (Q "最小") "的" (Em "序对")
      ". 这样的序对是自函子" $F "上的" (Em "代数") "的一个例子, 也被称为" (Em $F "-代数") ".")
   ((Def "103" (list $F "-代数"))
    "令" (func $F $CCCC $CCCC) "是一个自函子. 一个" (Em $F "-代数") " (或者说" (Em $F "上的代数")
    ") 是一个序对" (tu0 $A $alpha) ", 其中" $A "是" $CCCC "中的一个对象, 而" (func $alpha $FA $A)
    "是一个态射." (Br)
    $A "被称为该" $F "-代数的" (Em "载体") ", 而" $alpha "是" (Em "结构映射") ". 注意, 有时结构映射" $alpha
    "单独就被称为一个" $F "-代数, 而让" $A "保持隐式.")
   (P "我们在寻找" (Q "最小") "的" $F "-代数" (tu0 $A $alpha) ", 使得其载体" $A
      "是一个不动点. 不过, 让我们首先单纯考虑" (Q "最小") "的" $F "-代数, 而不加任何进一步的限制. "
      "我们这样做是因为, 事实证明" (Q "最小") "有一个基于始性的自然解释. 特别地, " $F "-代数构成一个范畴" $AlgF
      ", 因而" (Q "最小") "的" $F "-代数不过就是这个范畴中的始对象.")
   ((Def "104" (list $F "-代数的范畴"))
    "固定一个自函子" (func $F $CCCC $CCCC) ". " (Em $F "-代数的范畴") " (或者说" (Em $F "上的代数的范畴")
    ") 由以下定义:"
    (Ul (Li "对象是" $F "-代数" (tu0 $A (func $alpha $FA $A)) ".")
        (Li "从" (tu0 $A $alpha) "到" (tu0 $B $beta) "的态射是" $CCCC "中使得以下方块交换的态射"
            (func $f $A $B) ":"
            (CD 220 145
                `((a . ,(N 50 32 $FA #:w 28)) (b . ,(N 170 32 $FB #:w 28))
                  (a^ . ,(N 50 120 $A #:w 20)) (b^ . ,(N 170 120 $B #:w 20)))
                (E 'a 'b (: $F $f)) (E 'a 'a^ $alpha #:side 1) (E 'b 'b^ $beta)
                (E 'a^ 'b^ $f #:side 1 #:d 15)))
        (Li "恒等和复合由" $CCCC "提升而来.")))
   ((Def "105" (list "始" $F "-代数"))
    "固定一个自函子" (func $F $CCCC $CCCC) ". " (Em "始" $F "-代数") " (或者说" (Em $F "上的始代数")
    "), 如果存在的话, 是" $F "-代数的范畴中的始对象." (Br)
    "我们将始" $F "-代数(的结构映射)记作" $in_F ". 给定另一个" $F "-代数" (tu0 $A $alpha)
    ", 我们将从始对象到" (tu0 $A $alpha) "的唯一态射记作" (banF $alpha) " (或者当" $F
    "可以从上下文看出时就记作" (ban $alpha) ").")
   (P "于是, 我们找到了" (Q "最小") "的" $F "-代数的一个合适概念. 但是, 载体是" $F "的不动点的那种最小的" $F
      "-代数又如何呢? 事实上, 它们是同一个东西 (在同构的意义下): 始" $F "-代数的载体总会是(同构于)" $F
      "的一个不动点. 换言之, 如果" (tu0 $A $alpha) "是始" $F "-代数, 那么" (&cong $FA $A) ". 这就是"
      (Em "Lambek引理") "的内容.")
   ((Env "命题" "20.1.1" "Lambek引理")
    "令" (func $F $CCCC $CCCC) "是一个自函子. 如果" (tu0 $A (func $in_F $FA $A)) "是始" $F "-代数, 那么" $in_F
    "是一个同构.")
   (Proof
    "令" (tu0 $A (func $in_F $FA $A)) "是始" $F "-代数. 我们将通过表明" $in_F "的逆是"
    (func $ban_in $A $FA) "来表明" $in_F "是一个同构, 其中" $ban_in "是由始性诱导的唯一的" $F "-代数态射"
    (&-> $A:in $FA:Fin) "." (Br)
    "首先, 观察到" $in_F "是一个" $F "-代数态射" (&-> $FA:Fin $A:in) ", 因为以下的图平凡地交换:"
    (CD 260 145
        `((a . ,(N 60 32 (app $F $FA) #:w 50)) (b . ,(N 200 32 $FA #:w 28))
          (a^ . ,(N 60 120 $FA #:w 28)) (b^ . ,(N 200 120 $A #:w 20)))
        (E 'a 'b $Fin_F) (E 'a 'a^ $Fin_F #:side 1 #:d 24) (E 'b 'b^ $in_F #:d 18)
        (E 'a^ 'b^ $in_F #:side 1 #:d 15))
    "因此, 我们有以下" $AlgF "中的图:"
    (CDN "20.3"
         (CD 460 100
             `((a . ,(N 50 32 $A:in #:w 56)) (b . ,(N 230 32 $FA:Fin #:w 92)) (c . ,(N 410 32 $A:in #:w 56)))
             (E 'a 'b $ban_in) (E 'b 'c $in_F)
             (Draw (:path "M 66 46 Q 230 96 394 46" #:arrow? #t)
                   (:math 230 84 (Id $A)))))
    "既然" $A:in "是始的, 那么从" $A:in "到其自身只有唯一一个" $F "-代数态射, 因而这个图必须交换, 即"
    (MBN "20.4" (&= (&compose $in_F $ban_in) (Id $A)) ".")
    "据此, " $ban_in "是" $in_F "的一个右逆." (Br)
    "为了表明它也是一个左逆, 我们首先将" (DRef "20.3") "中的" $F "-代数态射展开为交换方块:"
    (lambek-squares #f)
    "为了表明" $ban_in "是" $in_F "的一个左逆, 我们必须表明穿过左边的方块的高亮的左下路径等于" (Id $FA) ". "
    (TNote "原文此处写作" (Id $A) ", 应为笔误.") (Br)
    "然而, 观察到穿过同一个方块的右上路径是" (&compose $Fin_F $Fban_in)
    ", 根据函子性我们可以将其改写如下:"
    (MB (Tab #:attr* '((columnspacing "0.4em 0.4em 3em")) "right center left left"
             (list (&compose $Fin_F $Fban_in) $= (split2 $F (@compose $in_F $ban_in)))
             (list $ $= (split2 $F (Id $A)) (Mtext "(式(20.4))"))
             (list $ $= (Id $FA))))
    "将这个事实添加到我们的图中, 我们就可以通过追踪左下路径来读出想要的等式"
    (MB (&= (&compose $ban_in $in_F) (Id $FA)) ":")
    (lambek-squares #t)
    "因此, " (func $in_F $FA $A) "的确是一个同构.")
   (P "有了Lambek引理在手, 我们现在可以给出归纳类型的一个精确的范畴化: 由" $mut.tau
      "表示的归纳类型被解释为自函子" (&= (app $F $t) (deno $tau))
      "的始代数, 其中我们扩展了之前对于类型的翻译, 将自由类型变量" $t "映射为同名的函子变量. "
      (Note $F "在态射上的作用也必须以" (Q "显然") "的方式定义 (它可以通过将" $CCCC
            "中所解释的类型的积和余积视为函子范畴" (bra0 (: $CCCC $\; $CCCC))
            "中的范畴论构造而得出). 我们省略了细节, 但读者可以查看本小节开头" $F_Nat "的定义作为一个例子.")
      "代数的载体" $muF "是表示该类型的对象, 而其结构映射" $in_F "表示该类型的构造子.")
   (P "剩下的只是要使得我们之前对于递归子的说明精确化. 回忆一下我们先前的观察, 即递归子从一个归纳类型" $muF
      "映出到某个其他类型" $A ", 其使用了一个与构造子态射" (Q "平行") "的" (Q "组合态射")
      -- "也就是说, 这个态射从一个将" $muF "的实例" (Q "替换") "为" $A "的实例的对象映入" $A
      ". 使用我们新获得的函子的语言, 我们可以更为简洁地表述这一点: 递归子使用一个" (Q "组合态射")
      (func $f_c $FA $A) "从" $muF "映射到某个类型" $A ". 或者, 用图来说:"
      (CD 260 150
          `((a . ,(N 60 36 (app $F $muF) #:w 50)) (b . ,(N 200 36 $FA #:w 28))
            (a^ . ,(N 60 128 $muF #:w 28)) (b^ . ,(N 200 128 $A #:w 20)))
          (E 'a 'b (app $F (_ (Sf "rec") $f_c)) #:d 15) (E 'a 'a^ $c #:side 1) (E 'b 'b^ $f_c #:d 15)
          (E 'a^ 'b^ (_ (Sf "rec") $f_c) #:d 15)))
   (P "事实上, 我们已经见过这个图了 (" (DRef "20.1") "和" (DRef "20.2")
      "是它在自然数和布尔这些特定情形下的变体). 但是, 既然现在已经发展出了" $F
      "-代数的词汇, 这应该会因为另一个理由而看起来眼熟: 递归子是" $F "-代数态射! 更精确地说, 给定一个归纳类型" $muF
      ", " (Q "未应用") "的递归子函数由" (banF $dummy) "表示; 给定一个特定的" (Q "组合态射") (func $f_c $FA $A)
      -- "其恰是" $A "上的一个" $F "-代数" -- "所产生的递归子应用是" (func (ban $f_c) $muF $A) ".")
   (P "作为一个例子, 我们将自然数上的奇偶性函数翻译为自然数递归子的一个应用, 这个函数在其输入是偶数时返回" $true
      ", 是奇数时返回" $false ". 首先, 我们为这个折叠找出合适的" (Q "组合函数")
      ". 既然我们最终要产生一个布尔, 这个函数应该翻译为类型为" (&-> (split2 $F_Nat (deno $Bool)) (deno $Bool))
      "的态射. 我们首先在下面定义其程序版本: "
      "{原注: 将这个定义与以下等价的结构递归定义进行比较或许会有所帮助, 后者采用了更为熟悉的编程风格:"
      (CodeB "def even : Nat -> Bool
  | 0 => true
  | n + 1 => not (even n)")
      "类似地, " (Code "not") "会被定义为:"
      (CodeB "def not : Bool -> Bool
  | true => false
  | false => true")
      "} "
      (eqn* ($f_even $: (&-> (&oplus $1 $Bool) $Bool))
            ((split2 $f_even (@ (split2 $inl $unit:pl))) $= $true)
            ((split2 $f_even (@ (split2 $inr $b:pl))) $= (app $not $b:pl))))
   (P "这变成了" $F_Nat "-代数"
      (MB (&= $alpha_even (li0 $true $not)) ",")
      "它最终揭示出我们对于奇偶性函数的翻译为" (func (ban $alpha_even) (deno $Nat) (deno $Bool)) ".")
   (P "注意, " $not "转而又由" $F_Bool "上的一个代数定义, 其中" $F_Bool "是常值" (@ $1+1) "函子. 特别地, "
      (&= (deno $not) (ban $alpha_not)) ", 其中" (func $alpha_not $1+1 $1+1) "是" (li0 $inr $inl) ".")
   (P "为了综合本节的发展, 让我们再来考虑一个范畴化归纳数据类型的例子, 不过现在以始代数来表达. "
      "回忆一下列表的归纳数据类型:"
      (CodeB "inductive List (A : Type) : Type where
  | nil : List A
  | cons : A -> List A -> List A"))
   (P "注意到这个类型由一个固定的类型" $A:pl "参数化; 我们将该类型的范畴论指称写作" $A
      ". 我们可以从其构造子读出自函子, 而" (split2 $List $A:pl) "是这个自函子的最小不动点: "
      (Note "我们再次省略了在态射上的作用.")
      (MB (&= (app $F_List $X) (&oplus $1 (&c* $A $X))) ".")
      "因此, 列表由始代数" (tu0 (: $mu $F_List) (_ (Sf "in") $F_List))
      "表示. 回到我们之前的例子, 我们可以将列表长度函数定义为由以下" (Q "组合函数") "诱导的折叠:"
      (eqn* ($f_length $: (&-> (&oplus $Unit (&c* $A:pl $Nat)) $Nat))
            ((split2 $f_length (@ (split2 $inl $unit:pl))) $= $0)
            ((split2 $f_length (@ (split2 $inr (tu0 $a $ell)))) $= (app $succ $ell)))
      "我们将其翻译为" $F_List "-代数"
      (MB (&= $alpha_length (li0 $z (&compose $s $pi_2))) ",")
      "从而得到折叠" (func (ban $alpha_length) (: $mu $F_List) (deno $Nat)) ". "
      (TNote "以上代数中的" $pi_2 "原文写作" $pi_1 ", 应为笔误."))
   ((Ex "20.3")
    "以下我们定义一种奇怪的类型, 即所谓的" (Q "自树") " (self-tree): 每个结点可以具有的子结点的数目, "
    "与参数化类型所具有的元素的数目一样多 (也就是说, 一个" (Code "SelfTree A") "结点可以具有, 可以说是, "
    (Q $A:pl "那么多个子结点") ")."
    (CodeB "inductive SelfTree (A : Type) : Type where
  | node : A -> (A -> SelfTree A) -> SelfTree A
  | leaf : SelfTree A")
    (Ol (Li "指明刻画这个类型的函子" $F_SelfTree ".")
        (Li "我们将一个自树的" (Q "自高度") "定义为, 通过相继访问一个包含" $a "的结点的第" $a
            "个子结点所遇到的结点的数目. (一个叶结点的自高度是" $0 ".) 使用一个合适的" $F_SelfTree
            "-代数来范畴化这个操作.")))
   ((Ex "20.4")
    "表明由指数对象的泛性质诱导的态射" (Pid "app") "是一个代数的结构映射, 而该代数的载体是始对象. "
    "利用这一点来给出一个归纳类型的非空定义 (即一个列出了至少一个所谓构造子的" (Code "inductive")
    "声明), 使其同构于空类型." (Br)
    (Em "提示:") " 回忆一下, 在一个笛卡尔闭范畴中, " (&cong (^ $0 $A) $0 (&c* $0 $A)) ".")
   (H4. #:id "sec-20.1.5" "论始代数的存在性")
   (P "到目前为止, 我们都单纯假定了, 给定一个自函子" $F ", 我们总能找到一个始" $F
      "-代数. 然而, 情况并非总是如此. 而且我们也应该料到这一点: 毕竟, 并非所有的递归类型等式都容许一个最小不动点"
      -- "这就是为什么在定义一个归纳类型" $mut.tau "时, 我们坚持要求" $t "在" $tau "中没有非正的出现. "
      "递归类型等式无法得到最小不动点, 这对应于相应的函子也类似地缺乏始代数. 例如, "
      (: $mu $t $. (&-> (@ (&-> $t $2)) $2)) " (即" (&= (app $F $X) (^ $2 (^ $2 $X)))
      ") 并非在每个笛卡尔闭范畴中都容许一个最小不动点: 首先, Lambek引理告诉我们这会诱导一个同构"
      (&cong $muF (^ $2 (^ $2 $muF))) ", 而根据Cantor定理, 这在笛卡尔闭范畴" $Set
      "中永远不成立. 事实上, 我们可以更一般地证明某些始代数在任意的范畴中都不存在, 而不仅仅是在" $Set
      "中, 但这会让我们离题太远. 就本章的目的而言, 只需知道所有我们感兴趣的通常的严格正的归纳类型都由容许始代数的自函子刻画就够了.")
   ((Ex "20.5")
    "还有另一种思考解释归纳类型的方式. 尽管我们是通过将归纳类型的结构的各种特性翻译为范畴论的术语来给出解释的, "
    "但我们原本也可以遵循我们之前的方法, 直接翻译以同构递归 (isorecursive) 方式表述的归纳类型的广义推理规则 (参见Harper的"
    (I "Practical Foundations for Programming Languages (2nd ed.)") "的第15章)." (Br)
    "给出这些规则 (如下所示) 的一个翻译, 并验证它产生的构造与我们刚才得到的相同."
    (MB (Stack
         (Rule "T-fold" (⊢ (split2 $t.tau $pos))
               (!- (&: $e (Subst $tau $mut.tau $t)) (&: (app $fold $e) $mut.tau)))
         (Rule "T-rec" (!- (&: $x (Subst $tau $rho $t)) (&: $e_1 $rho))
               (!- (&: $e_2 $mut.tau) (&: (app $rec.e_1 $e_2) $rho)))
         (Rule (^ $beta $rec) (!- (&: $x (Subst $tau $rho $t)) (&: $e_1 $rho))
               (!- (&: $e_2 (Subst $tau $mut.tau $t))
                   (&: (&equiv (app $rec.e_1 (app $fold $e_2)) $e_1:map) $rho)))
         (Rule (^ $eta $rec)
               (Tab "center"
                    (list (!- (&: $y $mut.tau) (&: $e $rho)))
                    (list (!- (&: $e_2 (Subst $tau $mut.tau $t))
                              (&equiv (Subst $e (app $fold $e_2) $y) $e_1:map))))
               (!- (&: $y $mut.tau) (&: (&equiv $e (app $rec.e_1 $y)) $rho)))))
    (TNote "最后一条规则的第一个前提原文写作" (!- (&: $y (Subst $tau $rho $t)) (&: $e $rho)) ", 应为笔误.") (Br)
    "注意, 这些规则引入了两个新的辅助定义:"
    (Ul (Li "判断" (⊢ (split2 $t.tau $pos)) "断言" $t "在" $tau "中只有" (Em "正") "的出现; 也就是说, " $t
            "从不出现在箭头的左边. 注意, 所有的规则都隐式地带有这个假设, 尽管我们只对第一条规则显式地陈述了它.")
        (Li "辅助函数" (Map $e $e^) "基于" $e "的类型" (Q "拆开") $e "的结构, 并将" $e^ "应用于其中的每个"
            (Q "元素") ". 其定型规则如下 (其中" $t "可以在" $tau "中自由出现):"
            (MB (Rule "T-map" (⊢ (&: $e (Subst $tau $rho $t))) (!- (&: $x $rho) (&: $e^ $rho^))
                      (⊢ (&: (Map $e $x.e^) (Subst $tau $rho^ $t)))))
            "以下是它的等式规则中的两条 (每个类型形成子都有一条):"
            (MB (Stack
                 (Rule (_^ $beta $c* $map)
                       (⊢ (&: $e (Subst (@ (&c* $tau_1 $tau_2)) $rho $t)))
                       (!- (&: $x $rho) (&: $e^ $rho^))
                       (Tab #:attr* '((columnspacing "0.3em 0.3em")) "right center left"
                            (list (⊢ (Map $e $e^)) $equiv
                                  (tupa0 (Map (split2 $fst $e) $x.e^) (Map (split2 $snd $e) $x.e^)))
                            (list $ $: (&c* (Subst $tau_1 $rho^ $t) (Subst $tau_2 $rho^ $t)))))
                 (Rule (_^ $beta $oplus $map)
                       (⊢ (&: $e (Subst (@ (&oplus $tau_1 $tau_2)) $rho $t)))
                       (!- (&: $x $rho) (&: $e^ $rho^))
                       (Tab #:attr* '((columnspacing "0.3em 0.3em")) "right center left"
                            (list (⊢ (Map $e $e^)) $equiv (split2 $case $e $of))
                            (list $ $ (split2 $\| (&\|-> (split2 $inl:pl $x_1)
                                                         (split2 $inl:pl (@ (Map $x_1 $x.e^))))))
                            (list $ $ (split2 $\| (&\|-> (split2 $inr:pl $x_2)
                                                         (split2 $inr:pl (@ (Map $x_2 $x.e^))))))
                            (list $ $: (&oplus (Subst $tau_1 $rho^ $t) (Subst $tau_2 $rho^ $t)))))))))
    "你的翻译应该说明这些定义在范畴论上意味着什么." (Br)
    "以下是对于这个练习的一些提示:"
    (Ul (Li "如果参数化类型被翻译为函子, 那么类型变量的替换对应于什么?")
        (Li (app $map $e) "不会被翻译为一个态射.")))
   (H3. #:id "sec-20.2" "族纤维化: 索引归纳类型")
   (P "在给出了简单归纳类型的范畴论翻译之后, 现在我们将注意力转向" (Em "索引")
      "归纳类型. 回忆一下, 索引归纳类型丰富了归纳类型, 它允许类型在类型层次上由数据值参数化: 例如, 除了元素类型为" $A:pl
      "的任意长度列表的简单类型" (split2 $List $A:pl) "之外, 我们还可以定义索引类型" (Code "Vector A n")
      ", 即包含" $A:pl "的长度为" $n:pl "的列表的类型.")
   (P "尽管我们以任意范畴上的自函子的始代数给出了归纳类型的一般性呈现, 但从此往后我们将专门考虑以集合表述的范畴语义. "
      "尽管所呈现的所有想法都可以推广至其他范畴, 但聚焦于" $Set "会简化一些所需的范畴论机制. "
      "(注意, 我们前面对于归纳类型的解释的确可以在" $Set "中进行, 因为它是笛卡尔闭的, 并且包含有限余积"
      -- "也就是说, 它是" (Em "双笛卡尔闭的") ".)")
   (P "然而, 单靠范畴" $Set "缺乏为索引归纳类型给出优雅语义的结构. 作为替代, 我们将转向一个构建于" $Set
      "之上的新范畴, 它配备有" (Q "索引") "的概念, 而这将为我们的归纳类型的索引提供一种直接的解释. "
      (Note "阅读以下的定义以及本章的其他地方时要小心: 下面的记号" (: (_ $prod (∈ $a $A)) (app $S $a)) "指的是"
            (Em "集合论") "的索引积, 而非" (Mi "&Pi;" #:attr* '((mathvariant "normal")))
            "类型. 遗憾的是, 符号" $prod ", " $sum "和" $-> "都被重载了 (我们之后还会看到" $sum
            "的另一种含义), 因而这些记号的意义高度依赖于上下文."))
   ((Def "106" "族纤维化")
    (Em "(集合)族的范畴") $FamSet "定义如下:"
    (Ul (Li "对象是序对" (tu0 $A (func $P $A (app $Ob $Set))) ", 由一个索引集合" $A "和一个集合的" (Em "族") $P
            "构成, " $P "为每个索引" (∈ $a $A) "指定了一个集合" (app $P $a) ".")
        (Li "从" (tu0 $A $P) "到" (tu0 $B $Q) "的态射是函数的序对" (tu0 $f $f~) ", 满足" (func $f $A $B) "和"
            (&: $f~ (: (_ $prod (∈ $a $A)) (&-> (app $P $a) (app $Q (app $f $a))))) "."))
    "由"
    (eqn* ((appl $U $A $P) $= $A)
          ((appl $U $f $f~) $= $f))
    "定义的遗忘函子" (func $U $FamSet $Set) "被称为" (Em "族纤维化") ".")
   (P "注意, 尽管我们不会以完全的一般性来处理它们, 但" (Em "(Grothendieck)纤维化")
      "是范畴论中特别令人感兴趣的对象, 并且它们刻画了某一类结构 (我们将试图在后文的若干处给出其直觉性的动机). "
      "贯穿本章, 你会遇到一些被表述为" (Q "族纤维化的") "特征的定义: 它们应该被读作指称" $FamSet ", " $Set
      "以及二者之间的这个映射所构成的整个结构, 而不是单独一个遗忘函子的特定特征.")
   (P "现在让我们使用族的范畴来解释索引归纳类型. 我们将从类型" (Code "BitVec n") "开始, 它就像我们之前讨论过的类型"
      (Code "Vector A n") ", 只是它仅包含布尔: "
      (Note (Code "Vector A n") "的定义是类似的. 我们在这个例子中选择" (Code "BitVec") ", 是为了避免"
            (Code "Vector") "的参数" $A:pl "和索引" $n:pl "之间的任何潜在混淆.")
      (CodeB "inductive BitVec : Nat -> Type
  | bvnil  : BitVec 0
  | bvcons : {n : Nat} -> Bool -> BitVec n -> BitVec (succ n)"))
   (P "从我们前面对于简单归纳类型的发展中汲取灵感, 我们或许会期望将这个类型解释为" $FamSet
      "上的一个自函子. 这个自函子应该产生一个族, 它看起来就像布尔列表类型的一个表示 (即一个" (Q "空")
      "对象和一个布尔-向量序对对象之和), 只是我们只能在索引为零处注入到和的左手边, 而在索引为后继处注入到和的右手边. "
      "具体说来, 这样的一个函子看起来像下面这样: "
      (Note "我们将继续沿用省略态射作用的约定. 和之前一样, 这些映射是由我们对于对象上的作用的选择" (Q "自动") "得到的.")
      (MBN "20.5"
           (&= (appl $F_BitVec $NN $X)
               (pare (: $NN $cm
                        (pare (&\|-> $n
                                     (&oplus
                                      (pare (Tab "left left"
                                                 (list (setE $star) (Txt "如果" (&= $n $0)))
                                                 (list $empty:set (Mtext "否则"))))
                                      (pare (Tab "left left"
                                                 (list $empty:set (Txt "如果" (&= $n $0)))
                                                 (list (&c* (setE $n_1) (deno $Bool) (app $X $n_1))
                                                       (Txt "如果" (&= $n (app $succ $n_1)))))))))))))
      )
   (P "但是, 我们在这里遇到了一个问题: 我们刚才定义的自函子只作用于" $NN "-索引的族. 因此, 它" (Em "不") "是" $FamSet
      "上的一个自函子, 因为后者的对象可以具有任意的索引集合. 然而, 这种" $NN
      "-索引的确是本质性的: 如果我们的索引集合没有零和后继这样的元素, 那么我们的函子就无法在其上进行分情形处理! "
      "事实上, 这种分析类型索引的结构的能力, 恰恰是使得索引归纳类型比单纯的参数多态更为强大的关键属性之一.")
   (P "因此, 为了表示一个索引归纳类型, 我们所取的不是" $FamSet "本身上的自函子的始代数, 而是" $FamSet
      "的一个限制上的自函子的始代数, 在这个限制中我们只考虑由我们感兴趣的索引类型的索引集合所索引的族. "
      "这个更小的范畴被称为族纤维化在" $A "上的" (Em "纤维") ".")
   ((Def "107" (list "族纤维化在" $A "上的纤维"))
    "族纤维化在" $A "上的" (Em "纤维") ", 记作" $FamSet_A ", 是" $FamSet "的一个子范畴, 其中所有对象的索引集合都是" $A
    ". 精确地说:"
    (Ul (Li "对象是族" (tu0 $A (func $P $A (app $Ob $Set))) ";")
        (Li "态射是序对"
            (tu0 (Id $A) (&: $f~ (: (_ $prod (∈ $a $A)) (&-> (app $P $a) (app $Q $a))))) "."))
    "也就是说, " $FamSet_A "是" (Id $A) "在" $U "下的原像.")
   (P "因此, 尽管有时完整地考虑范畴" $FamSet "会是有用的, 但我们将用仅在族纤维化在" $A "上的纤维上的自函子的始代数来表示" $A
      "-索引的归纳类型. 和之前一样, 由始性诱导的态射对应于使用目标代数的结构映射的折叠.")
   ((Ex "20.6")
    "找出" (_ $FamSet $NN) "上的自函子, 使其刻画" (Code "Fin n") ", 即" (Q "小于" $n "的自然数")
    "的类型 (或者, 同构地说, " (: (&/ $ZZ $n) $ZZ) "):"
    (CodeB "inductive Fin : Nat -> Type where
  | finZero : {n : Nat} -> Fin (succ n)
  | finSucc : {n : Nat} -> Fin n -> Fin (succ n)")
    (Em "提示:") " 注意到, 对于一个给定的索引, 可能有多个 (或者没有) 适用的构造子.")
   (P "注意到, 我们也可以在族的范畴中解释简单类型的精化. 如果" (&= $T $muF) "是一个归纳类型, 那么给定" $T
      "的一个取值于" $A "的组合函数" $f " (即载体为" $A "的一个" $F "-代数" $f ") 以及一个值" (&: $a $A) ", " $T
      "的使得" $f "产生值" $a "的精化, 即"
      (MB (setI (&: $t:pl $T:pl) (&= (app (app $rec_A $f:pl) $t:pl) $a:pl)) ",")
      "可以被翻译为族"
      (MB (tu0 $A (&\|-> $a (setI (∈ $x $muF) (&= (app (banF $f) $x) $a)))) "."))
   (P "这就是我们之前讨论过的精化的" (Q "朴素") "子集解释. 我们的目标将是把这个族变成一个索引归纳类型的指称.")
   ))
