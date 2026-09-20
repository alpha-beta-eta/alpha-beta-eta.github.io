#lang racket
(provide ucam_cl_tr_77.html)
(require SMathML "ucam_cl_tr_77_diagrams.rkt")
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...)
     (Table
      (Tr (Td x) ...)
      ...))))
(define (Href url . html*)
  (keyword-apply A '(#:attr*) `(((href ,url))) html*))
(define (Cites key . label*)
  (Span "[" (apply Href (string-append "#ref-" key) label*) "]"))
(define (Bib key label . html*)
  (keyword-apply Li '(#:attr*) `(((id ,(string-append "ref-" key)))) "[" label "] " html*))
(define (SansText . html*)
  (keyword-apply Span '(#:attr*) '(((style "font-family: sans-serif"))) html*))
(define split1 (&split 1))
(define (Tab #:attr* [attr* '()] align . row*)
  (keyword-apply
   Mtable '(#:attr*) `(((columnalign ,align) . ,attr*))
   (map (lambda (row) (apply Mtr (map Mtd row))) row*)))
(define (Left . line*)
  (apply Tab "left" (map list line*)))
(define (Steps lhs q . line*)
  (apply Tab "right center left left"
         #:attr* '((columnspacing "0.3em 0.3em 0.2em"))
         (cons (list lhs $equiv q (car line*))
               (map (lambda (l) (list $ $ $ l)) (cdr line*)))))
(define (Ind k . x*)
  (apply : (Mspace #:attr* `((width ,(format "~aem" k)))) x*))
(define (Sf s) (Mi s #:attr* '((mathvariant "sans-serif"))))
(define (It s) (Mi s #:attr* '((mathvariant "italic"))))
(define (Forall . x*)
  (define-values (v* body) (split-at-right x* 1))
  (: $forall (apply split1 v*) $. (car body)))
(define (Exists . x*)
  (define-values (v* body) (split-at-right x* 1))
  (: $exists (apply split1 v*) $. (car body)))
(define (Lam x body) (: $lambda x $. body))
(define (Cond t a b) (@ (&-> t (&\| a b))))
(define (Subst t a x) (: t (bra0 (&/ a x))))
(define (Iter m n body) (split1 $Iterate (tu0 m n) (@ body)))
;constants
(define $T:sf (Sf "T"))
(define $F:sf (Sf "F"))
(define $Dev (Sf "Dev"))
(define $Switch (Sf "Switch"))
(define $Invert (Sf "Invert"))
(define $Iterate (Sf "Iterate"))
(define $Add1 (Sf "Add1"))
(define $D:sf (Sf "D"))
(define $D1:sf (_ $D:sf $1))
(define $D2:sf (_ $D:sf $2))
(define $D3:sf (_ $D:sf $3))
(define $Pwr (Sf "Pwr"))
(define $Gnd (Sf "Gnd"))
(define $Ntran (Sf "Ntran"))
(define $Ptran (Sf "Ptran"))
(define $Inv (Sf "Inv"))
(define $Vdd (_ (Sf "V") (Sf "dd")))
(define $Bit_Val (Sf "Bit_Val"))
(define $Add1_Imp (Sf "Add1_Imp"))
(define $Val (Sf "Val"))
(define $Adder (Sf "Adder"))
(define $Adder_Imp (Sf "Adder_Imp"))
(define $Del (Sf "Del"))
(define $Combinational_Adder (Sf "Combinational_Adder"))
(define $Unitdelay_Adder (Sf "Unitdelay_Adder"))
(define $Stable (Sf "Stable"))
(define $Next (Sf "Next"))
(define $Mult (Sf "Mult"))
(define $Mult_Imp (Sf "Mult_Imp"))
(define $Mux (Sf "Mux"))
(define $Reg (Sf "Reg"))
(define $Flipflop (Sf "Flipflop"))
(define $Dec (Sf "Dec"))
(define $Add (Sf "Add"))
(define $Zero_Test (Sf "Zero_Test"))
(define $Or_Gate (Sf "Or_Gate"))
(define $Zero (Sf "Zero"))
(define $Rise (Sf "Rise"))
(define $Dtype (Sf "Dtype"))
(define $Dtype_Imp (Sf "Dtype_Imp"))
(define $NAND (Sf "NAND"))
(define $NAND3 (Sf "NAND3"))
(define $c:sf (Sf "c"))
(define $c1:sf (_ $c:sf $1))
(define $c2:sf (_ $c:sf $2))
(define $c3:sf (_ $c:sf $3))
(define $c4:sf (_ $c:sf $4))
;variables
(define $cin:it (It "cin"))
(define $sum:it (It "sum"))
(define $cout:it (It "cout"))
(define $ctl:it (It "ctl"))
(define $done:it (It "done"))
(define $ck:it (It "ck"))
(define $cin:it^ (&prime $cin:it))
(define $sum:it^ (&prime $sum:it))
(define $cout:it^ (&prime $cout:it))
(define $p_10 (_ $p (Mn "10")))
(define $p_11 (_ $p (Mn "11")))
(define $l_10 (_ $l (Mn "10")))
(define (n+1 n) (&+ n $1))
;common formulas
(define (AddArgs) (list $a $b $cin:it $sum:it $cout:it))
(define (Add1-spec lhs)
  (Left (: lhs $equiv)
        (pare (Left (: (&+ (&c* $2 (app $Bit_Val $cout:it)) (app $Bit_Val $sum:it)) $=)
                    (Ind 0.3 (&+ (app $Bit_Val $a) (app $Bit_Val $b) (app $Bit_Val $cin:it)))))))
(define (Adder-spec)
  (Left (: (apply appl (app $Adder $n) (AddArgs)) $equiv)
        (pare (Left (: (&+ (&c* (^ $2 (n+1 $n)) (app $Bit_Val $cout:it)) (appl $Val $n $sum:it)) $=)
                    (Ind 0.3 (&+ (appl $Val $n $a) (appl $Val $n $b) (app $Bit_Val $cin:it)))))))
(define (Inv-step . line*)
  (apply Steps (appl $Inv $i $o) (: $exists (split1 $p_1 $p_2) $.) line*))
(define (Fact a b c s co)
  (list (appl $Add1_Imp a b c $sum:it $cout:it)
        $equiv
        (&conj (@ (&= $sum:it s)) (@ (&= $cout:it co)))))
(define ucam_cl_tr_77.html
  (TnTmPrelude
   #:title "为什么高阶逻辑是规约和验证硬件的好形式体系"
   #:css "styles.css"
   (H1. "为什么高阶逻辑是规约和验证硬件的好形式体系")
   (P "Mike Gordon (剑桥大学计算机实验室). 原文为剑桥大学计算机实验室技术报告UCAM-CL-TR-77, "
      "标题为" (Q "Why higher-order logic is a good formalism for specifying and verifying hardware")
      " (封面上写作" (Q "... a good formalisation for ...") "), 1985年9月23日.")
   (H2 "翻译术语对照")
   (set-attr*
    (SimpleTable
     ("英文" "中文")
     ("specification / specify" "规约")
     ("formalism" "形式体系")
     ("hardware description language" "硬件描述语言")
     ("device / component" "器件 / 组件")
     ("line (of a device)" "线")
     ("pin / track" "引脚 / 走线")
     ("combinational / sequential" "组合的 / 时序的")
     ("delayless switch / inverter" "无延迟开关 / 反相器")
     ("n-transistor / p-transistor / gate" "n型晶体管 / p型晶体管 / 栅极")
     ("power source / ground" "电源 / 地")
     ("full adder / ripple-carry adder" "全加器 / 行波进位加法器")
     ("carry-in / carry-out" "进位输入 / 进位输出")
     ("bidirectional / bidirectionality" "双向的 / 双向性")
     ("conjoin / existential quantification" "合取 / 存在量化")
     ("parallel composition / hiding" "并行复合 / 隐藏")
     ("implication" "推出 / 推出式")
     ("ad hoc" "特设的")
     ("primitive recursion / basis / recursion" "原始递归 / 基础 / 递归")
     ("induction step / tautology" "归纳步骤 / 重言式")
     ("part specification / signal declaration / wiring specification"
      "部件规约 / 信号声明 / 连线规约")
     ("unit-delay" "单位延迟")
     ("temporal predicate / temporal logic" "时间谓词 / 时态逻辑")
     ("self-timed" "自定时的")
     ("register-transfer level" "寄存器传输级")
     ("rising edge / setup time / clock period" "上升沿 / 建立时间 / 时钟周期")
     ("timing constant" "定时常量")
     ("Dtype" "Dtype (D型触发器, 不译)"))
    'align "center")
   (H2 "摘要")
   (P "高阶逻辑最初是作为数学的基础而发展起来的. 在本文中, 我们展示它如何能被用作:"
      (Ol (Li "一种硬件描述语言, 以及")
          (Li "一种证明设计满足其规约的形式体系."))
      "我们给出了一些例子来阐明各种规约和验证技术. 其中包括一个CMOS反相器, 一个CMOS全加器, 一个"
      $n "位行波进位加法器, 一个时序乘法器和一个边沿触发的Dtype寄存器.")
   (H2. "引言" #:id "introduction")
   (P "本文的目的是通过例子来说明:"
      (Ol (Li "许多种类的数字系统都可以用形式逻辑的记号来形式地规约; 不需要专门的硬件描述语言.")
          (Li "逻辑的推理规则提供了一种证明系统正确的实用手段; 不需要专门的演绎系统.")))
   (P "把" (Q "纯逻辑") "用作硬件描述和验证语言的想法并不新鲜. 这里所提倡的一般方法, 已经由Keith Hanna "
      (Cites "hanna" "Hanna &amp; Daeche") " 和Ben Moszkowski " (Cites "halpern" "Halpern " (I "et al."))
      " 等人推广过. 正是在与Moszkowski合作的过程中, 我意识到, 我之前用一个名为LSM (时序机逻辑, "
      "Logic of Sequential Machines " (Cites "gordon83" "Gordon83") ") 的" (Em "特设")
      "形式体系所做的一切, 都可以在纯逻辑中做得" (Em "好得多") ".")
   (P "这里所用的特定逻辑系统称为高阶逻辑, 下一章会非常简要地解释它. "
      "希望这一章能让不熟悉谓词演算的读者理解后面的内容. 关于高阶逻辑的详尽介绍, 可以在数理逻辑的教科书 "
      (Cites "hatcher" "Hatcher") ", Church的原始论文 " (Cites "church" "Church")
      ", 或者关于HOL逻辑的报告 " (Cites "gordon85a" "Gordon85(a)") " 中找到.")
   (H2. "高阶逻辑简介" #:id "intro-hol")
   (P "高阶逻辑使用标准的谓词逻辑记号:"
      (Ul (Li (app $P $x) "的意思是" (Q $x "具有性质" $P) ",")
          (Li (&neg $t) "的意思是" (Q "非" $t) ",")
          (Li (&disj $t_1 $t_2) "的意思是" (Q $t_1 "或" $t_2) ",")
          (Li (&conj $t_1 $t_2) "的意思是" (Q $t_1 "且" $t_2) ",")
          (Li (&sup $t_1 $t_2) "的意思是" (Q $t_1 "推出" $t_2) ",")
          (Li (&equiv $t_1 $t_2) "的意思是" (Q $t_1 "当且仅当" $t_2) ",")
          (Li (Forall $x (: $t (bra0 $x))) "的意思是" (Q "对于所有" $x ", " (: $t (bra0 $x)) "成立") ",")
          (Li (Exists $x (: $t (bra0 $x))) "的意思是" (Q "对于某个" $x ", " (: $t (bra0 $x)) "成立") ",")
          (Li (Cond $t $t_1 $t_2) "的意思是" (Q "如果" $t "为真, 则为" $t_1 ", 否则为" $t_2) "."))
      "高阶逻辑在三个重要的方面扩展了一阶逻辑.")
   (Ol
    (Li "变量可以取遍函数和谓词. 这样的变量称为" (Em "高阶的") ", 并且可以被量化. "
        "例如, 数学归纳原理可以用一个取遍谓词的变量" $P "来表达:"
        (MB (Forall $P (&sup (&conj (app $P $0)
                                    (@ (Forall $n (&sup (app $P $n) (app $P (n+1 $n))))))
                             (Forall $n (app $P $n)))))
        "一个满足简单递归定义的函数的存在性, 可以用取遍函数的变量" $f "和" $s "来陈述."
        (MB (Forall $n_0 (Forall $f (Exists $s (&conj (@ (&= (app $s $0) $n_0))
                                                      (@ (Forall $n (&= (app $s (n+1 $n))
                                                                        (app $f (app $s $n))))))))))
        "这断言了对于每个数" $n_0 "和函数" $f ", 存在一个函数" $s ", 使得对于所有" $n ", "
        (&= (app $s $0) $n_0) "且" (&= (app $s (n+1 $n)) (app $f (app $s $n)))
        ". 刚才描述的两个例子本质地使用了高阶变量, 因而无法在一阶逻辑中表达.")
    (Li "函数和谓词可以作为其他函数和谓词的参数和结果. 例如, 可以定义一个函数" $Iterate ", 使得:"
        (MB (&equiv (app (appl $Iterate $m $n) $f)
                    (&conj (app $f $n) (app $f (&- $n $1)) $..c (app $f $m))))
        $Iterate "把一个数的序对" (tu0 $m $n) "映射到一个高阶谓词, 这个谓词的参数是一个函数. "
        "这个谓词对一个函数" $f "为真, 当且仅当" (&conj (app $f $n) (app $f (&- $n $1)) $..c (app $f $m))
        "成立.")
    (Li "高阶逻辑有一种特殊的表示函数的项, 称为" $lambda "-表达式. 它们具有形式" (Lam $x $t)
        ", 其中" $x "是一个变量, " $t "是一个表达式. 这样一个" $lambda "-项表示函数"
        (&\|-> $a (Subst $t $a $x)) ", 其中" (Subst $t $a $x) "是在" $t "中用" $a "代换" $x
        "的结果. 例如, " (Lam $x (&+ $x $3)) "表示函数" (&\|-> $a (&+ $a $3))
        ", 它把它的参数加上3. " $lambda "-表达式的一个常见用途是作为高阶函数的参数. 后面会解释如何用项"
        (MB (Iter $0 $n (Lam $i (appl $Add1 (app $a $i) (app $b $i) (app $c $i) (app $sum:it $i)
                                      (app $c (n+1 $i))))))
        "来表示一个由" (n+1 $n) "个1位加法器组成的阵列."))
   (H2. "用谓词表示行为" #:id "behaviour")
   (P "一个器件是一个具有指定行为的" (Q "黑盒") "; 例如:" fig:dev)
   (P "这个器件名为" (Code "Dev") ", 有外部线" (Code "a1") ", " (Code "a2") ", ..., " (Code "am")
      ", " (Code "b1") ", " (Code "b2") ", ..., " (Code "bn")
      ". {译注: 原图中最后一根输入线标为" (Code "an") ", 这里按正文改为" (Code "am") ".} "
      "这些线对应于集成电路的" (Q "引脚") ". 当器件工作时, 每根线都有一个取自某个可能值集合的值. "
      "不同种类的器件可能要求其线上有不同的值集合. 器件" (Code "Dev") "的行为是通过给出一个有"
      (&+ $m $n) "个参数的谓词" $Dev "来规约的. 其想法是, "
      (appl $Dev $a_1 $a_2 $..h $a_m $b_1 $b_2 $..h $b_n) "成立, 当且仅当"
      $a_1 ", " $a_2 ", " $..h ", " $a_m ", " $b_1 ", " $b_2 ", " $..h ", " $b_n
      "是" (Code "Dev") "的相应线上允许的值.")
   (P "我们将使用以下字体约定:"
      (Ul (Li "像器件和线这样的物理对象用" (Code "打字机") "字体书写.")
          (Li "数学变量用" (I "斜体") "书写.")
          (Li "数学常量 (例如谓词常量和函数常量) 用" (SansText "无衬线") "字体书写.")))
   (P "物理对象和它的数学表示将使用同一个字母. 因此, 例如, " $l "将取遍线" (Code "l")
      "上允许的值, 而" $Dev "表示描述器件" (Code "Dev") "的行为的谓词.")
   (P "现在我们描述两个例子, 来阐明如何用谓词规约行为. 在第一个例子中, 线上的值用真值来建模. "
      "在第二个例子中, 线上的值用函数来建模, 因此用来规约器件行为的谓词是高阶的.")
   (H3. "无延迟开关" #:id "delayless-switch")
   (P "零延迟的组合器件可以这样建模: 把布尔值" $T:sf "和" $F:sf "作为其线上允许的值. 一个例子是开关:"
      fig:switch)
   (P "它预期的行为是: 如果" (Code "g") "的值为" $T:sf ", 则" (Code "a") "与" (Code "b")
      "相连; 如果" (Code "g") "的值为" $F:sf ", 则" (Code "a") "与" (Code "b")
      "不相连. 这一行为可以用如下定义的谓词" $Switch "来表示:"
      (MB (&equiv (appl $Switch $g $a $b) (@ (&sup $g (@ (&= $a $b)))))))
   (P "条件" (appl $Switch $g $a $b) "成立, 当且仅当每当" $g "为真时" $a "和" $b "相等. 例如, "
      (appl $Switch $T:sf $F:sf $F:sf) "成立, 因为" (&sup $T:sf (@ (&= $F:sf $F:sf))) "为真; "
      (appl $Switch $F:sf $T:sf $F:sf) "成立, 因为" (&sup $F:sf (@ (&= $T:sf $F:sf))) "为真; 但"
      (appl $Switch $T:sf $T:sf $F:sf) "不成立, 因为" (&sup $T:sf (@ (&= $T:sf $F:sf))) "为假.")
   (H3. "有延迟的反相器" #:id "inverter-with-delay")
   (P "器件线上出现的值可能随时间变化. 这时, 它们的行为必须用参数为" (Q "随时间变化的值")
      "的谓词来表示. 这样的值对应于" (Q "波形") ", 可以用时间的函数来建模. 例如, 一个延迟为"
      $delta "个时间单位的反相器的行为, 可以用如下定义的谓词" $Invert "来规约:"
      (MB (&equiv (appl $Invert $i $o) (Forall $t (&= (app $o (&+ $t $delta)) (&neg (app $i $t)))))))
   (P "这里线" (Code "i") "和" (Code "o") "上的值是函数" $i "和" $o
      ", 它们把时间 (用数表示) 映射到值 (用布尔值表示). 这两个函数处于" $Invert
      "关系中, 当且仅当对于所有时间" $t ", " $o "在时间" (&+ $t $delta) "的值等于" $i "在时间" $t
      "的值的否定. {译注: 原文此处漏掉了" (Q "的否定") ".}")
   (H2. "用谓词表示电路结构" #:id "circuit-structure")
   (P "考虑以下结构 (称为" (Code "D") "):" fig:structure)
   (P "这个器件是通过把三个组成器件" (Code "D1") ", " (Code "D2") "和" (Code "D3")
      "连接在一起而构建的. " (Code "D") "的外部线是" (Code "a") ", " (Code "b") ", " (Code "c")
      "和" (Code "d") ". 线" (Code "p") "和" (Code "q") "是内部的, 不与" (Q "外部世界")
      "相连. (外部线可能对应于集成电路的引脚, 内部线则对应于走线.)")
   (P "假设" (Code "D1") ", " (Code "D2") "和" (Code "D3") "的行为分别由谓词" $D1:sf ", " $D2:sf
      "和" $D3:sf "规约. 我们如何推导出上面所示的系统" (Code "D") "的行为? 每个器件都约束着其线上的值. 如果"
      $a ", " $b "和" $p "表示线" (Code "a") ", " (Code "b") "和" (Code "p") "上的值, 那么"
      (Code "D1") "约束这些值, 使得" (appl $D1:sf $a $b $p) "成立. 要得到整个器件" (Code "D")
      "所施加的约束, 我们只需把" (Code "D1") ", " (Code "D2") "和" (Code "D3")
      "所施加的约束合取起来 (即用" $conj "连接在一起); 因此组合起来的约束是:"
      (MB (&conj (appl $D1:sf $a $b $p) (appl $D2:sf $p $d $c) (appl $D3:sf $q $b $d))))
   (P "这个表达式既约束外部线" (Code "a") ", " (Code "b") ", " (Code "c") "和" (Code "d")
      "上的值, 也约束内部线" (Code "p") "和" (Code "q") "上的值. 如果我们把" (Code "D")
      "看作一个内部线不可见的" (Q "黑盒") ", 那么我们真正感兴趣的只是它的外部线上施加了什么约束. 变量"
      $a ", " $b ", " $c "和" $d "表示外部线" (Code "a") ", " (Code "b") ", " (Code "c") "和"
      (Code "d") "上可能的值, 当且仅当上面的合取式对于" (Em "某些") "值" $p "和" $q
      "成立. 因此我们可以如下定义一个表示" (Code "D") "的行为的谓词" $D:sf ":"
      (MB (&equiv (appl $D:sf $a $b $c $d)
                  (Exists $p $q (&conj (appl $D1:sf $a $b $p) (appl $D2:sf $p $d $c)
                                       (appl $D3:sf $q $b $d))))))
   (P "由此我们看到, 一个电路对应的行为是通过以下方式得到的:"
      (Ul (Li "把各组件对应的约束合取起来, 并且")
          (Li "对内部线对应的变量进行存在量化."))
      "这种在逻辑中表示电路图的技术相当有名 " (Cites "hoare" "Hoare") ". 用CCS "
      (Cites "milner" "Milner") " 的术语来说, 我们是用合取表示并行复合, 用存在量化表示隐藏. "
      "在逻辑中表示结构的其他方式也是可能的 " (Cites "clocksin" "Clocksin") ".")
   (H2. "CMOS反相器" #:id "cmos-inverter")
   (P "反相器的标准CMOS实现是:" fig:inverter)
   (H3. "组件的规约" #:id "components")
   (P "上面所示的反相器可以看作由四个组件构建的结构: 一个电源, 一个地, 一个"
      $n "型晶体管和一个" $p "型晶体管.")
   (H4. "电源" #:id "power")
   (P fig:pwr)
   (P "这是一个电源 (有时称为" $Vdd "), 可以用一个谓词" $Pwr "来建模, 它把线" (Code "p")
      "上的值约束为" $T:sf "."
      (MB (&equiv (app $Pwr $p) (@ (&= $p $T:sf)))))
   (H4. "地" #:id "ground")
   (P fig:gnd)
   (P "这表示" (Q "地") ", 可以用一个谓词" $Gnd "来建模, 它把线" (Code "p") "上的值约束为" $F:sf "."
      (MB (&equiv (app $Gnd $p) (@ (&= $p $F:sf)))))
   (H4. $n "型晶体管" #:id "n-transistor")
   (P fig:ntran)
   (P "这表示一个" $n "型晶体管. 它可以建模为一个开关."
      (MB (&equiv (appl $Ntran $g $a $b) (@ (&sup $g (@ (&= $a $b)))))))
   (H4. $p "型晶体管" #:id "p-transistor")
   (P fig:ptran)
   (P "这表示一个" $p "型晶体管. 它可以建模为一个在其栅极 (即线" (Code "g") ") 为低电平时导通的开关."
      (MB (&equiv (appl $Ptran $g $a $b) (@ (&sup (&neg $g) (@ (&= $a $b)))))))
   (H3. "反相器电路的逻辑表示" #:id "inverter-logic")
   (P "把来自四个组件的约束合取起来, 并对内部线变量进行存在量化, 就得到谓词" $Inv "的如下定义:"
      (MB (&equiv (appl $Inv $i $o)
                  (Exists $p_1 $p_2 (&conj (app $Pwr $p_1) (appl $Ptran $i $p_1 $o)
                                           (appl $Ntran $i $o $p_2) (app $Gnd $p_2))))))
   (P "如果" (appl $Inv $i $o) "成立, 那么值" $i "和" $o "被约束为处于上面的反相器电路所确定的关系中.")
   (H3. "通过证明来验证" #:id "inverter-proof")
   (P "通过标准的逻辑推理可以得出, 如果" $Inv "按上面那样定义, 那么"
      (MB (&equiv (appl $Inv $i $o) (@ (&= $o (&neg $i)))))
      "这表明反相器电路施加在" $i "和" $o "上的约束正是我们想要的: " $o "是" $i "的否定.")
   (P "这一点的形式证明的概要如下:"
      (Ol
       (Li "根据" $Inv "的定义:"
           (MB (Inv-step (: (app $Pwr $p_1) $conj)
                         (: (appl $Ptran $i $p_1 $o) $conj)
                         (: (appl $Ntran $i $o $p_2) $conj)
                         (app $Gnd $p_2))))
       (Li "代入" $Pwr "和" $Gnd "的定义得到:"
           (MB (Inv-step (: (@ (&= $p_1 $T:sf)) $conj)
                         (: (appl $Ptran $i $p_1 $o) $conj)
                         (: (appl $Ntran $i $o $p_2) $conj)
                         (@ (&= $p_2 $F:sf)))))
       (Li "用等式" (&= $p_1 $T:sf) "和" (&= $p_2 $F:sf) "代换得到:"
           (MB (Inv-step (: (@ (&= $p_1 $T:sf)) $conj)
                         (: (appl $Ptran $i $T:sf $o) $conj)
                         (: (appl $Ntran $i $o $F:sf) $conj)
                         (@ (&= $p_2 $F:sf)))))
       (Li "一般地, 如果" $t_1 "和" $t_2 "是任意项, 并且" $t_2 "不包含" $x ", 那么"
           (MB (&= (@ (Exists $x (&conj $t_1 $t_2))) (@ (&conj (@ (Exists $x $t_1)) $t_2))))
           "和"
           (MB (&= (@ (Exists $x (&conj $t_2 $t_1))) (@ (&conj $t_2 (@ (Exists $x $t_1))))))
           "都为真. 利用这些性质, 我们可以把存在量词向内移动, 推导出:"
           (MB (Tab "right center left"
                    (list (appl $Inv $i $o) $equiv (: (@ (Exists $p_1 (&= $p_1 $T:sf))) $conj))
                    (list $ $ (: (appl $Ptran $i $T:sf $o) $conj))
                    (list $ $ (: (appl $Ntran $i $o $F:sf) $conj))
                    (list $ $ (@ (Exists $p_2 (&= $p_2 $F:sf)))))))
       (Li (@ (Exists $p_1 (&= $p_1 $T:sf))) "和" (@ (Exists $p_2 (&= $p_2 $F:sf)))
           "都是逻辑真理, 因此可以从合取式中删去; 于是:"
           (MB (&equiv (appl $Inv $i $o) (&conj (appl $Ptran $i $T:sf $o) (appl $Ntran $i $o $F:sf)))))
       (Li "接下来我们代入" $Ptran "和" $Ntran "的定义, 得到:"
           (MB (&equiv (appl $Inv $i $o)
                       (&conj (@ (&sup (@ (&= $i $F:sf)) (@ (&= $T:sf $o))))
                              (@ (&sup (@ (&= $i $T:sf)) (@ (&= $o $F:sf))))))))
       (Li "由此我们可以推导出"
           (MB (&equiv (appl $Inv $T:sf $o) (@ (&= $o $F:sf))))
           "和"
           (MB (&equiv (appl $Inv $F:sf $o) (@ (&= $o $T:sf))))
           "从而通过分情况分析得出:"
           (MB (&equiv (appl $Inv $i $o) (@ (&= $o (&neg $i))))))))
   (P "像这样的证明可以由HOL系统 " (Cites "gordon85b" "Gordon85(b)") " 生成.")
   (H2. "1位CMOS全加器" #:id "full-adder")
   (P "本章描述的全加器是Inder Dhingra给我看的; 它阐明了CMOS中双向晶体管的用法. 晶体管模型"
      $Ptran "和" $Ntran "可以用来证明这个电路正确. 如果用通常的把组合电路表示为布尔函数的方式, "
      "这样的证明会很困难. 要对双向性建模, 需要的是关系而不是函数.")
   (H3. "规约" #:id "full-adder-spec")
   (P "这是一个全加器的图:" fig:add1)
   (P "线" (Code "a") ", " (Code "b") ", " (Code "cin") ", " (Code "sum") "和" (Code "cout")
      "承载布尔值" $T:sf "或" $F:sf ". 为了把这些逻辑值与数1和0联系起来, 我们定义一个函数" $Bit_Val ":"
      (MB ((&split 4) (&= (app $Bit_Val $T:sf) $1) (Mtext "和") (&= (app $Bit_Val $F:sf) $0)))
      "然后加法器的规约可以定义为:"
      (MB (Add1-spec (apply appl $Add1 (AddArgs)))))
   (P "这个规约的一个正确实现是一个具有线" (Code "a") ", " (Code "b") ", " (Code "cin") ", "
      (Code "sum") "和" (Code "cout") "的电路, 使得这些线上可能存在的值" $a ", " $b ", " $cin:it ", "
      $sum:it "和" $cout:it "所受的约束推出" (apply appl $Add1 (AddArgs)) "总是成立.")
   (H3. "实现" #:id "full-adder-impl")
   (P "下面给出这个加法器的一个CMOS实现. 同名的线是相连的. 线" (Code "p0") ", ..., " (Code "p11")
      "是内部的. 水平画的两个晶体管是双向工作的." fig:full-adder)
   (P "这个电路可以通过如下定义在逻辑中表示:"
      (MB (Left
           (: (apply appl $Add1_Imp (AddArgs)) $equiv)
           (: $exists (split1 $p_0 $p_1 $p_2 $p_3 $p_4 $p_5 $p_6 $p_7 $p_8 $p_9 $p_10 $p_11) $.)
           (Ind 1 (&conj (appl $Ptran $p_1 $p_0 $p_2) (appl $Ptran $cin:it $p_0 $p_3)
                         (appl $Ptran $b $p_2 $p_3) (appl $Ptran $a $p_2 $p_4)) $conj)
           (Ind 1 (&conj (appl $Ptran $p_1 $p_3 $p_4) (appl $Ntran $a $p_4 $p_5)
                         (appl $Ntran $p_1 $p_4 $p_6) (appl $Ntran $b $p_5 $p_6)) $conj)
           (Ind 1 (&conj (appl $Ntran $p_1 $p_5 $p_11) (appl $Ntran $cin:it $p_6 $p_11)
                         (appl $Ptran $a $p_0 $p_7) (appl $Ptran $b $p_0 $p_7)) $conj)
           (Ind 1 (&conj (appl $Ptran $a $p_0 $p_8) (appl $Ptran $cin:it $p_7 $p_1)
                         (appl $Ptran $b $p_8 $p_1) (appl $Ntran $cin:it $p_1 $p_9)) $conj)
           (Ind 1 (&conj (appl $Ntran $b $p_1 $p_10) (appl $Ntran $a $p_9 $p_11)
                         (appl $Ntran $b $p_9 $p_11) (appl $Ntran $a $p_10 $p_11)) $conj)
           (Ind 1 (&conj (app $Pwr $p_0) (appl $Ptran $p_4 $p_0 $sum:it) (appl $Ntran $p_4 $sum:it $p_11)) $conj)
           (Ind 1 (&conj (app $Gnd $p_11) (appl $Ptran $p_1 $p_0 $cout:it) (appl $Ntran $p_1 $cout:it $p_11))))))
   (H3. "验证" #:id "full-adder-verif")
   (P "要验证实现" $Add1_Imp "正确地实现了规约" $Add1 ", 必须证明: 如果" $a ", " $b ", " $cin:it ", "
      $sum:it "和" $cout:it "满足实现所施加的约束, 那么它们也满足规约. 形式地说:"
      (MB (&sup (apply appl $Add1_Imp (AddArgs)) (apply appl $Add1 (AddArgs)))))
   (P "证明这个推出式最直接的方法, 是分别考虑八种可能的输入组合.")
   (P "像对反相器所做的那样的操作给出了以下八个事实:"
      (MB (Tab "right center left"
               (Fact $T:sf $T:sf $T:sf $T:sf $T:sf)
               (Fact $T:sf $T:sf $F:sf $F:sf $T:sf)
               (Fact $T:sf $F:sf $T:sf $F:sf $T:sf)
               (Fact $T:sf $F:sf $F:sf $T:sf $F:sf)
               (Fact $F:sf $T:sf $T:sf $F:sf $T:sf)
               (Fact $F:sf $T:sf $F:sf $T:sf $F:sf)
               (Fact $F:sf $F:sf $T:sf $T:sf $F:sf)
               (Fact $F:sf $F:sf $F:sf $F:sf $F:sf))))
   (P "推导出这些等式等价于对所有输入值进行穷尽的模拟, 最好由计算机来完成. 从这八个等式可以得出:"
      (MB (&equiv (apply appl $Add1_Imp (AddArgs)) (apply appl $Add1 (AddArgs))))
      "由此便可得到我们想要的推出式, 因为如果" (&equiv $t_1 $t_2) ", 那么" (&sup $t_1 $t_2) "自然更是成立.")
   (H2. $n "位加法器" #:id "n-bit-adder")
   (P "本章的例子旨在阐明如何用高阶逻辑表示参数化的系统. 一个" $n "位加法器从两个" $n
      "位输入和一个1位进位输入计算出一个" $n "位的和以及一个1位进位输出. 参数" $n
      "的每个值确定一个在大小为" (n+1 $n) "的字上运算的加法器 (之所以是" (Q (n+1 $n)) ", 是因为" $n
      "从0开始计数; 例如, 如果" $n "为0, 我们得到一个1位加法器).")
   (H3. "规约" #:id "adder-spec")
   (P "这是一个" $n "位加法器的图:" fig:adder)
   (P "线" (Code "cin") "和" (Code "cout") "承载1位字, 线" (Code "a") ", " (Code "b") "和"
      (Code "sum") "承载" $n "位字. 我们将把1位字建模为布尔值, 把" $n
      "位字建模为从自然数到布尔值的函数. 因此4位字1101由一个函数" $f "表示, 使得"
      (&= (app $f $0) $T:sf) ", " (&= (app $f $1) $F:sf) ", " (&= (app $f $2) $T:sf) "且"
      (&= (app $f $3) $T:sf) ". 为了把字与数联系起来, 我们使用一个函数" $Val ", 使得"
      (appl $Val $n $f) "是" (@ (n+1 $n)) "位字" (: (app $f $n) (app $f (&- $n $1)) $..c (app $f $0))
      "所表示的数. " $Val "可以用" (Em "原始递归") "来定义.")
   (P $Val "的原始递归定义由两部分组成: 一个规定" (app $Val $0) "的" (Em "基础") ", 以及一个用"
      (appl $Val $n $f) "来规定" (appl $Val (n+1 $n) $f) "的" (Em "递归") ". 基础是:"
      (MB (&= (appl $Val $0 $f) (app $Bit_Val (app $f $0))))
      "递归是:"
      (MB (&= (appl $Val (n+1 $n) $f)
              (&+ (&c* (^ $2 (n+1 $n)) (app $Bit_Val (app $f (n+1 $n)))) (appl $Val $n $f)))))
   (P "为了规约一个" $n "位加法器, 我们将定义一个高阶函数" $Adder ", 它作用于数" (&- $n $1)
      "时得到一个规约该加法器的谓词. 因此, 例如, " (app $Adder $3) "是一个规约4位加法器的谓词. "
      $Adder "的定义是:"
      (MB (Adder-spec)))
   (H3. "实现" #:id "adder-impl")
   (P "一个" $n "位加法器可以通过把" $n "个全加器连接在一起来构建. 下图展示了一个" (@ (n+1 $n))
      "位加法器. 输入是一个单个位的进位输入" (Code "cin") "和两个" (@ (n+1 $n)) "位字"
      (Code "a(n)a(n-1)...a(0)") "和" (Code "b(n)b(n-1)...b(0)") ". 输出是一个" (@ (n+1 $n))
      "位的和" (Code "sum(n)sum(n-1)...sum(0)") "以及一个1位进位输出" (Code "cout") "."
      fig:adder-chain)
   (P "为了在逻辑中表达这个图, 我们定义" (apply appl (app $Adder_Imp $n) (AddArgs))
      " {译注: 原文此处写作" (appl (app $Adder_Imp $n) $a $b $cin:it (It "out") $cout:it) ", 应为笔误.}, 其中"
      $Adder_Imp "是一个高阶函数, 它作用于数" $n "时得到规约一个" (n+1 $n) "位加法器的实现的谓词.")
   (P "下面给出" $Adder_Imp "的两个逻辑上等价的定义. 第一个是简单的原始递归定义. "
      "第二个旨在模仿用MODEL " (Cites "lattice" "Lattice")
      " 这样的商用硬件描述语言可能会如何描述这个加法器. 这第二个定义阐明了这样一个论断: "
      "纯逻辑具有专用语言中的所有表达能力.")
   (H4. "加法器电路的递归描述" #:id "adder-recursive")
   (P "对应于上图的" $Adder_Imp "的原始递归定义有如下基础:"
      (MB (&equiv (apply appl (app $Adder_Imp $0) (AddArgs))
                  (appl $Add1 (app $a $0) (app $b $0) $cin:it (app $sum:it $0) $cout:it)))
      "定义的递归部分是说, 一个" (@ (&+ $n $2)) "位加法器是这样构建的: 先构建一个" (n+1 $n)
      "位加法器, 然后把它的进位输出连接到一个1位加法器的进位输入."
      (MB (Left (: (apply appl (app $Adder_Imp (n+1 $n)) (AddArgs)) $equiv)
                (Ind 0.5 (Exists $c (: (appl (app $Adder_Imp $n) $a $b $cin:it $sum:it $c) $conj)))
                (Ind 2 (appl $Add1 (app $a (n+1 $n)) (app $b (n+1 $n)) $c (app $sum:it (n+1 $n)) $cout:it)))))
   (H4. "加法器电路的迭代描述" #:id "adder-iterative")
   (P "为了显示高阶逻辑的表达能力, 我们将展示如何模仿下面这个用MODEL写的" (Q "部件规约") "."
      (CodeB "PART Adder_Imp (n) [a(0:n),b(0:n),cin] -> sum(0:n),cout
 SIGNAL c(0:n+1)
 INTEGER i
 cin -> c(0)
 FOR i = 0:n CYCLE
  Add1[a(i),b(i),c(i)] -> sum(i),c(i+1)
 REPEAT
 c(n+1) -> cout
END"))
   (P "下面逐行解释这段代码."
      (Ol
       (Li (Code "PART Adder_Imp (n) [a(0:n),b(0:n),cin] -> sum(0:n),cout")
           (P "正在规约一个名为" (Code "Adder_Imp") "的部件.")
           (Ol #:attr* '((type "a"))
               (Li (Code "(n)")
                   (P "表明这个部件以一个数" (Code "n") "为参数."))
               (Li (Code "[a(0:n),b(0:n),cin]")
                   (P "表明" (Code "Adder_Imp") "有两个名为" (Code "a") "和" (Code "b") "的"
                      (Code "(n+1)") "位输入, 以及一个名为" (Code "cin") "的单个位输入."))
               (Li (Code "-> sum(0:n),cout")
                   (P "表明" (Code "Adder_Imp") "有一个名为" (Code "sum") "的" (Code "(n+1)")
                      "位输出 {译注: 原文此处写作" (Code "out") ", 应为笔误.} 和一个名为"
                      (Code "cout") "的1位输出."))))
       (Li (Code "SIGNAL c(0:n+1)")
           (P "声明一根名为" (Code "c") "的" (Q "局部") (Code "(n+1)") "位线."))
       (Li (Code "INTEGER i")
           (P "声明一个名为" (Code "i") "的局部整数值变量."))
       (Li (Code "cin -> c(0)")
           (P "规定" (Code "cin") "连接到" (Code "c") "的第" (Code "0") "位."))
       (Li (Code "FOR i = 0:n CYCLE")
           (P "开始一个迭代, 其中迭代体 (见下) 在" (Code "i") "依次取值" (Code "0") ", "
              (Code "1") ", ..., " (Code "n") "时执行."))
       (Li (Code "Add1[a(i),b(i),c(i)] -> sum(i),c(i+1)")
           (P "是迭代体; 它规定了" (Code "Add1") "的一个实例, 以" (Code "a") ", " (Code "b") "和"
              (Code "c") "的第" (Code "i") "位作为输入, 以" (Code "sum") "的第" (Code "i") "位和"
              (Code "c") "的第" (Code "i+1") "位作为输出."))
       (Li (Code "REPEAT")
           (P "结束迭代."))
       (Li (Code "c(n+1) -> cout")
           (P "规定" (Code "c") "的第" (Code "n+1") "位连接到" (Code "cout") "."))
       (Li (Code "END")
           (P "结束" (Code "Adder_Imp") "的规约."))))
   (P "把MODEL部件规约转写为高阶逻辑就是:"
      (MB (Left (: (apply appl (app $Adder_Imp $n) (AddArgs)) $equiv)
                (: $exists $c $.)
                (Ind 0.3 (&= $cin:it (app $c $0)) $conj)
                (Ind 0.3 (Iter $0 $n (Lam $i (appl $Add1 (app $a $i) (app $b $i) (app $c $i)
                                                   (app $sum:it $i) (app $c (n+1 $i)))))
                     $conj)
                (Ind 0.3 (&= (app $c (n+1 $n)) $cout:it)))))
   (P "注意在逻辑中:"
      (Ul (Li "一个" (Q "部件规约") "只不过是一个函数的定义,")
          (Li "一个" (Q "信号声明") "是一个存在量化,")
          (Li "一个连线规约 (例如" (Code "cin -> c(0)") ") 是一个等式, 并且")
          (Li "一个迭代只不过是对高阶函数" $Iterate "的一次调用."))
      "不需要" (Em "特设") "的硬件描述构造, 纯逻辑就足够了.")
   (H3. "验证" #:id "adder-verif")
   (P "要验证这个加法器, 我们对" $n "归纳证明:"
      (MB (&sup (apply appl (app $Adder_Imp $n) (AddArgs)) (apply appl (app $Adder $n) (AddArgs))))
      "归纳的基础是:"
      (MB (&sup (apply appl (app $Adder_Imp $0) (AddArgs)) (apply appl (app $Adder $0) (AddArgs)))))
   (P "把" $Adder_Imp "和" $Adder "的定义代入上面的推出式, 然后把得到的表达式化简为一个重言式, "
      "就很容易证明这一点. 归纳步骤是:"
      (MB (Left (@ (&sup (apply appl (app $Adder_Imp $n) (AddArgs))
                         (apply appl (app $Adder $n) (AddArgs))))
                $sup
                (@ (&sup (apply appl (app $Adder_Imp (n+1 $n)) (AddArgs))
                         (apply appl (app $Adder (n+1 $n)) (AddArgs)))))))
   (P "这可以用简单的算术证明. Albert Camilleri已经用HOL系统生成了递归规约的加法器的正确性证明.")
   (H2. "时序器件" #:id "sequential")
   (P "到目前为止的所有例子都是组合的; 即输出上的值只依赖于当前的输入值, 而不依赖于过去时间的输入值. "
      "时序器件可以这样建模: 把线上的值取为时间的函数. 例如, 一个输入线为" (Code "i") ", 输出线为"
      (Code "o") "的单位延迟元件" (Code "Del") ", 是通过规定时间" (n+1 $t) "的输出值等于时间" $t
      "的输入值来建模的. 这在高阶逻辑中表达为:"
      (MB (&equiv (appl $Del $i $o) (Forall $t (&= (app $o (n+1 $t)) (app $i $t))))))
   (P "组合器件可以建模为没有延迟的时序器件. 为了说明这一点, 回忆加法器的规约:"
      (MB (Adder-spec)))
   (P "变量" $a ", " $b "和" $sum:it "取遍字 (建模为函数), 变量" $cin:it "和" $cout:it
      "取遍真值. 为了把加法器建模为零延迟的时序器件, 我们必须用一个参数为时间的函数的谓词来表示它的行为."
      (MB (Left (: (appl (app $Combinational_Adder $n) $a^ $b^ $cin:it^ $sum:it^ $cout:it^) $equiv)
                (Ind 0.5 (Forall $t (appl (app $Adder $n) (app $a^ $t) (app $b^ $t) (app $cin:it^ $t)
                                          (app $sum:it^ $t) (app $cout:it^ $t)))))))
   (P "变量" $a^ ", " $b^ "和" $sum:it^ "取遍从时间到字的函数, 变量" $cin:it^ "和" $cout:it^
      "取遍从时间到真值的函数. 因此, 例如, " (app (app $sum:it^ $7) $5) "是时间7输出的字的第5位. "
      "{译注: 原文此处写作" (app (app (&prime (It "out")) $7) $5) ", 应为笔误.} "
      "如果我们想把加法器规约为具有单位延迟, 那么可以定义:"
      (MB (Left (: (appl (app $Unitdelay_Adder $n) $a^ $b^ $cin:it^ $sum:it^ $cout:it^) $equiv)
                (Ind 0.5 (Forall $t (appl (app $Adder $n) (app $a^ $t) (app $b^ $t) (app $cin:it^ $t)
                                          (app $sum:it^ (n+1 $t)) (app $cout:it^ (n+1 $t))))))))
   (H2. "时序乘法器" #:id "multiplier")
   (P "作为时序器件的规约和验证的一个例示, 我们下面描述一个乘法器. 为了简化细节, 我们 (不切实际地) "
      "假定线承载的是数而不是字. 这使我们能够在规约中使用普通的算术运算符.")
   (H3. "规约" #:id "mult-spec")
   (P "乘法器被规约为有两个输入和两个输出." fig:mult-box)
   (P (Code "Mult") "所需行为的一个非形式规约是:"
      (P (B "如果"))
      (Ul (Li (Code "done") "在时间" $t_1 "的值为" $T:sf ", 并且")
          (Li $t_2 "是" $t_1 "之后" (Code "done") "再次取值" $T:sf "的第一个时间, 并且")
          (Li (Code "i1") "和" (Code "i2") "上的值从" $t_1 "到" $t_2 "是稳定的,"))
      (P (B "那么"))
      (Ul (Li (Code "o") "在时间" $t_2 "的值是" (Code "i1") "和" (Code "i2") "在时间" $t_1 "的值的乘积.")))
   (P "为了在逻辑中把这一点形式化, 必须表示各种时间概念, 例如" (Q "之后的第一个时间") "和" (Q "稳定") ".")
   (H4. "一些时间谓词" #:id "temporal-predicates")
   (P "谓词" $Stable "的定义使得" (app (appl $Stable $t_1 $t_2) $f) "为真, 当且仅当" $f "的值从" $t_1
      "直到时间" $t_2 "之前一刻都是常量. 形式地:"
      (MB (&equiv (app (appl $Stable $t_1 $t_2) $f)
                  (Forall $t (&sup (&conj (&<= $t_1 $t) (&< $t $t_2))
                                   (@ (&= (app $f $t) (app $f $t_1))))))))
   (P "谓词" $Next "的定义使得" (app (appl $Next $t_1 $t_2) $f) "为真, 当且仅当" $t_2 "是" $t_1
      "之后使得" (&= (app $f $t_2) $T:sf) "的第一个时间. 形式地:"
      (MB (&equiv (app (appl $Next $t_1 $t_2) $f)
                  (&conj (&< $t_1 $t_2) (app $f $t_2)
                         (@ (Forall $t (&sup (&conj (&< $t_1 $t) (&< $t $t_2)) (&neg (app $f $t))))))))
      "利用" $Stable "和" $Next ", " (Code "Mult") "的规约可以用如下定义的谓词" $Mult "来表示:"
      (MB (Left (: (appl $Mult $i_1 $i_2 $o $done:it) $equiv)
                (Ind 0.3 (app $done:it $t_1) $conj)
                (Ind 0.3 (app (appl $Next $t_1 $t_2) $done:it) $conj)
                (Ind 0.3 (app (appl $Stable $t_1 $t_2) $i_1) $conj)
                (Ind 0.3 (app (appl $Stable $t_1 $t_2) $i_2))
                (Ind 0.3 $sup)
                (Ind 0.3 (@ (&= (app $o $t_2) (&c* (app $i_1 $t_1) (app $i_2 $t_1)))))))
      "{译注: 原文在" (app (appl $Stable $t_1 $t_2) $i_2) "之后多了一个" $conj
      ", 应为笔误. 此外, 这里的" $t_1 "和" $t_2 "应理解为全称量化的, 参见" (Ref "mult-verif")
      "中展开后的形式.}")
   (H3. "实现" #:id "mult-impl")
   (P "这是一个满足规约" (appl $Mult $i_1 $i_2 $o $done:it) "的电路:" fig:multiplier)
   (P "这个器件的组件规约如下:"
      (MB (Tab "right center left"
               (list (appl $Mux $ctl:it $i_1 $i_2 $o) $equiv
                     (Forall $t (&= (app $o $t) (Cond (app $ctl:it $t) (app $i_1 $t) (app $i_2 $t)))))
               (list (appl $Reg $i $o) $equiv (Forall $t (&= (app $o (n+1 $t)) (app $i $t))))
               (list (appl $Flipflop $i $o) $equiv (Forall $t (&= (app $o (n+1 $t)) (app $i $t))))
               (list (appl $Dec $i $o) $equiv (Forall $t (&= (app $o $t) (&- (app $i $t) $1))))
               (list (appl $Add $i_1 $i_2 $o) $equiv
                     (Forall $t (&= (app $o $t) (&+ (app $i_1 $t) (app $i_2 $t)))))
               (list (appl $Zero_Test $i $o) $equiv (Forall $t (&= (app $o $t) (@ (&= (app $i $t) $0)))))
               (list (appl $Or_Gate $i_1 $i_2 $o) $equiv
                     (Forall $t (&= (app $o $t) (&disj (app $i_1 $t) (app $i_2 $t)))))
               (list (app $Zero $o) $equiv (Forall $t (&= (app $o $t) $0))))))
   (P "上图对应的行为在逻辑中刻画如下:"
      (MB (Left
           (: (appl $Mult_Imp $i_1 $i_2 $o $done:it) $equiv)
           (: $exists (split1 $b_1 $b_2 $b_3 $b_4 $l_1 $l_2 $l_3 $l_4 $l_5 $l_6 $l_7 $l_8 $l_9 $l_10) $.)
           (Ind 1 (&conj (appl $Mux $done:it $l_8 $l_7 $l_6) (appl $Reg $l_6 $o) (appl $Add $l_8 $o $l_7)
                         (appl $Dec $i_1 $l_5)) $conj)
           (Ind 1 (&conj (appl $Mux $done:it $l_5 $l_3 $l_4) (appl $Mux $done:it $i_1 $l_2 $l_1)
                         (appl $Reg $l_1 $l_10)) $conj)
           (Ind 1 (&conj (appl $Dec $l_10 $l_2) (appl $Dec $l_2 $l_3) (app $Zero $l_9)
                         (appl $Mux $b_4 $l_9 $i_2 $l_8)) $conj)
           (Ind 1 (&conj (appl $Zero_Test $i_1 $b_4) (appl $Zero_Test $l_4 $b_1)
                         (appl $Zero_Test $i_2 $b_2)) $conj)
           (Ind 1 (&conj (appl $Or_Gate $b_1 $b_2 $b_3) (appl $Flipflop $b_3 $done:it))))))
   (H3. "验证" #:id "mult-verif")
   (P "乘法器实现的正确性是通过证明对于" $i_1 ", " $i_2 ", " $o "和" $done:it "的所有值:"
      (MB (&sup (appl $Mult_Imp $i_1 $i_2 $o $done:it) (appl $Mult $i_1 $i_2 $o $done:it)))
      "来确立的. 展开" $Mult "的定义, 然后稍微重新整理一下结果, 得到:"
      (MB (Tab "left left"
               #:attr* '((columnspacing "0.2em"))
               (list (: $forall (split1 $t_1 $t_2) $.) (: (appl $Mult_Imp $i_1 $i_2 $o $done:it) $conj))
               (list $ (: (app $done:it $t_1) $conj))
               (list $ (: (app (appl $Next $t_1 $t_2) $done:it) $conj))
               (list $ (: (app (appl $Stable $t_1 $t_2) $i_1) $conj))
               (list $ (app (appl $Stable $t_1 $t_2) $i_2))
               (list $ $sup)
               (list $ (@ (&= (app $o $t_2) (&c* (app $i_1 $t_1) (app $i_2 $t_1)))))))
      "{译注: 同样去掉了原文在" (app (appl $Stable $t_1 $t_2) $i_2) "之后多出的" $conj ".}")
   (P "这可以通过对" (&- $t_2 $t_1) "进行数学归纳来证明. 证明大部分是常规的, 但有几处稍微棘手的地方. "
      "需要一些关于" $+ "和" $c* "的初等结果, 以及以下关于时间的引理:"
      (MB (Left
           (&sup (app $f (n+1 $t)) (app (appl $Next $t (n+1 $t)) $f))
           (&sup (&conj (app (appl $Next $t_1 $t_2) $f) (&neg (app $f (n+1 $t_1))))
                 (app (appl $Next (n+1 $t_1) $t_2) $f))
           (&sup (&conj (app (appl $Next $t_1 $t_2) $f) (app (appl $Next $t_1 $t_3) $f))
                 (@ (&= $t_2 $t_3)))
           (&sup (&conj (app (appl $Next $t (&+ (@ (n+1 $t)) $d)) $f) (&neg (app $f (n+1 $t))))
                 (&neg (@ (&= $d $0))))
           (&sup (app (appl $Stable $t_1 $t_2) $f) (app (appl $Stable (n+1 $t_1) $t_2) $f))
           (&sup (&conj (app (appl $Stable $t (&+ (@ (n+1 $t)) $d)) $f) (&neg (@ (&= $d $0))))
                 (@ (&= (app $f $t) (app $f (n+1 $t))))))))
   (P "我们在这里不给出证明的细节. 用HOL系统生成它并不困难. Tom Melham做过一个类似的例子: "
      "一个计算阶乘函数的器件. 在此过程中, 他发现了一些关于自定时器件推理的一般原则. "
      "细节将在一篇即将发表的论文中给出.")
   (H2. "边沿触发的Dtype" #:id "dtype")
   (P "上一章描述的乘法器的实现是在寄存器传输级描述的. 这是一个抽象层次, 在这个层次上器件被看作时序机. "
      "在这个层次上, 寄存器被建模为没有显式时钟线的单位延迟元件. 要用实际的硬件实现这样的寄存器, "
      "必须使用像Dtype器件这样的东西:" fig:dtype-box)
   (H3. "规约" #:id "dtype-spec")
   (P (Code "Dtype") "的一个非形式的行为规约是:"
      (P (B "如果"))
      (Ul (Li "时钟" (Code "ck") "在时间" $t_1 "有一个上升沿, 并且")
          (Li (Code "ck") "的下一个上升沿在" $t_2 ", 并且")
          (Li (Code "d") "上的值在" $t_1 "之前的" $c1:sf "个时间单位内是稳定的 (" $c1:sf
              "是建立时间), 并且")
          (Li $t_1 "和" $t_2 "之间至少有" $c2:sf "个时间单位 (" $c2:sf "是最小时钟周期),"))
      (P (B "那么"))
      (Ul (Li (Code "q") "上的值将从" $t_1 "之后" $c3:sf "个时间单位 (" $c3:sf "是开始时间) 直到"
              $t_2 "之后" $c4:sf "个时间单位 (" $c4:sf "是结束时间) 保持稳定, 并且")
          (Li (Code "q") "在开始时间和结束时间之间的值将等于建立时间内" (Code "d") "上保持稳定的值.")))
   (P "为了把这一点形式化, 我们需要定义什么是" (Q "上升沿") ". 我们将继续使用离散的时间模型, "
      "但时间的粒度将比以前更细. 一个从时间到真值的函数被定义为在时间" $t "上升, 如果它在时间"
      (&- $t $1) "为" $F:sf "而在" $t "为" $T:sf ". 形式地:"
      (MB (&equiv (app (app $Rise $f) $t)
                  (&conj (@ (&= (app $f (&- $t $1)) $F:sf)) (@ (&= (app $f $t) $T:sf)))))
      "上面的Dtype规约现在可以在逻辑中表达为:"
      (MB (Tab "left left"
               #:attr* '((columnspacing "0.2em"))
               (list (: (appl (appl $Dtype $c1:sf $c2:sf $c3:sf $c4:sf) $d $ck:it $q) $equiv) $)
               (list (: $forall (split1 $t_1 $t_2) $.) (: (app (app $Rise $ck:it) $t_1) $conj))
               (list $ (: (app (appl $Next $t_1 $t_2) (app $Rise $ck:it)) $conj))
               (list $ (: (@ (&> (&- $t_2 $t_1) $c2:sf)) $conj))
               (list $ (app (appl $Stable (&- $t_1 $c1:sf) $t_1) $d))
               (list $ $sup)
               (list $ (@ (&conj (app (appl $Stable (&+ $t_1 $c3:sf) (&+ $t_2 $c4:sf)) $q)
                                 (@ (&= (app $q $t_2) (app $d $t_1)))))))))
   (P "参数" $c1:sf ", " $c2:sf ", " $c3:sf "和" $c4:sf "是Dtype的定时常量; 它们的值取决于器件是如何制造的.")
   (P "如果我们把信号抽象为在时钟上升沿出现的值的序列, 那么Dtype就成为一个单位延迟. "
      "对这类抽象的形式分析目前正由Tom Melham作为他博士研究的一部分进行研究.")
   (H3. "实现" #:id "dtype-impl")
   (P "Dtype的一个常见实现使用NAND门:" fig:dtype-nand)
   (H3. "验证" #:id "dtype-verif")
   (P "为了表明这个实现能够工作, 我们必须使用一个NAND门有延迟的模型, 因为正是反馈回路中的延迟提供了记忆. "
      "最简单的这种模型是每个门都有单位延迟:"
      (MB (Tab "right center left"
               (list (appl $NAND $i_1 $i_2 $o) $equiv
                     (Forall $t (&= (app $o (n+1 $t)) (&neg (@ (&conj (app $i_1 $t) (app $i_2 $t)))))))
               (list (appl $NAND3 $i_1 $i_2 $i_3 $o) $equiv
                     (Forall $t (&= (app $o (n+1 $t))
                                    (&neg (@ (&conj (app $i_1 $t) (app $i_2 $t) (app $i_3 $t))))))))))
   (P "Dtype的实现可以通过如下定义在逻辑中表示:"
      (MB (Left
           (: (appl $Dtype_Imp $d $ck:it $q) $equiv)
           (: $exists (split1 $p_1 $p_2 $p_3 $p_4 $p_5) $.)
           (Ind 1 (&conj (appl $NAND $p_2 $d $p_1) (appl $NAND3 $p_3 $ck:it $p_1 $p_2)) $conj)
           (Ind 1 (&conj (appl $NAND $p_4 $ck:it $p_3) (appl $NAND $p_1 $p_3 $p_4)) $conj)
           (Ind 1 (&conj (appl $NAND $p_3 $p_5 $q) (appl $NAND $q $p_2 $p_5)))))
      "然后可以证明:"
      (MB (&sup (appl $Dtype_Imp $d $ck:it $q) (appl (appl $Dtype $2 $3 $4 $1) $d $ck:it $q))))
   (P "这表明, 如果每个NAND门都有单位延迟, 那么Dtype的建立时间为2, 最小时钟周期为3, 开始时间为4, "
      "结束时间为1. 这个形式证明相当复杂. 它已经由John Herbert手工完成.")
   (H2. "结论" #:id "conclusions")
   (P "这里给出的例子表明, 高阶逻辑是一种可以规约各种各样的行为和结构的形式体系. 借助合适的函数 (例如"
      $Iterate "), 可以让规约看起来像传统的硬件描述, 同时又保持逻辑上的纯粹性 (因而保持形式上的可处理性).")
   (P "硬件验证需要各种推理."
      (Ul (Li "加法器的例子表明需要数学归纳 (既用于处理迭代结构, 也用于证明算术引理).")
          (Li "乘法器的例子表明需要关于时间概念 (" $Next ", " $Stable "等) 的推理.")
          (Li "Dtype和单位延迟表明需要关于不同时间尺度之间的抽象的推理."))
      "所有这些推理都可以用逻辑的标准推理规则来完成.")
   (H2. "致谢" #:id "acknowledgements")
   (P "把高阶逻辑用于硬件规约和验证是由Keith Hanna开创的. 这里给出的许多技术改编自Ben Moszkowski"
      "把时态逻辑应用于硬件描述的工作. 我从他那里学到了" (Ref "circuit-structure")
      "中描述的把电路表示为谓词的方法. 我与HOL系统的用户进行过许多有益的讨论. "
      "他们包括都来自剑桥的Albert Camilleri, Nives Chaplin, Inder Dhingra, John Herbert, "
      "Tom Melham和Edmund Ronald, 以及来自University of Calgary的Jeff Joyce. "
      "Don Gaubatz, Andy Hopper和Peter Robinson耐心地向我解释了MOS电路中出现的各种电学现象.")
   (P "Avra Cohn, Inder Dhingra和John Herbert指出了本文初稿中的错误.")
   (H2. "参考文献" #:id "references")
   (Ul
    (Bib "church" "Church"
         "A. Church. " (I "A Formulation of the Simple Theory of Types")
         ". Journal of Symbolic Logic 5, 1940.")
    (Bib "clocksin" "Clocksin"
         "W. F. Clocksin. " (I "Logic Programming and the Specification of Circuits")
         ". Computer Laboratory Technical Report No. 72, 1985.")
    (Bib "gordon83" "Gordon83"
         "M. J. C. Gordon. " (I "LCF_LSM")
         ". University of Cambridge Computer Laboratory Technical Report No. 41, 1983.")
    (Bib "gordon85a" "Gordon85(a)"
         "M. J. C. Gordon. " (I "HOL: A Machine Oriented Formulation of Higher-Order Logic")
         ". University of Cambridge Computer Laboratory Technical Report No. 68, 1985.")
    (Bib "gordon85b" "Gordon85(b)"
         "M. J. C. Gordon. " (I "HOL: A Proof Generating System for Higher-Order Logic")
         ". 即将发表的技术报告.")
    (Bib "halpern" (Span "Halpern " (I "et al."))
         "J. Halpern, Z. Manna and B. Moszkowski. " (I "A Hardware Semantics based on Temporal Intervals")
         ". In the proceedings of the "
         (I "10-th International Colloquium on Automata, Languages and Programming")
         ", Barcelona, Spain, 1983.")
    (Bib "hanna" "Hanna &amp; Daeche"
         "F. K. Hanna and N. Daeche. " (I "Specification and Verification using Higher-Order Logic")
         ". Proceedings of the " (I "7th International Conference on Computer Hardware Design Languages")
         ". Tokyo, 1985.")
    (Bib "hatcher" "Hatcher"
         "W. Hatcher. " (I "The Logical Foundations of Mathematics") ". Pergamon Press, 1982.")
    (Bib "hoare" "Hoare"
         "C. A. R. Hoare. " (I "A Calculus of Total Correctness for Communicating Processes")
         ". Science of Computer Programming, Vol. 1, No. 1, 1981.")
    (Bib "lattice" "Lattice"
         (I "Designing with Gate Arrays") ". Lattice Logic Limited, 9 Wemyss Place, Edinburgh EH3 6DH, 1982.")
    (Bib "milner" "Milner"
         "R. Milner. " (I "A Calculus of Communicating Systems")
         ". Lecture Notes in Computer Science No. 92. Springer-Verlag, 1980."))
   ))
