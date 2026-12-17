#lang racket
(provide data_representations.html)
(require SMathML)
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...)
     (Table
      (Tr (Td x) ...)
      ...))))
(define (Href url . html*)
  (keyword-apply A '(#:attr*) `(((href ,url))) html*))
(define (cite-link n) (Href (format "#ref~a" n) (number->string n)))
(define (Cites . n*)
  (apply Span
         (append (list "[")
                 (add-between (map cite-link n*) ", ")
                 (list "]"))))
(define (CiteR a b)
  (Span "[" (cite-link a) "&ndash;" (cite-link b) "]"))
(define (Bib . bib*)
  (apply Ol
         (for/list ((bib (in-list bib*))
                    (i (in-naturals 1)))
           (keyword-apply Li '(#:attr*) `(((id ,(format "ref~a" i)))) bib))))
(define (Txt . x*)
  (apply : (map (lambda (x) (if (string? x) (Mtext x) x)) x*)))
(define (Tab #:attr* [attr* '()] align . row*)
  (keyword-apply
   Mtable '(#:attr*) `(((columnalign ,align) . ,attr*))
   (map (lambda (row) (apply Mtr (map Mtd row))) row*)))
(define (Lines . x*)
  (apply Tab "left" (map list x*)))
(define (Ind k . x*)
  (apply : (Mspace #:attr* `((width ,(format "~aem" k)))) x*))
(define Sp (&split 1))
;ALGOL-like notation
(define (Kw s) (Mi s #:attr* '((mathvariant "bold"))))
(define $true:bold (Kw "true"))
(define $false:bold (Kw "false"))
(define $semi (Mo ";"))
(define (Dot t p) (&d* t p))
(define (Syn . x*) (ang0 (apply Txt x*)))
(define $smallintset (Mi "smallintset"))
(define $insert (Mi "insert"))
(define $remove (Mi "remove"))
(define $has (Mi "has"))
(define $size (Mi "size"))
(define (Size x) (app $size x))
(define $Q_has (_ $Q $has))
(define $Q_insert (_ $Q $insert))
(define $Q_remove (_ $Q $remove))
(define (VarDecl T . t*) (Sp (: (Kw "var") (par0 T)) (apply : (add-between t* (Mo ",")))))
;formulas
(define $et (Mo "&amp;" #:attr* '((lspace "0.28em") (rspace "0.28em"))))
(define $notin (Mo "&notin;"))
(define $=df (_ $equiv (Mi "df")))
(define-infix*
  (&et $et)
  (&notin $notin)
  (&=df $=df))
(define (Tri P Q R) (: P (cur0 Q) R))
(define (Ix A k) (: A (bra0 k)))
(define (SetOf x p) (cur0 (: x $\| p)))
(define (Ex k p) (: $exist k (par0 p)))
(define (Rep . x*) (apply appl $A:script x*))
(define $100 (Mn "100"))
(define $a_nj (_ $a $n_j))
(define $v_nj (_ $v $n_j))
(define $Q^_1 (_prime $Q $1))
(define $Q^_2 (_prime $Q $2))
(define $Q^_m (_prime $Q $m))
(define c* (list $c_1 $c_2 $..h $c_n))
(define a* (list $a_1 $a_2 $..h $a_nj))
(define v* (list $v_1 $v_2 $..h $v_nj))
(define $cs (apply &cm c*))
(define $Rep_c (apply Rep c*))
(define (Fj . x*) (apply appl $f_j x*))
(define (Pj . x*) (apply appl $P_j x*))
(define (Call t p . arg*) (Dot t (apply appl p arg*)))
(define (Smallset k m)
  (SetOf $i (Ex $k (&et (&<= $1 $k m) (&= (Ix $A $k) $i)))))
(define $empty-set (cur0 $))
(define (Single x) (cur0 x))
(define data_representations.html
  (TnTmPrelude
   #:title "数据表示的正确性证明"
   #:css "styles.css"
   (H1. "数据表示的正确性证明")
   (P "C. A. R. Hoare (The Queen's University of Belfast计算机科学系). 原文标题为"
      (Q "Proof of Correctness of Data Representations")
      ", 载于Acta Informatica 1, 271-281 (1972), 1972年2月16日收稿.")
   (H2 "翻译术语对照")
   (set-attr*
    (SimpleTable
     ("英文" "中文")
     ("stepwise refinement" "逐步求精")
     ("data representation / representation function" "数据表示 / 表示函数")
     ((Span $p " models " $f) (Span $p "建模了" $f))
     ("invariant / precondition" "不变式 / 前条件")
     ("class declaration" "类声明")
     ("compound identifier" "复合标识符")
     ("function designator / procedure statement" "函数指示符 / 过程语句")
     ("rule of assignment" "赋值规则")
     ("textual substitution" "文本代换")
     ("benevolent side-effect" "善意的副作用")
     ("subcomputation" "子计算")
     ("remote identification" "远程标识")
     ("class concatenation" "类串联")
     ("well-grounded" "良基的"))
    'align "center")
   (H2 "摘要")
   (P "本文提出了一种强有力的方法, 用来简化程序正确性的证明; "
      "并且为带有副作用的函数的问题提供了一些新的见解.")
   (H2. "引论" #:id "introduction")
   (P "在通过逐步求精 " (CiteR 1 4) " 开发程序时, 程序员被鼓励推迟对其数据的表示作出决定, "
      "直到他设计好了算法, 并把它表达为一个在" (Q "抽象") "数据上运行的" (Q "抽象")
      "程序之后. 然后, 他为抽象数据选择某种在计算机存储器中方便而高效的具体表示; "
      "最后, 他用这一具体表示来编写抽象程序所需要的那些原始操作. "
      "本文提出一种自动完成从抽象程序到具体程序的过渡的方法, 以及一种证明其正确性的方法; "
      "也就是说, 证明具体表示具有" (Q "抽象") "程序所期望它具有的一切性质. "
      (Cites 5) " 以代数的语言更为形式地提出过类似的想法, 它给出了模拟的一般定义. "
      "然而, 在实际的程序证明中, 一个限制更多的定义也许会更有用.")
   (P "如果数据表示被证明是正确的, 那么最终的具体程序的正确性就只依赖于原来的抽象程序的正确性. "
      "由于抽象程序通常要短得多, 也更容易证明是正确的, 以这种方式分解证明就大大减轻了证明的总工作量. "
      "此外, 证明的两个部分对应于程序开发中前后相继的阶段, 从而有助于以构造性的方法处理程序的正确性 "
      (Cites 6) ". 最后, 必须提醒一下, 对于更大更复杂的程序, "
      "上面以两个阶段给出的描述很容易推广到多个阶段.")
   (H2. "概念与记号" #:id "concepts")
   (P "假设在一个抽象程序中有某个抽象变量" $t ", 它被看作具有类型" $T
      " (比如说一个小的整数集合). " $t "的具体表示通常由若干个变量" $cs
      "组成, 它们的类型在计算机存储器中被直接 (或较为直接地) 表示. 变量" $t
      "上的原始操作由过程" (&cm $p_1 $p_2 $..h $p_m) "表示, 这些过程的过程体对变量"
      $cs "执行一系列由计算机硬件直接 (或较为直接地) 完成的操作, 并且对应于抽象变量"
      $t "上有意义的操作. 类型" $T "的整个具体表示可以用这些变量和过程的声明来表达. "
      "为此, 我们采用SIMULA 67 " (Cites 7) " 的类声明记号, 它指定了抽象类型" $T
      "与其具体表示之间的关联:"
      (MBL "(1)"
           (Lines (: (Sp (Kw "class") $T) $semi)
                  (Ind 1 (Sp (Kw "begin") (: $..h $cs (Txt "的声明") $..h $semi)))
                  (Ind 5 (Sp (Kw "procedure") $p_1 (: (Syn "形式参数部分") $semi) (: $Q_1 $semi)))
                  (Ind 5 (Sp (Kw "procedure") $p_2 (: (Syn "形式参数部分") $semi) (: $Q_2 $semi)))
                  (Ind 5 (Mtext "......."))
                  (Ind 5 (Sp (Kw "procedure") $p_m (: (Syn "形式参数部分") $semi) (: $Q_m $semi)))
                  (Ind 5 $Q)
                  (Ind 1 (: (Kw "end") $semi))))
      "其中" $Q "是一段为变量" $cs "赋初值 (如果需要的话) 的程序. 和ALGOL 60中一样, 这些"
      $p "中的任何一个都可以是函数; 这通过在过程声明前面加上过程的类型来表示.")
   (P "为类型" $T "声明了一个表示以后, 就需要在抽象程序中用它来声明所有要以这种方式表示的变量. "
      "为此我们使用记号:"
      (MB (: (VarDecl $T $t) $semi))
      "或者对于多个声明:"
      (MB (: (VarDecl $T $t_1 $t_2 $..h) $semi))
      "同样的记号可以用来指定数组, 函数和参数的类型. 在作出这些声明的块中, 需要以过程"
      (&cm $p_1 $p_2 $..h $p_m) "的过程体所定义的方式对变量" (&cm $t $t_1 $..h)
      "进行操作. 这通过引入一种复合的过程调用记号来完成:"
      (MB (: (Sp (Dot $t_i $p_j) (Syn "实际参数部分")) $semi))
      "其中" $t_i "指称要被操作的变量, " $p_j "指称要执行的操作.")
   (P "如果" $p_j "是函数, 那么上面展示的记号是一个函数指示符; 否则它是一个过程语句. 形式"
      (Dot $t_i $p_j) "称为" (Em "复合标识符") ".")
   (P "这些概念和记号是紧密仿照SIMULA 67的概念和记号建立的. 唯一的区别是使用"
      (: (Kw "var") (par0 $T)) "而不是" (: (Kw "ref") (par0 $T))
      ". 这反映了这样一个事实: 在目前的处理中, 已声明的类的对象并不期望通过引用来寻址; "
      "通常它们会在声明它们的块的局部工作空间中连续地占据存储空间, "
      "并且会像块中普通的整型和实型变量一样通过偏移量来寻址.")
   (H2. "例子" #:id "example")
   (P "作为使用这些概念的例子, 考虑一个对若干个小的整数集合进行操作的抽象程序. "
      "已知这些集合的成员从不超过一百个. 此外, 抽象程序中实际用到的操作只有集合的初始清空, "
      "以及插入和删除集合中的单个成员. 它们用过程语句"
      (MB (Call $s $insert $i))
      "和"
      (MB (: (Call $s $remove $i) "."))
      "来表示. 还有一个函数" (Q (Call $s $has $i)) ", 它检验" $i "是否是" $s "的成员.")
   (P "我们决定把每个集合表示为一个有100个整数元素的数组" $A ", 再加上一个指向集合最后一个成员的指针"
      $m "; 当集合为空时" $m "为零. 这一表示可以这样声明:"
      (CodeB "class smallintset;
begin integer m; integer array A[1:100];

        procedure insert(i); integer i;
          begin integer j;
            for j:=1 step 1 until m do
              if A[j]=i then go to end insert;
            m:=m+1;
            A[m]:=i;
  end insert: end insert;

        procedure remove(i); integer i;
          begin integer j, k;
            for j:=1 step 1 until m do
              if A[j]=i then
                begin for k:=j+1 step 1 until m do A[k-1]:=A[k];
                  comment close the gap over the removed member;
                  m:=m-1;
                  go to end remove
                end;
end remove: end remove;

        Boolean procedure has(i); integer i;
          begin integer j;
              has:=false;
              for j:=1 step 1 until m do
                if A[j]=i then
                  begin has:=true; go to end contains end;
end contains: end contains;

    m:=0; comment initialise set to empty;
end smallintset;"))
   (P "注意: 和SIMULA 67中一样, 简单变量参数被假定为按值调用.")
   (H2. "语义与实现" #:id "semantics")
   (P "类声明及对其组成过程的调用的含义, 可以很容易地用文本代换来解释; "
      "这也为一种实用而高效的实现方法提供了有用的线索. 声明"
      (MB (: (VarDecl $T $t) $semi))
      "被看作等价于去掉了" (B "begin") " ... " (B "end")
      "括号的类声明的类体, 其中在类体里声明的标识符" $c_i "或" $p_j "的每一次出现都已加上前缀"
      (Q (: $t $d*)) ". 如果类声明中有初始化语句, 那么这些语句被移走, "
      "并插入到作出该声明的块的复合尾部的紧前面. 因此, 如果" $T "具有 (1) 中展示的形式, 那么"
      (VarDecl $T $t) "等价于:"
      (MB (Lines (: $..h (&cm (Dot $t $c_1) (Dot $t $c_2) $..h (Dot $t $c_n)) (Txt "的声明") $..h $semi)
                 (Sp (Kw "procedure") (: (Call $t $p_1 $..h) $semi) (: $Q^_1 $semi))
                 (Sp (Kw "procedure") (: (Call $t $p_2 $..h) $semi) (: $Q^_2 $semi))
                 (Mtext "....................")
                 (Sp (Kw "procedure") (: (Call $t $p_m $..h) $semi) (: $Q^_m $semi))))
      "其中" (&cm $Q^_1 $Q^_2 $..h $Q^_m $Q^) "是由" (&cm $Q_1 $Q_2 $..h $Q_m $Q)
      "通过在" (&cm $c_1 $c_2 $..h $c_n $p_1 $p_2 $..h $p_m) "的每一次出现前加上前缀"
      (Q (: $t $d*)) "而得到的. 此外, 初始化语句" $Q^ "将已经被插入到块体的语句的紧前面.")
   (P "如果在同一个块中声明了类" $T "的若干个变量, 那么上面描述的方法可以分别应用于其中每一个变量. "
      "但在实际的实现中, 过程体只会被翻译一份. 它会包含一个额外的参数, 即某次调用所要操作的"
      $cs "所在存储块的地址.")
   (H2. "正确性的判据" #:id "criterion")
   (P "在抽象程序中, 一个形如"
      (MBL "(2)" (Call $t_i $p_j $a_1 $a_2 $..h $a_nj))
      "的操作会被期望对变量" $t_i "施行某种变换, 使得它的结果值为" (Fj $t_i $a_1 $a_2 $..h $a_nj)
      ", 其中" $f_j "是抽象程序所需要的某个原始操作. 换言之, 这个过程语句被期望等价于赋值"
      (MB (: (&:= $t_i (Fj $t_i $a_1 $a_2 $..h $a_nj)) $semi))
      "当这一等价成立时, 我们说" $p_j (Em "建模") "了" $f_j
      ". 类似的建模概念也适用于函数. 我们希望抽象程序的证明可以建立在这一等价的基础上, 使用赋值规则 "
      (Cites 8) ", 从而对于任何命题公式" $S ", 抽象程序员可以假定:"
      (MB (: (Tri (_^ $S (Fj $t_i $a_1 $a_2 $..h $a_nj) $t_i)
                  (Call $t_i $p_j $a_1 $a_2 $..h $a_nj)
                  $S)
             "."))
      "{原注: " (_^ $S $y $x) "表示把" $S "中" $x "的所有自由出现替换为" $y "的结果: 如果" $y
      "的某些自由变量会因这一代换而在" $S "中变成约束的, 那么就预先系统地改变" $S
      "中的约束变量以避免这种情况.}")
   (P "此外, 抽象程序员会希望假定所有声明的变量都被初始化为抽象空间中某个指定的值" $d_0 ".")
   (P "数据表示的正确性判据是: 每个" $p_j "都建模了预期的" $f_j ", 并且初始化语句" (Q "建模")
      "了所要的初始值; 从而, 一个对抽象变量进行操作的程序可以正当地被一个对具体表示施行等价操作的程序所替换.")
   (P "因此, 在smallintset的情形下, 我们需要证明:"
      (MBL "(3)"
           (Tab "left center left"
                (list (VarDecl $smallintset $t) (Mtext "")
                      (Txt "把" $t "初始化为" $empty-set "&nbsp;(空集)"))
                (list (Call $t $insert $i) $equiv (&:= $t (&cup $t (Single $i))))
                (list (Call $t $remove $i) $equiv (&:= $t (&cap $t (&neg (Single $i)))))
                (list (Call $t $has $i) $equiv (: (&in $i $t) "."))))
      "{译注: 原文第一行写作" (VarDecl $i $t) ", 应为笔误.}")
   (H2. "证明方法" #:id "proof-method")
   (P "证明的第一个要求是定义写出抽象程序的抽象空间与具体表示的空间之间的关系. "
      "这可以通过给出一个函数" $Rep_c
      "来完成, 它把具体变量映射到它们所表示的抽象对象. 例如, 在smallintset的情形下, 表示函数可以定义为"
      (MBL "(4)" (&= (Rep $m $A)
                     (SetOf (&: $i (Mi "integer"))
                            (Ex $k (&et (&<= $1 $k $m) (&= (Ix $A $k) $i))))))
      "或者用文字来说, " (Q (: (par0 (&cm $m $A)) (Txt "表示" $A "的前" $m "个元素的值的集合")))
      ". 注意, 在这个以及许多其他情形中, " $A:script
      "会是一个多对一的函数. 因此, 不存在唯一的具体值来表示任何一个抽象值.")
   (P "令" $t "表示过程" $p_j "的过程体" $Q_j "执行之前" $Rep_c
      "的值. {译注: 原文此处的最后一个参数写作" $c_m ", 应为笔误.} 那么我们必须证明的是, 在"
      $Q_j "执行之后下面的关系成立:"
      (MB (&= $Rep_c (apply Fj $t v*)))
      "其中" (apply &cm v*) "是" $p_j "的形式参数.")
   (P "使用 " (Cites 8) " 的记号, 需要证明的要求可以表达为:"
      (MB (Tri (&= $t $Rep_c) $Q_j (&= $Rep_c (apply Fj $t v*))))
      "其中" $t "是一个不在" $Q_j "中出现的变量. 在此基础上我们可以说: 相对于" $A:script ", "
      (&equiv (Call $t $p_j $a_1 $a_2 $..h $a_n) (&:= $t (Fj $t $a_1 $a_2 $..h $a_n)))
      ". 这一推导依赖于这样一个事实: 没有哪个" $Q_j "会改变或访问" $cs
      "以外的任何变量; 今后我们将假定这一约束得到了遵守.")
   (P "事实上, 对于实际的证明, 我们需要一个稍强一些的规则, 它使程序员能够给出一个不变条件"
      (apply appl $I c*) ", 它定义了组成表示的各个具体变量之间的某种关系, "
      "从而对它们可能取的值的组合施加了约束. 每个操作 (初始化除外) 都可以假定" $I
      "在它刚进入时为真; 而作为回报, 每个操作都必须保证" $I "在它完成时为真.")
   (P "在smallintset的情形下, 所有操作的正确性都依赖于" $m "保持在" $A "的界限之内这一事实, 而"
      $remove "操作的正确性依赖于" (&cm (Ix $A $1) (Ix $A $2) $..h (Ix $A $m))
      "的值互不相同这一事实; 这个不变式的一个简单表达是:"
      (MBL "(I)" (: (&= (Size (Rep $m $A)) (&<= $m $100)) ".")))
   (P "常常还需要额外的一层复杂性; 一般来说, 过程体并不准备接受其参数的任意值组合, "
      "因此它的正确性依赖于在进入过程之前某个前条件" (appl $P $t $a_1 $a_2 $..h $a_n)
      "得到满足. 例如, " $insert "过程的正确性依赖于结果集合的大小不超过100这一事实, 即"
      (MB (&<= (Size (&cup $t (Single $i))) $100))
      "这个前条件 (其中" $t "被替换为" $A:script
      ") 可以在过程体的证明中假定; 但相应地, 它必须被证明在每次调用该过程之前都成立.")
   (P "值得注意的是, 这些" $p "中作为函数的任何一个都可以被允许改变这些" $c
      "的值, 条件是它保持不变式为真, 并且也保持抽象对象" $A:script "的值不变. 例如, 函数"
      (Q $has) "可以对" $A "的元素重新排序; 如果预计集合中某些成员的成员资格被检验的频率远高于其他成员, "
      "这样做可能是有利的. 这样一个具体副作用的存在对抽象程序是完全不可见的. "
      "这似乎是对" (Q "善意的副作用") "这一现象的一个令人信服的解释, 我在 " (Cites 8)
      " 中还不准备承认这种现象的存在.")
   (H2. "smallintset的证明" #:id "proof-smallintset")
   (P "证明可以分成四个部分, 对应于类声明的四个部分:")
   (H3. "初始化" #:id "initialisation")
   (P "我们必须证明的是, 在初始化之后抽象集合为空, 并且不变式" $I "为真:"
      (MB (Lines (Tri $true:bold (&:= $m $0) (&= (Smallset $k $m) $empty-set))
                 (Ind 6 (: $et (&= (Size (Rep $m $A)) (&<= $m $100))))))
      "{译注: 原文此处把" (Rep $m $A) "写作" (Rep $m $a) ", 应为笔误.} "
      "使用赋值规则, 这依赖于下面这个引理的显然的真性:"
      (MB (&et (&= (Smallset $k $0) $empty-set)
               (&= (Size $empty-set) (&<= $0 $100))))
      "{译注: 原文此处漏掉了" (: $exist $k) "后面的右括号.}")
   (H3. "has" #:id "has")
   (P "我们必须证明的是"
      (MB (Tri (&et (&= (Rep $m $A) $k) $I)
               $Q_has
               (&et (&= (Rep $m $A) $k) $I (&= $has (&in $i (Rep $m $A))))))
      "其中" $Q_has "是" $has "的过程体. 由于" $Q_has "不改变" $m "或" $A
      "的值, 右边前两个断言的真性直接由它们事先的真性得出. " $Q_has "内部的循环的不变式是:"
      (MB (&et (&<= $j $m) (&= $has (&in $i (Rep $j $A)))))
      "这可以通过证明下面的引理来验证:"
      (MB (Lines (&et (&< $j $m) (&<= $j $m) (&= $has (&in $i (Rep $j $A))))
                 (Sp $sup (Kw "if") (&= (Ix $A (&+ $j $1)) $i) (Kw "then")
                     (par0 (&= $true:bold (&in $i (Rep $m $A)))))
                 (Ind 9 (Sp (Kw "else") (: (&= $has (&in $i (Rep (&+ $j $1) $A))) ".")))))
      "由于" $j "的最终值为" $m ", 所要的结果的真性直接由不变式得出; 又由于" $j "的" (Q "初始")
      "值为零, 我们只需要下面这个显然的引理"
      (MB (&= $false:bold (&in $i (Rep $0 $A)))))
   (H3. "insert" #:id "insert")
   (P "我们必须证明的是:"
      (MB (: (Tri (&et $P (&= (Rep $m $A) $k) $I)
                  $Q_insert
                  (&et (&= (Rep $m $A) (par0 (&cup $k (Single $i)))) $I))
             ","))
      "其中" (&=df $P (&<= (Size (&cup (Rep $m $A) (Single $i))) $100)) ".")
   (P "循环的不变式是:"
      (MBL "(6)" (&et $P (&= (Rep $m $A) $k) $I (&notin $i (Rep $j $A)) (&<= $0 $j $m)))
      "这可以通过证明下面的引理来验证"
      (MB (Lines (: (&et (&= (Rep $m $A) $k) (&notin $i (Rep $j $A)) (&<= $0 $j $m) (&< $j $m)) $sup)
                 (Ind 2 (Sp (Kw "if") (&= (Ix $A (&+ $j $1)) $i) (Kw "then")
                            (&= (Rep $m $A) (par0 (&cup $k (Single $i))))))
                 (Ind 5 (Sp (Kw "else") (&et (&<= $0 (&+ $j $1) $m) (&notin $i (Rep (&+ $j $1) $A)))))))
      "(" (&et $P (&= (Rep $m $A) $k) $I) "的不变性由循环不改变" $m "或" $A
      "的值这一事实得出.) (6) 在循环之前为真, 这由" (&notin $i (Rep $0 $A)) "得出.")
   (P "现在我们必须证明, (6) 的真性, 加上循环结束时的" (&= $j $m)
      ", 足以保证所要求的最终条件. 这依赖于下面这个引理的证明"
      (MB (&sup (&et (&= $j $m) (Mtext "(6)"))
                (&et (&= (Rep (&+ $m $1) $A^) (par0 (&cup $k (Single $i))))
                     (&= (Size (Rep (&+ $m $1) $A^)) (&<= (&+ $m $1) $100)))))
      "{译注: 原文此处的" $sup "印作" $cup ", 应为笔误.} 其中"
      (&= $A^ (par0 (&cm $A (&: (&+ $m $1) $i))))
      "是把" $i "赋给" (Ix $A (&+ $m $1)) "之后" $A "的新值.")
   (H3. "remove" #:id "remove")
   (P "我们必须证明的是"
      (MB (: (Tri (&et (&= (Rep $m $A) $k) $I)
                  $Q_remove
                  (&et (&= (Rep $m $A) (par0 (&cap $k (&neg (Single $i))))) $I))
             ".")))
   (P "证明的细节很复杂. 由于它们对本文的目的没有更多的补充, 这里将其略去.")
   (H2. "形式化" #:id "formalities")
   (P "令" $T "是按" (Ref "concepts") "所示方式声明的类, 并令" (&cm $A:script $I $P_j $f_j)
      "是" (Ref "proof-method") "中解释的公式 (方便时省略自由变量列表). 再假设下面的"
      (&+ $m $1) "个定理已被证明:"
      (MBL "(7)" (Tri $true:bold $Q (&et $I (&= $A:script $d_0))))
      (MBL "(8)" (Lines (Tri (&et (&= $A:script $t) $I (Pj $t))
                             $Q_j
                             (&et $I (&= $A:script (Fj $t))))
                        (Ind 6 (Txt "对于过程体" $Q_j))))
      (MBL "(9)" (Lines (Tri (&et (&= $A:script $t) $I (Pj $t))
                             $Q_j
                             (&et $I (&= $A:script $t) (&= $p_j (Fj $t))))
                        (Ind 6 (Txt "对于函数体" $Q_j "."))))
      "在本章中我们表明, 这些定理的证明是数据表示 (在" (Ref "criterion")
      "所解释的意义上) 正确的一个充分条件.")
   (P "令" $X "是一个程序, 它以一个抽象类型的变量" $t "的声明开始, 并把它初始化为" $d_0
      ". 之后对这个变量的操作具有如下形式"
      (MB (Tab #:attr* '((columnspacing "0.8em 3em")) "left left left"
               (list (Mtext "(1)") (&:= $t (apply Fj $t a*)) (Txt "若" $Q_j "是过程"))
               (list (Mtext "(2)") (apply Fj $t a*) (Txt "若" $Q_j "是函数."))))
      "还假设在每个这样的操作之前都已经证明了" (apply Pj $t a*) "为真.")
   (P "令" $X^ "是由" $X "经过" (Ref "semantics") "所描述的替换, 以及下面的替换 (见"
      (Ref "criterion") ") 而形成的程序:"
      (MB (Tab #:attr* '((columnspacing "0.8em")) "left left left left"
               (list (Mtext "(1)") (Txt "初始化" (&:= $t $d_0)) (Mtext "替换为") $Q^)
               (list (Mtext "(2)") (&:= $t (apply Fj $t a*)) (Mtext "替换为") (apply Call $t $p_j a*))
               (list (Mtext "(3)") (apply Fj $t a*) (Mtext "替换为") (: (apply Call $t $p_j a*) "."))))
      "{译注: 原文第三项的编号写作 (4), 应为笔误.}")
   ((theorem)
    "在上述条件下, 如果" $X "和" $X^ "都终止, 那么" $X "终止时" $t "的值将是" $Rep_c
    ", 其中" $cs "是这些变量在" $X^ "终止时的值.")
   ((corollary)
    "如果已经证明" (app $R $t) "在" $X "终止时为真, 那么" (app $R $A:script) "在" $X^ "终止时为真.")
   ((proof)
    "考虑" $X "的计算过程中所执行的对" $t "的操作的序列" $S ", 并令" $S^ "为" $X^
    "中由那些替换了" $X "中对" $t "的相应操作的过程调用的执行所产生的子计算的序列. "
    "我们将证明这两个序列之间有紧密的逐元素对应, 并且"
    (P "(a) " $S^ "的每一项恰好就是替换了" $S "中相应操作的那个过程语句.")
    (P "(b) 两个" (Q "程序") "所共有的所有变量 (因而也包括实际参数) 的值在每次操作之后都相同.")
    (P "(c) 不变式" $I "在" $S^ "的相继两项之间为真.")
    (P "(d) 如果这些操作是函数调用, 那么它们在两个序列中的结果相同.")
    (P "(e) 而如果它们是过程调用 (或初始化), 那么" $S "中操作刚结束时" $t "的值由" $A:script
       "作用于" $S^ "中相应操作之后" $cs "的值给出.")
    (P "正是这最后一个事实, 应用于两个序列的最后一项, 确立了定理的真性.")
    (P "证明对项在" $S "中的位置进行归纳.")
    (P "(1) " (Em "基础") ". 考虑" $S "的第一项" (&:= $t $d_0) ". 由于" $X "和" $X^
       "在这一点之前是相同的, " $S^ "的第一项必定是替换了它的过程" $Q "的子计算, 这证明了 (a). 由 (7), 在"
       $S^ "中" $Q "之后" $I "为真, 并且" (&= $A:script $d_0) ", 这证明了 (c) 和 (e). (d) 与此无关. "
       $Q "不允许改变任何非局部变量, 这证明了 (b).")
    (P "(2) " (Em "归纳步骤") ". 我们可以假定条件 (a) 到 (e) 在" $S "和" $S^ "的第" (&- $n $1)
       "项之后立即成立, 而我们要证明它们在第" $n "项之后也成立. "
       "由于所有其他变量的值 (以及结果, 如果是函数的话) 在两个序列中的前一个操作之后都相同, "
       "计算随后的进程也必定相同, 直到" $X^ "与" $X "不同的下一个点为止. 这确立了 (a) 和 (b). 由于对"
       (&cm (Dot $t $c_1) (Dot $t $c_2) $..h (Dot $t $c_n)) "的值的仅有的允许改变都发生在" $S^
       "的子计算中, 并且" $I "不包含其他变量, 前一个子计算之后" $I "的真性证明了它在下一个子计算之前为真. "
       "由于" $S "包含了对" $t "的" (Em "所有") "操作, " $t "在第" $n "个操作之前的值与它在第"
       (&- $n $1) "个操作之后的值相同, 并且它仍然等于" $A:script ". 已知在" $S "中每次调用" $f_j
       "之前相应的" (Pj $t) "已被证明为真. 于是我们确立了在" $S^ "中的操作之前"
       (&et (&= $A:script $t) $I (Pj $t)) "为真. 由 (8) 或 (9), (c), (d), (e) 的真性立即得出. "
       "(b) 由下面的事实得出: " $S "中的赋值除" $t "之外不改变任何其他变量的值; 类似地, " $Q_j
       "不允许改变" (&cm (Dot $t $c_1) (Dot $t $c_2) $..h (Dot $t $c_n)) "以外的任何变量的值."))
   (P "这个证明是对一个相当显然的定理的非形式论证. 它的主要意义在于表明了对类声明施加某些限制性条件的必要性. "
      "幸运的是, 这些限制被表述为作用域规则, 可以在编译时被严格地检查.")
   (H2. "扩展" #:id "extensions")
   (P "前面几章的阐述只处理了Simula 67类概念的最简单情形; 尽管如此, 它似乎足以涵盖范围广泛的实际数据表示. "
      "在本章中, 我们大致按照复杂程度的顺序考虑进一步扩展的可能性.")
   (H3. "类参数" #:id "class-parameters")
   (P "允许类带有形式参数常常是有用的, 每当类在声明中被使用时, 这些形式参数可以被不同的实际参数替换. "
      "这些参数可能影响表示的方法, 或者初始值是什么, 或者两者兼而有之. 在smallintset的情形下, "
      "如果集合的最大大小是一个参数, 而不是固定为100, 这个定义的有用性就可以得到增强.")
   (H3. "动态对象生成" #:id "dynamic-object-generation")
   (P "在Simula 67中, 类" $C "的变量" $c "的值可以通过一个赋值来重新初始化:"
      (MB (: (&:= $c (Sp (Kw "new") $C (Syn "实际参数部分"))) $semi))
      "这对证明没有带来额外的困难.")
   (H3. "远程标识" #:id "remote-identification")
   (P "在许多情形下, 类的一个局部具体变量在抽象空间中有一个有意义的解释. 例如, smallintset的变量"
      $m "总是代表集合的大小. 如果主程序需要检验集合的大小, 那么可以通过编写一个函数来使它可以被访问"
      (MB (Sp (Kw "integer") (Kw "procedure") (: $size $semi) (: (&:= $size $m) $semi)))
      "但通过复合标识符使这个变量可以被更直接地访问会更简单, 更方便, 也许可以这样声明它"
      (MB (Sp (Kw "public") (Kw "integer") (: $m $semi)))
      "证明技术将规定"
      (MB (&= $m (Size (Rep $m $A))))
      "是该类的不变式的一部分.")
   (H3. "类串联" #:id "class-concatenation")
   (P "用数组表示集合的基本机制可以应用于成员的类型或类不只是整数的集合. 因此, 有一种方法来定义一个类"
      (Q "smallset") "会很有用, 它随后可以用来构造其他的类, 比如" (Q "smallrealset") "或"
      (Q "smallcarset") ", 其中" (Q "car") "是另一个类. 在SIMULA 67中, "
      "这一效果可以通过类/子类机制和virtual机制来实现.")
   (H3. "递归类声明" #:id "recursive-class-declaration")
   (P "在Simula 67中, 一个类的参数, 或者该类的一个局部过程的参数, 甚至该类的局部变量, "
      "都可以被声明为属于这同一个类. 这使得构造列表和树, 以及通过递归的过程激活来处理它们成为可能. "
      "在证明这样一个类的正确性时, 在过程体的证明中需要假定所有" (Q "递归")
      "操作的正确性. 在递归类的实现中, 需要用一个空指针 (" (B "none") ") 或其值的" (Em "地址")
      "来表示变量, 而不是在它们所局部于的块的块工作空间中直接包含存放其值的空间. "
      "这样做的原因是, 递归定义的类型的值所占的空间量不能在编译时确定.")
   (P "值得注意的是, 上面推荐的证明技术只有在数据结构是" (Q "良基") "的时候才有效, "
      "意思是它是一棵纯粹的树, 没有环, 也没有分支的汇合. "
      "本文所建议的限制使得类的局部变量只能被局部于该类的那同一次激活的过程的过程体更新; "
      "而且我相信, 只要赋值是通过复制完整的值, 而不只是地址来实现的, 这就会有效地阻止构造不是良基的结构.")
   (H2 "致谢")
   (P "我深深感谢Doug Ross以及所有被引用的著作的作者. 的确, "
      "本文的材料只不过代表了我对他们的原创工作的迟来的理解和形式化.")
   (H2 "参考文献")
   (Bib
    (list "Wirth, N.: The development of programs by stepwise refinement Comm. ACM. 14, 221-227 (1971).")
    (list "Dijkstra, E. W.: Notes on structured programming. In Structured Programming. Academic Press (1972).")
    (list "Hoare, C. A. R.: Notes on data structuring. " (I "Ibid") ".")
    (list "Dahl, O.-J.: Hierachical program structures. " (I "Ibid") ".")
    (list "Milner, R.: An algebraic definition of simulation between programs. CS 205 Stanford University, "
          "February 1971.")
    (list "Dijkstra, E. W.: A constructive approach to the problem of program correctness. BIT. 8, 174-186 (1968).")
    (list "Dahl, O.-J., Myhrhaug, B., Nygaard, K.: The SIMULA 67 common base language. "
          "Norwegian Computing Center, Oslo, Publication No. S-22, 1970.")
    (list "Hoare, C. A. R.: An axiomatic approach to computer programming. Comm. ACM. 12, 576-580, 583 (1969)."))
   ))
