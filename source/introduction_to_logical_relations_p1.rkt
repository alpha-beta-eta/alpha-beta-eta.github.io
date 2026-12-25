#lang racket
(provide introduction_to_logical_relations_p1)
(require SMathML "introduction_to_logical_relations_defs.rkt")
;local notation
(define $tau1->tau2 (&-> $tau_1 $tau_2))
(define $tau2->tau (&-> $tau_2 $tau))
(define (Lam1 e) (Lam $x $tau_1 e))
(define $ge (app $gamma $e))
(define $Lgamma (Lam1 $ge))
(define $gxv^ (ext $gamma $x $v^))
(define $gxv (ext $gamma $x $v))
(define $ge1 (app $gamma $e_1))
(define $ge2 (app $gamma $e_2))
(define $Gx:tau1 (Ext Γ $x $tau_1))
(define (Models g G) (Mo:Vd g G))
(define $g:G (Models $gamma Γ))
(define $e->*e^ (&->* $e $e^))
(define $SNbool (_ $SN $bool))
(define $gamma^^ (ppr $gamma))
(define $y->v^ (&\|-> $y $v^))
(define $x->v (&\|-> $x $v))
(define $Vtv (VV $tau))
(define $Etv (EE $tau))
(define introduction_to_logical_relations_p1
  (list
   (H2. "引论" #:id "introduction")
   (P "逻辑关系这一术语源自Gordon Plotkin于1973年撰写的备忘录"
      (Em "Lambda-definability and logical relations")
      ". 然而, 这一证明方法的精神可以追溯到William W. Tait, "
      "他在1967年使用该方法证明了System T的强规范化性质.")
   (P "名称是一件有趣的事情. 当我说" (Q "椅子")
      "时, 你脑海中会立刻浮现出一把椅子的画面. 如果我说"
      (Q "桌子") ", 你就会想象一张桌子. "
      "你之所以会这样做, 是因为我们用"
      (Q "椅子") "来指代椅子, 用" (Q "桌子")
      "来指代桌子, 但我们完全可以用" (Q "长颈鹿")
      "来表示椅子, 用" (Q "佛陀")
      "来表示桌子. 当我们遇到一个由已知词汇组合而成的新词时, "
      "很自然地会尝试通过组合各组成部分的含义来推断其意思. "
      "假设我们第一次遇到" (Q "桌布 (tablecloth)")
      "这个词, 如果我们知道" (Q "桌子 (table)") "和"
      (Q "布 (cloth)") "分别指代什么, "
      "就可以猜到它是一块铺在桌子上的布. "
      "然而, 这种方法并不总是奏效. 例如, "
      (Q "摩天大楼 (skyscraper)")
      "并不是一个用来刮擦天空的刮刀 (scraper). "
      "逻辑关系也是如此, 试图从名称的各个组成部分中寻找含义可能是一种徒劳. "
      "逻辑关系确实是关系, 所以名称中的这一部分是合理的. "
      "它们的定义方式也与逻辑有些许相似之处, "
      "但仅仅从名称的各个部分来理解逻辑关系并不能帮助你真正理解它们. "
      "一个更贴切的名称或许是"
      (Q "类型索引归纳关系 (Type Indexed Inductive Relations)")
      ". 不过, " (Q "逻辑关系") "已经是一个广为接受的名称, "
      "而且更容易说出口, 所以我们将沿用它 "
      "(毕竟没有人会接受用" (Q "长颈鹿") "来指代椅子).")
   (P "本文的大部分内容基于Amal Ahmed在2015年俄勒冈编程语言暑期学校上的系列讲座. "
      "讲座的视频可以在"
      (Href "https://www.cs.uoregon.edu/research/summerschool/summer15/curriculum.html"
            "https://www.cs.uoregon.edu/research/summerschool/summer15/curriculum.html")
      "找到.")
   (H3. (: "简单类型" $lambda "演算") #:id "stlc")
   (P "我们用来呈现逻辑谓词和逻辑关系的语言是简单类型" $lambda "演算 (STLC). "
      "在第一节中, 它将以其基本形式使用, "
      "之后当我们研究新的构造和特性时, 它将作为基础语言使用. "
      "在后文中, 我们将默认省略说明所扩展的基础语言是STLC. "
      "STLC的定义见" (Ref "fig-stlc") ".")
   ((Figure* #:id "fig-stlc")
    (MB (Tab #:attr* '((rowspacing "0.6em"))
             "right center left left"
             (list $tau $::= (Alt $bool (&-> $tau $tau)) (Side "类型"))
             (list $e $::= (Alt $x $true:tt $false:tt (IfE $e $e $e) (Lam $x $tau $e) (Ap $e $e))
                   (Side "项"))
             (list $v $::= (Alt $true:tt $false:tt (Lam $x $tau $e)) (Side "值"))
             (list $E $::= (Alt $hole0 (IfE $E $e $e) (Ap $E $e) (Ap $v $E)) (Side "求值上下文"))
             (list Γ $::= (Alt $emp (Ext Γ $x $tau)) (Side "定型上下文"))))
    (P "求值:")
    (Rules
     (split16
      (Rl #f (&-> (IfE $true:tt $e_1 $e_2) $e_1))
      (Rl #f (&-> (IfE $false:tt $e_1 $e_2) $e_2)))
     (split16
      (Rl #f (&-> (Ap (@ (Lam $x $tau $e)) $v) (Sb1 $e $v $x)))
      (Rl #f (&-> $e $e^) (&-> (Fill $E $e) (Fill $E $e^)))))
    (P "定型规则:")
    (Rules
     (split16
      (Rl (RLabel "T-False") (Vd Γ (&: $false:tt $bool)))
      (Rl (RLabel "T-True") (Vd Γ (&: $true:tt $bool)))
      (Rl (RLabel "T-Var") (&= (app Γ $x) $tau) (Vd Γ (&: $x $tau))))
     (split16
      (Rl (RLabel "T-Abs") (Vd $Gx:tau1 (&: $e $tau_2)) (Vd Γ (&: (Lam1 $e) $tau1->tau2)))
      (Rl (RLabel "T-App")
          (Vd Γ (&: $e_1 $tau2->tau)) (Vd Γ (&: $e_2 $tau_2))
          (Vd Γ (&: (Ap $e_1 $e_2) $tau))))
     (Rl (RLabel "T-If")
         (Vd Γ (&: $e $bool)) (Vd Γ (&: $e_1 $tau)) (Vd Γ (&: $e_2 $tau))
         (Vd Γ (&: (IfE $e $e_1 $e_2) $tau))))
    (P "简单类型" $lambda "演算. 对于定型上下文, 我们假定其中的绑定者 (" $x
       ") 互不相同. 也就是说, 如果" (&in $x (Dom Γ)) ", 那么" (Ext Γ $x $tau)
       "不是一个合法的上下文."))
   (P "对于不熟悉推理规则的读者: 一条规则"
      (MB (Rl #f $A $B (&conj $A $B)))
      "读作如果" $A "和" $B
      "的确如此, 那么我们就可以得出" (&conj $A $B)
      ". 这意味着应用的定型规则"
      (MB (Rl (RLabel "T-App")
              (Vd Γ (&: $e_1 $tau2->tau))
              (Vd Γ (&: $e_2 $tau_2))
              (Vd Γ (&: (Ap $e_1 $e_2) $tau))))
      "是说当" $e_2 "在定型上下文" Γ
      "下有着类型" $tau_2 "而" $e_1 "在" Γ
      "下有着类型" $tau2->tau
      "时应用" (Ap $e_1 $e_2)
      "有着类型" $tau ".")
   (H3. "逻辑关系" #:id "logical-relations")
   (P "逻辑关系是一种证明方法, 可以用来证明"
      "以特定编程语言写成的程序的性质. "
      "编程语言性质的证明通常以"
      "定型或者求值判断上的归纳进行. "
      "逻辑关系添加了非直接的层次, "
      "通过构造具有我们所感兴趣的性质的程序的集合. "
      "{译注: 这是幺元关系, 或者说谓词.} "
      "接下来我们将会更仔细地检视这一点. "
      "作为动机, 以下是可由逻辑关系证明的诸多性质:"
      (Ul (Li "终止性 (强规范化)")
          (Li "类型安全性")
          (Li "程序等价"
              (Ul (Li "程序正确性")
                  (Li "表示独立性")
                  (Li "参数性和免费定理, 例如"
                      (MB (&: $f (Fa $alpha (&-> $alpha $alpha))))
                      "该程序无法检视" $alpha
                      ", 因为其不知道它将会是哪个类型, 于是"
                      $f "必然是恒等函数."
                      (MB (Fa $alpha (&-> $Int $alpha)))
                      "具有这个类型的函数不可能存在 (这个函数需要返回某个类型为" $alpha
                      "的东西, 但它手头只有类型为" $Int
                      "的东西可用, 所以它不可能返回一个具有恰当类型的值).")
                  (Li "安全类型语言 (用于信息流控制 (IFC))"
                      (Br)
                      "例子: 下面代码片段中的所有类型都标注了其安全级别. 一个类型可以标注为"
                      $L "即" (Em "低") ", 或者" $H "即" (Em "高")
                      ". 我们不希望有任何信息从带有高标签的变量流向带有低标签的变量. "
                      "下面是一个不安全的程序的例子, 因为它有一个从" (Em "低") "到" (Em "高")
                      "的" (Em "显式信息流") ":"
                      (CodeB "x : int" (Sup "L") "
y : int" (Sup "H") "
x = y    //This assignment is insecure.")
                      "信息也可能通过" (Em "侧信道")
                      "泄露. 侧信道的种类很多, 它们因语言而异, 取决于语言的特性. "
                      "最简单的侧信道之一或许是下面这样的: 假设我们有两个变量"
                      $x "和" $y ". 它们都是整数类型, 但前者标注为低, 后者标注为高. "
                      "现在假设" $x "的值依赖于" $y "的值, 例如当" (&> $y $0) "时" (&= $x $0)
                      ", 否则" (&= $x $1) ". 在这个例子中, 我们也许无法从" $x "得知" $y
                      "的确切值, 但我们会得知" $y "是否为正. 我们刚刚勾勒的侧信道如下:"
                      (CodeB "x : int" (Sup "L") "
y : int" (Sup "H") "
if y > 0 then x = 0 else x = 1")
                      "一般而言, 我们想要的性质是无干扰性:"
                      (MB (Tab "left"
                               (list (: (appl $P $v_L (_ $v (: $1 $H)))
                                        (_ $approx $L)
                                        (appl $P $v_L (_ $v (: $2 $H)))))
                               (list (: $quad $quad (Txt "对于" (Vd $ (&: $P (&-> (&c* $int^L $int^H) $int^L))))))))
                      "也就是说, 对于产生" (Em "低") "结果的程序, 我们希望得到"
                      (Q (Em "低") "等价") "的结果. " (Em "低") "等价的意思是: 如果我们用同一个"
                      (Em "低") "值但两个不同的" (Em "高") "值执行" $P "两次, 那么这两次执行的"
                      (Em "低") "结果应当相等. 换言之, 执行不可能依赖于" (Em "高")
                      "值, 这意味着没有信息泄露到" (Em "低") "结果中.")))))
   (H3. "逻辑关系的分类" #:id "categories")
   (P "我们可以把逻辑关系分为两类: 逻辑谓词和逻辑关系. "
      "逻辑谓词是一元的, 通常用于证明程序的性质. "
      "逻辑关系是二元的, 通常用于证明等价性:"
      (CTable
       #:attr* '((style "margin: auto; border-collapse: collapse"))
       (Tr (Td #:attr* '((style "border-bottom: 1px solid; border-right: 1px solid; padding-right: 1em")) "逻辑谓词")
           (Td #:attr* '((style "border-bottom: 1px solid; padding-left: 0.5em")) "逻辑关系"))
       (Tr (Td #:attr* '((style "border-right: 1px solid")) "(一元)") (Td "(二元)"))
       (Tr (Td #:attr* '((style "border-right: 1px solid")) (app (_ $P $tau) $e))
           (Td (appl (_ $R $tau) $e_1 $e_2)))
       (Tr (Td #:attr* '((style "border-right: 1px solid")) "- 某一性质") (Td "- 程序等价"))
       (Tr (Td #:attr* '((style "border-right: 1px solid")) "- 强规范化") (Td))
       (Tr (Td #:attr* '((style "border-right: 1px solid")) "- 类型安全性") (Td))))
   (P "一般来说, 我们希望逻辑谓词和逻辑关系具有某些性质. "
      "我们针对逻辑谓词来描述这些性质, 因为它们很容易推广到逻辑关系. "
      "一般来说, 对于一个包含表达式" $e "的逻辑谓词, "
      "我们希望以下几点成立"
      " {原注: 注意: 这些是经验法则. 例如, 这一规则的一个例外是类型安全性的证明, "
      "其中良类型的条件被削弱为只要求" $e "是封闭的.}:"
      (Ol (Li "表达式是封闭且良类型的, 即" (Vd0 (&: $e $tau)) ".")
          (Li "表达式具有我们感兴趣的性质.")
          (Li "我们感兴趣的性质被消去形式所保持.")))
   (H2. (: "简单类型" $lambda "演算的规范化") #:id "normalization")
   (H3. "STLC的强规范化" #:id "sn")
   (P "在本章中, 我们证明简单类型" $lambda "演算的强规范化, "
      "也就是说每一个项都是强规范化的. 一个项的规范化是指将其归约到规范形式 "
      "(即无法再进一步归约的形式) 的过程. "
      "如果一个项是强规范化的, 那么它总是会归约到其规范形式. "
      "在我们的情形中, 语言的规范形式就是语言的值.")
   (H4 "证明STLC强规范化的初次尝试")
   (P "我们首先尝试对STLC的强规范化性质给出一个句法证明, 以展示它是如何失败的. "
      "不过, 我们首先需要陈述强规范化是什么意思.")
   ((Definition* #:id "def-dn")
    "对于表达式" $e "和值" $v ":"
    (MB (Tab "right center left"
             (list (Dn $e $v) $=def (&->* $e $v))
             (list (Dn $e) $=def (Ex $v (Dn $e $v))))))
   ((Theorem* #:id "thm-sn")
    (B "[强规范化]") " 若" (Vd0 (&: $e $tau)) ", 则" (Dn $e) ".")
   ((proof)
    (Span #:attr* '((style "color: red")) "¡ 这个证明会卡住, 并不完整. !")
    (Br)
    "对定型推导的结构进行归纳."
    (Br)
    (Case (Vd0 (&: $true:tt $bool)) ", 这个项已经终止了.")
    (Br)
    (Case (Vd0 (&: $false:tt $bool)) ", 同" $true:tt "的情形.")
    (Br)
    (Case (Vd0 (&: (IfE $e $e_1 $e_2) $tau))
          ", 简单, 但需要用到" $bool "的典范形式"
          " {原注: 关于典范形式的更多内容, 见Pierce的Types and Programming Languages [Pierce, 2002].}.")
    (Br)
    (Case (Vd0 (&: (Lam1 $e) $tau1->tau2)) ", 它已经是一个值了, 已经终止.")
    (Br)
    (Case (Rl (RLabel "T-App")
              (Vd Γ (&: $e_1 $tau2->tau)) (Vd Γ (&: $e_2 $tau_2))
              (Vd Γ (&: (Ap $e_1 $e_2) $tau)))
          ", 由归纳假设, 我们得到" (Dn $e_1 $v_1) "和" (Dn $e_2 $v_2)
          ". 由" $e_1 "的类型, 我们得出" (Dn $e_1 (Lam $x $tau_2 $e^))
          ". 我们需要证明的是" (Dn (Ap $e_1 $e_2))
          ". 由求值规则, 我们知道" (Ap $e_1 $e_2) "会经历如下的步骤:"
          (MB (Tab "right left"
                   (list (Ap $e_1 $e_2) (: $->* (Ap (@ (Lam $x $tau_2 $e^)) $e_2)))
                   (list $ (: $->* (Ap (@ (Lam $x $tau_2 $e^)) $v_2)))
                   (list $ (: $-> (Sb1 $e^ $v_2 $x)))))
          "这里我们遇到了一个问题, 因为我们对" $e^ "一无所知. 如前所述, 我们从归纳假设知道"
          $e_1 "求值到一个" $lambda "抽象, 这使得" $e_1
          "是强规范化的. 然而, 这并没有告诉我们" $lambda
          "抽象的体是如何求值的. 我们的归纳假设根本不够强"
          " {原注: :(}."))
   (P "直接风格的证明在这里行不通, 而且我们也不清楚该怎么做才能让它行得通.")
   (H4 "用逻辑谓词证明强规范化")
   (P "既然直接证明失败了, 我们就尝试使用逻辑谓词. 首先, 我们定义谓词" (SNt $tau $e) ":"
      (MB (Tab "right center left"
               (list (SNt $bool $e) $<=> (&conj (Vd0 (&: $e $bool)) (Dn $e)))
               (list (SNt $tau1->tau2 $e) $<=>
                     (&conj (Vd0 (&: $e $tau1->tau2)) (Dn $e)
                            (@ (Fa $e^ (&==> (SNt $tau_1 $e^) (SNt $tau_2 (Ap $e $e^)))))))))
      "现在回忆" (Ref "categories") "中一个逻辑谓词应当满足的三个条件. 容易验证"
      (SNt $tau $e) "只接受封闭且良类型的项. 此外, 这个谓词还要求项具有我们想要证明的性质, 即"
      (Dn $e) ". 最后, 它应当满足" (Q (Em "我们感兴趣的性质被消去形式所保持"))
      ". 在STLC中, " $lambda "抽象被应用所消去, "
      "这意味着当参数是强规范化的时候, 应用应当保持强规范化.")
   (P "这个逻辑谓词是在" $tau "的结构上定义的, 而" $tau "以" $bool
      "为基本类型, 所以这个定义是良基的"
      " {原注: 由于这一点太过显然, 这可能看起来是在小题大做, 但对于我们后面看到的一些逻辑关系而言, "
      "情况并非如此, 所以我们不妨从现在开始就养成检查这一点的习惯.}. "
      "我们现在准备好用" (SNt $tau $e) "来证明强规范化了. 为此, 我们有以下引理:")
   ((Lemma* #:id "lem-sn-1")
    "若" (Vd0 (&: $e $tau)) ", 则" (SNt $tau $e) ".")
   ((Lemma* #:id "lem-sn-2")
    "若" (SNt $tau $e) ", 则" (Dn $e) ".")
   (P "这两个引理在使用逻辑谓词 (或关系) 的证明中很常见. "
      "我们首先证明所有良类型的项都在谓词之中, "
      "然后证明谓词中的所有项都具有我们想要证明的性质 (在这里是强规范化).")
   (P (Ref "lem-sn-2") "的证明对" $tau "进行归纳. 这个证明是直接的, "
      "因为强规范化已经被烘焙进了谓词之中. 一般来说这都是一个直接的证明, "
      "因为我们的经验法则引导我们把感兴趣的性质烘焙进谓词之中.")
   (P "为了证明" (Ref "lem-sn-1") ", 我们可以尝试对" (Vd0 (&: $e $tau))
      "进行归纳, 但我们将无法证明" (RN "T-Abs") "的情形. 相反, 我们证明"
      (Ref "lem-sn-1") "的一个推广:")
   ((Theorem* #:id "thm-sn-gen")
    (B "[" (Ref "lem-sn-1") "的推广]") " 若" (Vd Γ (&: $e $tau)) "且" $g:G
    ", 则" (SNt $tau $ge) ".")
   (P "这个定理使用一个代换" $gamma "来封闭表达式" $e ". 为了让" $gamma "封闭" $e
      ", 它必须把" $e "所有可能的变量都映射到强规范化的项. "
      "当我们证明这个引理时, 我们得到的归纳假设比我们试图证明"
      (Ref "lem-sn-1") "时得到的更强. 在" (Ref "lem-sn-1")
      "中, 归纳假设只能用于一个封闭的项; 但在这个引理中, "
      "只要我们有一个封闭它的代换, 就可以使用一个开放的项.")
   (P "更具体地说, 一个代换" (&= $gamma (en0 (&\|-> $x_1 $v_1) $..h (&\|-> $x_n $v_n)))
      "按如下方式起作用:")
   ((Definition* #:id "def-subst")
    (MB (Tab "right center left"
             (list (app $empty $e) $= $e)
             (list (app $gxv $e) $= (app $gamma (Sb1 $e $v $x))))))
   (P "{原注: 我们不形式化地定义代换 (" (Sb1 $e $v $x)
      "). 形式化的定义参见Pierce [2002].} "
      "而" $g:G "读作" (Q "代换" $gamma "满足类型环境" Γ) ", 它定义如下:"
      (MB (Iff $g:G
               (&conj (&= (Dom $gamma) (Dom Γ))
                      (Fa (&in $x (Dom Γ)) (SNt (app Γ $x) (app $gamma $x)))))))
   (P "为了证明" (Ref "thm-sn-gen")
      " {译注: 原文此处写作Theoremq, 应为笔误.} "
      "我们还需要两个引理.")
   ((Lemma* #:id "lem-sn-subst")
    (B "[代换引理]") " 若" (Vd Γ (&: $e $tau)) "且" $g:G ", 则" (Vd0 (&: $ge $tau)) ".")
   ((proof) "留作练习.")
   ((Lemma* #:id "lem-sn-pres")
    (B "[SN被向前/向后归约所保持]") " 假设" (Vd0 (&: $e $tau)) "且" (&-> $e $e^) ":"
    (Ol (Li "若" (SNt $tau $e^) ", 则" (SNt $tau $e) ";")
        (Li "若" (SNt $tau $e) ", 则" (SNt $tau $e^) ".")))
   ((proof) "留作练习.")
   ((proof)
    (B "(" (Ref "lem-sn-1") "的推广)") " 对" (Vd Γ (&: $e $tau)) "进行归纳."
    (Br)
    (Case (RN "T-True") ",")
    (Br)
    "假设:"
    (Ul (Li (Vd Γ (&: $true:tt $bool)))
        (Li $g:G))
    "我们需要证明:"
    (MB (SNt $bool (app $gamma $true:tt)))
    "这里没有变量, 所以代换什么也不做, 我们只需要证明" (SNt $bool $true:tt)
    ", 而这是成立的, 因为" (Dn $true:tt $true:tt) "."
    (Br)
    (Case (RN "T-False") ", 类似于" $true:tt "的情形.")
    (Br)
    (Case (RN "T-Var") ",")
    (Br)
    "假设:"
    (Ul (Li (Vd Γ (&: $x $tau)))
        (Li $g:G))
    "我们需要证明:"
    (MB (SNt $tau (app $gamma $x)))
    "这一情形由" $g:G "的定义得出. 我们知道" $x "是良类型的, 所以它在" Γ
    "的定义域中. 由" $g:G "的定义, 我们得到" (SNt (app Γ $x) (app $gamma $x))
    ". 由" $x "的良类型性, 我们有" (&= (app Γ $x) $tau) ", 这就给出了我们需要证明的东西."
    (Br)
    (Case (RN "T-If") ", 留作练习.")
    (Br)
    (Case (RN "T-App") ",")
    (Br)
    "假设:"
    (Ul (Li (Vd Γ (&: (Ap $e_1 $e_2) $tau)))
        (Li $g:G))
    "我们需要证明:"
    (MB (SNt $tau (app $gamma (Ap $e_1 $e_2))))
    "这相当于" (SNt $tau (Ap $ge1 $ge2)) ". 由归纳假设我们有"
    (MBL "(1)" (SNt $tau2->tau $ge1))
    (MBL "(2)" (SNt $tau_2 $ge2))
    "由 (1) 的第3个性质, 即" (Fa $e^ (&==> (SNt $tau_2 $e^) (SNt $tau (Ap $ge1 $e^))))
    ", 用 (2) 实例化, 我们得到" (SNt $tau (Ap $ge1 $ge2)) ", 这正是我们需要的结果."
    (P "注意这正是我们尝试直接证明时卡住的那个情形. 有了逻辑谓词, 它就很容易证明了, "
       "因为我们在遵循经验法则" (Q (Em "我们感兴趣的性质被消去形式所保持"))
       "的时候, 确保了把关于" (Ap $e_1 $e_2) "的信息烘焙进" (_ $SN $tau2->tau) "之中.")
    (Case (RN "T-Abs") ",")
    (Br)
    "假设:"
    (Ul (Li (Vd Γ (&: (Lam1 $e) $tau1->tau2)))
        (Li $g:G))
    "我们需要证明:"
    (MB (SNt $tau1->tau2 (app $gamma (Lam1 $e))))
    "这相当于" (SNt $tau1->tau2 $Lgamma) ". 在这一情形下, 我们的归纳假设是:"
    (MB (&==> (&conj (Vd $Gx:tau1 (&: $e $tau_2)) (Models $gamma^ $Gx:tau1))
              (SNt $tau_2 (app $gamma^ $e))))
    "只需证明以下三件事:"
    (Ol (Li (Vd0 (&: $Lgamma $tau1->tau2)))
        (Li (Dn $Lgamma))
        (Li (Fa $e^ (&==> (SNt $tau_1 $e^) (SNt $tau_2 (Ap (@ $Lgamma) $e^))))))
    "如果我们使用代换引理 (" (Ref "lem-sn-subst") ") 并把" $gamma "推入" $lambda
    "抽象之下, 那么我们就得到了1. " $lambda "抽象是一个值, 所以由定义, 2成立."
    (P "只剩下要证明3了. 为此, 我们想要以某种方式应用归纳假设, 而这需要一个"
       $gamma^ "使得" (Models $gamma^ $Gx:tau1) ". 我们已经有了" $gamma "和" $g:G
       ", 所以我们的" $gamma^ "大概应当具有" (&= $gamma^ (ext $gamma $x $v_?))
       "的形式, 其中" $v_? "是某个类型为" $tau_1
       "的值. 让我们继续往下走, 看看是否会出现" $v_? "的合适候选.")
    (P "令" $e^ "给定, 并假设" (SNt $tau_1 $e^) ". 我们需要证明"
       (SNt $tau_2 (Ap (@ $Lgamma) $e^)) ". 由" (SNt $tau_1 $e^) "可知, 对于某个" $v^
       "有" (Dn $e^ $v^) ". " $v^ "是" $v_? "的一个好的候选, 所以令" (&= $v_? $v^)
       ". 由保持引理 (" (Ref "lem-sn-pres") ") 的向前部分, 我们还可以得出" (SNt $tau_1 $v^)
       ". 我们用这一点得出" (Models $gxv^ $Gx:tau1) ", 再将它与假设"
       (Vd $Gx:tau1 (&: $e $tau_2)) "一起用于实例化归纳假设, 得到"
       (SNt $tau_2 (app $gxv^ $e)) ".")
    (P "现在考虑如下的求值:"
       (MB (Tab "right left"
                (list (Ap (@ $Lgamma) $e^) (: $->* (Ap (@ $Lgamma) $v^)))
                (list $ (: $-> (&equiv (Sb1 $ge $v^ $x) (app $gxv^ $e))))))
       "我们已经得出了" (&->* $e^ $v^) ", 这对应于第一串步骤. 然后我们可以做一次"
       $beta "归约来走下一步, 最后我们得到了某个与" (app $gxv^ $e)
       "等价的东西. 也就是说, 我们有求值"
       (MB (&->* (Ap (@ $Lgamma) $e^) (app $gxv^ $e)))
       "由" (SNt $tau_1 $e^) ", 我们有" (Vd0 (&: $e^ $tau_1)) ", 而我们已经论证过"
       (Vd0 (&: $Lgamma $tau1->tau2)) ", 所以由应用的定型规则, 我们得到"
       (Vd0 (&: (Ap (@ $Lgamma) $e^) $tau_2))
       ". 我们可以把这一点与上面的求值以及保持引理 (" (Ref "lem-sn-pres")
       ") 的向前部分一起使用, 来论证直到" (app $gxv^ $e)
       "为止的步骤中的每一个中间表达式都是封闭且良类型的.")
    (P "如果我们把" (SNt $tau_2 (app $gxv^ $e)) "与"
       (&->* (Ap (@ $Lgamma) $e^) (app $gxv^ $e))
       "以及求值中每个中间步骤都封闭且良类型这一事实一起使用, "
       "那么我们就可以使用SN保持引理的向后归约部分得到"
       (SNt $tau_2 (Ap (@ $Lgamma) $e^)) ", 这就是我们想要的结果."))
   (H3. "练习" #:id "ex-sn")
   (Ol (Li "证明SN被向前/向后归约所保持 (" (Ref "lem-sn-pres") ").")
       (Li "证明代换引理 (" (Ref "lem-sn-subst") ").")
       (Li "自己把" (Ref "thm-sn-gen") "的证明中的各个情形走一遍.")
       (Li "证明" (Ref "thm-sn-gen") "的" (RN "T-If") "情形.")
       (Li "用序对扩展这个语言, 并调整证明."
           (P "具体来说, 对于序对的情形, 你如何应用经验法则? "
              "对于第三条 (消去形式的保持), 你是否需要添加什么东西, "
              "还是说就像布尔值的情形那样, 什么也不用做就能行得通?")))
   (H2. "STLC的类型安全性" #:id "type-safety")
   (P "在本章中, 我们使用一个逻辑谓词来证明简单类型" $lambda "演算的类型安全性.")
   (P "首先我们需要考虑什么是类型安全性. 关于类型安全性的经典箴言是: "
      (Q "良类型的程序不会出错.") " " (Em "出错")
      "实际上是什么意思, 取决于语言和类型系统, 但在我们的情形中, 一个程序在卡住的时候就出错了"
      " {原注: 在基于语言的安全性和信息流控制的情形中, " (Em "出错")
      "的概念会是存在不希望出现的信息流.} "
      "(一个表达式如果是不可归约的但不是值, 那么它就卡住了).")
   (H3. "类型安全性" -- "经典处理" #:id "type-safety-classical")
   (P "简单类型" $lambda "演算的类型安全性陈述如下:")
   ((Theorem* #:id "thm-ts")
    (B "[STLC的类型安全性]") " 若" (Vd0 (&: $e $tau)) "且" $e->*e^ ", 则" (ValP $e^)
    "或" (Ex $e^^ (&-> $e^ $e^^)) ".")
   (P "传统上, 类型安全性的证明使用两个引理: 进展和保持.")
   ((Lemma* #:id "lem-progress")
    (B "[进展]") " 若" (Vd0 (&: $e $tau)) ", 则" (ValP $e) "或" (Ex $e^ (&-> $e $e^)) ".")
   (P "进展通常通过对定型推导进行归纳来证明.")
   ((Lemma* #:id "lem-preservation")
    (B "[保持]") " 若" (Vd0 (&: $e $tau)) "且" (&-> $e $e^) ", 则" (Vd0 (&: $e^ $tau)) ".")
   (P "保持通常通过对求值进行归纳来证明. 保持也被称为主体归约. "
      "进展和保持谈论的是一步, 所以为了证明类型安全性, 我们必须对求值进行归纳. "
      "在这里我们并不想用传统的方式来证明类型安全性, 但如果你不熟悉它并想了解更多, "
      "那么我们推荐你参考Pierce的Types and Programming Languages [Pierce, 2002].")
   (P "我们将使用一个逻辑谓词 (因为这是一个一元性质) 来证明类型安全性.")
   (H3. "类型安全性" -- "使用逻辑谓词" #:id "type-safety-lp")
   (P "与" (Ref "normalization") "相比, 我们以一种略微不同的方式定义谓词. "
      "我们分两部分来定义它: 一个值解释和一个表达式解释. "
      "值解释是一个从类型到封闭值的幂集的函数:"
      (MB (&: (VV $-) (&-> $Type (app $P:script $ClosedVal))))
      "值解释定义为:"
      (MB (Tab "right center left"
               (list (VV $bool) $= (en0 $true:tt $false:tt))
               (list (VV $tau1->tau2) $=
                     (setI (Lam1 $e)
                           (Fa (&in $v (VV $tau_1)) (&in (Sb1 $e $v $x) (EE $tau_2)))))))
      "我们定义表达式解释为:"
      (MB (&= (EE $tau)
              (setI $e (Fa $e^ (&==> (&conj $e->*e^ (Irred $e^)) (&in $e^ (VV $tau)))))))
      "注意" (VV $tau) "和" (EE $tau) "都不要求良类型性. "
      "通常, 正如我们的指导原则所建议的那样, 逻辑谓词会要求这一点. "
      "然而, 由于我们的目标是证明类型安全性, 我们不希望它成为谓词的一部分. "
      "事实上, 如果我们确实加入了良类型性的要求, 那么为了让一些证明能够完成, "
      "我们最终将不得不证明保持性. 不过, 我们确实要求值解释只包含封闭的值.")
   (P "如果一个表达式无法按照求值规则进行任何归约步骤, 那么它就是不可归约的. "
      "谓词irred刻画了一个表达式是否不可归约:"
      (MB (Iff (Irred $e) (: $nexist $e^ $. (&-> $e $e^))))
      "这些集合是在类型的结构上定义的. " (VV $tau1->tau2) "包含" (EE $tau_2)
      ", 但" (EE $tau_2) "直接在" (VV $tau_2) "中使用" $tau_2
      ", 所以这个定义在结构上是良基的. 为了证明类型安全性, 我们首先定义一个新的谓词safe:"
      (MB (Iff (Safe $e)
               (Fa $e^ (&==> $e->*e^ (&disj (ValP $e^) (Ex $e^^ (&-> $e^ $e^^)))))))
      "如果一个表达式" $e "在走若干步之后, 最终要么成为一个值, "
      "要么成为一个还能再走一步的表达式, 那么它就是安全的.")
   (P "我们现在准备好证明类型安全性了. 就像我们对强规范化所做的那样, 我们使用两个引理:")
   ((Lemma* #:id "lem-ts-1")
    "若" (Vd0 (&: $e $tau)) ", 则" (&in $e $Etv) ".")
   ((Lemma* #:id "lem-ts-2")
    "若" (&in $e $Etv) ", 则" (Safe $e) ".")
   (P "我们不直接证明" (Ref "lem-ts-1") ", 而是证明一个更一般的定理, 并把"
      (Ref "lem-ts-1") "作为它的推论. 我们还不能陈述这个推广. 首先, 我们需要定义环境的解释:"
      (MB (Tab "right center left"
               (list (GG $emp) $= (en0 $empty))
               (list (GG (Ext Γ $x $tau)) $=
                     (setI $gxv (&conj (&in $gamma (GG Γ)) (&in $v $Vtv)))))))
   (P "此外, 我们需要定义语义类型安全性:"
      (MB (Iff (Mo:Vd Γ (&: $e $tau))
               (Fa (&in $gamma (GG Γ)) (&in $ge $Etv))))
      "这个定义看起来应该很眼熟, 因为我们使用了与强规范化相同的技巧: "
      "我们不只考虑封闭的项, 而是考虑所有的项, 但要求有一个封闭它的代换.")
   (P "我们现在可以定义" (Ref "lem-ts-1") "的推广版本了:")
   ((Theorem* #:id "thm-ts-fp")
    (B "[基本性质]") " 若" (Vd Γ (&: $e $tau)) ", 则" (Mo:Vd Γ (&: $e $tau)) ".")
   (P "像这样的定理通常是你在定义一个逻辑关系之后证明的第一个定理. "
      "在这里, 这个定理是说句法类型安全性蕴涵语义类型安全性.")
   (P "我们还修改" (Ref "lem-ts-2") ", 使之与" (Ref "thm-ts-fp") "相配合:")
   ((Lemma* #:id "lem-ts-adequacy")
    "若" (Mo:Vd $empty (&: $e $tau)) ", 则" (Safe $e) ".")
   ((proof)
    "假设对于某个" $e^ "有" $e->*e^ ", 那么我们需要证明" (ValP $e^) "或"
    (Ex $e^^ (&-> $e^ $e^^)) ". 我们按照" (Irred $e^) "是否成立来分情形讨论:"
    (Br)
    (Case (: $neg (Irred $e^)) ", 这一情形直接由irred的定义得出: " (Irred $e^)
          "定义为" (: $nexist $e^^ $. (&-> $e^ $e^^)) ", 而由于假设是" (: $neg (Irred $e^))
          ", 我们得到" (Ex $e^^ (&-> $e^ $e^^)) ".")
    (Br)
    (Case (Irred $e^) ", 由假设我们有" (Mo:Vd $emp (&: $e $tau))
          ". 由于定型上下文为空, 我们选择空代换, 得到" (&in $e $Etv) ". 我们现在把"
          (&in $e $Etv) "的定义与两个假设" $e->*e^ "和" (Irred $e^) "一起使用, 得出"
          (&in $e^ $Vtv) ". 由于" $e^ "在" $tau "的值解释中, 我们可以得出" (ValP $e^) "."))
   (P "为了证明基本性质 (" (Ref "thm-ts-fp") "), 我们需要一个代换引理:")
   ((Lemma* #:id "lem-ts-subst")
    (B "[代换]") " 令" $e "是一个句法上良构的项, 令" $v "是一个封闭的值, 令" $gamma
    "是一个把项变量映射到封闭值的代换, 并令" $x "是一个不在" $gamma "的定义域中的变量, 那么"
    (MB (&= (app $gxv $e) (Sb1 $ge $v $x))))
   ((proof)
    "对" $gamma "的大小进行归纳."
    (Br)
    (Case (&= $gamma $empty) ", 这一情形由代换的定义立即可得. 也就是说, 由定义我们有"
          (&= (: (bra0 $x->v) $e) (Sb1 $e $v $x)) ".")
    (Br)
    (Case (&= $gamma (ext $gamma^ $y $v^)) ", " (&!= $x $y) ", 在这一情形下我们的归纳假设是:"
          (MB (&= (: (ext $gamma^ $x $v) $e) (Sb1 (app $gamma^ $e) $v $x)))
          "我们希望证明"
          (MB (&= (: (ext $gamma^ $y $v^) (bra0 $x->v) $e) (Sb1 (app (ext $gamma^ $y $v^) $e) $v $x)))
          (MB (Tab "right left right"
                   (list (: (ext $gamma^ $y $v^) (bra0 $x->v) $e)
                         (: $= (: (ext $gamma^ $x $v) (bra0 $y->v^) $e))
                         (Mtext "(3)"))
                   (list $ (: $= (app (ext $gamma^ $x $v) (Sb1 $e $v^ $y))) (Mtext "(4)"))
                   (list $ (: $= (Sb1 (app $gamma^ (Sb1 $e $v^ $y)) $v $x)) (Mtext "(5)"))
                   (list $ (: $= (Sb1 (app (ext $gamma^ $y $v^) $e) $v $x)) (Mtext "(6)"))))
          "在第一步 (3) 中, 我们交换两个映射. 这样做是安全的, 因为" $v "和" $v^
          "都是封闭的值, 所以我们知道不会发生变量捕获. 在第二步 (4) 中, 我们只是使用了代换的定义 ("
          (Ref "def-subst") "). 在第三步 (5) 中, 我们使用了归纳假设"
          " {原注: 归纳假设实际上有若干前提, 作为练习, 请说服你自己它们都得到了满足.}. "
          "最后, 在最后一步 (6) 中, 我们使用代换的定义, 把" $y "的绑定提出来, 作为" $gamma^
          "的扩展."))
   ((proof)
    (B "(基本性质, " (Ref "thm-ts-fp") ")") " 对定型判断进行归纳."
    (Br)
    (Case (RN "T-Abs") ",")
    (Br)
    "假设" (Vd Γ (&: (Lam1 $e) $tau1->tau2)) ", 我们需要证明"
    (Mo:Vd Γ (&: (Lam1 $e) $tau1->tau2)) ". 假设" (&in $gamma (GG Γ)) "并证明"
    (MB (&equiv (&in (app $gamma (Lam1 $e)) (EE $tau1->tau2))
                (&in (@ $Lgamma) (EE $tau1->tau2))))
    "现在假设" (&->* $Lgamma $e^) "且" (Irred $e^) ". 那么我们需要证明"
    (&in $e^ (VV $tau1->tau2)) ". " $Lgamma
    "是不可归约的, 因为它是一个值, 我们可以得出它不走任何一步. 换言之, " (&= $e^ $Lgamma)
    ". 这意味着我们需要证明" (&in $Lgamma (VV $tau1->tau2)) ". 现在假设"
    (&in $v (VV $tau_1)) ", 那么我们需要证明" (&in (Sb1 $ge $v $x) (EE $tau_2)) "."
    (P "把上面的证明目标记在心里, 并考虑归纳假设:"
       (MB (Mo:Vd $Gx:tau1 (&: $e $tau_2)))
       "用" $gxv "实例化它. 由于假设" (&in $gamma (GG Γ)) "以及" (&in $v (VV $tau_1))
       ", 我们有" (&in $gxv (GG $Gx:tau1))
       " {译注: 原文此处写作" (&in $v (VV $tau_2)) ", 应为" (&in $v (VV $tau_1))
       ", 后者正是上面所假设的.}. 这一实例化给出"
       (&equiv (&in (app $gxv $e) (EE $tau_2)) (&in (Sb1 $ge $v $x) (EE $tau_2)))
       ". 这一等价性由我们证明过的代换引理所保证. 这正是我们记在心里的证明目标.")
    (Case (RN "T-App") ", 作为练习证明这一情形.")
    (Br)
    "其余的情形都是直接的.")
   (P "现在考虑如果我们向语言中加入序对会发生什么 (" (Ref "ex-sn")
      "中的练习5). 我们需要向值解释中加入一个子句:"
      (MB (&= (VV (&c* $tau_1 $tau_2))
              (setI (ang0 (&cm $v_1 $v_2))
                    (&conj (&in $v_1 (VV $tau_1)) (&in $v_2 (VV $tau_2))))))
      "对值关系的这一添加没有什么出人意料的地方, 证明中序对的情形也不应该有什么难度.")
   (P "如果我们用和类型来扩展我们的语言,"
      (MB (&::= $e (Alt $..h (Ap $inl $v) (Ap $inr $v)
                        (split16 (Ap $case $e $of (&=> (Ap $inl $x) $e_1))
                                 (&=> (Ap $inr $x) $e_2)))))
      "那么我们需要向值解释中加入如下子句:"
      (MB (&= (VV (&+ $tau_1 $tau_2))
              (&cup (setI (Ap $inl $v) (&in $v (VV $tau_1)))
                    (setI (Ap $inr $v) (&in $v (VV $tau_2))))))
      "原来这个子句就足够了. 有人可能会认为有必要要求匹配的体在表达式解释中, 这看起来大致是"
      (Fa (&in $e $Etv) $..h) ". 然而, 这一要求会带来良基性的问题, 因为" $tau "并不是一个在结构上比"
      (&+ $tau_1 $tau_2) "更小的类型. 我们不需要关联这些表达式, 这也许会让人感到意外, "
      "因为逻辑关系的口号是: " (Q "相关的输入得到相关的输出."))
   (H3. "练习" #:id "ex-ts")
   (Ol (Li "证明基本性质 (" (Ref "thm-ts-fp") ") 的" (RN "T-App") "情形.")
       (Li "验证" (Ref "thm-ts-fp") "的其余情形 (" (RN "T-True") ", " (RN "T-False") ", "
           (RN "T-Var") "和" (RN "T-If") ")."))
   ))
