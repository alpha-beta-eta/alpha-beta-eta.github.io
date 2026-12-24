#lang racket
(provide thunk:core_calculus_for_documents.html)
(require SMathML)
(define-Entry*
  (TableEntry "表" "table"))
;html helpers
(define (Href url . html*)
  (keyword-apply A '(#:attr*) `(((href ,url))) html*))
(define (CTable #:attr* [attr* '()] . html*)
  (keyword-apply Table '(#:attr*) `(((style "margin: auto") . ,attr*)) html*))
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...)
     (CTable
      (Tr (Td x) ...)
      ...))))
(define (Code2 a b)
  (define (cell str)
    (Td #:attr* '((style "vertical-align: top; text-align: left; padding: 0 0.5em")) (CodeB str)))
  (CTable (Tr (cell a) (cell b))))
(define (Cit id . html*)
  (apply Href (string-append "#ref-" id) html*))
(define (Bib . bib*)
  (apply Ul
         (for/list ((bib (in-list bib*)))
           (keyword-apply Li '(#:attr*) `(((id ,(string-append "ref-" (car bib)))))
                          (cdr bib)))))
(define (Doi str)
  (define url (string-append "https://doi.org/" str))
  (Href url url))
(define-syntax-rule (define-code* (id str) ...)
  (begin
    (define id (Code str))
    ...))
(define-code*
  (:mkelems "mkelems")
  (:mklist "mklist")
  (:ul "ul")
  (:Toc "Toc")
  (:App "App")
  (:for/list "for/list"))
;layout
(define (Txt . x*)
  (apply : (map (lambda (x) (if (string? x) (Mtext x) x)) x*)))
(define (Tab #:attr* [attr* '()] align . row*)
  (keyword-apply
   Mtable '(#:attr*) `(((columnalign ,align) . ,attr*))
   (map (lambda (row) (apply Mtr (map Mtd row))) row*)))
(define (Lines . x*)
  (apply Tab "left" (map list x*)))
(define (Gram . row*)
  (apply Tab "right center left" row*))
(define (Eqs . row*)
  (apply Tab "left center left" row*))
(define (Cases . row*)
  (: $lc (keyword-apply Tab '(#:attr*) '(((columnspacing "1.5em"))) "left left" row*)))
(define (Ind k . x*)
  (apply : (Mspace #:attr* `((width ,(format "~aem" k)))) x*))
(define split1 (&split 1))
(define split8 (&split 8))
(define split16 (&split 16))
(define (Ap f . x*) (apply split1 f x*))
(define (Alt . x*)
  (apply split1 (add-between x* $\|)))
;names
(define (Bf s) (Mi s #:attr* '((mathvariant "bold"))))
(define (Sf s) (Mi s #:attr* '((mathvariant "sans-serif"))))
(define (It s) (Mi s #:attr* '((mathvariant "italic"))))
(define (Str s) (Mtext (string-append "&ldquo;" s "&rdquo;")))
(define-syntax-rule (define-bf* (id str) ...)
  (begin (define id (Bf str)) ...))
(define-syntax-rule (define-sf* (id str) ...)
  (begin (define id (Sf str)) ...))
(define-syntax-rule (define-it* (id str) ...)
  (begin (define id (It str)) ...))
(define-bf*
  ($let:bold "let")
  ($in:bold "in")
  ($fix:bold "fix")
  ($inject:bold "inject")
  ($at:bold "at")
  ($as:bold "as")
  ($case:bold "case")
  ($fold:bold "fold")
  ($unfold:bold "unfold")
  ($pack:bold "pack")
  ($unpack:bold "unpack")
  ($strtpl "strtpl")
  ($treetpl "treetpl")
  ($fragtpl "fragtpl")
  ($flowtpl "flowtpl")
  ($reacttpl "reacttpl")
  ($set:bold "set")
  ($if:bold "if")
  ($then:bold "then")
  ($else:bold "else")
  ($with:bold "with")
  ($foreach "foreach")
  ($splice "splice")
  ($component:bold "component")
  ($text:bold "text")
  ($node:bold "node"))
(define-sf*
  ($String "String")
  ($Article "Article")
  ($Lit "Lit")
  ($Prog "Prog")
  ($TLit "TLit")
  ($TProg "TProg")
  ($Domain "Domain")
  ($Constructor "Constructor")
  ($Char "Char")
  ($Expr "Expr")
  ($Type "Type")
  ($Template "Template")
  ($TPart "TPart")
  ($Node "Node")
  ($Block "Block")
  ($Text "Text")
  ($Inline "Inline")
  ($list "list")
  ($map "map")
  ($flatten "flatten")
  ($append "append")
  ($join "join")
  ($text "text")
  ($node "node")
  ($base "base")
  ($children "children")
  ($attrs "attrs")
  ($name "name")
  ($struct-node "struct-node")
  ($NodeTy "NodeTy")
  ($fragment "fragment")
  ($FNode "FNode")
  ($NodeFrag "NodeFrag")
  ($elim-frags "elim-frags")
  ($items "items")
  ($item "item")
  ($IdCtxt "IdCtxt")
  ($int "int")
  ($sids-at-depth "section-ids-at-depth")
  ($sids "section-ids")
  ($valid "valid")
  ($dom "dom")
  ($replace-refs "replace-refs")
  ($render-refs "render-refs")
  ($number->string "section-number-to-string")
  ($reforest "reforest")
  ($rev "rev")
  ($is-block "is-block")
  ($component "component")
  ($instance "instance")
  ($instantiate "instantiate")
  ($inst "inst")
  ($init "init")
  ($update "update")
  ($view "view")
  ($id "id")
  ($com "com")
  ($props "props")
  ($state "state")
  ($InstId "InstId")
  ($Signal "Signal")
  ($ReactNode "ReactNode")
  ($gen-id "gen-id")
  ($counter "counter")
  ($doc-step "doc-step")
  ($doc-view "doc-view")
  ($reconcile "reconcile")
  ($tpl "tpl")
  ($bool "bool")
  ($simple "simple")
  ($incr "incr")
  ($dirty "dirty")
  ($descendents "descendents")
  ($set "set"))
(define-it*
  ($ps "ps")
  ($at "at")
  ($ks "ks")
  ($ns "ns")
  ($par "par")
  ($id:it "id")
  ($children:it "children")
  ($com:it "com")
  ($props:it "props")
  ($state:it "state")
  ($node:it "node")
  ($signals "signals")
  ($inst:it "inst"))
(define $ell (Mi "&ell;"))
(define $wild (Mi "_"))
(define $dot0 (Mi "&middot;"))
(define $star (Mi "*"))
(define $nil (li0 $))
(define $unit (@ $))
(define $e_ell (_ $e $ell))
(define $tau_e (_ $tau $e))
(define $tau_ell (_ $tau $ell))
(define $tau_1 (_ $tau $1))
(define $tau_2 (_ $tau $2))
(define $tau_props (_ $tau $props))
(define $tau_state (_ $tau $state))
(define $ns_c (_ $ns $c))
(define $i-1 (&- $i $1))
(define $a_i-1 (_ $a $i-1))
(define $v_i-1 (_ $v $i-1))
;operators
(define $≜ (Mo "&triangleq;"))
(define $cons (Mo "&Colon;"))
(define $=? (^^ $= (Mo "?")))
(define $->* (^^ $\|-> $star))
(define $dot (Mo "." #:attr* '((lspace "0") (rspace "0"))))
(define $llp (Mo "&#10631;" #:attr* '((form "prefix") (stretchy "false") (lspace "0") (rspace "0"))))
(define $rrp (Mo "&#10632;" #:attr* '((form "postfix") (stretchy "false") (lspace "0") (rspace "0"))))
(define-infix*
  (&≜ $≜)
  (&cons $cons)
  (&=? $=?)
  (&->* $->*)
  (&vdash $vdash)
  (&dot $dot))
;document calculus
(define (S^ x C) (_^ x C $String))
(define (A^ x C) (_^ x C $Article))
(define (DS C) (S^ $D:script C))
(define (DA C) (A^ $D:script C))
(define Ds
  (case-lambda
    ((x k) (_ (: $llp x $rrp) k))
    ((x k t) (_^ (: $llp x $rrp) k t))))
(define (DE x) (Ds x $Expr))
(define (DT x) (Ds x $Template))
(define (DP x) (Ds x $TPart))
(define (Ls t) (Ap t $list))
(define (Lam x e) (: $lambda x $. e))
(define (Mu x t) (: $mu x $. t))
(define (Fa x t) (: $forall x $. t))
(define (Ex x t) (: $exist x $. t))
(define (Rep x) (^ x $star))
(define (Set x e) (Ap $set:bold (&= x e)))
(define (Let x e) (Ap $let:bold (&= x e) $in:bold))
(define (If a b c) (Ap $if:bold a $then:bold b $else:bold c))
(define (Foreach e x t) (Ap $foreach e (cur0 (: x $. t))))
(define (BNode . x*) (Ap $node:bold (apply tu0 x*)))
(define (BText x) (Ap $text:bold x))
(define (NodeC t . x*) (Ap (_ $node t) (apply tu0 x*)))
(define (TextC t x) (Ap (_ $text t) x))
(define $inst:R (_ $inst $ReactNode))
(define (Valid x) (Ap x $valid))
(define (Tpl t) (Ap $tpl t))
(define (Ctx . x*) (apply &cm Γ x*))
;inference rules
(define (Rl name concl . row*)
  (Tab "left"
       (list (Mtext name #:attr* '((style "font-variant: small-caps"))))
       (list (~ #:attr* '((displaystyle "true"))
                (cond ((null? row*) $)
                      ((null? (cdr row*)) (car row*))
                      (else (apply Tab "center" (map list row*))))
                concl))))
(define (Rules . r*)
  (MB #:attr* '((style "margin: 1em 0"))
      (Tab #:attr* '((rowalign "bottom") (columnspacing "2.5em")) "center" r*)))
;svg helpers
(define (num->str x) (if (number? x) (~r x #:precision 1) x))
(define (A* . kv)
  (let loop ((kv kv))
    (cond ((null? kv) '())
          ((not (cadr kv)) (loop (cddr kv)))
          (else (cons (list (car kv) (num->str (cadr kv)))
                      (loop (cddr kv)))))))
(define (:math x y #:anchor [anchor "middle"] #:w [w 60] #:h [h 30] #:size [size #f] . x*)
  (define x0 (case anchor (("start") x) (("end") (- x w)) (else (- x (/ w 2)))))
  (define justify (case anchor (("start") "flex-start") (("end") "flex-end") (else "center")))
  `(foreignObject ,(A* 'x x0 'y (- y (/ h 2)) 'width w 'height h)
                  (div ((style ,(string-append
                                 "display: flex; align-items: center; height: 100%; "
                                 "white-space: nowrap; justify-content: "
                                 justify
                                 (if size (format "; font-size: ~apx" size) ""))))
                       . ,x*)))
(define (:path #:stroke [stroke "currentColor"] #:dash [dash #f] fmt . x*)
  `(path ,(A* 'd (apply format fmt (map num->str x*))
              'fill "none" 'stroke stroke 'stroke-dasharray dash)))
(define (:head x y dx dy)
  (define r (sqrt (+ (* dx dx) (* dy dy))))
  (define ux (/ dx r))
  (define uy (/ dy r))
  (define (at s) (values (- x (* 7 ux) (* s 4 uy)) (+ (- y (* 7 uy)) (* s 4 ux))))
  (define-values (x1 y1) (at 1))
  (define-values (x2 y2) (at -1))
  (:path "M ~a ~a L ~a ~a L ~a ~a" x1 y1 x y x2 y2))
(define (:arr x1 y1 x2 y2)
  `(g () ,(:path "M ~a ~a L ~a ~a" x1 y1 x2 y2)
      ,(:head x2 y2 (- x2 x1) (- y2 y1))))
(define (:curve x1 y1 cx1 cy1 cx2 cy2 x2 y2)
  `(g () ,(:path "M ~a ~a C ~a ~a ~a ~a ~a ~a" x1 y1 cx1 cy1 cx2 cy2 x2 y2)
      ,(:head x2 y2 (- x2 cx2) (- y2 cy2))))
(define (Svg w h . svg*)
  `(svg ,(A* 'viewBox (format "0 0 ~a ~a" w h) 'width w
             'style "display: block; margin: 1em auto; max-width: 100%; height: auto;")
        . ,svg*))
(define (:harr x1 x2 y label)
  `(g () ,(:arr x1 y x2 y)
      ,(:math (/ (+ x1 x2) 2) (- y 13) #:w (- x2 x1) #:h 22 #:size 12 label)))
(define (:varr x y1 y2 label)
  `(g () ,(:arr x y1 x y2)
      ,(:math (+ x 5) (/ (+ y1 y2) 2) #:anchor "start" #:w 85 #:h 22 #:size 12 label)))
;the columns of a runtime diagram, 120 apart
(define (runtime-diagram h top* . row*)
  (define (X i) (+ 60 (* i 120)))
  (define y0 34)
  `(,@(for/list ((d (in-list top*)) (i (in-naturals))) (:math (X i) y0 #:w 40 d))
    ,(:math (X 3) y0 #:w 40 $..c)
    ,@(for/list ((i (in-range 3))) (:harr (+ (X i) 18) (- (X (add1 i)) 18) y0 $doc-step))
    ,@(for*/list ((row (in-list row*)) (i (in-range 3)))
        (match-define (list y1 y2 label x*) row)
        (:varr (X i) (+ y1 15) (- y2 15) label))
    ,@(for*/list ((row (in-list row*)) (i (in-range 3)))
        (match-define (list y1 y2 label x*) row)
        (:math (X i) y2 #:w 40 (list-ref x* i)))))
(define (Sub^ x i) (_^ x i $prime))
(define fig:toc
  (let ()
    (define (bold s) (Mtext s #:attr* '((mathvariant "bold"))))
    (define (panel x appendix? button)
      `(g ()
          (rect ,(A* 'x x 'y 10 'width 150 'height 170 'fill "none" 'stroke "#999"))
          ,(:math (+ x 14) 34 #:anchor "start" #:w 120 (Txt "&bull; Introduction"))
          ,@(if appendix?
                (list `(rect ,(A* 'x (+ x 14) 'y 48 'width 100 'height 18 'fill "none"
                                  'stroke "#c22" 'stroke-dasharray "3 3")))
                '())
          ,(:math (+ x 10) 88 #:anchor "start" #:w 130 (bold "1&nbsp;&nbsp;Introduction"))
          ,@(if appendix?
                (list (:math (+ x 10) 116 #:anchor "start" #:w 130 (bold "2&nbsp;&nbsp;Appendix")))
                '())
          (rect ,(A* 'x (+ x 10) 'y 142 'width 130 'height 28 'rx 5 'fill "#ddd"))
          ,(:math (+ x 75) 156 #:w 130 #:h 26 (Txt button))))
    (Svg 440 190
         (panel 10 #f "Show Appendix")
         (:harr 168 272 105 (Mi "rerender" #:attr* '((mathvariant "monospace"))))
         (panel 280 #t "Hide Appendix"))))
(define fig:runtime
  (apply Svg 440 112
         (runtime-diagram
          112 (list $d_0 (_ $d $1) (_ $d $2))
          (list 34 94 $doc-view (list $a_0 (_ $a $1) (_ $a $2))))))
(define fig:simple
  (apply Svg 440 172
         (runtime-diagram
          172 (list $v_0 (_ $v $1) (_ $v $2))
          (list 34 94 $doc-view (list $a_0 (_ $a $1) (_ $a $2)))
          (list 94 154 $render-refs (list (Sub^ $a $0) (Sub^ $a $1) (Sub^ $a $2))))))
(define fig:incr
  (let ()
    (define (X i) (+ 60 (* i 120)))
    (define (full i D)
      `(g ()
          ,(:varr (X i) 109 139 $sids)
          ,(:math (X i) 154 #:w 40 D)
          ,(:varr (X i) 169 201 $replace-refs)
          ,(:math (X i) 216 #:w 40 (Sub^ $a (Mn (number->string i))))
          ,(:curve (- (X i) 9) 106 (- (X i) 32) 135 (- (X i) 28) 180 (- (X i) 9) 203)))
    (apply Svg 460 236
           (append
            (runtime-diagram
             236 (list $v_0 (_ $v $1) (_ $v $2))
             (list 34 94 $doc-view (list $a_0 (_ $a $1) (_ $a $2))))
            (list (full 0 (_ Δ $0))
                  (full 2 (_ Δ $1))
                  (:varr (X 1) 109 201 $replace-refs)
                  (:math (X 1) 216 #:w 40 (Sub^ $a $1))
                  (:curve (+ (X 0) 17) 153 (+ (X 0) 60) 153 (+ (X 0) 90) 170 (- (X 1) 11) 204)
                  (:curve (+ (X 2) 17) 153 (+ (X 2) 60) 153 (+ (X 2) 90) 170 (- (X 3) 6) 206)
                  (:math (X 3) 216 #:w 40 $..c))))))
;theorems are numbered within chapters
(define (format-num section index local?)
  (define chapter (cadr (reverse section)))
  (cond ((not index) #f)
        (local? (format "~a.~a" chapter index))
        (else (format "~a" index))))
(define (thunk:core_calculus_for_documents.html)
  (parameterize ([parameter:format-num format-num])
  (TnTmPrelude
   #:title "文档的核心演算"
   #:css "styles.css"
   (H1. "文档的核心演算")
   (P "或者, Lambda: 终极文档")
   (P "Will Crichton, Shriram Krishnamurthi (美国布朗大学). 原文标题为"
      (Q "A Core Calculus for Documents: Or, Lambda: The Ultimate Document")
      ", 发表于Proc. ACM Program. Lang. 8, POPL, Article 23 (2024年1月), "
      (Doi "10.1145/3632865") ". 原文以CC BY 4.0许可发布.")
   (H2 "翻译术语对照")
   (SimpleTable
    ("英文" "中文")
    ("document language / document calculus" "文档语言 / 文档演算")
    ("document domain / document constructor" "文档域 / 文档构造子")
    ("article" "文章")
    ("literal" "字面量")
    ("template / template literal / template program" "模板 / 模板字面量 / 模板程序")
    ("template part" "模板部件")
    ("interpolation" "插值")
    ("desugar / resugar" "去糖 / 复糖")
    ("attributed tagged tree" "带属性的标签树")
    ("block node / inline node" "块级结点 / 行内结点")
    ("dimensionality" "维数")
    ("quasiquote / unquote-splicing / splice" "准引用 / 反引用拼接 / 拼接")
    ("fragment" "片段")
    ("reference" "引用")
    ("reforestation" "再造林")
    ("reactivity / reactive" "响应性 / 响应式")
    ("component / instance" "组件 / 实例")
    ("reconcile / reconciliation" "调和")
    ("visitor" "访问者")
    ("well-typed / well-formed" "良类型的 / 良形的")
    ("staged computation" "分阶段计算")
    ("procedural / descriptive markup" "过程性标记 / 描述性标记")
    ("concrete syntax" "具体句法"))
   (H2 "摘要")
   (P "被动的文档和主动的程序如今广泛地交融在一起. 文档语言包含图灵完全的编程成分, "
      "而编程语言包含精致的文档记号. 然而, 还没有对这些语言建模的形式基础. "
      "这一点很要紧, 因为文档与程序之间的交互可能是微妙而易错的. 在本文中, 我们描述几个这样的问题, "
      "然后将文档语言分类并形式化为一个文档演算的各个层次. 我们以这个演算为基础, "
      "既用它实现响应性之类的复杂特性, 也用它证明关于内容与计算之边界的定理. "
      "我们希望文档演算能为新的文档语言提供理论基础, 并帮助设计者清理现有语言中令人不快的角落.")
   (P (B "CCS概念") " Applied computing &rarr; Document scripting languages; "
      "Theory of computation &rarr; Type theory.")
   (P (B "关键词") " 文档语言, 标记, 模板")
   (H2. "引言" #:id "introduction")
   (P "我们生活在文档语言的黄金时代. 我们有久经考验的方法来编写带样式的内容, 例如广泛使用的Markdown语言. "
      "此外, 有商业支持的新语言, 如Typst [" (Cit "madje2022" "Mädje 2022") "], Markdoc ("
      (Href "https://markdoc.dev/" "markdoc.dev") "), Quarto (" (Href "https://quarto.org/" "quarto.org")
      ") 和MDX (" (Href "https://mdxjs.com/" "mdxjs.com")
      "), 正在提供越来越强大的编写文档的方式. 这些语言建立在一个丰富的传统之中, 这个传统由TeX ["
      (Cit "knuth1986" "Knuth和Bibby 1986") "] 和Scribe [" (Cit "reid1980" "Reid 1980")
      "] 等德高望重的系统确立, 并由Scribble [" (Cit "flatt2009" "Flatt等 2009") "] 和Pandoc ("
      (Href "https://pandoc.org/" "pandoc.org") ") 等较近的语言延续.")
   (P "这些系统中有许多既是文档语言, 也同样是" (Em "编程")
      "语言. 文档作者想要系统地排版数据集合, 对相似的文本进行抽象, 创建缩写, 为匿名评审隐藏文本, 等等. "
      "这些任务都受益于对文档的编程式控制. 反过来, HTML之类的语言缺乏可编程性, 这催生了文档"
      (Em "元") "语言的一门家庭手工业, 这些语言常被称为" (Em "模板")
      "语言. 例如, 带有模板的通用语言包括PHP, Javascript (借助JSX) 和Lisp (通过准引用). "
      "专门的模板语言则包括用于Python的Jinja和用于Ruby的Liquid.")
   (P "文档语言的这种激增提出了一些基础性的问题. 文档语言的共同特征是什么? 它们之间有何关系? "
      "现有的语言是否设计良好, 还是说我们能在它们的设计中辨认出看起来是缺陷的东西? "
      "既然文档就是程序, 我们能对它们进行推理吗? 我们这项工作的目标是通过设计一个"
      (Em "文档的核心演算") "来阐明这些问题, 也就是说, 它是文档语言本质的" (Em "计算")
      "特性的一个形式模型. 本文分四部分来描述文档演算:")
   (Ol
    (Li (B "我们用关于现有文档语言之语义问题的案例研究来说明这项工作的动机") " (" (Ref "bad-parts")
        "). 我们展示了来自学术界和工业界的文档语言在复合内容与计算时如何可能导致意料之外的行为. "
        "这些案例研究表明, 有必要仔细研究模板和插值之类的特性.")
    (Li (B "我们逐步地描述文档演算的形式语义") " (" (Ref "calculus")
        "). 我们在文档语言设计空间的八个层次上构造语义, 这个空间由两个关键维度得出: "
        "文档域 (字符串或树) 和文档构造子 (字面量, 程序, 模板字面量, 模板程序). "
        "我们展示我们选择的语义如何对应于现实世界的文档语言, 又如何缓解" (Ref "bad-parts") "中的问题.")
    (Li (B "我们展示文档演算如何能够为建模复杂的文档特性提供基础") " (" (Ref "extending")
        "). 我们以三个特性扩展这个演算: 引用, 再造林和响应性. "
        "每个特性都为许多文档语言所共有, 并且各自考验演算的一个不同的计算侧面.")
    (Li (B "我们使用文档演算来形式地推理文档程序") " (" (Ref "reasoning")
        "). 我们形式化了涉及文档演算的两个有用的定理. 首先, 我们表明我们选择的模板语义产生良类型的项. "
        "其次, 我们证明了一种高效复合引用与响应性的策略的正确性."))
   (P "最后, 我们以相关工作 (" (Ref "related") ") 和对语言设计的启示 (" (Ref "discussion") ") 作结.")
   (H2. "文档语言: 糟粕" #:id "bad-parts")
   (P "一切文档语言的基础概念是" (Em "模板") ". 模板是一种推广了的数据字面量. "
      "模板将计算 (如表达式和变量绑定) 穿插到内容 (如字符串和树) 之中. 模板好的一面在于简洁"
      -- "配以合适的具体句法, 模板可以比不用模板的等价程序更加简明. 本章讲的则是糟糕的一面: "
      (Em "当模板出错时") ".")
   (P "我们给出一系列案例研究, 说明模板语义的特定设计如何在内容与计算的边界上造成问题. "
      "在每个案例研究中, 我们先给出一个看起来合理, 并且按预期工作的程序. 然后我们展示, "
      "一个小小的改动如何能很快产生不合理的结果. 这些问题并不是语言中的致命缺陷; "
      "每个问题都有变通办法, 老练的用户很可能知道. 我们只是要提请注意一些常见的摩擦点, "
      "形式语义既可以澄清它们, 也可以改善它们.")
   (H3. "PHP与全局可变缓冲区" #:id "php")
   (P "PHP (" (Href "https://www.php.net/" "www.php.net")
      ") 是一门流行的Web服务器编程语言. PHP程序本身就是一个文档, 因为任何放在" (Code "&lt;? tag ?>")
      "之外的文本都会被输出给客户端. 然而, PHP中的模板不是纯粹的. 它们不构造值, "
      "而是写入一个全局的输出缓冲区. 这种不纯的语义要求函数必须恰好在正确的位置被调用.")
   (P "例如, 考虑一个PHP程序, 它把一个项目列表的生成器分解为两个函数:"
      (CodeB "&lt;? function mkelems($list) {
  foreach ($list as $x) { ?>
    &lt;li>&lt;?= $x ?>&lt;/li>
  &lt;? }}
function mklist($list) { ?>
  &lt;ul>&lt;? mkelems($list) ?>&lt;/ul>
&lt;? }
mklist([\"Hello\", \"World\"]) ?>")
      "这里, 函数" :mklist "将" :mkelems "的结果包裹在一个" :ul "标签中. 函数" :mkelems
      "遍历列表, 为每个元素生成一个" (Code "li")
      ". 位于函数之内, 但在问号界定的范围之外的文本, 会在函数被调用时输出到全局缓冲区.")
   (P "现在, 假设程序员想要扩展" :mkelems ", 使其返回关于" (Code "$list")
      "的数据, 并把它作为一个属性加到" :mklist "里面的" :ul "上. 程序员可以轻易地修改" :mkelems
      ", 让它返回例如列表的长度. 但是, 程序员应该如何修改" :mklist "呢?"
      (CodeB "&lt;?  function mkelems($list) {
  foreach ($list as $x) { ?>
    &lt;li>&lt;?= $x ?>&lt;/li>
  &lt;? }
  return count($list);
}
function mklist($list) {
  $n = mkelems($list); ?>
  &lt;ul data-n=\"&lt;?= $n ?>\"> ?? &lt;/ul>
&lt;? }
mklist([\"Hello\", \"World\"]) ?>")
      "为了得到返回值, 他们必须在生成" :ul (Em "之前") "调用" :mkelems
      ". 但是为了正确地放置列表元素, 他们又必须在生成开始标签" (Em "之后") "调用" :mkelems ".")
   (P "程序员无法轻易地将模板机制与返回辅助信息之类的其他关注点复合起来. "
      "通过小心地使用PHP的输出缓冲设施可以绕过这个限制, 但那些API也是有状态的, 因而容易出错. "
      "关键的教训是: 不纯的模板语义会限制作者设计易于复合的文档抽象的能力.")
   (H3. "React与没有响应的组件" #:id "react")
   (P "React (" (Href "https://reactjs.com/" "reactjs.com")
      ") 是一个流行的Javascript框架, 用于编写浏览器中的响应式界面. React程序是一棵由组件构成的树, "
      "组件封装了一个可视对象的状态和视图. 理想情况下, 当一个组件的依赖更新时, React会重新渲染这个组件. "
      "然而, 文档中使用的那些组件并不总是能以框架所理解的方式表达它们的依赖.")
   (P "假设一个程序员想要实现一个目录. 一个朴素的实现会是下面的程序:"
      (CodeB "function Toc() {
  let [hdrs, setHdrs] = useState(()=>[]);
  useEffect(() => {
    let h1s = Array.from(
      document.querySelectorAll('h1'));
    setHdrs(h1s.map(node =>
      node.textContent));
  }, []);
  return &lt;ul>
    {hdrs.map(text => &lt;li>{text}&lt;/li>)}
  &lt;/ul>;
}")
      "数组" (Code "hdrs") " {译注: 原文此处写作" (Code "headings")
      ", 与代码不符.} 包含文档中标题的列表, 初始为空. 函数" (Code "useEffect")
      "表明所提供的回调应当在组件渲染之后执行. 回调使用浏览器的DOM API找出文档中的所有标题. "
      "它提取它们的文本内容, 并将得到的数组保存为局部状态. "
      "返回的模板创建一个项目列表, 每个标题对应一项.")
   (P "下面是一个使用该组件的示例应用. 组件" :App "创建一个局部的布尔状态" (Code "show")
      ", 它被初始化为假. 然后, 模板返回一个始终存在的标题和一个有条件的标题. "
      "接着渲染一个按钮, 点击它会改变这个条件; 目录也被渲染出来."
      (CodeB "function App() {
  let [show, setShow] = useState(false);
  return &lt;>&lt;Toc />
    &lt;h1>Introduction&lt;/h1>
    {show ? &lt;h1>Appendix&lt;/h1> : null}
    &lt;button onClick={()=>setShow(!show)}>
      {show ? \"Hide\" : \"Show\"} Appendix
    &lt;/button>&lt;/>;
}"))
   (P "这个应用在第一遍会正确地渲染, 显示一个目录, 其中有一项" (Q "Introduction")
      ". 然而, 当用户点击切换按钮时, 附录的标题会出现, 但目录不会更新, 如图中的红色虚线矩形所示.")
   fig:toc
   (P "问题在于, 组件" :Toc "中查询标题的计算对于响应式运行时来说是不可辨识的" --
      "React根本无法表达一个组件依赖于其他组件的视图内容这一概念. 因此, 当" :App
      "改变其标题结构时, React不知道要重新渲染目录. 而且, 这个问题并不是偶然的失误" --
      "截至2023年9月, 在Google上搜索" (Q "react table of contents")
      "的前五个结果都是推荐这种策略的教程. Svelte等其他响应式框架中的目录实现也以类似的方式工作 ("
      (Href "https://github.com/janosh/svelte-toc/blob/cc7f3d86b047c66b22547dabf9c0b34f32fa158c/src/lib/Toc.svelte#L50"
            "janosh/svelte-toc")
      "). 关键的教训是: 对文档的计算可能具有微妙的依赖结构, 与响应性结合时很容易导致错误.")
   (H3. "Scribble与不当的循环" #:id "scribble")
   (P "Scribble [" (Cit "flatt2009" "Flatt等 2009")
      "] 是Racket的一门面向文档的方言. Scribble提供了一种模板语言, 它可以通过@-表达式对计算进行插值, "
      "而@-表达式会去糖为标准的Racket代码. 这种去糖可能与宏产生意料之外的交互. 例如, 这个程序使用宏"
      :for/list "对一个序对的列表进行映射:"
      (CodeB "@(define pairs
  (list (list \"A\" \"B\") (list \"C\" \"D\")))
@itemlist{
  @for/list[([p pairs])]{
    @item{@(car p) @(cadr p)}
  }
}")
      "在这个例子中, " (Code "@itemlist") "代表列表容器, " (Code "@item")
      "代表列表中的一项. for循环为每个序对产生一项, 创建出列表:"
      (Ul (Li "A B") (Li "C D")))
   (P "现在, 假设程序员想要修改代码以展平这个列表. 程序员可能会期望, 把" (Code "car") "和" (Code "cadr")
      "分解到各自的" (Code "@item") "中就应该能完成这个任务."
      (CodeB "@(define pairs
  (list (list \"A\" \"B\") (list \"C\" \"D\")))
@itemlist{
  @for/list[([p pairs])]{
    @item{@(car p)}
    @item{@(cadr p)}
  }
}")
      "然而, Scribble却丢弃了每次迭代中的第一项, 产生了这个列表:"
      (Ul (Li "B") (Li "D")))
   (P "从去糖后的Racket代码中的这个表达式, 可以更明显地看出错误的原因:"
      (CodeB "(for/list ([(p pairs)])
  (item (car p)) '\"\\n\" (item (cadr p)))"))
   (P "问题在于, " :for/list "允许由若干S-表达式构成的一个" (Q "体")
      ", 其中只有最后的S-表达式成为每次迭代的值. Scribble的@-表达式去糖直接将模板元素的序列"
      (Q "粘贴") "到" :for/list "的体中, 导致大多数模板元素被丢弃. 值得注意的是, Racket的"
      (Code "web-server") "库使用了Scribble的@-表达式, 它的文档将这个错误列为用户常遇到的一个"
      (Q "陷阱") " [" (Cit "mccarthy2022" "McCarthy 2022")
      ", &sect;7.3.2]. 关键的教训是: 模板到项的去糖需要仔细审视, 才能理解它如何与其他语言特性复合.")
   (H2. "文档演算" #:id "calculus")
   (P (Ref "bad-parts") "表明, 文档语言的复杂性不仅仅在于它的句法: "
      "它的语义影响着语言的各个部分能否良好地复合在一起. 然而, 将文档语言的语义概念化的一个挑战在于, "
      "尚不存在描述文档语言如何工作的形式基础. 我们的工作旨在通过设计一个" (Em "文档演算")
      ", 即文档语言之核心计算侧面的一种形式语义, 来建立这样的基础.")
   (P "首先, 我们通过提问来确定范围: 什么是文档, 什么是文档语言? 在本文中, 我们认为文档是"
      (Q "结构化的散文") ", 也就是说, 它是纯文本, 可以选择性地辅以样式 (例如粗体或斜体) "
      "或层次结构 (例如段落或节), 并穿插着图表 (例如图像或表格). 这个定义包括学术论文和新闻文章之类的对象, "
      "而不包括源代码, 电子表格和计算笔记本之类的对象. 限制文档的范围是有用的, 因为 "
      "(a) 许多语言常被用来生成前一集合中的对象, 并且 (b) 这些语言具有一些共性, "
      "而这些共性尚未通过PL形式化的视角得到仔细审视, 这不同于例如电子表格 ["
      (Cit "bock2020" "Bock等 2020") "]. 我们将在接下来的几节中给出结构化散文的形式定义.")
   (P "于是, 文档语言就是一种常用来生成文档的编程语言. 有些文档语言是专门为文档设计的, 例如Markdown, "
      "另一些则是通用的, 但常被用来生成文档, 例如PHP. 在审视现有文档语言的空间时, "
      "我们的关键洞察是, 这个设计空间可以沿着两个维度分解:")
   (Ul
    (Li (B "文档域") ": 文档语言所生成的文档的类型. 有两种主要的文档域: 普通的字符串, "
        "以及带标注的字符串树 (我们称之为" (Q "文章") "). 形式地, 我们将其写作:"
        (MB (&::= (Ap $Domain $M:script) (Alt $String $Article)) "."))
    (Li (B "文档构造子") ": 用于构造文档域中的值的操作的表达能力. 表达能力有四类: "
        "字面量 (没有计算), 程序 (对字面量的计算), 模板字面量 (带插值的字面量), "
        "以及模板程序 (带循环和变量的字面量). 形式地, 我们将其写作:"
        (MB (&::= (Ap $Constructor $C:script) (Alt $Lit $Prog $TLit $TProg)) ".")))
   (P "一个语言层次被定义为叉积" (&c* $Domain $Constructor)
      "的一个元素. 这种分类是有用的, 因为每个层次都对应于多种广泛使用的文档语言, 如" (Ref "taxonomy")
      "所示. 这种分类也为文档演算的发展提供了一个自然的进程: 从字符串字面量开始, "
      "我们可以相继地加入更多特性, 直至抵达文章模板程序.")
   (parameterize ([local-entry? #f])
     (let ()
       (define (row dom id ctor model langs code)
         (define (cell . x*)
           (keyword-apply Td '(#:attr*) '(((style "padding: 0.3em 0.6em; text-align: left"))) x*))
         (apply Tr
                (append
                 (if dom
                     (list (Td #:attr* '((rowspan "4") (style "padding: 0.3em 0.6em"))
                               (Href (car dom) (cadr dom))))
                     '())
                 (list (cell (Href (string-append "#" id) ctor))
                       (cell model) (cell langs) (cell (CodeB code))))))
       ((TableEntry #:id "taxonomy")
        "基于文档演算的文档语言分类. 一个层次由特定的一对文档域和文档构造子给出. "
        "每个层次对应于现有文档语言的一个特定家族, 并附有指向本文相应章节的超链接. "
        "表中给出了该家族中现实世界语言的例子, 以及其中一门语言 (以斜体标出) 的示例句法."
        (CTable
         #:attr* '((border "1") (rules "all"))
         (Tr (Th "域") (Th "构造子") (Th "模型") (Th "语言示例") (Th "句法示例"))
         (row '("#string-calculus" "字符串") "string-literals" "字面量" (DS $Lit)
              (Span "文本文件, " (I "带引号的字符串"))
              "\"Hello World\"")
         (row #f "string-programs" "程序" (DS $Prog)
              (Span "带有字符串API的编程语言, 例如" (I "Javascript"))
              "\"Hello\" + \" World\"")
         (row #f "string-template-literals" "模板字面量" (DS $TLit)
              (Span "C " (Code "printf") ", Python f-字符串, " (I "Javascript模板字面量")
                    ", Perl插值字符串")
              "let world = \"World\";
`Hello ${world}`")
         (row #f "string-template-programs" "模板程序" (DS $TProg)
              (Span "C预处理器, PHP, LaTeX, " (I "Jinja")
                    " (Python), Liquid (Ruby), Handlebars (Js)")
              "{% set world = \"World\" %}
Hello {{ world }}")
         (row '("#article-calculus" "文章") "article-literals" "字面量" (DA $Lit)
              (Span (I "CommonMark Markdown") ", Pandoc Markdown, HTML, XML")
              "- Hello **World**")
         (row #f "article-programs" "程序" (DA $Prog)
              (Span "带有文档API的编程语言, 例如" (I "Javascript"))
              "var ul =
  document.createElement(\"ul\");
// ...")
         (row #f "article-template-literals" "模板字面量" (DA $TLit)
              (Span "JSX Javascript, Scala 2, VB.NET, " (I "Scribble Racket")
                    ", MDX Markdown, Lisp准引用")
              "@(define world \"World\")
@itemlist{@item{
  Hello @bold{@world}}}")
         (row #f "article-template-programs" "模板程序" (DA $TProg)
              (Span (I "Typst") ", Razor C#, Svelte Javascript, Markdoc Markdown")
              "#let world = [World]
- Hello *#world*")))))
   (P "因此, 文档演算由" (&= (&c* $2 $4) $8) "个层次构成. 文档演算的每个层次写作"
      (_^ $D:script $C:script $M:script) ", 它由文档域" $M:script ", 域" $M:script "上带有构造子"
      $C:script "的文档表达式" (_^ $Expr $C:script $M:script)
      ", 以及联系二者的语义构成. 本章将依次给出每个层次, 先举出处于该层次的现实世界文档语言的例子, "
      "再提供该层次的形式定义. 我们还在补充材料中提供了这些语义的OCaml实现, 它使用开放函数 ["
      (Cit "loh2006" "Löh和Hinze 2006") "] 以配合语义的渐进式呈现.")
   (P "与任何模型一样, 文档演算专注于某些侧面而排除其他侧面. 例如, 具体句法是任何文档语言的一个本质侧面. "
      "然而, 我们的重点在于计算侧面, 所以我们把对句法的讨论推迟到" (Ref "concrete-syntax")
      ". 再如, 我们只把计算建模为插值, 绑定, 条件和循环. 我们相信这些构造抓住了" (Ref "taxonomy")
      "中各语言的核心共性. 但是, 这个决定不可避免地省略了各种我们认为对文档语言设计空间来说是辅助性的特性. "
      "例如, Liquid和Handlebars之类的模板DSL提供了一种访问循环迭代下标的专门设施, "
      "但我们没有将这个特性纳入文档演算.")
   (H3. "字符串演算" #:id "string-calculus")
   (P "一个字符串" (∈ $s $String) "是字符" (∈ $c $Char) "的一个序列, 字符例如有" (Q "x") ", " (Q Γ)
      "或" (Q "&#128196;") ". 我们将给出字符串域中的一系列文档演算" (DS $bull) ".")
   (H4. "字符串字面量" #:id "string-literals")
   (P "第一个层次是字符串字面量演算" (DS $Lit)
      ". 例如, 文本文件 (左) 和字符串字面量 (右) 都是处于这个层次的文档语言的例子:"
      (Code2 "I'm suspicious of \"strings\"."
             "\"I'm suspicious of \\\"strings\\\".\""))
   (P "形式地, " (DS $Lit) "没有计算, 因而具有最简单的语义:"
      (MB (Gram (list (Ap (S^ $Expr $Lit) $e) $::= $s)
                (list (Ap (S^ $Type $Lit) $tau) $::= $String))))
   (H4. "字符串程序" #:id "string-programs")
   (P "下一个层次是字符串程序演算" (DS $Prog)
      ", 它既支持字符串特有的操作 (如拼接), 也支持域通用的操作 (如变量绑定). "
      "这个层次建模了支持字符串的通用编程语言, 例如这个Javascript程序 (左) 和Q程序 (右):"
      (Code2 "// Javascript
let x = \"a\";
x + \"b\" + x"
             "/ Q
x: \"a\"
x, \"b\", x"))
   (P "形式地, " (DS $Prog) "是带有字符串基本类型的System F, 再加上几个与后面的层次有关的特性. "
      "具体说来, 就是字符串拼接, 不动点, 和, 积, 递归类型以及存在类型:"
      (MB (split8 (Txt "变量&nbsp;" $x) (Txt "类型变量&nbsp;" $alpha) (Txt "标签&nbsp;" $ell)))
      (MB (Gram
           (list (Ap (S^ $Expr $Prog) $e) $::=
                 (Alt (S^ $e $Lit) (&+ $e_1 $e_2) (Lam (@ (&: $x $tau)) $e) (Ap $e_1 $e_2) $x
                      (: $fix:bold (@ (&: $x $tau)) $. $e)
                      (Ap (Let $x $e_1) $e_2)))
           (list $ $\|
                 (Alt (cur0 (Rep (@ (&: $ell $e_ell)))) (&dot $e $ell)
                      (Ap $inject:bold $e $at:bold $ell $as:bold $tau)
                      (Ap $case:bold $e (cur0 (Rep (@ (&rArr (app $ell $x) $e_ell)))))))
           (list $ $\|
                 (Alt (Ap (_ $fold:bold $tau) $e) (Ap (_ $unfold:bold $tau) $e)
                      (: Λ $alpha $. $e) (: $e (li0 $tau))
                      (Ap $pack:bold $e $as:bold (Ex $alpha $tau))
                      (Ap $unpack:bold (&= (tu0 $x $alpha) $e_1) $in:bold $e_2)))
           (list (Ap (S^ $Type $Prog) $tau) $::=
                 (Alt (S^ $tau $Lit) (&-> $tau_1 $tau_2)
                      (cur0 (Rep (@ (&: $ell $tau_ell))))
                      (ang0 (Rep (@ (&: $ell $tau_ell))))
                      (Fa $alpha $tau) (Mu $alpha $tau) (Ex $alpha $tau) $alpha)))))
   (P "所有这些特性的静态语义和动态语义都是标准的, 所以我们在附录A.1中提供它们以供参考. "
      "{译注: 翻译所依据的PDF不包含附录, 故本译文也没有附录.} "
      "不过作为一个简单的例子, " (Q "aba") "程序可以写成如下形式:"
      (MB (&->* (Ap (Let $x (Str "a")) (&+ $x (Str "b") $x)) (Str "aba")) "."))
   (P "注意, 并非所有这些特性对于处理字符串来说都是必不可少的, 例如, 递归类型只在表示树形文档时才有用. "
      "但是, 与其将语言定义的这一部分分散到各个层次之中, 我们选择在这里引入所有相关的System F特性. "
      "这使得后面层次的发展能够更专注于纯粹与文档相关的特性.")
   (P "在本文的其余部分, 我们将使用一个假定的标准库, 它由常用的类型和操作构成, 包含以下内容:"
      (MB (Gram
           (list (Ls $tau) $≜
                 (Mu $alpha (ang0 (Alt (&: (Sf "nil") $unit)
                                       (&: (Sf "cons")
                                           (en0 (&: (Sf "hd") $tau) (&: (Sf "tail") $alpha)))))))
           (list (Ap (_ $ell (Mu $alpha $tau)) $e) $≜
                 (Ap (_ $fold:bold (Mu $alpha $tau)) $inject:bold $e $at:bold $ell $as:bold
                     (: $tau (li0 (&-> $alpha (Mu $alpha $tau))))))
           (list $map $: (Fa (&cm $alpha $beta)
                             (&-> (@ (&-> $alpha $beta)) (Ls $alpha) (Ls $beta))))
           (list $flatten $: (Fa $alpha (&-> (Ls (Ls $alpha)) (Ls $alpha))))
           (list $append $: (Fa $alpha (&-> (Ls $alpha) (Ls $alpha) (Ls $alpha))))
           (list $join $: (&-> (Ls $String) $String)))))
   (H4. "字符串模板字面量" #:id "string-template-literals")
   (P "下一个层次是字符串模板字面量演算" (DS $TLit) ". 例如, " (Q "aba")
      "程序可以使用字符串模板字面量写成Javascript (左) 和Python (右) 程序:"
      (Code2 "// Javascript
let x = \"a\";
`${x}b${x}`"
             "# Python
x = \"a\"
f\"{x}b{x}\""))
   (P "字符串模板字面量有各种各样的名称: " (Q "模板字符串") ", " (Q "格式字符串") "和" (Q "插值字符串")
      ". 我们特意使用" (Q "字符串模板" (Em "字面量")) "这一术语, 以区别于" (Q "字符串模板" (Em "程序"))
      ". 模板字面量只支持表达式的位置插值, 而模板程序还支持变量绑定和循环之类的模板层面的特性. "
      "这个区分是有用的, 因为模板字面量和模板程序都能在现实世界的系统中找到.")
   (P "形式地, " (DS $TLit) "中的模板是模板部件的一个列表, 模板部件可以是字面量 (字符串) 或者被插值的表达式. "
      "在表达式中, 模板通过运算符" $strtpl "来调用:"
      (MB (Gram
           (list (Ap (S^ $Template $TLit) $t) $::= (li0 (Rep $p)))
           (list (Ap (S^ $TPart $TLit) $p) $::= (Alt $s $e))
           (list (Ap (S^ $Expr $TLit) $e) $::= (Alt (S^ $e $Prog) (Ap $strtpl $t))))))
   (P "例如, 表达式" (Code "`${x}b${x}`") "会被解析为抽象句法" (Ap $strtpl (li0 $x (Str "b") $x)) ".")
   (P "从根本上说, 模板是为了提供文档程序的一种简洁表示, 而不是为了增加文档语言的表达能力 (在"
      (Cit "felleisen1991" "Felleisen [1991]")
      "所用的意义上). 因此, 我们不直接为模板提供操作语义, 而是提供从模板到底层演算的一个翻译. (我们在"
      (Ref "well-typed") "中提供静态语义.) 更确切地说, 这个翻译被指定为以句法种类" $alpha
      "为索引的一族函数, 形式为" (&: (Ds $dot0 $alpha) (&-> $alpha $Expr)) ".")
   (P "在此, 我们遇到了一个关键的设计问题: " (Em "模板应该如何翻译为项?") " 正如"
      (Ref "scribble") "的Scribble案例研究所述, 去糖的特定选择会影响模板与其他语言特性复合的好坏. "
      "例如, 字符串模板字面量的一种" (Q "直接") "的去糖可能会是这样:"
      (MB (Gram
           (list (DT (li0 $p_1 $..h $p_n)) $=? (&+ (DP $p_1) $..h (DP $p_n)))
           (list (DE (Ap $strtpl $t)) $=? (DT $t)))))
   (P "在这种去糖中, 模板去糖为一个" $String "类型的项, 它由去糖后的模板部件拼接而成, 而运算符" $strtpl
      "只是恒等. 事实上, 对于只支持字符串模板字面量的语言来说, 这种去糖是一种完全有效的语义. "
      "例如, ECMAScript 2024规范 [" (Cit "guo2023" "Guo等 2023")
      ", &sect;13.2.8.6] 为ECMAScript模板字面量描述了一种大致与此相当的求值策略.")
   (P "然而, 这种直接的去糖不容易推广到文档演算的更高层次. 例如, 如果模板部件可以是变量绑定"
      (Set $x $e) ", 那么在这种一般风格的语义之下, 如何对这个绑定去糖并不显然. "
      "又或者, 如果我们想将模板改用于生成字符串的树而非仅仅是字符串, "
      "那么我们就希望去糖不要过早地将模板部件坍缩为单独一个字符串.")
   (P "因此, " (DS $TLit) "的语义经过精心设计, 以支持后面的层次. 该语义由以下去糖给出:"
      (MB (Gram
           (list (DT $nil) $= $nil)
           (list (DT (&cons $p $ps)) $= (&cons (DP $p) (DT $ps)))
           (list (DP $s) $= $s)
           (list (DP $e) $= (DE $e))
           (list (DE (Ap $strtpl $t)) $= (Ap $join (DT $t))))))
   (P "相对于直接的去糖, 这种去糖体现了几个关键的设计决定. 首先, 模板去糖为列表而不是字符串. 其次, 运算符"
      $strtpl "现在负责通过去糖为" $join "来将列表转换为字符串. 第三, 模板的去糖是归纳地定义的, "
      "这为后面的模板部件的去糖提供了访问模板尾部的机会.")
   (P "字符串模板字面量的另一种可能的去糖, 可以仿照PHP的例子, 去糖为作用于一个全局可变缓冲区的带效应的命令. "
      "然而, 模板的纯粹语义避免了" (Ref "php") "所描述的可复合性问题, 因为模板的输出可以, 比如说, "
      "与辅助数据一起结合在单独一个数据结构中. 因此, 我们认为带效应的去糖是一种反模式, "
      "并且只专注于纯粹的去糖.")
   (H4. "字符串模板程序" #:id "string-template-programs")
   (P "字符串域中文档演算的最后一个层次是字符串模板程序演算" (DS $TProg)
      ". 字符串模板字面量减少了拼接字符串和表达式所需的记号. 然而, "
      "复杂的模板常常涉及对包含嵌套模板的表达式进行插值, 这需要额外的内容定界符. "
      "例如, 比较Javascript中的字符串模板字面量 (左) 和Jinja中的字符串模板程序 (右):"
      (Code2 "// Javascript
var l = [1, 2, 3]
```
Examples of addition include:
${
   l.map(n => `* ${n} + 1 = ${n + 1}`)
    .join(\"\\n\")
}
```"
             "{# Jinja #}
{% set l = [1, 2, 3] -%}
Examples of addition include:
{% for n in l -%}
* {{ n }} + 1 = {{ n + 1 }}
{% endfor %}"))
   (P "字符串模板程序 (更常被称为" (Q "模板语言")
      ") 通过将绑定和循环之类的计算提升到模板之中来提供简洁性. 直觉上, 差别在于, 在普通的程序中, "
      "内容从计算中被界定出来, 例如用引号或反引号. 而在模板程序中, 计算从内容中被界定出来, 例如在Jinja中用"
      (Code "{% percents %}") ".")
   (P "形式地, " (DS $TProg) "通过增加对if表达式, set语句和foreach循环的支持来建模这个概念:"
      (MB (&::= (Ap (S^ $TPart $TProg) $p)
                (Alt (S^ $p $TLit) (Set $x $e) (If $e $t_1 $t_2) (Foreach $e $x $t))) "."))
   (P "set语句必须在模板其余部分的上下文中去糖, 所以它的去糖被定义为句法种类" $Template "而非" $TPart
      "上的一个特殊情形:"
      (MB (&= (DT (&cons (@ (Set $x $e)) $ps)) (Ap (Let $x $e) (DT $ps))) "."))
   (P "请注意, 在此" (Em "归纳地") "定义模板的去糖有多么重要, 这样才能允许这类特殊情形, "
      "这与独立地对每个模板部件去糖形成对照.")
   (P $if:bold "和" $foreach "的语义可以在" (DS $TProg)
      "层次上定义; 然而, 我们会推迟到文章域 (" (Ref "article-template-programs")
      ") 才引入它们. 这些模板部件包含嵌套的模板, 因而去糖为嵌套的列表, 这需要一种展平/拼接机制来解除嵌套. "
      "把文章模板程序与字符串模板程序对照起来, 对这些机制的解释会更有启发性.")
   (H3. "文章演算" #:id "article-calculus")
   (P "字符串模板程序是字符串域中文档演算的最高层次. 因此, 我们现在可以用额外的结构来丰富这个域, 继续前进. "
      "结构化文档最常见的形式是" (Em "带属性的标签树") ", 像这样:"
      (MB (&::= (Ap $Node $n)
                (Alt (BText $s) (BNode $s (li0 (Rep (tu0 $s $s))) (Rep $n)))) "."))
   (P "例如, 本文的引言会被建模为这样:"
      (MB (Ap $node:bold
              (tup (Str "section") (li0 (tu0 (Str "id") (Str "intro")))
                   (brac
                    (Lines
                     (: (BNode (Str "header") $nil (li0 (BText (Str "Introduction")))) $cm)
                     (BNode (Str "para") $nil
                            (li0 (BText (Str "We live in a golden age of document languages."))
                                 $..h))))))))
   (P "{译注: 原文中第二个子结点漏掉了右圆括号.}")
   (P "这样的树可以自然地表示许多种类的文档 (例如HTML网站, XML数据结构). 我们关注标签树中表示"
      (Em "文章") "的子集: 由" (Em "块级") "结点 (例如节, 段落) 和" (Em "行内")
      "结点 (例如纯文本, 粗体文本) 构成的树. 更确切地说, 我们将文章定义为遵循以下模式的带属性的标签树:"
      (MB (Gram
           (list (Ap $Article $a) $::= (Rep $b))
           (list (Ap $Block $b) $::=
                 (Alt (BNode (Str "para") $nil $kappa) (BNode (Str "section") $nil $a)))
           (list (Ap $Text $kappa) $::= (Rep $ell))
           (list (Ap $Inline $ell) $::= (Alt (BText $s) (BNode (Str "bold") $nil $kappa))))))
   (P "为简单起见, 这个定义提供了足以建模文章语言中有趣侧面的最小的元素集合, "
      "而排除了一些常见的元素, 如斜体文本和项目列表. 我们会根据需要引入额外的元素和属性, 例如在"
      (Ref "references") "讨论引用时.")
   (P "我们将给出文章域中的一系列文档演算" (DA $bull)
      ", 考察前面讨论过的对字符串进行计算的机制如何能够提升到树上.")
   (H4. "文章字面量" #:id "article-literals")
   (P "文章域中的最低层次是文章字面量演算" (DA $Lit)
      ", 它与字符串字面量演算类似. 这个层次建模了Markdown (左) 和HTML (右) 之类的文档语言:"
      (Code2 "&lt;!-- Markdown -->

Hello [world]!

[world]: https://example.com"
             "&lt;!-- HTML -->
&lt;p>
  Hello
  &lt;a href=\"https://example.com\">world&lt;/a>!
&lt;/p>"))
   (P "形式地, " (DA $Lit) "只由文章字面量" $a "构成:"
      (MB (&::= (A^ $Expr $Lit) $a) "."))
   (P "注意, 即便是Markdown之类的语言也不完全是字面的. 如上面的例子所示, 具名URL这一特性需要解释, "
      "以将具名的引用解析为URL定义. 我们将在" (Ref "references") "进一步讨论如何建模这个特定的侧面.")
   (H4. "文章程序" #:id "article-programs")
   (P "下一个层次是文章程序演算" (DA $Prog) ", 其中的程序通过基础语言中的库来构造文章. "
      "文章API通常要么看起来像Javascript中的命令式部件树 (左), 要么像Elm中作用于列表的函数式组合子 (右):"
      (Code2 "// Javascript
let p = document.createElement(\"p\");
let hello =
  document.createTextNode(\"Hello \");
let world =
  document.createElement(\"strong\");
world.textContent = \"world\";
p.appendChild(hello);
p.appendChild(world);"
             "-- Elm
import Html exposing (text, p, strong)
main = p []
  [ text \"Hello \"
  , strong [] [ text \"world\"]
  ]"))
   (P "形式地, " (DA $Prog) "是" (DS $Prog) "与" (DA $Lit) "的结合:"
      (MB (&::= (Ap (A^ $Expr $Prog) $e) (Alt (S^ $e $Prog) (A^ $e $Lit))) "."))
   (P "我们将" (DA $Prog) "中的文章建模为文本结点与结构结点之和:"
      (MB (Gram
           (list (Ap $tau $struct-node) $≜
                 (en0 (&: $name $String) (&: $attrs (Ls (@ (&c* $String $String))))
                      (&: $children $tau)))
           (list $NodeTy $≜
                 (Mu $alpha (ang0 (Alt (&: $text $String)
                                       (&: $node (Ap (Ls $alpha) $struct-node)))))))))
   (P "注意, " (DA $Prog) "的类型系统有足够的表达力来判定对于某个文档程序" $e "是否有"
      (&vdash $dot0 (&: $e (Ls $NodeTy)))
      ". 然而, 这个类型系统的表达力不足以确定" $e "实际上是一篇文章, 例如, 没有块级结点嵌套在行内结点之中. "
      "这个限制存在于所有现有的文档语言中, 除了Markdown之类的文章字面量语言, "
      "在那里只有树中的文章子集是在句法上可表达的.")
   (H4. "文章模板字面量" #:id "article-template-literals")
   (P "下一个层次是文章模板字面量演算" (DA $TLit) ". 文章模板字面量类似于字符串模板字面量" --
      "它们是一种精炼的文档构造子形式, 支持表达式插值, 但它们求值为文章而不是字符串. "
      "文章模板字面量最常见的形式, 要么是JSX Javascript (左) 中的HTML句法, "
      "要么是Scala 2 (也在左边) 和Visual Basic .NET (右) 中的XML句法:"
      (Code2 "// JSX Javascript and Scala 2
var items =
  Array(\"Milk\", \"Eggs\", \"Cheese\");
&lt;article>
  &lt;p>Today I am going shopping for:&lt;/p>
  &lt;ul>
    {items.map(item =>
      &lt;li>&lt;p>{item}&lt;/p>&lt;/li>)}
  &lt;/ul>
&lt;/article>"
             "' VB.NET
Dim items() =
  {\"Milk\", \"Eggs\", \"Cheese\"}
&lt;article>
  &lt;p>Today I am going shopping for:&lt;/p>
  &lt;ul>
    &lt;%= From item in items
        Select &lt;li>
          &lt;p>&lt;%= item %>&lt;/p>
        &lt;/li> %>
  &lt;/ul>
&lt;/article>"))
   (P "请注意, 这些句法之所以代表模板, 部分是因为标签内的所有文本都是没有定界的, 这与"
      (Ref "article-programs") "中的例子形成对照.")
   (P "形式地, 鉴于我们先前的精心准备, " (DA $TLit) "的语义相当简单. 在" (Ref "string-template-literals")
      ", 我们定义了" $Template "和" $TPart "以建模" (DS $TLit)
      "中的字符串模板. 我们将复用这些特性, 为树结点加入一种新的模板部件, 并为文章加入一种新的模板表达式:"
      (MB (Gram
           (list (Ap (A^ $Expr $TLit) $e) $::= (Alt (A^ $e $Prog) (S^ $e $TLit) (Ap $treetpl $t)))
           (list (Ap (A^ $TPart $TLit) $p) $::=
                 (Alt (S^ $p $TLit) (BNode $s (li0 (Rep (tu0 $s $e))) $t)))))
      (MB (Gram
           (list (DE (Ap $treetpl $t)) $= (Ds $t $Template $NodeTy))
           (list (Ds $s $TPart $NodeTy) $= (TextC $NodeTy $s))
           (list (Ds (BNode $s $at $t) $TPart $NodeTy) $=
                 (Ap (_ $node $NodeTy)
                     (en0 (&: $name $s) (&: $attrs (li0 (Rep (tu0 $s (DE $e)))))
                          (&: $children (DT $t))))))))
   (P "例如, 以下表达式求值为一篇文章, 它包含单独一个段落, 其文本为" (Q "Hello " (B "World")) ":"
      (MB (Ap (Let $x (Str "World")) $treetpl
              (li0 (BNode (Str "para") $nil
                          (li0 (Str "Hello") (BNode (Str "bold") $nil (li0 $x)))))) ".")
      "{译注: 原文末尾漏掉了一个右方括号.}")
   (P "关键的想法是, " (Ap $strtpl $t) "应当去糖为一个" $String "类型的表达式, 这又依赖于"
      (Ds $t $Template $String) "去糖为一个" (Ls $String) "类型的表达式. 对于树模板, 我们想要"
      (Ap $treetpl $t) "去糖为一个" (Ls $NodeTy) "类型的表达式, 这又依赖于" (Ds $t $Template $NodeTy)
      "去糖为一个" (Ls $NodeTy) "类型的表达式. 因此, " $strtpl "和" $treetpl "的去糖有两个关键的差别:")
   (Ul
    (Li $strtpl "的去糖将模板包裹在一个" $join "中, 而" $treetpl "的去糖则不这样做.")
    (Li $strtpl "的去糖让字符串字面量模板部件去糖为" $String "类型的项, 而在" $treetpl
        "之中, 同样的部件去糖为" $NodeTy "类型的项."))
   (P "为了实现后一个细节, 我们将去糖函数修改为上下文感知的, 用上标记作" (^ (: $llp $dot0 $rrp) $tau)
      ", 表示模板应当去糖为一个包含" $tau "类型元素的列表. " $treetpl "的去糖进入" $NodeTy
      "上下文, 在没有明确写出的地方, 假定这个上下文会一直传递下去. 类似地, " $strtpl "的去糖进入"
      $String "上下文, 其中字符串字面量依照以下规则去糖:"
      (MB (&= (Ds $s $TPart $String) $s) "."))
   (H4. "文章模板程序" #:id "article-template-programs")
   (P "最后一个层次是文章模板程序演算" (DA $TProg) ", 即带有if表达式, set语句和foreach循环的文章模板. "
      "例子包括Typst (左) 和Svelte Javascript (右):"
      (Code2 "// Typst
#let items = (\"Milk\", \"Eggs\", \"Cheese\")

Today I am going shopping for:

#for item in items [
  - #item
]"
             "// Svelte Javascript
&lt;script>
  let items = [\"Milk\", \"Eggs\", \"Cheese\"];
&lt;/script>
&lt;article>
  &lt;p>Today I am going shopping for:&lt;/p>
  &lt;ul>
    {#each items as item}
      &lt;li>&lt;p>{item}&lt;/p>&lt;/li>
    {/each}
  &lt;/ul>
&lt;/article>"))
   (P "形式地, " (DA $TProg)
      "不需要额外的特性, 可以通过将字符串演算的最后一个层次与文章演算的前一个层次复合来生成:"
      (MB (&::= (Ap (A^ $Expr $TProg) $e) (Alt (A^ $e $TLit) (S^ $e $TProg))) "."))
   (P "例如, 购物清单程序可以表达为以下模板 (设想文章域已用项目列表和列表项加以丰富):"
      (MB (Ap $treetpl
              (brac
               (Lines
                (: (Set $items (li0 (Str "Milk") (Str "Eggs") (Str "Cheese"))) $cm)
                (: (BNode (Str "para") $nil (li0 (BText (Str "Today I am going shopping for")))) $cm)
                (BNode (Str "list") $nil
                       (li0 (Foreach $items $item
                                     (li0 (BNode (Str "item") $nil (li0 $item)))))))))))
   (P "现在我们有了足够的参照点, 可以回到最初在" (Ref "string-template-programs") "提出的问题: "
      $foreach "和" $if:bold "的语义是什么? 问题的症结在于, 这些构造包含嵌套的模板, 这影响了由模板去糖而来的项的"
      (Em "维数") ". 为了解释这一点, 考虑将" $foreach "简单地去糖为" $map ":"
      (MB (&=? (DP (Foreach $e $x $t)) (Ap $map (@ (Lam $x (DT $t))) (DE $e))) "."))
   (P "然后考虑示例的树模板在这个简单去糖之下的行为. 特别地, 请注意这个部分:"
      (MB (Tab "center left"
               (list $ (DP (BNode (Str "list") $nil
                                  (li0 (Foreach $items $item
                                                (li0 (BNode (Str "item") $nil (li0 $item))))))))
               (list $= (BNode (Str "list") $nil
                               (li0 (Ap $map
                                        (@ (Lam $item (li0 (BNode (Str "item") $nil (li0 $item)))))
                                        $items))))
               (list $->* (BNode (Str "list") $nil
                                 (li0 (li0 (li0 (BNode (Str "item") $nil (li0 (Str "Milk"))))
                                           $..h)))))))
   (P "注意, " (Q "list") "结点的子结点列表是3维的! 这显然不符合" (Ref "article-calculus")
      "开头所给出的文章模式. 任何带有" $foreach "循环的文档语言都必须以某种方式将结点列表展平到一维; "
      "关键的设计问题是, 这应当在流水线中的何处发生. 在现有的语言中可以找到几种不同的途径:")
   (P (Em "用命令式的模板语义避免嵌套的结点列表.")
      " 例如, Svelte会将购物清单程序翻译为132行Javascript. "
      "这个翻译的一部分是一个以命令式的方式构造DOM的函数, 像这样:"
      (CodeB "insert(target, article, anchor);
append(article, p);
append(article, t1);
append(article, ul);

for (let i = 0; i &lt; each_blocks.length; i += 1) {
    each_blocks[i].m(ul, null);
}"))
   (P "虽然这种翻译避免了列表维数的问题, 但使用命令式的模板语义可能会造成" (Ref "php")
      "针对PHP所描述的那些问题. 就Svelte而言, 一个限制是模板不能嵌套在表达式之中. "
      "例如, 这个程序不是有效的Svelte:"
      (CodeB "&lt;ul>
  {items.map(item => &lt;li>&lt;p>{item}&lt;/p>&lt;/li>)}
&lt;/ul>"))
   (P (Em "用反引用拼接避免嵌套的结点列表.")
      " 准引用是一种模板语言, 其中可以使用反引用拼接运算符来降低列表的维数. "
      "例如, 购物清单可以用Clojure和Hiccup库 ("
      (Href "https://weavejester.github.io/hiccup/" "weavejester.github.io") ") 写成这样 (注意反引用拼接"
      (Code "~@") "):"
      (CodeB "(def items [\"Eggs\", \"Milk\", \"Cheese\"])
(def item-lis (map #(h/html [:li [:p %]]) items))
(eval `(h/html [:ul ~@item-lis]))"))
   (P "在" (DA $TProg) "中, 这种策略通过引入模板部件" $splice "来建模反引用拼接:"
      (MB (&::= (Ap (A^ $TPart $TProg) $p) (Alt (A^ $p $TLit) (S^ $p $TProg) (Ap $splice $e))) ",")
      (MB (&= (DT (&cons (@ (Ap $splice $e)) $ps)) (Ap $append (DE $e) (DT $ps))) "."))
   (P "与set语句一样, " $splice "在上下文中去糖, 即把被拼接的头部表达式" $append
      "到去糖后的模板尾部之前. 于是, " $foreach "和" $if:bold "可以去糖为拼接:"
      (MB (Tab "center left"
               (list $ (Ds (&cons (@ (Foreach $e $x $t)) $ps) $Template $NodeTy))
               (list $= (DT (&cons (@ (Ap $splice $flatten
                                          (@ (Ap $map (@ (Lam $x (DT $t))) (DE $e)))))
                                   $ps)))
               (list $ (Ds (&cons (@ (If $e $t_1 $t_2)) $ps) $Template $NodeTy))
               (list $= (DT (&cons (@ (Ap $splice (If (DE $e) (DT $t_1) (DT $t_2)))) $ps))))))
   (P "因为这个去糖生成了另一个模板 (没有" $foreach "或" $if:bold ", 但有" $splice
      "), 所以必须递归地调用去糖函数. 我们在" (Ref "well-typed")
      "证明这个去糖 (对于良类型的输入) 产生良类型的项.")
   (P (Em "允许嵌套的结点列表作为文档IR, 随后再展平IR.")
      " 例如, Scribble, Typst, React和ScalaTags ("
      (Href "https://com-lihaoyi.github.io/scalatags/" "com-lihaoyi.github.io/scalatags")
      ") 之类的文档系统提供了一种允许任意层嵌套的文档IR. 在文档程序被解释为IR中的一个值之后, "
      "一个访问者会扫过每个结点, 并递归地展平所有的结点列表.")
   (P "在" (DA $TProg) "中, 可以通过引入" (Em "片段")
      "这一概念来建模这种策略, 片段是文档内容的任意嵌套的列表:"
      (MB (Gram
           (list (Ap $tau $fragment) $≜
                 (Mu $alpha (ang0 (Alt (&: $base $tau) (&: $children (Ls $alpha))))))
           (list $FNode $≜
                 (Mu $alpha (ang0 (Alt (&: $text $String)
                                       (&: $node (Ap $alpha $fragment $struct-node))))))
           (list $NodeFrag $≜ (Ap $FNode $fragment)))))
   (P "于是, " $foreach "和" $if:bold "的去糖可以遵循先前描述的" (Q "简单")
      "去糖, 外加一些额外的构造子以构建具有适当类型的项:"
      (MB (&::= (Ap (A^ $Expr $TProg) $e) (Alt $..h (Ap $fragtpl $t))) ",")
      (let ((ch (_ $children $NodeFrag))
            (ba (_ $base $NodeFrag)))
        (MB (Eqs
             (list (DE (Ap $fragtpl $t)) $=
                   (Ap $elim-frags (@ (Ap ch (Ds $t $Template $NodeFrag)))))
             (list (Ds $s $TPart $NodeFrag) $= (Ap ba (@ (TextC $FNode $s))))
             (list (Ds (BNode $s $at $t) $TPart $NodeFrag) $=
                   (Ap ba (@ (NodeC $FNode $s $at (DT $t)))))
             (list (Ds (Foreach $e $x $t) $TPart $NodeFrag) $=
                   (Ap ch (@ (Ap $map (@ (Lam $x (Ap ch (DT $t)))) (DE $e)))))
             (list (Ds (If $e $t_1 $t_2) $TPart $NodeFrag) $=
                   (Ap ch (@ (If (DE $e) (DT $t_1) (DT $t_2)))))))))
   (P "{译注: 原文在" $foreach "一行的末尾写作" $e ", 对照先前的简单去糖, 应为" (DE $e) ".} "
      "值得注意的是, 在动态类型的语言中, 这种语义会更简单, 因为嵌套的列表可以用标准的列表类型来表达, "
      "而不需要专门定制的片段类型, 于是所有的片段构造子都可以省去.")
   (P "在这种语义之下, 模板" $t "应当去糖为一个" $NodeFrag "类型的项. 为了展平片段, 我们引入一个函数"
      (&: $elim-frags (&-> $NodeFrag (Ls $NodeTy))) ":"
      (let ((ch (_ $children $NodeFrag))
            (ba (_ $base $NodeFrag)))
        (MB (Eqs
             (list (Ap $elim-frags (@ (Ap ba (@ (TextC $FNode $s))))) $= (li0 (TextC $NodeTy $s)))
             (list (Ap $elim-frags (@ (Ap ba (@ (NodeC $FNode $s $at $f))))) $=
                   (li0 (NodeC $NodeTy $s $at (Ap $elim-frags $f))))
             (list (Ap $elim-frags (@ (Ap ch $l))) $=
                   (Ap $flatten (@ (Ap $map $elim-frags $l))))))))
   (P "拼接和片段这两种策略都是以函数式的方式处理模板维数问题的合理途径. "
      "在实践中应当使用哪一种, 归根结底是品味问题. 从语言设计者的视角来看, "
      "反引用拼接策略似乎在直觉上更干净 (没有杂乱的中间表示), 不过从文档作者的视角来看, "
      "片段策略似乎更好 (不必操心如何得到恰好正确的拼接组合).")
   (P "还要注意, 这些策略中的任何一种都会避免" (Ref "scribble")
      "所描述的Scribble丢弃元素的问题. 关键的想法是, 模板去糖为列表, 而在System F中, "
      "字符串或结点的列表不可能被误当作表达式的序列 (不同于Racket及其" (Q "隐式的" (Code "begin"))
      "). 与" (Ref "scribble") "中的程序等价的" (DA $TProg) "程序会产生预期的输出.")
   (H2. "扩展文档演算" #:id "extending")
   (P (Ref "calculus") "描述了文档演算的语义, 并论证了它建模了流行文档语言的特性. "
      "接下来的两章展示文档演算如何能够为描述更高层次的文档特性以及推理文档程序提供基础. "
      "在本章中, 我们以三个有趣的文档特性来扩展文档演算: 引用, 再造林和响应性. "
      "每个特性都需要对语言的语义作非平凡的改动" --
      "引用需要分阶段计算 (" (Ref "references") "), 再造林需要对文档结构的全局分析 ("
      (Ref "reforestation") "), 而响应性需要一个复杂的运行时 (" (Ref "reactivity")
      "). 我们还在补充材料中为每个特性提供了OCaml实现 (注意, 这些实现是浅嵌入的, 以避免System F的冗长).")
   (H3. "引用" #:id "references")
   (P "文档语言的一个常见特性是支持结点上的标识符, 这些标识符可以在文档的其他地方被引用. 具体说来, "
      "我们考虑文章模式的一个扩展, 其中节可以具有字符串标识符, 而ref元素可以引用一个节:"
      (MB (Gram
           (list (Ap $Block $b) $::=
                 (Alt $..h (BNode (Str "section") (li0 (tu0 (Str "id") $s)) $a)))
           (list (Ap $Inline $ell) $::=
                 (Alt $..h (BNode (Str "ref") (li0 (tu0 (Str "target") $s)) $nil))))))
   (P "预期的语义与TeX相当, 即对节的引用所显示的内容应当是被引用的节的编号. "
      "这个特性带来了两个挑战: 检查无效的引用, 以及计算引用的内容.")
   (H4. "引用的有效性" #:id "reference-validity")
   (P "正如" (Ref "article-programs") "所暗示的, 在思考文档程序时, 有多种有效性的概念. 例如, "
      "一种形式的有效性是输入的良类型性: 如果" (&vdash $dot0 (&: $e (Ls $NodeTy))) ", 那么文档表达式"
      $e "是有效的. 另一种形式的有效性是输出的良形性: 如果" (&->* $e $v) "并且" (∈ $v $Article)
      ", 那么文档表达式" $e "是有效的. 在现实中, 有效性有时意味着可解析性: Markdown的CommonMark规范 ["
      (Cit "macfarlane2021" "MacFarlane 2021") "] 声称" (Q "任何字符序列都是有效的CommonMark文档") ".")
   (P "随着文档域被额外的结构所丰富, 良形性不再是文档有效性的充分标准. 就引用而言, "
      "如果一篇文章引用了未知的标识符, 那么它就不是有效的, 这类似于自由变量. 因此, "
      "我们需要通过一个辅助判断来建模有效性, 它刻画了文档在其句法结构之外是否有效.")
   (P "形式地, 我们首先通过构造一个标识符上下文来建模引用的有效性:"
      (MB (split16 (&≜ $IdCtxt (Ls (@ (: $String (Mo "&lowast;") (Ls $int))))) (&: Δ $IdCtxt)) ".")
      "这个上下文将标识符映射到节号. 我们通过以下函数来构造" Δ ":"
      (MB (&: (_ $sids-at-depth $alpha)
              (&-> (Ls $int) $alpha (: $IdCtxt (Mo "&lowast;") (Ls $int)))) "."))
   (P "处理节的关键情形如下:"
      (MB (Lines
           (: (Ap (_ $sids-at-depth $NodeTy) (@ (&cons $k $ks))
                  (@ (NodeC $NodeTy (Str "section")
                            (li0 (tu0 (Str "id") $id:it) $..h) $children:it)))
              $=)
           (Ind 2 (Let (tu0 Δ $wild)
                       (Ap (_ $sids-at-depth (Ls $NodeTy)) (@ (&cons $1 $k $ks)) $children:it)))
           (Ind 2 (Let (&prime Δ) (&cons (tu0 $id:it (&cons $k $ks)) Δ)))
           (Ind 2 (tu0 (&prime Δ) (&cons (@ (&+ $k $1)) $ks)))))
      "{译注: 原文第一行的" (&cons $k $ks) "写作" (&cons $k (Rep $k)) ", 与下文不符.}")
   (P "在这个情形中, 给定当前的节编号" (&cons $k $ks)
      ", 分析节的子结点时, 会在栈上放置一个新的子节计数器. "
      "标识符上下文以当前节的ID更新, 而节号则递增.")
   (P "令" (&= (app $sids $n) (&dot (appl $sids-at-depth $n (li0 $1)) $0))
      ". {译注: 此处两个参数的次序与上面的类型相反, 原文如此.} 然后我们可以定义一个有效性判断"
      (&vdash Δ (Valid $dot0)) ", 其中文章" $a "是有效的, 如果" (&vdash (app $sids $a) (Valid $a))
      ". 两条有代表性的推理规则如下:"
      (MB (split16
           (&rule (&vdash Δ (Valid $b_1)) $..c (&vdash Δ (Valid $b_n))
                  (&vdash Δ (Valid (li0 $b_1 $..h $b_n))))
           (&rule (∈ $s (app $dom Δ))
                  (&vdash Δ (Valid (NodeC $NodeTy (Str "ref")
                                          (li0 (tu0 (Str "target") $s)) $nil)))))))
   (P "完整的有效性判断在OCaml实现中提供.")
   (P "在文档中表示引用, 与在深嵌入的语言中表示绑定子有几分相似 ["
      (Cit "cave2012" "Cave和Pientka 2012") "; " (Cit "licata2009" "Licata和Harper 2009")
      "], 并且理论上可以用类似的技术来处理. 一个重要的差别是, 在文档中, "
      "标识符和引用都可以放置在文档的任何地方; 引用结构不像词法作用域的变量那样是严格层次化的.")
   (H4. "引用的内容" #:id "reference-content")
   (P "值得注意的是, 有效性判断必须分两个阶段来表达" -- "一个阶段收集标识符的上下文 ("
      (app $sids $a) "), 另一个阶段在该上下文中检查有效性 (" (&vdash Δ (Valid $a))
      "). 类似地, 引用的内容也必须分两个阶段生成. 例如, 在LaTeX中, 本文档中对下一节的引用, 比如"
      (Code "\\ref{sec:reforesting}") ", 会被替换为文本" (Q (Href "#reforestation" "4.2"))
      ". 这个操作是非局部的, 因为文档语言无法在引用点知道一个向前引用的节号. "
      "大多数文档语言通过对文档的第二遍扫描来完成这个任务, 例如LaTeX在第一遍时生成的" (Code ".aux")
      "文件, 它随后在第二遍时被渲染.")
   (P "我们在文档演算中如下建模引用内容的生成. 设" (&vdash $dot0 (&: $e (Ls $NodeTy))) "且" (&->* $e $v)
      ". 然后我们计算最终文档" (&= (&prime $v) (app $render-refs $v)) ", 其中"
      (&: (_ $replace-refs $alpha) (&-> $IdCtxt $alpha $alpha))
      "是文章上的一个访问者, 其关键情形如下:"
      (MB (Lines
           (: (Ap (_ $replace-refs $NodeTy) (@ (&: Δ $IdCtxt))
                  (@ (&: (NodeC $NodeTy (Str "ref") (li0 (tu0 (Str "target") $id:it)) $nil) $NodeTy)))
              $=)
           (Ind 2 (TextC $NodeTy (@ (Ap $number->string (: Δ (li0 $id:it))))))
           (&= (Ap $render-refs (@ (&: $d $NodeTy)))
               (Ap $replace-refs (@ (Ap $sids $d)) $d))))
      "{译注: 原文第一行中, 结点的三个分量之后还多出了一个" Δ ", 应为笔误.}")
   (P "更宽泛地说, 这个扩展反映了对文档进行计算的一个关键侧面: "
      "文档程序输出的有效性和内容可以是程序的全局性质, 这需要与之相称的非局部计算特性.")
   (H3. "再造林" #:id "reforestation")
   (P "文档中非局部计算的另一个实例是" (Em "再造林")
      ". 在一些文章文档语言中, 程序员所表达的文档结构常常与最终生成的文档结构大不相同. 例如, "
      "Typst, Scribble和Markdown之类的语言不要求将段落明确地包裹在" (Code "&lt;p>")
      "之类的标签中; 相反, 段落是根据换行推断出来的. 另一种常见的操作是, 允许程序员线性地书写各节, "
      "然后通过对成对的标题之间的内容进行分组来重建节的层次结构.")
   (P "在带有再造林的文档语言中, 用户编写一个模板程序, 它最初被求值为一棵" (Q "原始")
      "文档树, 这棵树不是句法上有效的文章, 但其中的所有表达式都已归约为值. 然后, 第二遍处理通过分析输入的全局文档结构, 将原始文档"
      (Q "再造林") "为句法上有效的文章. 例如, Scribble中的函数" (Code "decode") " ["
      (Cit "flatt2009" "Flatt等 2009") ", p. 113] 就实现了这一功能.")
   (P "为了在文章演算中建模再造林, 我们为再造林的树模板加入一个原语" $flowtpl
      ", 它去糖为一个包裹在对" $reforest "函数的调用中的树模板:"
      (MB (Gram
           (list (Ap (A^ $Expr $TProg) $e) $::= (Alt $..h (Ap $flowtpl $t)))
           (list (DE (Ap $flowtpl $t)) $= (Ap $reforest (DE (Ap $treetpl $t)) $nil)))))
   (P "关键的细节是" (&: $reforest (&-> (Ls $NodeTy) (Ls $NodeTy) (Ls $NodeTy)))
      "的实现. 具体细节因语言而异, 不过我们可以为" (DA $TProg)
      "实现一个简单的例子, 它将行内元素收集到段落之中. 函数" $reforest "遍历结点的列表" (Rep $n)
      ", 并带有当前段落的一个累加器" $par ". 当遇到列表末尾, 双换行 (如Markdown中那样) 或块级结点时, "
      "它输出段落. 例如, 左边的文档会被再造林为右边的文档:"
      (let ((T (lambda (s) (TextC $NodeTy (Str s)))))
        (MB (split16
             (brac (Lines (: (T "Hello") $cm)
                          (: (T "World") $cm)
                          (: (T "\\n\\n") $cm)
                          (: (NodeC $NodeTy (Str "figure") $nil (li0 $..h)) $cm)
                          (T "Post-figure")))
             (brac (Lines (: (NodeC $NodeTy (Str "para") $nil (li0 (T "Hello") (T "World"))) $cm)
                          (: (NodeC $NodeTy (Str "figure") $nil (li0 $..h)) $cm)
                          (NodeC $NodeTy (Str "para") $nil (li0 (T "Post-figure")))))))))
   (P $reforest "的确切定义如下:"
      (let ((para (NodeC $NodeTy (Str "para") $nil (Ap $rev $par))))
        (MB (Gram
             (list (Ap $reforest $nil $par) $= (li0 para))
             (list (Ap $reforest (@ (&cons (@ (TextC $NodeTy (Str "\\n\\n"))) $ns)) $par) $=
                   (&cons (@ para) (Ap $reforest $ns $nil)))
             (list (Ap $reforest (@ (&cons (@ (TextC $NodeTy $s)) $ns)) $par) $=
                   (Ap $reforest $ns (@ (&cons (TextC $NodeTy $s) $par))))
             (list (Ap $reforest (@ (&cons (NodeC $NodeTy $s $at $ns_c) $ns)) $par) $=
                   (Cases
                    (list (Lines (: para $cons)
                                 (Ind 1 (NodeC $NodeTy $s $at (Ap $reforest $ns_c $nil)) $cons)
                                 (Ind 1 (Ap $reforest $ns $nil)))
                          (Txt "若&nbsp;" (Ap $is-block $s)))
                    (list (Ap $reforest $ns (@ (&cons (NodeC $NodeTy $s $at $ns_c) $par)))
                          (Txt "否则")))))))
      "{译注: 原文第二个等式的左边漏掉了包裹列表参数的圆括号, 最后一行的" $ns_c "写作" (It "cs") ".}")
   (P "再造林再次展示了文档计算如何需要对文档全局结构的分析, 例如将连续的元素累积成组. " $reforest
      "函数的正确性条件是, 它必须生成一个遵循" $Article "模式的有效文档. 这个条件一般假定输入的" (Ls $NodeTy)
      "也遵循某种中间模式, 以此作为前置条件. 例如, 上面的实现假定输入已经是有效的, 并且不会, 比如说, "
      "在行内结点之中包含块级结点. 更激进的实现可以尝试修复无效的文档, 例如通过对无效的结点嵌套重新排序. "
      "但在实践中, 文档修复最常在解析期间而不是更晚的阶段进行, HTML和Markdown就是如此.")
   (H3. "响应性" #:id "reactivity")
   (P "现代文档, 尤其是浏览器中的文档, 可以对定时器或用户输入之类的信号作出" (Em "响应")
      ". 这样的响应包括动画, 交互式小部件和可探索的解释. 许多新近开发的文档语言都关注响应性, 正如我们在"
      (Ref "reactive-systems") "所讨论的. 因此, 在文档演算之内建模响应性会是有价值的. "
      "这个模型使我们能够推理响应性如何与引用之类的特性交互, 我们将在" (Ref "composing") "讨论这一点.")
   (P "我们通过融合两个流行的UI框架的思想来建模响应性. 首先, 我们像Elm ["
      (Cit "czaplicki2013" "Czaplicki和Chong 2013")
      "] 那样采用面向UI的函数式响应式编程, 也就是通过信号进行的纯函数式状态管理. "
      "对于UI中的文档子集来说, FRP是一种合适的范式, 而它的纯函数式性质也很适合我们的纯函数式演算. "
      "其次, 我们像React那样采用UI组件, 也就是将模型和视图封装到单独一个对象之中. "
      "大多数现有的响应式文档语言都使用组件 (Elm除外), 所以我们在模型中反映了这一事实.")
   (P "响应式模型的核心是组件, 实例和结点的类型:"
      (MB (Gram
           (list (Ap (tu0 $tau_props $tau_state) $component) $≜
                 (curb (Lines
                        (: (&: $init (&-> $tau_props $tau_state)) $cm)
                        (: (&: $update (&-> (&c* $Signal $tau_state) $tau_state)) $cm)
                        (&: $view (&-> $tau_state $ReactNode)))))
           (list $instance $≜
                 (Ex (&cm $tau_props $tau_state)
                     (curb (Lines
                            (: (&: $id $InstId) $cm)
                            (: (&: $com (Ap (tu0 $tau_props $tau_state) $component)) $cm)
                            (: (&: $props $tau_props) $cm)
                            (: (&: $state $tau_state) $cm)
                            (&: $node $ReactNode)))))
           (list $ReactNode $≜
                 (Mu $alpha (ang0 (Alt (&: $text $String)
                                       (&: $node (Ap (Ls $alpha) $struct-node))
                                       (&: $inst $instance))))))))
   (P "组件由一个" $init "函数描述, 它将属性转换为初始状态. " $update
      "函数处理一个信号 (为简单起见, 我们只假定" (&= $Signal $String) "), 并返回更新后的状态. " $view
      "函数为给定的状态返回一个响应式结点.")
   (P "实例是组件的一个特定的具体化. 它在内部维护一个局部状态和一个子视图, 以及一个由函数"
      (&: $gen-id (&-> $unit $InstId)) "生成的唯一ID. 组件由以下函数实例化:"
      (MB (Lines
           (&≜ $instantiate
               (: Λ (&cm $tau_props $tau_state) $.
                  (Lam (@ (&: $com:it (Ap (tu0 $tau_props $tau_state) $component)))
                       (: $lambda (@ (&: $props:it $tau_props)) $.))))
           (Ind 2 (Let $state:it (Ap (&dot $com:it $init) $props:it)))
           (Ind 2 (Let $node:it (Ap (&dot $com:it $view) $state:it)))
           (Ind 2 (Ap $pack:bold
                      (en0 (&: $id (Ap $gen-id $unit)) $com:it $props:it $state:it $node:it)
                      $as:bold $instance)))))
   (P "最后, 响应式结点" $ReactNode "是带有一个额外的实例情形的" $NodeTy
      ". 为了将实例整合到模板之中, 我们加入表达式" $reacttpl "和模板部件" $component:bold ":"
      (MB (Gram
           (list (Ap (A^ $Expr $TProg) $e) $::= (Alt $..h (Ap $reacttpl $t)))
           (list (Ap $TPart $p) $::= (Alt $..h (Ap $component:bold $e_1 $e_2)))
           (list (DE (Ap $reacttpl $t)) $= (Ds $t $Template $ReactNode))
           (list (Ds (Ap $component:bold $e_1 $e_2) $TPart $ReactNode) $=
                 (Ap $inst:R (@ (Ap $instantiate $e_1 $e_2)))))))
   (P "例如, 以下文档使用了一个计数器组件, 每次点击该组件时, 它都会向一个字符串追加内容:"
      (MB (Lines
           (Ap $let:bold
               (&= (&: $counter (Ap (tu0 $String (&c* $String $String)) $component))
                   (curb (Lines
                          (: (&: $init (Lam $p (tu0 $p (Str "")))) $cm)
                          (: (&: $update
                                 (Lam $e (Lam (tu0 $p $s)
                                              (If (&= $e (Str "click"))
                                                  (tu0 $p (&+ $p $s)) (tu0 $p $s)))))
                             $cm)
                          (&: $view (Lam (tu0 $wild $s) (TextC $NodeTy $s))))))
               $in:bold)
           (Ap $reacttpl
               (li0 (Str "The number of clicks is")
                    (Ap $component:bold $counter (Str "|")))))))
   (P "为了使文档具有响应性, 我们必须为它提供一个运行时. 该运行时由两个函数构成:")
   (Ul
    (Li (&: $doc-step (&-> (Ap (tu0 $InstId $Signal) $map) $ReactNode $ReactNode))
        "接受一个响应式文档和针对各个实例的信号集合, 并用信号更新每个组件的状态.")
    (Li (&: $doc-view (&-> $ReactNode $NodeTy))
        "将实例结点替换为它们的子结点, 创建出要显示的最终文章."))
   (P "从初始的响应式文档程序" $d_0 "开始, 运行时以下面的模式迭代地生成视图和步进:")
   fig:runtime
   (P "{译注: 原文图中第三个文档也写作" (_ $d $1) ", 应为笔误.}")
   (P "步进函数对于实例的关键情形如下:"
      (MB (Lines
           (: (Ap $doc-step (@ (&: $signals (Ap (tu0 $InstId $Signal) $map)))
                  (@ (&: (Ap $inst:R $inst:it) $ReactNode)))
              $=)
           (Ind 2 (Ap $if:bold (&!in (&dot $inst:it $id) $signals) $then:bold $inst:R
                      (cur0 (Ap $inst:it $with:bold
                                (&= $node (Ap $doc-step $signals (&dot $inst:it $node)))))
                      $else:bold))
           (Ind 2 (Let (&prime $state:it)
                       (Ap (&dot $inst:it $com $update)
                           (@ (: $signals (li0 (&dot $inst:it $id))))
                           (&dot $inst:it $state))))
           (Ind 2 (Let (&prime $node:it)
                       (Ap (&dot $inst:it $com $view) (&prime $state:it))))
           (Ind 2 (Let (&Prime $node:it)
                       (Ap $reconcile $signals (&dot $inst:it $node) (&prime $node:it))))
           (Ind 2 (Ap $inst:R
                      (cur0 (Ap $inst:it $with:bold
                                (&\; (&prime $state:it) (&Prime $node:it))))))))
      "{译注: 原文倒数第二行的" (&dot $inst:it $node) "写作未绑定的" $node:it ", 最后一行的"
      (&Prime $node:it) "写作未绑定的" (&Prime $children:it) ".}")
   (P "当实例接收到一个信号时, " $update "函数生成新的状态, " $view
      "函数生成新的视图. 然而, 简单地返回新视图会抹除子实例中包含的所有状态. 因此, 我们必须"
      (Em "调和") "旧视图与新视图, 这由" $reconcile "函数来表达. 其关键情形如下:"
      (MB (&= (Ap $reconcile $signals (@ (Ap $inst:R $i)) (@ (Ap $inst:R (&prime $i))))
              (Cases
               (list (Ap $doc-step $signals (@ (Ap $inst:R $i)))
                     (Txt "若&nbsp;"
                          (&conj (&= (&dot $i $com) (&dot (&prime $i) $com))
                                 (&= (&dot $i $props) (&dot (&prime $i) $props)))))
               (list (Ap $inst:R (&prime $i)) (Txt "否则"))))))
   (P "如果一个实例具有与之前相同的组件和属性 {原注: 注意, 因为" $i "和" (&prime $i)
      "是存在类型的, 所以比较它们的字段并非天然就是类型安全的. "
      "运行时必须提供某种方式, 以首先确定两个实例是否具有相同的类型.}, "
      "那么调和会保留它的状态, 并递归地步进该实例. 否则, 返回新的实例.")
   (P "最后, 视图函数从结点树中消去所有实例, 其关键情形如下:"
      (MB (&= (Ap $doc-view (@ (Ap $inst:R $i))) (Ap $doc-view (&dot $i $node))) "."))
   (P "这个运行时系统足以建模一门Elm/React式的响应式文档语言, 包括每个组件各自的状态以及状态更新时的调和. "
      "我们在" (Ref "composing") "提供一个对这个系统进行形式推理的例子.")
   (H2. "用文档演算进行推理" #:id "reasoning")
   (P "最后, 我们通过推理文档程序的语义, 来展示文档演算作为一种" (Em "形式")
      "基础 (而不只是作为一种概念基础) 的价值. 具体说来, 我们证明两个定理: 首先, "
      "我们证明模板去糖总是产生具有正确类型的项 (" (Ref "well-typed")
      "). 其次, 我们展示如何设计一种可证明为正确的实现策略, 以高效地复合引用与响应性 ("
      (Ref "composing") ").")
   (H3. "模板去糖为良类型的项" #:id "well-typed" #:switch? #f)
   (P "我们希望能够说, 按照某种衡量标准, 我们对模板的特定去糖是" (Q "正确") "的. 例如, "
      (Ref "article-template-programs") "中" $foreach "的去糖既涉及" $splice "也涉及" $flatten --
      "如果这个去糖省略了其中任一构造, 我们就应当无法证明某个正确性定理.")
   (P "这样的一个定理是" (Em "模板去糖为良类型的项") "这一陈述. 具体说来, 带糖的表达式" (Ap $treetpl $t)
      "应当去糖为类型为" (Ls $NodeTy) "的表达式. 带糖的表达式" (Ap $strtpl $t) "应当去糖为类型为"
      $String "的表达式. 当然, 去糖后的模板项只有在正确使用时才是良类型的. "
      "例如, 程序不能对错误类型的表达式进行插值, 或者使用未绑定的变量. 也就是说: "
      "良类型的输入使得模板去糖为良类型的项.")
   (P "为了刻画这些想法, 我们扩展类型系统以描述模板的类型. 模板的定型判断由它们的去糖系统地构造出来, "
      "大致遵循" (Cit "pombrio2018" "Pombrio和Krishnamurthi [2018]") "所发展的" (Q "类型复糖")
      "方法. 为了处理模板去糖依赖于上下文这一事实, 我们向定型上下文中加入一种新的事实, "
      "它指明当前的模板上下文:"
      (MB (&::= Γ (Alt $..h (Tpl $tau))) "."))
   (P "于是, 模板的定型规则如下:"
      (Rules
       (Rl "T-StrTpl" (&vdash Γ (&: (Ap $strtpl $t) $String))
           (&vdash (Ctx (Tpl $String)) (&: $t (Ls $String))))
       (Rl "T-TreeTpl" (&vdash Γ (&: (Ap $treetpl $t) (Ls $NodeTy)))
           (&vdash (Ctx (Tpl $NodeTy)) (&: $t (Ls $NodeTy))))
       (Rl "T-NilTpl" (&vdash (Ctx (Tpl $tau)) (&: $nil (Ls $tau)))))
      (Rules
       (Rl "T-ConsTpl" (&vdash (Ctx (Tpl $tau)) (&: (@ (&cons $p $ps)) (Ls $tau)))
           (&vdash (Ctx (Tpl $tau)) (&: $p $tau))
           (&vdash (Ctx (Tpl $tau)) (&: $ps (Ls $tau))))
       (Rl "TP-Str" (&vdash (Ctx (Tpl $tau)) (&: $s $tau)))
       (Rl "TP-Node"
           (&vdash (Ctx (Tpl $tau)) (&: (BNode $s (li0 (Rep (tu0 $s_i $e_i))) $t) $tau))
           (&vdash (Ctx (Tpl $tau)) (&: $t (Ls $tau)))
           (Fa $i (&vdash Γ (&: $e_i $String)))))
      (Rules
       (Rl "TP-Set" (&vdash (Ctx (Tpl $tau)) (&: (@ (&cons (Set $x $e) $ps)) (Ls $tau)))
           (&vdash Γ (&: $e $tau_e))
           (&vdash (Ctx (Tpl $tau) (&: $x $tau_e)) (&: $ps (Ls $tau))))
       (Rl "TP-Splice" (&vdash (Ctx (Tpl $tau)) (&: (@ (&cons (Ap $splice $e) $ps)) (Ls $tau)))
           (&vdash Γ (&: $e (Ls $tau)))
           (&vdash (Ctx (Tpl $tau)) (&: $ps (Ls $tau)))))
      (Rules
       (Rl "TP-Foreach"
           (&vdash (Ctx (Tpl $tau)) (&: (@ (&cons (Foreach $e $x $t) $ps)) (Ls $tau)))
           (split8 (&vdash Γ (&: $e (Ls $tau_e)))
                   (&vdash (Ctx (Tpl $tau) (&: $x $tau_e)) (&: $t (Ls $tau))))
           (&vdash (Ctx (Tpl $tau)) (&: $ps (Ls $tau))))
       (Rl "TP-If"
           (&vdash (Ctx (Tpl $tau)) (&: (@ (&cons (If $e $t_1 $t_2) $ps)) (Ls $tau)))
           (split8 (&vdash Γ (&: $e $bool))
                   (&vdash (Ctx (Tpl $tau)) (&: $t_1 (Ls $tau))))
           (split8 (&vdash (Ctx (Tpl $tau)) (&: $t_2 (Ls $tau)))
                   (&vdash (Ctx (Tpl $tau)) (&: $ps (Ls $tau)))))))
   (P "一般而言, 对于某个元素类型" $tau ", 所有的模板都去糖为类型为" (Ls $tau)
      "的项. 每种模板部件的规则列出了整个模板是良类型的条件. 例如, " $foreach "是良类型的, 如果输入" $e
      "是一个列表, 如果嵌套的模板" $t "在绑定" $x "之下是良类型的, 并且如果尾部" $ps
      "是良类型的. 如果规则表述正确, 那么以下定理应当成立:")
   ((Theorem #:id "desugaring-preserves-types")
    (B "[去糖保持类型]") " 令" (∈ $e (A^ $Expr $TProg)) ". 如果" (&vdash Γ (&: $e $tau)) ", 那么"
    (&vdash Γ (&: (DE $e) $tau)) ".")
   (P "我们在附录A.2中给出对" (&vdash Γ (&: $e $tau))
      "的推导进行归纳的完整证明, 不过在这里我们可以提供其中一个情形的直觉, 仍然专注于" $foreach
      ". 回忆" $treetpl "中" $foreach "的去糖:"
      (let ((fm (Ap $flatten (@ (Ap $map (@ (Lam $x (DT $t))) (DE $e))))))
        (MB (Gram
             (list (Ds (&cons (@ (Foreach $e $x $t)) $ps) $Template $NodeTy) $=
                   (DT (&cons (@ (Ap $splice fm)) $ps)))
             (list $ $= (Ap $append (@ fm) (DT $ps)))))))
   (P "由归纳假设, 我们可以假定:"
      (MB (split16 (&vdash Γ (&: (DE $e) (Ls $tau_e)))
                   (&vdash (Ctx (&: $x $tau_e)) (&: (DT $t) (Ls $tau)))
                   (&vdash Γ (&: (DT $ps) (Ls $tau)))) ".")
      "于是, 去糖后的项的类型可以用标准的方式系统地推导出来. " $map "项的类型为" (Ls (Ls $tau)) ". 因此, "
      $flatten "项的类型为" (Ls $tau) ". 因此, " $append "项的类型为" (Ls $tau)
      ". 我们得出结论, 带糖的项与去糖后的项具有相同的类型.")
   (H3. "正确地复合引用与响应性" #:id "composing" #:switch? #f)
   (P "正如" (Ref "react") "的React案例研究所示, 要将高效的响应性与节引用之类的文档特性正确地复合起来, "
      "需要仔细的思考. 引用的内容是文档的一个全局性质, 它取决于节的数目和每个节标签的位置. "
      "这种全局计算在概念上与响应性相冲突, 后者倾向于将计算局部化到各个组件, "
      "而这些组件并不知晓它们的兄弟组件或父组件.")
   (P "复合这些扩展的一种简单途径是, 对每个响应式地生成的文档进行后处理. 简单的响应式运行时看起来像这样:")
   fig:simple
   (P "{译注: 原文本图和下图中的" (_ $v $2) "都写作" (_ $v $1) ", 应为笔误.}")
   (P "然而, 这种策略毫无必要地低效. 例如, 先前在" (Ref "reactivity")
      "描述的计数器组件永远不会影响节的次序, 因而永远不会影响引用的内容. " $IdCtxt "类型的" Δ "可以在"
      $a_0 "上计算一次, 然后复用于所有后续的计算, 或者至少复用到" Δ
      "失效为止. 例如, 如果上下文在第一步之后被保留, 并在第二步失效, 那么这样的策略看起来会像这样:")
   fig:incr
   (P "这两种策略可以形式化为函数" $simple "和" $incr ", 它们接受给定的文章" $a_i "并产生最终的文章"
      (Sub^ $a $i) ". 它们的语义如下:"
      (MB (Gram
           (list (app $simple $a_i) $= (app $render-refs $a_i))
           (list (_^ Δ $i $incr) $=
                 (Cases
                  (list (app $sids $a_i)
                        (Txt "若&nbsp;" (&disj (&= $i $0) (appl $dirty $v_i-1 $v_i))))
                  (list (_^ Δ $i-1 $incr) (Txt "否则"))))
           (list (app $incr $a_i) $= (appl $replace-refs $a_i (_^ Δ $i $incr))))))
   (P "函数" $dirty "是决定在给定的一步是否应当重新计算" Δ "的关键逻辑. 在考虑" $dirty
      "的具体实现之前, 我们可以首先明确表述这个优化的正确性条件: 对于所有的输入, "
      "增量策略都应当产生与朴素策略等价的文档. 形式地:")
   ((Theorem #:id "incremental-correctness")
    (B "[节引用的增量策略的正确性]") " 令" (∈ $e (A^ $Expr $TProg)) ", 其中"
    (&vdash $dot0 (&: $e $ReactNode)) ". 令" (&->* $e $v_0) ". 令" (∈ $i $NN) "且"
    (&= $v_i (app (^ $doc-step $i) $v_0)) ". 令" (&= $a_i (app $doc-view $v_i)) ". 那么"
    (&= (app $simple $a_i) (app $incr $a_i)) ".")
   (P "这个定理归结为如下的引理: 如果节的ID从一个文档到下一个文档发生了改变, 那么" $dirty
      "总是为真, 或者形式地:")
   ((Lemma #:id "dirty-catches")
    (B "[dirty函数总能捕获节编号的改变]")
    (MB (&==> (&!= (app $sids $a_i-1) (app $sids $a_i)) (appl $dirty $v_i-1 $v_i)) "."))
   (P "例如, " $dirty "的一种简单实现可以认识到, 文档结构只会因组件而改变. 在这种实现中, " $dirty
      "仅当某个组件的子结点在步进之前或之后包含节时才返回真. 设我们有一个函数"
      (&: $descendents (&-> $ReactNode (Ap $String $set)))
      ", 它返回输入的后代结点的类型. 那么" $dirty "如下:"
      (let ((I0 (_ $inst:it $i-1))
            (I1 (_ $inst:it $i)))
        (MB (Lines
             (: (appl $dirty (Ap $inst:R I0) (Ap $inst:R I1)) $=)
             (Ind 2 (∈ (Str "section")
                       (@ (&union (Ap $descendents (&dot I0 $node))
                                  (Ap $descendents (&dot I1 $node))))))
             (Ind 2 $disj (appl $dirty (&dot I0 $node) (&dot I1 $node)))))))
   (P "在附录A.2中, 我们给出了定理如何归结为引理的证明, 以及对于" $dirty
      "的这个特定定义的引理的证明. 更宽泛地说, 重点在于, 这个定理展示了文档演算如何为推理诸如"
      "全局的文档依赖如何与局部的响应式计算复合之类的侧面提供基础.")
   (H2. "相关工作" #:id "related")
   (P "这项工作的推动力在于, 事实上, 几乎没有什么工作尝试从计算的视角为文档语言提供形式基础. "
      "对Scribe语言的一个非形式的描述 [" (Cit "reid1980" "Reid 1980") "] 于43年前发表在POPL上. "
      (I "The TeXbook") " [" (Cit "knuth1986" "Knuth和Bibby 1986")
      "] 给出了TeX的一份相当精确的规范, 但它主要关心的是解析和渲染" --
      "而不太关心居于中间的计算. Scribble的@-句法 [" (Cit "flatt2009" "Flatt等 2009")
      "] 是良定义的, 但它的元理论则不然, 这在一定程度上导致了" (Ref "scribble")
      "中那样的问题. 在形式化PHP之类带有模板的语言的努力 ["
      (Cit "filaretti2014" "Filaretti和Maffeis 2014")
      "] 中, 模板通常只是更大项目中的一个小脚注, 而不是研究的中心焦点.")
   (P "在本章的其余部分, 我们专注于理解我们在本文中建模的实用系统. 自20世纪60年代"
      (Q "世界上只有几十个人知道如何排版数学公式") " [" (Cit "knuth1996" "Knuth 1996")
      "] 以来, 文档语言已经走过了很长的路. 20世纪大多数关于文档语言的学术研究, "
      "都专注于文档图形侧面的词汇和抽象 (" (Ref "markup-systems")
      "). 这类工作如今大体上以网页浏览器渲染引擎不断增长的复杂性的形式延续着. "
      "20世纪90年代见证了用模板生成字符串的语言的爆发 (" (Ref "string-template-systems")
      "). 在新千年中, 文档语言的研究将焦点转移到了更接近本文核心的侧面, 即使用计算来生成文章 ("
      (Ref "article-template-systems")
      "). 如今, 内容与计算之间最复杂的交互可以在响应式文档系统中找到 (" (Ref "reactive-systems") ").")
   (H3. "标记系统" #:id "markup-systems")
   (P (Q "标记语言") "作为对文档进行标记的编程语言有着悠久的历史, "
      "这些文档在纸上呈现 (字面意义上通过打印, 或比喻意义上在PDF中), 或在浏览器中呈现. "
      (Cit "coombs1987" "Coombs等 [1987]") "发展了一种早期的标记理论, 它将" (Q "过程性标记")
      ", 即低层次的图形命令, 与" (Q "描述性标记") ", 即文档的高层次结构化, 区分开来. 描述性标记后来被称为"
      (Q "内容对象的有序层次结构") " [" (Cit "derose1997" "DeRose等 1997") "], 它构成了SGML ["
      (Cit "goldfarb1990" "Goldfarb 1990") "] 和HyTime [" (Cit "newcomb1991" "Newcomb等 1991")
      "] 之类系统的基础, 这些系统后来又启发了HTML和XML. " (Ref "article-calculus")
      "所定义的文档演算的文章域是描述性标记的一个模型, 而描述性标记是当今所用文档语言的主导模型. "
      "(值得注意的例外是TeX, 它求值为过程性标记, 但使用" (Q "环境") "来尝试模拟描述性标记的体验.)")
   (P "早期的标记系统对计算的支持相对原始. Scribe系统 [" (Cit "reid1980" "Reid 1980")
      "] 只支持由一个固定的格式属性集合复合而成的自定义环境. 这一传统在现代标记语言中得到了延续. Markdown ["
      (Cit "macfarlane2021" "MacFarlane 2021") "], AsciiDoc (" (Href "https://asciidoc.org/" "asciidoc.org")
      "), reStructuredText (" (Href "https://docutils.sourceforge.io/rst.html" "docutils.sourceforge.io")
      "), Markdoc (" (Href "https://markdoc.dev/" "markdoc.dev") ") 和Pandoc ("
      (Href "https://pandoc.org/" "pandoc.org")
      ") 之类的语言都几乎没有对任何类似于计算的东西的原生支持. 这些语言至多具有解析引用, "
      "或者对外部配置文件中定义的全局变量进行文本代换的能力.")
   (P "一个例外是TeX, 它有一个强大的宏系统. 值得注意的是, " (I "The TeXbook") " ["
      (Cit "knuth1986" "Knuth和Bibby 1986")
      "] 的27章中只有1章关乎宏, 这反映了TeX在其诞生之时要兼顾多少任务. 后来的计算性标记系统, 例如Typst ["
      (Cit "madje2022" "Mädje 2022") "], 则在计算与渲染之间体现出了程度高得多的关注点分离.")
   (H3. "字符串模板系统" #:id "string-template-systems")
   (P "C预处理器和M4处理器 [" (Cit "kernighan1977" "Kernighan和Ritchie 1977")
      "] 之类不卫生的宏系统, 可以被视为模板系统的始祖 (我们在文档演算中称之为" (Em "字符串模板程序")
      "). 格式字符串 (即" (Em "字符串模板字面量") ") 也可以追溯到最早的编程语言, 例如COBOL中的"
      (Code "PICTURE") "子句, Fortran中的" (Code "WRITE") "命令, 以及Algol 68中的" (Code "printf")
      "函数. 字符串中的变量插值可以在几种早期的shell语言中找到, 后来又被Perl和Tcl采纳. "
      "模板之中的if语句和for循环由PHP推广开来, 它主要使用这些设施来生成HTML字符串. 然而, "
      "PHP是当今唯一一门 (据我们所知) 内置支持字符串模板程序的广泛使用的通用编程语言" --
      "在其他语言中, 这样的特性通常通过领域特定语言来表达, 例如用于Python的Jinja ("
      (Href "https://jinja.palletsprojects.com/" "jinja.palletsprojects.com")
      "), 用于Javascript的Handlebars (" (Href "https://handlebarsjs.com/" "handlebarsjs.com")
      "), 或用于Ruby的Liquid (" (Href "https://shopify.github.io/liquid/" "shopify.github.io/liquid") ").")
   (P "正如" (Ref "php") "的PHP案例研究所讨论的, 使用字符串模板程序来生成文章字面量可能容易出错. "
      "这一观察促使" (Cit "parr2004" "Parr [2004]")
      "给出了字符串模板字面量最早的形式模型之一. Parr的模型大致等价于文档演算的" (DS $TLit)
      "层次. Parr的目标是推理模板语言的可计算性 (以证明一门受限的模板语言不是图灵完全的), "
      "而我们的目标是为种类繁多的模板特性提供一个简洁的模型.")
   (H3. "文章模板系统" #:id "article-template-systems")
   (P "随着XML和HTML的流行, 许多语言和库被开发出来, 以提供创建和分析树形文档的更好方式. XDuce ["
      (Cit "hosoya2003" "Hosoya和Pierce 2003") "], XML Schema ["
      (Cit "simeon2003" "Siméon和Wadler 2003") "] 和" $CC "Duce [" (Cit "benzaken2003" "Benzaken等 2003")
      "] 提供了对XML文档的带类型处理, 其重点在于将特定领域的XML模式编码到类型系统之中. Java的JWIG扩展 ["
      (Cit "christensen2003" "Christensen等 2003")
      "] 支持带洞的XML模板, 以解决通过字符串来生成结构化文档的问题. " (Q "句法安全")
      "的字符串模板引擎被设计来确保所生成的字符串匹配某个模式 [" (Cit "arnoldus2007" "Arnoldus等 2007")
      "; " (Cit "heidenreich2009" "Heidenreich等 2009")
      "]. Scala甚至在发布之初就支持XML模板字面量, 尽管对XML的支持后来已被弃用.")
   (P "元编程系统与文章模板系统有许多相似之处; 程序是树, 而文章也是树. 正如"
      (Ref "article-template-programs") "所述, 现代Lisp中的HTML库允许使用准引用来生成HTML. "
      "为了减少在嵌入Lisp的文章之中书写字符串内容的冗长, Skribe的Sk-表达式 ["
      (Cit "gallesio2005" "Gallesio和Serrano 2005") "] 和Scribble的@-表达式 ["
      (Cit "flatt2009" "Flatt等 2009")
      "] 提供了简洁的文章模板. 我们提供静态类型模板的目标, 也与带类型的元编程系统有所重叠, 例如MetaML ["
      (Cit "taha1997" "Taha和Sheard 1997") "], Template Haskell ["
      (Cit "sheard2002" "Sheard和Jones 2002") "] 以及Scala宏 [" (Cit "burmako2013" "Burmako 2013")
      "], 这里只是列举了众多系统中几个值得注意的.")
   (P "一些文章模板系统的目标是静态地检查文档的有效性, 即结点树匹配给定的文档模式. XDuce和" $CC
      "Duce就是专门为此目的设计的, 它们支持以正则树的语言作为类型. "
      (Code "type-of-html") " (" (Href "https://github.com/knupfer/type-of-html" "knupfer/type-of-html")
      ") 之类的Haskell库展示了特定的模式 (如HTML) 如何能够编码到通用语言的具有足够表达力的类型系统之中. "
      "我们的目标是以尽可能简单的方式将模板整合到System F之中, 所以文档演算只检查较弱的良形性性质.")
   (H3. "响应式文章模板系统" #:id "reactive-systems")
   (P "尽管人们对XML模板的兴趣后来已经减退, 对HTML模板的兴趣却急剧增长, "
      "尤其集中于描述响应式HTML文档的模板. 近年来出现了许多用于编写响应式文章的新语言: Idyll ["
      (Cit "conlen2018" "Conlen和Heer 2018") "], MDX (" (Href "https://mdxjs.com/" "mdxjs.com")
      "), Observable (" (Href "https://observablehq.com/" "observablehq.com") ") 以及Living Papers ("
      (Href "https://github.com/uwdata/living-papers/" "uwdata/living-papers")
      "). 特别地, 最初由React (" (Href "https://reactjs.com/" "reactjs.com")
      ") 的开发者创建的Javascript的JSX扩展, 如今已在Javascript生态系统中被广泛采纳. Vue ("
      (Href "https://vuejs.org/" "vuejs.org") ") 和SolidJS (" (Href "https://solidjs.com/" "solidjs.com")
      ") 之类的框架使用JSX, 而Svelte (" (Href "https://svelte.dev/" "svelte.dev") ") 使用一种类似JSX的句法.")
   (P "值得注意的是, 这些响应式JS框架都提供了将JSX转化为原生Javascript的实质上不同的去糖. "
      (Ref "reactivity") "所提供的去糖与React的最为相似, 其中去糖是直接的, 而大部分工作由运行时完成. "
      "然而, Svelte之类较新的框架为了提高效率, 采用了复杂得多的去糖. "
      "Svelte静态地分析其模板的数据依赖, 以确定组件何时应当对状态变化作出响应, "
      "从而避免了动态依赖分析的开销. 这一趋势为未来的PL研究提供了沃土, 这些研究可以建立在文档演算的基础之上. "
      "仅举一例, Svelte的依赖分析是严重不可靠的, 因为它对字段或别名不敏感 (参见: "
      (Href "https://svelte.dev/tutorial/updating-arrays-and-objects" "svelte.dev")
      "). 未来的文档语言将需要坚实的理论基础, 以正确地分析复杂的模板并对其去糖.")
   (H2. "讨论" #:id "discussion")
   (P "本文给出了文档演算, 它是关于模板如何将内容与计算穿插起来以产生字符串和文章的一个形式模型. "
      "我们这项工作的近期目标是提供一个形式模型, 它可以支撑对文档语言的任何理论研究. "
      "文档语言长期以来一直是一个实践繁多而理论却只是心照不宣的主题, 尤其是在计算/内容的边界方面.")
   (P "我们这项工作的长期目标是为文档语言的设计者提供概念上的清晰性. "
      "我们希望文档演算的词汇和语义能够指引未来的设计 (本文源于作者们自己设计一门文档语言的工作). "
      "最后, 我们讨论对文档语言设计者来说可付诸行动的要点 (" (Ref "implications")
      "), 然后讨论本文没有处理的一个主要挑战: 具体句法 (" (Ref "concrete-syntax") ").")
   (H3. "对语言设计者的启示" #:id "implications")
   (P (Ref "taxonomy") "中的分类为谈论文档语言的设计空间提供了一套高层次的词汇. "
      "文档语言的设计者应当问: 对于他们的使用情境, 哪种域和哪些构造子最为合适? 就构造子而言, "
      "配上一门富有表达力的表达式语言, 模板字面量可以相当强大. 但是, 一门表达式有限的命令式语言很可能会需要模板程序, "
      "否则模板DSL就太受限制了.")
   (P "就域而言, 语言设计者应当意识到, 为字符串和为文章设计模板并不需要完全不同的特性. "
      "一门共享的模板语言可以跨两个域使用; 该语言只需要在每种域的上下文中具有调用模板的不同句法 (即字符串模板"
      $strtpl "与树模板" $treetpl ").")
   (P (Ref "string-calculus") "和" (Ref "article-calculus")
      "中的语义为模板去糖提供了一种可能的实现策略. 出于PHP案例研究 (" (Ref "php")
      ") 所讨论的原因, 我们强烈推荐纯粹的策略而非不纯的策略. 我们推荐一种允许词法作用域, "
      "并且不需要单一全局上下文的变量绑定去糖 (" (Ref "string-template-literals")
      "). 我们还建议仔细考虑每个模板特性所产生的列表的维数, 以避免维数不匹配, 例如通过提供拼接/准引用特性 ("
      (Ref "article-template-programs") ").")
   (P "设计者应当意识到, 将表达式归约为值不太可能是文档生成流水线中的最后一步 (" (Ref "extending")
      "). 节编号 (" (Ref "references") ") 和再造林 (" (Ref "reforestation")
      ") 之类的全局处理应当在归约后的" (Q "原始") "文档上执行. 这些处理与响应性 (" (Ref "reactivity")
      ") 有着微妙的交互. 我们在" (Ref "composing") "提供了一个例子, 说明这些各自独立的关注点如何能够复合.")
   (H3. "面向语言用户的具体句法" #:id "concrete-syntax")
   (P "具体句法在编程语言研究中并不是一个常见的关注点, 在那里人们假定它可以通过标准的解析技术来处理. "
      "但是, 具体句法对于文档语言来说是" (Em "本质的")
      ", 更甚于大多数其他种类的编程语言 (与面向新手的语言或紧凑的DSL相当). "
      "文档语言的根本效用取决于它在句法上的便利性. 大多数作者不会想要仅仅在" (DA $Prog)
      "层次上写作, 像这样:"
      (CodeB "[text(\"We live in a \"), bold(text(\"golden age\")), text(\" of documents.\")]"))
   (P "在这个意义上, 本文的副标题是故意不准确的: lambda并不是终极文档. 正如Olin Shivers所写的, "
      (Q "lambda并不是一个普遍充分的值构造子") ", 对于构造文档来说也是如此. 为此, "
      "未来关于文档语言的工作应当研究在直觉性, 容错性和系统性之间进行权衡的句法的设计.")
   (P "例如, Markdown的句法被设计得相当符合直觉并且最大限度地容错, 其代价则是系统性. 以"
      (Cit "macfarlane2018" "MacFarlane [2018]")
      "中的一个例子来说, Markdown对于解析与段落相邻的列表没有一致的策略. "
      "取决于列表编号是否等于1, 会出现不同的行为, 如这个Markdown程序 (左) "
      "及其依据CommonMark的HTML输出 (右) 所示:"
      (Code2 "A paragraph
1. A list

Another paragraph
2. Another list"
             "&lt;p>A paragraph&lt;/p>
&lt;ol>&lt;li>A list&lt;/li>&lt;/ol>
&lt;p>Another paragraph
2. Another list&lt;/p>"))
   (P "更一般地说, Markdown的广泛采纳表明了人们对简洁的文档句法的强烈渴望. 然而, "
      "作者们也想要计算来简化复杂文档的编写, LaTeX的经久不衰以及" (Q "Markdown++")
      "后继语言的激增都是明证. 如何两全其美, 这是一个开放的问题" --
      "既有对人友好的, 简洁的句法, 又有有原则的, 强大的语义. "
      "现在显然是时候重新审视过去的语言所积累下来的设计决定, 从而为一个有更好文档的未来奠定基础了.")
   (H2 "数据可用性声明")
   (P "本文档的工件的存档版本托管于Zenodo [" (Cit "crichton2023" "Crichton和Krishnamurthi 2023")
      "]. 工件的最新版本托管于GitHub ("
      (Href "https://github.com/cognitive-engineering-lab/document-calculus"
            "cognitive-engineering-lab/document-calculus") ").")
   (H2 "致谢")
   (P "这项工作部分地得到了Amazon的一笔捐赠以及美国NSF的资助 (资助号2319014). "
      "我们感谢众多为影响了我们工作的文档语言付出过努力的人.")
   (H2 "参考文献")
   (Bib
    (list "arnoldus2007" "Jeroen Arnoldus, Jeanot Bijpost, and Mark van den Brand. 2007. "
          "Repleo: A Syntax-Safe Template Engine. In " (I "GPCE '07") ", 25&ndash;32. "
          (Doi "10.1145/1289971.1289977"))
    (list "benzaken2003" "Véronique Benzaken, Giuseppe Castagna, and Alain Frisch. 2003. "
          "CDuce: An XML-Centric General-Purpose Language. In " (I "ICFP '03") ", 51&ndash;63. "
          (Doi "10.1145/944705.944711"))
    (list "bock2020" "Alexander Asp Bock, Thomas Bøgholm, Peter Sestoft, Bent Thomsen, and "
          "Lone Leth Thomsen. 2020. On the semantics for spreadsheets with sheet-defined functions. "
          (I "J. Comput. Lang.") " 57 (2020), 100960.")
    (list "burmako2013" "Eugene Burmako. 2013. Scala Macros: Let Our Powers Combine! On How Rich "
          "Syntax and Static Types Work with Metaprogramming. In " (I "SCALA '13")
          ", Article 3, 10 pages. " (Doi "10.1145/2489837.2489840"))
    (list "cave2012" "Andrew Cave and Brigitte Pientka. 2012. Programming with Binders and Indexed "
          "Data-Types. In " (I "POPL '12") ", 413&ndash;424. " (Doi "10.1145/2103656.2103705"))
    (list "christensen2003" "Aske Simon Christensen, Anders Møller, and Michael I. Schwartzbach. 2003. "
          "Extending Java for High-Level Web Service Construction. "
          (I "ACM Trans. Program. Lang. Syst.") " 25, 6 (nov 2003), 814&ndash;875. "
          (Doi "10.1145/945885.945890"))
    (list "conlen2018" "Matthew Conlen and Jeffrey Heer. 2018. Idyll: A Markup Language for Authoring "
          "and Publishing Interactive Articles on the Web. In " (I "UIST '18") ", 977&ndash;989. "
          (Doi "10.1145/3242587.3242600"))
    (list "coombs1987" "James H. Coombs, Allen H. Renear, and Steven J. DeRose. 1987. Markup Systems "
          "and the Future of Scholarly Text Processing. " (I "Commun. ACM")
          " 30, 11 (nov 1987), 933&ndash;947. " (Doi "10.1145/32206.32209"))
    (list "crichton2023" "Will Crichton and Shriram Krishnamurthi. 2023. "
          "Artifact for &quot;A Core Calculus for Documents&quot;. " (Doi "10.5281/zenodo.8409115"))
    (list "czaplicki2013" "Evan Czaplicki and Stephen Chong. 2013. Asynchronous Functional Reactive "
          "Programming for GUIs. In " (I "PLDI '13") ", 411&ndash;422. " (Doi "10.1145/2491956.2462161"))
    (list "derose1997" "Steven J. DeRose, David G. Durand, Elli Mylonas, and Allen H. Renear. 1997. "
          "What is Text, Really? " (I "SIGDOC Asterisk J. Comput. Doc.")
          " 21, 3 (aug 1997), 1&ndash;24. " (Doi "10.1145/264842.264843"))
    (list "felleisen1991" "Matthias Felleisen. 1991. On the expressive power of programming languages. "
          (I "Science of Computer Programming") " 17, 1 (1991), 35&ndash;75. "
          (Doi "10.1016/0167-6423(91)90036-W"))
    (list "filaretti2014" "Daniele Filaretti and Sergio Maffeis. 2014. An Executable Formal Semantics "
          "of PHP. In " (I "ECOOP 2014 &ndash; Object-Oriented Programming")
          ", Richard Jones (Ed.). Springer Berlin Heidelberg, Berlin, Heidelberg, 567&ndash;592.")
    (list "flatt2009" "Matthew Flatt, Eli Barzilay, and Robert Bruce Findler. 2009. Scribble: Closing "
          "the Book on Ad Hoc Documentation Tools. In " (I "ICFP '09") ", 109&ndash;120. "
          (Doi "10.1145/1596550.1596569"))
    (list "gallesio2005" "Erick Gallesio and Manuel Serrano. 2005. Skribe: a functional authoring "
          "language. " (I "Journal of Functional Programming") " 15, 5 (2005), 751&ndash;770. "
          (Doi "10.1017/S0956796805005575"))
    (list "goldfarb1990" "Charles F Goldfarb. 1990. " (I "The SGML handbook")
          ". Vol. 10. Oxford University Press, Oxford, UK.")
    (list "guo2023" "Shu-yu Guo, Michael Ficarra, and Kevin Gibbons. 2023. ECMAScript 2024 Language "
          "Specification. " (Href "https://tc39.es/ecma262/" "https://tc39.es/ecma262/") ".")
    (list "heidenreich2009" "Florian Heidenreich, Jendrik Johannes, Mirko Seifert, Christian Wende, "
          "and Marcel Böhme. 2009. Generating Safe Template Languages. In " (I "GPCE '09")
          ", 99&ndash;108. " (Doi "10.1145/1621607.1621624"))
    (list "hosoya2003" "Haruo Hosoya and Benjamin C. Pierce. 2003. XDuce: A Statically Typed XML "
          "Processing Language. " (I "ACM Trans. Internet Technol.")
          " 3, 2 (may 2003), 117&ndash;148. " (Doi "10.1145/767193.767195"))
    (list "kernighan1977" "Brian W. Kernighan and Dennis M. Ritchie. 1977. The M4 Macro Processor.")
    (list "knuth1996" "Donald E. Knuth. 1996. Digital Typography. (1996). "
          "Commemorative lecture of the Kyoto Prize.")
    (list "knuth1986" "Donald E. Knuth and Duane Bibby. 1986. " (I "The TeXbook")
          ". Addison-Wesley, Boston, Massachusetts, USA.")
    (list "licata2009" "Daniel R. Licata and Robert Harper. 2009. A Universe of Binding and "
          "Computation. In " (I "ICFP '09") ", 123&ndash;134. " (Doi "10.1145/1596550.1596571"))
    (list "loh2006" "Andres Löh and Ralf Hinze. 2006. Open Data Types and Open Functions. In "
          (I "PPDP '06") ", 133&ndash;144. " (Doi "10.1145/1140335.1140352"))
    (list "macfarlane2018" "John MacFarlane. 2018. Beyond Markdown. "
          (Href "https://johnmacfarlane.net/beyond-markdown.html"
                "https://johnmacfarlane.net/beyond-markdown.html") ".")
    (list "macfarlane2021" "John MacFarlane. 2021. CommonMark Spec Version 0.30. "
          (Href "https://spec.commonmark.org/0.30/" "https://spec.commonmark.org/0.30/") ".")
    (list "madje2022" "Laurenz Mädje. 2022. "
          (I "Typst: A Programmable Markup Language for Typesetting")
          ". Master's thesis. Technical University of Berlin, Berlin, Germany.")
    (list "mccarthy2022" "Jay McCarthy. 2022. Web Applications in Racket. "
          (Href "https://docs.racket-lang.org/web-server/" "https://docs.racket-lang.org/web-server/") ".")
    (list "newcomb1991" "Steven R. Newcomb, Neill A. Kipp, and Victoria T. Newcomb. 1991. The "
          "&ldquo;HyTime&rdquo;: Hypermedia/Time-Based Document Structuring Language. "
          (I "Commun. ACM") " 34, 11 (nov 1991), 67&ndash;83. " (Doi "10.1145/125490.125495"))
    (list "parr2004" "Terence John Parr. 2004. Enforcing Strict Model-View Separation in Template "
          "Engines. In " (I "WWW '04") ", 224&ndash;233. " (Doi "10.1145/988672.988703"))
    (list "pombrio2018" "Justin Pombrio and Shriram Krishnamurthi. 2018. Inferring Type Rules for "
          "Syntactic Sugar. In " (I "PLDI 2018") ", 812&ndash;825. " (Doi "10.1145/3192366.3192398"))
    (list "reid1980" "Brian K. Reid. 1980. A High-Level Approach to Computer Document Formatting. In "
          (I "POPL '80") ", 24&ndash;31. " (Doi "10.1145/567446.567449"))
    (list "sheard2002" "Tim Sheard and Simon Peyton Jones. 2002. Template Meta-Programming for "
          "Haskell. In " (I "Haskell '02") ", 1&ndash;16. " (Doi "10.1145/581690.581691"))
    (list "simeon2003" "Jérôme Siméon and Philip Wadler. 2003. The Essence of XML. In "
          (I "POPL '03") ", 1&ndash;13. " (Doi "10.1145/604131.604132"))
    (list "taha1997" "Walid Taha and Tim Sheard. 1997. Multi-Stage Programming with Explicit "
          "Annotations. In " (I "PEPM '97") ", 203&ndash;217. " (Doi "10.1145/258993.259019")))
   )))
