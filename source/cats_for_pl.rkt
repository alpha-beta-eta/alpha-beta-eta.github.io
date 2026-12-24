#lang racket
(provide cats_for_pl.html)
(require "cats_for_pl_defs.rkt"
         "cats_for_pl_p1.rkt" "cats_for_pl_p2.rkt" "cats_for_pl_p3.rkt"
         "cats_for_pl_p4.rkt" "cats_for_pl_p5.rkt" "cats_for_pl_p6.rkt"
         "cats_for_pl_p7.rkt" "cats_for_pl_p8.rkt" "cats_for_pl_p9.rkt"
         "cats_for_pl_p10.rkt" "cats_for_pl_p11.rkt")
(define front
  (list
   (P "Steven Holtzen和John M. Li, 以及Shubh Agrawal, Jialu Bao, Bex Golovanov, "
      "Mingtong Lin, Joseph Rotella和Michael Zhang. 原文标题为" (Q "Categories for PL")
      ", 是CS7480 (2025年秋季) 的课程讲义, 日期为2026年5月26日.")
   (H2 "翻译术语对照")
   (SimpleTable
    ("英文" "中文")
    ("metalanguage" "元语言")
    ("denotational semantics" "指称语义")
    ("context / typing derivation" "上下文 / 定型推导")
    ("type former / term former" "类型形成子 / 项形成子")
    ("universal construction / universal property" "泛构造 / 泛性质")
    ("universal element" "泛元素")
    ("terminal object / initial object" "终对象 / 始对象")
    ("product / coproduct" "积 / 余积")
    ("exponential object" "指数对象")
    ("Cartesian closed category" "笛卡尔闭范畴")
    ("thin category" "瘦范畴")
    ("internal language" "内语言")
    ("presheaf / sheaf" "预层 / 层")
    ("representable / representability" "可表的 / 可表性")
    ("category of elements" "元素范畴")
    ("full / faithful (functor)" "完全的 / 忠实的")
    ("monoidal category / string diagram" "幺半范畴 / 弦图")
    ("cone / cocone" "锥 / 余锥")
    ("equalizer / pullback" "等化子 / 拉回")
    ("adjunction / unit / counit" "伴随 / 单位 / 余单位")
    ("Galois connection" "Galois连接")
    ("elementary topos" "初等topos")
    ("subobject classifier" "子对象分类子")
    ("generalized element" "广义元素")
    ("cover / sieve / gluing" "覆盖 / 筛 / 粘合")
    ("monad / algebraic effect" "单子 / 代数效应")
    ("realizability / realizer" "可实现性 / 实现子")
    ("assembly / modest set" "装配 / 朴素集")
    ("partial equivalence relation (PER)" "部分等价关系")
    ("partial combinatory algebra (PCA)" "部分组合代数")
    ("noninterference" "无干扰性")
    ("direct image / inverse image" "直像 / 逆像")
    ("sealing monad / transparency monad" "封存单子 / 透明单子")
    ("type refinement" "类型精化")
    ("fibration / fiber / total category / base category" "纤维化 / 纤维 / 全范畴 / 基范畴")
    ("families fibration / reindexing" "族纤维化 / 重索引")
    ("initial algebra / final coalgebra" "始代数 / 终余代数")
    ("carrier / structure map" "载体 / 结构映射")
    ("bisimulation" "双模拟"))))
(define (Bib . bib*)
  (apply Ol
         (for/list ((bib (in-list bib*))
                    (i (in-naturals 1)))
           (Li #:attr* `((id ,(format "bib-~a" i))) bib))))
(define back
  (list
   (H2. #:id "ch-22" "参考文献")
   (Bib
      "Julian Asilis. Probability Monads. PhD thesis, Ph. D. thesis, PhD thesis, Harvard University Cambridge, Massachusetts, 2020."
      "Robert Atkey, Patricia Johann, and Neil Ghani. Refining inductive types. Logical Methods in Computer Science, Volume 8, Issue 2, Jun 2012."
      "Robert J Aumann. Borel structures for function spaces. Illinois Journal of Mathematics, 5(4):614-630, 1961."
      "Andrej Bauer. Notes on realizability. February 2025."
      "Nick Benton and Chung-Kil Hur. Realizability and compositional compiler correctness for a polymorphic language. Technical Report MSR-TR-2010-62, April 2010."
      "Bodil Biering, Lars Birkedal, and Noah Torp-Smith. Bi-hyperdoctrines, higher-order separation logic, and abstraction. ACM Transactions on Programming Languages and Systems (TOPLAS), 29(5):24-es, 2007."
      "Rahul Chhabra. Modest Sets are Equivalent to PERs, 2024."
      "Guy Cousineau, P-L Curien, and Michel Mauny. The categorical abstract machine. Science of computer programming, 8(2):173-202, 1987."
      "Roy L Crole. Categories for types. Cambridge University Press, 1993."
      "Haskell B. Curry and Robert Feys. Combinatory logic, volume 1 of Studies in logic and the foundations of mathematics. North-Holland, Amsterdam, 1958."
      "Brijesh Dongol, Ian J Hayes, and Georg Struth. Convolution as a unifying concept: Applications in separation logic, interval calculi, and concurrency. ACM Transactions on Computational Logic (TOCL), 17(3):1-25, 2016."
      "Derek Dreyer, Amal Ahmed, and Lars Birkedal. Logical step-indexed logical relations. In 2009 24th Annual IEEE Symposium on Logic In Computer Science, pages 71-80. IEEE, 2009."
      "Neil Ghani, Patricia Johann, and Clément Fumex. Fibrational induction rules for initial algebras. In Anuj Dawar and Helmut Veith, editors, Computer Science Logic, pages 336-350, Berlin, Heidelberg, 2010. Springer Berlin Heidelberg."
      "Chris Heunen, Ohad Kammar, Sam Staton, and Hongseok Yang. A convenient category for higher-order probability theory. In 2017 32nd Annual ACM/IEEE Symposium on Logic in Computer Science (LICS), pages 1-12. IEEE, 2017."
      "Pieter J W Hofstra. Partial Combinatory Algebras and Realizability Toposes."
      "Bart Jacobs. Comprehension categories and the semantics of type dependency. Theor. Comput. Sci., 107(2):169-207, January 1993."
      "Bart Jacobs. Categorical Logic and Type Theory. Number 141 in Studies in Logic and the Foundations of Mathematics. North Holland, Amsterdam, 1999."
      "S. C. Kleene. On the interpretation of intuitionistic number theory. Journal of Symbolic Logic, 10(4):109-124, December 1945."
      "Stephen Cole Kleene. Introduction to metamathematics, volume 1 of Bibliotheca mathematica. North-Holland, Amsterdam, 1 edition, 1952."
      "Joachim Lambek and Philip J Scott. Introduction to higher-order categorical logic, volume 7. Cambridge University Press, 1988."
      "F William Lawvere and Stephen H Schanuel. Conceptual mathematics: a first introduction to categories. Cambridge University Press, 2009."
      "John M Li, Amal Ahmed, and Steven Holtzen. Lilac: a modal separation logic for conditional probability. Proceedings of the ACM on Programming Languages, 7(PLDI):148-171, 2023."
      "John Longley. Matching typed and untyped realizability. Electronic Notes in Theoretical Computer Science, 23(1):74-100, 1999."
      "John Longley. Unifying typed and untyped realizability. May 1999."
      "John R. Longley. Realizability Toposes and Language Semantics. PhD thesis, University of Edinburgh, 1994."
      "Saunders Mac Lane. Categories for the working mathematician, volume 5. Springer Science &amp; Business Media, 1998."
      "Per Martin-Löf. On the meanings of the logical constants and the justifications of the logical laws. Nordic journal of philosophical logic, 1(1):11-60, 1996."
      "Max S. New. Category theory for computer scientists. Lecture notes, 2023. Scribed by Pranav Srinivasan and Kevin Wang."
      "Daniel Baker Patterson. Interoperability through realizability: expressing high-level abstractions using low-level code. PhD thesis, Northeastern University, 2022."
      "Andrew M Pitts. Nominal sets: Names and symmetry in computer science. Cambridge University Press, 2013."
      "Gordon Plotkin and John Power. Notions of computation determine monads. In International Conference on Foundations of Software Science and Computation Structures, pages 342-356. Springer, 2002."
      "John C Reynolds. Types, abstraction and parametric polymorphism. In Information Processing 83, Proceedings of the IFIP 9th World Computer Congres, pages 513-523, 1983."
      "John C Reynolds. The coherence of languages with intersection types. In International Symposium on Theoretical Aspects of Computer Software, pages 675-700. Springer, 1991."
      "Michael B Smyth and Gordon D Plotkin. The category-theoretic solution of recursive domain equations. SIAM Journal on Computing, 11(4):761-783, 1982."
      "Sam Staton. Commutative semantics for probabilistic programming. In European Symposium on Programming, pages 855-879. Springer, 2017."
      "Philip Wadler. Recursive types for free! Unpublished draft, 1990.")))
(define mathml-tag*
  '(math mrow mi mo mn mtext mspace mfrac msup msub msubsup munder mover munderover
    mmultiscripts mtable mtr mtd mphantom mstyle mpadded menclose msqrt mroot))
;an eqn* or MB placed inside another formula would give a math inside a math
(define (unnest-math xml [math? #f])
  (cond
    ((pair? xml)
     (define tag (car xml))
     (define nested? (and math? (eq? tag 'math)))
     (define inner? (and (memq tag mathml-tag*)
                         (or math? (eq? tag 'math))))
     `(,(if nested? 'mrow tag)
       ,(if nested? '() (cadr xml))
       . ,(map (lambda (x) (unnest-math x inner?)) (cddr xml))))
    (else xml)))
(define cats_for_pl.html
  (unnest-math
  (apply
   TnTmPrelude
   #:title "面向编程语言的范畴"
   #:css "styles.css"
   (H1. "面向编程语言的范畴")
   (append front
           cats_for_pl_p1 cats_for_pl_p2 cats_for_pl_p3
           cats_for_pl_p4 cats_for_pl_p5 cats_for_pl_p6
           cats_for_pl_p7 cats_for_pl_p8 cats_for_pl_p9
           cats_for_pl_p10 cats_for_pl_p11
           back))))
