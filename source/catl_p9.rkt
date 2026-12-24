#lang racket
(provide catl_p9)
(require SMathML "catl_defs.rkt")
(define (Bib key . x*) (apply Li (string-append "[" key "] ") x*))
(define catl_p9
  (list
   (H2. "延伸阅读" #:id "sec-7")
   (P "本章列出范畴逻辑中一些前文没有涉及的重要主题, 并给出有关它们的文献的指引.")
   (P (I "高阶逻辑") " "
      "对于" (Em "topos") " (对取值于集合的层所构成的范畴的关键性质的一种范畴论抽象) "
      "以及它们与集合论和高阶逻辑之间的关系的研究, "
      "一直是推动逻辑的范畴方法发展的最大动力之一. "
      "[Mac Lane and Moerdijk, 1992] 从数学的视角对topos理论做了非常好的介绍; "
      "[Lambek and Scott, 1986, Part II] 和 [Bell, 1988] 给出的阐述则强调了与逻辑的联系. "
      (Ref "sec-5") "中概述的处理一阶逻辑的超教义方法可以推广到高阶逻辑, "
      "而且这样的高阶超教义可以用来生成topos: 见 [Hyland " (Em "et al.")
      ", 1980], [Pitts, 1981], [Hyland and Ong, 1993].")
   (P (I "多态" $lambda "演算") " "
      "超教义也被成功地用来为涉及类型变量和对类型的量化的类型论建模. "
      "[Crole, 1993, Chps 5 and 6] 对这类类型论的范畴语义做了介绍, "
      "其精神与本章非常相近.")
   (P (I "关系范畴") " "
      "范畴逻辑的大部分发展, 都受到了从集合与" (Em "函数")
      "的范畴的性质中进行抽象这一过程的推动. "
      "然而, 集合与" (Em "二元关系")
      " (在通常的关系复合运算之下) 的范畴性质也很有影响. "
      "Freyd和Scedrov [1990] 的书从这一视角提供了关于范畴逻辑的丰富材料.")
   (P (I "范畴证明论") " "
      "Lawvere [1969] 和Lambek [1968] 都提出了这样的想法: "
      "命题之间的逻辑推出的证明" (&entailL $phi $psi)
      "可以由范畴中的态射" (&--> (Sem $phi) (Sem $psi)) "来建模. "
      "如果只关心这样的证明是否存在, 那么不妨只考虑任意两个对象之间至多有一个态射的范畴, "
      "即只考虑预序集. 这就是" (Ref "sec-5") "所采取的观点. "
      "然而, 要研究证明的结构, 就必须考虑范畴, 而不只是预序. "
      "特别地, Lambek研究了这种关于证明的范畴观点与Gentzen引入的两种主要的证明风格 "
      "(自然演绎和相继式演算) 之间的联系, 引入了" (Em "多范畴")
      "的概念, 以建模旋转门符号" $vdash
      "的两侧都可以出现不止一个命题的相继式: 见 [Lambek, 1989]. "
      "这带来了证明论在范畴论中的应用, 例如用切消定理来证明" (Em "相干性")
      "结果: 见 [Minc, 1977], [Mac Lane, 1982]. "
      "在反方向上, 即范畴论在证明论中的应用方面, 一般的范畴论工具, "
      "特别是充实范畴论, 为Girard线性逻辑的证明的模型应当是什么样子提供了有用的指导 "
      "(见 [Seely, 1989], [Barr, 1991], [Mackie " (Em "et al.") ", 1993], [Bierman, 1994]); "
      "例如在 [Benton " (Em "et al.") ", 1993] 中, 这样的考虑促成了直觉主义线性逻辑的一个"
      "性质良好的自然演绎表述的发现.")
   (P (I "范畴组合子") " "
      "与各种逻辑和类型论相对应的范畴论具有本质代数的性质, "
      "这使得这些系统有无变量的组合子式表示. "
      "它们被用作表达式求值和类型检查的抽象机的基础: 见 [Curien, 1993], [Ritter, 1992].")
   (H2 "参考文献")
   (Ul
    (Bib "Backhouse et al., 1989"
         "R. Backhouse, P. Chisholm, G. Malcolm, and E. Saaman. Do-it-yourself type theory. "
         (I "Formal Aspects of Computing") ", 1:19&ndash;84, 1989.")
    (Bib "Barr and Wells, 1990"
         "M. Barr and C. Wells. " (I "Category Theory for Computing Science")
         ". Prentice Hall, 1990.")
    (Bib "Barr, 1991"
         "M. Barr. " (Mo "&lowast;") "-autonomous categories and linear logic. "
         (I "Math. Structures in Computer Science") ", 1:159&ndash;178, 1991.")
    (Bib "Bell, 1988"
         "J. L. Bell. " (I "Toposes and Local Set Theories. An Introduction")
         ", volume 14 of " (I "Oxford Logic Guides") ". Oxford University Press, 1988.")
    (Bib "Benton et al., 1993"
         "P. N. Benton, G. M. Bierman, V. C. V. de Paiva, and J. M. E. Hyland. "
         "A term calculus for intuitionistic linear logic. In Bezem and Groote [1993], pages 75&ndash;90.")
    (Bib "Bezem and Groote, 1993"
         "M. Bezem and J. F. Groote, 编. " (I "Typed Lambda Calculi and Applications")
         ", volume 664 of " (I "Lecture Notes in Computer Science")
         ". Springer-Verlag, Berlin, 1993.")
    (Bib "Bierman, 1994"
         "G. M. Bierman. " (I "On Intuitionistic Linear Logic") ". 博士论文, Cambridge Univ., 1994.")
    (Bib "Bloom and &Eacute;sik, 1993"
         "S. L. Bloom and Z. &Eacute;sik. " (I "Iteration Theories")
         ". EATCS Monographs on Theoretical Computer Science. Springer-Verlag, New York, 1993.")
    (Bib "Cartmell, 1986"
         "J. Cartmell. Generalised algebraic theories and contextual categories. "
         (I "Annals of Pure and Applied Logic") ", 32:209&ndash;243, 1986.")
    (Bib "Chang and Keisler, 1973"
         "C. C. Chang and H. J. Keisler. " (I "Model Theory") ". North-Holland, Amsterdam, 1973.")
    (Bib "Coste, 1979"
         "M. Coste. Localisation, spectra and sheaf representation. In M. P. Fourman, "
         "C. J. Mulvey, and D. S. Scott, 编, " (I "Applications of Sheaves")
         ", volume 753 of " (I "Lecture Notes in Mathematics")
         ", pages 212&ndash;238. Springer-Verlag, Berlin, 1979.")
    (Bib "Crole and Pitts, 1992"
         "R. L. Crole and A. M. Pitts. New foundations for fixpoint computations: "
         "Fix-hyperdoctrines and the fix-logic. " (I "Information and Computation")
         ", 98:171&ndash;210, 1992.")
    (Bib "Crole, 1993"
         "R. L. Crole. " (I "Categories for Types") ". Cambridge Univ. Press, 1993.")
    (Bib "Curien, 1989"
         "P.-L. Curien. Alpha-conversion, conditions on variables and categorical logic. "
         (I "Studia Logica") ", 48:319&ndash;360, 1989.")
    (Bib "Curien, 1990"
         "P.-L. Curien. Substitution up to isomorphism. 技术报告LIENS-90-9, "
         "Laboratoire d'Informatique, Ecole Normale Sup&eacute;rieure, Paris, 1990.")
    (Bib "Curien, 1993"
         "P.-L. Curien. " (I "Categorical Combinators, Sequential Algorithms, and Functional Programming")
         ". Birkh&auml;user, Boston, 1993. 第二版.")
    (Bib "Dummett, 1977"
         "M. Dummett. " (I "Elements of Intuitionism") ". Oxford University Press, 1977.")
    (Bib "Ehrhard, 1988"
         "Th. Ehrhard. A categorical semantics of Constructions. In "
         (I "3rd Annual Symposium on Logic in Computer Science")
         ", pages 264&ndash;273. IEEE Computer Society Press, Washington, 1988.")
    (Bib "Freyd and Scedrov, 1990"
         "P. J. Freyd and A. Scedrov. " (I "Categories, Allegories")
         ". North-Holland, Amsterdam, 1990.")
    (Bib "Freyd, 1972"
         "P. J. Freyd. Aspects of topoi. " (I "Bull. Austral. Math. Soc.")
         ", 7:1&ndash;76 and 467&ndash;80, 1972.")
    (Bib "Girard, 1986"
         "J.-Y. Girard. The system f of variable types, fifteen years later. "
         (I "Theoretical Computer Science") ", 45:159&ndash;192, 1986.")
    (Bib "Girard, 1987"
         "J.-Y. Girard. Linear logic. " (I "Theoretical Computer Science") ", 50:1&ndash;102, 1987.")
    (Bib "Girard, 1989"
         "J.-Y. Girard. " (I "Proofs and Types") ", volume 7 of "
         (I "Cambridge Tracts in Theoretical Computer Science")
         ". Cambridge University Press, 1989. Paul Taylor和Yves Lafont翻译并撰写附录.")
    (Bib "Goguen and Meseguer, 1985"
         "J. A. Goguen and J. Meseguer. Initiality, induction and computability. "
         "In Nivat and Reynolds [1985], pages 459&ndash;541.")
    (Bib "Goguen et al., 1977"
         "J. A. Goguen, J. W. Thatcher, E. G. Wagner, and J. B. Wright. "
         "Initial algebra semantics and continuous algebras. " (I "JACM") ", 24:68&ndash;95, 1977.")
    (Bib "Gray and Scedrov, 1989"
         "J. W. Gray and A. Scedrov, 编. " (I "Categories in Computer Science and Logic")
         ", volume 92 of " (I "Contemporary Mathematics")
         ". Amer. Math. Soc, Providence RI, 1989.")
    (Bib "Hofmann, 1995"
         "M. Hofmann. On the interpretation of type theory in locally cartesian closed cateories. "
         "In J. Tiuryn, 编, " (I "Computer Science Logic, Kazimierz, Poland, 1994")
         ", Lecture Notes in Computer Science. Springer-Verlag, Berlin, 1995.")
    (Bib "Hyland and Ong, 1993"
         "J. M. E. Hyland and C.-H. L. Ong. Modified realizability toposes and strong "
         "normalization proofs. In Bezem and Groote [1993], pages 179&ndash;194.")
    (Bib "Hyland and Pitts, 1989"
         "J. M. E. Hyland and A. M. Pitts. The theory of constructions: categorical semantics "
         "and topos-theoretic models. In Gray and Scedrov [1989], pages 137&ndash;199.")
    (Bib "Hyland et al., 1980"
         "J. M. E. Hyland, P. T. Johnstone, and A. M. Pitts. Tripos theory. "
         (I "Math. Proc. Cambridge Philos. Soc.") ", 88:205&ndash;232, 1980.")
    (Bib "Hyland, 1988"
         "J. M. E. Hyland. A small complete category. "
         (I "Annals of Pure and Applied Logic") ", 40:135&ndash;165, 1988.")
    (Bib "Jacobs and Melham, 1993"
         "B. Jacobs and T. Melham. Translating dependent type theory into higher order logic. "
         "In Bezem and Groote [1993], pages 209&ndash;229.")
    (Bib "Jacobs, 1991"
         "B. Jacobs. " (I "Categorical Type Theory") ". 博士论文, Univ. Nijmegen, 1991.")
    (Bib "Lambek and Scott, 1986"
         "J. Lambek and P. J. Scott. " (I "Introduction to Higher Order Categorical Logic")
         ", volume 7 of " (I "Cambridge studies in advanced mathematics")
         ". Cambridge Univ. Press, 1986.")
    (Bib "Lambek, 1968"
         "J. Lambek. Deductive systems and categories i. " (I "Math. Systems Theory")
         ", 2:287&ndash;318, 1968.")
    (Bib "Lambek, 1988"
         "J. Lambek. On the unity of algebra and logic. In F. Borceux, 编, "
         (I "Categorical Algebra and its Applications") ", volume 1348 of "
         (I "Lecture Notes in Mathematics") ". Springer-Verlag, Berlin, 1988.")
    (Bib "Lambek, 1989"
         "J. Lambek. Multicategories revisited. In Gray and Scedrov [1989], pages 217&ndash;239.")
    (Bib "Lawvere, 1964"
         "F. W. Lawvere. An elementary theory of the category of sets. "
         (I "Proc. Nat. Acad. Sci. USA") ", 52:1506&ndash;1511, 1964.")
    (Bib "Lawvere, 1966"
         "F. W. Lawvere. The category of categories as a foundation for mathematics. "
         "In S. Eilenberg " (I "et al") ", 编, "
         (I "Proc. Conference on Categorical Algebra, La Jolla") ", pages 1&ndash;21, 1966.")
    (Bib "Lawvere, 1969"
         "F. W. Lawvere. Adjointness in foundations. " (I "Dialectica") ", 23:281&ndash;296, 1969.")
    (Bib "Lawvere, 1970"
         "F. W. Lawvere. Equality in hyperdoctrines and the comprehension schema as an adjoint functor. "
         "In A. Heller, 编, " (I "Applications of Categorical Algebra")
         ", pages 1&ndash;14. American Mathematical Society, Providence RI, 1970.")
    (Bib "Mac Lane and Moerdijk, 1992"
         "S. Mac Lane and I. Moerdijk. "
         (I "Sheaves in geometry and logic. A first introduction to topos theory")
         ". Universitext. Springer-Verlag, Berlin, 1992.")
    (Bib "Mac Lane, 1971"
         "S. Mac Lane. " (I "Categories for the Working Mathematician") ", volume 5 of "
         (I "Graduate Texts in Mathematics") ". Springer-Verlag, Berlin, 1971.")
    (Bib "Mac Lane, 1982"
         "S. Mac Lane. Why commutative diagrams coincide with equivalent proofs. "
         (I "Contemporary Mathematics") ", 13:387&ndash;401, 1982.")
    (Bib "Mackie et al., 1993"
         "I. Mackie, L. Rom&aacute;n, and S. Abramsky. An internal language for autonomous categories. "
         (I "Applied Categorical Structures") ", 1:311&ndash;343, 1993.")
    (Bib "Makkai and Reyes, 1977"
         "M. Makkai and G. E. Reyes. " (I "First Order Categorical Logic") ", volume 611 of "
         (I "Lecture Notes in Mathematics") ". Springer-Verlag, Berlin, 1977.")
    (Bib "McLarty, 1992"
         "C. McLarty. " (I "Elementary Categories, Elementary Toposes") ", volume 21 of "
         (I "Oxford Logic Guides") ". Oxford University Press, 1992.")
    (Bib "Minc, 1977"
         "G. E. Minc. Closed categories and the theory of proofs. "
         (I "Zap. Nauch. Sem. Leningrad. Otdel. Mat. Inst. im. V. A. Steklova (LOMI)")
         ", 96:83&ndash;114,145, 1977. 俄文, 附英文摘要.")
    (Bib "Mitchell and Scott, 1989"
         "J. C. Mitchell and P. J. Scott. Typed lambda models and cartesian closed categories "
         "(preliminary version). In Gray and Scedrov [1989], pages 301&ndash;316.")
    (Bib "Moggi, 1991"
         "E. Moggi. Notions of computations and monads. " (I "Information and Computation")
         ", 93:55&ndash;92, 1991.")
    (Bib "Nivat and Reynolds, 1985"
         "M. Nivat and J. C. Reynolds, 编. " (I "Algebraic Methods in Semantics")
         ". Cambridge University Press, 1985.")
    (Bib "Nordstr&ouml;m et al., 1990"
         "B. Nordstr&ouml;m, K. Petersson, and J. M. Smith. "
         (I "Programming in Martin-L&ouml;f's Type Theory") ", volume 7 of "
         (I "International Series of Monographs on Computer Science")
         ". Oxford University Press, 1990.")
    (Bib "Obtu&lstrok;owicz, 1989"
         "A. Obtu&lstrok;owicz. Categorical and algebraic aspects of martin-l&ouml;f type theory. "
         (I "Studia Logica") ", 48:299&ndash;318, 1989.")
    (Bib "Oles, 1985"
         "F. J. Oles. Types algebras, functor categories and block structure. "
         "In Nivat and Reynolds [1985], chapter 15, pages 543&ndash;574.")
    (Bib "Pierce, 1991"
         "B. C. Pierce. " (I "Basic Category Theory for Computer Scientists") ". MIT Press, 1991.")
    (Bib "Pitts, 1981"
         "A. M. Pitts. " (I "The Theory of Triposes") ". 博士论文, Cambridge Univ., 1981.")
    (Bib "Pitts, 1987"
         "A. M. Pitts. Polymorphism is set theoretic, constructively. In D. H. Pitt, "
         "A. Poign&eacute;, and D. E. Rydeheard, 编, "
         (I "Category Theory and Computer Science, Proc. Edinburgh 1987") ", volume 283 of "
         (I "Lecture Notes in Computer Science") ", pages 12&ndash;39. Springer-Verlag, Berlin, 1987.")
    (Bib "Pitts, 1989"
         "A. M. Pitts. Non-trivial power types can't be subtypes of polymorphic types. In "
         (I "4th Annual Symposium on Logic in Computer Science")
         ", pages 6&ndash;13. IEEE Computer Society Press, Washington, 1989.")
    (Bib "Reynolds and Plotkin, 1993"
         "J. C. Reynolds and G. D. Plotkin. On functors expressible in the polymorphic typed "
         "lambda calculus. " (I "Information and Computation") ", 105:1&ndash;29, 1993.")
    (Bib "Reynolds, 1983"
         "J. C. Reynolds. Types, abstraction and parametric polymorphism. In R. E. A. Mason, 编, "
         (I "Information Processing 83") ", pages 513&ndash;523. Elsevier B.V. (North-Holland), "
         "Amsterdam, 1983.")
    (Bib "Ritter, 1992"
         "E. Ritter. " (I "Categorical Abstract Machines for Higher-Order Typed Lambda Calculi")
         ". 博士论文, Cambridge Univ., 1992.")
    (Bib "Rom&aacute;n, 1989"
         "L. Rom&aacute;n. Cartesian categories with natural numbers object. "
         (I "Journal of Pure and Applied Algebra") ", 58:267&ndash;278, 1989.")
    (Bib "Scott, 1980"
         "D. S. Scott. Relating theories of the lambda calculus. In J. P. Seldin and "
         "J. R. Hindley, 编, "
         (I "To H. B. Curry: essays on combinatory logic, lambda calculus and formalism")
         ", pages 403&ndash;450. Academic Press, London, 1980.")
    (Bib "Seely, 1984"
         "R. A. G. Seely. Locally cartesian closed categories and type theories. "
         (I "Math. Proc. Cambridge Philos. Soc.") ", 95:33&ndash;48, 1984.")
    (Bib "Seely, 1987"
         "R. A. G. Seely. Categorical semantics for higher order polymorphic lambda calculus. "
         (I "Journal of Symbolic Logic") ", 52:969&ndash;989, 1987.")
    (Bib "Seely, 1989"
         "R. A. G. Seely. Linear logic, " (Mo "&lowast;") "-autonomous categories and cofree algebras. "
         "In Gray and Scedrov [1989], pages 371&ndash;382.")
    (Bib "Streicher, 1989"
         "Th. Streicher. "
         (I "Correctness and Completeness of a Categorical Semantics of the Calculus of Constructions")
         ". 博士论文, Univ. Passau, 1989. 技术报告MIP-8913.")
    (Bib "Streicher, 1991"
         "Th. Streicher. " (I "Semantics of Type Theory") ". Birkh&auml;user, 1991.")
    (Bib "Taylor, 1986"
         "P. Taylor. " (I "Recursive domains, indexed category theory and polymorphism")
         ". 博士论文, Cambridge Univ., 1986."))))
