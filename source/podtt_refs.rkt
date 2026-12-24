#lang racket
(provide podtt_refs)
(require SMathML "podtt_defs.rkt")
(define podtt_refs
  (list
   (H2 "参考文献")
   (P "{译注: 这里只列出了目前已译部分引用过的条目.} ")
   (BibItem "AB04"
            "Steve Awodey and Andrej Bauer. \"Propositions as [Types]\". In: Journal of Logic and Computation 14.4 (Aug. 2004), pp. 447–471. issn: 0955-792X. "
            "doi: " (Href "https://doi.org/10.1093/logcom/14.4.447" "10.1093/logcom/14.4.447") ".")
   (BibItem "Agda"
            "The Agda Development Team. The Agda Programming Language. 2020. "
            "url: " (Href "http://wiki.portal.chalmers.se/agda/pmwiki.php" "http://wiki.portal.chalmers.se/agda/pmwiki.php") ".")
   (BibItem "AK16"
            "Thorsten Altenkirch and Ambrus Kaposi. \"Type theory in type theory using quotient inductive types\". In: Proceedings of the 43rd Annual ACM SIGPLAN-SIGACT Symposium on Principles of Programming Languages. POPL 2016. New York, NY, USA: ACM, 2016, pp. 18–29. isbn: 9781450335492. "
            "doi: " (Href "https://doi.org/10.1145/2837614.2837638" "10.1145/2837614.2837638") ".")
   (BibItem "Alt+01"
            "T. Altenkirch, P. Dybjer, M. Hofmann, and P. Scott. \"Normalization by evaluation for typed lambda calculus with coproducts\". In: Proceedings of the 16th Annual IEEE Symposium on Logic in Computer Science. LICS 2001. 2001, pp. 303–310. "
            "doi: " (Href "https://doi.org/10.1109/LICS.2001.932506" "10.1109/LICS.2001.932506") ".")
   (BibItem "Alt23"
            "Thorsten Altenkirch. \"Should Type Theory Replace Set Theory as the Foundation of Mathematics?\" In: Global Philosophy 33.21 (2023). "
            "doi: " (Href "https://doi.org/10.1007/s10516-023-09676-0" "10.1007/s10516-023-09676-0") ".")
   (BibItem "AMB13"
            "Guillaume Allais, Conor McBride, and Pierre Boutillier. \"New equations for neutral terms: a sound and complete decision procedure, formalized\". In: Proceedings of the 2013 ACM SIGPLAN Workshop on Dependently-Typed Programming. DTP 2013. New York, NY, USA: ACM, 2013, pp. 13–24. "
            "doi: " (Href "https://doi.org/10.1145/2502409.2502411" "10.1145/2502409.2502411") ".")
   (BibItem "AMS07"
            "Thorsten Altenkirch, Conor McBride, and Wouter Swierstra. \"Observational Equality, Now!\" In: Proceedings of the 2007 Workshop on Programming Languages Meets Program Verification. PLPV 2007. New York, NY, USA: ACM, 2007, pp. 57–68. isbn: 978-1-59593-677-6. "
            "doi: " (Href "https://doi.org/10.1145/1292597.1292608" "10.1145/1292597.1292608") ".")
   (BibItem "Ang+21"
            "Carlo Angiuli, Guillaume Brunerie, Thierry Coquand, Robert Harper, Kuen-Bang Hou (Favonia), and Daniel R. Licata. \"Syntax and models of Cartesian cubical type theory\". In: Mathematical Structures in Computer Science 31.4 (2021). Special issue on Homotopy Type Theory and Univalent Foundations, pp. 424–468. "
            "doi: " (Href "https://doi.org/10.1017/S0960129521000347" "10.1017/S0960129521000347") ".")
   (BibItem "Aug99"
            "Lennart Augustsson. \"Cayenne — A Language with Dependent Types\". In: Advanced Functional Programming (AFP 1998). Ed. by S. Doaitse Swierstra, José N. Oliveira, and Pedro R. Henriques. Vol. 1608. Lecture Notes in Computer Science. Berlin, Heidelberg: Springer Berlin Heidelberg, 1999, pp. 240–267. isbn: 978-3-540-66241-9. "
            "doi: " (Href "https://doi.org/10.1007/10704973_6" "10.1007/10704973_6") ".")
   (BibItem "AW09"
            "Steve Awodey and Michael A. Warren. \"Homotopy theoretic models of identity types\". In: Mathematical Proceedings of the Cambridge Philosophical Society 146.1 (Jan. 2009), pp. 45–55. issn: 0305-0041. "
            "doi: " (Href "https://doi.org/10.1017/S0305004108001783" "10.1017/S0305004108001783") ".")
   (BibItem "Awo18"
            "Steve Awodey. \"Natural models of homotopy type theory\". In: Mathematical Structures in Computer Science 28.2 (2018), pp. 241–286. "
            "doi: " (Href "https://doi.org/10.1017/S0960129516000268" "10.1017/S0960129516000268") ".")
   (BibItem "Bar91"
            "Henk Barendregt. \"Introduction to generalized type systems\". In: Journal of Functional Programming 1.2 (Apr. 1991), pp. 125–154. "
            "doi: " (Href "https://doi.org/10.1017/S0956796800020025" "10.1017/S0956796800020025") ".")
   (BibItem "Bra13"
            "Edwin Brady. \"Idris, a general-purpose dependently typed programming language: Design and implementation\". In: Journal of Functional Programming 23.5 (2013), pp. 552–593. "
            "doi: " (Href "https://doi.org/10.1017/S095679681300018X" "10.1017/S095679681300018X") ".")
   (BibItem "Bra17"
            "Edwin Brady. Type-Driven Development with Idris. Manning Publications, 2017. isbn: 9781617293023.")
   (BibItem "Car86"
            "John Cartmell. \"Generalised algebraic theories and contextual categories\". In: Annals of Pure and Applied Logic 32 (1986), pp. 209–243. issn: 0168-0072. "
            "doi: " (Href "https://doi.org/10.1016/0168-0072(86)90053-9" "10.1016/0168-0072(86)90053-9") ".")
   (BibItem "CCHM18"
            "Cyril Cohen, Thierry Coquand, Simon Huber, and Anders Mörtberg. \"Cubical Type Theory: A Constructive Interpretation of the Univalence Axiom\". In: 21st International Conference on Types for Proofs and Programs (TYPES 2015). Ed. by Tarmo Uustalu. Vol. 69. Leibniz International Proceedings in Informatics (LIPIcs). Dagstuhl, Germany: Schloss Dagstuhl–Leibniz-Zentrum für Informatik, 2018, 5:1–5:34. isbn: 978-3-95977-030-9. "
            "doi: " (Href "https://doi.org/10.4230/LIPIcs.TYPES.2015.5" "10.4230/LIPIcs.TYPES.2015.5") ".")
   (BibItem "CH88"
            "Thierry Coquand and Gérard Huet. \"The Calculus of Constructions\". In: Information and Computation 76.2 (1988), pp. 95–120. issn: 0890-5401. "
            "doi: " (Href "https://doi.org/10.1016/0890-5401(88)90005-3" "10.1016/0890-5401(88)90005-3") ".")
   (BibItem "Chr23"
            "David Thrane Christiansen. Functional Programming in Lean. Online, 2023. "
            "url: " (Href "https://lean-lang.org/functional_programming_in_lean/" "https://lean-lang.org/functional_programming_in_lean/") ".")
   (BibItem "Con+85"
            "R. L. Constable, S. F. Allen, H. M. Bromley, W. R. Cleaveland, J. F Cremer, R. W. Harper, D. J. Howe, T. B. Knoblock, N. P. Mendler, P. Panangaden, J. T. Sasaki, and S. F. Smith. Implementing Mathematics with the Nuprl Proof Development Environment. Prentice-Hall, 1985. "
            "url: " (Href "http://www.nuprl.org/book/" "http://www.nuprl.org/book/") ".")
   (BibItem "Coq13"
            "Thierry Coquand. \"Presheaf model of type theory\". Unpublished note. 2013. "
            "url: " (Href "http://www.cse.chalmers.se/~coquand/presheaf.pdf" "http://www.cse.chalmers.se/~coquand/presheaf.pdf") ".")
   (BibItem "Coq19"
            "Thierry Coquand. \"Canonicity and normalization for dependent type theory\". In: Theoretical Computer Science 777 (2019). In memory of Maurice Nivat, a founding father of Theoretical Computer Science - Part I, pp. 184–191. issn: 0304-3975. "
            "doi: " (Href "https://doi.org/10.1016/j.tcs.2019.01.015" "10.1016/j.tcs.2019.01.015") ".")
   (BibItem "Coq86"
            "Thierry Coquand. \"An Analysis of Girard’s Paradox\". In: Proceedings of the First Annual IEEE Symposium on Logic in Computer Science. LICS 1986. IEEE Computer Society Press, June 1986, pp. 227–236. "
            "url: " (Href "https://inria.hal.science/inria-00076023" "https://inria.hal.science/inria-00076023") ".")
   (BibItem "CP90"
            "Thierry Coquand and Christine Paulin. \"Inductively defined types\". In: COLOG-88. Ed. by Per Martin-Löf and Grigori Mints. Vol. 417. Lecture Notes in Computer Science. Berlin, Heidelberg: Springer Berlin Heidelberg, 1990, pp. 50–66. isbn: 978-3-540-52335-2. "
            "doi: " (Href "https://doi.org/10.1007/3-540-52335-9_47" "10.1007/3-540-52335-9_47") ".")
   (BibItem "Cro94"
            "Roy L. Crole. Categories for Types. Cambridge Mathematical Textbooks. Cambridge University Press, 1994. isbn: 978-0521457019. "
            "doi: " (Href "https://doi.org/10.1017/CBO9781139172707" "10.1017/CBO9781139172707") ".")
   (BibItem "dBru72"
            "N. G. de Bruijn. \"Lambda calculus notation with nameless dummies, a tool for automatic formula manipulation, with application to the Church-Rosser theorem\". In: Indagationes Mathematicae 75.5 (1972), pp. 381–392. issn: 1385-7258. "
            "doi: " (Href "https://doi.org/10.1016/1385-7258(72)90034-0" "10.1016/1385-7258(72)90034-0") ".")
   (BibItem "Dij17"
            "Gabe Dijkstra. \"Quotient inductive-inductive definitions\". PhD thesis. University of Nottingham, 2017. "
            "url: " (Href "https://eprints.nottingham.ac.uk/42317/" "https://eprints.nottingham.ac.uk/42317/") ".")
   (BibItem "dMU21"
            "Leonardo de Moura and Sebastian Ullrich. \"The Lean 4 Theorem Prover and Programming Language\". In: Automated Deduction – CADE 28. Ed. by André Platzer and Geoff Sutcliffe. Cham: Springer International Publishing, 2021, pp. 625–635. isbn: 978-3-030-79876-5. "
            "doi: " (Href "https://doi.org/10.1007/978-3-030-79876-5_37" "10.1007/978-3-030-79876-5_37") ".")
   (BibItem "Dyb00"
            "Peter Dybjer. \"A General Formulation of Simultaneous Inductive-Recursive Definitions in Type Theory\". In: The Journal of Symbolic Logic 65.2 (2000), pp. 525–549. issn: 00224812. "
            "doi: " (Href "https://doi.org/10.2307/2586554" "10.2307/2586554") ".")
   (BibItem "Dyb94"
            "Peter Dybjer. \"Inductive families\". In: Formal Aspects of Computing 6.4 (July 1994), pp. 440–465. issn: 0934-5043. "
            "doi: " (Href "https://doi.org/10.1007/BF01211308" "10.1007/BF01211308") ".")
   (BibItem "Dyb96"
            "Peter Dybjer. \"Internal type theory\". In: Types for Proofs and Programs (TYPES 1995). Ed. by Stefano Berardi and Mario Coppo. Vol. 1158. Lecture Notes in Computer Science. Berlin, Heidelberg: Springer Berlin Heidelberg, 1996, pp. 120–134. isbn: 978-3-540-70722-6. "
            "doi: " (Href "https://doi.org/10.1007/3-540-61780-9_66" "10.1007/3-540-61780-9_66") ".")
   (BibItem "FAM23"
            "Kuen-Bang Hou (Favonia), Carlo Angiuli, and Reed Mullanix. \"An Order-Theoretic Analysis of Universe Polymorphism\". In: Proceedings of the ACM on Programming Languages 7.POPL (Jan. 2023). "
            "doi: " (Href "https://doi.org/10.1145/3571250" "10.1145/3571250") ".")
   (BibItem "FC18"
            "Daniel P. Friedman and David Thrane Christiansen. The Little Typer. The MIT Press, 2018. isbn: 9780262536431.")
   (BibItem "GLT89"
            "Jean-Yves Girard, Yves Lafont, and Paul Taylor. Proofs and Types. Cambridge Tracts in Theoretical Computer Science 7. Cambridge University Press, 1989. isbn: 0521371813. "
            "url: " (Href "https://www.paultaylor.eu/stable/Proofs+Types" "https://www.paultaylor.eu/stable/Proofs+Types") ".")
   (BibItem "Gra+21"
            "Daniel Gratzer, G. A. Kavvos, Andreas Nuyts, and Lars Birkedal. \"Multimodal Dependent Type Theory\". In: Logical Methods in Computer Science 17.3 (July 2021). "
            "doi: " (Href "https://doi.org/10.46298/lmcs-17(3:11)2021" "10.46298/lmcs-17(3:11)2021") ".")
   (BibItem "Gra+22"
            "Daniel Gratzer, Evan Cavallo, G. A. Kavvos, Adrien Guatto, and Lars Birkedal. \"Modalities and Parametric Adjoints\". In: ACM Transactions on Computational Logic 23.3 (Apr. 2022). issn: 1529-3785. "
            "doi: " (Href "https://doi.org/10.1145/3514241" "10.1145/3514241") ".")
   (BibItem "Gra23"
            "Daniel Gratzer. \"Syntax and semantics of modal type theory\". PhD thesis. Aarhus University, 2023. "
            "url: " (Href "https://pure.au.dk/portal/en/publications/syntax-and-semantics-of-modal-type-theory(694f77d2-47d3-4986-bb82-129b8d96206e).html" "https://pure.au.dk/portal/en/publications/syntax-and-semantics-of-modal-type-theory(694f77d2-47d3-4986-bb82-129b8d96206e).html") ".")
   (BibItem "Har16"
            "Robert Harper. Practical Foundations for Programming Languages. Second Edition. Cambridge University Press, 2016. isbn: 9781107150300. "
            "doi: " (Href "https://doi.org/10.1017/CBO9781316576892" "10.1017/CBO9781316576892") ".")
   (BibItem "Has21"
            "Philipp Haselwarter. \"Effective Metatheory for Type Theory\". PhD thesis. University of Ljubljana, 2021. "
            "url: " (Href "https://repozitorij.uni-lj.si/IzpisGradiva.php?id=134439" "https://repozitorij.uni-lj.si/IzpisGradiva.php?id=134439") ".")
   (BibItem "HHP93"
            "Robert Harper, Furio Honsell, and Gordon Plotkin. \"A Framework for Defining Logics\". In: Journal of the ACM 40.1 (Jan. 1993), pp. 143–184. issn: 0004-5411. "
            "doi: " (Href "https://doi.org/10.1145/138027.138060" "10.1145/138027.138060") ".")
   (BibItem "HM95"
            "Robert Harper and Greg Morrisett. \"Compiling Polymorphism Using Intensional Type Analysis\". In: Proceedings of the 22nd ACM SIGPLAN-SIGACT Symposium on Principles of Programming Languages. POPL 1995. New York, NY, USA: ACM, 1995, pp. 130–141. isbn: 0897916921. "
            "doi: " (Href "https://doi.org/10.1145/199448.199475" "10.1145/199448.199475") ".")
   (BibItem "Hof95b"
            "Martin Hofmann. \"On the interpretation of type theory in locally cartesian closed categories\". In: 8th Workshop, Computer Science Logic (CSL 1994). Ed. by Leszek Pacholski and Jerzy Tiuryn. Vol. 933. Lecture Notes in Computer Science. Berlin, Heidelberg: Springer Berlin Heidelberg, 1995, pp. 427–441. isbn: 978-3-540-49404-1. "
            "doi: " (Href "https://doi.org/10.1007/BFb0022273" "10.1007/BFb0022273") ".")
   (BibItem "Hof97"
            "Martin Hofmann. \"Syntax and Semantics of Dependent Types\". In: Semantics and Logics of Computation. Ed. by Andrew M. Pitts and P. Dybjer. Publications of the Newton Institute. Cambridge University Press, 1997, pp. 79–130. "
            "doi: " (Href "https://doi.org/10.1017/CBO9780511526619.004" "10.1017/CBO9780511526619.004") ".")
   (BibItem "How80"
            "William A. Howard. \"The formulae-as-types notion of construction\". In: To H.B. Curry: Essays on Combinatory Logic, Lambda Calculus and Formalism. Ed. by Jonathan P. Seldin and J. Roger Hindley. Academic Press, 1980, pp. 479–490. isbn: 978-0-12-349050-6.")
   (BibItem "Hur95"
            "Antonius J. C. Hurkens. \"A simplification of Girard’s paradox\". In: Typed Lambda Calculi and Applications. Ed. by Mariangiola Dezani-Ciancaglini and Gordon Plotkin. TLCA 1995. Berlin, Heidelberg: Springer Berlin Heidelberg, 1995, pp. 266–278. isbn: 978-3-540-49178-1. "
            "doi: " (Href "https://doi.org/10.1007/BFb0014058" "10.1007/BFb0014058") ".")
   (BibItem "Hyl82"
            "J. M. E. Hyland. \"The Effective Topos\". In: The L. E. J. Brouwer Centenary Symposium. Ed. by A.S. Troelstra and D. van Dalen. Vol. 110. Studies in Logic and the Foundations of Mathematics. Elsevier, 1982, pp. 165–216. "
            "doi: " (Href "https://doi.org/10.1016/s0049-237x(09)70129-6" "10.1016/s0049-237x(09)70129-6") ".")
   (BibItem "KKA19"
            "Ambrus Kaposi, András Kovács, and Thorsten Altenkirch. \"Constructing quotient inductive-inductive types\". In: Proceedings of the ACM on Programming Languages 3.POPL (Jan. 2019), 2:1–2:24. "
            "doi: " (Href "https://doi.org/10.1145/3290315" "10.1145/3290315") ".")
   (BibItem "Kov22"
            "András Kovács. \"Type-Theoretic Signatures for Algebraic Theories and Inductive Types\". PhD thesis. Eötvös Loránd University, 2022. "
            "doi: " (Href "https://doi.org/10.15476/ELTE.2022.070" "10.15476/ELTE.2022.070") ".")
   (BibItem "LS88"
            "Joachim Lambek and Philip J. Scott. Introduction to Higher-Order Categorical Logic. Cambridge Studies in Advanced Mathematics 7. Cambridge University Press, 1988. isbn: 9780521356534.")
   (BibItem "Mar71"
            "Per Martin-Löf. \"An intuitionistic theory of types\". Unpublished preprint. 1971.")
   (BibItem "Mar75"
            "Per Martin-Löf. \"An Intuitionistic Theory of Types: Predicative Part\". In: Logic Colloquium ’73. Ed. by H. E. Rose and J. C. Shepherdson. Vol. 80. Studies in Logic and the Foundations of Mathematics. North-Holland, 1975, pp. 73–118. "
            "doi: " (Href "https://doi.org/10.1016/S0049-237X(08)71945-1" "10.1016/S0049-237X(08)71945-1") ".")
   (BibItem "Mar82"
            "Per Martin-Löf. \"Constructive mathematics and computer programming\". In: Logic, Methodology and Philosophy of Science VI, Proceedings of the Sixth International Congress of Logic, Methodology and Philosophy of Science, Hannover 1979. Ed. by L. Jonathan Cohen, Jerzy Łoś, Helmut Pfeiffer, and Klaus-Peter Podewski. Vol. 104. Studies in Logic and the Foundations of Mathematics. North-Holland, 1982, pp. 153–175. "
            "doi: " (Href "https://doi.org/10.1016/S0049-237X(09)70189-2" "10.1016/S0049-237X(09)70189-2") ".")
   (BibItem "Mar84b"
            "Per Martin-Löf. Intuitionistic type theory. Notes by Giovanni Sambin of a series of lectures given in Padua, June 1980. Vol. 1. Studies in Proof Theory. Bibliopolis, 1984. isbn: 88-7088-105-9.")
   (BibItem "Mar87"
            "Per Martin-Löf. \"Truth of a Proposition, Evidence of a Judgement, Validity of a Proof\". In: Synthese 73.3 (1987), pp. 407–420. "
            "doi: " (Href "https://doi.org/10.1007/bf00484985" "10.1007/bf00484985") ".")
   (BibItem "Mar92"
            "Per Martin-Löf. Substitution calculus. Notes from a lecture given in Göteborg, Sweden. Sept. 1992. "
            "url: " (Href "https://raw.githubusercontent.com/michaelt/martin-lof/master/pdfs/Substitution-calculus-1992.pdf" "https://raw.githubusercontent.com/michaelt/martin-lof/master/pdfs/Substitution-calculus-1992.pdf") ".")
   (BibItem "Mar96"
            "Per Martin-Löf. \"On the meanings of the logical constants and the justifications of the logical laws\". In: Nordic Journal of Philosophical Logic 1.1 (May 1996), pp. 11–60. "
            "url: " (Href "https://www.hf.uio.no/ifikk/english/research/publications/journals/njpl/files/vol1no1/meaning.pdf" "https://www.hf.uio.no/ifikk/english/research/publications/journals/njpl/files/vol1no1/meaning.pdf") ".")
   (BibItem "Mim20"
            "Samuel Mimram. PROGRAM = PROOF. Independently published, 2020. isbn: 979-8615591839. "
            "url: " (Href "http://www.lix.polytechnique.fr/Labo/Samuel.Mimram/teaching/INF551/course.pdf" "http://www.lix.polytechnique.fr/Labo/Samuel.Mimram/teaching/INF551/course.pdf") ".")
   (BibItem "NPS90"
            "Bengt Nordström, Kent Petersson, and Jan Smith. Programming in Martin-Löf’s Type Theory. Oxford University Press, 1990. "
            "url: " (Href "http://www.cse.chalmers.se/research/group/logic/book/" "http://www.cse.chalmers.se/research/group/logic/book/") ".")
   (BibItem "NS12"
            "Fredrik Nordvall Forsberg and Anton Setzer. \"A Finite Axiomatisation of Inductive-Inductive Definitions\". In: Logic, Construction, Computation. Ed. by Ulrich Berger, Hannes Diener, Peter Schuster, and Monika Seisenberger. Vol. 3. Ontos Mathematical Logic. Ontos Verlag, 2012, pp. 259–288. isbn: 9783110324532. "
            "doi: " (Href "https://doi.org/10.1515/9783110324921.259" "10.1515/9783110324921.259") ".")
   (BibItem "Pie02"
            "Benjamin C. Pierce. Types and Programming Languages. MIT Press, 2002. isbn: 0-262-16209-1.")
   (BibItem "Pol02"
            "Robert Pollack. \"Dependently Typed Records in Type Theory\". In: Formal Aspects of Computing 13.3–5 (July 2002), pp. 386–402. issn: 0934-5043. "
            "doi: " (Href "https://doi.org/10.1007/s001650200018" "10.1007/s001650200018") ".")
   (BibItem "PT22"
            "Loïc Pujet and Nicolas Tabareau. \"Observational Equality: Now for Good\". In: Proceedings of the ACM on Programming Languages 6.POPL (Jan. 2022). "
            "doi: " (Href "https://doi.org/10.1145/3498693" "10.1145/3498693") ".")
   (BibItem "Rie16"
            "Emily Riehl. Category Theory in Context. Aurora: Dover Modern Math Originals. Dover Publications, 2016. isbn: 978-0486809038. "
            "url: " (Href "https://emilyriehl.github.io/files/context.pdf" "https://emilyriehl.github.io/files/context.pdf") ".")
   (BibItem "Rij25"
            "Egbert Rijke. Introduction to Homotopy Type Theory. Vol. 219. Cambridge Studies in Advanced Mathematics. Cambridge University Press, 2025. isbn: 9781108844161. "
            "doi: " (Href "https://doi.org/10.1017/9781108933568" "10.1017/9781108933568") ".")
   (BibItem "Rocq"
            "The Rocq Team. The Rocq Prover. Formerly known as the Coq proof assistant. 2025. "
            "url: " (Href "https://rocq-prover.org/" "https://rocq-prover.org/") ".")
   (BibItem "Rus03"
            "Bertrand Russell. The Principles of Mathematics. 1903. "
            "url: " (Href "https://people.umass.edu/klement/pom/" "https://people.umass.edu/klement/pom/") ".")
   (BibItem "Shu19"
            "Michael Shulman. All (∞, 1)-toposes have strict univalent universes. Preprint. Apr. 2019. "
            "arXiv: " (Href "https://arxiv.org/abs/1904.07004" "1904.07004")
            " [math.AT].")
   (BibItem "Shu21"
            "Michael Shulman. \"Homotopy Type Theory: The Logic of Space\". In: New Spaces in Mathematics: Formal and Conceptual Reflections. Ed. by Mathieu Anel and Gabriel Catren. Vol. 1. Cambridge University Press, 2021. Chap. 6, pp. 322–404. "
            "doi: " (Href "https://doi.org/10.1017/9781108854429.009" "10.1017/9781108854429.009") ".")
   (BibItem "Smi88"
            "Jan M. Smith. \"The Independence of Peano’s Fourth Axiom from Martin-Löf’s Type Theory Without Universes\". In: The Journal of Symbolic Logic 53.3 (1988), pp. 840–845. issn: 00224812. "
            "doi: " (Href "https://doi.org/10.2307/2274575" "10.2307/2274575") ".")
   (BibItem "Smi89"
            "Jan M. Smith. \"Propositional functions and families of types\". In: Notre Dame Journal of Formal Logic 30.3 (1989), pp. 442–458. issn: 0029-4527. "
            "doi: " (Href "https://doi.org/10.1305/ndjfl/1093635159" "10.1305/ndjfl/1093635159") ".")
   (BibItem "Stu16"
            "Aaron Stump. Verified Functional Programming in Agda. Association for Computing Machinery and Morgan &amp; Claypool, 2016. isbn: 9781970001273. "
            "doi: " (Href "https://doi.org/10.1145/2841316" "10.1145/2841316") ".")
   (BibItem "Swa25"
            "Andrew W. Swan. \"Irregular models of type theory\". Abstract at 31st International Conference on Types for Proofs and Programs (TYPES 2025). 2025. "
            "url: " (Href "https://msp.cis.strath.ac.uk/types2025/abstracts/TYPES2025_paper40.pdf" "https://msp.cis.strath.ac.uk/types2025/abstracts/TYPES2025_paper40.pdf") ".")
   (BibItem "Tas93"
            "Álvaro Tasistro. \"Formulation of Martin-Löf’s theory of types with explicit substitutions\". Licentiate thesis. Chalmers University of Technology and University of Göteborg, 1993.")
   (BibItem "Tse17"
            "Dimitris Tsementzis. \"Univalent foundations as structuralist foundations\". In: Synthese 194.9 (2017), pp. 3583–3617. "
            "doi: " (Href "https://doi.org/10.1007/s11229-016-1109-x" "10.1007/s11229-016-1109-x") ".")
   (BibItem "Uem21"
            "Taichi Uemura. \"Abstract and Concrete Type Theories\". PhD thesis. Institute for Logic, Language and Computation, University of Amsterdam, 2021. "
            "url: " (Href "https://hdl.handle.net/11245.1/41ff0b60-64d4-4003-8182-c244a9afab3b" "https://hdl.handle.net/11245.1/41ff0b60-64d4-4003-8182-c244a9afab3b") ".")
   (BibItem "UF13"
            "The Univalent Foundations Program. Homotopy Type Theory: Univalent Foundations of Mathematics. Self-published, 2013. "
            "url: " (Href "https://homotopytypetheory.org/book/" "https://homotopytypetheory.org/book/") ".")
   (BibItem "Vaz+14"
            "Niki Vazou, Eric L. Seidel, Ranjit Jhala, Dimitrios Vytiniotis, and Simon Peyton-Jones. \"Refinement Types for Haskell\". In: Proceedings of the 19th ACM SIGPLAN International Conference on Functional Programming. ICFP 2014. New York, NY, USA: ACM, 2014, pp. 269–282. isbn: 9781450328739. "
            "doi: " (Href "https://doi.org/10.1145/2628136.2628161" "10.1145/2628136.2628161") ".")
   (BibItem "WKS22"
            "Philip Wadler, Wen Kokke, and Jeremy G. Siek. Programming Language Foundations in Agda. Online, Aug. 2022. "
            "url: " (Href "https://plfa.inf.ed.ac.uk/22.08/" "https://plfa.inf.ed.ac.uk/22.08/") ".")
   (BibItem "Xi07"
            "Hongwei Xi. \"Dependent ML: An approach to practical programming with dependent types\". In: Journal of Functional Programming 17.2 (2007), pp. 215–286. "
            "doi: " (Href "https://doi.org/10.1017/S0956796806006216" "10.1017/S0956796806006216") ".")))
