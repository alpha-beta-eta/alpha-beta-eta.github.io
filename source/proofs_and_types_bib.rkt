#lang racket
(provide proofs_and_types_bib)
(require SMathML "proofs_and_types_defs.rkt")
(define proofs_and_types_bib
  (list
   (keyword-apply H2 '(#:attr*) '(((id "bibliography"))) (list "参考文献"))
   (Bibl "Abr87"
         "S. Abramsky, Domain theory and the logic of observable properties, Ph.D. thesis (Queen Mary College, University of London, 1987).")
   (Bibl "Abr88"
         "S. Abramsky, Domain theory in logical form, Annals of Pure and Applied Logic 51 (1991) 1&ndash;77.")
   (Bibl "AbrVick"
         "S. Abramsky and S.J. Vickers, Quantales, Observational Logic and Process Semantics, Mathematical Structures in Computer Science, 3 (1993) 161&ndash;227.")
   (Bibl "Barendregt"
         "H. Barendregt, The lambda-calculus: its syntax and semantics, North-Holland (1980).")
   (Bibl "Barwise"
         "J. Barwise (ed.), Handbook of mathematical logic, North-Holland (1977).")
   (Bibl "Berry"
         "G. Berry, Stable Models of Typed lambda-calculi, in: Proceedings of the fifth ICALP Conference, Springer-Verlag LNCS 62 (Udine, 1978) 72&ndash;89.")
   (Bibl "BTM"
         "V. Breazu-Tannen and A. Meyer, Polymorphism is conservative over simple types, in the proceedings of the second IEEE symposium on Logic in Computer Science (Cornell, 1987).")
   (Bibl "BruLon"
         "K. Bruce and G. Longo, A modest model of records, inheritance and bounded quantification, in the proceedings of the third IEEE symposium on Logic in Computer Science (Edinburgh, 1988).")
   (Bibl "CAML"
         "CAML, the reference manual, Projet Formel, INRIA-ENS (Paris, 1987).")
   (Bibl "Coquand"
         "T. Coquand, Une théorie des constructions, Thèse de troisième cycle (Université Paris VII, 1985).")
   (Bibl "CGW86"
         "Th. Coquand, C.A. Gunter and G. Winskel, dI-domains as a model of polymorphism, in Main, Melton, Mislove and Schmidt (eds.), Third Workshop on the Mathematical Foundations of Programming Language Semantics, Springer-Verlag Lecture Notes in Computer Science 298 (1987) 344&ndash;363.")
   (Bibl "CGW87"
         "Th. Coquand, C.A. Gunter and G. Winskel, Domain-theoretic models of polymorphism, Information and Computation 81 (1989) 123&ndash;167.")
   (Bibl "CurryFeys"
         "H.B. Curry and R. Feys, Combinatory Logic I, North-Holland (1958).")
   (Bibl "Gallier"
         "J. Gallier, Logic for Computer Science, Harper and Row (1986).")
   (Bibl "Gandy"
         "R.O. Gandy, Proof of strong normalisation, in " (Cite* "HinSel") ".")
   (Bibl "Gir71"
         "J.Y. Girard, Une extension de l'interprétation de Gödel à l'analyse, et son application à l'élimination des coupures dans l'analyse et la théorie des types, in: J.E. Fenstad (ed.), Proceedings of the Scandinavian Logic Symposium, North-Holland (1971) 63&ndash;92.")
   (Bibl "Gir72"
         "J.Y. Girard, Interprétation fonctionnelle et élimination des coupures dans l'arithmétique d'ordre supérieur, Thèse de doctorat d'état (Université Paris VII, 1972).")
   (Bibl "Gir85"
         "J.Y. Girard, Normal Functors, power series and lambda-calculus, Annals of Pure and Applied Logic 37 (1988) 129&ndash;177.")
   (Bibl "Gir86"
         "J.Y. Girard, The system F of variable types, fifteen years later, Theoretical Computer Science 45 (1986) 159&ndash;192.")
   (Bibl "Gir87"
         "J.Y. Girard, Linear logic, Theoretical Computer Science 50 (1987) 1&ndash;102.")
   (Bibl "Gir"
         "J.Y. Girard, Proof theory and logical complexity, Bibliopolis (Napoli, 1987).")
   (Bibl "Gir87a"
         "J.Y. Girard, Towards a geometry of interaction, in " (Cite* "GrSc") ", 69&ndash;108.")
   (Bibl "Gir88"
         "J.Y. Girard, Geometry of interaction I: interpretation of System F, in: Proceedings of the ASL meeting (Padova, 1988), 221&ndash;260.")
   (Bibl "GirLaf"
         "J.Y. Girard and Y. Lafont, Linear logic and lazy computation, in: TAPSOFT '87, vol. 2, Springer-Verlag LNCS 250 (Pisa, 1987).")
   (Bibl "GLR"
         "J.-Y. Girard, Y. Lafont, L. Regnier (eds.), Advances in Linear Logic, London Mathematical Society Lecture Note Series 222, Cambridge University Press (1995).")
   (Bibl "GOS"
         "J.-Y. Girard, M. Okada, A. Scedrov (eds.), Linear Logic, to appear in Theoretical Computer Science (2003).")
   (Bibl "GrSc"
         "J.W. Gray and A. Scedrov (eds.), Categories in computer science and logic, American Mathematical Society (Boulder, 1987).")
   (Bibl "HinSel"
         "J.R. Hindley and J.P. Seldin, To H.B. Curry: Essays on combinatory logic, Lambda Calculus and Formalism, Academic Press (1980).")
   (Bibl "Howard"
         "W.A. Howard, The formulae-as-types notion of construction, in " (Cite* "HinSel") ".")
   (Bibl "Hyland"
         "J.M.E. Hyland, The effective topos, in L.E.J. Brouwer centenary symposium, A.S. Troelstra and D.S. van Dalen (eds.), North-Holland (1982) 165&ndash;216.")
   (Bibl "HylPit"
         "J.M.E. Hyland and A.M. Pitts, The theory of constructions: categorical semantics and topos-theoretic models, in " (Cite* "GrSc") ", 137&ndash;199.")
   (Bibl "Jung"
         "A. Jung, Cartesian closed categories of domains, Ph. D. thesis (Technische Hochschule Darmstadt, 1988).")
   (Bibl "Kowalski"
         "R. Kowalski, Logic for problem solving [PROLOG], North-Holland (1979).")
   (Bibl "Koymans"
         "C.P.J. Koymans, Models of the " $lambda "-calculus, Centruum voor Wiskunde en Informatica, 9 (1984).")
   (Bibl "KrLev"
         "G. Kreisel and A. Lévy, Reflection principles and their use for establishing the complexity of axiomatic systems, Z. Math. Logik Grundlagen Math. 33 (1968).")
   (Bibl "KriPar"
         "J.L. Krivine and M. Parigot, Programming with proofs, Sixth symposium on somputation theory (Wendisch-Rietz, 1987).")
   (Bibl "Laf87"
         "Y. Lafont, Logiques, catégories et machines, Thèse de doctorat (Université Paris VII, 1988).")
   (Bibl "Laf88"
         "Y. Lafont, The linear abstract machine, Theoretical Computer Science 59 (1988) 157&ndash;180.")
   (Bibl "LamSco"
         "J. Lambek and P.J. Scott, An introduction to higher order categorical logic, Cambridge University Press (1986).")
   (Bibl "Lei83"
         "D. Leivant, Reasoning about functional programs and complexity classes associated with type disciplines, Twenty fourth annual symposium on foundations of computer science, IEEE Computer Society Press, (Washington DC, 1983).")
   (Bibl "Lei90"
         "D. Leivant, Contracting proofs to programs, in: Pergiorgio Odifreddi (ed.), Logic in Computer Science, Academic Press (1990).")
   (Bibl "ML70"
         "P. Martin-Löf, A construction of the provable well-ordering of the theory of species (unpublished).")
   (Bibl "ML84"
         "P. Martin-Löf, Intuitionistic type theories, Bibliopolis (Napoli, 1984).")
   (Bibl "Prawitz"
         "D. Prawitz, Ideas and results in proof-theory, in: Proceedings of the second Scandinavian logic symposium, North-Holland (1971) 237&ndash;309.")
   (Bibl "Reynolds"
         "J.C. Reynolds, Towards theory of type structure, Paris colloquium on programming, Springer-Verlag LNCS 19 (1974).")
   (Bibl "ReyPlo"
         "J.C. Reynolds and G. Plotkin, On functors expressible in the polymorphic lambda calculus.")
   (Bibl "ERobinson"
         "E. Robinson, Logical aspects of denotational semantics in: D.H. Pitt, A. Poigné and D.E. Rydeheard (eds.), Category theory and computer science LNCS 283, Springer-Verlag (Edinburgh, 1987).")
   (Bibl "JARobinson"
         "J.A. Robinson, A machine oriented logic based on the resolution principle, Journal of the Association of Computing Machinery 12 (1965) 23&ndash;41.")
   (Bibl "Scott69"
         "D. Scott, Outline of a mathematical theory of computation, in 4th Annual Princeton Conference on Information Sciences and Systems, Princeton University (1970) 169&ndash;176.")
   (Bibl "Scott76"
         "D. Scott, Data types as lattices, SIAM Journal of Computing 5 (1976) 522&ndash;587.")
   (Bibl "Scott82"
         "D. Scott, Domains for denotational semantics, in: ICALP '82, LNCS 140, Springer-Verlag (Aarhus, 1982).")
   (Bibl "ScoGun"
         "D.S. Scott and C.A. Gunter, Semantic domains, Handbook of Computer Science, North-Holland (1988).")
   (Bibl "Seely"
         "R.A.G. Seely, Linear logic, *-autonomous categories and cofree algebras, in " (Cite* "GrSc") ".")
   (Bibl "Smyth"
         "M. Smyth, Powerdomains and predicate transformers: a topological view in: J. Diaz (ed.), Automata, Languages and Programming, Springer-Verlag LNCS 154 (1983) 662&ndash;675.")
   (Bibl "Tait"
         "W.W. Tait, Intensional interpretation of functionals of finite type I, Journal of Symbolic Logic 32 (1967) 198&ndash;212.")
   (Bibl "Tay86"
         "P. Taylor, Recursive domains, indexed category theory and polymorphism, Ph.D. thesis (University of Cambridge, 1986).")
   (Bibl "Tay88"
         "P. Taylor, An algebraic approach to stable domains, Journal of Pure and Applied Algebra 64 (1990) 171&ndash;203.")
   (Bibl "Tay89"
         "P. Taylor, The trace factorisation of stable functors, 1989, available from www.cs.man.ac.uk/~pt/stable.")
   (Bibl "Tay89a"
         "P. Taylor, Quantitative Domains, Groupoids and Linear Logic, in: D. Pitt (ed.), Category Theory and Computer Science (Manchester, 1989), Springer-Verlag Lecture Notes in Computer Science 389, pages 155&ndash;181.")
   (Bibl "Tay99"
         "P. Taylor, Practical Foundations of Mathematics, Cambridge University Press (1999).")
   (Bibl "vanHeijenoort"
         "J. van Heijenoort, From Frege to Gödel, a source book in mathematical logic, 1879&ndash;1931, Harvard University Press (1967).")
   (Bibl "Vickers"
         "S. Vickers, Topology via logic, Cambridge University Press (1989).")
   (Bibl "Winskel"
         "G. Winskel, Event structures, in: Advanced course on Petri nets, Springer-Verlag LNCS 255 (1987).")
   ))
