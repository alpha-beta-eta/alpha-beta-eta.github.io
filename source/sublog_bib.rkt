#lang racket
(provide bib)
;<bib> ::= (<entry>*)
;<entry> ::= (<key> <author label> <year> <content>*)
;<content> ::= <string> | (i <string>) | (url <string>)
(define bib
  '(("andreoli92" "Andreoli" "1992"
     "Jean-Marc Andreoli. Logic programming with focusing proofs in linear logic. " (i "Journal of Logic and Computation") ", 2(3):197–347, 1992.")
    ("andreoli01" "Andreoli" "2001"
     "Jean-Marc Andreoli. Focussing and proof construction. " (i "Annals of Pure and Applied Logic") ", 107(1–3):131–163, 2001.")
    ("barber96" "Barber" "1996"
     "Andrew Barber. Dual intuitionistic linear logic. Technical Report ECS-LFCS-96-347, Department of Computer Science, University of Edinburgh, 1996年9月.")
    ("benton94" "Benton" "1994"
     "Nick Benton. A mixed linear and non-linear logic: Proofs, terms and models. In Leszek Pacholski and Jerzy Tiuryn, editors, " (i "Selected Papers from the 8th International Workshop on Computer Science Logic (CSL'94)") ", pages 121–135, Kazimierz, Poland, 1994年9月. Springer LNCS 933. 扩展版本见Technical Report UCAM-CL-TR-352, University of Cambridge.")
    ("blelloch99" "Blelloch, Reid-Miller" "1999"
     "G. E. Blelloch and M. Reid-Miller. Pipelining with futures. " (i "Theory of Computing Systems") ", 32:213–239, 1999.")
    ("boudol92" "Boudol" "1992"
     "Gérard Boudol. Asynchrony and the π-calculus. Rapport de Recherche 1702, INRIA, Sophia-Antipolis, 1992.")
    ("brookes07" "Brookes" "2007"
     "Stephen Brookes. A semantics for concurrent separation logic. " (i "Theoretical Computer Science") ", 365(1–3):227–270, 2007.")
    ("caires10" "Caires, Pfenning" "2010"
     "Luís Caires and Frank Pfenning. Session types as intuitionistic linear propositions. In " (i "Proceedings of the 21st International Conference on Concurrency Theory (CONCUR 2010)") ", pages 222–236, Paris, France, 2010年8月. Springer LNCS 6269.")
    ("caires16" "Caires等人" "2016"
     "Luís Caires, Frank Pfenning, and Bernardo Toninho. Linear logic propositions as session types. " (i "Mathematical Structures in Computer Science") ", 26(3):367–423, 2016. Special Issue on Behavioural Types.")
    ("cervesato00" "Cervesato" "2000"
     "Iliano Cervesato. Typed multiset rewriting specifications of security protocols. In A. Seda, editor, " (i "Proceedings of the First Irish Conference on the Mathematical Foundations of Computer Science and Information Technology (MFCSIT'00)") ", Cork, Ireland, 2000年7月. Elsevier Electronic Notes in Theoretical Computer Science. 即将发表.")
    ("cervesato96" "Cervesato, Pfenning" "1996"
     "Iliano Cervesato and Frank Pfenning. A linear logical framework. In E. Clarke, editor, " (i "Proceedings of the Eleventh Annual Symposium on Logic in Computer Science") ", pages 264–275, New Brunswick, New Jersey, 1996年7月. IEEE Computer Society Press.")
    ("cervesato02llf" "Cervesato, Pfenning" "2002"
     "Iliano Cervesato and Frank Pfenning. A linear logical framework. " (i "Information &amp; Computation") ", 179(1):19–75, 2002年11月. LICS 1996扩展摘要 (pp. 264–275) 的修订扩充版.")
    ("cervesato03" "Cervesato, Pfenning" "2003"
     "Iliano Cervesato and Frank Pfenning. A linear spine calculus. " (i "Journal of Logic and Computation") ", 13(5):639–688, 2003.")
    ("cervesato09" "Cervesato, Scedrov" "2009"
     "Iliano Cervesato and Andre Scedrov. Relating state-based and process-based concurrency through linear logic. " (i "Information and Computation") ", 207(10):1044–1077, 2009年10月.")
    ("cervesato00strands" "Cervesato等人" "2000"
     "Iliano Cervesato, Nancy A. Durgin, Max Kanovich, and Andre Scedrov. Interpreting strands in linear logic. In E. Clarke, N. Heintze, and H. Veith, editors, " (i "Proceedings of the Workshop on Formal Methods and Computer Security (FMCS'00)") ", Chicago, Illinois, 2000年7月.")
    ("cervesato02clf" "Cervesato等人" "2002"
     "Iliano Cervesato, Frank Pfenning, David Walker, and Kevin Watkins. A concurrent logical framework II: Examples and applications. Technical Report CMU-CS-02-102, Department of Computer Science, Carnegie Mellon University, 2002. 2003年5月修订.")
    ("chang03" "Chang等人" "2003"
     "Bor-Yuh Evan Chang, Kaustuv Chaudhuri, and Frank Pfenning. A judgmental analysis of linear logic. Technical Report CMU-CS-03-131R, Carnegie Mellon University, Department of Computer Science, 2003年12月.")
    ("chargin17" "Chargin" "2017"
     "William Chargin. A general system of adjoint logic. Honors thesis, Carnegie Mellon University, 2017年12月.")
    ("chaudhuri06" "Chaudhuri" "2006"
     "Kaustuv Chaudhuri. " (i "The Focused Inverse Method for Linear Logic") ". PhD thesis, Carnegie Mellon University, 2006年12月. Technical Report CMU-CS-06-162.")
    ("chaudhuri05a" "Chaudhuri, Pfenning" "2005a"
     "Kaustuv Chaudhuri and Frank Pfenning. A focusing inverse method prover for first-order linear logic. In R. Nieuwenhuis, editor, " (i "Proceedings of the 20th International Conference on Automated Deduction (CADE-20)") ", pages 69–83, Tallinn, Estonia, 2005年7月. Springer Verlag LNCS 3632.")
    ("chaudhuri05b" "Chaudhuri, Pfenning" "2005b"
     "Kaustuv Chaudhuri and Frank Pfenning. Focusing the inverse method for linear logic. In L. Ong, editor, " (i "Proceedings of the 14th Annual Conference on Computer Science Logic (CSL'05)") ", pages 200–215, Oxford, England, 2005年8月. Springer Verlag LNCS 3634.")
    ("chaudhuri08" "Chaudhuri等人" "2008"
     "Kaustuv Chaudhuri, Dale Miller, and Alexis Saurin. Canonical sequent proofs via multi-focusing. In " (i "5th International Conference on Theoretical Computer Science") ", pages 383–396, Milano, Italy, 2008年9月. IFIPAICT 273.")
    ("church40" "Church" "1940"
     "Alonzo Church. A formulation of the simple theory of types. " (i "Journal of Symbolic Logic") ", 5:56–68, 1940.")
    ("crary10" "Crary" "2010"
     "Karl Crary. Higher-order representation of substructural logics. In P. Hudak and S. Weirich, editors, " (i "Proceedings of the 15th International Conference on Functional Programming (ICFP 2010)") ", pages 131–142, Baltimore, Maryland, 2010年9月. ACM.")
    ("curry34" "Curry" "1934"
     "H. B. Curry. Functionality in combinatory logic. " (i "Proceedings of the National Academy of Sciences, U.S.A.") ", 20:584–590, 1934.")
    ("davies01" "Davies, Pfenning" "2001"
     "Rowan Davies and Frank Pfenning. A modal analysis of staged computation. " (i "Journal of the ACM") ", 48(3):555–604, 2001年5月.")
    ("degtyarev01" "Degtyarev, Voronkov" "2001"
     "Anatoli Degtyarev and Andrei Voronkov. The inverse method. In Alan Robinson and Andrei Voronkov, editors, " (i "Handbook of Automated Reasoning") ", volume 1, chapter 4, pages 181–272. Elsevier Science and MIT Press, 2001.")
    ("deyoung20" "DeYoung等人" "2020"
     "Henry DeYoung, Frank Pfenning, and Klaas Pruiksma. Semi-axiomatic sequent calculus. In Z. Ariola, editor, " (i "5th International Conference on Formal Structures for Computation and Deduction (FSCD 2020)") ", pages 29:1–29:22, Paris, France, 2020年6月. LIPIcs 167.")
    ("deyoung22" "DeYoung, Pfenning" "2022"
     "Henry DeYoung and Frank Pfenning. Data layout from a type-theoretic perspective. In " (i "38th Conference on the Mathematical Foundations of Programming Semantics (MFPS 2022)") ". Electronic Notes in Theoretical Informatics and Computer Science 1, 2022. " (url "https://arxiv.org/abs/2212.06321v6") ". 特邀论文. 扩展版本见" (url "https://arxiv.org/abs/2212.06321v3.pdf") ".")
    ("deyoung23" "DeYoung等人" "2023"
     "Henry DeYoung, Andreia Mordido, Frank Pfenning, and Ankush Das. Parametric subtyping for structural parametric polymorphism. " (i "CoRR") ", abs/2307.13661, 2023年7月. " (url "https://arxiv.org/abs/2307.13661") ". 已投稿.")
    ("dummett91" "Dummett" "1991"
     "Michael Dummett. " (i "The Logical Basis of Metaphysics") ". Harvard University Press, Cambridge, Massachusetts, 1991. The William James Lectures, 1976.")
    ("dunfield22" "Dunfield, Krishnaswami" "2022"
     "Jana Dunfield and Neel Krishnaswami. Bidirectional typing. " (i "ACM Computing Surveys") ", 98(5):1–38, 2022.")
    ("fairtlough97" "Fairtlough, Mendler" "1997"
     "M. Fairtlough and M.V. Mendler. Propositional lax logic. " (i "Information and Computation") ", 137(1):1–33, 1997年8月.")
    ("ganzinger01" "Ganzinger, McAllester" "2001"
     "Harald Ganzinger and David A. McAllester. A new meta-complexity theorem for bottom-up logic programs. In R. Goré, A. Leitsch, and T. Nipkow, editors, " (i "Proceedings of the First International Joint Conference on Automated Reasoning (IJCAR'01)") ", pages 514–528, Siena, Italy, 2001年6月. Springer-Verlag LNCS 2083.")
    ("ganzinger02" "Ganzinger, McAllester" "2002"
     "Harald Ganzinger and David A. McAllester. Logical algorithms. In P. Stuckey, editor, " (i "Proceedings of the 18th International Conference on Logic Programming") ", pages 209–223, Copenhagen, Denmark, 2002年7月. Springer-Verlag LNCS 2401.")
    ("gay05" "Gay, Hole" "2005"
     "Simon J. Gay and Malcolm Hole. Subtyping for session types in the π-calculus. " (i "Acta Informatica") ", 42(2–3):191–225, 2005.")
    ("gentzen35" "Gentzen" "1935"
     "Gerhard Gentzen. Untersuchungen über das logische Schließen. " (i "Mathematische Zeitschrift") ", 39:176–210, 405–431, 1935. 英译见M. E. Szabo, editor, " (i "The Collected Papers of Gerhard Gentzen") ", pages 68–131, North-Holland, 1969.")
    ("gentzen36" "Gentzen" "1936"
     "Gerhard Gentzen. Die Widerspruchsfreiheit der reinen Zahlentheorie. " (i "Mathematische Annalen") ", 112:493–565, 1936. 英译见M. E. Szabo, editor, " (i "The Collected Papers of Gerhard Gentzen") ", pages 132–213, North-Holland, 1969.")
    ("georges17" "Georges等人" "2017"
     "Aïna Linn Georges, Agata Murawska, Shawn Otis, and Brigitte Pientka. LINCX: A linear logical framework with first-class contexts. In Hongseok Yang, editor, " (i "26th European Symposium on Programming (ESOP 2017)") ", pages 530–555, Uppsala, Sweden, 2017年4月. Springer LNCS 10201.")
    ("girard87" "Girard" "1987"
     "Jean-Yves Girard. Linear logic. " (i "Theoretical Computer Science") ", 50:1–102, 1987.")
    ("girardlafont87" "Girard, Lafont" "1987"
     "Jean-Yves Girard and Yves Lafont. Linear logic and lazy computation. In H. Ehrig, R. Kowalski, G. Levi, and U. Montanari, editors, " (i "Proceedings of the International Joint Conference on Theory and Practice of Software Development") ", volume 2, pages 52–66, Pisa, Italy, 1987年3月. Springer-Verlag LNCS 250.")
    ("green12" "Green等人" "2012"
     "Todd J. Green, Shan Shan Huang, Boon Thau Loo, and Wenchao Zhou. Datalog and recursive query processing. " (i "Foundations and Trends in Databases") ", 5(2):105–195, 2012.")
    ("halstead85" "Halstead" "1985"
     "Robert H. Halstead. Multilisp: A language for parallel symbolic computation. " (i "ACM Transactions on Programming Languages and Systems") ", 7(4):501–539, 1985年10月.")
    ("harper87" "Harper等人" "1987"
     "Robert Harper, Furio Honsell, and Gordon Plotkin. A framework for defining logics. In " (i "Symposium on Logic in Computer Science") ", pages 194–204. IEEE Computer Society Press, 1987年6月.")
    ("harper93" "Harper等人" "1993"
     "Robert Harper, Furio Honsell, and Gordon Plotkin. A framework for defining logics. " (i "Journal of the Association for Computing Machinery") ", 40(1):143–184, 1993年1月.")
    ("hodas94" "Hodas, Miller" "1994"
     "Joshua Hodas and Dale Miller. Logic programming in a fragment of intuitionistic linear logic. " (i "Information and Computation") ", 110(2):327–365, 1994. 初步版本见" (i "Proceedings of the Sixth Annual IEEE Symposium on Logic in Computer Science") ", pages 32–42, Amsterdam, The Netherlands, 1991年7月.")
    ("honda93" "Honda" "1993"
     "Kohei Honda. Types for dyadic interaction. In E. Best, editor, " (i "4th International Conference on Concurrency Theory (CONCUR 1993)") ", pages 509–523. Springer LNCS 715, 1993.")
    ("honda91" "Honda, Tokoro" "1991"
     "Kohei Honda and Mario Tokoro. An object calculus for asynchronous communication. In P. America, editor, " (i "Proceedings of the European Conference on Object-Oriented Programming (ECOOP'91)") ", pages 133–147, Geneva, Switzerland, 1991年7月. Springer-Verlag LNCS 512.")
    ("honda98" "Honda等人" "1998"
     "Kohei Honda, Vasco T. Vasconcelos, and Makoto Kubo. Language primitives and type discipline for structured communication-based programming. In C. Hankin, editor, " (i "7th European Symposium on Programming Languages and Systems (ESOP 1998)") ", pages 122–138. Springer LNCS 1381, 1998.")
    ("howard69" "Howard" "1969"
     "W. A. Howard. The formulae-as-types notion of construction. 未发表的笔记. 带注释的版本见" (i "To H.B. Curry: Essays on Combinatory Logic, Lambda Calculus and Formalism") ", 479–490, Academic Press (1980), 1969.")
    ("hughes20" "Hughes, Orchard" "2020"
     "Jack Hughes and Dominic Orchard. Resourceful program synthesis from graded linear types. In Maribel Fernández, editor, " (i "30th International Symposium on Logic-Based Program Synthesis and Transformation (LOPSTR 2020)") ", pages 151–170, Bologna, Italy, 2020年9月. LNCS 12561.")
    ("jung18" "Jung等人" "2018"
     "Ralf Jung, Robbert Krebbers, Jacques-Henri Jourdan, Aleš Bizjak, Lars Birkedal, and Derek Dreyer. Iris from the ground up: A modular foundation of higher-order concurrent separation logic. " (i "Journal of Functional Programming") ", 29:e20, 2018年11月.")
    ("kobayashi96" "Kobayashi等人" "1996"
     "Naoki Kobayashi, Benjamin C. Pierce, and David N. Turner. Linearity and the pi-calculus. In H.-J. Boehm and G. Steele, editors, " (i "Proceedings of the 23rd Symposium on Principles of Programming Languages (POPL'96)") ", pages 358–371, St. Petersburg Beach, Florida, USA, 1996年1月. ACM.")
    ("lambek58" "Lambek" "1958"
     "Joachim Lambek. The mathematics of sentence structure. " (i "The American Mathematical Monthly") ", 65(3):154–170, 1958.")
    ("levy06" "Levy" "2006"
     "Paul Blain Levy. Call-by-push-value: Decomposing call-by-value and call-by-name. " (i "Higher-Order and Symbolic Computation") ", 19(4):377–414, 2006.")
    ("leywild07" "Ley-Wild, Pfenning" "2007"
     "Ruy Ley-Wild and Frank Pfenning. Avoiding causal dependencies via proof irrelevance in a concurrent logical framework. Technical Report CMU-CS-07-107, Carnegie Mellon University, 2007年2月.")
    ("liang09" "Liang, Miller" "2009"
     "Chuck Liang and Dale Miller. Focusing and polarization in linear, intuitionistic, and classical logics. " (i "Theoretical Computer Science") ", 410(46):4747–4768, 2009年11月.")
    ("licata16" "Licata, Shulman" "2016"
     "Daniel R. Licata and Michael Shulman. Adjoint logic with a 2-category of modes. In " (i "International Symposium on Logical Foundations of Computer Science (LFCS)") ", pages 219–235. Springer LNCS 9537, 2016年1月.")
    ("licata17" "Licata等人" "2017"
     "Daniel R. Licata, Michael Shulman, and Mitchell Riley. A fibrational framework for substructural and modal logics. In Dale Miller, editor, " (i "Proceedings of the 2nd International Conference on Formal Structures for Computation and Deduction (FSCD'17)") ", pages 25:1–25:22, Oxford, UK, 2017年9月. LIPIcs.")
    ("lincoln92" "Lincoln等人" "1992"
     "Patrick Lincoln, John Mitchell, Andre Scedrov, and Natarajan Shankar. Decision problems for propositional linear logic. " (i "Annals of Pure and Applied Logic") ", 56:239–311, 1992年4月.")
    ("lopez05" "López等人" "2005"
     "Pablo López, Frank Pfenning, Jeff Polakow, and Kevin Watkins. Monadic concurrent linear logic programming. In A. Felty, editor, " (i "Proceedings of the 7th International Symposium on Principles and Practice of Declarative Programming (PPDP'05)") ", pages 35–46, Lisbon, Portugal, 2005年7月. ACM Press.")
    ("maier18" "Maier等人" "2018"
     "David Maier, K. Tuncay Tekle, Michael Kifer, and David S. Warren. Datalog: Concepts, history, and outlook. In Michael Kifer and Yanhong Annie Liu, editors, " (i "Declarative Logic Programming: Theory, Systems, and Applications") ", pages 3–100. ACM and Morgan &amp; Claypool, 2018.")
    ("martinlof83" "Martin-Löf" "1983"
     "Per Martin-Löf. On the meanings of the logical constants and the justifications of the logical laws. 在意大利Siena所作三次讲座的笔记, 1983年4月. 发表于" (i "Nordic Journal of Philosophical Logic") ", 1(1):11–60, 1996. " (url "http://www.hf.uio.no/ifikk/forskning/publikasjoner/tidsskrifter/njpl/vol1no1/meaning.pdf") ".")
    ("maslov64" "Maslov" "1964"
     "Sergei Maslov. The inverse method of establishing deducibility in the classical predicate calculus. " (i "Soviet Mathematical Doklady") ", 5:1420–1424, 1964.")
    ("mccreight08" "McCreight, Schürmann" "2008"
     "Andrew McCreight and Carsten Schürmann. A meta linear logical framework. In " (i "4th International Workshop on Logical Frameworks and Meta-Languages (LFM 2004)") ", volume 199 of " (i "Electronic Notes in Theoretical Computer Science") ", pages 129–147, 2008年2月.")
    ("melo21" "Melo e Sousa" "2021"
     "Maria Inês Melo e Sousa. " (i "Synthesis of Programs from Linear Types") ". M.Sc. thesis, University of Porto, 2021.")
    ("miller12" "Miller, Nadathur" "2012"
     "Dale Miller and Gopalan Nadathur. " (i "Programming with Higher-Order Logic") ". Cambridge University Press, 2012.")
    ("miller91" "Miller等人" "1991"
     "Dale Miller, Gopalan Nadathur, Frank Pfenning, and Andre Scedrov. Uniform proofs as a foundation for logic programming. " (i "Annals of Pure and Applied Logic") ", 51:125–157, 1991.")
    ("milner99" "Milner" "1999"
     "Robin Milner. " (i "Communicating and Mobile Systems: the π-Calculus") ". Cambridge University Press, 1999.")
    ("milner92" "Milner等人" "1992"
     "Robin Milner, Joachim Parrow, and David Walker. A calculus of mobile processes. " (i "Information and Computation") ", 100(1):1–77, 1992年9月. Parts I and II.")
    ("moggi91" "Moggi" "1991"
     "Eugenio Moggi. Notions of computation and monads. " (i "Information and Computation") ", 93(1):55–92, 1991.")
    ("morrisett95" "Morrisett" "1995"
     "Greg Morrisett. " (i "Compiling with Types") ". PhD thesis, Carnegie Mellon University, 1995年12月. Technical Report CMU-CS-95-226.")
    ("ohearn07" "O'Hearn" "2007"
     "Peter O'Hearn. Resources, concurrency and local reasoning. " (i "Theoretical Computer Science") ", 375(1–3):271–307, 2007.")
    ("okasaki98" "Okasaki" "1998"
     "Chris Okasaki. " (i "Purely Functional Data Structures") ". Cambridge University Press, 1998.")
    ("palamidessi03" "Palamidessi" "2003"
     "Catuscia Palamidessi. Comparing the expressive power of the synchronous and the asynchronous π-calculus. " (i "Mathematical Structures in Computer Science") ", 13(5):685–719, 2003.")
    ("petersen03" "Petersen等人" "2003"
     "Leaf Petersen, Robert Harper, Karl Crary, and Frank Pfenning. A type theory for memory allocation and data layout. In G. Morrisett, editor, " (i "Conference Record of the 30th Annual Symposium on Principles of Programming Languages (POPL'03)") ", pages 172–184, New Orleans, Louisiana, 2003年1月. ACM Press. 扩展版本见Technical Report CMU-CS-02-171, 2002年12月.")
    ("pfenning95" "Pfenning" "1995"
     "Frank Pfenning. Structural cut elimination. In D. Kozen, editor, " (i "Proceedings of the Tenth Annual Symposium on Logic in Computer Science") ", pages 156–166, San Diego, California, 1995年6月. IEEE Computer Society Press.")
    ("pfenning00" "Pfenning" "2000"
     "Frank Pfenning. Structural cut elimination I. Intuitionistic and classical logic. " (i "Information and Computation") ", 157(1/2):84–141, 2000年3月.")
    ("pfenning01" "Pfenning, Davies" "2001"
     "Frank Pfenning and Rowan Davies. A judgmental reconstruction of modal logic. " (i "Mathematical Structures in Computer Science") ", 11:511–540, 2001. " (i "Workshop on Intuitionistic Modal Logics and Applications (IMLA'99)") "特邀报告的笔记, Trento, Italy, 1999年7月.")
    ("pfenning15" "Pfenning, Griffith" "2015"
     "Frank Pfenning and Dennis Griffith. Polarized substructural session types. In A. Pitts, editor, " (i "Proceedings of the 18th International Conference on Foundations of Software Science and Computation Structures (FoSSaCS 2015)") ", pages 3–22, London, England, 2015年4月. Springer LNCS 9034. 特邀报告.")
    ("pfenning23" "Pfenning, Pruiksma" "2023"
     "Frank Pfenning and Klaas Pruiksma. Relating message passing and shared memory, proof-theoretically. In S. Jongmans and A. Lopes, editors, " (i "25th International Conference on Coordination Models and Languages (COORDINATION 2023)") ", pages 3–27, Lisbon, Portugal, 2023年6月. Springer LNCS 13908. 特邀报告的笔记.")
    ("pfenning99" "Pfenning, Schürmann" "1999"
     "Frank Pfenning and Carsten Schürmann. System description: Twelf — a meta-logical framework for deductive systems. In H. Ganzinger, editor, " (i "Proceedings of the 16th International Conference on Automated Deduction (CADE-16)") ", pages 202–206, Trento, Italy, 1999年7月. Springer-Verlag LNAI 1632.")
    ("pientka15" "Pientka, Cave" "2015"
     "Brigitte Pientka and Andrew Cave. Inductive Beluga: Programming proofs. In A. Felty and A. Middeldorp, editors, " (i "25th International Conference on Automated Deduction (CADE 2015)") ", pages 272–281, Berlin, Germany, 2015年8月. Springer LNCS 9195.")
    ("polakow00" "Polakow" "2000"
     "Jeff Polakow. Linear logic programming with an ordered context. In M. Gabbrielli and F. Pfenning, editors, " (i "Conference on Principles and Practice of Declarative Programming (PPDP 2000)") ", pages 68–79, Montreal, Canada, 2000年9月. ACM.")
    ("polakow01" "Polakow" "2001"
     "Jeff Polakow. " (i "Ordered Linear Logic and Applications") ". PhD thesis, Department of Computer Science, Carnegie Mellon University, 2001年8月.")
    ("prawitz65" "Prawitz" "1965"
     "Dag Prawitz. " (i "Natural Deduction") ". Almquist &amp; Wiksell, Stockholm, 1965.")
    ("pruiksma18" "Pruiksma等人" "2018"
     "Klaas Pruiksma, William Chargin, Frank Pfenning, and Jason Reed. Adjoint logic. 未发表的手稿, 2018年4月. " (url "http://www.cs.cmu.edu/~fp/papers/adjoint18b.pdf") ".")
    ("pruiksma21" "Pruiksma, Pfenning" "2021"
     "Klaas Pruiksma and Frank Pfenning. A message-passing interpretation of adjoint logic. " (i "Journal of Logical and Algebraic Methods in Programming") ", 120(100637), 2021.")
    ("pruiksma22" "Pruiksma, Pfenning" "2022"
     "Klaas Pruiksma and Frank Pfenning. Back to futures. " (i "Journal of Functional Programming") ", 32:e6, 2022.")
    ("reed09modal" "Reed" "2009a"
     "Jason Reed. A judgmental deconstruction of modal logic. 未发表的手稿, 2009年5月. " (url "http://www.cs.cmu.edu/~jcreed/papers/jdml2.pdf") ".")
    ("reed09" "Reed" "2009b"
     "Jason C. Reed. " (i "A Hybrid Logical Framework") ". PhD thesis, Carnegie Mellon University, 2009年9月. Technical Report CMU-CS-09-155.")
    ("reed10" "Reed, Pfenning" "2010"
     "Jason C. Reed and Frank Pfenning. Focus-preserving embeddings of substructural logics in intuitionistic logic. 未发表的手稿, 2010年1月. " (url "http://www.cs.cmu.edu/~fp/papers/substruct10.pdf") ".")
    ("reynolds83" "Reynolds" "1983"
     "John C. Reynolds. Types, abstraction, and parametric polymorphism. In R.E.A. Mason, editor, " (i "Information Processing 83") ", pages 513–523. Elsevier, 1983年9月.")
    ("reynolds02" "Reynolds" "2002"
     "John C. Reynolds. Separation logic: A logic for shared mutable data structures. In " (i "Proceedings of the 17th Symposium on Logic in Computer Science") ", pages 55–74, Copenhagen, Denmark, 2002年7月. IEEE Computer Society.")
    ("sano23" "Sano等人" "2023"
     "Chuta Sano, Ryan Kavanagh, and Brigitte Pientka. Mechanizing session-types using a structural view: Enforcing linearity without linearity. In " (i "Proceedings of the ACM on Programming Languages") ", volume 7 (OOPSLA2), pages 374–399. ACM, 2023. 扩展版本见" (url "https://arxiv.org/abs/2309.12466") ".")
    ("schacknielsen11" "Schack-Nielsen" "2011"
     "Anders Schack-Nielsen. " (i "Implementing Substructural Logical Frameworks") ". PhD thesis, IT University of Copenhagen, 2011年1月.")
    ("schacknielsen08" "Schack-Nielsen, Schürmann" "2008"
     "Anders Schack-Nielsen and Carsten Schürmann. Celf - a logical framework for deductive and concurrent systems. In A. Armando, P. Baumgartner, and G. Dowek, editors, " (i "Proceedings of the 4th International Joint Conference on Automated Reasoning (IJCAR'08)") ", pages 320–326, Sydney, Australia, 2008年8月. Springer LNCS 5195.")
    ("schurmann00" "Schürmann" "2000"
     "Carsten Schürmann. " (i "Automating the Meta Theory of Deductive Systems") ". PhD thesis, Department of Computer Science, Carnegie Mellon University, 2000年8月. Technical Report CMU-CS-00-146.")
    ("simmons12" "Simmons" "2012"
     "Robert J. Simmons. " (i "Substructural Logical Specifications") ". PhD thesis, Carnegie Mellon University, 2012年11月. Technical Report CMU-CS-12-142.")
    ("smaragdakis10" "Smaragdakis, Bravenboer" "2010"
     "Yannis Smaragdakis and Martin Bravenboer. Using Datalog for fast and easy program analysis. In O. de Moor, G. Gottlob, T. Furche, and A. Sellers, editors, " (i "Datalog Reloaded") ", pages 245–251, Oxford, UK, 2010年3月. Springer LNCS 6702. Revised selected papers.")
    ("somayyajula22" "Somayyajula, Pfenning" "2022"
     "Siva Somayyajula and Frank Pfenning. Type-based termination for futures. In " (i "7th International Conference on Formal Structures for Computation and Deduction (FSCD 2022)") ", pages 12:1–12:21, Haifa, Israel, 2022年8月. LIPIcs 228.")
    ("somayyajula23" "Somayyajula, Pfenning" "2023"
     "Siva Somayyajula and Frank Pfenning. Dependent type refinements for futures. In M. Kerjean and P. Levy, editors, " (i "39th International Conference on Mathematical Foundations of Programming Semantics (MFPS 2023)") ", Bloomington, Indiana, USA, 2023年6月. 初步版本.")
    ("strom86" "Strom, Yemini" "1986"
     "Robert E. Strom and Shaula Yemini. Typestate: A programming language concept for enhancing software reliability. " (i "IEEE Transactions on Software Engineering") ", 12(1):157–171, 1986.")
    ("tarski31" "Tarski" "1931"
     "Alfred Tarski. The concept of truth in formalized languages. In John Corcoran and J. H. Woodger, editors, " (i "Logic, Semantics, Metamathematics") ", pages 152–278. Clarendon Press, Oxford, 1956. 译自1931年的一篇论文.")
    ("vollmer17" "Vollmer等人" "2017"
     "Michael Vollmer, Sarah Spall, Buddhika Chamith, Laith Sakka, Chaitanya Koparkar, Milind Kulkarni, Sam Tobin-Hochstadt, and Ryan R. Newton. Compiling tree transforms to operate on packed representations. In Peter Müller, editor, " (i "31st European Conference on Object-Oriented Programming (ECOOP 2017)") ", pages 26:1–26:29, Barcelona, Spain, 2017年6月. LIPIcs 74.")
    ("vollmer19" "Vollmer等人" "2019"
     "Michael Vollmer, Chaitanya Koparkar, Mike Rainey, Laith Sakka, and Milind Kulkarni. LoCal: A language for programs operating on serialized data. In Kathryn McKinley and Kathleen Fisher, editors, " (i "40th Conference on Programming Language Design and Implementation (PLDI 2019)") ", pages 48–62, Phoenix, Arizona, 2019年6月. ACM.")
    ("voronkov92" "Voronkov" "1992"
     "Andrei Voronkov. Theorem proving in non-standard logics based on the inverse method. In Deepak Kapur, editor, " (i "11th International Conference on Automated Deduction (CADE 1992)") ", pages 648–662, Saratoga Springs, New York, 1992. Springer LNAI 607.")
    ("wadler12" "Wadler" "2012"
     "Philip Wadler. Propositions as sessions. In " (i "Proceedings of the 17th International Conference on Functional Programming (ICFP 2012)") ", pages 273–286, Copenhagen, Denmark, 2012年9月. ACM Press.")
    ("watkins02" "Watkins等人" "2002"
     "Kevin Watkins, Iliano Cervesato, Frank Pfenning, and David Walker. A concurrent logical framework I: Judgments and properties. Technical Report CMU-CS-02-101, Department of Computer Science, Carnegie Mellon University, 2002. 2003年5月修订.")
    ("watkins04" "Watkins等人" "2004"
     "Kevin Watkins, Iliano Cervesato, Frank Pfenning, and David Walker. A concurrent logical framework: The propositional fragment. In S. Berardi, M. Coppo, and F. Damiani, editors, " (i "Types for Proofs and Programs") ", pages 355–377. Springer-Verlag LNCS 3085, 2004. Revised selected papers from the " (i "Third International Workshop on Types for Proofs and Programs") ", Torino, Italy, 2003年4月.")
    ("weeks06" "Weeks" "2006"
     "Stephen Weeks. Whole-program compilation in MLton. In Andrew Kennedy and François Pottier, editors, " (i "Proceedings of the Workshop on ML") ", Portland, Oregon, 2006年9月. ACM. 幻灯片见" (url "http://www.mlton.org/References.attachments/060916-mlton.pdf") ".")
    ("whaley05" "Whaley等人" "2005"
     "John Whaley, Dzintars Avots, Michael Carbin, and Monica S. Lam. Using Datalog and binary decision diagrams for program analysis. In K. Yi, editor, " (i "Proceedings of the 3rd Asian Symposium on Programming Languages and Systems (APLAS'05)") ", pages 97–118. Springer LNCS 3780, 2005年11月.")
    ("willsey16" "Willsey等人" "2016"
     "Max Willsey, Rokhini Prabhu, and Frank Pfenning. Design and implementation of Concurrent C0. In " (i "Fourth International Workshop on Linearity") ", pages 73–82. EPTCS 238, 2016年6月.")))
