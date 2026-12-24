#lang racket
(provide imp3_p8)
(require "imp3_defs.rkt")
(define imp3_p8
  (list
   (H2 "参考文献")
   (Ul
    (Bib "Abe84" "Abelson, H. and Sussman, G. " (I "Structure and Interpretation of Computer Programs")
         ", MIT Press (1984).")
    (Bib "Aho77" "Aho, A.V. and Ullman, J.D. " (I "Principles of Compiler Design")
         ", Addison-Wesley Publishing Company (1979)." " {译注: 原文如此, 键为77而年份为1979.}")
    (Bib "Amb84" "Ambler, A., Private communication (March 1984).")
    (Bib "And82" "Anderson, T. " (Q "The Design of a Multiprocessor Development System,")
         " MIT Laboratory for Computer Science Technical Report TR 279 (September 1982).")
    (Bib "Arv77" "Arvind, Gostelow, K.P. and Plouffe, W. " (Q "Indeterminacy, Monitors, and Dataflow,")
         " " (I "Proceedings of the Sixth ACM Symposium on Operating Systems Principles")
         " (November 1977), 159&ndash;169.")
    (Bib "Bac72" "(未引用) Backus, J. " (Q "Reduction Languages and Variable-Free Programming")
         " IBM Research Report RJ1010, Yorktown Heights, New York (April 1972).")
    (Bib "Bac73" "(未引用) Backus, J. "
         (Q "Programming Language Semantics and Closed Applicative Languages,")
         " IBM Research Report RJ1245, Yorktown Heights, New York (July 1973).")
    (Bib "Bac78" "Backus, J. "
         (Q "Can Programming Be Liberated from the von Neumann Style? A Functional Style and its Algebra of Programs,")
         " " (I "CACM 21") ", 8 (August 1978), pp. 613&ndash;641.")
    (Bib "Bac81" "(未引用) Backus, J. "
         (Q "Is Computer Science Based on the Wrong Fundamental Concept of Program? An Extended Concept,")
         " in " (I "Algorithmic Languages")
         ", ed. Bakker, Vliet, IFIP, North-Holland Publishing Co. (1981), pp. 133&ndash;165.")
    (Bib "Bac82" "(未引用) Backus, J. " (Q "Function Level Computing,") " " (I "IEEE Spectrum 19")
         ", 8 (1982), pp. 22&ndash;27.")
    (Bib "Bak77" "Baker, H.G. Jr. and Hewitt, C. " (Q "The Incremental Garbage Collection of Processes,")
         " " (I "Proceedings of the Symposium on Artificial Intelligence and Programming Languages")
         ", published as " (I "SIGPLAN Notices 12") ", 8 (August 1977), pp. 55&ndash;59.")
    (Bib "Bar86" "Bartley, D.H. and Jensen, J.C. " (Q "The Implementation of PC Scheme,") " "
         (I "Proceedings of the 1986 ACM Conference on Lisp and Functional Programming")
         " (1986), pp. 86&ndash;93.")
    (Bib "Ber75" "Berkling, K. " (Q "Reduction Languages for Reduction Machines,")
         " Second Annual Symposium on Computer Architecture (1975), pp. 133&ndash;138.")
    (Bib "Bri73" "Brinch Hansen, P. " (Q "Concurrent Programming Concepts,") " " (I "Computer Surveys 5")
         ", 4 (December 1973), pp. 223&ndash;245.")
    (Bib "Bri78" "Brinch Hansen, P. " (Q "Distributed Processes: A Concurrent Programming Concept,") " "
         (I "CACM 21") ", 11 (November 1978), pp. 934&ndash;941.")
    (Bib "Brg81" "Burge, W.H. " (Q "ISWIM Programming Manual,")
         " IBM Research Report RA129, Yorktown Heights, New York (November 1981).")
    (Bib "Bur81" "Burton, F.W. and Sleep, M.R. "
         (Q "Executing Functional Programs on a Virtual Tree of Processors,") " "
         (I "Proceedings of the 1981 ACM Conference on Functional Programming Languages and Computer Architecture")
         " (1981), pp. 187&ndash;194.")
    (Bib "Car83" "Cardelli, L. " (Q "The Functional Abstract Machine,")
         " Bell Labs Technical Memorandum TM-83-11271-1, Bell Labs Technical Report TR-107 (1983).")
    (Bib "Car83a" "Cardelli, L. " (Q "ML under Unix,") " User's manual for Unix ML implementation (1983).")
    (Bib "Car84" "Cardelli, L. " (Q "Compiling a Functional Language,") " "
         (I "Conference Record of the 1984 ACM Symposium on Lisp and Functional Programming")
         " (1984), pp. 208&ndash;217.")
    (Bib "Chu41" "Church, A. " (Q "The Calculi of Lambda Conversion,") " "
         (I "Annals of Mathematics Studies 6") ", Princeton University Press (1941).")
    (Bib "Cli84" "Clinger, W. " (Q "The Scheme 311 Compiler: An Exercise in Denotational Semantics,") " "
         (I "Conference Record of the 1984 ACM Symposium on Lisp and Functional Programming")
         " (1984), pp. 356&ndash;364.")
    (Bib "Cur58" "Curry, H.B. and Feys, R. " (Q "Combinatory Logic,")
         " North-Holland Publishing Company, Amsterdam (1958).")
    (Bib "Dan83" "Danforth, S.H. "
         (I "DOT, a Distributed Operating System Model of a Tree-structured Multiprocessor")
         ", Proceedings of the 1983 International Conference on Parallel Processing (1983), pp. 194&ndash;201.")
    (Bib "Dan83a" "Danforth, S.H. "
         (I "DOT, a Distributed Operating System Model of a Tree-structured Multiprocessor")
         ", Ph.D. dissertation, University of North Carolina at Chapel Hill (1983).")
    (Bib "Dar81" "Darlington, J. and Reeve, M. "
         (Q "ALICE: A Multi-Processor Reduction Machine for the Parallel Evaluation of Applicative Languages,")
         " "
         (I "Proceedings of the 1981 ACM Conference on Functional Programming Languages and Computer Architecture")
         " (1981), pp. 65&ndash;76.")
    (Bib "Den79" "Dennis, J. " (Q "The Varieties of Data Flow Computers,") " "
         (I "First International Conference on Distributed Computing Systems")
         " (October 1979), pp. 430&ndash;439.")
    (Bib "Dig81" "Digital Equipment Corp. " (Q "VAX Architecture Handbook") " (1981).")
    (Bib "Dij68" "Dijkstra, E. W. " (Q "Co-operating Sequential Processes,") " "
         (I "Programming Languages") " ed. F. Genuys, Academic Press, New York (1968) pp. 43&ndash;112.")
    (Bib "Dyb83" "Dybvig, R.K. " (Q "C-Scheme,")
         " Indiana University Computer Science Department Master's Thesis, Technical Report 149 (1983).")
    (Bib "Dyb87" "Dybvig, R.K. " (I "The Scheme Programming Language") ", Prentice-Hall (1987).")
    (Bib "Fel79" "(未引用) Feldman, J.A. " (Q "High Level Programming for Distributed Computing,") " "
         (I "CACM 22") ", 6, pp. 353&ndash;367, (1979).")
    (Bib "Fil84" "Filman, R.E. and Friedman, D.P. "
         (I "Coordinated Computing: Tools and Techniques for Distributed Software")
         ", McGraw-Hill (1984).")
    (Bib "Fra79" "Frank, G.A. " (I "Virtual Memory Systems for Closed Applicative Language Interpreters")
         ", Ph.D. dissertation, Department of Computer Science, University of North Carolina at Chapel Hill (1979).")
    (Bib "Fra84" "Frank, G.A., Siddall, W.E., and Stanat, D.F. "
         (Q "Virtual Memory Schemes for an FFP Machine,") " "
         (I "International Workshop on High-Level Computer Architecture 84")
         " (May 1984), pp. 8.37&ndash;8.45.")
    (Bib "Fri76" "Friedman, D.P. and Wise, D.S. " (Q "Cons Should Not Evaluate its Arguments,") " in "
         (I "Automata, Languages and Programming")
         ", eds. Michaelson, S., and Milner, R., Edinburgh University Press (1976), pp. 257&ndash;284.")
    (Bib "Fri79" "(未引用) Friedman, D.P. and Wise, D.S. "
         (Q "An Approach to Fair Applicative Multiprogramming,") " "
         (I "Proceedings of the International Symposium on the Semantics of Concurrent Computation")
         ", LNCS 70, ed. G. Kahn, Springer-Verlag (1979), pp. 203&ndash;225.")
    (Bib "Fri84" "Friedman, D.P., Haynes, C.T., Kohlbecker, E. and Wand, M. "
         (Q "Scheme 84 Interim Reference Manual,")
         " Indiana University Computer Science Department Technical Report 153 (January 1985).")
    (Bib "Gab84" "Gabriel, R.P. and McCarthy, J. " (Q "Queue-based Multi-processing Lisp,") " "
         (I "Conference Record of the 1984 ACM Symposium on Lisp and Functional Programming")
         " (1984), pp. 25&ndash;44.")
    (Bib "Gol83" "Goldberg, A. and Robson, D. " (I "Smalltalk-80: The Language and its Implementation")
         ", Addison-Wesley (1983).")
    (Bib "Gor79" "Gordon, M., Milner, R. and Wadsworth, C. " (Q "Edinburgh LCF,")
         " LNCS 78, Springer-Verlag Publishing Company (1979).")
    (Bib "Gor79a" "(未引用) Gordon, M.J.C. "
         (I "The Denotational Description of Programming Languages: An Introduction")
         ", Springer-Verlag Publishing Company (1979).")
    (Bib "Got83" "Gottlieb, A. et al. "
         (Q "The NYU Ultracomputer&ndash;Designing an MIMD Shared Memory Parallel Computer,") " "
         (I "IEEE Transactions on Computers C-32") ", 2 (1983), pp. 175&ndash;189.")
    (Bib "Gri81" "Grit, D.H. and Page, R.L. "
         (Q "Deleting Irrelevant Tasks in an Expression-Oriented Multiprocessor System,") " "
         (I "ACM Transactions on Programming Languages and Systems 3")
         ", 1 (January 1981), pp. 49&ndash;59.")
    (Bib "Hal84" "Halstead, R.H. Jr. " (Q "Implementation of Multilisp: Lisp on a Multiprocessor,") " "
         (I "Conference Record of the 1984 ACM Symposium on Lisp and Functional Programming")
         " (1984), pp. 9&ndash;17.")
    (Bib "Hay86" "Haynes, C.T., Friedman, D.P., and Wand, M. "
         (Q "Obtaining Coroutines with Continuations,") " " (I "Journal of Computer Languages 11")
         ", 3/4 (1986), pp. 143&ndash;153.")
    (Bib "Hen76" "Henderson, P. and Morris, J.H. " (Q "A Lazy Evaluator,") " "
         (I "Conference Record of the Third Annual ACM Symposium on Principles of Programming Languages")
         " (1976), pp. 95&ndash;103.")
    (Bib "Hew77" "(未引用) Hewitt, C.A. and Yonezawa, A. " (Q "Modelling Distributed Systems,")
         " Massachusetts Institute of Technology Artificial Intelligence Memo 428, MIT AI Lab, Cambridge (1977).")
    (Bib "Hoa76" "Hoare, C.A.R. " (Q "Communicating Sequential Processes,") " " (I "CACM 21")
         ", 8 (October 1976), pp. 666&ndash;677.")
    (Bib "Hud82" "Hudak, P. and Keller, R.M. "
         (Q "Garbage Collection and Task Deletion in Distributed Applicative Processing Systems,") " "
         (I "Conference Record of the 1982 ACM Symposium on Lisp and Functional Programming")
         " (August 1982), pp. 168&ndash;178.")
    (Bib "Hug82" "Hughes, R.J.M. "
         (Q "Super Combinators: A New Implementation Method for Applicative Languages,") " "
         (I "Conference Record of the 1982 ACM Symposium on Lisp and Functional Programming")
         " (August 1982), pp. 1&ndash;10.")
    (Bib "Ing78" "Ingalls, D.H.H. " (Q "The Smalltalk-76 Programming System Design and Implementation,")
         " "
         (I "Conference Record of the Fifth Annual ACM Symposium on Principles of Programming Languages")
         " (1978), pp. 9&ndash;16.")
    (Bib "Ive62" "Iverson, K. A Programming Language, John Wiley and Sons (1962).")
    (Bib "Jen74" "Jensen, K. and Wirth, N. " (I "Pascal User Manual and Report")
         ", 2d. ed., Springer-Verlag (1974).")
    (Bib "Kel79" "Keller, R., Lindstrom, G. and Patil, S. "
         (Q "A Loosely-coupled Applicative Multi-processing System,") " "
         (I "AFIPS Conference Proceedings 48") " (1979), pp. 613&ndash;622.")
    (Bib "Ker78" "Kernighan, B.W. and Ritchie, D.M. " (I "The C Programming Language")
         ", Prentice-Hall, 1978.")
    (Bib "Kie79" "(未引用) Kieburtz, R.B. "
         (Q "A Hierarchical Multicomputer for Problem-Solving by Decomposition,") " "
         (I "First International Conference on Distributed Computing Systems")
         " (October 1979), pp. 63&ndash;71.")
    (Bib "Knu85" "Knuth, D.E. " (I "The Art of Computer Programming, Vol I: Fundamental Algorithms")
         ", 2d. ed., Addison Wesley (1985), pp. 78&ndash;79.")
    (Bib "Koh86" "Kohlbecker, E. " (I "Syntactic Extensions in the Programming Language Lisp")
         ", Ph.D. Dissertation, Indiana University (1986).")
    (Bib "Kra86" "Kranz, D., Kelsey, R., Rees, J., Hudak, P., Philbin, J., and Adams, N. "
         (Q "Orbit: An optimizing compiler for Scheme,") " "
         (I "Proceedings of the SIGPLAN '86 Symposium on Compiler Construction") ", published as "
         (I "SIGPLAN Notices 21") ", 7 (July 1986), pp. 219&ndash;233.")
    (Bib "Lan64" "Landin, P.J. " (Q "The Mechanical Evaluation of Expressions,") " "
         (I "Computer Journal 6") ", 4 (1964), pp. 308&ndash;320.")
    (Bib "Lan65" "Landin, P.J. " (Q "An Abstract Machine for Designers of Computing Languages,")
         " IFIP 65 (1965), pp. 438&ndash;439.")
    (Bib "Mag79" "Magó, G.A. " (Q "A Cellular, Language-directed Computer Architecture,") " "
         (I "Proceedings of the First Caltech Conference on VLSI") " (1979), pp. 447&ndash;452.")
    (Bib "Mag79a" "Magó, G.A. "
         (Q "A Network of Microprocessors to Execute Reduction Languages Parts I and II,") " "
         (I "International Journal of Computer and Information Science 8")
         ", 5 and 6 (October, December 1979), pp. 349&ndash;385 and 435&ndash;471.")
    (Bib "Mag80" "Magó, G.A. " (Q "A Cellular Computer Architecture for Functional Programming,") " "
         (I "IEEE Computer Society COMPCOM") " (Spring 1980), pp. 179&ndash;187.")
    (Bib "Mag81" "(未引用) Magó, G.A. "
         (Q "Copying Operands versus Copying Results: a Solution to the Problem of Large Operands in FFP's,")
         " "
         (I "Proceedings of the 1981 ACM Conference on Functional Programming Languages and Computer Architecture")
         " (1981), pp. 93&ndash;97.")
    (Bib "Mag82" "(未引用) Magó, G.A. " (Q "Data Sharing in an FFP machine,") " "
         (I "Conference Record of the 1982 ACM Symposium on Lisp and Functional Programming")
         " (August 1982), pp. 201&ndash;207.")
    (Bib "Mag84" "Magó, G.A. and Middleton, D. " (Q "The FFP Machine&mdash;A Progress Report,") " "
         (I "International Workshop on High-Level Computer Architecture 84")
         " (May 1984), pp. 5.13&ndash;5.25.")
    (Bib "Mag85" "Magó, G.A. " (Q "Making Parallel Computation Simple: The FFP Machine,") " "
         (I "IEEE Computer Society COMPCOM") " (Spring 1985), pp. 179&ndash;187.")
    (Bib "Mag87" "Magó, G.A. and Partain, W. "
         (Q "Implementing Dynamic Arrays: A Challenge to High-Performance Machines,")
         " to be presented at the 2nd Annual International Supercomputing Conference (May 1987).")
    (Bib "Mar83" "Marti, J. and Fitch, J. " (Q "The Bath Concurrent Lisp Machine,") " "
         (I "Proceedings EUROCAL '83") ", Springer-Verlag LNCS 162 (March 1983), pp. 78&ndash;90.")
    (Bib "McC60" "McCarthy, J. "
         (Q "Recursive Functions of Symbolic Expressions and Their Computation by Machine,") " "
         (I "CACM 3") " (April 1960), pp. 184&ndash;195.")
    (Bib "McD80" "McDermott, D. "
         (Q "An Efficient Environment Allocation Scheme in an Interpreter for a Lexically-Scoped Lisp,")
         " " (I "Conference Record of the 1980 Lisp Conference") " (August 1980), pp. 154&ndash;162.")
    (Bib "Men84" "Mendelson, E. " (I "Introduction to Mathematical Logic")
         ", D. Van Nostrand Company, Inc. (1984), pp. 102&ndash;104.")
    (Bib "Mid87" "Middleton, D. " (I "Alternative Program Representations in the FFP Machine")
         ", Ph.D. dissertation, University of North Carolina at Chapel Hill (1987).")
    (Bib "Mil84" "Milner, R. " (Q "A Proposal for Standard ML,") " "
         (I "Conference Record of the 1984 ACM Symposium on Lisp and Functional Programming")
         " (1984), pp. 184&ndash;197.")
    (Bib "Nau63" "Naur, P. et al., " (Q "Revised Report on the Algorithmic Language ALGOL 60,") " "
         (I "Communications of the ACM 6") ", 1, January 1963, 1&ndash;17.")
    (Bib "Pag81" "Page, R., Conant, M.G. and Grit, D.H. "
         (Q "If-then-else as a Concurrency Inhibitor in Eager Beaver Evaluation,") " "
         (I "Proceedings of the 1981 ACM Conference on Functional Programming Languages and Computer Architecture")
         " (1981), pp. 179&ndash;186.")
    (Bib "Pri80" "(未引用) Prini, G. " (Q "Explicit Parallelism in Lisp-Like Languages,") " "
         (I "Conference Record of the 1980 Lisp Conference") " (August 1980), pp. 13&ndash;18.")
    (Bib "Ran64" "Randell, B. and Russell, L.J. "
         (I "ALGOL 60 Implementation: The Translation and Use of ALGOL 60 Programs on a Computer,")
         " Academic Press (1964).")
    (Bib "Ree82" "Rees, J.A. and Adams, N.I. "
         (Q "T: A Dialect of Lisp, or LAMBDA: The Ultimate Software Tool,") " "
         (I "Conference Record of the 1982 ACM Symposium on Lisp and Functional Programming")
         " (August 1982), pp. 114&ndash;122.")
    (Bib "Ree86" "Rees, J.A. and Clinger, W., eds. "
         (Q "The Revised" (Sup "3") " Report on the Algorithmic Language Scheme,") " " (I "Sigplan Notices 21")
         ", 12, December 1986.")
    (Bib "Rev83" "(未引用) Revesz, G. " (Q "Axioms for the Theory of Lambda-Conversion,")
         " Tulane University Technical Report 83-111 (October 1983).")
    (Bib "Rev84" "Revesz, G. " (Q "An Extension of Lambda-Calculus for Functional Programming,") " "
         (I "Journal of Logic Programming 1984") ", 1 (1984).")
    (Bib "Rey72" "Reynolds, J.C. " (Q "Definitional Interpreters for Higher-Order Programming Languages,")
         " " (I "Proceedings of the 25th ACM National Conference") " (1972), pp. 717&ndash;740.")
    (Bib "Ros82" "Rosser, J.B. " (Q "Highlights of the History of the Lambda-Calculus,") " "
         (I "Conference Record of the 1982 ACM Symposium on Lisp and Functional Programming")
         " (August 1982), pp. 216&ndash;225.")
    (Bib "Smi82" "Smith, B.C. " (I "Reflection and Semantics in a Procedural Language")
         ", Massachusetts Institute of Technology LCS-TR 272 (1982).")
    (Bib "Smi84" "(未引用) Smith, B.T. " (Q "Logic Programming on an FFP machine,") " "
         (I "Proceedings of the 1984 International Symposium on Logic Programming")
         " (February 1984), pp. 177&ndash;186.")
    (Bib "Sta80" "(未引用) Staples, J. " (Q "Efficient Evaluation of Lambda Expressions: A New Strategy,")
         " University of Queensland Computer Science Technical Report 23 (December 1980).")
    (Bib "Ste77" "Steele, G.L. " (Q "Rabbit: A Compiler for Scheme (A Study in Compiler Optimization),")
         " Massachusetts Institute of Technology Artificial Intelligence Memo 474, MIT AI Lab, Cambridge (1977).")
    (Bib "Ste78" "Steele, G.L. and Sussman, G.J. " (Q "The Revised Report on Scheme,")
         " Massachusetts Institute of Technology Artificial Intelligence Memo 452 (1978).")
    (Bib "Ste81" "Steele, G.L. and Sussman, G.J. " (Q "Design of a Lisp-based Microprocessor,") " "
         (I "CACM 24") ", 11 (November 1981), pp. 628&ndash;645.")
    (Bib "Ste84" "Steele, G.L. " (I "Common Lisp: The Language") ", Digital Press (1984).")
    (Bib "Sto77" "(未引用) Stoy, J.E. "
         (I "Denotational Semantics: The Scott-Strachey Approach to Programming Language Theory")
         ", MIT Press, Cambridge, MA, pp. 38&ndash;77 (1977).")
    (Bib "Sug83" "Sugimoto, S. et al. " (Q "A Multi-Microprocessor System for Concurrent Lisp,") " "
         (I "Proceedings of the 1983 International Conference on Parallel Processing") " (1983).")
    (Bib "Sus75" "Sussman, G.J. and Steele, G.L. "
         (Q "Scheme: an Interpreter for Extended Lambda Calculus,")
         " Massachusetts Institute of Technology Artificial Intelligence Memo 349 (1975).")
    (Bib "Sym84" "Symbolics, Inc. " (I "Symbolics 3600 Technical Summary") ", Cambridge, MA (1984).")
    (Bib "Tre80" "(未引用) Treleaven, P. and Mole, G. "
         (Q "A Multi-processor Reduction System for User-defined Reduction Languages,") " "
         (I "Seventh Annual Symposium on Computer Architecture") " (1980), pp. 121&ndash;130.")
    (Bib "Tur79" "Turner, D.A. " (Q "A New Implementation Technique for Applicative Languages,") " "
         (I "Software Practice and Experience 19") " (1979), pp. 31&ndash;34.")
    (Bib "Tur82" "Turner, D.A. " (Q "Recursion Equations as a Programming Language,") " in "
         (I "Functional Programming and its Applications")
         ", eds. Darlington, J., Henderson, P., and Turner, D.A., Cambridge University Press (1982), pp. 253&ndash;280.")
    (Bib "Tur84" "(未引用) Turner, D.A. " (Q "Functional Programs as Executable Specifications,") " "
         (I "Phi. Trans. R. Soc. Lond. A") ", 312 (1984), pp. 363&ndash;388.")
    (Bib "Tur86" "Turner, D.A. " (Q "An Overview of Miranda,") " " (I "SIGPLAN Notices 21")
         ", 12 (December 1986), pp. 158&ndash;166.")
    (Bib "Wad71" "Wadsworth, C.P. " (I "Semantics and Pragmatics of the") " " $lambda (I "-Calculus")
         ", Ph.D. Dissertation, Oxford University (1971).")
    (Bib "Wag83" "(未引用) Wagner, R. A. " (Q "The Boolean Vector Machine,") " "
         (I "Proceedings of the 10th International Symposium on Computer Architecture")
         " (June 1983), pp. 59&ndash;66.")
    (Bib "Wan80" "(未引用) Wand, M. " (Q "Continuation-Based Multiprocessing,") " "
         (I "Conference Record of the 1980 Lisp Conference") " (August 1980), pp. 19&ndash;28.")
    (Bib "Wan82" "(未引用) Wand, M. " (Q "Semantics-Directed Machine Architecture,") " "
         (I "Conference Record of the Ninth ACM Symposium on Principles of Programming Languages")
         " (1982), 234&ndash;241.")
    (Bib "Wan82a" "(未引用) Wand, M. "
         (Q "Deriving Target Code as a Representation of Continuation Semantics,") " "
         (I "ACM Transactions on Programming Languages and Systems 4")
         ", 3 (July 1982), pp. 496&ndash;517.")
    (Bib "Who84" "Wholey, S. and Fahlman, S.E. " (Q "The Design of an Instruction Set for Common Lisp,")
         " " (I "Conference Record of the 1984 ACM Symposium on Lisp and Functional Programming")
         " (1984), pp. 150&ndash;166.")
    (Bib "Wis82" "Wise, D.S. " (Q "Interpreters for Functional Programming,") " in "
         (I "Functional Programming and its Applications")
         ", eds. Darlington, J., Henderson, P., and Turner, D.A., Cambridge University Press (1982), pp. 253&ndash;280.")
    (Bib "Wis85" "(未引用) Wise, D.S. " (Q "The Applicative Style of Programming,") " " (I "ABACUS 2")
         ", 2, Springer-Verlag, New York (1985), pp. 20&ndash;32."))))
