#lang racket
(provide jgs_p14)
(require "jgs_defs.rkt")
(define (Bib n . html*)
  (keyword-apply P '(#:attr*) `(((id ,(format "bib-~a" n))))
                 (format "[~a] " n) html*))
(define jgs_p14
  (list
   (H2 "参考文献")
   (Bib 1 "ACM, "
        (I "Partial Evaluation and Semantics-Based Program Manipulation, New Haven, Connecticut (Sigplan Notices, vol. 26, no. 9, September 1991)")
        ", New York: ACM, 1991.")
   (Bib 2 "ACM, "
        (I "Partial Evaluation and Semantics-Based Program Manipulation, San Francisco, California, June 1992 (Technical Report YALEU/DCS/RR-909)")
        ", New Haven, CT: Yale University, 1992.")
   (Bib 3 "A.V. Aho and S.C. Johnson, "
        (Q "LR parsing")
        ", "
        (I "Computing Surveys")
        ", 6(2):99–124, 1974.")
   (Bib 4 "A.V. Aho, R. Sethi, and J.D. Ullman, "
        (I "Compilers: Principles, Techniques, and Tools")
        ", Reading, MA: Addison-Wesley, 1986.")
   (Bib 5 "M. Ajtai, J. Komlos, and E. Szemeredi, "
        (Q "Sorting in " (: $c (Mo "log") $n) " parallel steps")
        ", "
        (I "Combinatorica")
        ", 3:1–19, 1983.")
   (Bib 6 "L.O. Andersen, "
        (Q "C program specialization")
        ", Master's thesis, DIKU, University of Copenhagen, Denmark, December 1991. Student Project 91-12-17.")
   (Bib 7 "L.O. Andersen, "
        (I "C Program Specialization")
        ", Technical Report 92/14, DIKU, University of Copenhagen, Denmark, May 1992.")
   (Bib 8 "L.O. Andersen, "
        (Q "Partial evaluation of C and automatic compiler generation (extended abstract)")
        ", in U. Kastens and P. Pfahler (eds.), "
        (I "Compiler Construction, Paderborn, Germany, October 1992 (Lecture Notes in Computer Science, vol. 641)")
        ", pp. 251–257, Berlin: Springer-Verlag, 1992.")
   (Bib 9 "L.O. Andersen, "
        (Q "Self-applicable C program specialization")
        ", in "
        (I "Partial Evaluation and Semantics-Based Program Manipulation, San Francisco, California, June 1992 (Technical Report YALEU/DCS/RR-909)")
        ", pp. 54–61, New Haven, CT: Yale University, June 1992.")
   (Bib 10 "L.O. Andersen, "
        (Q "Binding-time analysis and the taming of C pointers")
        ", in "
        (I "Partial Evaluation and Semantics-Based Program Manipulation, Copenhagen, Denmark, June 1993")
        ", New York: ACM, 1993. To appear.")
   (Bib 11 "L.O. Andersen and C.K. Gomard, "
        (Q "Speedup analysis in partial evaluation (preliminary results)")
        ", in "
        (I "Partial Evaluation and Semantics-Based Program Manipulation, San Francisco, California, June 1992 (Technical Report YALEU/DCS/RR-909)")
        ", pp. 1–7, New Haven, CT: Yale University, 1992.")
   (Bib 12 "L.O. Andersen and C. Mossin, "
        (Q "Binding time analysis via type inference")
        ". Student Project 90-10-12, DIKU, University of Copenhagen, Denmark, October 1990.")
   (Bib 13 "A. Appel, "
        (Q "Reopening closures")
        ". Personal communication, January 1988.")
   (Bib 14 "W.-Y. Au, D. Weise, and S. Seligman, "
        (Q "Generating compiled simulations using partial evaluation")
        ", in "
        (I "28th Design Automation Conference")
        ", pp. 205–210, New York: IEEE, June 1991.")
   (Bib 15 "L. Augustsson, "
        (Q "Compiling pattern matching")
        ", in J.-P. Jouannaud (ed.), "
        (I "Functional Programming Languages and Computer Architecture, Nancy, France, 1985 (Lecture Notes in Computer Science, vol. 201)")
        ", pp. 368–381, Berlin: Springer-Verlag, 1985.")
   (Bib 16 "H.P. Barendregt, "
        (I "The Lambda Calculus: Its Syntax and Semantics")
        ", Amsterdam: North-Holland, second edition, 1984.")
   (Bib 17 "K.E. Batcher, "
        (Q "Sorting networks and their applications")
        ", in "
        (I "Proceedings AFIPS Spring Joint Computer Conference")
        ", pp. 307–314, American Federation of Information Processing Societies, 1968.")
   (Bib 18 "D. Bechet, "
        (Q "Partial evaluation of interaction nets")
        ", in M. Billaud "
        (I "et al.")
        " (eds.), "
        (I "WSA '92, Static Analysis, Bordeaux, France, September 1992. Bigre vols 81–82, 1992")
        ", pp. 331–338, Rennes: IRISA, 1992.")
   (Bib 19 "L. Beckman "
        (I "et al.")
        ", "
        (Q "A partial evaluator, and its use as a programming tool")
        ", "
        (I "Artificial Intelligence")
        ", 7(4):319–357, 1976.")
   (Bib 20 "K. Benkerimi and J.W. Lloyd, "
        (Q "A partial evaluation procedure for logic programs")
        ", in S. Debray and M. Hermenegildo (eds.), "
        (I "Logic Programming: Proceedings of the 1990 North American Conference, Austin, Texas, October 1990")
        ", pp. 343–358, Cambridge, MA: MIT Press, 1990.")
   (Bib 21 "A. Berlin and D. Weise, "
        (Q "Compiling scientific code using partial evaluation")
        ", "
        (I "IEEE Computer")
        ", 23(12):25–37, December 1990.")
   (Bib 22 "A.A. Berlin, "
        (Q "Partial evaluation applied to numerical computation")
        ", in "
        (I "1990 ACM Conference on Lisp and Functional Programming, Nice, France")
        ", pp. 139–150, New York: ACM, 1990.")
   (Bib 23 "R.S. Bird, "
        (Q "Improving programs by the introduction of recursion")
        ", "
        (I "Communications of the ACM")
        ", 20(11):856–863, 1977.")
   (Bib 24 "D. Bjørner, A.P. Ershov, and N.D. Jones (eds.), "
        (I "Partial Evaluation and Mixed Computation. Proceedings of the IFIP TC2 Workshop, Gammel Avernæs, Denmark, October 1987")
        ", Amsterdam: North-Holland, 1988.")
   (Bib 25 "D. Bjørner and C.B. Jones, "
        (I "Formal Specification and Software Development")
        ", Englewood Cliffs, NJ: Prentice Hall, 1982.")
   (Bib 26 "A. Bondorf, "
        (Q "Towards a self-applicable partial evaluator for term rewriting systems")
        ", in D. Bjørner, A.P. Ershov, and N.D. Jones (eds.), "
        (I "Partial Evaluation and Mixed Computation")
        ", pp. 27–50, Amsterdam: North-Holland, 1988.")
   (Bib 27 "A. Bondorf, "
        (Q "Self-applicable partial evaluation")
        ", Ph.D. thesis, DIKU, University of Copenhagen, Denmark, 1990. Revised version: DIKU Report 90/17.")
   (Bib 28 "A. Bondorf, "
        (Q "Automatic autoprojection of higher order recursive equations")
        ", "
        (I "Science of Computer Programming")
        ", 17:3–34, 1991.")
   (Bib 29 "A. Bondorf, "
        (I "Similix Manual, System Version 3.0")
        ", Technical Report 91/9, DIKU, University of Copenhagen, Denmark, 1991.")
   (Bib 30 "A. Bondorf, "
        (I "Similix Manual, System Version 4.0")
        ", technical report, DIKU, University of Copenhagen, Denmark, 1991.")
   (Bib 31 "A. Bondorf, "
        (Q "Improving binding times without explicit cps-conversion")
        ", in "
        (I "1992 ACM Conference in Lisp and Functional Programming, San Francisco, California (Lisp Pointers, vol. V, no. 1, 1992)")
        ", pp. 1–10, New York: ACM, 1992.")
   (Bib 32 "A. Bondorf and O. Danvy, "
        (Q "Automatic autoprojection of recursive equations with global variables and abstract data types")
        ", "
        (I "Science of Computer Programming")
        ", 16:151–195, 1991.")
   (Bib 33 "A. Bondorf, F. Frauendorf, and M. Richter, "
        (I "An Experiment in Automatic Self-Applicable Partial Evaluation of Prolog")
        ", Technical Report 335, Lehrstuhl Informatik V, University of Dortmund, Germany, 1990.")
   (Bib 34 "A. Bondorf and T. Mogensen, "
        (Q "Logimix: A self-applicable partial evaluator for Prolog")
        ". DIKU, University of Copenhagen, Denmark, May 1990.")
   (Bib 35 "A. Bossi, N. Cocco, and S. Dulli, "
        (Q "A method for specializing logic programs")
        ", "
        (I "ACM Transactions on Programming Languages and Systems")
        ", 12(2):253–302, April 1990.")
   (Bib 36 "R.S. Boyer and J.S. Moore, "
        (Q "Proving theorems about Lisp functions")
        ", "
        (I "Journal of the ACM")
        ", 22(1):129–144, January 1975.")
   (Bib 37 "M. Bruynooghe, D. de Schreye, and B. Martens, "
        (Q "A general criterion for avoiding infinite unfolding during partial deduction of logic programs")
        ", in V. Saraswat and K. Ueda (eds.), "
        (I "Logic Programming: International Symposium")
        ", pp. 117–131, Cambridge, MA: MIT Press, 1991.")
   (Bib 38 "M. Bugliesi, E. Lamma, and P. Mello, "
        (Q "Partial evaluation for hierarchies of logic theories")
        ", in S. Debray and M. Hermenegildo (eds.), "
        (I "Logic Programming: Proceedings of the 1990 North American Conference, Austin, Texas, October 1990")
        ", pp. 359–376, Cambridge, MA: MIT Press, 1990.")
   (Bib 39 "M. Bugliesi and F. Rossi, "
        (Q "Partial evaluation in Prolog: Some improvements about cut")
        ", in E.L. Lusk and R.A. Overbeek (eds.), "
        (I "Logic Programming: Proceedings of the North American Conference 1989, Cleveland, Ohio, October 1989")
        ", pp. 645–660, Cambridge, MA: MIT Press, 1989.")
   (Bib 40 "M.A. Bulyonkov, "
        (Q "Polyvariant mixed computation for analyzer programs")
        ", "
        (I "Acta Informatica")
        ", 21:473–484, 1984.")
   (Bib 41 "M.A. Bulyonkov, "
        (Q "A theoretical approach to polyvariant mixed computation")
        ", in D. Bjørner, A.P. Ershov, and N.D. Jones (eds.), "
        (I "Partial Evaluation and Mixed Computation")
        ", pp. 51–64, Amsterdam: North-Holland, 1988.")
   (Bib 42 "M.A. Bulyonkov and A.P. Ershov, "
        (Q "How do ad-hoc compiler constructs appear in universal mixed computation processes?")
        ", in D. Bjørner, A.P. Ershov, and N.D. Jones (eds.), "
        (I "Partial Evaluation and Mixed Computation")
        ", pp. 65–81, Amsterdam: North-Holland, 1988.")
   (Bib 43 "R.M. Burstall and J. Darlington, "
        (Q "A transformation system for developing recursive programs")
        ", "
        (I "Journal of the ACM")
        ", 24(1):44–67, January 1977.")
   (Bib 44 "D. Chan and M. Wallace, "
        (Q "A treatment of negation during partial evaluation")
        ", in H. Abramson and M.H. Rogers (eds.), "
        (I "Meta-Programming in Logic Programming")
        ", pp. 299–318, Cambridge, MA: MIT Press, 1989.")
   (Bib 45 "W.N. Chin, "
        (Q "Automatic methods for program transformation")
        ", Ph.D. thesis, Department of Computing, Imperial College, London, England, March 1990.")
   (Bib 46 "H. Christiansen and N. Jones, "
        (Q "Control flow treatment in a simple semantics-directed compiler generator")
        ", in D. Bjørner (ed.), "
        (I "Formal Description of Programming Concepts — II, Garmisch-Partenkirchen, Germany, June 1982")
        ", pp. 73–97, Amsterdam: North-Holland, 1983.")
   (Bib 47 "A. Church, "
        (Q "A note on the Entscheidungsproblem")
        ", "
        (I "Journal of Symbolic Logic")
        ", 1:40–41 and 101–102, 1936.")
   (Bib 48 "A. Church, "
        (I "The Calculi of Lambda-Conversion")
        ", volume 6 of "
        (I "Annals of Mathematics Studies")
        ", Princeton, NJ: Princeton University Press, 1941.")
   (Bib 49 "W. Clinger and J. Rees (editors), "
        (Q "Revised" (Sup "4") " report on the algorithmic language Scheme")
        ", "
        (I "Lisp Pointers")
        ", IV(3):1–55, 1991.")
   (Bib 50 "M. Codish and E. Shapiro, "
        (Q "Compiling or-parallelism into and-parallelism")
        ", in E. Shapiro (ed.), "
        (I "Third International Conference on Logic Programming, London, United Kingdom (Lecture Notes in Computer Science, vol. 225)")
        ", pp. 283–297, Berlin: Springer-Verlag, 1986. Also in New Generation Computing 5 (1987) 45-61.")
   (Bib 51 "C. Consel, "
        (Q "New insights into partial evaluation: The Schism experiment")
        ", in H. Ganzinger (ed.), "
        (I "ESOP '88, 2nd European Symposium on Programming, Nancy, France, March 1988 (Lecture Notes in Computer Science, vol. 300)")
        ", pp. 236–246, Berlin: Springer-Verlag, 1988.")
   (Bib 52 "C. Consel, "
        (Q "Analyse de programmes, evaluation partielle et génération de compilateurs")
        ", Ph.D. thesis, Université de Paris 6, Paris, France, June 1989. (In French).")
   (Bib 53 "C. Consel, "
        (Q "Binding time analysis for higher order untyped functional languages")
        ", in "
        (I "1990 ACM Conference on Lisp and Functional Programming, Nice, France")
        ", pp. 264–272, New York: ACM, 1990.")
   (Bib 54 "C. Consel and O. Danvy, "
        (Q "Partial evaluation of pattern matching in strings")
        ", "
        (I "Information Processing Letters")
        ", 30:79–86, January 1989.")
   (Bib 55 "C. Consel and O. Danvy, "
        (I "Partial Evaluation in Parallel (Detailed Abstract)")
        ", Research Report 820, Computer Science Department, Yale University, 1990.")
   (Bib 56 "C. Consel and O. Danvy, "
        (Q "For a better support of static data flow")
        ", in J. Hughes (ed.), "
        (I "Functional Programming Languages and Computer Architecture, Cambridge, Massachusetts, August 1991 (Lecture Notes in Computer Science, vol. 523)")
        ", pp. 496–519, ACM, Berlin: Springer-Verlag, 1991.")
   (Bib 57 "C. Consel and O. Danvy, "
        (Q "Static and dynamic semantics processing")
        ", in "
        (I "Eighteenth Annual ACM Symposium on Principles of Programming Languages, Orlando, Florida")
        ", pp. 14–24, New York: ACM, January 1991.")
   (Bib 58 "C. Consel and O. Danvy, "
        (Q "Tutorial notes on partial evaluation")
        ", in "
        (I "Twentieth ACM Symposium on Principles of Programming Languages, Charleston, South Carolina, January 1993")
        ", pp. 493–501, ACM, New York: ACM, 1993.")
   (Bib 59 "C. Consel and S.C. Khoo, "
        (Q "Semantics-directed generation of a Prolog compiler")
        ", in J. Maluszyński and M. Wirsing (eds.), "
        (I "Programming Language Implementation and Logic Programming, 3rd International Symposium, PLILP '91, Passau, Germany, August 1991 (Lecture Notes in Computer Science, vol. 528)")
        ", pp. 135–146, Berlin: Springer-Verlag, 1991.")
   (Bib 60 "Charles Consel, "
        (I "The Schism Manual, Version 1.0")
        ", Yale University, New Haven, Connecticut, December 1990.")
   (Bib 61 "K.D. Cooper, M.W. Hall, and K. Kennedy, "
        (Q "Procedure cloning")
        ", in "
        (I "Fourth IEEE International Conference on Computer Languages")
        ", pp. 96–105, Oakland, California, April 1992.")
   (Bib 62 "P. Coscia "
        (I "et al.")
        ", "
        (Q "Object level reflection of inference rules by partial evaluation")
        ", in P. Maes and D. Nardi (eds.), "
        (I "Meta-Level Architectures and Reflection, Sardinia, Italy, October 1986")
        ", pp. 313–327, Amsterdam: North-Holland, 1988.")
   (Bib 63 "B. Courcelle, "
        (Q "Equivalences and transformations of regular systems – applications to recursive program schemes and grammars")
        ", "
        (I "Theoretical Computer Science")
        ", 42:1–122, 1986.")
   (Bib 64 "P. Cousot, "
        (Q "Semantic foundations of program analysis")
        ", in S.S. Muchnick and N.D. Jones (eds.), "
        (I "Program Flow Analysis: Theory and Applications")
        ", chapter 10, pp. 303–342, Englewood Cliffs, NJ: Prentice Hall, 1981.")
   (Bib 65 "P. Cousot and R. Cousot, "
        (Q "Abstract interpretation: A unified lattice model for static analysis of programs by construction or approximation of fixpoints")
        ", in "
        (I "Fourth ACM Symposium on Principles on Programming Languages, Los Angeles, California, January 1977")
        ", pp. 238–252, New York: ACM, 1977.")
   (Bib 66 "O. Danvy, "
        (Q "Semantics-directed compilation of nonlinear patterns")
        ", "
        (I "Information Processing Letters")
        ", 37(6):315–322, March 1991.")
   (Bib 67 "O. Danvy, "
        (Q "Back to direct style")
        ", "
        (I "Science of Computer Programming")
        ", 1993. To appear.")
   (Bib 68 "O. Danvy and A. Filinski, "
        (Q "Representing control: A study of the cps transformation")
        ", "
        (I "Mathematical Structures in Computer Science")
        ", 2(4):361–391, 1992.")
   (Bib 69 "A. De Niel, E. Bevers, and K. De Vlaminck, "
        (Q "Partial evaluation of polymorphically typed functional languages: The representation problem")
        ", in M. Billaud "
        (I "et al.")
        " (eds.), "
        (I "Analyse Statique en Programmation Équationnelle, Fonctionnelle, et Logique, Bordeaux, France, Octobre 1991 (Bigre, vol. 74)")
        ", pp. 90–97, Rennes: IRISA, 1991.")
   (Bib 70 "H. Dybkjær, "
        (Q "Parsers and partial evaluation: An experiment")
        ". Student Project 85-7-15, DIKU, University of Copenhagen, Denmark, July 1985.")
   (Bib 71 "H. Dybkjær, "
        (Q "Category theory, types, and programming languages")
        ", Ph.D. thesis, DIKU, University of Copenhagen, Denmark, 1991. Also DIKU Report 91/11.")
   (Bib 72 "J. Earley, "
        (Q "An efficient context-free parsing algorithm")
        ", "
        (I "Communications of the ACM")
        ", 13(2):94–102, February 1970.")
   (Bib 73 "P. Emanuelson, "
        (Q "Performance enhancement in a well-structured pattern matcher through partial evaluation")
        ", Ph.D. thesis, Linköping University, Sweden, 1980. Linköping Studies in Science and Technology Dissertations 55.")
   (Bib 74 "P. Emanuelson, "
        (Q "From abstract model to efficient compilation of patterns")
        ", in M. Dezani-Ciancaglini and U. Montanari (eds.), "
        (I "International Symposium on Programming, 5th Colloquium, Turin, Italy (Lecture Notes in Computer Science, vol. 137)")
        ", pp. 91–104, Berlin: Springer-Verlag, 1982.")
   (Bib 75 "P. Emanuelson and A. Haraldsson, "
        (Q "On compiling embedded languages in Lisp")
        ", in "
        (I "1980 Lisp Conference, Stanford, California")
        ", pp. 208–215, New York: ACM, 1980.")
   (Bib 76 "A.P. Ershov, "
        (Q "On the partial computation principle")
        ", "
        (I "Information Processing Letters")
        ", 6(2):38–41, April 1977.")
   (Bib 77 "A.P. Ershov, "
        (Q "Mixed computation in the class of recursive program schemata")
        ", "
        (I "Acta Cybernetica")
        ", 4(1):19–23, 1978.")
   (Bib 78 "A.P. Ershov, "
        (Q "On the essence of compilation")
        ", in E.J. Neuhold (ed.), "
        (I "Formal Description of Programming Concepts")
        ", pp. 391–420, Amsterdam: North-Holland, 1978.")
   (Bib 79 "A.P. Ershov, "
        (Q "Mixed computation: Potential applications and problems for study")
        ", "
        (I "Theoretical Computer Science")
        ", 18:41–67, 1982.")
   (Bib 80 "A.P. Ershov, "
        (Q "On Futamura projections")
        ", "
        (I "BIT (Japan)")
        ", 12(14):4–5, 1982. (In Japanese).")
   (Bib 81 "A.P. Ershov, "
        (Q "On mixed computation: Informal account of the strict and polyvariant computational schemes")
        ", in M. Broy (ed.), "
        (I "Control Flow and Data Flow: Concepts of Distributed Programming. NATO ASI Series F: Computer and System Sciences, vol. 14")
        ", pp. 107–120, Berlin: Springer-Verlag, 1985.")
   (Bib 82 "A.P. Ershov, "
        (Q "Opening key-note speech")
        ", "
        (I "New Generation Computing")
        ", 6(2,3):79–86, 1988.")
   (Bib 83 "A.P. Ershov, "
        (Q "Opening key-note speech")
        ", in D. Bjørner, A.P. Ershov, and N.D. Jones (eds.), "
        (I "Partial Evaluation and Mixed Computation")
        ", pp. xxiii–xxix, Amsterdam: North-Holland, 1988.")
   (Bib 84 "A.P. Ershov, D. Bjørner, Y. Futamura, K. Furukawa, A. Haraldson, and W. Scherlis (eds.), "
        (I "Special Issue: Selected Papers from the Workshop on Partial Evaluation and Mixed Computation, 1987 (New Generation Computing, vol. 6, nos. 2,3)")
        ", Tokyo: Ohmsha Ltd. and Berlin: Springer-Verlag, 1988.")
   (Bib 85 "A.P. Ershov and B.N. Ostrovsky, "
        (Q "Controlled mixed computation and its application to systematic development of language-oriented parsers")
        ", in L.G.L.T. Meertens (ed.), "
        (I "Program Specification and Transformation. Proc. IFIP TC2/WG 2.1 Working Conference on Program Specification and Transformation")
        ", pp. 31–48, Amsterdam: North-Holland, 1987.")
   (Bib 86 "A.K. Ferguson and P. Wadler, "
        (Q "When will deforestation stop?")
        ", in C. Hall, J. Hughes, and M. O'Donnell (eds.), "
        (I "Draft Proceedings, 1988 Glasgow Workshop on Functional Programming, Bute, Scotland")
        ", pp. 39–56, Glasgow University, 1988.")
   (Bib 87 "M.J. Fischer, "
        (Q "Lambda calculus schemata")
        ", in "
        (I "ACM Conference on Proving Assertions about Programs (Sigplan Notices, vol. 7, no. 1, January 1972)")
        ", pp. 104–109, New York: ACM, 1972.")
   (Bib 88 "H. Fujita and K. Furukawa, "
        (Q "A self-applicable partial evaluator and its use in incremental compilation")
        ", "
        (I "New Generation Computing")
        ", 6(2,3):91–118, 1988.")
   (Bib 89 "D.A. Fuller, "
        (Q "Partial evaluation and mix computation in logic programming")
        ", Ph.D. thesis, Imperial College, London, England, February 1989.")
   (Bib 90 "D.A. Fuller and S. Abramsky, "
        (Q "Mixed computation of Prolog programs")
        ", "
        (I "New Generation Computing")
        ", 6(2,3):119–141, 1988.")
   (Bib 91 "D.A. Fuller and S.A. Bocic, "
        (Q "Extending partial evaluation in logic programming")
        ", in "
        (I "Proceedings of the XI International Conference of the Chilean Computer Science Society, Santiago, Chile, October 1991")
        ", New York: Plenum Press, 1991.")
   (Bib 92 "Y. Futamura, "
        (Q "Partial evaluation of computation process – an approach to a compiler-compiler")
        ", "
        (I "Systems, Computers, Controls")
        ", 2(5):45–50, 1971.")
   (Bib 93 "Y. Futamura, "
        (Q "Partial computation of programs")
        ", in E. Goto "
        (I "et al.")
        " (eds.), "
        (I "RIMS Symposia on Software Science and Engineering, Kyoto, Japan, 1982 (Lecture Notes in Computer Science, vol. 147)")
        ", pp. 1–35, Berlin: Springer-Verlag, 1983.")
   (Bib 94 "J. Gallagher, "
        (Q "Transforming logic programs by specialising interpreters")
        ", in "
        (I "ECAI-86. 7th European Conference on Artificial Intelligence, Brighton Centre, United Kingdom")
        ", pp. 109–122, Brighton: European Coordinating Committee for Artificial Intelligence, 1986.")
   (Bib 95 "J. Gallagher and M. Bruynooghe, "
        (Q "Some low-level source transformations for logic programs")
        ", in M. Bruynooghe (ed.), "
        (I "Proceedings of the Second Workshop on Meta-Programming in Logic, April 1990, Leuven, Belgium")
        ", pp. 229–246, Department of Computer Science, KU Leuven, Belgium, 1990.")
   (Bib 96 "J. Gallagher, M. Codish, and E. Shapiro, "
        (Q "Specialisation of Prolog and FCP programs using abstract interpretation")
        ", "
        (I "New Generation Computing")
        ", 6(2,3):159–186, 1988.")
   (Bib 97 "M.C. Gaudel, "
        (Q "Specification of compilers as abstract data type representations")
        ", in N.D. Jones (ed.), "
        (I "Semantics-Directed Compiler Generation, Aarhus, Denmark, January 1980 (Lecture Notes in Computer Science, vol. 94)")
        ", pp. 140–164, Berlin: Springer-Verlag, 1980.")
   (Bib 98 "R. Glück, "
        (Q "Towards multiple self-application")
        ", in "
        (I "Partial Evaluation and Semantics-Based Program Manipulation, New Haven, Connecticut (Sigplan Notices, vol. 26, no. 9, September 1991)")
        ", pp. 309–320, New York: ACM, 1991.")
   (Bib 99 "R. Glück, "
        (Q "Projections for knowledge based systems")
        ", in R. Trappl (ed.), "
        (I "Cybernetics and Systems Research '92. Vol. 1")
        ", pp. 535–542, Singapore: World Scientific, 1992.")
   (Bib 100 "R. Glück and V.F. Turchin, "
        (Q "Application of metasystem transition to function inversion and transformation")
        ", in "
        (I "International Symposium on Symbolic and Algebraic Computation, ISSAC '90, Tokyo, Japan")
        ", pp. 286–287, New York: ACM, 1990.")
   (Bib 101 "C. Goad, "
        (Q "Automatic construction of special purpose programs")
        ", in D.W. Loveland (ed.), "
        (I "6th Conference on Automated Deduction, New York, USA (Lecture Notes in Computer Science, vol. 138)")
        ", pp. 194–208, Berlin: Springer-Verlag, 1982.")
   (Bib 102 "C. K. Gomard, "
        (Q "Higher order partial evaluation – HOPE for the lambda calculus")
        ", Master's thesis, DIKU, University of Copenhagen, Denmark, September 1989.")
   (Bib 103 "C. K. Gomard and N. D. Jones, "
        (Q "Compiler generation by partial evaluation")
        ", in G. X. Ritter (ed.), "
        (I "Information Processing '89. Proceedings of the IFIP 11th World Computer Congress")
        ", pp. 1139–1144, IFIP, Amsterdam: North-Holland, 1989.")
   (Bib 104 "C.K. Gomard, "
        (Q "Partial type inference for untyped functional programs")
        ", in "
        (I "1990 ACM Conference on Lisp and Functional Programming, Nice, France")
        ", pp. 282–287, New York: ACM, 1990.")
   (Bib 105 "C.K. Gomard, "
        (Q "A self-applicable partial evaluator for the lambda calculus: Correctness and pragmatics")
        ", "
        (I "ACM Transactions on Programming Languages and Systems")
        ", 14(2):147–172, April 1992.")
   (Bib 106 "C.K. Gomard and N.D. Jones, "
        (Q "A partial evaluator for the untyped lambda-calculus")
        ", "
        (I "Journal of Functional Programming")
        ", 1(1):21–69, January 1991.")
   (Bib 107 "F.G. Gustavson, W. Liniger, and R. Willoughby, "
        (Q "Symbolic generation of an optimal Crout algorithm for sparse systems of linear equations")
        ", "
        (I "Journal of the ACM")
        ", 17(1):87–109, January 1970.")
   (Bib 108 "M.A. Guzowski, "
        (Q "Towards developing a reflexive partial evaluator for an interesting subset of Lisp")
        ", Master's thesis, Dept. of Computer Engineering and Science, Case Western Reserve University, Cleveland, Ohio, January 1988.")
   (Bib 109 "J. Hannan, "
        (Q "Staging transformations for abstract machines")
        ", in "
        (I "Partial Evaluation and Semantics-Based Program Manipulation, New Haven, Connecticut (Sigplan Notices, vol. 26, no. 9, September 1991)")
        ", pp. 130–141, New York: ACM, 1991.")
   (Bib 110 "J. Hannan and D. Miller, "
        (Q "From operational semantics to abstract machines")
        ", in "
        (I "1990 ACM Conference on Lisp and Functional Programming, Nice, France")
        ", pp. 323–332, New York: ACM, June 1990.")
   (Bib 111 "T.A. Hansen, "
        (Q "Properties of unfolding-based meta-level systems")
        ", in "
        (I "Partial Evaluation and Semantics-Based Program Manipulation, New Haven, Connecticut (Sigplan Notices, vol. 26, no. 9, September 1991)")
        ", pp. 243–254, New York: ACM, 1991.")
   (Bib 112 "A. Haraldsson, "
        (Q "A program manipulation system based on partial evaluation")
        ", Ph.D. thesis, Linköping University, Sweden, 1977. Linköping Studies in Science and Technology Dissertations 14.")
   (Bib 113 "A. Haraldsson, "
        (Q "A partial evaluator, and its use for compiling iterative statements in Lisp")
        ", in "
        (I "Fifth ACM Symposium on Principles of Programming Languages, Tucson, Arizona")
        ", pp. 195–202, New York: ACM, 1978.")
   (Bib 114 "F. Henglein, "
        (Q "Efficient type inference for higher-order binding-time analysis")
        ", in J. Hughes (ed.), "
        (I "Functional Programming Languages and Computer Architecture, Cambridge, Massachusetts, August 1991 (Lecture Notes in Computer Science, vol. 523)")
        ", pp. 448–472, ACM, Berlin: Springer-Verlag, 1991.")
   (Bib 115 "J.R. Hindley, B. Lercher, and J.P. Seldin, "
        (I "Introduction to Combinatory Logic")
        ", Cambridge: Cambridge University Press, 1972.")
   (Bib 116 "C.K. Holst, "
        (Q "Poor man's generalization")
        ". DIKU, University of Copenhagen, Denmark, 1988.")
   (Bib 117 "C.K. Holst, "
        (Q "Finiteness analysis")
        ", in J. Hughes (ed.), "
        (I "Functional Programming Languages and Computer Architecture, Cambridge, Massachusetts, August 1991 (Lecture Notes in Computer Science, vol. 523)")
        ", pp. 473–495, ACM, Berlin: Springer-Verlag, 1991.")
   (Bib 118 "C.K. Holst and C.K. Gomard, "
        (Q "Partial evaluation is fuller laziness")
        ", in "
        (I "Partial Evaluation and Semantics-Based Program Manipulation, New Haven, Connecticut (Sigplan Notices, vol. 26, no. 9, September 1991)")
        ", pp. 223–233, New York: ACM, 1991.")
   (Bib 119 "C.K. Holst and J. Hughes, "
        (Q "Towards binding-time improvement for free")
        ", in S.L. Peyton Jones, G. Hutton, and C. Kehler Holst (eds.), "
        (I "Functional Programming, Glasgow 1990")
        ", pp. 83–100, Berlin: Springer-Verlag, 1991.")
   (Bib 120 "N.C.K. Holst, "
        (Q "Language triplets: The AMIX approach")
        ", in D. Bjørner, A.P. Ershov, and N.D. Jones (eds.), "
        (I "Partial Evaluation and Mixed Computation")
        ", pp. 167–185, Amsterdam: North-Holland, 1988.")
   (Bib 121 "P. Hudak, "
        (Q "Collecting interpretation of expressions")
        ", "
        (I "ACM Transactions on Programming Languages and Systems")
        ", 13(2):269–290, April 1991.")
   (Bib 122 "S. Hunt and D. Sands, "
        (Q "Binding time analysis: A new PERspective")
        ", in "
        (I "Partial Evaluation and Semantics-Based Program Manipulation, New Haven, Connecticut (Sigplan Notices, vol. 26, no. 9, September 1991)")
        ", pp. 154–165, New York: ACM, 1991.")
   (Bib 123 "M. Huntbach, "
        (Q "Meta-interpreters and partial evaluation of Prolog")
        ", "
        (I "Formal Aspects of Computing")
        ", 1(2):193–211, 1989.")
   (Bib 124 "ISO/IEC 9899:1990 International Standard, "
        (I "Programming Languages — C")
        ", 1990.")
   (Bib 125 "V.E. Itkin, "
        (Q "On partial and mixed program execution")
        ", in "
        (I "Program Optimization and Transformation")
        ", pp. 17–30, Novosibirsk: Computing Center, 1983. (In Russian).")
   (Bib 126 "H.F. Jacobsen, "
        (Q "Speeding up the back-propagation algorithm by partial evaluation")
        ". Student Project 90-10-13, DIKU, University of Copenhagen, Denmark. (In Danish), October 1990.")
   (Bib 127 "K. Jensen and N. Wirth, "
        (I "Pascal. User Manual and Report")
        ", Berlin: Springer-Verlag, second edition, 1978.")
   (Bib 128 "S.C. Johnson, "
        (I "Yacc — Yet Another Compiler Compiler")
        ", Computing Science Technical Report 32, AT&amp;T Bell Laboratories, New Jersey, USA, 1976.")
   (Bib 129 "N.D. Jones (ed.), "
        (I "Semantics-Directed Compiler Generation, Aarhus, Denmark, January 1980 (Lecture Notes in Computer Science, vol. 94)")
        ", Berlin: Springer-Verlag, 1980.")
   (Bib 130 "N.D. Jones, "
        (Q "Automatic program specialization: A re-examination from basic principles")
        ", in D. Bjørner, A.P. Ershov, and N.D. Jones (eds.), "
        (I "Partial Evaluation and Mixed Computation")
        ", pp. 225–282, Amsterdam: North-Holland, 1988.")
   (Bib 131 "N.D. Jones, "
        (Q "Partial evaluation, self-application and types")
        ", in M.S. Paterson (ed.), "
        (I "Automata, Languages and Programming. 17th International Colloquium, Warwick, England (Lecture Notes in Computer Science, vol. 443)")
        ", pp. 639–659, Berlin: Springer-Verlag, 1990.")
   (Bib 132 "N.D. Jones, "
        (Q "Efficient algebraic operations on programs")
        ", in "
        (I "AMAST: Algebraic Methodology and Software Technology")
        ", pp. 245–267, University of Iowa, USA, May 1991.")
   (Bib 133 "N.D. Jones, C.K. Gomard, A. Bondorf, O. Danvy, and T. Mogensen, "
        (Q "A self-applicable partial evaluator for the lambda calculus")
        ", in "
        (I "1990 International Conference on Computer Languages, New Orleans, Louisiana, March 1990")
        ", pp. 49–58, New York: IEEE Computer Society, 1990.")
   (Bib 134 "N.D. Jones and D.A. Schmidt, "
        (Q "Compiler generation from denotational semantics")
        ", in N.D. Jones (ed.), "
        (I "Semantics-Directed Compiler Generation, Aarhus, Denmark (Lecture Notes in Computer Science, vol. 94)")
        ", pp. 70–93, Berlin: Springer-Verlag, 1980.")
   (Bib 135 "N.D. Jones, P. Sestoft, and H. Søndergaard, "
        (Q "An experiment in partial evaluation: The generation of a compiler generator")
        ", in J.-P. Jouannaud (ed.), "
        (I "Rewriting Techniques and Applications, Dijon, France. (Lecture Notes in Computer Science, vol. 202)")
        ", pp. 124–140, Berlin: Springer-Verlag, 1985.")
   (Bib 136 "N.D. Jones, P. Sestoft, and H. Søndergaard, "
        (Q "Mix: A self-applicable partial evaluator for experiments in compiler generation")
        ", "
        (I "Lisp and Symbolic Computation")
        ", 2(1):9–50, 1989.")
   (Bib 137 "S.L. Peyton Jones, "
        (I "The Implementation of Functional Programming Languages")
        ", Englewood Cliffs, NJ: Prentice Hall, 1987.")
   (Bib 138 "J. Jørgensen, "
        (Q "Generating a pattern matching compiler by partial evaluation")
        ", in S.L. Peyton Jones, G. Hutton, and C. Kehler Holst (eds.), "
        (I "Functional Programming, Glasgow 1990")
        ", pp. 177–195, Berlin: Springer-Verlag, 1991.")
   (Bib 139 "J. Jørgensen, "
        (Q "Compiler generation by partial evaluation")
        ", Master's thesis, DIKU, University of Copenhagen, Denmark, 1992. Student Project 92-1-4.")
   (Bib 140 "J. Jørgensen, "
        (Q "Generating a compiler for a lazy language by partial evaluation")
        ", in "
        (I "Nineteenth ACM Symposium on Principles of Programming Languages, Albuquerque, New Mexico, January 1992")
        ", pp. 258–268, New York: ACM, 1992.")
   (Bib 141 "U. Jørring and W.L. Scherlis, "
        (Q "Compilers and staging transformations")
        ", in "
        (I "Thirteenth ACM Symposium on Principles of Programming Languages, St. Petersburg, Florida")
        ", pp. 86–96, New York: ACM, 1986.")
   (Bib 142 "G. Kahn, "
        (Q "Natural semantics")
        ", in F.J. Brandenburg, G. Vidal-Naquet, and M. Wirsing (eds.), "
        (I "STACS 87. 4th Annual Symposium on Theoretical Aspects of Computer Science, Passau, Germany (Lecture Notes in Computer Science, vol. 247)")
        ", pp. 22–39, Berlin: Springer-Verlag, 1987.")
   (Bib 143 "K.M. Kahn, "
        (Q "A partial evaluator of Lisp programs written in Prolog")
        ", in M. Van Caneghem (ed.), "
        (I "First International Logic Programming Conference, Marseille, France")
        ", pp. 19–25, Marseille: Association pour la Diffusion et le Développement de Prolog, 1982.")
   (Bib 144 "K.M. Kahn, "
        (Q "Partial evaluation, programming methodology, and artificial intelligence")
        ", "
        (I "The AI Magazine")
        ", 5(1):53–57, 1984.")
   (Bib 145 "K.M. Kahn and M. Carlsson, "
        (Q "The compilation of Prolog programs without the use of a Prolog compiler")
        ", in "
        (I "International Conference on Fifth Generation Computer Systems, Tokyo, Japan")
        ", pp. 348–355, Tokyo: Ohmsha and Amsterdam: North-Holland, 1984.")
   (Bib 146 "U. Kastens, B. Hut, and E. Zimmermann, "
        (I "GAG: A Practical Compiler Generator (Lecture Notes in Computer Science, vol. 141)")
        ", Berlin: Springer-Verlag, 1982.")
   (Bib 147 "B.W. Kernighan and D.M. Ritchie, "
        (I "The C Programming Language")
        ", Englewood Cliffs, NJ: Prentice Hall, second edition, 1988.")
   (Bib 148 "S.C. Khoo and R.S. Sundaresh, "
        (Q "Compiling inheritance using partial evaluation")
        ", in "
        (I "Partial Evaluation and Semantics-Based Program Manipulation, New Haven, Connecticut (Sigplan Notices, vol. 26, no. 9, September 1991)")
        ", pp. 211–222, New York: ACM, 1991.")
   (Bib 149 "S.C. Kleene, "
        (I "Introduction to Metamathematics")
        ", Princeton, NJ: D. van Nostrand, 1952.")
   (Bib 150 "D.E. Knuth, J.H. Morris, and V.R. Pratt, "
        (Q "Fast pattern matching in strings")
        ", "
        (I "SIAM Journal of Computation")
        ", 6(2):323–350, 1977.")
   (Bib 151 "H.J. Komorowski, "
        (Q "A specification of an abstract Prolog machine and its application to partial evaluation")
        ", Ph.D. thesis, Linköping University, Sweden, 1981. Linköping Studies in Science and Technology Dissertations 69.")
   (Bib 152 "H.J. Komorowski, "
        (Q "Partial evaluation as a means for inferencing data structures in an applicative language: A theory and implementation in the case of Prolog")
        ", in "
        (I "Ninth ACM Symposium on Principles of Programming Languages, Albuquerque, New Mexico")
        ", pp. 255–267, 1982.")
   (Bib 153 "J. Komorowski, "
        (I "Synthesis of Programs in the Framework of Partial Deduction")
        ", Reports on Computer Science and Mathematics, Ser. A 81, Department of Computer Science, Åbo Akademi, Finland, 1989.")
   (Bib 154 "L. Kott, "
        (Q "Unfold/fold program transformations")
        ", in M. Nivat and J. Reynolds (eds.), "
        (I "Algebraic Methods in Semantics")
        ", pp. 411–434, Cambridge: Cambridge University Press, 1985.")
   (Bib 155 "H. Kröger, "
        (Q "Static-scope-Lisp: Splitting an interpreter into compiler and run-time system")
        ", in W. Brauer (ed.), "
        (I "GI-11. Jahrestagung, München, Germany, Informatik-Fachberichte 50")
        ", pp. 20–31, Berlin: Springer-Verlag, 1981. (In German).")
   (Bib 156 "P. Kursawe, "
        (Q "How to invent a Prolog machine")
        ", "
        (I "New Generation Computing")
        ", 5:97–114, 1987.")
   (Bib 157 "P. Kursawe, "
        (Q "Pure partial evaluation and instantiation")
        ", in D. Bjørner, A.P. Ershov, and N.D. Jones (eds.), "
        (I "Partial Evaluation and Mixed Computation")
        ", pp. 283–298, Amsterdam: North-Holland, 1988.")
   (Bib 158 "A. Lakhotia and L. Sterling, "
        (Q "How to control unfolding when specializing interpreters")
        ", "
        (I "New Generation Computing")
        ", 8(1):61–70, 1990.")
   (Bib 159 "A. Lakhotia and L. Sterling, "
        (Q "ProMiX: A Prolog partial evaluation system")
        ", in L. Sterling (ed.), "
        (I "The Practice of Prolog")
        ", chapter 5, pp. 137–179, Cambridge, MA: MIT Press, 1991.")
   (Bib 160 "J. Lam and A. Kusalik, "
        (I "A Partial Evaluation of Partial Evaluators for Pure Prolog")
        ", Technical Report TR 90-9, Department of Computational Science, University of Saskatchewan, Canada, November 1990.")
   (Bib 161 "P.J. Landin, "
        (Q "The mechanical evaluation of expressions")
        ", "
        (I "Computer Journal")
        ", 6(4):308–320, January 1964.")
   (Bib 162 "P.J. Landin, "
        (Q "A correspondence between Algol 60 and Church's lambda-notation")
        ", "
        (I "Communications of the ACM")
        ", 8:89–101 and 158–165, 1965.")
   (Bib 163 "J. Lassez, M.J. Maher, and K. Marriott, "
        (Q "Unification revisited")
        ", in J. Minker (ed.), "
        (I "Foundations of Deductive Databases and Logic Programming")
        ", chapter 15, pp. 587–625, Los Altos, CA: Morgan Kauffman, 1988.")
   (Bib 164 "J. Launchbury, "
        (Q "Projections for specialisation")
        ", in D. Bjørner, A.P. Ershov, and N.D. Jones (eds.), "
        (I "Partial Evaluation and Mixed Computation")
        ", pp. 299–315, Amsterdam: North-Holland, 1988.")
   (Bib 165 "J. Launchbury, "
        (Q "Projection factorisations in partial evaluation")
        ", Ph.D. thesis, Department of Computing, University of Glasgow, November 1989. Revised version in " (Cites 167) ".")
   (Bib 166 "J. Launchbury, "
        (Q "Dependent sums express separation of binding times")
        ", in K. Davis and J. Hughes (eds.), "
        (I "Functional Programming, Glasgow, Scotland, 1989")
        ", pp. 238–253, Berlin: Springer-Verlag, 1990.")
   (Bib 167 "J. Launchbury, "
        (I "Projection Factorisations in Partial Evaluation")
        ", Cambridge: Cambridge University Press, 1991.")
   (Bib 168 "J. Launchbury, "
        (Q "Strictness and binding-time analyses: Two for the price of one")
        ", in "
        (I "SIGPLAN '91 Conference on Programming Language Design and Implementation, June 1991, Toronto, Canada (Sigplan Notices, vol. 26, no. 6, June 1991)")
        ", pp. 80–91, New York: ACM, 1991.")
   (Bib 169 "J. Launchbury, "
        (Q "A strongly-typed self-applicable partial evaluator")
        ", in J. Hughes (ed.), "
        (I "Functional Programming Languages and Computer Architecture, Cambridge, Massachusetts, August 1991 (Lecture Notes in Computer Science, vol. 523)")
        ", pp. 145–164, ACM, Berlin: Springer-Verlag, 1991.")
   (Bib 170 "P. Lee, "
        (I "Realistic Compiler Generation")
        ", Cambridge, MA: MIT Press, 1989.")
   (Bib 171 "P. Lee and U. Pleban, "
        (Q "A realistic compiler generator based on high-level semantics")
        ", in "
        (I "Fourteenth Symposium on Principles of Programming Languages, Munich, Germany, January 1987")
        ", pp. 284–295, New York: ACM, 1987.")
   (Bib 172 "G. Levi and G. Sardu, "
        (Q "Partial evaluation of metaprograms in a multiple worlds logic language")
        ", "
        (I "New Generation Computing")
        ", 6(2,3):227–247, 1988.")
   (Bib 173 "B. Lisper, "
        (Q "Detecting static algorithms by partial evaluation")
        ", in "
        (I "Partial Evaluation and Semantics-Based Program Manipulation, New Haven, Connecticut (Sigplan Notices, vol. 26, no. 9, September 1991)")
        ", pp. 31–42, New York: ACM, 1991.")
   (Bib 174 "J.W. Lloyd and J.C. Shepherdson, "
        (Q "Partial evaluation in logic programming")
        ", "
        (I "Journal of Logic Programming")
        ", 11:217–242, 1991.")
   (Bib 175 "L.A. Lombardi, "
        (Q "Incremental computation")
        ", in F.L. Alt and M. Rubinoff (eds.), "
        (I "Advances in Computers, vol. 8")
        ", pp. 247–333, New York: Academic Press, 1967.")
   (Bib 176 "L.A. Lombardi and B. Raphael, "
        (Q "Lisp as the language for an incremental computer")
        ", in E.C. Berkeley and D.G. Bobrow (eds.), "
        (I "The Programming Language Lisp: Its Operation and Applications")
        ", pp. 204–219, Cambridge, MA: MIT Press, 1964.")
   (Bib 177 "K. Malmkjær, "
        (Q "Predicting properties of residual programs")
        ", in "
        (I "Partial Evaluation and Semantics-Based Program Manipulation, San Francisco, California, June 1992 (Technical Report YALEU/DCS/RR-909)")
        ", pp. 8–13, New Haven, CT: Yale University, 1992.")
   (Bib 178 "M. Marquard and B. Steensgaard, "
        (Q "Partial evaluation of an object-oriented imperative language")
        ", Master's thesis, DIKU, University of Copenhagen, Denmark, 1992.")
   (Bib 179 "S. Mazaher and D.M. Berry, "
        (Q "Deriving a compiler from an operational semantics written in VDL")
        ", "
        (I "Computer Languages")
        ", 10(2):147–164, 1985.")
   (Bib 180 "J. McCarthy, "
        (Q "A basis for a mathematical theory of computation")
        ", in P. Brafford and D. Hirschberg (eds.), "
        (I "Computer Programming and Formal Systems")
        ", pp. 33–70, Amsterdam: North-Holland, 1964.")
   (Bib 181 "J. McCarthy "
        (I "et al.")
        ", "
        (I "LISP 1.5 Programmer's Manual")
        ", MIT Computation Center and Research Laboratory of Electronics, 1962.")
   (Bib 182 "U. Meyer, "
        (Q "Techniques for partial evaluation of imperative languages")
        ", in "
        (I "Partial Evaluation and Semantics-Based Program Manipulation, New Haven, Connecticut (Sigplan Notices, vol. 26, no. 9, September 1991)")
        ", pp. 94–105, New York: ACM, 1991.")
   (Bib 183 "U. Meyer, "
        (Q "Partial evaluation of imperative languages")
        ", Ph.D. thesis, Justus-Liebig-Universität, Giessen, Germany, 1992. (In German).")
   (Bib 184 "R. Milner, "
        (Q "A theory of type polymorphism in programming")
        ", "
        (I "Journal of Computer and System Sciences")
        ", 17:348–375, 1978.")
   (Bib 185 "R. Milner, M. Tofte, and R. Harper, "
        (I "The Definition of Standard ML")
        ", Cambridge, MA: MIT Press, 1990.")
   (Bib 186 "T. Mogensen, "
        (Q "The application of partial evaluation to ray-tracing")
        ", Master's thesis, DIKU, University of Copenhagen, Denmark, 1986.")
   (Bib 187 "T. Mogensen, "
        (Q "Partially static structures in a self-applicable partial evaluator")
        ", in D. Bjørner, A.P. Ershov, and N.D. Jones (eds.), "
        (I "Partial Evaluation and Mixed Computation")
        ", pp. 325–347, Amsterdam: North-Holland, 1988.")
   (Bib 188 "T. Mogensen, "
        (Q "Binding time analysis for polymorphically typed higher order languages")
        ", in J. Diaz and F. Orejas (eds.), "
        (I "TAPSOFT '89. Proc. Int. Conf. Theory and Practice of Software Development, Barcelona, Spain, March 1989 (Lecture Notes in Computer Science, vol. 352)")
        ", pp. 298–312, Berlin: Springer-Verlag, 1989.")
   (Bib 189 "T. Mogensen, "
        (Q "Binding time aspects of partial evaluation")
        ", Ph.D. thesis, DIKU, University of Copenhagen, Denmark, March 1989.")
   (Bib 190 "T. Mogensen, "
        (Q "Separating binding times in language specifications")
        ", in "
        (I "Fourth International Conference on Functional Programming Languages and Computer Architecture, London, England, September 1989")
        ", pp. 14–25, Reading, MA: Addison-Wesley, 1989.")
   (Bib 191 "T. Mogensen, "
        (Q "Self-applicable partial evaluation for pure lambda calculus")
        ", in "
        (I "Partial Evaluation and Semantics-Based Program Manipulation, San Francisco, California, June 1992 (Technical Report YALEU/DCS/RR-909)")
        ", pp. 116–121, New Haven, CT: Yale University, 1992.")
   (Bib 192 "T. Mogensen and A. Bondorf, "
        (Q "Logimix: A self-applicable partial evaluator for Prolog")
        ", in K.-K. Lau and T. Clement (eds.), "
        (I "LOPSTR 92. Workshops in Computing")
        ", Berlin: Springer-Verlag, January 1993.")
   (Bib 193 "F.L. Morris, "
        (Q "The next 700 formal language descriptions")
        ". (Stanford University, California), November 1970.")
   (Bib 194 "P. Mosses, "
        (Q "Mathematical semantics and compiler generation")
        ", Ph.D. thesis, Oxford University, England, 1975.")
   (Bib 195 "P. Mosses, "
        (I "SIS — Semantics Implementation System, Reference Manual and User Guide")
        ", DAIMI Report MD-30, DAIMI, University of Århus, Denmark, 1979.")
   (Bib 196 "C. Mossin, "
        (Q "Similix binding time debugger manual, system version 4.0")
        ", Included in Similix distribution, September 1991.")
   (Bib 197 "A. Mycroft, "
        (Q "Abstract interpretation and optimising transformations for applicative programs")
        ", Ph.D. thesis, Department of Computer Science, University of Edinburgh, Scotland, 1981. Also report CST-15-81.")
   (Bib 198 "F. Nielson, "
        (Q "A denotational framework for data flow analysis")
        ", "
        (I "Acta Informatica")
        ", 18:265–287, 1982.")
   (Bib 199 "F. Nielson, "
        (Q "A formal type system for comparing partial evaluators")
        ", in D. Bjørner, A.P. Ershov, and N.D. Jones (eds.), "
        (I "Partial Evaluation and Mixed Computation")
        ", pp. 349–384, Amsterdam: North-Holland, 1988.")
   (Bib 200 "F. Nielson, "
        (Q "Two-level semantics and abstract interpretation")
        ", "
        (I "Theoretical Computer Science – Fundamental Studies")
        ", 69:117–242, 1989.")
   (Bib 201 "F. Nielson and H.R. Nielson, "
        (I "Two-Level Functional Languages")
        ", volume 34 of "
        (I "Tracts in Theoretical Computer Science")
        ", Cambridge: Cambridge University Press, 1992.")
   (Bib 202 "H.R. Nielson and F. Nielson, "
        (Q "Automatic binding time analysis for a typed " $lambda "-calculus")
        ", "
        (I "Science of Computer Programming")
        ", 10:139–176, 1988.")
   (Bib 203 "H.R. Nielson and F. Nielson, "
        (Q "Transformations on higher-order functions")
        ", in "
        (I "Fourth International Conference on Functional Programming Languages and Computer Architecture, London, England, September 1989")
        ", pp. 129–143, Reading, MA: Addison-Wesley, 1989.")
   (Bib 204 "H.R. Nielson and F. Nielson, "
        (Q "Using transformation in the implementation of higher-order functions")
        ", "
        (I "Journal of Functional Programming")
        ", 1(4):459–494, 1991.")
   (Bib 205 "V. Nirkhe and W. Pugh, "
        (Q "Partial evaluation and high-level imperative programming languages with applications in hard real-time systems")
        ", in "
        (I "Nineteenth ACM Symposium on Principles of Programming Languages, Albuquerque, New Mexico, January 1992")
        ", pp. 269–280, New York: ACM, 1992.")
   (Bib 206 "S. Oliver and N. D. Jones, "
        (Q "Interpreting transition matrices - a novel application of microprogramming")
        ", in "
        (I "ACM SIGMINI-SIGPLAN Interface Meeting on the Small Processor Environment")
        ", pp. 70–77, New York: ACM, 1976.")
   (Bib 207 "B.N. Ostrovski, "
        (Q "Implementation of controlled mixed computation in system for automatic development of language-oriented parsers")
        ", in D. Bjørner, A.P. Ershov, and N.D. Jones (eds.), "
        (I "Partial Evaluation and Mixed Computation")
        ", pp. 385–403, Amsterdam: North-Holland, 1988.")
   (Bib 208 "S. Owen, "
        (Q "Issues in the partial evaluation of meta-interpreters")
        ", in H. Abramson and M.H. Rogers (eds.), "
        (I "Meta-Programming in Logic Programming")
        ", pp. 319–340, Cambridge, MA: MIT Press, 1989.")
   (Bib 209 "F.G. Pagan, "
        (Q "On the generation of compilers from language definitions")
        ", "
        (I "Information Processing Letters")
        ", 10(2):104–107, March 1980.")
   (Bib 210 "F.G. Pagan, "
        (Q "Converting interpreters into compilers")
        ", "
        (I "Software — Practice and Experience")
        ", 18(6):509–527, June 1988.")
   (Bib 211 "F.G. Pagan, "
        (Q "Partial computation as a practical aid in the compiler construction course")
        ", "
        (I "SIGCSE Bulletin")
        ", 21(2):2–8, June 1989.")
   (Bib 212 "F.G. Pagan, "
        (Q "Comparative efficiency of general and residual parsers")
        ", "
        (I "Sigplan Notices")
        ", 25(4):59–65, April 1990.")
   (Bib 213 "F.G. Pagan, "
        (I "Partial Computation and the Construction of Language Processors")
        ", Englewood Cliffs, NJ: Prentice Hall, 1991.")
   (Bib 214 "L. Paulson, "
        (Q "A semantics-directed compiler generator")
        ", in "
        (I "Ninth ACM Symposium on Principles of Programming Languages")
        ", pp. 224–233, New York: ACM, 1982.")
   (Bib 215 "L. Paulson, "
        (Q "Compiler generation from denotational semantics")
        ", in B. Lorho (ed.), "
        (I "Methods and Tools for Compiler Construction")
        ", pp. 219–250, Cambridge: Cambridge University Press, 1984.")
   (Bib 216 "T.J. Penello, "
        (Q "Very fast LR parsing")
        ", in "
        (I "Sigplan '86 Conference on Compiler Construction, Palo Alto, California (Sigplan Notices, vol. 21, no. 7, July 1986)")
        ", pp. 145–151, ACM, 1986.")
   (Bib 217 "K. Pingali and A. Rogers, "
        (Q "Compiler parallelization of simple for a distributed memory machine")
        ", in "
        (I "International Conference on Parallel Programming, St. Charles IL, August 1990")
        ", 1990.")
   (Bib 218 "U.F. Pleban, "
        (Q "Compiler prototyping using formal semantics")
        ", in "
        (I "Symposium on Compiler Construction (Sigplan Notices, vol. 19, no. 6, June 1984)")
        ", pp. 94–105, New York: ACM, 1984.")
   (Bib 219 "G. Plotkin, "
        (Q "Call-by-name, call-by-value and the lambda-calculus")
        ", "
        (I "Theoretical Computer Science")
        ", 1:125–159, 1975.")
   (Bib 220 "G.D. Plotkin, "
        (I "A Structural Approach to Operational Semantics")
        ", Technical Report FN-19, DAIMI, Aarhus University, Denmark, 1981.")
   (Bib 221 "C. Pu, H. Massalin, and J. Ioannidis, "
        (Q "The synthesis kernel")
        ", "
        (I "Computing Systems")
        ", 1(1):11–32, 1988.")
   (Bib 222 "J. C. Reynolds, "
        (Q "Types, abstraction, and parametric polymorphism")
        ", in R. E. A. Mason (ed.), "
        (I "Information Processing '83. Proceedings of the IFIP 9th World Computer Congress")
        ", pp. 513–523, IFIP, Amsterdam: North-Holland, 1983.")
   (Bib 223 "J.C. Reynolds, "
        (Q "Definitional interpreters for higher-order programming languages")
        ", in "
        (I "ACM Annual Conference, Boston, MA, August 1972")
        ", pp. 717–740, New York: ACM, 1972.")
   (Bib 224 "G. Richardson, "
        (Q "The realm of Nevryon")
        ", "
        (I "Micro User")
        ", June 1991.")
   (Bib 225 "A. Rogers and K. Pingali, "
        (Q "Process decomposition through locality of reference")
        ", in "
        (I "1989 SIGPLAN Conference on Programming Language Design and Implementation, Portland OR, June 1989")
        ", pp. 69–80, New York: ACM, 1989.")
   (Bib 226 "H. Rogers, "
        (I "Theory of Recursive Functions and Effective Computability")
        ", New York: McGraw-Hill, 1967.")
   (Bib 227 "S.A. Romanenko, "
        (Q "A compiler generator produced by a self-applicable specializer can have a surprisingly natural and understandable structure")
        ", in D. Bjørner, A.P. Ershov, and N.D. Jones (eds.), "
        (I "Partial Evaluation and Mixed Computation")
        ", pp. 445–463, Amsterdam: North-Holland, 1988.")
   (Bib 228 "S.A. Romanenko, "
        (Q "Arity raiser and its use in program specialization")
        ", in N. Jones (ed.), "
        (I "ESOP '90. 3rd European Symposium on Programming, Copenhagen, Denmark, May 1990 (Lecture Notes in Computer Science, vol. 432)")
        ", pp. 341–360, Berlin: Springer-Verlag, 1990.")
   (Bib 229 "E. Ruf, "
        (Q "Topics in online partial evaluation")
        ", Ph.D. thesis, Stanford University, California, February 1993. Published as technical report CSL-TR-93-563.")
   (Bib 230 "E. Ruf and D. Weise, "
        (I "Opportunities for Online Partial Evaluation")
        ", Technical Report CSL-TR-92-516, Computer Systems Laboratory, Stanford University, Stanford, CA, April 1992.")
   (Bib 231 "E. Ruf and D. Weise, "
        (I "Preserving Information during Online Partial Evaluation")
        ", Technical Report CSL-TR-92-517, Computer Systems Laboratory, Stanford University, Stanford, CA, April 1992.")
   (Bib 232 "E. Ruf and D. Weise, "
        (Q "On the specialization of online program specializers")
        ", "
        (I "Journal of Functional Programming")
        ", 1993. To appear.")
   (Bib 233 "B. Rytz and M. Gengler, "
        (Q "A polyvariant binding time analysis")
        ", in "
        (I "Partial Evaluation and Semantics-Based Program Manipulation, San Francisco, California, June 1992 (Technical Report YALEU/DCS/RR-909)")
        ", pp. 21–28, New Haven, CT: Yale University, 1992.")
   (Bib 234 "S. Safra and E. Shapiro, "
        (Q "Meta interpreters for real")
        ", in H.-J. Kugler (ed.), "
        (I "Information Processing 86, Dublin, Ireland")
        ", pp. 271–278, Amsterdam: North-Holland, 1986.")
   (Bib 235 "D. Sahlin, "
        (Q "The Mixtus approach to automatic partial evaluation of full Prolog")
        ", in S. Debray and M. Hermenegildo (eds.), "
        (I "Logic Programming: Proceedings of the 1990 North American Conference, Austin, Texas, October 1990")
        ", pp. 377–398, Cambridge, MA: MIT Press, 1990.")
   (Bib 236 "D. Sahlin, "
        (Q "An automatic partial evaluator for full prolog")
        ", Ph.D. thesis, Kungliga Tekniska Högskolan, Stockholm, Sweden, 1991. Report TRITA-TCS-9101.")
   (Bib 237 "C. Sakama and H. Itoh, "
        (Q "Partial evaluation of queries in deductive databases")
        ", "
        (I "New Generation Computing")
        ", 6(2,3):249–258, 1988.")
   (Bib 238 "W.L. Scherlis, "
        (Q "Expression procedures and program derivation")
        ", Ph.D. thesis, Stanford University, California, August 1980. Stanford Computer Science Report STAN-CS-80-818.")
   (Bib 239 "W.L. Scherlis, "
        (Q "Program improvement by internal specialization")
        ", in "
        (I "Eighth ACM Symposium on Principles of Programming Languages, Williamsburg, Virginia, January 1981")
        ", pp. 41–49, New York: ACM, 1981.")
   (Bib 240 "D.A. Schmidt, "
        (Q "Compiler generation from lambda calculus definitions of programming languages")
        ", Ph.D. thesis, Kansas State University, Kansas, USA, 1981.")
   (Bib 241 "D.A. Schmidt, "
        (I "Denotational Semantics")
        ", Boston, MA: Allyn and Bacon, 1986.")
   (Bib 242 "D.A. Schmidt, "
        (Q "Static properties of partial evaluation")
        ", in D. Bjørner, A.P. Ershov, and N.D. Jones (eds.), "
        (I "Partial Evaluation and Mixed Computation")
        ", pp. 465–483, Amsterdam: North-Holland, 1988.")
   (Bib 243 "R. Schooler, "
        (Q "Partial evaluation as a means of language extensibility")
        ", Master's thesis, MIT/LCS/TR-324, Laboratory for Computer Science, MIT, Cambridge, Massachusetts, August 1984.")
   (Bib 244 "D.S. Scott, "
        (I "Lectures on a Mathematical Theory of Computation")
        ", Technical Report PRG-19, Programming Research Group, Oxford University, 1981.")
   (Bib 245 "P. Sestoft, "
        (Q "The structure of a self-applicable partial evaluator")
        ", in H. Ganzinger and N.D. Jones (eds.), "
        (I "Programs as Data Objects, Copenhagen, Denmark, 1985 (Lecture Notes in Computer Science, vol. 217)")
        ", pp. 236–256, Berlin: Springer-Verlag, 1986.")
   (Bib 246 "P. Sestoft, "
        (Q "Automatic call unfolding in a partial evaluator")
        ", in D. Bjørner, A.P. Ershov, and N.D. Jones (eds.), "
        (I "Partial Evaluation and Mixed Computation")
        ", pp. 485–506, Amsterdam: North-Holland, 1988.")
   (Bib 247 "P. Sestoft, "
        (Q "Replacing function parameters by global variables")
        ", Master's thesis, DIKU, University of Copenhagen, Denmark, October 1988.")
   (Bib 248 "P. Sestoft and A.V. Zamulin, "
        (Q "Annotated bibliography on partial evaluation and mixed computation")
        ", "
        (I "New Generation Computing")
        ", 6(2, 3):309–354, 1988.")
   (Bib 249 "P. Sestoft and A.V. Zamulin, "
        (Q "Annotated bibliography on partial evaluation and mixed computation")
        ", in D. Bjørner, A.P. Ershov, and N.D. Jones (eds.), "
        (I "Partial Evaluation and Mixed Computation")
        ", pp. 589–622, Amsterdam: North-Holland, 1988.")
   (Bib 250 "D. Sherman, R. Strandh, and I. Durand, "
        (Q "Optimization of equational programs using partial evaluation")
        ", in "
        (I "Partial Evaluation and Semantics-Based Program Manipulation, New Haven, Connecticut (Sigplan Notices, vol. 26, no. 9, September 1991)")
        ", pp. 72–82, New York: ACM, 1991.")
   (Bib 251 "M. Sintzoff, "
        (Q "Calculating properties of programs by valuations on specific models")
        ", in "
        (I "ACM Conference on Proving Assertions about Programs, Las Cruces, Mexico (Sigplan Notices, vol. 7. no. 1, January 1972)")
        ", pp. 203–207, New York: ACM, 1972.")
   (Bib 252 "D.A. Smith, "
        (Q "Partial evaluation of pattern matching in constraint logic programming languages")
        ", in "
        (I "Partial Evaluation and Semantics-Based Program Manipulation, New Haven, Connecticut (Sigplan Notices, vol. 26, no. 9, September 1991)")
        ", pp. 62–71, New York: ACM, 1991.")
   (Bib 253 "B. Steensgaard and M. Marquard, "
        (Q "Parameter splitting in a higher order functional language")
        ". Student Project 90-7-1, DIKU, University of Copenhagen, Denmark, August 1990.")
   (Bib 254 "L. Sterling and R.D. Beer, "
        (Q "Incremental flavor-mixing of meta-interpreters for expert system construction")
        ", in "
        (I "Proc. 3rd Symposium on Logic Programming, Salt Lake City, Utah")
        ", pp. 20–27, New York: IEEE Computer Society, 1986.")
   (Bib 255 "L. Sterling and R.D. Beer, "
        (Q "Metainterpreters for expert system construction")
        ", "
        (I "Journal of Logic Programming")
        ", 6:163–178, 1989.")
   (Bib 256 "J.E. Stoy, "
        (I "Denotational Semantics: The Scott-Strachey Approach to Programming Language Theory")
        ", Cambridge, MA: MIT Press, 1977.")
   (Bib 257 "R.S. Sundaresh, "
        (Q "Building incremental programs using partial evaluation")
        ", in "
        (I "Partial Evaluation and Semantics-Based Program Manipulation, New Haven, Connecticut (Sigplan Notices, vol. 26, no. 9, September 1991)")
        ", pp. 83–93, New York: ACM, 1991.")
   (Bib 258 "R.S. Sundaresh and P. Hudak, "
        (Q "Incremental computation via partial evaluation")
        ", in "
        (I "Eighteenth Annual ACM Symposium on Principles of Programming Languages, Orlando, Florida")
        ", pp. 1–13, New York: ACM, January 1991.")
   (Bib 259 "A. Takeuchi, "
        (Q "Affinity between meta interpreters and partial evaluation")
        ", in H.-J. Kugler (ed.), "
        (I "Information Processing 86, Dublin, Ireland")
        ", pp. 279–282, Amsterdam: North-Holland, 1986.")
   (Bib 260 "A. Takeuchi and K. Furukawa, "
        (Q "Partial evaluation of Prolog programs and its application to meta programming")
        ", in H.-J. Kugler (ed.), "
        (I "Information Processing 86, Dublin, Ireland")
        ", pp. 415–420, Amsterdam: North-Holland, 1986.")
   (Bib 261 "A. Tarski, "
        (Q "A lattice-theoretical fixpoint theorem and its applications")
        ", "
        (I "Pacific Journal of Mathematics")
        ", 5:285–309, 1955.")
   (Bib 262 "M. Tofte, "
        (I "Compiler Generators. What They Can Do, What They Might Do, and What They Will Probably Never Do")
        ", volume 19 of "
        (I "EATCS Monographs on Theoretical Computer Science")
        ", Berlin: Springer-Verlag, 1990. Earlier version: DIKU Report 84/8, DIKU, University of Copenhagen, Denmark, 1984.")
   (Bib 263 "V.F. Turchin (ed.), "
        (I "Basic Refal and Its Implementation on Computers")
        ", Moscow: GOSSTROI SSSR, TsNIPIASS, 1977. (In Russian).")
   (Bib 264 "V.F. Turchin, "
        (Q "A supercompiler system based on the language Refal")
        ", "
        (I "SIGPLAN Notices")
        ", 14(2):46–54, February 1979.")
   (Bib 265 "V.F. Turchin, "
        (Q "Semantic definitions in Refal and automatic production of compilers")
        ", in N.D. Jones (ed.), "
        (I "Semantics-Directed Compiler Generation, Aarhus, Denmark (Lecture Notes in Computer Science, vol. 94)")
        ", pp. 441–474, Berlin: Springer-Verlag, 1980.")
   (Bib 266 "V.F. Turchin, "
        (Q "The use of metasystem transition in theorem proving and program optimization")
        ", in J. De Bakker and J. van Leeuven (eds.), "
        (I "Automata, Languages and Programming. Seventh ICALP, Noordwijkerhout, The Netherlands (Lecture Notes in Computer Science, vol. 85)")
        ", pp. 645–657, Berlin: Springer-Verlag, 1980.")
   (Bib 267 "V.F. Turchin, "
        (Q "The concept of a supercompiler")
        ", "
        (I "ACM Transactions on Programming Languages and Systems")
        ", 8(3):292–325, July 1986.")
   (Bib 268 "V.F. Turchin, "
        (Q "Program transformation by supercompilation")
        ", in H. Ganzinger and N.D. Jones (eds.), "
        (I "Programs as Data Objects, Copenhagen, Denmark, 1985 (Lecture Notes in Computer Science, vol. 217)")
        ", pp. 257–281, Berlin: Springer-Verlag, 1986.")
   (Bib 269 "V.F. Turchin, "
        (Q "The algorithm of generalization in the supercompiler")
        ", in D. Bjørner, A.P. Ershov, and N.D. Jones (eds.), "
        (I "Partial Evaluation and Mixed Computation")
        ", pp. 531–549, Amsterdam: North-Holland, 1988.")
   (Bib 270 "V.F. Turchin, R.M. Nirenberg, and D.V. Turchin, "
        (Q "Experiments with a supercompiler")
        ", in "
        (I "1982 ACM Symposium on Lisp and Functional Programming, Pittsburgh, Pennsylvania")
        ", pp. 47–55, New York: ACM, 1982.")
   (Bib 271 "F. van Harmelen and A. Bundy, "
        (Q "Explanation-based generalisation = partial evaluation")
        ", "
        (I "Artificial Intelligence")
        ", 36:401–412, 1988.")
   (Bib 272 "R. Venken, "
        (Q "A Prolog meta-interpreter for partial evaluation and its application to source to source transformation and query-optimisation")
        ", in T. O'Shea (ed.), "
        (I "ECAI-84, Advances in Artificial Intelligence, Pisa, Italy")
        ", pp. 91–100, Amsterdam: North-Holland, 1984.")
   (Bib 273 "R. Venken and B. Demoen, "
        (Q "A partial evaluation system for Prolog: Some practical considerations")
        ", "
        (I "New Generation Computing")
        ", 6(2,3):279–290, 1988.")
   (Bib 274 "P. Wadler, "
        (Q "Deforestation: Transforming programs to eliminate trees")
        ", in H. Ganzinger (ed.), "
        (I "ESOP'88. 2nd European Symposium on Programming, Nancy, France, March 1988 (Lecture Notes in Computer Science, vol. 300)")
        ", pp. 344–358, Berlin: Springer-Verlag, 1988.")
   (Bib 275 "P. Wadler, "
        (Q "Theorems for free!")
        ", in "
        (I "Fourth International Conference on Functional Programming Languages and Computer Architecture, London, England, September 1989")
        ", pp. 347–359, Reading, MA: Addison-Wesley, 1989.")
   (Bib 276 "M. Wand, "
        (Q "Continuation-based program transformation strategies")
        ", "
        (I "Journal of the ACM")
        ", 27(1):164–180, January 1980.")
   (Bib 277 "M. Wand, "
        (Q "Deriving target code as a representation of continuation semantics")
        ", "
        (I "ACM Transactions on Programming Languages and Systems")
        ", 4(3):496–517, July 1982.")
   (Bib 278 "M. Wand, "
        (Q "From interpreter to compiler: A representational derivation")
        ", in H. Ganzinger and N.D. Jones (eds.), "
        (I "Programs as Data Objects, Copenhagen, Denmark, 1985 (Lecture Notes in Computer Science, vol. 217)")
        ", pp. 306–324, Berlin: Springer-Verlag, 1986.")
   (Bib 279 "M. Wand, "
        (Q "Specifying the correctness of binding-time analysis")
        ", in "
        (I "Twentieth ACM Symposium on Principles of Programming Languages, Charleston, South Carolina, January 1993")
        ", pp. 137–143, ACM, New York: ACM, 1993.")
   (Bib 280 "B. Wegbreit, "
        (Q "Goal-directed program transformation")
        ", "
        (I "IEEE Transactions on Software Engineering")
        ", SE-2(2):69–80, June 1976.")
   (Bib 281 "D. Weise, R. Conybeare, E. Ruf, and S. Seligman, "
        (Q "Automatic online partial evaluation")
        ", in J. Hughes (ed.), "
        (I "Functional Programming Languages and Computer Architecture, Cambridge, Massachusetts, August 1991 (Lecture Notes in Computer Science, vol. 523)")
        ", pp. 165–191, Berlin: Springer-Verlag, 1991.")))
