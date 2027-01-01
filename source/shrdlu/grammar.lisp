;the grammar, written in PROGRAMMAR. The flow of NG follows appendix D (many of its labels
;are kept), VG follows figure 33 and CLAUSE section 2.3.3; the text is reconstructed and
;covers the constructions of the dialogue in section 1.3, not the full grammar of the book.
(PDEFINE SENTENCE
  (START
   ((PARSE CLAUSE MAJOR) NIL FAIL RETURN)
   (COMMA)
   ((PARSE CONJ) START FAIL)))

(PDEFINE CLAUSE
  (((CQ RSQ) RSQ NIL)
   ((CQ BOUND) BOUND NIL)
   ((CQ TO) TO NIL)
   ((AND (PARSE THANK) (PARSE PRON)) NIL MAJOR)
   (FQ IDIOM)
   (GO RETURN)
   MAJOR
   ((PARSE NG QUEST) NGQ NIL)
   ((PARSE QADJ) QADJ NIL)
   ((AND (NEXTW WILL) (PARSE MODAL) (PARSE PRON)) NIL PLEASE)
   (FQ POLITE)
   PLEASE
   (PARSE PLEASE)
   ((AND (NQ VB INF) (NOT (NQ AUX)) (PARSE VG IMPER)) IMPER NIL)
   ((CQ POLITE) FAIL NIL)
   ((PARSE VB AUX) POLAR NIL)
   ((PARSE THERE) THERE NIL)
   ((PARSE NG SUBJ) NIL FAIL)
   (FQ DECLARATIVE)
   VG
   ((PARSE VG) VG1 FAIL)
   IMPER
   (FQ IMPERATIVE)
   (GO VG1)
   THERE
   ;there were five blocks to the left of the box then
   (FQ DECLARATIVE THERE)
   ((PARSE VG) NIL FAIL)
   ((PARSE NG SUBJ) AD FAIL)
   QADJ
   (FQ QUEST QADJQ)
   ;why?
   ((PARSE VB AUX) NIL RETURN)
   ((PARSE NG SUBJ) VG FAIL)
   POLAR
   ;the auxiliary comes before the subject
   (FQ QUEST YES-NO)
   ((PARSE THERE) NIL POLAR2)
   (FQ THERE)
   ((PARSE NG SUBJ) AD FAIL)
   POLAR2
   ((PARSE NG SUBJ) VG FAIL)
   NGQ
   (FQ QUEST NGQ)
   (SETGAP)
   ((PARSE VB AUX) NIL SUBJQ)
   ((PARSE THERE) NIL NGQ2)
   ;how many pyramids are there?
   (FQ THERE)
   (USEGAP SUBJ)
   (GO AD)
   NGQ2
   ((PARSE NG SUBJ) NIL SUBJQ)
   (FQ OBJQ)
   (GO VG)
   SUBJQ
   (FQ SUBJQ)
   (USEGAP SUBJ)
   (GO VG)
   RSQ
   (SETGAP)
   ((CQ FORK) SUBREL NIL)
   ((PARSE RELWD) NIL REDUCED)
   ((NQ VB) NIL OBJREL)
   SUBREL
   (FQ SUBREL)
   (USEGAP SUBJ)
   (GO VG)
   REDUCED
   ((AND (NQ VB ING) (PARSE VG ING)) REDSUB NIL)
   ((AND (NQ VB EN) (PARSE VG EN PASV)) REDSUB OBJREL)
   REDSUB
   (USEGAP SUBJ)
   (GO VG1)
   OBJREL
   ((PARSE NG SUBJ) NIL FAIL)
   (FQ OBJREL)
   (GO VG)
   BOUND
   ((PARSE BINDER) NIL FAIL)
   ((PARSE NG SUBJ) VG FAIL)
   TO
   ((PARSE VG TO) VG1 FAIL)
   VG1
   ;the verb is known: find the objects it takes, by its transitivity
   (MAINVERB)
   ((AND (VERBQ VPRT) (PARSE PRT)) NIL NIL)
   ((CQ PASV) PASV NIL)
   ((VERBQ BE) BE NIL)
   ((VERBQ DO) DO NIL)
   ((VERBQ TOB2) TOB2 NIL)
   ((AND (VERBQ TOB) (NQ TO)) TOB NIL)
   ((VERBQ TRANS2) TRANS2 NIL)
   ((VERBQ TRANSL) TRANSL NIL)
   ((VERBQ TRANS) TRANS NIL)
   ((VERBQ ITRNSL) ITRNSL NIL)
   (FQ ITRNS)
   (GO AD)
   TRANS
   (FQ TRANS)
   ((USEGAP OBJ1) PRT2 NIL)
   ((PARSE NG OBJ OBJ1) PRT2 FAIL)
   PRT2
   ((AND (VERBQ VPRT) (PARSE PRT)) AD AD)
   TRANSL
   ;put the blue pyramid on the block in the box: the noun group is tried first with the
   ;preposition group, and if no place is left for the verb then without it
   (FQ TRANSL)
   ((PARSE NG OBJ OBJ1) NIL FAIL)
   ((PARSE PREPG LOBJ) AD NIL)
   (POP)
   ((PARSE NG OBJ OBJ1 NOPREPG) NIL FAIL)
   ((PARSE PREPG LOBJ) AD FAIL)
   ITRNSL
   (FQ ITRNSL)
   ((PARSE PREPG LOBJ) AD FAIL)
   TRANS2
   (FQ TRANS2)
   ((PARSE NG OBJ OBJ1) NIL FAIL)
   ((NEWWORD) AD FAIL)
   DO
   (FQ DO)
   ((PARSE PRON (EVENTP)) AD FAIL)
   TOB2
   (FQ TRANS2)
   ((PARSE NG OBJ OBJ1) NIL FAIL)
   ((PARSE CLAUSE TO OBJ2) AD FAIL)
   TOB
   (FQ TRANS)
   ((PARSE CLAUSE TO OBJ1) AD FAIL)
   PASV
   ;contained in a box: the agent of CONTAIN has another preposition
   ((AND (VERBQ INAGENT) (PARSE NIL IN)) AGENT NIL)
   ((PARSE AGENTP) NIL AD)
   AGENT
   ((USEGAP AGENT) AD NIL)
   ((PARSE NG AGENT) AD FAIL)
   BE
   (FQ BE)
   ((PARSE ADJG COMP) AD NIL)
   ((PARSE PREPG COMP) AD NIL)
   ((PARSE NG COMP) AD NIL)
   ((USEGAP COMP) AD NIL)
   ;is the red cube on a green cube?: the preposition group belongs to the clause
   ((AND (CQ YES-NO) (NOT (CQ AGAIN))) NIL FAIL)
   (FQ AGAIN)
   (POP)
   (POP)
   ((PARSE NG SUBJ NOPREPG) VG FAIL)
   AD
   ((AND (NQ BINDER) (PARSE CLAUSE BOUND)) AD NIL)
   ((PARSE TIMW) AD NIL)
   ((SMCL) NIL (CLAUSE))
   ((CQ SUBREL) NIL RETURN)
   ;which is bigger than ... but is not as wide as ...
   (FORK)
   RETURN))

(PDEFINE NG
  (((PARSE EITHER) NIL START)
   (FQ EITHER)
   START
   ((CQ QUEST) QUEST NIL)
   ((AND (NOT (NQ DET)) (PARSE PRON)) PRON NIL)
   ((PARSE PROPN) PROPN NIL)
   ((PARSE TPRON) TPRON NIL)
   ((PARSE DET) NIL NUMBER)
   (FQ DET)
   (* H)
   (TRNSF NS NPL DEF INDEF ALL NO ANY DEM)
   ((NEWWORD) RETURN NIL)
   NUMBER
   ((PARSE NUMD) NIL QNUM)
   ((PARSE NUM) NUM FAIL)
   QNUM
   ((PARSE NUM) NIL ADJ)
   NUM
   (FQ NUM)
   ((AND (NQ OF) (PARSE PREPG OF)) NIL ADJ)
   (FQ OF)
   ((SMNGOF) SMNG FAIL)
   QUEST
   ((PARSE QDET) NIL FAIL)
   (FQ DET)
   (* H)
   (TRNSF NS NPL HOWMANY WHAT)
   ;what supports the pyramid?: SUPPORTS is also a plural noun
   ((AND (OR (NQ NOUN) (NQ ADJ)) (NOT (NQ V3PS))) ADJ NIL)
   ((CQ HOWMANY) FAIL SMNG0)
   ADJ
   ((PARSE ADJ) ADJ NIL)
   ((PARSE NOUN) NIL INCOM)
   ((AGREE) NIL FAIL)
   ((ISQ H POSS) NIL SMNG0)
   ;the tallest pyramid's: what was found so far is the determiner of a larger group
   ((POSSESSIVE) ADJ FAIL)
   INCOM
   ;two; the tallest
   ((OR (CQ NUM) (ISQ H SUP)) NIL FAIL)
   (FQ INCOM)
   (GO SMNG0)
   TPRON
   (* H)
   (TRNSF NS INDEF ALL NO ANY)
   (FQ TPRONG)
   TPADJ
   ((PARSE ADJ) TPADJ NIL)
   SMNG0
   ((SMNG1) NIL (NOUN))
   SMNG
   ((AND (NQ PREP) (NOT (NQ NOTQ)) (NOT (NQ AGENTP)) (NOT (CQ NOPREPG)) (PARSE PREPG Q)) SMNG NIL)
   ;is the block supported by a cube?: the participle belongs to the clause too
   ((AND (NOT (AND (CQ NOPREPG) (NQ VB EN))) (PARSE CLAUSE RSQ)) SMNG NIL)
   RETSM
   ((SMNG2) CONJ NIL)
   ((POPQ) RETSM (REFERENCE))
   PROPN
   ((SMPROPN) CONJ FAIL)
   PRON
   ((SMPRON) RETURN (PRONOUN))
   CONJ
   (SMCONJ)))

(PDEFINE PREPG
  (((CQ OF) NIL PREP)
   ((PARSE OF) OBJ FAIL)
   PREP
   ((PARSE PREP) NIL FAIL)
   OBJ
   ((PARSE NG OBJ PREPOBJ) NIL FAIL)
   ((CQ OF) RETURN NIL)
   ((SMPREP) RETURN (PREPOSITION))))

(PDEFINE ADJG
  (((PARSE AS) AS NIL)
   ((PARSE ADJ COMPAR) NIL PLAIN)
   (FQ COMPAR)
   ((PARSE THAN) NIL FAIL)
   ((PARSE NG OBJ) SM FAIL)
   AS
   (FQ AS)
   ((PARSE ADJ) NIL FAIL)
   ((PARSE AS) NIL FAIL)
   ((PARSE NG OBJ) SM FAIL)
   PLAIN
   ((PARSE ADJ) NIL FAIL)
   SM
   ((SMADJG) RETURN FAIL)))

(PDEFINE VG
  (((CQ IMPER) NIL ING)
   ((PARSE VB INF (MVB)) RETURN FAIL)
   ING
   ((CQ ING) NIL EN)
   ((PARSE VB ING (MVB)) RETURN FAIL)
   EN
   ((CQ EN) NIL TO)
   ((PARSE VB EN (MVB)) RETURN FAIL)
   TO
   ((CQ TO) NIL FINITE)
   ((PARSE TO) NIL FAIL)
   ((PARSE VB INF (MVB)) RETURN FAIL)
   FINITE
   ;the first verb may already have been found in front of the subject (QAUX)
   ((QAUX) NIL FIRST)
   ((QAUXQ BE) BE NIL)
   ((QAUXQ HAVE) HAVE INF)
   FIRST
   ((PARSE VB) NIL FAIL)
   ((OR (ISQ H PRES) (ISQ H PAST) (ISQ H INF)) NIL FAIL)
   (* H)
   (TRNSF PRES PAST NEG MODAL)
   ((ISQ H BE) BE NIL)
   ((ISQ H HAVE) HAVE NIL)
   ((OR (ISQ H DO) (ISQ H MODAL)) INF NIL)
   (MVB)
   (GO RETURN)
   INF
   ((PARSE NOT) NIL INF1)
   (FQ NEG)
   INF1
   ((PARSE VB INF) NIL FAIL)
   ((AND (ISQ H BE) (CQ MODAL)) BE NIL)
   (MVB)
   (GO RETURN)
   HAVE
   (FQ PERFECT)
   ((PARSE VB EN) NIL FAIL)
   ((ISQ H BE) BE NIL)
   (MVB)
   (GO RETURN)
   BE
   ((PARSE NOT) NIL BE1)
   (FQ NEG)
   BE1
   ((PARSE VB ING (MVB)) NIL BE2)
   (FQ PROGRESSIVE)
   (GO RETURN)
   BE2
   ((PARSE VB EN (MVB)) NIL BE3)
   (FQ PASV)
   (GO RETURN)
   BE3
   (FQ BE)
   RETURN))
