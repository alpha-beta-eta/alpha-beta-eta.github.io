#lang racket
(provide thunk:cordis_paper.html)
(require (except-in SMathML H2. H3. H4. Definition Theorem Lemma Corollary proof)
         "cordis_paper_diagrams.rkt")
(define ((en-present tag) %heading attr* . html*)
  (define id (%heading-id %heading))
  (define section (%heading-section %heading))
  `(,tag ,(attr*-set attr* 'id id)
         ,(format "~a. " (format-section section))
         . ,html*))
(define (en-cite %heading)
  (define id (%heading-id %heading))
  (define section (%heading-section %heading))
  (Cite "Section " `(a ((href ,(string-append "#" id))) ,(format-section section))))
(define ((make-en-heading tag level) #:attr* [attr* '()] #:id [id #f] . html*)
  `(,(build-%heading #:present (en-present tag) #:cite en-cite
                     #:level level #:id id)
    ,attr* . ,html*))
(define H2. (make-en-heading 'h2 2))
(define H3. (make-en-heading 'h3 3))
(define H4. (make-en-heading 'h4 4))
(define split2 (&split 2))
(define-infix*
  (&vdash $vdash))
(define (Judge Γ t T)
  (&vdash Γ (&: t T)))
(define $unit (: $lp0 $rp0))
(define $effect (Mi "effect"))
(define $coeffect (Mi "coeffect"))
(define $get (Mi "get"))
(define $put (Mi "put"))
(define $op (Mi "op"))
(define $handle (Mi "handle"))
(define $with (Mi "with"))
(define-Entry*
  (Definition "Definition " "definition")
  (Theorem "Theorem " "theorem")
  (Lemma "Lemma " "lemma")
  (Corollary "Corollary " "corollary"))
(define ((proof) . x*)
  (keyword-apply
   Div '(#:attr*) '(((class "proof")))
   (I "Proof.") " " `(,@x* ,Q.E.D.)))
(define split1 (&split 1))
(define (Ind k . x*)
  (apply : (Mspace #:attr* `((width ,(format "~aem" k)))) x*))
(define (Tab #:attr* [attr* '()] align . row*)
  (keyword-apply
   Mtable '(#:attr*) `(((columnalign ,align) . ,attr*))
   (map (lambda (row) (apply Mtr (map Mtd row))) row*)))
(define (Bold s) (Mi s #:attr* '((mathvariant "bold"))))
(define (Sans s) (Mi s #:attr* '((mathvariant "sans-serif"))))
(define $let (Bold "let"))
(define $inkw (Bold "in"))
(define $match (Bold "match"))
(define (Let x v)
  (split1 $let (&= x v) $inkw))
(define $Maybe (Sans "Maybe"))
(define $Nothing (Sans "Nothing"))
(define $Just (Sans "Just"))
(define $Set (Sans "Set"))
(define (Maybe x) (app $Maybe x))
(define (Just x) (app $Just x))
(define (Typed x T) (@: x T))
(define $ast (Mo "*"))
(define $diamond (Mo "&diamond;"))
(define-infix*
  (&diamond $diamond))
(define (∂ x) (: $part x))
(define ∂Γ (∂ Γ))
(define ∂²Γ (: (^ $part $2) Γ))
(define Γ->Γ (&-> Γ Γ))
(define TwoΓ (&c* (par0 Γ->Γ) (par0 Γ->Γ)))
(define $id (Mi "id"))
(define (Id X) (_ $id X))
(define $pr (Mi "pr"))
(define $pr_1 (_ $pr $1))
(define $pr_2 (_ $pr $2))
(define $track (Mi "track"))
(define $track_Γ (_ $track Γ))
(define $recover (Mi "recover"))
(define $recover_Γ (_ $recover Γ))
(define $effect_Γ (_ $effect Γ))
(define $effect^iter_Γ (_^ $effect Γ (Mi "iter")))
(define $𝔗_Γ (_ $T:fraktur Γ))
(define $𝔈_Γ (_ $E:fraktur Γ))
(define $𝔈_∂Γ (_ $E:fraktur ∂Γ))
(define $𝔈*_Γ (_^ $E:fraktur Γ $ast))
(define $𝔈*_∂Γ (_^ $E:fraktur ∂Γ $ast))
(define $𝔍_Γ (_ $I:fraktur Γ))
(define $𝔍*_Γ (_^ $I:fraktur Γ $ast))
(define (TrackΓ f g) (appl $track_Γ f g))
(define (Recover x) (app $recover_Γ x))
(define (Effect e) (app $effect_Γ e))
(define $eta_Γ (_ $eta Γ))
(define $p-> (Mo "&rharu;"))
(define $zigrarr (Mo "&zigrarr;"))
(define $\\ (Mo "&setminus;"))
(define $models (Mo "&models;"))
(define $!models (Mo "&nvDash;"))
(define $simeq (Mo "&simeq;"))
(define $approx (Mo "&approx;"))
(define-infix*
  (&p-> $p->)
  (&zigrarr $zigrarr)
  (&\\ $\\)
  (&models $models)
  (&!models $!models)
  (&simeq $simeq)
  (&approx $approx))
(define-@lized-op*
  (@diamond &diamond)
  (@p-> &p->)
  (@cup &cup)
  (@in &in)
  (@models &models))
(define $epsiv (Mi "&epsiv;"))
(define $Type (Mi "Type"))
(define $dom (Mi "dom"))
(define (Dom x) (app $dom x))
(define $set (Mi "set"))
(define $isolate (Mi "isolate"))
(define $intercept (Mi "intercept"))
(define $notify (Mi "notify"))
(define (Upd s k v) (: s (bra0 (&\|-> k v))))
(define (Lam x t) (: $lambda x $. t))
(define (V_ k) (_ $V:script k))
(define (M_ k) (_ $M:script k))
(define (A_ k) (_ $A:script k))
(define (⊕_ k) (_ $oplus k))
(define (&⊕_ k . x*) (apply (make-infix (⊕_ k) '&⊕_) x*))
(define (Cases . row*)
  (: $lc
     (apply Tab "left left" row*)))
(define (If . x*) (apply : (Mtext "if&nbsp;") x*))
(define Σ^iso (^ Σ (Mi "iso")))
(define Σ^inter (^ Σ (Mi "inter")))
(define $𝔇^inter (^ $D:fraktur (Mi "inter")))
(define $𝔇_Σ (_ $D:fraktur Σ))
(define $𝔈*_Σ (_^ $E:fraktur Σ $ast))
(define $effect_Σ (_ $effect Σ))
(define Γ_∞ (_ Γ $inf))
(define (Lift a) (^ a Σ))
(define $𝔍^A_Σ (_^ $I:fraktur Σ $A:script))
(define (For . x*) (apply : (Mtext "for&nbsp;") x*))
(define $quad (Mspace #:attr* '((width "1em"))))
(define (Sim S . x*) (apply (make-infix (_ $simeq S) 'Sim) x*))
(define (Approx A . x*) (apply (make-infix (_ $approx A) 'Approx) x*))
(define (Quotient X S) (&/ X (_ $simeq S)))
(define (E^ S) (_^ $E:fraktur Γ S))
(define (I^ S) (_^ $I:fraktur Γ S))
(define $reach (Mi "reach"))
(define (Reach i) (app $reach i))
(define $len (Mi "len"))
(define (𝔐 i) (app $M:fraktur i))
(define $pr_23 (_ $pr (&cm $2 $3)))
(define (∀ x . P*) (apply : $forall x $. P*))
(define (∃ x . P*) (apply : $exists x $. P*))
(define (Set-of x . p*) (cur0 (: x $\| (apply : p*))))
(define $root (Sans "root"))
(define $Inactive (Sans "Inactive"))
(define $Reloading (Sans "Reloading"))
(define $Active (Sans "Active"))
(define $Unloading (Sans "Unloading"))
(define (Reloading i g w) (appl $Reloading i g w))
(define (Active g w) (appl $Active g w))
(define (Unloading g w) (appl $Unloading g w))
(define (Fib . x*) (ang0 (apply &cm x*)))
(define $𝔇_Γ (_ $D:fraktur Γ))
(define $𝔓_Γ (_ $P:fraktur Γ))
(define $ℭ_Γ (_ $C:fraktur Γ))
(define $𝔉_Γ (_ $F:fraktur Γ))
(define $F_γ (_ $F $gamma))
(define $Θ_Γ (_ Θ Γ))
(define (_n x) (_ x $n))
(define (_m x) (_ x $m))
(define (Named f n x) (app (_ f n) x))
(define $installed (Mi "installed"))
(define $provider (Mi "provider"))
(define $target (Mi "target"))
(define $quiet (Mi "quiet"))
(define $relied (Mi "relied"))
(define (Restr x S) (_ (: x $\|) S))
(define (Rule name . j*)
  (: (keyword-apply &rule '(#:space) '(3) j*) $quad (Mtext name)))
(define (Rules . r*)
  (MB (apply Tab #:attr* '((rowspacing "1.2em")) "center" (map list r*))))
(define (FigCaption . x*)
  (keyword-apply P '(#:attr*) '(((style "text-align: center"))) x*))
(define (:state x y name)
  (G `(rect ((x ,(n2s (- x 55))) (y ,(n2s (- y 19))) (width "110") (height "38")
             (rx "8") (fill "#eeeeee") (stroke "#888888")))
     (:math x y #:w 110 #:h 38 name)))
(define (:label x y name)
  `(text ((x ,(n2s x)) (y ,(n2s y)) (text-anchor "middle") (dominant-baseline "central")
          (stroke "none") (font-size "14"))
         ,name))
(define (Row . x*) (apply Tr (map Td x*)))
(define (HRow . x*) (apply Tr (map Th x*)))
(define (CTable #:attr* [attr* '()] . html*)
  (keyword-apply Table '(#:attr*) `(((style "margin: auto") . ,attr*)) html*))
(define (^t x) (^ x $t))
(define (^t+1 x) (^ x (&+ $t $1)))
(define (_n^t x) (_^ x $n $t))
(define $step (Mi "step"))
(define $edit (Mi "edit"))
(define (RuleAt name n) (app (Mi name) n))
(define d∪p_n (&cup $d_n $p_n))
(define $𝔍^A_Γ (_^ $I:fraktur Γ $A:script))
(define $prec (Mo "&prec;"))
(define $simeq_K (_ $simeq $K))
(define-infix*
  (&prec $prec)
  (&simeq_K $simeq_K))
(define (CO a b) (: $lb0 (&cm a b) $rp0))
(define $lhd (Mo "&vltri;"))
(define-infix*
  (&lhd $lhd))
(define $omega^* (^ $omega $ast))
(define $m_j+1 (_ $m (&+ $j $1)))
(define (Sn x) (app $S x))
(define (Vn x) (app $V x))
(define (Bn x) (app $B x))
(define (γ′^ x) (^ $gamma (: $prime x)))
(define (^T x) (^ x $T))
(define $Either (Sans "Either"))
(define $Right (Sans "Right"))
(define Kw B)
(define $own (Mi "own"))
(define-infix*
  (&R (Mo "R" #:attr* '((mathvariant "italic")))))
(define (Cites . x*)
  `(span ()
         "["
         ,@(map (lambda (x)
                  (if (regexp-match? #rx"^[0-9]+$" x)
                      `(a ((href ,(string-append "#ref-" x))) ,x)
                      x))
                x*)
         "]"))
(define (Bib n . x*)
  (Tr #:attr* `((id ,(format "ref-~a" n)))
      (Td #:attr* '((style "vertical-align: top; padding-right: 1em; white-space: nowrap"))
          (format "[~a]" n))
      (apply Td x*)))
(define (Url u) `(a ((href ,u)) ,u))
(define (Cmt . x*)
  (keyword-apply Span '(#:attr*) '(((style "color: var(--code-dim)"))) "&#9655; " x*))
(define (Algorithm n title . row*)
  (keyword-apply
   Table
   '(#:attr*)
   `(((id ,(format "alg-~a" n))
      (style ,(string-append "margin: 1em auto; width: 100%; border-collapse: collapse; "
                             "border-top: 1.5px solid; border-bottom: 1.5px solid"))))
   (Tr (Th #:attr* '((colspan "2")
                     (style "text-align: left; font-weight: normal; border-bottom: 1px solid"))
           (B (format "Algorithm ~a" n)) " " title))
   row*))
(define (guides k)
  (if (= k 0)
      "padding: 0 0 0 0.3em"
      (format (string-append
               "padding: 0 0 0 ~aem; background: repeating-linear-gradient(to right, "
               "transparent 0 0.6em, #bbb 0.6em calc(0.6em + 1px), "
               "transparent calc(0.6em + 1px) 1.5em) no-repeat 0.3em 0 / ~aem 100%")
              (+ 0.3 (* 1.5 k)) (* 1.5 k))))
(define (Ln n k . x*)
  (Tr (Td #:attr* '((style "width: 2em; text-align: right; padding: 0 0.6em 0 0; font-size: 0.8em"))
          (number->string n))
      (keyword-apply Td '(#:attr*) `(((style ,(guides k)))) x*)))
(define (AlgRef n)
  `(a ((href ,(format "#alg-~a" n))) ,(format "Algorithm ~a" n)))
(define (RTable . row*)
  (keyword-apply
   Table
   '(#:attr*)
   `(((style ,(string-append "margin: 1em auto; border-collapse: collapse; "
                             "border-top: 1.5px solid; border-bottom: 1.5px solid"))))
   row*))
(define (R2 #:top? [top? #f] a b)
  (Tr #:attr* (if top? '((style "border-top: 1px solid")) '())
      (Td #:attr* '((style "padding-right: 2em; vertical-align: top")) a)
      (Td b)))
(define (^u x) (^ x $u))
(define (_n^u x) (_^ x $n $u))
(define (_m^t x) (_^ x $m $t))
(define Ψ-chain (@compose (^ Ψ $t_l) $..c (^ Ψ $t_1)))
(define $Ψ^t (^t Ψ))
(define lifecycle.svg
  (diagram
   680 260
   `(circle ((cx "17") (cy "172") (r "13") (fill "#dddddd") (stroke "#888888")))
   (:state 220 172 $Inactive) (:state 418 110 $Reloading)
   (:state 617 172 $Active) (:state 418 233 $Unloading)
   (:edge (pt 17 172) (pt 220 172) #:start-gap 14 #:end-gap 57 #:shift -5)
   (:edge (pt 220 172) (pt 17 172) #:start-gap 57 #:end-gap 14 #:shift -5)
   (:label 97 148 "O-Insert") (:label 97 197 "O-Remove")
   (:path (pt 220 152) (pt 220 110) (pt 360 110)) (:label 293 88 "L-Begin")
   (:path (pt 473 110) (pt 617 110) (pt 617 150)) (:label 545 88 "L-Finish")
   (:edge (pt 418 129) (pt 418 214) #:gap 2) (:label 458 172 "L-Divert")
   (:path (pt 617 191) (pt 617 233) (pt 476 233)) (:label 545 213 "L-Leave")
   (:path (pt 363 233) (pt 220 233) (pt 220 194)) (:label 293 213 "L-Unload")
   `(path ((d "M 405 91 C 375 30, 461 30, 431 89") (fill "none")
           (marker-end "url(#arrow-head)")))
   (:label 418 18 "L-Iter")))
;diagrams
(define track-square.svg
  (diagram
   240 170
   (:math 60 30 Γ) (:math 180 30 Γ)
   (:math 60 135 ∂Γ) (:math 180 135 ∂Γ)
   (:edge (pt 60 30) (pt 180 30)) (:math 120 14 $f)
   (:edge (pt 60 135) (pt 180 135)) (:math 120 155 $f^)
   (:edge (pt 60 135) (pt 60 30) #:gap 16) (:math 35 82 $pr_1)
   (:edge (pt 180 135) (pt 180 30) #:gap 16) (:math 205 82 $pr_1)
   (:2cell (pt 120 45) (pt 120 120)) (:math 148 82 #:w 50 $track)))
(define recover-chain.svg
  (diagram
   420 215
   (:math 40 30 Γ) (:math 150 30 Γ) (:math 260 30 Γ) (:math 370 30 Γ)
   (:math 40 130 ∂Γ) (:math 150 130 ∂Γ) (:math 260 130 ∂Γ) (:math 370 130 ∂Γ)
   (:edge (pt 40 30) (pt 150 30)) (:math 95 12 $f_1)
   (:edge (pt 150 30) (pt 260 30) #:dash? #t)
   (:edge (pt 260 30) (pt 370 30)) (:math 315 12 $f_n)
   (:edge (pt 40 130) (pt 150 130)) (:math 95 150 (_prime $f $1))
   (:edge (pt 150 130) (pt 260 130) #:dash? #t)
   (:edge (pt 260 130) (pt 370 130)) (:math 315 150 (_prime $f $n))
   (:2cell (pt 95 42) (pt 95 115)) (:math 123 80 #:w 50 $track)
   (:2cell (pt 205 42) (pt 205 115)) (:math 233 80 #:w 50 $track)
   (:2cell (pt 315 42) (pt 315 115)) (:math 343 80 #:w 50 $track)
   (:path (pt 370 147) (pt 370 180) (pt 40 180) (pt 40 150))
   (:math 205 197 #:w 80 $recover)))
(define witness-triangle.svg
  (diagram
   300 170
   (:math 50 30 Γ) (:math 250 30 Γ) (:math 150 145 ∂Γ)
   (:edge (pt 50 30) (pt 250 30) #:shift -3) (:math 150 12 $f)
   (:edge (pt 250 30) (pt 50 30) #:shift -3) (:math 150 48 $g)
   (:edge (pt 50 30) (pt 150 145)) (:math 82 100 $e)
   (:edge (pt 150 145) (pt 250 30)) (:math 228 100 $pr_1)
   (:2cell (pt 150 128) (pt 150 60)) (:math 170 95 #:w 30 $pr_2)))
(define two-level.svg
  (diagram
   420 280
   (:math 155 35 #:color dark-red Γ) (:math 370 35 Γ)
   (:math 45 143 #:color dark-red ∂Γ) (:math 262 143 #:color dark-red ∂Γ)
   (:math 155 252 #:color dark-red ∂²Γ)
   (:edge (pt 155 35) (pt 370 35) #:shift -3) (:math 262 17 $f)
   (:edge (pt 370 35) (pt 155 35) #:shift -3) (:math 262 53 $g)
   (:edge (pt 155 35) (pt 262 143) #:color dark-red) (:math 222 72 #:color dark-red $e)
   (:2cell (pt 262 126) (pt 262 64)) (:math 285 100 $pr_2)
   (:edge (pt 262 143) (pt 370 35)) (:math 335 100 $pr_1)
   (:edge (pt 45 143) (pt 262 143) #:shift -3) (:math 200 125 $f^)
   (:edge (pt 262 143) (pt 45 143) #:shift -3) (:math 155 161 $g^)
   (:edge (pt 45 143) (pt 155 252) #:color dark-red) (:math 75 208 #:color dark-red $e^)
   (:2cell (pt 155 235) (pt 155 172)) (:math 178 210 $pr_2)
   (:edge (pt 155 252) (pt 262 143)) (:math 228 212 $pr_1)
   (:2cell (pt 185 70) (pt 95 162) #:color dark-red)
   (:math 112 100 #:color dark-red (Bold "effect"))))
(define (thunk:cordis_paper.html)
  (parameterize ([local-entry? #f])
  (TnTmPrelude
   #:title "A Programming Paradigm for Spatiotemporal Composability"
   #:css "styles.css"
   (H1. "A Programming Paradigm for Spatiotemporal Composability")
   (P "Yifan Shi" (Sup "1,2") ", Wei Zhang" (Sup "1") ", Tianyi Cui" (Sup "2"))
   (P (Sup "1") (B "Peking University") " " (Sup "2") (B "DeepSeek-AI"))
   (H2 "Abstract")
   (P "Modern software&mdash;from plugin systems to self-evolving agent harnesses&mdash;increasingly "
      "requires " (Em "dynamic composition") ", yet its formal foundations remain underdeveloped. "
      "We identify two orthogonal dimensions of the problem: " (Em "temporal composability")
      ", the ability to completely revert a component's side effects upon removal, and "
      (Em "spatial composability") ", the ability to declare and reactively manage "
      "inter-component dependencies. We address the two dimensions by lifting classical effect "
      "and coeffect concepts to runtime mechanisms. In particular, we formalize "
      (Em "revertible effects") ", in which every context transformation carries an inverse that "
      "the runtime holds, establishing temporal composability local to one component. "
      "We formalize " (Em "reactive coeffects") ", in which every context change is classified "
      "against a component's coeffect specification to drive its activation and deactivation, "
      "establishing spatial composability local to one component. We then unify the effect "
      "context and the coeffect context into a single context type and mediate every effect and "
      "coeffect through it, yielding a discipline we call the " (Em "context paradigm")
      "; the mediation induces an observational equivalence up to which the effects of distinct "
      "components interleave without disturbing one another. Combining these mechanisms into "
      "the notion of a " (Em "component") ", we give a calculus of dynamic composition whose "
      "metatheory carries spatiotemporal composability from a single component to a whole "
      "system of interleaved components. We implement these ideas in " (Em "Cordis")
      ", a meta-framework of spatiotemporal composability that provides a core library with "
      "effect tracking and coeffect resolution, as well as a declarative component loader with "
      "configuration reconciliation and hot module replacement.")
   (H2. "Introduction" #:id "introduction")
   (P "Composition&mdash;assembling complex systems from simpler parts&mdash;is a foundational "
      "principle of software engineering " (Cites "1") ". Traditionally, composition is " (Em "static")
      ": function calls, module imports, and class inheritance are resolved at compile time "
      "and remain fixed throughout execution. However, modern software increasingly demands "
      (Em "dynamic") " composition, where components are loaded, unloaded, and reconfigured "
      "at runtime. Plugin architectures " (Cites "2") " and self-evolving agent harnesses both require "
      "systems that can safely add and remove functionality on the fly, yet current practice "
      "defers to coarse-grained mechanisms " (Cites "3") " that reconfigure only by restarting, discarding "
      "runtime state. Despite the growing practical importance of dynamic composition, its "
      "theoretical foundations remain underdeveloped, compared to the rich formal frameworks "
      "available for static composition.")
   (H3. "Dimensions of Composability" #:id "dimensions-of-composability")
   (P "To characterize the requirements of dynamic composition, we identify two orthogonal "
      "dimensions beyond the well-studied algebraic aspects of composition:"
      (Ul (Li (B "Temporal composability") " addresses the " (Em "time")
              " dimension: upon removal of a component, the modifications the component made "
              "to the shared environment must be completely and safely reversed. This requires "
              "tracking every resource allocation, event registration, and state mutation the "
              "component performs, and guaranteeing their orderly reclamation upon removal.")
          (Li (B "Spatial composability") " addresses the " (Em "space")
              " dimension: components must be able to declare, discover, and resolve their "
              "dependencies on one another in a structured and verifiable manner. This requires "
              "managing dependency topology and coordinating component lifecycles in response "
              "to dependency changes.")))
   (P "In the static setting, temporal composability reduces to lexical scoping (e.g., "
      "RAII " (Cites "4") ", bracket patterns " (Cites "5") "), and spatial composability reduces to module import "
      "resolution " (Cites "6") ". In the dynamic setting, where components arrive and depart at runtime, "
      "both dimensions become significantly harder: temporal composability must handle "
      "long-lived, stateful effects whose scope is not lexically bounded; and spatial "
      "composability must handle dependencies that appear, disappear, or change identity "
      "during execution.")
   (H3. "Motivating Examples" #:id "motivating-examples")
   (H4. "Plugin Systems" #:id "plugin-systems")
   (P "Plugin systems are a canonical instance of dynamic composition. We use Visual Studio "
      "Code (VSCode), one of the most widely-used extensible IDEs, as a representative example.")
   (P (B "Temporal limitation.") " VSCode runs all extensions in a shared process called the "
      "extension host. Although extensions can be installed dynamically, this host provides "
      "no mechanism to unload an individual extension's code at runtime. Once an "
      "extension's " (Code "activate") " function has executed, disabling or uninstalling "
      "it requires restarting the entire host, affecting all loaded extensions. Purely "
      "declarative extensions such as themes, keybindings, and snippets carry no code and can "
      "be removed freely. Among the top 100 extensions by install count, however, 87 contain "
      "executable code" (Sup "1") " and will therefore require such a restart upon removal. "
      "Although VSCode provides a " (Code "deactivate") " hook, it serves only as a graceful "
      "shutdown callback during the host process' termination, and thus does not enable "
      "live removal. Moreover, the hook separates effect disposal from effect creation (in "
      (Code "activate") "), violating locality of concern and making complete cleanup "
      "difficult to verify.")
   (P (B "Spatial limitation.") " VSCode does provide " (Code "extensionDependencies")
      " for declaring dependencies between extensions, but it sees little use: among the top "
      "100 extensions by install count, only 7 declare " (Code "extensionDependencies")
      " on non-built-in extensions." (Sup "1") " This scarcity reflects the shape of the "
      "extension API, which exposes fixed, surface-level extension points such as commands, "
      "views, and language features. Extensions contribute to the host through these points "
      "rather than depending on one another, so inter-extension dependencies rarely arise. "
      "Moreover, VSCode's mechanism for inter-extension interaction provides no structural "
      "contract: it exposes an extension's functionality to others through "
      (Code "vscode.extensions.getExtension(...).exports") ", but the returned value is untyped ("
      (Code "any") " by default), so the dependent cannot rely on a checked interface. In short, "
      "VSCode steers extensions toward a fixed set of host-provided extension points, and "
      "offers no safe, structured way for them to depend on one another.")
   (P "These two limitations are not unique to VSCode; they recur across plugin systems "
      "generally " (Cites "2" ", " "7") ", differing only in degree.")
   (P (Small (Sup "1") "Data retrieved from the Visual Studio Code Marketplace on June 9, 2026."))
   (H4. "Self-Evolving Agent Harnesses" #:id "self-evolving-agent-harnesses")
   (P "Modern AI agents rely on runtime agent harnesses " (Cites "8" "&ndash;" "10") ". These systems may compose "
      "diverse tool suites " (Cites "11") " and execution environments, govern permissions and sandboxing, "
      "maintain session state and persistence, provide context management and memory "
      "systems " (Cites "12") ", orchestrate subagents and multi-agent workflows " (Cites "13") ", and expose "
      "interfaces to users and automation. A future harness may generate and deploy "
      "modifications to its own components while continuously serving requests. "
      "Model-synthesized reusable tools provide a narrower precursor to component-level "
      "self-modification " (Cites "14") ". Each such modification is itself an instance of dynamic "
      "composition.")
   (P "Because these modifications occur continuously and with limited or no human oversight, "
      "dynamic composability becomes indispensable. Without temporal composability, each "
      "self-modification forces a full restart that discards all process-local accumulated "
      "state; at such frequency the cumulative unavailability becomes substantial, and "
      "in-flight tasks are disrupted repeatedly; even worse, a faulty self-modification can "
      "disable the very process needed to recover. Without spatial composability, each module "
      "must itself detect and adapt to changes in the modules it depends on as they appear, "
      "disappear, or change identity, and can do so only by ad hoc means; even worse, a naive "
      "code-replacement strategy may silently break dependents or introduce circular "
      "dependencies that surface only at reload time.")
   (H4. "The Coarse-Grained Workaround" #:id "the-coarse-grained-workaround")
   (P "One reason dynamic composability has received limited formal attention is that "
      "operating systems and container orchestrators already provide a coarse-grained "
      "substitute. Operating systems yield temporal composability at the granularity of a "
      "process; container orchestrators " (Cites "3") " yield spatial composability at the granularity of "
      "a service. In practice, most software tolerates the lack of fine-grained composability "
      "by deferring to these coarse-grained mechanisms: a misbehaving module is handled by "
      "restarting the process, and a service dependency is managed by the container "
      "orchestrator.")
   (P "However, this workaround imposes substantial costs. Temporally, each restart discards "
      "all process-local accumulated state (e.g., caches, connections, partial computations), "
      "and rebuilding it takes seconds to minutes " (Cites "15") "; maintaining availability in the interim "
      "requires redundant replicas, incurring resource overhead to compensate for the "
      "inability to recover a single component. Spatially, container-level orchestration "
      "cannot express dependencies between components sharing an address space, and "
      "introduces network overhead for interactions that could be local function calls. Both "
      "mechanisms operate at the boundary of processes and containers, yet modern systems "
      "increasingly compose at a finer level. This granularity mismatch demands a "
      "compositional abstraction that manages effects and dependencies at the same level as "
      "the components themselves.")
   (H3. "Contributions" #:id "contributions")
   (P "The two dimensions of dynamic composability concern, respectively, how computations "
      (Em "modify") " and how they " (Em "depend on") " their environment. These two directions "
      "are what " (Em "effect systems") " " (Cites "16" ", " "17") " and " (Em "coeffect systems")
      " " (Cites "18" ", " "19") " formalize: effects provide the formal vocabulary for reasoning about "
      "environmental modifications, and coeffects for reasoning about environmental "
      "requirements. However, existing formulations restrict reasoning to compile-time "
      "analysis over lexically fixed scopes, and do not extend to dynamic scenarios where "
      "components arrive and depart at runtime. By lifting effects to a revertible runtime "
      "model and coeffects to a reactive dependency resolution mechanism, we obtain a unified "
      "formal foundation for dynamic composability, one that is language-agnostic and "
      "applicable to any software architecture requiring dynamic composition. We make the "
      "following contributions:"
      (Ol (Li "We formalize " (B "revertible effects") " (" (Ref "revertible-effects") "): every context "
              "transformation carries an explicit inverse that the runtime holds, and both "
              "tracking and recovery preserve composition, so the context is recovered upon "
              "component removal. This establishes local temporal composability.")
          (Li "We formalize " (B "reactive coeffects") " (" (Ref "reactive-coeffects") "): a component declares "
              "the coeffects it requires as a specification, and each change of the context is "
              "classified against that specification as activating, deactivating, or neutral, "
              "driving the component's activation and deactivation. This establishes local "
              "spatial composability.")
          (Li "We introduce the " (B "context paradigm") " (" (Ref "the-context-paradigm") "): the effect context "
              "and the coeffect context are unified into a single context type, every effect "
              "and coeffect is mediated through it, and the mediation induces an observational "
              "equivalence up to which the effects of distinct components attain independence.")
          (Li "We develop a calculus of dynamic composition (" (Ref "a-calculus-of-dynamic-composition") "), which combines the "
              "two mechanisms into the notion of a " (B "component") " and gives them an "
              "operational semantics. The metatheory then carries spatiotemporal composability "
              "from a single component to a whole system of interleaved components.")
          (Li "We implement these ideas in " (B "Cordis") " (" (Ref "implementation-and-case-study") "), a meta-framework of "
              "spatiotemporal composability that provides a core library realizing the formal "
              "model with effect tracking and coeffect resolution, as well as a declarative "
              "component loader with configuration reconciliation and hot module replacement.")))
   (H2. "Preliminaries" #:id "preliminaries")
   (P "This section provides a concise overview of effect and coeffect systems&mdash;the two "
      "theoretical pillars underlying our work. We assume familiarity with basic type theory "
      "and category theory; the goal here is to fix notation and introduce the key "
      "abstractions that " (Ref "revertible-effects-and-reactive-coeffects") " will operationalize as runtime mechanisms.")
   (H3. "Effects" #:id "effects")
   (P "In the simply typed lambda calculus (STLC) " (Cites "20" ", " "21") ", a typing judgment "
      (Judge Γ $t $T) " states that term " $t " has type " $T " under context " Γ ". An "
      (Em "effect system") " refines the type to describe what side effects a computation may "
      "produce, yielding judgments of the form"
      (MBL "(1)" (Judge Γ $t (_ $T $effect))))
   (P "Here, the result type is annotated with an element of an effect algebra that describes "
      "which side effects the computation may produce, enabling compositional reasoning about "
      "stateful computations. This approach originates with Lucassen and Gifford " (Cites "22") ", who "
      "introduced a kinded type system distinguishing types, effects, and regions to discover "
      "scheduling constraints in parallel programs.")
   (P (B "Monadic effects.") " Moggi " (Cites "16") " first modeled computational effects categorically "
      "via monads; Wadler " (Cites "23") " popularized the approach in Haskell. A monad "
      (tu0 $T $eta $mu) " on a category " $C:script " encapsulates an effectful computation as a "
      "value of type " (app $T $A) ", with " (&: $eta (&-> $A (app $T $A)))
      " lifting pure values and " (&: $mu (&-> (app $T (app $T $A)) (app $T $A)))
      " sequencing nested computations. Classic instances include the Maybe monad (for "
      "partiality), State monad (for mutable state), and IO monad (for external interaction).")
   (P (B "Algebraic effects.") " Plotkin and Power " (Cites "17" ", " "24") " showed that algebraic operations "
      "determine monads, establishing a framework in which effect interfaces are decoupled "
      "from their implementations. An effect signature " Σ " declares a set of operations "
      "(e.g., " (&: $get (&-> $unit $S)) ", " (&: $put (&-> $S $unit)) " for state); programs "
      "invoke operations freely without committing to a particular interpretation. Plotkin "
      "and Pretnar " (Cites "25") " subsequently introduced " (Em "effect handlers")
      ", which interpret operations by providing continuation semantics:"
      (MBL "(2)" (split2 $handle $e $with (cur0 (&\|-> (appl $op $v $kappa) $..h)))))
   (P "The handler receives the operation argument " $v " and the delimited continuation "
      $kappa ", which it may invoke zero, one, or multiple times, enabling exceptions, "
      "coroutines, and non-determinism within a uniform framework " (Cites "26") ". Languages such as "
      "Koka " (Cites "27" ", " "28") ", Eff " (Cites "29") ", and OCaml 5 " (Cites "30") " have adopted algebraic effects with varying "
      "design trade-offs.")
   (H3. "Coeffects" #:id "coeffects")
   (P "Dually to effects, a " (Em "coeffect system") " " (Cites "18" ", " "31") " enriches the context rather "
      "than the type, yielding judgments of the form"
      (MBL "(3)" (Judge (_ Γ $coeffect) $t $T)))
   (P "Here, the context is annotated with an element of a coeffect algebra describing what "
      "the computation requires from its environment, such as resources to access, "
      "permissions to hold, or services to depend on. While effects model a program's impact "
      "on the world, coeffects model the world's constraints on the program.")
   (P (B "Comonadic coeffects.") " The idea of using comonads to structure context-dependent "
      "computation was first developed by Uustalu and Vene " (Cites "32") ", who proposed symmetric "
      "(semi)monoidal comonads as the dual of Moggi's monadic framework for effects, "
      "capturing notions such as dataflow and attribute evaluation. Petricek et al. " (Cites "18") " "
      "built on this foundation to propose coeffects as a unified static analysis of "
      "context-dependence. A comonad " (tu0 $D $epsilon $delta) " captures context-dependent "
      "computation: " (&: $epsilon (&-> (app $D $A) $A)) " extracts the current value from a "
      "context, and " (&: $delta (&-> (app $D $A) (app $D (app $D $A))))
      " duplicates context for nested access. The Environment comonad "
      (&= (app $D $X) (&c* $E $X)) " models dependence on a fixed environment " $E
      "; the Stream comonad " (&= (app $D $X) (&-> $NN $X))
      " models dependence on temporal data.")
   (P (B "Graded coeffects.") " For finer-grained tracking, " (Em "graded")
      " coeffect systems use a pre-ordered semiring " (&= $S:script (tu0 $S $<= $+ $c* $0 $1))
      " as the coeffect algebra " (Cites "33") ", a discipline later unified with graded effects by "
      "Gaboardi et al. " (Cites "19") ". Elements of " $S " annotate each variable binding to quantify its "
      "usage: " $0 " for unused, " $1 " for linear use, " $n " for bounded use, " $inf
      " for unrestricted use. The semiring operations compose coeffects sequentially "
      (par0 $c*) " and in parallel " (par0 $+) ", enabling precise resource tracking, "
      "sensitivity analysis " (Cites "34") ", and information-flow control " (Cites "35" ", " "36") " within a unified "
      "algebraic framework " (Cites "37") ".")
   (H3. "Relationship to Dynamic Composability" #:id "relationship-to-dynamic-composability")
   (P "Effect and coeffect systems organize reasoning about computation along two "
      "complementary directions: effects describe how a computation " (Em "modifies")
      " its environment, whereas coeffects describe how it " (Em "depends on")
      " its environment. These two directions correspond to the two dimensions of dynamic "
      "composability identified in " (Ref "introduction") ":"
      (Ul (Li (B "Temporal composability") " demands that a component's modifications to the "
              "shared environment be revertible upon unloading. The relevant effects are the "
              "stateful ones, which durably transform that environment; undoing such a "
              "transformation requires it to admit an inverse.")
          (Li (B "Spatial composability") " demands that inter-component dependencies be "
              "declared and managed reactively. Such dependencies are the very thing "
              "coeffects capture, and managing them amounts to resolving each against what "
              "the environment supplies.")))
   (P "However, classical effect and coeffect systems are static instruments: effects are "
      "tracked within lexically fixed scopes and discharged by compile-time handlers; "
      "coeffect annotations are verified against contexts determined before execution. "
      "Dynamic composition, by contrast, requires these guarantees to hold for components "
      "that arrive and depart at runtime, against contexts that evolve continuously. No fixed "
      "lexical scope can delimit a plugin loaded after deployment; no compile-time context "
      "can anticipate dependencies that emerge from runtime configuration.")
   (P "This motivates a shift in perspective: rather than extending static type systems with "
      "more annotations, we reify the conceptual structures of effects and coeffects so that "
      "a runtime can operate on them directly, establishing dynamically the guarantees these "
      "systems provide statically.")
   (H2. "Revertible Effects and Reactive Coeffects"
        #:id "revertible-effects-and-reactive-coeffects")
   (P "This section lifts the concepts of effects and coeffects introduced in "
      (Ref "preliminaries") " to runtime mechanisms, constructing a theory of dynamic "
      "composition. The central idea is to turn the " (Em "typing contexts")
      " carrying effects and coeffects into " (Em "context types")
      ", runtime-operable types that reify the context as a first-class entity. "
      (Ref "revertible-effects") " models an effect as a context transformation paired with an "
      "inverse that the runtime holds, establishing temporal composability local to one "
      "component; " (Ref "reactive-coeffects") " models a coeffect as a declared dependency "
      "against which every context change is classified, establishing its spatial "
      "counterpart. Each local guarantee stops where other components enter. Toward the "
      "global form of both, " (Ref "the-context-paradigm") " unifies the two contexts into one "
      "and introduces the " (Em "context paradigm") ": every effect and coeffect is mediated "
      "through the unified context, and the mediation induces the observational equivalence "
      "up to which every later equality is read. " (Ref "attaining-independence")
      " then establishes effect independence and coeffect commutativity, under which the "
      "effects of distinct components interleave without disturbing one another.")
   (H3. "Revertible Effects" #:id "revertible-effects")
   (P (Em "Temporal composability") " is the ability to load and unload components at "
      "runtime such that, upon unloading, the shared environment is recovered to its "
      "pre-composition state. This requires that every modification a component makes to the "
      "environment be both trackable and recoverable. We therefore model an effect as a "
      "function of type " (&-> Γ (&c* Γ (par0 Γ->Γ))) ": applied to the current context, it "
      "yields the modified context together with an explicit inverse. Supplying that inverse "
      "is what lets the effect be reverted, and returning it to the runtime is what makes the "
      "effect trackable. We call such effects " (Em "revertible") ": by composing these "
      "inverses during execution, local temporal composability becomes a structural "
      "guarantee.")
   (H4. "Effect Context" #:id "effect-context")
   (P "Given any impure function " (&: $f (&zigrarr $X $Y)) ", we transform it into a pure form "
      (&: $f (&-> (&c* Γ $X) (&c* Γ $Y))) ", where " Γ " is the context type. On this pure "
      "form, all possible side effects can be represented as transformations on " Γ
      ": for any fixed input " (&: $x $X) ", the induced map "
      (&: (&\|-> $gamma (app $pr_1 (appl $f $gamma $x))) Γ->Γ)
      " captures the side effect of " $f " independently of the return value. Effects on "
      Γ " therefore live in the monoid of transformations " Γ->Γ " under composition "
      $compose ", where each monoid axiom has a direct reading as a property of effects:"
      (Ul (Li (Em "Closure") ": the sequential composition of two effects is again an effect;")
          (Li (Em "Associativity") ": a composite effect is independent of how it is "
              "bracketed;")
          (Li (Em "Identity") ": " (Id Γ) ", the identity function on " Γ
              ", acts as the unit of composition.")))
   (P "To model effects that can be undone, we pair each transformation " $f
      " with another transformation " $g " that undoes " $f ", and call " $g " a "
      (Em "left inverse") " of " $f ", abbreviated to " (Em "inverse")
      " throughout the paper. Undoing is one-sided: what an inverse is held to is "
      (&compose $g $f) " and never " (&compose $f $g) ". Pairs of transformations carry a "
      "multiplication of their own:")
   ((Definition #:id "def-1")
    "Define the " (Em "twisted composition") " of pairs of context transformations by"
    (MBL "(4)" (&:= (&compose (tu0 $f_1 $g_1) (tu0 $f_2 $g_2))
                    (tu0 (&compose $f_1 $f_2) (&compose $g_2 $g_1)))))
   (P "As for " $compose " itself, the left operand acts after the right, and the inverses "
      "accumulate in the opposite order. It makes " (&c* (par0 Γ->Γ) (par0 Γ->Γ))
      " a monoid with unit " (tu0 (Id Γ) (Id Γ)) ", the product of the monoid of "
      "transformations with its opposite, which we call the twisted composition monoid "
      $𝔗_Γ " over " Γ ".")
   (P "To track effects within the context itself, we introduce the following definition:")
   ((Definition #:id "def-2")
    "Given a context " Γ ", define its " (Em "effect context") " as:"
    (MBL "(5)" (&:= ∂Γ (&c* Γ (par0 Γ->Γ))))
    "It can be understood as a pair " (tu0 $gamma $phi) ", where:"
    (Ul (Li (&: $gamma Γ) " is the current context state;")
        (Li (&: $phi Γ->Γ) " is the " (Em "accumulator") ", the composite of the inverses of "
            "the effects performed so far, and the function that recovers the context to its "
            "initial state."))
    "In particular, the initial effect context can be represented as "
    (tu0 $gamma_0 (Id Γ)) ".")
   (P "We also write " ∂²Γ " for "
      (&= (: $part (par0 ∂Γ)) (&c* ∂Γ (@-> ∂Γ ∂Γ))) "; iterating " $part
      " this way yields the tower " (&cm Γ ∂Γ ∂²Γ $..c) ".")
   (P "Given the presence of the accumulator " $phi ", all effects performed on " ∂Γ
      " can be tracked and the context can be recovered. We now give the concrete "
      "constructions for tracking and recovery.")
   ((Definition #:id "def-3")
    "Define the transformation " $track_Γ " on pairs of context functions:"
    (MBL "(6)" (Tab "left center center center center center center"
                    (list $track_Γ $: TwoΓ $-> ∂Γ $-> ∂Γ)
                    (list $track_Γ $= (tu0 $f $g) $\|-> (tu0 $gamma $phi) $\|->
                          (tu0 (app $f $gamma) (&compose $phi $g))))))
   (P "This transformation converts a forward function " $f " together with a candidate "
      "inverse " $g " into a transformation of the effect context " ∂Γ ". Applying "
      (TrackΓ $f $g) " to a state " (tu0 $gamma $phi) " transforms " $gamma " by " $f
      " and composes the inverse " $g " onto " $phi ", thereby tracking the effect of " $f
      " in the context.")
   ((Theorem #:id "thm-4")
    "For every " (&in (tu0 $f $g) TwoΓ) ", write " (&:= $f^ (TrackΓ $f $g))
    "; then the following diagram commutes, that is,"
    (MBL "(7)" (&= (&compose $pr_1 $f^) (&compose $f $pr_1)))
    track-square.svg)
   ((proof)
    "For all " (&in (tu0 $gamma $phi) ∂Γ) ":"
    (MB (deriv (appl (@compose $pr_1 (TrackΓ $f $g)) $gamma $phi)
               (appl $pr_1 (app $f $gamma) (&compose $phi $g))
               (app $f $gamma)
               (appl (@compose $f $pr_1) $gamma $phi))))
   (P (Ref "thm-4") " ensures that tracking leaves the forward behavior untouched: on the "
      "context state, " (TrackΓ $f $g) " acts as " $f " does, whatever candidate inverse it "
      "carries.")
   ((Theorem #:id "thm-5")
    $track_Γ " is a monoid homomorphism from " $𝔗_Γ " into " (&-> ∂Γ ∂Γ) ". That is,"
    (Ol (Li (&= (TrackΓ (Id Γ) (Id Γ)) (Id ∂Γ)) ";")
        (Li "for all " (&in (&cm (tu0 $f_1 $g_1) (tu0 $f_2 $g_2)) $𝔗_Γ) ","
            (MBL "(8)" (&= (app $track_Γ (&compose (tu0 $f_1 $g_1) (tu0 $f_2 $g_2)))
                           (&compose (TrackΓ $f_1 $g_1) (TrackΓ $f_2 $g_2)))))))
   ((proof)
    (Ol (Li "The unit is carried to the unit, since "
            (&= (appl (TrackΓ (Id Γ) (Id Γ)) $gamma $phi)
                (tu0 $gamma (&compose $phi (Id Γ)))
                (tu0 $gamma $phi))
            ".")
        (Li "For the multiplication, take any " (&in (tu0 $gamma $phi) ∂Γ) ":"
            (MB (deriv (appl (@compose (TrackΓ $f_1 $g_1) (TrackΓ $f_2 $g_2)) $gamma $phi)
                       (appl (TrackΓ $f_1 $g_1) (app $f_2 $gamma) (&compose $phi $g_2))
                       (tu0 (app $f_1 (app $f_2 $gamma)) (&compose $phi $g_2 $g_1))
                       (appl (TrackΓ (&compose $f_1 $f_2) (&compose $g_2 $g_1))
                             $gamma $phi))))))
   (P (Ref "thm-5") " ensures that tracking one pair at a time agrees with tracking their "
      "twisted composite at once, so a sequence of tracked effects can be reasoned about as "
      "a single tracked effect.")
   ((Definition #:id "def-6")
    "Define the transformation " $recover_Γ " on " ∂Γ ":"
    (MBL "(9)" (Tab "left center center center center"
                    (list $recover_Γ $: ∂Γ $-> ∂Γ)
                    (list $recover_Γ $= (tu0 $gamma $phi) $\|->
                          (tu0 (app $phi $gamma) (Id Γ))))))
   (P "This transformation applies the recovery function " $phi " to the current state "
      $gamma " and resets " $phi " to the identity. The following diagram illustrates how "
      $recover " recovers the context to its initial state after a sequence of effects "
      (&:= (_prime $f $i) (TrackΓ $f_i $g_i)) ", " (&= $i (&cm $1 $..c $n))
      ", has been applied to " ∂Γ ":"
      recover-chain.svg)
   (P "The diagram shows that the tracked effects followed by " $recover " carry the "
      "initial effect context back to itself. Each tracking step in fact preserves the "
      "result of recovery itself, from whatever state it is taken:")
   ((Theorem #:id "thm-7")
    "For every " (&in (tu0 $gamma $phi) ∂Γ) " and every pair " (tu0 $f $g) " with "
    (&= (app $g (app $f $gamma)) $gamma) ","
    (MBL "(10)" (&= (Recover (appl (TrackΓ $f $g) $gamma $phi))
                    (appl $recover_Γ $gamma $phi))))
   ((proof)
    (MB (deriv (Recover (appl (TrackΓ $f $g) $gamma $phi))
               (appl $recover_Γ (app $f $gamma) (&compose $phi $g))
               (tu0 (app $phi (app $g (app $f $gamma))) (Id Γ))
               (&= (tu0 (app $phi $gamma) (Id Γ)) (appl $recover_Γ $gamma $phi)))))
   (P (Ref "thm-7") " ensures that a tracked effect whose inverse reverts it does not move "
      "the result of recovery: recovering after the step returns what recovering before it "
      "would have. Recovery reads a state through the quantity " (app $phi $gamma)
      " alone, so the guarantee amounts to preserving " (app $phi $gamma) "; we refer to "
      (&= (app $phi $gamma) $gamma_0) " as the " (Em "soundness invariant") " of a state in "
      ∂Γ ". In particular, starting from the initial effect context " (tu0 $gamma_0 (Id Γ))
      ", every state reached by tracked effects whose inverses revert them satisfies the "
      "invariant, and recovery carries each such state back to " (tu0 $gamma_0 (Id Γ)) ".")
   (P "The preservation along a sequence follows from " (Ref "thm-5") " in one application. "
      "Let " (&cm (tu0 $f_1 $g_1) $..c (tu0 $f_n $g_n)) " be applied in order from "
      (tu0 $gamma $phi) ", and write " (&= $delta_0 $gamma) " and "
      (&= $delta_i (app $f_i (_ $delta (&- $i $1)))) " for the intermediate context states. "
      "By " (Ref "thm-5") ", the composite "
      (&compose (TrackΓ $f_n $g_n) $..c (TrackΓ $f_1 $g_1)) " is a single tracking step, "
      $track_Γ " of the twisted composite "
      (tu0 (&compose $f_n $..c $f_1) (&compose $g_1 $..c $g_n))
      ". If each inverse reverts its own step, "
      (&= (app $g_i $delta_i) (_ $delta (&- $i $1)))
      ", then the composite inverse carries " $delta_n " back to the start: "
      (&= (app (@compose $g_1 $..c $g_n) $delta_n) $delta_0 $gamma)
      ". The twisted composite therefore meets the hypothesis of " (Ref "thm-7") " at "
      $gamma ", and one application of the theorem gives"
      (MBL "(11)" (&= (Recover (appl (@compose (TrackΓ $f_n $g_n) $..c (TrackΓ $f_1 $g_1))
                                     $gamma $phi))
                      (appl $recover_Γ $gamma $phi))))
   (P "A pair with " (&= (&compose $g $f) (Id Γ)) " meets the hypothesis at every state.")
   (H4. "Effect Functions" #:id "effect-functions")
   (P "The " $track "/" $recover " model of the previous section has two limitations:"
      (Ol (Li (TrackΓ $f $g) " fixes " $g " before any context state is seen, so one uniform "
              $g " has to meet the hypothesis of " (Ref "thm-7") " at every state the effect "
              "is applied at. Reverting needs less: an inverse for the one state where " $f
              " is applied, which may differ from state to state. A per-state inverse cannot "
              "be fixed in the argument position before the state is seen; it has to be "
              "returned at the point of application.")
          (Li $recover_Γ " is all-or-nothing: it cannot selectively undo one effect while "
              "retaining others.")))
   (P "To address the two issues, we enhance the model at the input and output sides "
      "respectively:"
      (Ol (Li "On the input side, we not only transform " Γ " but also return an inverse "
              "function alongside it, so that the inverse is supplied where the effect is "
              "applied: " (&-> Γ (&c* Γ (par0 Γ->Γ))) ", i.e., " (&-> Γ ∂Γ) ";")
          (Li "On the output side, we not only transform " ∂Γ " but also return an inverse "
              "function alongside it, so that one effect can be undone while the others are "
              "retained: " (&-> ∂Γ (&c* ∂Γ (@-> ∂Γ ∂Γ))) ", i.e., " (&-> ∂Γ ∂²Γ) ".")))
   (P "The two changes give the input and the output the same shape, i.e., a map from a "
      "context to the transformed context paired with an inverse: " (&-> Γ ∂Γ)
      " on the input side and " (&-> ∂Γ ∂²Γ) " on the output side. One type family "
      "therefore covers both levels, and we define it at each context as the effect function "
      "type " $𝔈_Γ ", refined by a witness to " $𝔈*_Γ ":")
   ((Definition #:id "def-8")
    "Define the effect function " $𝔈_Γ " and " (Em "witnessed") " effect function "
    $𝔈*_Γ " as:"
    (MBL "(12)"
         (Tab "left"
              (list (&:= $𝔈_Γ (&-> Γ (&c* Γ (par0 Γ->Γ)))))
              (list (&:= $𝔈*_Γ (@: $e (&-> Γ (&c* Γ (par0 Γ->Γ))))))
              (list (Ind 1.5 $c*
                         (@-> (Typed $gamma Γ) (Typed $delta Γ) (Typed $g Γ->Γ)
                                    (@-> (&= (tu0 $delta $g) (app $e $gamma))
                                               (&= (app $g $delta) $gamma)))))))
    "where " (app $e $gamma) " yields a pair " (tu0 $delta $g) " representing:"
    (Ul (Li (&: $delta Γ) " is the new context;")
        (Li (&: $g Γ->Γ) " is the inverse function of the current effect.")))
   (P "The witness holds each returned inverse to one equation, "
      (&= (app $g $delta) $gamma) ": the inverse is required to revert the effect only at "
      "the state where it was applied. An element of " $𝔈*_Γ " may therefore choose a "
      "different inverse at every state. A single " $g " with "
      (&= (&compose $g $f) (Id Γ)) " meets the equation at every state at once, so the "
      "assignment " (&\|-> (tu0 $f $g) $gamma (tu0 (app $f $gamma) $g))
      " carries such a pair into " $𝔈*_Γ ", and " (Ref "thm-11") " shows this assignment "
      "to be a homomorphism. The following commutative diagram states the same condition: "
      "the inverse " $e " returns reverts the transformation at the state where " $e
      " was applied:"
      witness-triangle.svg)
   (P "Since effect functions " $𝔈_Γ " are no longer endomorphisms on the context, they "
      "cannot be directly composed. We therefore define a new operation for effect "
      "composition:")
   ((Definition #:id "def-9")
    "Given functions " (&in (&cm $f $g) $𝔈_Γ) ", define their " (Em "effect composition")
    " " (&diamond $f $g) " as:"
    (MBL "(13)" (Tab "left center center center center"
                     (list (&diamond $f $g) $: Γ $-> ∂Γ)
                     (list (&diamond $f $g) $= $gamma $\|->
                           (Tab "left"
                                (list (Let (tu0 $delta $s) (app $g $gamma)))
                                (list (Let (tu0 $epsilon $t) (app $f $delta)))
                                (list (tu0 $epsilon (&compose $s $t))))))))
   ((Theorem #:id "thm-10")
    "Effect composition carries the monoid structure of " $𝔗_Γ " over to " $𝔈_Γ
    ". That is,"
    (Ol (Li (tu0 $𝔈_Γ $diamond) " is a monoid with unit "
            (&:= $eta_Γ (&\|-> $gamma (tu0 $gamma (Id Γ)))) ";")
        (Li "the assignment " (&\|-> (tu0 $f $g) $gamma (tu0 (app $f $gamma) $g))
            " is a monoid homomorphism from " $𝔗_Γ " into " $𝔈_Γ ".")))
   ((proof)
    (Ol (Li "Associativity and the unit laws follow componentwise from those of "
            $compose ".")
        (Li "Write " (&= $e_i (&\|-> $gamma (tu0 (app $f_i $gamma) $g_i))) "; then "
            (&= (app (@diamond $e_1 $e_2) $gamma)
                (tu0 (app $f_1 (app $f_2 $gamma)) (&compose $g_2 $g_1)))
            ", which is the image of " (&compose (tu0 $f_1 $g_1) (tu0 $f_2 $g_2))
            ", and " (tu0 (Id Γ) (Id Γ)) " maps to " $eta_Γ ".")))
   ((Theorem #:id "thm-11")
    "Witnessing survives effect composition, and a uniform inverse witnesses at every "
    "state. That is,"
    (Ol (Li $𝔈*_Γ " is a submonoid of " $𝔈_Γ ";")
        (Li "the homomorphism of " (Ref "thm-10") " carries every pair with "
            (&= (&compose $g $f) (Id Γ)) " into " $𝔈*_Γ ".")))
   ((proof)
    (Ol (Li "The unit lies in " $𝔈*_Γ " since " (&= (app (Id Γ) $gamma) $gamma)
            ". For closure, take " (&in (&cm $f $g) $𝔈*_Γ) " and any " (&in $gamma Γ)
            ", and let " (&cm (&= (tu0 $delta $s) (app $g $gamma))
                              (&= (tu0 $epsilon $t) (app $f $delta)))
            ", so that " (&= (app (@diamond $f $g) $gamma) (tu0 $epsilon (&compose $s $t)))
            ". Then " (&= (app $s $delta) $gamma) " and " (&= (app $t $epsilon) $delta)
            ", therefore " (&= (app (@compose $s $t) $epsilon) (app $s $delta) $gamma) ".")
        (Li (&= (&compose $g $f) (Id Γ)) " gives " (&= (app $g (app $f $gamma)) $gamma)
            " at every " $gamma ", so the image of such a pair is witnessed at every state.")))
   (P "Just as " $track " lifts a pair of transformations on " Γ " to " ∂Γ ", we define "
      $effect " to lift " $𝔈_Γ " to " $𝔈_∂Γ ":")
   ((Definition #:id "def-12")
    "Define the effect function transformation " $effect_Γ " as:"
    (MBL "(14)" (Tab "left center center center center center center"
                     (list $effect_Γ $: $𝔈_Γ $-> ∂Γ $-> ∂²Γ)
                     (list $effect_Γ $= $e $\|-> (tu0 $gamma $phi) $\|->
                           (Tab "left"
                                (list (Let (tu0 $delta $g) (app $e $gamma)))
                                (list (tu0 (tu0 $delta (&compose $phi $g))
                                           (TrackΓ $g (&compose $pr_1 $e)))))))))
   (P "Since " (Effect $e) " is itself " $𝔈_∂Γ ", what it returns is an inverse in the "
      "sense of " (Ref "def-8") " read one level up. That inverse is itself a " $track
      " of the pair obtained by swapping the two directions of the effect. The ordinary "
      "tracking rule applies once more: undoing the effect is an effect in its own right, "
      "transforming the state by " $g ", and the way to undo " (Em "that")
      " is to perform the effect again, which is what " (&compose $pr_1 $e)
      " does. The inverse therefore composes onto the accumulator it is handed, exactly as "
      $track " prescribes.")
   (P "We can now prove properties for " $effect " analogous to those of " $track ".")
   ((Theorem #:id "thm-13")
    $effect " preserves the " $diamond " operation. That is, "
    (: $forall (&in (&cm $f $g) $𝔈_Γ)) ":"
    (MBL "(15)" (&= (&diamond (Effect $f) (Effect $g)) (Effect (&diamond $f $g)))))
   ((proof)
    "Take any " (&in (tu0 $gamma $phi) ∂Γ) ", and let " (&= (tu0 $delta $s) (app $g $gamma))
    " and " (&= (tu0 $epsilon $t) (app $f $delta)) ", so that "
    (&= (app (@diamond $f $g) $gamma) (tu0 $epsilon (&compose $s $t))) " and "
    (&= (&compose $pr_1 (@diamond $f $g))
        (&compose (@compose $pr_1 $f) (@compose $pr_1 $g)))
    ". Then"
    (MB (deriv (appl (@diamond (Effect $f) (Effect $g)) $gamma $phi)
               (tu0 (tu0 $epsilon (&compose $phi $s $t))
                    (&compose (TrackΓ $s (&compose $pr_1 $g)) (TrackΓ $t (&compose $pr_1 $f))))
               (tu0 (tu0 $epsilon (&compose $phi $s $t))
                    (TrackΓ (&compose $s $t)
                           (&compose (@compose $pr_1 $f) (@compose $pr_1 $g))))
               (appl (Effect (&diamond $f $g)) $gamma $phi)))
    "where the first step unfolds " (Ref "def-12") " at " (tu0 $gamma $phi) " and at "
    (tu0 $delta (&compose $phi $s)) ", the second is " (Ref "thm-5")
    ", and the third folds " (Ref "def-12") ".")
   (P "How the two levels relate is what the following diagram shows. Its upper triangle is "
      "the witness condition of " $e ", according to " (Ref "def-8") ", and its lower "
      "triangle is the question of whether " $e^ " is witnessed the way " $e " is."
      two-level.svg)
   (P "Between the levels, the projection " $pr_1 " relates each lifted map to the map it "
      "lifts, as it does for " $track_Γ " in " (Ref "thm-4") ".")
   ((Theorem #:id "thm-14")
    "Let " (&in $e $𝔈_Γ) ", write " (&:= $f (&compose $pr_1 $e)) ", and let "
    (&:= $e^ (Effect $e)) " with forward map " (&:= $f^ (&compose $pr_1 $e^)) ". Then"
    (Ol (Li (&= (&compose $pr_1 $f^) (&compose $f $pr_1)) ";")
        (Li "for each " (&in (tu0 $gamma $phi) ∂Γ) ", the lifted inverse "
            (&:= $g^ (app $pr_2 (appl $e^ $gamma $phi))) " and the inverse "
            (&:= $g (app $pr_2 (app $e $gamma))) " witnessed there satisfy "
            (&= (&compose $pr_1 $g^) (&compose $g $pr_1)) ".")))
   ((proof)
    (Ol (Li "By " (Ref "def-12") ", "
            (&= (appl $f^ $gamma $phi) (tu0 (app $f $gamma) (&compose $phi $g)))
            ", whose state is " (&= (app $f $gamma) (appl (@compose $f $pr_1) $gamma $phi))
            ".")
        (Li "This is " (Ref "thm-4") " applied to " (&= $g^ (TrackΓ $g $f)) ".")))
   (P "Whether the lower triangle closes is settled by computing what the lifted inverse "
      "returns:")
   ((Theorem #:id "thm-15")
    "Let " (&in $e $𝔈*_Γ) " and write " (&:= $f (&compose $pr_1 $e)) ". Fix "
    (&in (tu0 $gamma $phi) ∂Γ) ", let " (&= (tu0 $delta $g) (app $e $gamma))
    ", and write " (tu0 Δ $g^) " for the value of " (Effect $e) " at " (tu0 $gamma $phi)
    ". Then"
    (MBL "(16)" (&= (app $g^ Δ) (tu0 $gamma (&compose $phi $g $f))))
    "The state is recovered exactly. The accumulator is restored as well, equivalently "
    (&in (Effect $e) $𝔈*_∂Γ) ", if and only if " (&= (&compose $g $f) (Id Γ))
    "; and in every case " (&= (app (@compose $phi $g $f) $gamma) (app $phi $gamma))
    ", so the soundness invariant is preserved.")
   ((proof)
    "By " (Ref "def-12") ", " (&= Δ (tu0 $delta (&compose $phi $g))) " and "
    (&= $g^ (TrackΓ $g $f)) ", so"
    (MB (&= (app $g^ Δ) (tu0 (app $g $delta) (&compose $phi $g $f))
            (tu0 $gamma (&compose $phi $g $f))))
    "using " (&= (app $g $delta) $gamma) ". Membership in " $𝔈*_∂Γ " requires this to "
    "equal " (tu0 $gamma $phi) " at every input; taking " (&= $phi (Id Γ))
    " turns the equality of accumulators into " (&= (&compose $g $f) (Id Γ))
    ", and that condition conversely gives the equality of accumulators for every " $phi
    ". Finally " (&= (app (@compose $phi $g $f) $gamma) (app $phi (app $g $delta))
                     (app $phi $gamma)) ".")
   (P "The lower triangle therefore closes only when the inverse witnessed at " $gamma
      " reverts " $f " at every state, so " $effect_Γ " does not carry " $𝔈*_Γ " into "
      $𝔈*_∂Γ ". What holds in every case is agreement at " $gamma ": "
      (&= (Recover (app $g^ Δ)) (appl $recover_Γ $gamma $phi)) ", which is the whole of what "
      (Ref "thm-7") " assumes of an accumulator, so reverting leaves the recovery target "
      "untouched.")
   (H4. "Effect Iterators" #:id "effect-iterators")
   (P "What a component loads by is not one effect but a sequence of them, and what its "
      "unloading reverts is the whole sequence. Reverting effects in the reverse order of "
      "application requires nothing further, because each inverse then meets the state its "
      "own application produced:")
   ((Theorem #:id "thm-16")
    "Let " (&in (&cm $e_1 $..c $e_n) $𝔈*_Γ) " be applied in order from "
    (tu0 $gamma_0 (Id Γ)) " and reverted in the reverse order. Then"
    (Ol (Li "each revert recovers the context state its application ran against;")
        (Li "every intermediate state satisfies the soundness invariant.")))
   ((proof)
    "Each step is an application or a revert. An application carries " (tu0 $gamma $phi)
    " to " (tu0 $delta (&compose $phi $g)) " with " (&= (app $g $delta) $gamma)
    ", so it preserves " (app $phi $gamma) " by " (Ref "thm-7") ", whose hypothesis is "
    "exactly the witness of " $𝔈*_Γ ". Reverting in the reverse order hands each inverse "
    "the state its own application produced, so by " (Ref "thm-15") " that revert recovers "
    "the preceding state exactly and preserves " (app $phi $gamma) " as well; neither "
    "conclusion depends on the accumulator the inverse receives.")
   (P "The sequence itself deserves a reification. An " (Em "effect iterator")
      " performs it one effect at a time, each of whose iterations yields the modified "
      "context, an inverse, and a continuation:")
   ((Definition #:id "def-17")
    "Define the effect iterator " $𝔍_Γ " and " (Em "witnessed") " effect iterator "
    $𝔍*_Γ " as the following recursive types:"
    (MBL "(17)"
         (Tab "left"
              (list (&:= $𝔍_Γ (: $mu $I:fraktur $. (&-> Γ (&c* Γ (par0 Γ->Γ) (Maybe $I:fraktur))))))
              (list (&:= $𝔍*_Γ
                         (: $mu $I:fraktur $.
                            (@: $e (&-> Γ (&c* Γ (par0 Γ->Γ) (Maybe $I:fraktur)))))))
              (list (Ind 1.5 $c*
                         (@-> (Typed $gamma Γ) (Typed $delta Γ) (Typed $g Γ->Γ)
                                    (Typed $o (Maybe $I:fraktur))
                                    (@-> (&= (tu0 $delta $g $o) (app $e $gamma))
                                               (&= (app $g $delta) $gamma)))))))
    "where " (app $e $gamma) " yields a triple " (tu0 $delta $g $o) " representing:"
    (Ul (Li $delta " is the new context;")
        (Li $g " is the inverse function of the current effect;")
        (Li $o " indicates the continuation:"
            (Ul (Li $Nothing " signals iteration termination;")
                (Li (Just $i) " provides the next iteration.")))))
   (P "The witness holds each iteration to the constraint " (Ref "def-8") " places on a "
      "single effect, and the continuation a witnessed iterator yields is again witnessed.")
   (P "The effect iterator transformation " $effect^iter_Γ " extends " $effect_Γ
      " to the iterator structure through recursive invocation:")
   ((Definition #:id "def-18")
    "Define the effect iterator transformation " $effect^iter_Γ " as:"
    (MBL "(18)"
         (Tab "left center center center center center center"
              (list $effect^iter_Γ $: $𝔍_Γ $-> ∂Γ $-> ∂²Γ)
              (list $effect^iter_Γ $= $i $\|-> (tu0 $gamma $phi) $\|->
                    (Tab "left"
                         (list (Let (tu0 $delta $g $o) (app $i $gamma)))
                         (list (Let $t (TrackΓ $g (&compose $pr_1 $i))))
                         (list (split1 $match $o))
                         (list (Ind 1 (Tab "left left"
                                           (list (: $\| $Nothing $=>)
                                                 (tu0 (tu0 $delta (&compose $phi $g)) $t))
                                           (list (: $\| (Just $i^) $=>)
                                                 (Let (tu0 $s $r)
                                                      (appl (app $effect^iter_Γ $i^)
                                                            $delta (&compose $phi $g))))
                                           (list $ (tu0 $s (&compose $t $r)))))))))))
   (P "At each iteration, the inverse " $g " is composed onto " $phi " in application order, "
      "so the accumulator " (&compose $phi $g_1 $..c $g_k) " reverts the effects in LIFO "
      "order when applied (" (Ref "thm-16") "). Because " $effect^iter_Γ " lands in the same "
      (&-> ∂Γ ∂²Γ) " as " $effect_Γ " does, an iterator is an effect in its own right and can "
      "be used wherever an effect can, and " (Ref "a-calculus-of-dynamic-composition") " reads a component's whole loading as "
      "one iterator. The " (Maybe $I:fraktur) " continuation makes a boundary available between "
      "any two consecutive iterations, at which the context is whatever the iterations so "
      "far have made it and the accumulator recovers those and nothing more. In this sense "
      "the effect iterator is a reified delimited continuation, the structure that "
      "mainstream languages expose through the " (Code "yield") " operator " (Cites "38") ", so the "
      "model maps directly onto the generators they already provide.")
   (P "A plain effect function is the degenerate case: an " (&in $e $𝔈_Γ)
      " embeds as the iterator whose first iteration already yields " $Nothing ","
      (MBL "(19)" (&\|-> $gamma (split1 $let (&= (tu0 $delta $g) (app $e $gamma)) $inkw
                                        (tu0 $delta $g $Nothing)))))
   (P "and the embedding carries " $𝔈*_Γ " into " $𝔍*_Γ ", the two witnesses asking the "
      "same equation. Every notion defined at iterators below is read at an effect function "
      "through this embedding.")
   (P "Together, these constructions constitute " (Em "revertible effects")
      ": each effect function in " $𝔈*_Γ " explicitly provides its own inverse, " $effect
      " tracks the effect on " ∂Γ ", and the " $diamond " operation composes effect "
      "functions while preserving revertibility. What they deliver is "
      (Em "local temporal composability") ", local in that the guarantee is read of one "
      "component's effects taken by themselves. We take that to be the following criterion: "
      "for every sequence of effect functions a component applies, the accumulator recovers "
      "the context it began at (" (Ref "thm-7") "), and reverting the sequence hands each "
      "inverse the state its own application ran against (" (Ref "thm-16") "). Loading a "
      "component is running one iterator and accumulating its inverses in " $phi
      "; unloading it is applying " $phi ". Two things the criterion leaves out, and both "
      "arrive once several components are in play: reverting out of the order the "
      "accumulator imposes, and a sequence that interleaves the effects of others. Both are "
      "supplied by independence, a condition on the effects rather than a property of the "
      "construction (" (Ref "attaining-independence") ").")
   (H3. "Reactive Coeffects" #:id "reactive-coeffects")
   (P (Em "Spatial composability") " is the ability for components to declare dependencies "
      "on one another and for the system to resolve, provide, and withdraw those "
      "dependencies at runtime. This requires that dependency satisfaction be re-evaluated "
      "whenever the shared context changes, so that a component activates when its "
      "dependencies become available and deactivates when they are withdrawn. We therefore "
      "model dependencies of a component as a specification and classify each change to the "
      "context, against that specification, as activating, deactivating, or neutral. "
      "Classifying against the specification is what detects a change in satisfaction; "
      "responding to that classification is what drives activation and deactivation. We "
      "call such coeffects " (Em "reactive") ": by classifying context changes and driving "
      "activation and deactivation from them, local spatial composability becomes a "
      "structural guarantee.")
   (H4. "Coeffect Context" #:id "coeffect-context")
   (P "Traditional inversion-of-control (IoC) containers " (Cites "39") " typically model dependencies "
      "as simple key-value mappings. This section formalizes IoC as a coeffect context that "
      "synergizes with revertible effects to provide a mathematical foundation for dynamic "
      "composition.")
   ((Definition #:id "def-19")
    "Given a type family " (&: $V:script (&-> $K $Type)) ", define the "
    (Em "coeffect context") " as the dependent partial function type:"
    (MBL "(20)" (&:= Σ (&p-> (Typed $k $K) (V_ $k))))
    "where " (&: $sigma Σ) " is a finite partial function assigning to each "
    (&sube (&in $k (Dom $sigma)) $K) " a value of type " (V_ $k) ". We write:"
    (Ul (Li (app $sigma $k) " for application (defined when " (&in $k (Dom $sigma)) ");")
        (Li (Upd $sigma $k $v) " for the table binding " $v " at " $k
            " and agreeing with " $sigma " elsewhere;")
        (Li (&\\ $sigma $k) " for restriction (defined when " (&in $k (Dom $sigma)) ");")
        (Li (&in $k (Dom $sigma)) " for membership.")))
   (P "The use of a type family " $V:script " ensures that each dependency key " $k
      " is associated with a specific value type " (V_ $k) ", providing static type safety "
      "for dependency access. Extension and restriction carry preconditions, imposed by the "
      "operations below: a dependency cannot be provided twice (" (&!in $k (Dom $sigma))
      " for extension) nor revoked if absent (" (&in $k (Dom $sigma)) " for restriction). A "
      "violated precondition is signaled as an error and produces no transition, so the "
      "effect algebra, which describes the transitions that do occur, applies to these "
      "operations unchanged. A reader preferring to internalize the failure may read every "
      (&p-> Σ Σ) " below as " (&-> Σ (Maybe Σ)) " and compose in the " $Maybe " monad ("
      (Ref "effects") "), at the cost of replacing each identity by the partial identity on "
      "the operation's domain. Based on this context structure, we define two core "
      "operations:")
   ((Definition #:id "def-20")
    "The " $get " and " $set " operations on " Σ " are defined as:"
    (MBL "(21)"
         (Tab "left center center center center center center"
              (list $get $: (Typed $k $K) $-> Σ $p-> (V_ $k))
              (list $get $= $k $\|-> $sigma $\|-> (app $sigma $k))
              (list $set $: (&c* (Typed $k $K) (V_ $k)) $-> Σ $p->
                    (&c* Σ (@p-> Σ Σ)))
              (list $set $= (tu0 $k $v) $\|-> $sigma $\|->
                    (tu0 (Upd $sigma $k $v) (Lam $sigma^ (&\\ $sigma^ $k))))))
    "where " (app $get $k) " requires " (&in $k (Dom $sigma)) " and " (appl $set $k $v)
    " requires " (&!in $k (Dom $sigma)) " as preconditions.")
   (P "Notably, " (appl $set $k $v) " has type " $𝔈*_Σ ", i.e., an effect function on the "
      "coeffect context. We can therefore directly apply the effect machinery from "
      (Ref "revertible-effects") ": " $effect_Σ " provides automatic tracking and recovery of "
      "dependency registrations. This is the synergy between reactive coeffects and "
      "revertible effects: coeffect operations are effects, and effects are revertible.")
   (H4. "Specification and Notification" #:id "specification-and-notification")
   (P "The preceding definitions describe how individual dependencies are registered and "
      "accessed. Accessing an absent dependency, however, is a runtime failure. A component "
      "should therefore activate only once all the dependencies it declares are present, "
      "rather than accessing them optimistically and failing when one is missing. This "
      "raises two questions: whether a component's declared dependencies are jointly "
      "satisfied, and how the system should respond when that status changes. The coeffect "
      "context " Σ " carries a natural observational structure that makes both questions "
      "tractable: for any coeffect specification " (&sube $d $K) ", define the "
      (Em "satisfaction predicate") ":"
      (MBL "(22)" (&:= (&models $sigma $d)
                       (∀ (&in $k $d) (&in $k (Dom $sigma))))))
   (P "This predicate is decidable (since " (Dom $sigma) " is finite). Since all mutations "
      "to " $sigma " pass through effect functions (whose inverses recover the previous "
      "domain), changes to satisfaction are detectable at each effect boundary. This is the "
      "algebraic basis of reactivity: the effect system guarantees that every coeffect "
      "change is observed.")
   ((Definition #:id "def-21")
    "A " (Em "coeffect specification") " is:"
    (MBL "(23)" (&:= $𝔇_Σ (app $Set $K)))
    "representing the set of dependencies a component declares from the environment.")
   (P "What makes this specification reactive is how it classifies state transitions. Any "
      "effect that transforms " $sigma " to " $sigma^ " can be classified by a specification "
      (&in $d $𝔇_Σ) " according to whether " $d "'s satisfaction status is altered:")
   ((Definition #:id "def-22")
    "Given a coeffect specification " (&sube $d $K) " and states "
    (&in (&cm $sigma $sigma^) Σ) ", define:"
    (MBL "(24)"
         (&:= (appl (_ $notify $d) $sigma $sigma^)
              (Cases (list (Mi "activating")
                           (If (&conj (&!models $sigma $d) (&models $sigma^ $d))))
                     (list (Mi "deactivating")
                           (If (&conj (&models $sigma $d) (&!models $sigma^ $d))))
                     (list (Mi "neutral") (Mtext "otherwise"))))))
   (P "An activating transition triggers the execution of the component's effects, tracked "
      "as " (Ref "revertible-effects") " prescribes, and a deactivating transition triggers "
      "recovery by applying the accumulator. The activation and deactivation so triggered "
      "receive their operational semantics in " (Ref "a-calculus-of-dynamic-composition") ".")
   (P "What " $set " and " $notify " deliver together is " (Em "local spatial composability")
      ", local in the same sense as before, the guarantee being read of one component's "
      "coeffects taken by themselves. We take that to be the following criterion: a "
      "component activates only at a state satisfying its specification, so it never reads "
      "a binding that is absent, and every change to the context is classified against that "
      "specification, so a loss of satisfaction is detected where it happens and drives a "
      "deactivation. Both halves are immediate from the definitions above, satisfaction "
      "being a precondition checked where the component would activate and "
      (_ $notify $d) " being defined at every transition; one direction of the coeffect "
      "ordering comes with the first half, a component activating only after the components "
      "that provide its declared keys. Two things the criterion leaves out, and both arrive "
      "once several components are in play: withdrawing a binding only after the "
      "deactivations it causes have finished, and keeping the bindings an activation reads "
      "unmoved while the activation runs. Both are conditions on other components rather "
      "than on the one acting, so they belong to the global form of the guarantee, which "
      (Ref "spatial-composability") " establishes.")
   (H4. "Isolation and Interception" #:id "isolation-and-interception")
   (P "The basic coeffect context " Σ " models a flat dependency table. In practice, however, "
      "the system may need to bind distinct values to the same logical dependency for "
      "different components. This section extends the coeffect context with two mechanisms: "
      (Em "coeffect isolation") " (the same key resolves differently in different contexts) "
      "and " (Em "coeffect interception") " (cross-cutting behavior on dependency access).")
   (P (B "Realization.") " The two mechanisms differ from " $get " and " $set
      " in what they act on. A provision writes the shared table every component reads, so "
      "it is an effect on that table and carries an inverse to withdraw it. Isolation and "
      "interception instead adjust how a key is " (Em "resolved") " for the components under "
      "one context, leaving the table itself as it stands. Typing an operation as an effect "
      "fixes its " (Em "denotation") ", a successor state paired with an inverse, but not its "
      (Em "realization") ", which determines how that inverse is carried out.")
   ((Definition #:id "def-23")
    "An effect function on a context admits two " (Em "realizations") ":"
    (Ul (Li (Em "In-place") " realization mutates the context and returns a nontrivial "
            "inverse; the successor aliases the input, and recovery runs the inverse to undo "
            "the mutation.")
        (Li (Em "Derived") " realization leaves the input intact and returns a fresh context "
            "deriving from it, with the identity as its inverse; recovery discards the "
            "derived context. A context derived from another is what the recursive structure "
            "of " (Ref "def-28") " carries.")))
   (P "In a purely functional setting the two coincide, and an imperative host may choose "
      "either per operation; " (Ref "coeffect-operations") " implements both. Isolation and interception are "
      "given derived realization outright: each produces a fresh context whose own table "
      "differs from the inherited one, so each is typed below as a map from context to "
      "context rather than as an effect function. Nothing in the shared table changes, so "
      "there is no effect to track and nothing for " (Ref "def-12") " to lift, and recovery "
      "discards the derived context along with the adjustment it carried. Assignment on a "
      "derived table overrides whatever the inherited table held at the key, which is why "
      "neither operation carries a precondition.")
   (P (B "Coeffect Isolation.") " By introducing " (Em "isolation realms")
      ", coeffect isolation allows the same dependency to bind to different values in "
      "different contexts. This has broad applications in multi-tenant systems, testing "
      "environments, and component sandboxes.")
   ((Definition #:id "def-24")
    "Define the coeffect context with isolation as:"
    (MBL "(25)" (&:= Σ^iso (&c* (@p-> $K $R) (@p-> (Typed $r $R) (V_ $r)))))
    "It can be represented as a pair " (tu0 $rho $sigma) ", where:"
    (Ul (Li (&: $rho (&p-> $K $R)) " is the isolation realm table, assigning a realm "
            "identifier to each isolated key; a key outside " (Dom $rho)
            " resolves to its own realm, so we write " (&= (app $rho $k) $k) " there ("
            (&supe $R $K) ");")
        (Li (&: $sigma (&p-> (Typed $r $R) (V_ $r))) " is the dependency table, a partial "
            "dependent function from realm identifiers to typed values.")))
   (P "The two-layer mapping structure decouples the logical layer from the storage layer, "
      "making dependency access context-aware. When accessing a key " $k ", the system first "
      "resolves " (app $rho $k) " to obtain a realm identifier " $r ", then accesses "
      (app $sigma $r) " for the actual value.")
   ((Definition #:id "def-25")
    "The " $get ", " $set ", and " $isolate " operations on " Σ^iso " are:"
    (MBL "(26)"
         (Tab "left center center center center center center"
              (list $get $: (Typed $k $K) $-> Σ^iso $p-> (V_ (app $rho $k)))
              (list $get $= $k $\|-> (tu0 $rho $sigma) $\|-> (app $sigma (app $rho $k)))
              (list $set $: (&c* (Typed $k $K) (V_ (app $rho $k))) $-> Σ^iso $p->
                    (&c* Σ^iso (@p-> Σ^iso Σ^iso)))
              (list $set $= (tu0 $k $v) $\|-> (tu0 $rho $sigma) $\|->
                    (tu0 (tu0 $rho (Upd $sigma (app $rho $k) $v))
                         (Lam (tu0 $rho^ $sigma^)
                              (tu0 $rho^ (&\\ $sigma^ (app $rho^ $k))))))
              (list $isolate $: (&c* $K $R) $-> Σ^iso $-> Σ^iso)
              (list $isolate $= (tu0 $k $r) $\|-> (tu0 $rho $sigma) $\|->
                    (tu0 (Upd $rho $k $r) $sigma))))
    "where " $get " and " $set " carry the preconditions of " (Ref "def-20")
    " transported along " $rho ", namely " (&in (app $rho $k) (Dom $sigma)) " and "
    (&!in (app $rho $k) (Dom $sigma)) ". The context that " (appl $isolate $k $r)
    " derives assigns the realm " $r " to " $k " and inherits the dependency table "
    "unchanged, so a key already isolated is reassigned rather than refused.")
   (P "The coeffect isolation mechanism essentially implements a runtime ad-hoc "
      "polymorphism system. Through isolation realm identifiers, the same dependency key can "
      "resolve to entirely different values in different contexts, and this polymorphism "
      "can be dynamically adjusted at runtime. Compared to traditional dependency injection, "
      "coeffect isolation provides finer-grained control, enabling customized isolation for "
      "specific components; " $set " remains an effect function ("
      (_^ $E:fraktur Σ^iso $ast) ") and thus inherits revertibility, whereas " $isolate
      " needs none, deriving a context instead of writing the shared table.")
   (P (B "Coeffect Interception.") " The second mechanism, " (Em "coeffect interception")
      ", attaches cross-cutting metadata to dependency access, adding behavior without "
      "modifying the dependency value. This metadata can be either context-carried or "
      "component-declared, so we extend both the coeffect context and the coeffect "
      "specification:")
   ((Definition #:id "def-26")
    "Define the coeffect context and specification with interception as:"
    (MBL "(27)"
         (Tab "left"
              (list (&:= Σ^inter (&c* (@-> (Typed $k $K) (M_ $k))
                                      (@p-> (Typed $k $K)
                                                  (@-> (M_ $k) (V_ $k))))))
              (list (&:= $𝔇^inter (&p-> (Typed $k $K) (M_ $k)))))))
   (P "The context " Σ^inter " is a pair " (tu0 $iota $sigma) ": " $iota " is the "
      (Em "context-carried") " metadata installed on the context itself, empty ("
      (_ $epsiv $k) ") by default; and " $sigma " maps each key " $k " to a "
      (Em "provider function") " from metadata " (M_ $k) " to value " (V_ $k)
      ". A specification " (&in $d $𝔇^inter) " carries the " (Em "component-declared")
      " metadata, assigning each key its metadata " (app $d $k) ", with " (Dom $d)
      " serving as the dependency set. Each key equips its metadata with a monoid "
      (tu0 (M_ $k) (⊕_ $k) (_ $epsiv $k)) ": the merge " (⊕_ $k)
      " is associative with identity " (_ $epsiv $k) " (the empty metadata).")
   ((Definition #:id "def-27")
    "The " $get ", " $set ", and " $intercept " operations on " Σ^inter " are:"
    (MBL "(28)"
         (Tab "left center center center center center center"
              (list $get $: (&c* (Typed $k $K) (M_ $k)) $-> Σ^inter $p-> (V_ $k))
              (list $get $= (tu0 $k $mu) $\|-> (tu0 $iota $sigma) $\|->
                    (app (app $sigma $k) (&⊕_ $k $mu (app $iota $k))))
              (list $set $: (&c* (Typed $k $K) (@-> (M_ $k) (V_ $k))) $-> Σ^inter
                    $p-> (&c* Σ^inter (@p-> Σ^inter Σ^inter)))
              (list $set $= (tu0 $k $psi) $\|-> (tu0 $iota $sigma) $\|->
                    (tu0 (tu0 $iota (Upd $sigma $k $psi))
                         (Lam (tu0 $iota^ $sigma^) (tu0 $iota^ (&\\ $sigma^ $k)))))
              (list $intercept $: (&c* (Typed $k $K) (M_ $k)) $-> Σ^inter $-> Σ^inter)
              (list $intercept $= (tu0 $k $nu) $\|-> (tu0 $iota $sigma) $\|->
                    (tu0 (Upd $iota $k (&⊕_ $k (app $iota $k) $nu)) $sigma))))
    "where " $get " and " $set " carry the preconditions of " (Ref "def-20")
    " on the provider table, namely " (&in $k (Dom $sigma)) " and "
    (&!in $k (Dom $sigma)) ". The context that " (appl $intercept $k $nu)
    " derives merges " $nu " onto the metadata inherited at " $k
    " and inherits the provider table unchanged.")
   (P "When a component with specification " $d " accesses key " $k
      ", the system evaluates " (app (app $sigma $k) (&⊕_ $k (app $d $k) (app $iota $k)))
      ": the component-declared metadata is merged with the context-carried metadata "
      $iota ", and the provider function is applied to the result. This merge follows each "
      "key's own semantics (e.g. scalar fields are overwritten, set-valued fields unioned) "
      "and is right-biased, so " (app $iota $k) " takes priority and can override the "
      "component's declaration, letting an enclosing context constrain how a component uses "
      "a coeffect without modifying that component (e.g. " (Ref "access-control-and-sandboxing") ").")
   (H3. "The Context Paradigm" #:id "the-context-paradigm")
   (P (Ref "revertible-effects") " and " (Ref "reactive-coeffects") " each act on a context, "
      "the first as the carrier of effects and the second as the carrier of coeffects. "
      (Ref "unified-context") " constructs a unified context carrying both, gives each of its "
      "keys a set of operations, and establishes the context paradigm by constraining the "
      "stages of an effect iterator (" (Ref "def-30") "). "
      (Ref "observational-equivalence") " then makes the operations the standard of "
      "comparison: two context states are observationally equivalent when no sequence of "
      "operations distinguishes them, and every equality of " (Ref "revertible-effects")
      " is re-read up to that equivalence.")
   (H4. "Unified Context" #:id "unified-context")
   (P "For a context " Γ ", the effect context " ∂Γ " (" (Ref "revertible-effects")
      ") provides a higher-level abstraction, carrying the previous-level context and that "
      "level's accumulator (" (Ref "def-2") "). Making this structure recursive and "
      "combining it with the coeffect context " Σ " yields the following type:")
   ((Definition #:id "def-28")
    "The context type " Γ_∞ " is defined as:"
    (MBL "(29)" (&:= Γ_∞ (: $mu Γ $. (&c* Γ (par0 Γ->Γ) Σ))))
    "where the three projections are:"
    (Ul (Li Γ ": the current context state (recursive);")
        (Li Γ->Γ ": the accumulator, which reverts this level's effects;")
        (Li Σ ": the coeffect context carrying dependency information.")))
   (P "Under this definition, " $effect " maps " (_ $E:fraktur Γ_∞) " to itself, unifying the "
      $part "-tower into a single self-similar type. The coeffect context " Σ
      " is structurally integrated: dependency operations (" $set ", " $get ") act on " Σ
      ", and the accumulator holds their inverses. Since the type family " $V:script
      " underlying " Σ " is unconstrained, any state the system needs to share across "
      "components can be encoded as a dependency with an appropriate value type&mdash;" Σ
      " subsumes all shared mutable states, not just inter-component dependencies. Every "
      "interaction between a component and its environment passes through this single "
      "entity.")
   (P "Passing through one entity is a discipline only where there is nothing else to pass "
      "through, so what a component may do with a bound value has to be fixed as well. A key "
      "therefore carries more than a value type:")
   ((Definition #:id "def-29")
    "A " (Em "coeffect") " at a key " $k " is a pair " (tu0 (V_ $k) (A_ $k)) ", where "
    (V_ $k) " is the value type of " (Ref "def-19") " and " (A_ $k) " is a set of "
    (Em "coeffect operations") ", the operations the value bound at " $k
    " provides to a component holding it. An operation " (&in $a (A_ $k))
    " carries an argument type " $X_a " and an outcome type " $B_a
    ", and acts on the value alone:"
    (MBL "(30)" (&: $a (&-> $X_a (&p-> (V_ $k) (&c* (V_ $k) (@p-> (V_ $k) (V_ $k)) $B_a)))))
    "its first two constituents forming an effect function on " (V_ $k) " witnessed as "
    (Ref "def-8") " requires, and its third an " (Em "outcome") ". The operations induce "
    "the equivalence " (_ $simeq $k) " on " (V_ $k) " up to which values at " $k
    " are compared (" (Ref "observational-equivalence") "). An operation acts on the "
    "coeffect context through its " (Em "lift")
    (MBL "(31)" (&:= (app (app (Lift $a) $x) $sigma)
                     (split1 $let (&= (tu0 $v $g $b) (app (app $a $x) (app $sigma $k))) $inkw
                             (tu0 (Upd $sigma $k $v)
                                  (Lam $sigma^ (Upd $sigma^ $k (app $g (app $sigma^ $k))))
                                  $b))))
    "defined when " (&in $k (Dom $sigma)) ", whose first two constituents are an effect "
    "function on " Σ ".")
   (P "Typing an operation of " $k " on " (V_ $k) " is what confines it to the binding at "
      $k ": the lift reads and writes that binding and leaves every other key as it stands, "
      "so no side condition is needed to say so. Where isolation is in force the binding it "
      "reaches is the one the realm resolves to (" (Ref "def-24") "), two keys sharing a "
      "realm sharing one binding. An operation whose behavior turns on another key reads "
      "that key's value into its argument " $X_a ", and the reactive discipline of "
      (Ref "specification-and-notification") " is what holds the binding in place for as "
      "long as the component that read it runs (" (Ref "thm-70") "), the value moving only by "
      "operations of that key. The pair is not yet the whole of a coeffect: once the "
      "independence of two operations has been defined, " (Ref "coeffect-commutativity")
      " completes the pair with a third constituent, a witness certifying that the "
      "operations of " (A_ $k) " are pairwise independent.")
   (P "What a component performs is a sequence of stages in which each may depend on what "
      "the ones before it yielded: an operation on a value some key binds, or the provision "
      "of a binding of its own. Iterators of that shape, one stage per iteration, are the "
      "form the discipline takes at an effect function.")
   ((Definition #:id "def-30")
    "For key sets " (&sube $P $S $K) ", the " (Em "context-mediated") " iterators "
    (appl $𝔍^A_Σ $S $P) " form the least set of iterators on " Σ " that contains the unit "
    (&\|-> $sigma (tu0 $sigma (_ $id Σ) $Nothing)) " and, whenever each named continuation "
    "is " $Nothing " or " $Just " of a member, contains"
    (MBL "(32)"
         (Tab #:attr* '((columnspacing "2em")) "left left"
              (list (&\|-> $sigma (split1 $let (&= (tu0 $delta $s $b)
                                                   (app (app (Lift $a) $x) $sigma))
                                          $inkw (tu0 $delta $s $c_b)))
                    (For (&cm (&in $k $S) (&in $a (A_ $k)) (&: $x $X_a)
                              (_ (par0 $c_b) (&in $b $B_a)))))
              (list (&\|-> $sigma (split1 $let (&= (tu0 $delta $s)
                                                   (app (appl $set $k $v) $sigma))
                                          $inkw (tu0 $delta $s $c)))
                    (For (&cm (&in $k $P) (&: $v (V_ $k)) $c))))))
   (P "An " (Em "operation stage") " performs one coeffect operation and chooses what "
      "follows it by the outcome, so an argument may depend on the outcomes already "
      "obtained. A " (Em "provision stage") " installs one binding, at a key no operation "
      "can create, an operation presupposing the binding it acts on, and yields the "
      "restriction " $set " pairs with the extension (" (Ref "def-20") "). The stages "
      (Em "occurring in") " a member are its own and those of every iterator its "
      "continuations reach.")
   (P "Membership in this class is the formal content of mediating every interaction "
      "through the context. What falls outside it is a map reading anything else, whether a "
      "key it performs no stage at or a location no key binds; an allocator drawing handles "
      "from a counter the context does not carry is the second case, and becomes "
      "context-mediated once the counter is bound at a key of its own.")
   (P (B "Hierarchical composition.") " The recursive structure of " Γ_∞ " supports "
      "hierarchical control: a parent context aggregates multiple child-level effects, "
      "forming a tree-shaped control structure that maintains modularity while enabling "
      "unified cross-level management. The " $effect " transformation realizes a literal "
      (Q "plug-in") " metaphor:"
      (Ul (Li "Loading a component corresponds to executing its effects (plugging in);")
          (Li "Unloading a component corresponds to reverting its effects (unplugging, "
              "without affecting other running components);")
          (Li "Components at different levels of the hierarchy are independently loadable "
              "and unloadable; a parent context aggregates and manages the effects of all "
              "its children, enabling arbitrarily nested composition.")))
   (H4. "Observational Equivalence" #:id "observational-equivalence")
   (P "The recovery guarantee of " (Ref "revertible-effects") " asserts an equality of states ("
      (Ref "thm-7") "), which is an idealization, because the physical state cannot be "
      "recovered as it stood. For example, " (Code "free") " releases a block to the "
      "allocator without restoring the layout the heap had before " (Code "malloc")
      "; and a generative name is not restored by the inverse that discards it, since the "
      "next creation draws a fresh one " (Cites "40") ". The equalities of "
      (Ref "revertible-effects-and-reactive-coeffects") " are therefore to be read up to an "
      "equivalence " $simeq ", and we take " $simeq " to be an "
      (Em "observational equivalence") ": two states are related when no observer can "
      "distinguish them. Comparing behavior rather than representation is the established "
      "route to program equivalence " (Cites "41") ", and the relation such a comparison yields depends "
      "on what the observer is given to work with " (Cites "42") ". What an observer of a context is "
      "given is the coeffects it carries, and what an observer of a value is given is the "
      "operations of its key (" (Ref "def-29") "), so the relation at each key is generated "
      "from those operations, and the relation on a context is assembled from the relations "
      "at its keys. Both constructions are the business of this subsection, and quotienting "
      "by the result is what makes the independence of " (Ref "effect-independence")
      " attainable.")
   (P "An observer of a value runs the operations of its key and reads their outcomes.")
   ((Definition #:id "def-31")
    "Let " $V " carry a set " $A:script " of operations in the sense of " (Ref "def-29")
    ". A " (Em "test") " over " $A:script " is a finite word whose letters are forward maps "
    "and yielded inverses of the effect functions " (app $a $x) ", over every "
    (&in $a $A:script) " and every argument " (&: $x $X_a) ", each letter applied to the "
    "value the letters before it left; its " (Em "outcomes") " are those the letters that "
    "are forward maps yield along the way, and it is undefined where a precondition fails. "
    "Values " (&: (&cm $v $v^) $V) " are " (Em "indistinguishable") ", written "
    (Approx $A:script $v $v^) ", when every test over " $A:script " is defined at both or "
    "at neither and yields the same outcomes at both. The equivalence at a key is "
    "indistinguishability under its own operations:"
    (MBL "(33)" (&:= (_ $simeq $k) (_ $approx (A_ $k)))))
   (P "An operation " (Em "respects") " an equivalence when, at related values, it is "
      "defined at both or at neither and, where defined, yields related successors, inverses "
      "carrying related values to related values, and equal outcomes.")
   ((Lemma #:id "lem-32")
    "Each " (_ $simeq $k) " is an equivalence that every operation of " (A_ $k)
    " respects, and it is the coarsest such relation. That is,"
    (Ol (Li (_ $approx $A:script) " is an equivalence, and every operation of " $A:script
            " respects it;")
        (Li "every equivalence that every operation of " $A:script " respects is contained "
            "in " (_ $approx $A:script) ".")))
   ((proof)
    (Ol (Li "Agreement of tests, in definedness and in outcomes, is reflexive, symmetric, "
            "and transitive. Let " (Approx $A:script $v $v^) " and let " (&in $a $A:script)
            " be applied to an argument. Prefixing a test by one letter is again a test, so "
            "the values the forward map reaches are indistinguishable, as are the values any "
            "one yielded inverse reaches from indistinguishable arguments; the one-letter "
            "test gives definedness at both or neither and equality of the outcome.")
        (Li "Let " $R " be such an equivalence and " (&R $v $v^) ". Each letter of a test "
            "is a forward map or a yielded inverse of an operation, and respect carries " $R
            " along either, keeping the values reached related and the outcomes equal at "
            "every letter. Hence every test agrees at " $v " and " $v^ ".")))
   (P "Clause (2) doubles as the proof principle for " (_ $simeq $k) ": to relate two "
      "values, exhibit an equivalence the operations respect that contains the pair.")
   ((Definition #:id "def-33")
    "Two coeffect contexts are related at a set " (&sube $S $K) " of keys when they bind "
    "the same keys of " $S " to related values, and two states of a context when their "
    "coeffect projections are:"
    (MBL "(34)"
         (Tab "left center left"
              (list (Sim $S $sigma $sigma^) $:=
                    (&conj (&= (&cap (Dom $sigma) $S) (&cap (Dom $sigma^) $S))
                           (∀ (&in $k (&cap (Dom $sigma) $S))
                              (Sim $k (app $sigma $k) (app $sigma^ $k)))))
              (list (Sim $S $gamma $gamma^) $:=
                    (Sim $S (_ $sigma $gamma) (_ $sigma $gamma^)))))
    "writing " (_ $sigma $gamma) " for the coeffect projection of " $gamma " ("
    (Ref "def-28") "). Each " (_ $simeq $k) " is an equivalence on " (V_ $k) " by "
    (Ref "lem-32") ", so " (_ $simeq $S) " is an equivalence on coeffect contexts and on "
    "states, each of the three properties holding key by key. The subscript is dropped "
    "where " (&= $S $K) ", so that " $simeq " is the finest of these relations and "
    (_ $simeq $S) " forgets the keys outside " $S " as well.")
   (P "The part of a state that no key binds is thereby forgotten, and forgetting it is what "
      "lets " (Ref "thm-7") " be read up to " $simeq " at all: the heap layout and the "
      "generative name of the examples above lie outside the relation unless some key binds "
      "them. A restriction forgets more, comparing only what the keys of " $S " bind, and "
      (Ref "a-calculus-of-dynamic-composition") " reads each claim about one component at the restriction that component's "
      "own declarations name (" (Ref "def-48") "). What " (Ref "specification-and-notification")
      " needs of " $simeq " follows rather than being assumed. Related states have the same "
      "domain, so they agree on the satisfaction predicate " (&models $sigma $d)
      " and on the classification " (_ $notify $d) " of " (Ref "def-22")
      ", and reactivity is a property of " (&/ Σ $simeq) ".")
   (P "Substituting " $simeq " for " $= " throughout is not by itself enough, because an "
      "effect function returns an inverse as well as a state, and two states that " $simeq
      " identifies have to yield inverses " $simeq " identifies as well.")
   ((Definition #:id "def-34")
    "The relation of " (Ref "def-33") " on states and each " (_ $simeq $k)
    " on the values of its key are the base cases, and on any other base type "
    (_ $simeq $S) " is equality. The relation extends along the type formers:"
    (MBL "(35)"
         (Tab "left center center left"
              (list (For (&: (&cm $f $g) (&-> $X $Y)) ",") (Sim $S $f $g) $:=
                    (&-> (Typed $gamma $X) (Typed $gamma^ $X)
                         (@-> (Sim $S $gamma $gamma^)
                                    (Sim $S (app $f $gamma) (app $g $gamma^)))))
              (list (For (&: (&cm $a $b) (&c* $X_1 $..c $X_n)) ",") (Sim $S $a $b) $:=
                    (&conj (par0 (Sim $S $a_1 $b_1)) $..c (par0 (Sim $S $a_n $b_n))))
              (list (For (&: (&cm $x $y) (Maybe $X)) ",") (Sim $S $x $y) $:=
                    (Cases (list (Sim $S $z $z^)
                                 (If (&= $x (Just $z)) (Mtext "&nbsp;and&nbsp;")
                                     (&= $y (Just $z^))))
                           (list $top (If (&= $x $y $Nothing)))
                           (list $bottom (Mtext "otherwise")))))))
   (P "On a recursive type the clauses are read coinductively, " (_ $simeq $S)
      " being the greatest relation satisfying its unfolding, as on " $𝔍_Γ
      ". A map or an iterator " (Em "respects") " " (_ $simeq $S)
      " when it is related to itself, written " (Sim $S $f $f) ".")
   ((Lemma #:id "lem-35")
    "On maps and on iterators " (_ $simeq $S) " is a partial equivalence: it is symmetric "
    "and transitive, so two related members each respect it.")
   ((proof)
    "On the base types " (_ $simeq $S) " is an equivalence, by " (Ref "def-33") " and "
    (Ref "lem-32") ". For functions, symmetry is symmetry of the base relations applied at "
    "input and output, and transitivity reads the middle map at " (Sim $S $gamma^ $gamma^)
    ": from " (Sim $S $f $g) ", " (Sim $S $g $h) ", and " (Sim $S $gamma $gamma^)
    " follow " (Sim $S (app $f $gamma) (app $g $gamma^)) " and "
    (Sim $S (app $g $gamma^) (app $h $gamma^)) ", whence "
    (Sim $S (app $f $gamma) (app $h $gamma^)) "; products inherit both componentwise and "
    $Maybe " by cases. For iterators, the inverse " (^ $R $-1) " and the composite "
    (&compose $R $R) " of the greatest relation " $R " satisfy the unfolding again, by the "
    "two arguments above read coinductively, so both are contained in " $R ". Then "
    (Sim $S $f $g) " gives " (Sim $S $f $f) " by symmetry and transitivity, which is "
    "respect.")
   (P "A map respecting " (_ $simeq $S) " is one that descends to " (Quotient Γ $S)
      ", and two maps related by " (_ $simeq $S) " are two that descend to the same map "
      "there, each respecting it by " (Ref "lem-35") ". Reflexivity is the one property the "
      "function former does not preserve: " (Sim $S $f $f) " demands related outputs at "
      "every pair of related inputs and not at the equal ones alone, so it holds of a map "
      "exactly where the map descends, which is why respect is a condition rather than a "
      "given. Respect at two key sets is two conditions of which neither implies the other, "
      "since " (&sube $simeq (_ $simeq $S)) " weakens the hypothesis and the conclusion "
      "together. A map that branches on a key outside " $S " is the case that separates "
      "them, respecting " $simeq " and failing to respect " (_ $simeq $S) ".")
   ((Definition #:id "def-36")
    "Define the effect function " (Em "witnessed up to") " " (_ $simeq $S) " as:"
    (MBL "(36)"
         (Tab "left"
              (list (&:= (E^ $S) (&c* (@: $e (&-> Γ (&c* Γ (par0 Γ->Γ))))
                                      (par0 (Sim $S $e $e)))))
              (list (Ind 1.5 $c*
                         (@-> (Typed $gamma Γ) (Typed $delta Γ) (Typed $g Γ->Γ)
                                    (@-> (&= (tu0 $delta $g) (app $e $gamma))
                                               (Sim $S (app $g $delta) $gamma))))))))
   (P "The clause " (Sim $S $e $e) " carries every constituent's respect, its instance at "
      (Sim $S $gamma $gamma) " relating each yielded inverse to itself. We write " $𝔈*_Γ
      " for " (E^ $K) ", and taking " $simeq " to be equality on " Γ " recovers "
      (Ref "def-8") ", every map being equal to itself. The key set is where a component's "
      "declarations enter: what " (Ref "a-calculus-of-dynamic-composition") " holds an effect function to is " (E^ $S)
      " at the keys that component names (" (Ref "def-48") ").")
   (P "The iterator of " (Ref "effect-iterators") " is witnessed the same way, its "
      "continuation compared by " (Ref "def-34") " and witnessed again by the recursion:")
   ((Definition #:id "def-37")
    "Define the effect iterator " (Em "witnessed up to") " " (_ $simeq $S) " as:"
    (MBL "(37)"
         (Tab "left"
              (list (&:= (I^ $S)
                         (: $mu $I:fraktur $.
                            (&c* (@: $e (&-> Γ (&c* Γ (par0 Γ->Γ) (Maybe $I:fraktur))))
                                 (par0 (Sim $S $e $e))))))
              (list (Ind 1.5 $c*
                         (@-> (Typed $gamma Γ) (Typed $delta Γ) (Typed $g Γ->Γ)
                                    (Typed $o (Maybe $I:fraktur))
                                    (@-> (&= (tu0 $delta $g $o) (app $e $gamma))
                                               (Sim $S (app $g $delta) $gamma))))))))
   (P "The embedding of " (Ref "effect-iterators") " carries " (E^ $S) " into " (I^ $S)
      ", and taking " $simeq " to be equality on " Γ " and " (&= $S $K)
      " recovers the witnessed " $𝔍*_Γ " of " (Ref "def-17") ".")
   ((Lemma #:id "lem-38")
    "With " $𝔈*_Γ " read as in " (Ref "def-36") ", every equality of states asserted in "
    (Ref "revertible-effects") " holds with " $= " replaced by " $simeq
    ", and the accumulator of every state reachable from " (tu0 $gamma_0 (Id Γ))
    " respects " $simeq ". The same holds of any equivalence substituted for " $simeq
    ", the proof using no property of the relation beyond transitivity and respect.")
   ((proof)
    "An accumulator is a composition of inverses, each respecting " $simeq ", the clause "
    (&simeq $e $e) " of " (Ref "def-36") " read at " (&simeq $gamma $gamma)
    ", and a composition of maps respecting " $simeq " respects " $simeq
    ", the base case being " (Id Γ) ". The proofs of " (Ref "revertible-effects")
    " then go through unchanged, respect being what carries a relation through an inverse: "
    "from " (&simeq (app $g_2 $delta_2) $delta_1) " and "
    (&simeq (app $g_1 $delta_1) $gamma) " respect gives "
    (&simeq (app (@compose $g_1 $g_2) $delta_2) $gamma) ", which is the step each "
    "composition of inverses takes, and the soundness invariant of " (Ref "thm-7")
    " reads " (&simeq (app $phi $gamma) $gamma_0) " by that step.")
   (P "The stage shape of " (Ref "def-30") " settles which readings of " $simeq
      " a member admits, and with them its membership in the witnessed iterators, which is "
      "what lets a claim about one component be read at the keys that component names.")
   ((Lemma #:id "lem-39")
    "Let " (&in $i (appl $𝔍^A_Σ $S^ $P)) " and let " (&sube $S $K) " contain every key at "
    "which a stage of " $i " occurs. Then " $i " lies in " (_^ $I:fraktur Σ $S) " ("
    (Ref "def-37") "); in particular " $i " and every inverse it yields respect "
    (_ $simeq $S) ", and the witnesses hold at equality.")
   ((proof)
    "By induction on the construction of " (Ref "def-30") ". The unit yields its argument, "
    (_ $id Σ) ", and " $Nothing " everywhere. At an operation stage performing "
    (&in $a (A_ $k)) ", let " (Sim $S $sigma $sigma^) "; then " (&in $k $S) ", so "
    (Sim $k (app $sigma $k) (app $sigma^ $k)) ". " $a " respects " (_ $simeq $k) " ("
    (Ref "lem-32") "), so it is defined at both or at neither and yields "
    (_ $simeq $k) "-related values, equal outcomes, and inverses carrying "
    (_ $simeq $k) "-related values to " (_ $simeq $k) "-related values, and its lift reads "
    "and writes " $k " alone; the states reached are therefore " (_ $simeq $S)
    "-related, the inverses are " (_ $simeq $S) "-related and respect " (_ $simeq $S)
    ", and the equal outcomes select one continuation, to which the induction hypothesis "
    "applies. At a provision stage at " (&sube (&in $k $P) $S) ", the precondition "
    (&!in $k (Dom $sigma)) " holds at both or at neither, the states reached bind " $k
    " to the one value the stage carries, and the restriction it yields respects "
    (_ $simeq $S) ", two related states binding " $k " alike. The witness of each stage "
    "holds at equality, the lift of an operation's inverse restoring the value "
    (Ref "def-29") " witnesses it to and the restriction reverting the extension ("
    (Ref "def-20") "), and equality gives " (_ $simeq $S) ".")
   (P "A stage reads the key it performs at and nothing else, so the hypothesis is met by "
      "taking " $S " to be the keys the member names.")
   (H3. "Attaining Independence" #:id "attaining-independence")
   (P "On the strength of " (Ref "the-context-paradigm") ", this section supplies the "
      "condition that extends the local guarantees to a system of interleaved components. "
      (Ref "effect-independence") " defines the condition, namely " (Em "independence")
      " of two effect functions: every transformation of one commutes with every "
      "transformation of the other, forward maps and yielded inverses alike. "
      (Ref "coeffect-commutativity") " then reduces independence of context-mediated effect "
      "functions to commutativity at single coeffects and refines the coeffect with a "
      "witness of that commutativity, parallel to the witness of an effect function.")
   (H4. "Effect Independence" #:id "effect-independence")
   (P "Reverting an effect at the state its own application produced is what "
      (Ref "thm-16") " covers; reverting one at any other state is what this subsection "
      "covers. Two situations call for the latter. An inverse may be run while later "
      "effects are still in place, which is what removing one component from a running "
      "system amounts to; and one sequence may interleave the effects of several "
      "components, each holding the inverses of its own, so that the inverses of one "
      "component are separated by the applications of another. In both an inverse meets a "
      "state that foreign effects have moved, and whether it still reverts what it was "
      "built to revert is a question of commutation: what has to commute is every "
      "transformation one effect can perform with every transformation the other can "
      "perform, forward map and yielded inverse alike. A single accumulator settles neither "
      "situation, " $phi " being a composite that runs every inverse it holds in one order "
      "and all at once.")
   (P "An iterator gives rise to several maps: the forward map of each iteration it can "
      "reach, and the inverse each yields at each context state. Commutation of two "
      "iterators relates the two collections rather than two single maps, and those "
      "collections are what the definitions below quantify over.")
   ((Definition #:id "def-40")
    "For an iterator " (&in $i $𝔍_Γ) ", let " (Reach $i) " be the least set of iterators "
    "containing " $i " and closed under continuation. The " (Em "transformation monoid")
    " " (𝔐 $i) " is the submonoid of " Γ->Γ " generated by the forward maps and the "
    "yielded inverses of every iterator in " (Reach $i) ", and the " (Em "generators")
    " of " (𝔐 $i) " are the elements of that generating set:"
    (MBL "(38)"
         (Tab "right center left"
              (list (Reach $i) $:=
                    (Cap
                     (Set-of $S (&conj (&in $i $S)
                                       (∀ (&cm (&in $i^ $S) (&in $gamma Γ))
                                          (&=> (&= (app $i^ $gamma)
                                                   (tu0 $- $- (Just (&Prime $i))))
                                               (&in (&Prime $i) $S)))))))
              (list (𝔐 $i) $:=
                    (ang0 (&cup (Set-of (&compose $pr_1 $i^) (&in $i^ (Reach $i)))
                                (Set-of (app $pr_2 (app $i^ $gamma))
                                        (&cm (&in $i^ (Reach $i)) (&in $gamma Γ)))))))))
   (P "Write " (app $len $i) " for the supremum of " (&abs $C) " over the chains "
      (&sube $C (Reach $i)) " that continuation orders. Through the embedding of "
      (Ref "effect-iterators") ", " (𝔐 $e) " at an effect function " $e " is generated by "
      "the forward map of " $e " together with every inverse " $e " yields; an effect "
      "induced by a pair " (&in (tu0 $f $g) $𝔗_Γ) " has " $f " and " $g " for its "
      "generators, the inverse it yields being " $g " at every state.")
   ((Lemma #:id "lem-41")
    "Commutation is settled on the generators, and " $diamond " enlarges no "
    "transformation monoid. That is,"
    (Ol (Li "if every generator of " (𝔐 $e_1) " commutes with every generator of "
            (𝔐 $e_2) ", then every element of " (𝔐 $e_1) " commutes with every element of "
            (𝔐 $e_2) ";")
        (Li (&sube (𝔐 (&diamond $e_1 $e_2)) (ang0 (&cup (𝔐 $e_1) (𝔐 $e_2)))) ".")))
   ((proof)
    (Ol (Li "The maps commuting with every generator of " (𝔐 $e_2) " form a submonoid of "
            Γ->Γ ", since " (Id Γ) " lies in it and " (&compose $f $f^) " does where " $f
            " and " $f^ " do. That submonoid contains the generators of " (𝔐 $e_1)
            " by hypothesis and hence contains " (𝔐 $e_1) ". Fixing " (&in $f (𝔐 $e_1))
            ", the maps commuting with " $f " likewise form a submonoid containing the "
            "generators of " (𝔐 $e_2) " and hence " (𝔐 $e_2) ".")
        (Li "By " (Ref "def-9") " the forward map of " (&diamond $e_1 $e_2) " is "
            (&compose (@compose $pr_1 $e_1) (@compose $pr_1 $e_2))
            " and the inverse it yields at any state is " (&compose $s $t) " for an " $s
            " yielded by " $e_2 " and a " $t " yielded by " $e_1 ". Every generator of "
            (𝔐 (&diamond $e_1 $e_2)) " is therefore a composite of generators of the two.")))
   ((Definition #:id "def-42")
    "Iterators " (&in (&cm $i $j) $𝔍_Γ) " are " (Em "independent") " when"
    (Ol (Li "every transformation of one commutes with every transformation of the other,"
            (MBL "(39)" (∀ (&cm (&in $f (𝔐 $i)) (&in $g (𝔐 $j)))
                           (&= (&compose $f $g) (&compose $g $f)))))
        (Li "neither one's transformations disturb what the other yields, inverse and "
            "continuation alike,"
            (MBL "(40)" (∀ (&cm (&in $i^ (Reach $i)) (&in $g (𝔐 $j)) (&in $gamma Γ))
                           (&= (app $pr_23 (app $i^ (app $g $gamma)))
                               (app $pr_23 (app $i^ $gamma)))))
            "and the same with " $i " and " $j " exchanged."))
    "A family " (_ (par0 (_ $i $l)) (&in $l $L)) " is " (Em "pairwise independent")
    " when " (_ $i $l) " and " (_ $i $l^) " are independent for every " (&!= $l $l^)
    ". A family may repeat an iterator, and holding one independent of itself is holding "
    (𝔐 $i) " commutative.")
   (P "Read at effect functions through the embedding of " (Ref "effect-iterators")
      ", clause (2) compares the inverse alone, the continuation being " $Nothing
      " at every state, and the result below is given at effect functions; " (Ref "a-calculus-of-dynamic-composition") " "
      "applies the definition at the iterators themselves. For effects induced by pairs "
      (tu0 $f_1 $g_1) " and " (tu0 $f_2 $g_2) ", clause (1) is by " (Ref "lem-41")
      "(1) the commutation of the four pairs " (&cm $f_1 $f_2) "; " (&cm $g_1 $g_2) "; "
      (&cm $f_1 $g_2) "; and " (&cm $g_1 $f_2) ", and clause (2) holds outright, an induced "
      "effect yielding one inverse at every state. Commutation under " $diamond
      " is a different property. What " (&= (&diamond $e_1 $e_2) (&diamond $e_2 $e_1))
      " equates is the composite forward map of the two orders with each other and the "
      "composite inverse of the two orders with each other, each inverse entering the "
      "composite at the state its own application produced; independence instead relates "
      "each transformation of one effect to each transformation of the other, a forward map "
      "paired with a foreign inverse included.")
   (P "Under independence an inverse may be run at a state later effects have moved, and it "
      "withdraws there its own contribution and nothing else, whatever order the inverses "
      "are applied in:")
   ((Theorem #:id "thm-43")
    "Let " (&in (&cm $e_1 $..c $e_n) $𝔈*_Γ) " be pairwise independent and applied in order "
    "from " $gamma_0 ", and let each " $g_i " be the inverse " $e_i " yields where it is "
    "applied. Applying the " $n " inverses at the state the sequence reaches, in the order "
    "of any permutation of " (cur0 (&cm $1 $..c $n)) ", reaches " $gamma_0 ".")
   ((proof)
    "Write " (&:= $f_i (&compose $pr_1 $e_i)) ", let "
    (&:= $delta_i (app $f_i (_ $delta (&- $i $1)))) " with " (&:= $delta_0 $gamma_0)
    ", so that " (&= $g_i (app $pr_2 (app $e_i (_ $delta (&- $i $1))))) ". Fix " $j
    " and write " (&:= (_prime $delta $i)
                       (app (@compose $f_i $..c (_ $f (&+ $j $1))) (_ $delta (&- $j $1))))
    " for the states of the sequence with " $e_j " omitted, so that "
    (&= (_prime $delta $j) (_ $delta (&- $j $1))) ". Two claims hold for every " $u
    " with " (&<= $j $u $n) "."
    (P "(1) " (&= $delta_u (app $f_j (_prime $delta $u))) " and "
       (&= (app $g_j $delta_u) (_prime $delta $u)) ". The first equation is an induction on "
       $u ": at " (&= $u $j) " it reads " (&= $delta_j (app $f_j (_ $delta (&- $j $1))))
       ", which is the definition of " $delta_j ", and for the inductive step, "
       (&= (_ $delta (&+ $u $1)) (app (_ $f (&+ $u $1)) $delta_u)
           (app (_ $f (&+ $u $1)) (app $f_j (_prime $delta $u)))
           (app $f_j (app (_ $f (&+ $u $1)) (_prime $delta $u)))
           (app $f_j (_prime $delta (&+ $u $1))))
       ", the middle equality being clause (1) of " (Ref "def-42") " for "
       (_ $e (&+ $u $1)) " and " $e_j ", which are distinct effects of the family since "
       (&> (&+ $u $1) $j) ". For the second equation, clause (1) carries " $g_j
       " out through the forward maps applied after " $e_j ", leaving the witness of " $e_j
       " to be used at the one state it holds at:"
       (MB (&= (app $g_j $delta_u)
               (app (@compose $g_j $f_u $..c (_ $f (&+ $j $1))) $delta_j)
               (app (@compose $f_u $..c (_ $f (&+ $j $1)))
                    (app $g_j (app $f_j (_ $delta (&- $j $1)))))
               (_prime $delta $u)))
       "the last equality resting on "
       (&= (app $g_j (app $f_j (_ $delta (&- $j $1)))) (_ $delta (&- $j $1)))
       ", which is the witness " (Ref "def-8") " requires of " $e_j " at "
       (_ $delta (&- $j $1)) ".")
    (P "(2) Each " $e_i " with " (&> $i $j) " yields at " (_prime $delta (&- $i $1))
       " the same inverse " $g_i " it yields at " (_ $delta (&- $i $1)) ": by (1) the state "
       (_ $delta (&- $i $1)) " is " (app $f_j (_prime $delta (&- $i $1))) ", and "
       (&in $f_j (𝔐 $e_j)) ", so clause (2) of " (Ref "def-42") " for " $e_i " and " $e_j
       " gives " (&= (app $pr_2 (app $e_i (app $f_j (_prime $delta (&- $i $1)))))
                     (app $pr_2 (app $e_i (_prime $delta (&- $i $1))))) ".")
    "The theorem follows by downward induction on " $n ". Let the permutation begin with "
    $j ". By (1) applying " $g_j " at " $delta_n " reaches " (_prime $delta $n)
    ", the state the sequence with " $e_j " omitted reaches, and by (2) the inverses the "
    "remaining effects yielded there are the " $g_i " in hand. That sequence is pairwise "
    "independent, being a subfamily, so the induction hypothesis applies to it and to the "
    "rest of the permutation; the empty sequence reaches " $gamma_0 ".")
   (P (Ref "temporal-composability") " carries this conclusion to a trace of a whole system, where the steps "
      "of other fibers intervene between an effect and its revert.")
   (H4. "Coeffect Commutativity" #:id "coeffect-commutativity")
   (P "The commutation " (Ref "def-42") " requires is read up to " $simeq " by "
      (Ref "lem-38") ", a yielded continuation compared as " (Ref "def-34")
      " compares two iterators, and reading it that way is what makes it attainable at all: "
      "two operations may leave values that " (_ $simeq $k) " identifies and still count as "
      "commuting. Of two operations it requires one thing more than of the effect functions "
      "their lifts induce, an operation yielding an outcome as well.")
   ((Definition #:id "def-44")
    "Operations " $a " and " $a^ " are " (Em "independent") " when their lifts are "
    "independent as effect functions (" (Ref "def-42") ") at every pair of arguments, and "
    "neither one's transformations disturb the outcome the other yields:"
    (MBL "(41)" (∀ (&cm (&: $x $X_a) (&in $g (𝔐 (^ $a (: $prime Σ)))) (&in $sigma Σ))
                   (&= (app (_ $pr $3) (app (app (Lift $a) $x) (app $g $sigma)))
                       (app (_ $pr $3) (app (app (Lift $a) $x) $sigma)))))
    "and the same with " $a " and " $a^ " exchanged, writing " (𝔐 (Lift $a))
    " for the submonoid generated by the forward maps and yielded inverses of the lifts "
    (app (Lift $a) $x) " over every argument, as " (Ref "def-40") " generates " $M:fraktur
    ". A key " $k " is " (Em "commutative") " when any two operations of " (A_ $k)
    " are independent, an operation being held independent of itself as well.")
   (P "Across distinct keys the condition holds outright.")
   ((Theorem #:id "thm-45")
    "Operations at distinct keys are independent.")
   ((proof)
    "Let " $a " lie in " (A_ $k) " and " $a^ " in " (A_ $k^) " with " (&!= $k $k^)
    ". By " (Ref "def-29") " every generator of " (𝔐 (Lift $a)) " is of the form "
    (&\|-> $sigma (Upd $sigma $k (app $u (app $sigma $k)))) " for a map " $u " on "
    (V_ $k) ", being either the lift of a forward map or the lift of a yielded inverse, and "
    "likewise for " $a^ " at " $k^ ". Two such maps commute, each reading and writing one "
    "key alone and the two keys differing, and " (Ref "lem-41") "(1) extends the "
    "commutation from the generators to the two monoids. For the second condition, what "
    (Lift $a) " yields at " $sigma ", inverse and outcome alike, is determined by "
    (app $sigma $k) ", which every generator of " (𝔐 (^ $a (: $prime Σ)))
    " leaves as it stands.")
   (P "The condition therefore turns on the pairs at one key, and the proof of their "
      "independence is made a constituent of the coeffect itself, as the proof that an "
      "inverse reverts is a constituent of the effect function (" (Ref "def-8") "):")
   ((Definition #:id "def-46")
    "A coeffect at " $k " (" (Ref "def-29") ") is " (Em "witnessed") " when it carries, as "
    "a third constituent beside " (V_ $k) " and " (A_ $k) ", a proof that " $k
    " is commutative (" (Ref "def-44") ").")
   (P "The two witnesses are parallel: each certifies the condition its consumers would "
      "otherwise have to assume, the returned inverse reverting there and the operations "
      "commuting here, and each is supplied where the definition is written rather than "
      "checked where it is used. By " (Ref "thm-45") " the proof concerns the operations of "
      $k " alone, so the obligation falls on the component providing the key and on no "
      "component consuming it; the examples below are how it is discharged. From here on "
      "every coeffect is witnessed, and " (Ref "a-calculus-of-dynamic-composition") " reads every key of " $K " so.")
   (P "A key whose value is a table of entries is commutative when each registration takes "
      "an entry of its own, registration of a route or of an event listener being the "
      "representative case. The operation draws an identifier for the entry it adds and the "
      "inverse it yields removes that entry, so two registrations name two entries whatever "
      "they register: either order leaves a table that answers every test alike, and either "
      "registration can be withdrawn while the other stands. Replicated data types are "
      "designed to this condition and attach a unique tag to each addition for this very "
      "reason, a set whose additions and removals name a bare element having no such "
      "property " (Cites "43") ". A key whose value is an ordered chain is not commutative, since a "
      "middleware inserted before another sees a different request, and neither order can "
      "be withdrawn without disturbing the other.")
   (P "The allocator of the opening example divides by what its interface publishes. Where "
      "the handles it hands out are compared by no operation of the key, no test observes "
      "them, so " (_ $simeq $k) " relates two heaps up to a renaming of handles and "
      "allocation is commutative; a renaming is an equivalence the operations respect, "
      "contained in " (_ $simeq $k) " by " (Ref "lem-32") "(2), and it is how CompCert "
      "relates the memory states of a program and of its translation " (Cites "44") ". Where the "
      "addresses are outcomes compared by equality, the outcome of a further allocation "
      "separates the two orders of allocation, and the key is not commutative. POSIX draws "
      "the same line across its own allocators: " (Code "mmap") " may return any unused "
      "address and " (Code "creat") " may assign any unused inode, whereas " (Code "open")
      " is required to return the lowest available descriptor, and that requirement alone "
      "is what stops two descriptor allocations from commuting " (Cites "45") ".")
   (P (Ref "def-31") " turns each of these divisions into a design choice. "
      (_ $simeq $k) " is indistinguishability under the tests the operations of " $k
      " generate, so an interface publishing fewer outcomes admits fewer tests and coarsens "
      "the relation, and withholding an outcome its callers do not need can carry a key from "
      "one side of a division to the other. The scalable commutativity rule applies the same "
      "move across the POSIX interface, and reads commutativity as indistinguishability "
      "through an interface rather than equality of internal states " (Cites "45") ".")
   (P "Independence of two context-mediated iterators (" (Ref "def-30")
      ") turns on their keys alone:")
   ((Theorem #:id "thm-47")
    "Let " (&in $i_1 (appl $𝔍^A_Σ $S_1 $P_1)) " and " (&in $i_2 (appl $𝔍^A_Σ $S_2 $P_2))
    " with " (&= (&cap $P_1 $S_2) (&cap $P_2 $S_1) $empty) ", and let every key at which "
    "operations of both occur be commutative (" (Ref "def-44") "). Then " $i_1 " and " $i_2
    " are independent (" (Ref "def-42") ").")
   ((proof)
    "Every iterator " (Reach (_ $i $l)) " contains is the unit or a stage, whose forward map "
    "and yielded inverses are the constituents of the operation or the " $set " its head "
    "performs, so the generators of " (𝔐 (_ $i $l)) " are among those of the stages "
    "occurring in " (_ $i $l) ", together with " (_ $id Σ) "."
    (P "For clause (1) of " (Ref "def-42") " it is enough, by " (Ref "lem-41")
       "(1), that those generators commute pairwise. Each is " (Em "key-local")
       ": defined by the binding at one key alone, presence included, and writing that "
       "binding alone, being the lift of an operation's forward map or of an inverse it "
       "yields (" (Ref "def-29") "), the extension a provision stage takes, or the "
       "restriction it yields (" (Ref "def-20") "). Two key-local maps at distinct keys "
       "commute, each leaving what the other reads and writes as it stands. This settles "
       "every pair involving a provision-stage generator, whose key lies in one "
       (_ $P $l) " and hence outside the other member's every key by hypothesis, and every "
       "pair of operation generators at distinct keys, which is " (Ref "thm-45")
       "; a pair of operation generators at one key is covered by that key's "
       "commutativity.")
    "For clause (2), take " (&in $i^ (Reach $i_1)) ", " (&in $g (𝔐 $i_2)) ", and "
    (&in $sigma Σ) ". The unit yields " (tu0 (_ $id Σ) $Nothing) " everywhere. A provision "
    "stage at " (&in $k $P_1) " yields the restriction at " $k " and its one continuation "
    "whatever the state, and is defined at " $sigma " and " (app $g $sigma) " alike, its "
    "precondition reading the presence of " $k ", which every generator of " (𝔐 $i_2)
    " leaves as it stands. An operation stage at " (&in $k $S_1) " yields what "
    (app (Lift $a) $x) " yields at " (app $sigma $k) ", inverse and outcome; where no "
    "operation of " $i_2 " occurs at " $k " the generators of " (𝔐 $i_2) " leave "
    (app $sigma $k) " as it stands, and where one does the key is commutative by "
    "hypothesis, and independence of its operations, applied to one generator of " $g
    " at a time, yields the same inverse and the same outcome at " (app $g $sigma)
    ". Equal outcomes select one continuation, so the yields agree.")
   (P "With every coeffect witnessed, the commutativity hypothesis of " (Ref "thm-47")
      " is supplied at every key (" (Ref "def-46") "), and only the disjointness "
      (&= (&cap $P_1 $S_2) (&cap $P_2 $S_1) $empty) " remains to be checked of a pair; "
      (Ref "a-calculus-of-dynamic-composition") " reads that disjointness off the two components' declarations.")
   (P "A component's effect function is the lift of a context-mediated iterator along the "
      "coeffect projection (" (Ref "def-56") "), and independence transfers to that lift, whose "
      "transformations move the projection alone. The assumption "
      (Ref "effect-independence") " leaves open is met that way, the witness of each "
      "coeffect supplying the commutativity " (Ref "thm-47") " consumes, and with it the "
      "temporal composability of a whole system of components.")
   (P "What the decomposition divides is a computation's commuting part from its "
      "order-sensitive part. The commuting part is carried by the effects: a component "
      "performs them in whatever order its task calls for, and " (Ref "thm-43")
      " reverts them in whatever order the system finds convenient, no two components "
      "constraining each other. The order-sensitive part is carried by the coeffects, since "
      "a key whose operations do not commute is one whose order has to be imposed from "
      "outside the effects, and two places are available for imposing it. Within one "
      "component the accumulator imposes it, reverting in LIFO order whatever the effects ("
      (Ref "thm-16") "). Across components a declared coeffect imposes it, one component "
      "providing what another declares and the provision preceding the declaration's "
      "satisfaction (" (Ref "specification-and-notification") "). Composability is thereby "
      "had at the grain of components rather than of single effects, which is the scale "
      (Ref "a-calculus-of-dynamic-composition") " works at.")
   (P "One limit of the theorem is worth naming, and it is the hypothesis this section "
      "opened on: binding every shared location at a key is the paradigm's discipline and "
      "not a property of the construction, so a location the system cannot reify as a "
      "coeffect lies outside the boundary of " (Ref "system-boundary") " and outside the theorem with it.")
   (H2. "A Calculus of Dynamic Composition" #:id "a-calculus-of-dynamic-composition")
   (P "This section gives the theory of " (Ref "revertible-effects-and-reactive-coeffects")
      " an operational semantics. It decomposes a running system into " (Em "components")
      ", each a triple of a coeffect specification, a provision, and a witnessed effect "
      "function. The instantiations of components are " (Em "fibers") ", and the calculus "
      "supplies the rules that move them: orchestration rules, by which the orchestrator "
      "inserts and retires fibers, and lifecycle rules, by which the system activates and "
      "deactivates them unprompted. The metatheory then establishes temporal and spatial "
      "composability in their global form, the guarantees "
      (Ref "revertible-effects-and-reactive-coeffects") " reads of one component holding of "
      "every fiber of an arbitrary interleaving.")
   (H3. "Components and Fibers" #:id "components-and-fibers")
   (P "This section fixes the objects the rules act on: the " (Em "component") "; the "
      (Em "fiber") ", an instantiation of a component carrying a lifecycle state of its own; "
      "and the " (Em "registry") ", which holds the fibers a state carries and from which the "
      "coeffect context is read off.")
   (P (B "Components.") " A component is given as a triple, its coeffect side split into "
      "what it reads from the environment and what it provides to it.")
   ((Definition #:id "def-48")
    "A " (Em "component") " over a context " Γ " carrying both effects and coeffects ("
    (Ref "def-28") ") is defined as:"
    (MBL "(42)" (&:= $ℭ_Γ (&c* (Typed $d $𝔇_Γ) (Typed $p $𝔓_Γ) (I^ (&cup $d $p)))))
    "representing a triple " (tu0 $d $p $e) ", where:"
    (Ul (Li (&: $d $𝔇_Γ) " is the coeffect specification of " (Ref "def-21")
            ", declaring the dependencies required from the environment;")
        (Li (&: $p (&:= $𝔓_Γ (app $Set $K))) " is the " (Em "coeffect provision")
            ", declaring the coeffect keys the component may provide, and no key outside "
            $p " is one its effect function installs a binding at;")
        (Li (&: $e (I^ (&cup $d $p))) " is the witnessed effect function, an effect "
            "iterator (" (Ref "def-17") ") witnessed up to " (_ $simeq (&cup $d $p)) " ("
            (Ref "def-37") "), defining the effects contributed when the component is active "
            "together with the inverses that withdraw them; a plain effect function enters "
            "through the embedding of " (Ref "effect-iterators") "."))
    "Subscripts are taken on " Γ " throughout, the coeffect context being one of its "
    "projections (" (Ref "def-28") "), so the " $𝔇_Σ " of " (Ref "def-21")
    " is written " $𝔇_Γ " here.")
   (P (B "Fibers.") " One component may be instantiated many times over, and each "
      "instantiation is activated and deactivated over time, carrying a lifecycle state of "
      "its own. We name such an instantiation a " (Em "fiber") ". A fiber records the "
      "component that produced it, the fiber it was instantiated under, the coeffects it "
      "provides, and where in its lifecycle it stands.")
   ((Definition #:id "def-49")
    "Fix a set " $N:fraktur " of fiber names. A " (Em "fiber") " instantiating the "
    "component " (&in (tu0 $d $p $e) $ℭ_Γ) " is a tuple "
    (Fib $d $p $e $pi $sigma $tau $theta) ", where"
    (Ul (Li (&: $d $𝔇_Γ) ", " (&: $p $𝔓_Γ) ", and " (&: $e (I^ (&cup $d $p)))
            " are the coeffect specification, provision, and effect function of "
            (Ref "def-48") ";")
        (Li (&: $pi (&cup $N:fraktur (cur0 $root))) " is the " (Em "parent")
            ", the fiber this one was instantiated under, or the root marker " $root ";")
        (Li (&: $sigma Σ) " is the fiber's own coeffect table (" (Ref "def-19")
            "), empty until it activates and written by its effects as they run;")
        (Li (&: $tau (cur0 (&cm $bottom $top))) " is the " (Em "retirement") " flag, "
            $bottom " in a fresh fiber and " $top " once the orchestrator has retired the "
            "fiber;")
        (Li (&: $theta $Θ_Γ) " is the " (Em "lifecycle state") ":"
            (MBL "(43)" (&:= $Θ_Γ (&\| $Inactive (Reloading $i $g $omega)
                                       (Active $g $omega) (Unloading $g $omega))))
            "where " (&: $i (I^ (&cup $d $p))) " is the remaining effect iterator, "
            (&: $g Γ->Γ) " the accumulator built so far, and " (&: $omega (&-> $d $N:fraktur))
            " the " (Em "committed view") "."))
    "A fiber is " (Em "installed") " when its lifecycle state carries an accumulator and a "
    "committed view:"
    (MBL "(44)" (&:= (Named $installed $n $gamma) (&!= $theta_n $Inactive)))
    "and an installed fiber " (Em "resolves " $k " to " $m) " when "
    (&= (app $omega_n $k) $m) ".")
   (P "A " (Em "transition") " is what moves a fiber from one lifecycle state to another, and "
      "between transitions the fiber rests at one of the two " (Em "settled") " states, "
      $Inactive " or " $Active ", contributing nothing at the first and its effects at the "
      "second. A transition runs in one of two directions: an " (Em "activation")
      " executes " $e ", accumulating side effects on the context, and a "
      (Em "deactivation") " applies the accumulator to recover the context. A transition in "
      "a real runtime is spread over an interval rather than taken in one step, so each "
      "direction has a state of its own that the fiber occupies while the transition runs, "
      $Reloading " for an activation and " $Unloading " for a deactivation. The committed "
      "view " $omega " sends each key the fiber declares to the name of the fiber that "
      "provided it when the transition committed. " (Ref "the-calculus") " draws the four "
      "states as a state machine (Figure 1) and supplies the rules on its edges.")
   (P (B "Registry.") " A state holds its fibers under their names, and both the identity "
      "of a fiber and the coeffect context of " (Ref "reactive-coeffects")
      " are read off that arrangement.")
   ((Definition #:id "def-50")
    "Write " $𝔉_Γ " for the set of fibers over " Γ ". A state " (&in $gamma Γ)
    " carries a " (Em "registry")
    (MBL "(45)" (&: $F_γ (&p-> $N:fraktur $𝔉_Γ)))
    "a finite partial function whose parent pointers form a tree rooted at " $root
    ", together with whatever else in " Γ " no fiber's " $sigma " names. We write "
    (app $gamma $n) " for " (app $F_γ $n) ", and abbreviate a field of " (app $gamma $n)
    " by subscripting it with " $n " where the state is clear, so that "
    (&cm $d_n $p_n $e_n (_n $pi) $sigma_n $tau_n $theta_n) " are the fields of "
    (Ref "def-49") " and " (&cm $g_n $omega_n) " the accumulator and committed view that "
    $theta_n " carries; " (&cm (Upd $gamma $theta_n $theta^) (Upd $gamma $n (ang0 $..c)))
    ", and " (&\\ $gamma $n) " are the states differing from " $gamma " in one field, one "
    "fiber, and the presence of one fiber respectively.")
   (P "A fiber's name is what gives it an identity that survives its own mutation: every "
      "rule below rewrites the lifecycle state of one fiber and leaves the others alone, so "
      "the rule has to say which one, and two fields refer to fibers rather than describe "
      "them, the parent " $pi " and the committed view " $omega ". Names are atoms: no rule "
      "computes one, inspects its structure, or relates two of them by anything but "
      "equality, and introducing a fiber simply draws one not already in use. This is the "
      "discipline of dynamically created local names " (Cites "40") ", used here for fiber identity.")
   (P "Each fiber owning a table means the coeffect context is derived rather than stored: "
      "it is what the active fibers jointly provide."
      (MBL "(46)" (&:= (_ $sigma $gamma)
                       (Cup (Set-of $sigma_m (&cm (&in $m (Dom $F_γ))
                                                     (&= (_m $theta) (Active $- $-))))))))
   (P "The union is well defined because a fiber's own table holds only the keys of its "
      "provision, " (&sube (Dom $sigma_n) $p_n) " (" (Ref "def-48") "), and the provisions "
      "of distinct fibers are disjoint, O-Insert admitting no fiber whose provision meets an "
      "existing one (" (Ref "orchestration") "), so each " (&in $k (Dom (_ $sigma $gamma)))
      " lies in the table of exactly one " $Active " fiber, whose name we write "
      (&in (Named $provider $k $gamma) $N:fraktur) " and call the " (Em "provider") " of "
      $k ". Each key therefore has one possible provider, fixed by the provisions and not "
      "by the state. No rule writes a table directly: the bindings a fiber provides are the "
      "provision stages its own effect function performs, which land in " $sigma_n
      " and so are already part of the state " $e_n " returns, and they leave again with "
      "the accumulator, and the operations it performs at a declared key act on the value "
      "its provider's table holds (" (Ref "def-56") "). An effect function is built from "
      "such stages and from nothing else, so a location no key binds is one no fiber "
      "touches.")
   (P "The disjointness the union rests on is where this chapter parts company with "
      (Ref "isolation-and-interception") ", and it simplifies the formalization rather than "
      "the systems it models. The isolation of " (Ref "def-24") " lets one key resolve "
      "through a realm table, so that two fibers may provide the same key in different "
      "realms; a calculus carrying realms would relax disjointness to disjointness within a "
      "realm, resolving a declared key against the realm of the fiber declaring it ("
      (Ref "extensions") " supplies that reading). We read every key at one shared realm "
      "instead, and a system that wants several providers of one key keeps two routes: "
      "realms, and the broker of " (Ref "service-multiplexing") ", one fiber providing the key and dispatching "
      "among implementations registered with it. Within the calculus, the disjointness "
      "restricts how often a component may be instantiated: one with a non-empty provision "
      "has one fiber at a time, so the many instantiations below are of components providing "
      "nothing, which is the common case of a component that only consumes, or that "
      "instantiates others.")
   (P "With " (_ $sigma $gamma) " in hand, the satisfaction relation of "
      (Ref "specification-and-notification") " applies unchanged, " (&models $gamma $d)
      " abbreviating " (&models (_ $sigma $gamma) $d) ". A key lies in "
      (Dom (_ $sigma $gamma)) " exactly when some " $Active " fiber has installed it, its "
      "provision being the keys it may install rather than the ones it has, so "
      (&models $gamma $d) " already requires that every declared key have an " $Active
      " provider. Taking the union over " $Active " fibers alone is what lets a fiber cease "
      "to provide before it has withdrawn anything, which " (Ref "lifecycle")
      " turns into the ordering discipline, and it fixes how a transition in progress reads: "
      "a " $Reloading " or " $Unloading " fiber reads its coeffects through the " $omega
      " it holds and provides none of its own, so a key its transition has already written "
      "is not yet one a dependent may activate against.")
   (P "The two declarations of " (Ref "def-48") " are the two directions of one "
      (Em "interface") ", " $d " what a component reads from the environment and " $p
      " what it writes to it, and the superscript on the effect function's type holds the "
      "witness to that interface. A fiber holds its own bindings whether or not they are "
      "published, so the projection the witness is read at is a second reading of the same "
      "tables.")
   ((Definition #:id "def-51")
    "Write"
    (MBL "(47)" (&:= (_^ $sigma $gamma $S)
                     (Cup (Set-of (Restr $sigma_m $S) (&in $m (Dom $F_γ))))))
    "for the bindings the registry records at a set " (&sube $S $K) " of keys, over every "
    "fiber and not the " $Active " ones alone; disjointness of provisions makes it a "
    "function, and " (_ $sigma $gamma) " is the restriction of " (_^ $sigma $gamma $K)
    " to the " $Active " fibers. This is the coeffect projection " (Ref "def-33")
    " is read at throughout this section, so that " (Sim $S $gamma $delta) " is "
    (&simeq (_^ $sigma $gamma $S) (_^ $sigma $delta $S)) " and " (I^ $S) " ("
    (Ref "def-37") ") is the effect functions witnessed at those keys.")
   (P "The keys of both declarations are read off the tables rather than off "
      (_ $sigma $gamma) ", and the witness condition is why: a binding a transition has "
      "written stays in the fiber's table before the fiber is " $Active ", and that binding "
      "is what the inverse is held to remove, so the projection the witness is read at has "
      "to hold it wherever the fiber's lifecycle stands. The same reading keeps the relation "
      "where the control fields cannot move it: a write to a lifecycle state can move a "
      "table into or out of " (_ $sigma $gamma) " with every binding left as it stands, "
      "whereas " (_^ $sigma $gamma $S) " moves only where some binding does. What the "
      "witness is thereby held to restore is the two declarations and nothing else.")
   (H3. "The Calculus" #:id "the-calculus")
   (P "This section gives the calculus: nine rules generating two relations. An "
      (Em "orchestration") " rule, prefixed O- and written " (&=> $gamma $delta)
      ", is an action the orchestrator may perform; its premises say when the action is "
      "legal, not when it occurs. A " (Em "lifecycle") " rule, prefixed L- and written "
      (&--> $gamma $delta) ", is a step the system takes unprompted whenever its premises "
      "hold. A sequence of steps interleaves the two. Eight of the nine lie on the edges of "
      "Figure 1; O-Retire writes the retirement flag alone and applies at every lifecycle "
      "state, so it would be a self-loop at each of the four nodes, and the figure omits it.")
   lifecycle.svg
   (FigCaption "Figure 1 | The component lifecycle, with the empty node marking a fiber absent "
            "from the registry")
   (H4. "Orchestration" #:id "orchestration")
   (P "Insertion and retirement are the only external inputs: the orchestrator requests "
      "that a fiber exist or stop existing, and never sets its lifecycle state directly.")
   (Rules
    (Rule "O-Insert"
          (&!in $n (Dom $F_γ)) (&in $pi (&cup (Dom $F_γ) (cur0 $root))) (&in (tu0 $d $p $e) $ℭ_Γ)
          (∀ (&in $m (Dom $F_γ)) (&= (&cap $p $p_m) $empty))
          (&=> $gamma (Upd $gamma $n (Fib $d $p $e $pi $empty $bottom $Inactive))))
    (Rule "O-Retire"
          (&in $n (Dom $F_γ))
          (&=> $gamma (Upd $gamma $tau_n $top)))
    (Rule "O-Remove"
          (&= $tau_n $top) (&= $theta_n $Inactive) (&= $sigma_n $empty)
          (∀ $m (&!= (_m $pi) $n))
          (&=> $gamma (&\\ $gamma $n))))
   (P "O-Retire is unconditional on the fiber's state because retiring is a request, and "
      "the lifecycle rules are what carry it out. Retirement is separated from removal for "
      "the same reason: a retired fiber that is still " $Active " must first be deactivated, "
      "and removing it earlier would discard the accumulator and leak. The premise "
      (∀ $m (&!= (_m $pi) $n)) " keeps the tree well-formed by removing children "
      "before their parent, and " (&= $sigma_n $empty) " admits only an entry holding no "
      "bindings, so that a removal discards none: a deactivation leaves the entry so "
      "(" (Ref "cor-69") "), and it is what lets " (Ref "thm-68") " count a removal as no change to the "
      "tables. The last premise of O-Insert is where the single-source discipline is "
      "imposed: a key has one possible provider because the orchestrator may not admit a "
      "second component declaring it.")
   (P (B "Instantiation.") " A component may instantiate another while installing its "
      "effects, which is what a plugin host does when a plugin loads plugins of its own. "
      "The rules so far leave the registry to the orchestration rules alone, so such an "
      "instantiation has nowhere to happen. One primitive gives it somewhere.")
   ((Definition #:id "def-52")
    "An iteration of " $e_n " may " (Em "instantiate") " a component "
    (&in (tu0 $d $p $e) $ℭ_Γ) ". In place of a state map it takes the O-Insert of that "
    "component with " (&= $pi $n) ", and it yields as its inverse the O-Retire of the "
    "fiber so instantiated. The rule draws the name, subject to the freshness premise of "
    "O-Insert, and hands it to the effect function.")
   (P "The inverse retires rather than removes, and the reason is that an inverse has to "
      "apply wherever it is reached. O-Remove carries premises, so an inverse built from it "
      "can fail to: a parent whose child is still " $Active " could not run its accumulator, "
      "and no rule would move the child, since " (Ref "def-53") " does not read the fiber "
      "tree. O-Retire has " (&in $n (Dom $F_γ)) " as its only premise. The entry it leaves "
      "behind at the state the instantiation was taken is retired, " $Inactive ", and holds "
      "an empty table, which is the vestigial entry of " (Ref "lem-62") ": it differs from the absence "
      "of the fiber in control fields alone, and no rule tells the two apart.")
   (P "Retiring a child sets " $tau " and so takes its target view to " $bottom
      ", after which the ordinary rules carry it back to " $Inactive ". The parent is not "
      "made to wait, O-Retire being unconditional, so L-Unload applies to the parent whether "
      "or not the child has left. A grandchild is reached one level at a time, the child's "
      "own accumulator retiring what the child instantiated. " (Ref "thm-73") " covers this cascade "
      "and the one the guard of " (Ref "lifecycle") " imposes along coeffects together.")
   (H4. "Lifecycle" #:id "lifecycle")
   (P "The six lifecycle rules divide by the direction they move a fiber in: an activation "
      "carries a fiber toward a target view it does not yet hold, and a deactivation carries "
      "one away from a committed view that is no longer its target.")
   (P (B "Target views.") " The rules compare each fiber against a " (Em "target")
      ", namely whether it ought to be running and against which resolution of its "
      "dependencies. The target is not a property of the fiber alone, since the keys a fiber "
      "declares are resolved against the whole state, so it is a predicate on that state.")
   ((Definition #:id "def-53")
    "The " (Em "target view") " of " $n " at " $gamma " maps each declared key to its "
    "provider, so it is a total map " (&-> $d_n $N:fraktur) ", and is " $bottom
    " when " $n " ought not to be running at all:"
    (MBL "(48)" (&:= (Named $target $n $gamma)
                     (Cases (list $bottom (If (&disj $tau_n (&neg (@models $gamma $d_n)))))
                            (list (&\|-> (@in $k $d_n) (Named $provider $k $gamma))
                                  (Mtext "otherwise"))))))
   (P "A state is " (Em "quiescent") " when every fiber has settled at its target view, no "
      "transition left in progress:"
      (MBL "(49)" (&:= (app $quiet $gamma)
                       (∀ (&in $n (Dom $F_γ))
                          (Cases (list (&= (Named $target $n $gamma) $bottom)
                                       (If (&= $theta_n $Inactive)))
                                 (list (&= (Named $target $n $gamma) $omega_n)
                                       (If (&= $theta_n (Active $- $omega_n))))
                                 (list $bottom (Mtext "otherwise")))))))
   (P "The target answers to two things and to nothing else: retirement, through " $tau_n
      ", and coeffect resolution, through " (&models $gamma $d_n) " and "
      (_ $provider $k) ", each declared key being read off " (_ $sigma $gamma)
      " at the one shared realm of " (Ref "components-and-fibers") ".")
   (P "The committed view of " (Ref "def-49") " has the same type as the target view, and "
      "the lifecycle is driven by comparing them: " $omega_n " is the resolution " $n
      " activated against, " (Named $target $n $gamma) " the one it should be running "
      "against, and every rule below fires on their agreeing or differing. This is the "
      "reactive discipline of " (Ref "reactive-coeffects") ": a transition is initiated "
      "whenever the target view changes, regardless of which of the two moved it. Recording "
      "a provider rather than a value is what makes the comparison usable, since a different "
      "fiber providing an equal value would otherwise compare equal. The value a component "
      "reads is reached through the view, since the provider's table holds that value, and "
      "the implementation holds the map in " (Code "fiber.committed") " and a hash of it in "
      (Code "fiber.target") " (" (Ref "component-lifecycle") ").")
   (P (B "Activation.") " An activation may execute multiple effects in sequence, and the "
      "deactivation must revert them. The effect iterator " $e_n " models such an activation "
      "(" (Ref "effect-iterators") "), each of its iterations yielding the modified context, "
      "an inverse, and a continuation, and a component's whole activation is one run of "
      $e_n ": L-Begin enters " $Reloading ", L-Iter takes one iteration, and L-Finish lands "
      "the last.")
   (Rules
    (Rule "L-Begin"
          (&= $theta_n $Inactive) (&!= (&= $omega (Named $target $n $gamma)) $bottom)
          (&--> $gamma (Upd $gamma $theta_n (Reloading $e_n (Id Γ) $omega))))
    (Rule "L-Iter"
          (&= $theta_n (Reloading $i $g $omega)) (&= (Named $target $n $gamma) $omega)
          (&= (app $i $gamma) (tu0 $delta $h (Just $i^)))
          (&--> $gamma (Upd $delta $theta_n (Reloading $i^ (&compose $g $h) $omega))))
    (Rule "L-Finish"
          (&= $theta_n (Reloading $i $g $omega)) (&= (Named $target $n $gamma) $omega)
          (&= (app $i $gamma) (tu0 $delta $h $Nothing))
          (&--> $gamma (Upd $delta $theta_n (Active (&compose $g $h) $omega)))))
   (P "Each iteration composes the newly yielded inverse onto the accumulator as "
      (&compose $g $h) ", following " (Ref "def-18") ", so that the accumulator applies the "
      "inverses in last-in-first-out order.")
   (P (B "Deactivation.") " A deactivation enters from either stage of the lifecycle: "
      "L-Divert takes out a fiber whose transition is still in progress, and L-Leave one "
      "that is " $Active ". It cannot be taken in one step. A component being torn down "
      "because its provider is going away is running its own teardown code, which may need "
      "the very coeffect that is being withdrawn; closing a connection pool typically means "
      "handing the connections back to whatever provided them. The consumer must therefore "
      "still be able to read the key throughout its own deactivation, and the provider's "
      "withdrawal must take effect only afterwards, which gives content to the ordering "
      (Ref "reactive-coeffects") " requires of dependencies and dependents. A deactivation "
      "taken in one step would remove the provisions and run the inverse together, with no "
      "interval between them for a consumer's teardown to occupy. The rules below therefore "
      "separate the decision from the act, and the act is guarded by the following "
      "condition.")
   ((Definition #:id "def-54")
    "The fiber " $n " is " (Em "relied upon") " at " $gamma " when some other installed "
    "fiber resolves a key to it:"
    (MBL "(50)" (&:= (Named $relied $n $gamma)
                     (∃ (&cm (&in $m (Dom $F_γ)) (&in $k $d_m))
                        (&conj (&!= $m $n) (Named $installed $m $gamma)
                               (&= (app (_m $omega) $k) $n))))))
   (Rules
    (Rule "L-Divert"
          (&= $theta_n (Reloading $i $g $omega)) (&!= (Named $target $n $gamma) $omega)
          (&disj (&= (tu0 $delta $h) (tu0 $gamma (Id Γ)))
                 (&= (app $i $gamma) (tu0 $delta $h $-)))
          (&--> $gamma (Upd $delta $theta_n (Unloading (&compose $g $h) $omega))))
    (Rule "L-Leave"
          (&= $theta_n (Active $g $omega)) (&!= (Named $target $n $gamma) $omega)
          (&--> $gamma (Upd $gamma $theta_n (Unloading $g $omega))))
    (Rule "L-Unload"
          (&= $theta_n (Unloading $g $omega)) (&neg (Named $relied $n $gamma))
          (&= (app $g $gamma) $delta)
          (&--> $gamma (Upd $delta $theta_n $Inactive))))
   (P "L-Divert may fall between any two consecutive iterations of a transition, routing the "
      "fiber into " $Unloading " with the inverses accumulated so far rather than applying "
      "them on the spot. Routing through " $Active " instead would let the fiber provide its "
      "coeffects for the length of one step and oblige its dependents to activate against a "
      "component that is already leaving. The first of L-Divert's two alternatives "
      (Em "aborts") " the iteration the fiber is holding, which only an iteration boundary "
      "makes possible, so the granularity at which a divert may fall is that of the "
      "iterator; the second lets that iteration land, serving the host " (Ref "extensions")
      " admits, in which an iteration in flight cannot be declined.")
   (P "L-Leave records the decision to deactivate without acting on it, which stops the "
      "fiber providing its coeffects while leaving its own committed view and everyone "
      "else's intact. L-Unload applies the accumulator, discards the committed view, and "
      "leaves the fiber " $Inactive "; it is the only rule in the calculus that applies an "
      "accumulator, an L-Divert routing here rather than applying one of its own.")
   (P "The two requirements are then carried by different parts of the form: the consumer's "
      "reading by the committed view, which L-Unload discards as its last act, and the "
      "deferral of the withdrawal by the premise " (&neg (Named $relied $n $gamma))
      ", which we call the " (Em "guard") " and which holds a provider's withdrawal back "
      "until every consumer that resolves a key to " $n " has gone. For a fiber L-Divert "
      "takes out of its first transition the guard is vacuous, a fiber that has never been "
      $Active " providing nothing and appearing in no committed view. " (Ref "thm-70") " establishes "
      "both requirements.")
   (P "The guard is imposed per binding rather than per fiber: " (Named $relied $n $gamma)
      " tests whether some committed view names " $n ", so a fiber that declares none of "
      $n "'s keys is no obstacle, and neither is one that resolved a key of " $n "'s in "
      "another realm (" (Ref "isolation-and-interception") "). Under the single-source "
      "discipline of O-Insert the per-binding reading coincides with the coarser test "
      (∃ (&cm (&!= $m $n) (&in $k $d_m))
         (&conj (Named $installed $m $gamma) (&in $k $p_n)))
      ", a key having one possible provider there.")
   (P "A guard of this kind ordinarily deadlocks. What keeps it from doing so is "
      $Unloading " together with " (_ $sigma $gamma) " being the union over " $Active
      " fibers alone: once L-Leave or L-Divert has marked " $n ", its table leaves "
      (_ $sigma $gamma) ", so no target view can name " $n " any longer, and every consumer "
      "that committed to " $n " is itself on its way out. " (Ref "thm-73") " turns that into the "
      "claim that the guard always releases.")
   (P "The guard orders deactivations along coeffects and not along the fiber tree: a "
      "parent may run its inverse while a child of it is still " $Unloading ", since "
      $relied " speaks only of committed views. Parent and child are accordingly ordered "
      "more weakly than " (Ref "thm-70") " orders a provider and its consumer, and a parent and a "
      "child whose effects meet at a shared key are governed by the pairwise independence "
      "of " (Ref "lem-66") " instead.")
   (P "The rules are nondeterministic: several fibers may hold a committed view differing "
      "from their target view, and the relation commits to no order among them. They are "
      "also " (Em "reactive only") ", in that no rule mentions a scheduler; the steps are any "
      "sequence of rule applications, so a theorem proved over all such sequences holds for "
      "every scheduling policy a runtime might adopt.")
   (H4. "Confinement" #:id "confinement")
   (P "With instantiation the one exception in hand, the discipline an effect function is "
      "held to can be given. It bounds what an application of an iteration writes, so that "
      "the rule applying it accounts for every other change, and what it reads, so that a "
      "fiber sees the coeffects it declared and no more of the registry. Bounding the writes "
      "is what lets " (Ref "metatheory") " read Table 1 as a complete inventory of them.")
   ((Definition #:id "def-55")
    "A map " (&: $f Γ->Γ) " is " (Em "confined to " $n) " when for every " (&in $gamma Γ)
    " with " (&in $n (Dom $F_γ)) ", writing " (&= $delta (app $f $gamma)) ","
    (Ol (Li "(" (Em "Writes.") ") " (&= (Dom (_ $F $delta)) (Dom $F_γ)) ", "
            (app $delta $m) " and " (app $gamma $m) " differ at most in "
            (Restr $sigma_m $d_n) " for every " (&in $m (Dom $F_γ)) " with " (&!= $m $n)
            ", and " (app $delta $n) " and " (app $gamma $n) " differ in " $sigma " alone;")
        (Li "(" (Em "Reads.") ") two states agreeing on " $sigma_n " and on the restrictions "
            (Restr $sigma_m $d_n) " for every " (&in $m (Dom $F_γ)) " are carried by " $f
            " to states agreeing on the same two."))
    "An effect function " $e " is " (Em "confined to " $n) " when every iterator "
    (&in $i (Reach $e)) " either instantiates a component (" (Ref "def-52") ") or has both "
    "its state map " (&compose $pr_1 $i) " and every inverse it yields confined to " $n ".")
   (P "An instantiation writes the entry O-Insert writes, at the one name it draws, and "
      "nothing else; the O-Retire it yields as its inverse writes the " $tau " of that name "
      "and nothing else. An application of either kind therefore writes no control field of "
      "a fiber already present, save that one " $tau ", and reads none at all.")
   (P "Clause (1) permits a write outside the fiber's own table, and there is exactly one "
      "kind: the value at a declared key lives in the provider's table, so a component "
      "operating on a coeffect it declared moves " (Restr $sigma_m $d_n) " for the " $m
      " providing it. Clause (2) is why a component may read the values it declared as well: "
      "an effect function that reads no table but " $sigma_n " would be unable to use its "
      "own coeffects. What it may neither read nor write is a table outside the two "
      "declarations, any control field, or anything no table holds, which is what keeps a "
      "component from branching on the lifecycle state of a fiber it did not declare.")
   (P "The context paradigm fixes the form of an effect function&mdash;a sequence of stages, "
      "each a coeffect operation, a provision, or an instantiation&mdash;and confinement is "
      "a consequence of that form.")
   ((Definition #:id "def-56")
    "A stage of " (Ref "def-30") " " (Em "lifts along the coeffect projection")
    ": it acts on the one table that holds the binding at its key, over every fiber and not "
    "the " $Active " ones alone as " (Ref "def-51") " reads the tables, an extension landing "
    "in the table of the fiber acting, and it leaves the rest of the state as it stands. The "
    (Em "context-mediated") " iterators for " $n " form the least set " (app $𝔍^A_Γ $n)
    " of iterators on " Γ " that contains the unit and, each continuation drawn from "
    $Nothing " and the members, contains three iteration forms: the lift of an operation "
    "stage at a key of " d∪p_n ", the lift of a provision stage at a key of " $p_n
    ", and an instantiation (" (Ref "def-52") "). Every fiber's effect function is required "
    "to lie in " (app $𝔍^A_Γ $n) " at that fiber.")
   ((Lemma #:id "lem-57")
    "A member of " (app $𝔍^A_Γ $n) " is confined to " $n ", and it lies in " (I^ d∪p_n)
    " (" (Ref "def-37") ") at the projection " (Ref "def-51") " fixes, which is the witness "
    (Ref "def-48") " requires of it.")
   ((proof)
    "For confinement, by induction on the construction. An instantiation is the exception "
    (Ref "def-55") " carves out. The lift of a stage at " $k " writes the binding at " $k
    " and nothing else: at " (&in $k $p_n) " that binding lies in " $sigma_n
    ", by disjointness of provisions, and at " (&in $k $d_n) " it lies in some "
    (Restr $sigma_m $d_n) ", which is clause (1); the inverse it yields, the lift of the "
    "operation's inverse or the restriction at " (&in $k $p_n) ", writes the same binding "
    "or removes it from " $sigma_n ". For clause (2), a stage reads the binding at its key "
    "and its presence, both determined by " $sigma_n " together with the "
    (Restr $sigma_m $d_n) ", and writes what it read into the same two parts."
    (P "For membership, the induction of " (Ref "lem-39") " carries over stage by stage: at "
       "an operation or provision stage the argument there applies as it stands, the lift "
       "moving the tables that jointly carry " (_^ $sigma $gamma d∪p_n) " as the stage "
       "moves the projection and moving nothing else, so respect and witness at "
       (_ $simeq d∪p_n) " on " Σ " read as the same conditions on " Γ " at the projection "
       "of " (Ref "def-51") "; an instantiating iteration adds an entry holding an empty "
       "table and yields the O-Retire writing one " $tau ", both invisible to "
       (_ $simeq d∪p_n) ", so its clauses hold outright."))
   (H3. "Metatheory" #:id "metatheory")
   (P "This section establishes the metatheory of the calculus: that every rule preserves "
      "the well-formedness of the registry (" (Ref "preservation") "); that temporal and "
      "spatial composability hold in their global form, one fiber's guarantee surviving "
      "whatever the other fibers do in between (" (Ref "temporal-composability") ", "
      (Ref "spatial-composability") "); that the system quiesces (" (Ref "progress")
      "); and that it quiesces where a load of the same configuration from scratch would "
      "have left it (" (Ref "confluence") ").")
   (P "Every property below is a property of a sequence of steps, so we index the steps and "
      "read the fields of a state off that index.")
   ((Definition #:id "def-58")
    "Index the steps by " $t ", so that " (^t $gamma) " is the state the first " $t
    " of them reach, and write"
    (MBL "(51)" (&:= (^t $step) (app $r $n)))
    "for the step taken at " (^t $gamma) ": the rule " $r " it applies, one of the nine, and "
    "the name " (&in $n $N:fraktur) " it applies that rule at. The sequence starts at a "
    (^ $gamma $0) " with " (&= (Dom (^ $F $0)) $empty) ", so every fiber comes into "
    "existence by an O-Insert, whether the orchestrator's or one an iteration takes ("
    (Ref "def-52") "). A field of " (^t $gamma) " carries the index as a superscript, so "
    "that " (&cm (_n^t $theta) (_n^t $omega) (_n^t $sigma) (_n^t $g)) ", and "
    (_n^t $i) " are the lifecycle state, committed view, table, accumulator, and remaining "
    "iterator of " $n " at " (^t $gamma) ", and " (^t $F) " and " (^t $sigma)
    " the registry and coeffect context of " (^t $gamma) " itself, the " $F_γ " and "
    (_ $sigma $gamma) " of " (Ref "def-50") " read there. Predicates take the state as their "
    "argument and everything else as a subscript, so "
    (&cm (_n^t $installed) (_n^t $target) (_n^t $relied)) ", and " (^t $quiet)
    " are the predicates of " (Ref "def-49") ", " (Ref "def-53") ", and " (Ref "def-54")
    " at " (^t $gamma) ". An " (Em "episode") " of " $n " is a maximal interval "
    (bra0 (&cm $b $u)) " of indices throughout which " (_n^t $installed) " holds. It "
    (Em "opens") " at " $b ", where " (&> $b $0) " and "
    (&neg (_^ $installed $n (&- $b $1))) ", the empty " (^ $F $0) " leaving no fiber "
    "installed at the outset; it " (Em "closes") " at " $u " when " (_^ $installed $n $u)
    " and not " (_^ $installed $n (&+ $u $1)) ", which a final episode need not do."
    (P "Every rule of " (Ref "the-calculus") " concludes in the shape "
       (&--> $gamma (: $delta (bra0 $..c))) ", where the premises compute " $delta
       " from " $gamma " and leave it as " $gamma " where they compute nothing, and the "
       "bracket edits named fields of the registry. The two halves are named separately, "
       "and both are maps on all of " Γ ". The " (Em "state map") " of a step taken at "
       (^t $gamma) " by a rule acting on " $n " is"
       (MBL "(52)" (&:= (^t Ψ)
                        (Cases (list (&compose $pr_1 $i)
                                     (Mtext "at L-Iter, L-Finish, and a landing L-Divert"))
                               (list $g (Mtext "at L-Unload"))
                               (list (Id Γ) (Mtext "at every other rule")))))
       "where " $i " and " $g " are the iterator and the accumulator that " (_n^t $theta)
       " carries, and the " (Em "edit") " " (&: (^t $edit) Γ->Γ) " is the bracket read as "
       "a function, assigning to the fields it names the values the premises computed at "
       (^t $gamma) ". Both are therefore fixed by " (^t $step) " together with "
       (^t $gamma) " and defined at every state, which is what lets " (Ref "thm-68") " and "
       (Ref "lem-78") " evaluate them away from " (^t $gamma) ". Each step factors as"
       (MBL "(53)" (&= (^t+1 $gamma) (app (^t $edit) (app (^t Ψ) (^t $gamma)))))))
   (P "At L-Unload, for instance, " (^t $edit) " is " (bra0 (&\|-> $theta_n $Inactive))
      ", and at O-Remove it is the removal " (: $\\ $n) ", which is why the second half is "
      "an edit rather than an assignment. The fields divide along the same seam: the "
      (Em "tables") " " $sigma_m ", which no " (^t $edit) " writes once the O-Insert "
      "creating " $m " has set it empty, and the " (Em "control fields") " "
      (&cm (_m $theta) (_m $tau) (_m $pi) $d_m $p_m (_m $e)) " together with " (Dom $F_γ)
      ", which no " (^t Ψ) " writes save through the primitive of " (Ref "def-52") ".")
   (P "A rule reads the control fields to decide whether it applies, so the relation two "
      "whole states are compared at has to keep them. It is " (Ref "def-33") " over the "
      "registry conjoined with agreement on the registry's domain and on every control "
      "field of every fiber:"
      (MBL "(54)" (Tab "left center left"
                       (list (&simeq $gamma $delta) $:=
                             (&conj (&simeq (_^ $sigma $gamma $K) (_^ $sigma $delta $K))
                                    (&= (Dom $F_γ) (Dom (_ $F $delta)))
                                    (∀ (&cm $n (&in $c (cur0 (&cm $theta $tau $pi $d $p $e))))
                                       (&simeq (app $c (app $gamma $n))
                                               (app $c (app $delta $n)))))))))
   (P "A field of function type, as " $e_n " and the " $g " inside " $theta_n " are, is "
      "compared as " (Ref "def-34") " compares maps and iterators, and a field of any other "
      "type by equality. The results below compare states at the coarser readings "
      (Ref "def-51") " gives, " (_ $simeq $K) " where every table is in question and "
      (_ $simeq d∪p_n) " where one fiber's is, and the three are nested rather than "
      "crosswise, " $simeq " implying " (_ $simeq $K) " and " (_ $simeq $K) " implying "
      (_ $simeq $S) " at every " $S ". " (Ref "lem-60") " establishes the first once for "
      "all nine rules.")
   (P "Table 1 is the nine rules of " (Ref "the-calculus") " read as such writes. The "
      "accumulator, the committed view, and the remaining iterator are constituents of "
      $theta_n ", so the third column records the writes to them as well, and " $h
      " there names the inverse the iteration of the fourth column yields, " (Id Γ)
      " where L-Divert aborts that iteration. Where a " (^t Ψ) " built from an iterator "
      "instantiates a fiber (" (Ref "def-52") "), that instantiation carries the writes of "
      "the O-Insert row at the name it draws, and an L-Unload whose accumulator retires one "
      "carries those of the O-Retire row. Every case analysis below is a lookup in the "
      "table, and five lookups recur often enough to name.")
   (CTable
    #:attr* '((class "rules-table"))
    (HRow "rule" (_n^t $theta) (_^ $theta $n (&+ $t $1)) (^t Ψ) "control fields edited")
    (Row "O-Insert" "undefined" $Inactive (Id Γ) (Dom $F_γ))
    (Row "O-Retire" "unconstrained" "unchanged" (Id Γ) $tau_n)
    (Row "O-Remove" $Inactive "undefined" (Id Γ) (Dom $F_γ))
    (Row "L-Begin" $Inactive (Reloading $e_n (Id Γ) $omega) (Id Γ) $theta_n)
    (Row "L-Iter" (Reloading $i $g $omega) (Reloading $i^ (&compose $g $h) $omega)
         (&compose $pr_1 $i) $theta_n)
    (Row "L-Finish" (Reloading $i $g $omega) (Active (&compose $g $h) $omega)
         (&compose $pr_1 $i) $theta_n)
    (Row "L-Divert" (Reloading $i $g $omega) (Unloading (&compose $g $h) $omega)
         (Span (Id Γ) " or " (&compose $pr_1 $i)) $theta_n)
    (Row "L-Leave" (Active $g $omega) (Unloading $g $omega) (Id Γ) $theta_n)
    (Row "L-Unload" (Unloading $g $omega) $Inactive $g $theta_n))
   (FigCaption "Table 1 | The rules as writes on the fiber " $n " they act on, where "
            (^t $step) " is that rule applied at " $n ".")
   ((Lemma #:id "lem-59")
    "Reading Table 1 together with " (Ref "def-55") ", for every step " $t
    " and all fibers " (&cm $m $n) " present at " (^t $gamma) ":"
    (Ol (Li "a table moves only inside a " (^t Ψ) ": "
            (&!= (_^ $sigma $m (&+ $t $1)) (_^ $sigma $m $t)) " only where step " $t
            " acts on " $m ", or acts on an " (&!= $n $m) " with "
            (&!= (&cap (Dom (_^ $sigma $m $t)) $d_n) $empty) ", in which case the two tables "
            "differ in values at keys of " $d_n " alone and " (Dom $sigma_m)
            " is unchanged;")
        (Li $omega_n " comes into existence only where "
            (&= (^t $step) (RuleAt "L-Begin" $n)) " and ceases only where "
            (&= (^t $step) (RuleAt "L-Unload" $n)) ", so " (_n^t $omega)
            " is constant for " $t " in an episode of " $n ";")
        (Li (&= (^t Ψ) (_n^t $g)) " only where " (&= (^t $step) (RuleAt "L-Unload" $n))
            ", and no other step applies " $g_n " to the state;")
        (Li (&=> (&conj (&neg (_n^t $installed)) (_^ $installed $n (&+ $t $1)))
                 (&= (^t $step) (RuleAt "L-Begin" $n)))
            ", and "
            (&=> (&conj (_n^t $installed) (&neg (_^ $installed $n (&+ $t $1))))
                 (&= (^t $step) (RuleAt "L-Unload" $n)))
            ";")
        (Li (&cm (_n $pi) $d_n $p_n) ", and " $e_n " come into existence with the entry of "
            $n " and are never written again, and " $tau_n " is monotone, written only at "
            $top " and only by an O-Retire.")))
   ((proof)
    "Let step " $t " apply " $r " at " $n ". By " (Ref "def-58") " it factors as "
    (&compose (^t $edit) (^t Ψ)) ", where " (^t $edit) " writes the fields the fifth column "
    "of Table 1 names and nothing else, and " (^t Ψ) " is " (Id Γ) ", an application of one "
    "of " $n "'s iterations, or the accumulator " (_n^t $g) ", which is a composite of the "
    "inverses those iterations yielded. Each of the three is confined to " $n " by "
    (Ref "lem-57") ", so " (^t Ψ) " writes no field of a fiber present at " (^t $gamma)
    " but " $sigma_n " and the values other tables hold at keys of " $d_n ", their domains "
    "untouched, together with the entry an instantiation adds and the " $tau
    " its inverse writes. The two halves therefore partition the writes, and each clause is "
    "that partition read at one field. One reading of the second and third columns is used "
    "twice: " $Inactive " is the one lifecycle state carrying no committed view, L-Begin "
    "the one rule leading out of it, and L-Unload the one rule leading into it, while every "
    "other row carries the " $omega " of its premise into its conclusion unchanged."
    (P "(1) An " (^t $edit) " writes no table, the fifth column naming none, and what a "
       (^t Ψ) " writes outside " $sigma_n " is values at keys of " $d_n " in the tables "
       "holding them, the domains unchanged. So " $sigma_m " can move only inside a "
       (^t Ψ) ", at the acting fiber or at the keys of " $d_n " its table holds.")
    (P "(2) " $omega_n " is a constituent of " $theta_n ", which only an " (^t $edit)
       " writes and only at the fiber the step acts on, so by the reading above " $omega_n
       " comes into existence at an L-Begin of " $n " and ceases at an L-Unload of " $n
       ". An episode of " $n " is an interval on which " (_n $installed) " holds, hence one "
       "throughout which " $omega_n " is defined, so neither rule falls in its interior.")
    (P "(3) The fourth column, where an accumulator appears at L-Unload alone: the other "
       "rules take a forward map " (&compose $pr_1 $i) " or " (Id Γ) ", and no "
       (^t $edit) " applies a map to the state at all.")
    (P "(4) " (_n $installed) " is " (&!= $theta_n $Inactive) ", and by the reading above "
       "L-Begin and L-Unload are the only rules whose premise and conclusion differ in "
       "whether " $theta_n " is " $Inactive ". A step acting on some " (&!= $m $n)
       " writes no " $theta_n ", and the entry an instantiation adds is at a name not "
       "present at " (^t $gamma) ".")
    "(5) No row of the fifth column names a " (&cm $pi $d $p) ", or " $e "; those come into "
    "existence with the entry O-Insert adds, which its conclusion writes, as does the "
    "O-Insert an instantiation takes. Only O-Retire writes a " $tau ", at " $top
    ", whether taken by the orchestrator or as the inverse of an instantiation ("
    (Ref "def-52") "); O-Insert sets " (&= $tau $bottom) " at a name not already present, "
    "so no step returns a " $tau " to " $bottom ".")
   (P "Three further lookups say what the rules cannot see. The first is that they read the "
      "state only through the observations above, so that the whole calculus descends to "
      (&/ Γ $simeq) ".")
   ((Lemma #:id "lem-60")
    (B "(" $simeq "-invariance.)") " Let " (&simeq $gamma $gamma^) " as read above. Then a "
    "rule of " (Ref "the-calculus") " applies at " $gamma " acting on " $n " if and only if "
    "it applies at " $gamma^ " acting on " $n ", and the states the two applications reach "
    "are again related by " $simeq ".")
   ((proof)
    "Every premise of " (Ref "the-calculus") " is of one of four kinds, and each reads a "
    "constituent the relation keeps. A premise matching " $theta_n " or " $tau_n
    " against a pattern, and the premise " (∀ $m (&!= (_m $pi) $n))
    " of O-Remove, read control fields. The premises " (&in (tu0 $d $p $e) $ℭ_Γ) " and "
    (∀ $m (&= (&cap $p $p_m) $empty)) " of O-Insert read " $d ", " $p ", and "
    $e ". A premise mentioning " (_n $target) " or " (_n $relied) " reads " $tau_n
    ", the committed views inside the " (_m $theta) ", and " (Dom (_ $sigma $gamma))
    ", which " (Ref "def-50") " computes from the " (_m $theta) " and the "
    (Dom $sigma_m) ", and " (Ref "def-33") " relates two coeffect contexts only where their "
    "domains agree. The remaining premises read " (Dom $F_γ) ". Two " $simeq
    "-related states have " $simeq "-related " (_ $sigma $gamma) ", the relation comparing "
    "every table and the control fields deciding which of them " (_ $sigma $gamma)
    " unions, and no premise reads a value " (app (_ $sigma $gamma) $k)
    " otherwise than up to " (_ $simeq $k) ", so no premise separates two " $simeq
    "-related states."
    (P "For the conclusion, " (&= (^t+1 $gamma) (app (^t $edit) (app (^t Ψ) (^t $gamma))))
       " by " (Ref "def-58") ". The values an " (^t $edit) " assigns are the constituents of "
       "the premises it matched, related at the two states by the paragraph above and by the "
       "clause " (&simeq $e $e) " of " (Ref "def-37") ", which relates the triples an "
       "iterator yields at related states. And " (^t Ψ) " carries " $simeq "-related states "
       "to " $simeq "-related states: it is " (Id Γ) ", an iteration of " $e_n
       ", or the accumulator inside " $theta_n ", and the latter two respect "
       (_ $simeq d∪p_n) " by " (Ref "lem-57") ", which " $simeq " implies, while "
       "confinement leaves every binding outside the two declarations and every control "
       "field as they stand."))
   (P "The names a state carries are read by two of those observations, " (Dom $F_γ)
      " and the indexing of the control fields, and the rule that draws a name draws any "
      "name not already in use (" (Ref "def-52") "). Reading the results below up to "
      $simeq " therefore also calls for reading them up to a renaming, which is the "
      "discipline of " (Ref "components-and-fibers") " cashed out.")
   ((Lemma #:id "lem-61")
    (B "(Equivariance.)") " Let " (&: $chi (&-> $N:fraktur $N:fraktur)) " be a bijection "
    "and let " (&d* $chi $gamma) " be the state carrying the registry "
    (&compose $F_γ (^ $chi $-1)) ", with every name occurring in a " (_m $pi) " or an "
    (_m $omega) " replaced by its image. Then " (&d* $chi $gamma) " is a state, well formed "
    "where " $gamma " is, and " (&= (^t $step) (app $r $n)) " carries " (^t $gamma) " to "
    (^t+1 $gamma) " if and only if " (app $r (app $chi $n)) " carries "
    (&d* $chi (^t $gamma)) " to " (&d* $chi (^t+1 $gamma)) ".")
   ((proof)
    "A premise reads a name only by comparing it with another, whether directly, as in the "
    "freshness " (&!in $n (Dom $F_γ)) " of O-Insert and the "
    (∀ $m (&!= (_m $pi) $n)) " of O-Remove, or through a table of names, as "
    (_n $target) " and " (_n $relied) " read the " (_m $pi) " and the " (_m $omega)
    ". A bijection preserves each such comparison. The only names a rule writes are the "
    $pi " that O-Insert sets and the " $omega " that L-Begin sets, both taken from what its "
    "premises read, so the writes commute with " $chi "; an effect function writes no name "
    "at all, drawing one only through the primitive of " (Ref "def-52") ", which "
    (Ref "def-55") " confines to the entry that primitive adds. Well-formedness ("
    (Ref "def-63") ") is four conditions comparing names with names.")
   (P "A sequence and its renaming therefore take the same rules in the same order and "
      "reach states differing by " $chi " alone. Two sequences agreeing save in the names "
      "their instantiations draw are accordingly identified, and the results below are read "
      "up to the renaming that identifies them.")
   (P "The second lookup is that an entry stripped of everything but its name is invisible "
      "to the rules, which is what lets " (Ref "def-52") " retire a fiber where the state it "
      "recovers has none, and " (Ref "lem-79") " remove the fibers a deleted episode instantiated.")
   ((Lemma #:id "lem-62")
    (B "(Vestigial entries.)") " Call " $n " " (Em "vestigial") " at " $gamma " when "
    (&cm (&= $tau_n $top) (&= $theta_n $Inactive) (&= $sigma_n $empty)) ", and no " $m
    " has " (&= (_m $pi) $n) "; a vestigial entry satisfies "
    (Sim $K $gamma (&\\ $gamma $n)) ". If " $n " is vestigial at " $gamma
    " then for every rule and every " (&!= $m $n) ":"
    (Ol (Li "a rule applying at " $gamma " acting on " $m " applies at " (&\\ $gamma $n)
            " acting on " $m ", and the states the two reach differ in the entry at " $n
            " alone, which stays vestigial;")
        (Li "conversely a rule applying at " (&\\ $gamma $n) " acting on " $m
            " applies at " $gamma ", unless it is an O-Insert drawing the name " $n
            " or claiming a key of " $p_n ".")))
   ((proof)
    "A vestigial " $n " contributes to no observation a premise of a rule acting on "
    (&!= $m $n) " reads. It is not " $Active ", so " $sigma_n " enters no "
    (_ $sigma $gamma) " and " $n " is the provider of no key, leaving "
    (&models $gamma $d_m) " and " (_m $target) " unmoved; " (_n $installed) " fails, so "
    $n " contributes no disjunct to " (_m $relied) "; no " (_ $pi $m^) " names " $n
    ", so the premise " (∀ $m^ (&!= (_ $pi $m^) $m)) " of an O-Remove of " $m
    " is unmoved; and " (&cm $theta_n $tau_n) ", and " (_n $pi) " are read by rules "
    "acting on " $n " alone. The two premises clause (2) excepts are the two the removal "
    "relaxes, an absent name being fresh and an absent provision meeting every other. By "
    (Ref "lem-59") " no rule acting on " (&!= $m $n) " writes a field of " $n
    " save values at keys of " $d_m " that " $sigma_n " holds, of which the empty "
    $sigma_n " holds none, so the entry survives vestigial.")
   (H4. "Preservation" #:id "preservation")
   (P (Ref "def-50") " fixes the shape of a registry, and the rules have to be checked "
      "against it before the results below can add to it. This subsection identifies the "
      "invariant the rules preserve, of which the first clause is that shape and the rest "
      "what those results assume.")
   ((Definition #:id "def-63")
    "A registry " $F_γ " is " (Em "well formed") " when, for all "
    (&in (&cm $m $n) (Dom $F_γ)) " and all " (&in $k $K) ","
    (Ol (Li (&in (_n $pi) (&cup (Dom $F_γ) (cur0 $root))) ";")
        (Li (&=> (&!= $m $n) (&= (&cap $p_m $p_n) $empty)) ";")
        (Li (&=> (Named $installed $n $gamma) $omega_n) " is total on " $d_n
            " and valued in " (Dom $F_γ) ";")
        (Li (&=> (&conj (Named $installed $n $gamma) (&in $k $d_n) (&= (app $omega_n $k) $m))
                 (Named $installed $m $gamma))
            "."))
    "Clause (1) is the tree of " (Ref "def-50") " read one edge at a time, keeping a parent "
    "pointer landing in the registry. The acyclicity that definition also requires needs no "
    "clause, since the fiber a pointer names is introduced before the fiber naming it.")
   ((Theorem #:id "thm-64")
    (B "(Preservation.)") " If " (^t $F) " is well formed then so is " (^t+1 $F)
    ", whichever rule step " $t " applies. Each clause is established at " (^t+1 $gamma)
    " from all four at " (^t $gamma) ".")
   ((proof)
    "Let step " $t " act on " $n "."
    (P "(1) By Table 1 only O-Insert and O-Remove write a " $pi " or " (Dom $F_γ)
       ". O-Insert has " (&in (_n $pi) (&cup (Dom (^t $F)) (cur0 $root))) " as a premise, "
       "which is the clause for the fiber it adds, and it leaves every other " $pi
       " alone while enlarging " (Dom $F_γ) ". O-Remove has "
       (∀ $m (&!= (_m $pi) $n)) ", so no surviving " (_m $pi)
       " names the fiber it takes away.")
    (P "(2) The last premise of O-Insert is "
       (∀ $m (&= (&cap $p_n $p_m) $empty)) ", which is the clause for the fiber "
       "it adds, and by Table 1 no other rule writes a " $p " or enlarges " (Dom $F_γ)
       ". Two consequences are used below: " (&sube (Dom $sigma_m) $p_m) " by "
       (Ref "def-48") ", so distinct tables are disjoint and " (_ $sigma $gamma)
       " is a function; and " (&in $k (&cap $p_m (_ $p $m^))) " forces " (&= $m $m^)
       ", so " $k " has at most one possible provider.")
    (P "(3) By " (Ref "lem-59") "(2) the only rule that writes an " $omega_n " is L-Begin, "
       "whose premise " (&!= (&= $omega (_n^t $target)) $bottom) " makes it total on " $d_n
       " and valued in " (Dom (^t $F)) ", " $target " naming providers. By Table 1 the only "
       "rule that shrinks " (Dom $F_γ) " is O-Remove, whose premise "
       (&= (_n^t $theta) $Inactive) " gives " (&neg (_n^t $installed)) ", whence by clause "
       "(4) at " (^t $gamma) " no " $m " has " (&= (app (_^ $omega $m $t) $k) $n)
       " for a " (&in $k $d_m) " while " (_^ $installed $m $t) "; and " $n
       " itself carries no " $omega ".")
    "(4) By " (Ref "lem-59") "(2) and (4) the clause can fail at " (^t+1 $gamma)
    " only where some " $installed " has fallen, some " $omega " has been written, or a fiber "
    "some " $omega " names has left " (Dom $F_γ) ". The last is an O-Remove, whose removed "
    "fiber is not installed and hence, by clause (4) at " (^t $gamma) ", is named by no "
    (_^ $omega $m $t) " of an installed " $m ". The first is an L-Unload of " $n
    ", whose premise " (&neg (_n^t $relied)) " reads"
    (MB (∀ (&cm (&!= $m $n) (&in $k $d_m))
           (&=> (_^ $installed $m $t) (&!= (app (_^ $omega $m $t) $k) $n))))
    "and which writes no " (_m $omega) " for " (&!= $m $n) " and leaves "
    (&neg (_^ $installed $n (&+ $t $1))) ", so the clause holds of " $n
    " as well. The second is an L-Begin of " $n ", writing " (_n^t $target)
    ", whose values are the providers of the keys of " $d_n " and hence " $Active " at "
    (^t $gamma) "; the step alters no other fiber's " $theta ", so they are installed at "
    (^t+1 $gamma) " too.")
   (P "The guard on L-Unload is what carries clauses (3) and (4). The premise "
      (∀ $m (&!= (_m $pi) $n)) " of O-Remove speaks only of parent pointers; what "
      "keeps a committed view from naming a removed fiber is the guard, imposed several "
      "steps earlier and for a different reason. Two things follow. A name freed by "
      "O-Remove may be reissued by O-Insert, since no stale committed view can name it; and "
      "a fiber may be removed as soon as it is " $Inactive ", without a separate check that "
      "nobody depends on it.")
   (H4. "Temporal Composability" #:id "temporal-composability")
   (P "Local temporal composability reverts one sequence of effects with one accumulator ("
      (Ref "effect-functions") "). The registry holds one accumulator per fiber and the "
      "fibers interleave: between the moment " $n " composes an inverse onto " $g_n
      " and the moment " $g_n " runs, other fibers have moved the state. Whether " $g_n
      " still undoes what it was built to undo there is what the global form of the "
      "guarantee asserts, and the condition it turns on is that the intervening steps "
      "commute with " $g_n ".")
   ((Definition #:id "def-65")
    "Two iterators " (&cm $i $j) " over " Γ " are " (Em "independent") " when they are so "
    "in the sense of " (Ref "def-42") ", reading " $simeq " on maps, triples, and "
    "continuations as " (Ref "def-34") " does, and an instantiating iteration ("
    (Ref "def-52") ") as agreement of the component it names. Fibers " $m " and " $n
    " are " (Em "entangled") " when one's provision meets the other's declarations, "
    (&!= (&cap $p_m (par0 d∪p_n)) $empty) " or "
    (&!= (&cap $p_n (@cup $d_m $p_m)) $empty) ". A sequence of steps is "
    (Em "pairwise independent") " when for every two names " (&!= $m $n) " it ever "
    "holds&mdash;one for each fiber the orchestrator inserts and each fiber an iteration "
    "instantiates&mdash;either " (_m $e) " and " $e_n " are independent, or " $m " and " $n
    " are entangled and every key at which operations of both occur is commutative ("
    (Ref "def-44") ").")
   (P "Independence in this sense is what trace theory takes as primitive: commuting "
      "actions generate an equivalence on sequences under which reordering two adjacent "
      "independent actions preserves the endpoint " (Cites "46") ", and " (Ref "lem-78") " is that reordering for "
      "these rules. Quantifying over names rather than iterators is what keeps two fibers of "
      "one component in scope: such a pair requires that component's effect function to be "
      "independent of itself, which is to require that " (𝔐 $i) " be commutative. Clause (1) "
      "of " (Ref "def-42") " is what " (Ref "thm-68") " uses and clause (2) what " (Ref "thm-80") " needs in "
      "addition: reordering the steps of two fibers evaluates an iterator at a state the "
      "other fiber moved, and commuting the maps does not by itself say that the iterator "
      "yields the same inverse and the same continuation there. Checking clause (1) calls "
      "for no more than the iterations themselves, since " (Ref "lem-41") "(1) carries "
      "commutation from the generators to the monoids they generate.")
   (P "The paradigm supplies both disjuncts:")
   ((Lemma #:id "lem-66")
    (B "(Pairwise independence.)") " Every sequence of steps is pairwise independent.")
   ((proof)
    "Every key is commutative, its coeffect carrying the proof as its witness ("
    (Ref "def-46") "), which settles the second disjunct at an entangled pair. A pair that "
    "is not entangled has each member's provision outside the other's every key, which is "
    "the hypothesis " (&= (&cap $P_1 $S_2) (&cap $P_2 $S_1) $empty) " of " (Ref "thm-47")
    " read at the underlying members of " (Ref "def-30") ", so those members are "
    "independent, the commutativity of every shared operation key again supplied by the "
    "witness; independence transfers along the lift of " (Ref "def-56") ", whose "
    "transformations move the tables as the stages move the projection, an instantiating "
    "iteration adding an entry no table map reads. Two fibers of one component fall under "
    "the same two cases, " (Ref "thm-47") " holding at " (&= $i_1 $i_2) " as well.")
   (P "Entangled fibers are the pairs independence cannot cover, and could not be expected "
      "to: a consumer's operation acts on the very value the provider's extension installs, "
      "so the two orders differ at every state the binding is absent from, whichever "
      "equivalence the difference is read up to. What stands in for independence there is "
      "the rules themselves, which never interleave the two maps in the order that separates "
      "them. Throughout the argument, a lift applied where its precondition fails produces "
      "no transition, per the convention of " (Ref "coeffect-context") ", so a map meeting "
      "a state its key has left is read as the identity.")
   ((Lemma #:id "lem-67")
    (B "(Entangled steps.)") " Let an episode of " $n " open at " $b ", and let step "
    (&>= $t $b) " in the episode act on an " (&!= $m $n) " entangled with " $n ". Then"
    (Ol (Li "where " (&!= (&cap $p_m (par0 d∪p_n)) $empty) ", " (&= $Ψ^t (Id Γ)) ";")
        (Li "otherwise " (&simeq_K (app (_n^t $g) (app $Ψ^t (^t $gamma)))
                                   (app $Ψ^t (app (_n^t $g) (^t $gamma)))) ";")
        (Li "where moreover " (&= (_n^t $theta) (Reloading $- $- $-)) ", "
            (&= $Ψ^t (Id Γ)) " in either case.")))
   ((proof)
    "(1) A key of " (&cap $p_m $p_n) " would put two registered provisions in conflict "
    "with the premise of O-Insert, so some " (&in $k (&cap $p_m $d_n)) ", and " $m
    " is the one registered fiber whose provision carries " $k ". The premise of " $n
    "'s L-Begin at " (&- $b $1) " resolves " $k " to an " $Active " provider, so "
    (&= (app (_^ $omega $n $b) $k) $m) " and "
    (&= (_^ $theta $m (&- $b $1)) (Active $- $-)) "; " $omega_n " holds " $m
    " for as long as the episode is open (" (Ref "lem-59") "(2)) while "
    (_n $installed) " holds, which is " (Named $relied $m (^t $gamma)) " at every such "
    $t ". The guard therefore blocks every L-Unload of " $m " there, so " $m
    " never reaches " $Inactive ", and a fiber standing at " $Active " or " $Unloading
    " is acted on only by L-Leave, O-Retire, and the blocked L-Unload, of which the first "
    "two have " (&= $Ψ^t (Id Γ)) " (Table 1)."
    (P "(2) Here " (&= (&cap $p_m (par0 d∪p_n)) $empty) " and some "
       (&in $k (&cap $p_n $d_m)) ". " $Ψ^t " is one of " $m "'s iterations or the "
       "accumulator " (_m^t $g) ", in either case a composite of the maps "
       (Ref "def-56") " admits for " $m ": lifts of operation maps, forward or inverse, at "
       "keys of " (&cup $d_m $p_m) ", extensions and restrictions at keys of " $p_m
       ", instantiations, and the O-Retires those yield. The constituents of " (_n^t $g)
       " are the inverses " (Ref "def-56") " admits for " $n ": lifts of operation inverses "
       "at keys of " d∪p_n ", restrictions at keys of " $p_n ", and O-Retires. Commute the "
       "constituents of " $Ψ^t " past those of " (_n^t $g) " one pair at a time. A pair at "
       "distinct keys is a pair of key-local maps and commutes; an instantiation or an "
       "O-Retire writes a fresh entry or a control field, which no table map reads, and "
       "commutes with every constituent in sight; a pair of operation maps at one shared key "
       "is covered by that key's commutativity, which the witness of its coeffect supplies ("
       (Ref "def-46") "), read at the tables through the lift of " (Ref "def-56")
       ". What remains is an operation map of " $m " at a key " (&in $k (&cap $p_n $d_m))
       " against the extension or restriction of " $n " at " $k ". Such a map exists in "
       $Ψ^t " only under a committed view of " $m " resolving " $k " (" (Ref "lem-59")
       "(2)), whose L-Begin required an " $Active " provider of " $k "; the commitment pins "
       "that provider for as long as " $m " is installed, by the argument of (1) read at "
       $m ", and two registered provisions cannot share " $k ", so the provider is " $n
       " and " $n " was " $Active " within the open episode. Its transition had therefore "
       "finished by " $t ", and " (_n^t $g) " carries the restriction at " $k
       " the extension " $m " resolved yielded, composed to the left of " $n
       "'s operation inverses at " $k " by the LIFO order of " (Ref "def-18")
       ". On one side the operation map of " $m " commutes leftward, past constituents at "
       "other keys and, by commutativity of " $k ", past " $n "'s operation inverses at " $k
       ", until the restriction absorbs it, a write to the value at " $k " followed by the "
       "removal of " $k " being the removal alone; on the other side it meets a state "
       (_n^t $g) " has removed " $k " from and produces no transition. Both composites "
       "therefore agree at " (^t $gamma) ".")
    "(3) The provider case is (1). In the consumer case, a consumer of " $n " is not "
    "installed while " $n " is " $Reloading ": its commitment resolving a key to " $n
    " would have held " (_n $relied) " and blocked the L-Unload closing " $n
    "'s previous episode, and a new commitment requires an " $Active " provider. An "
    "uninstalled fiber is acted on only by L-Begin and the orchestration rules; the "
    "orchestration rules have " (&= $Ψ^t (Id Γ)) ", and L-Begin is inapplicable, the key "
    $n " provides lying outside " (Dom (_ $sigma (^t $gamma))) " and the target of a fiber "
    "declaring it therefore " $bottom ".")
   (P "With every pair so covered, the single-accumulator invariant of " (Ref "thm-7")
      " survives the interleaving, in the form that gives temporal composability its "
      "content: running an inverse withdraws the fiber's contribution and nothing else.")
   ((Theorem #:id "thm-68")
    (B "(Recovery exactness.)") " Let an episode of " $n " open at " $b ", let "
    (&>= $u $b) " lie in it, and let " (&< $t_1 $..c $t_l) " be the indices in "
    (CO $b $u) " at which the acting fiber is not " $n ". Then"
    (MBL "(55)" (&simeq_K (app (_n^u $g) (^u $gamma)) (app Ψ-chain (^ $gamma $b))))
    "That is, applying " $n "'s accumulator at " (^u $gamma) " leaves every fiber's table "
    "where those same steps would have left it from " (^ $gamma $b) ", the control fields "
    "lying outside the comparison. Reading the right side as the state reached had " $n
    " never begun assumes that no fiber " $n " instantiates take a step in " (CO $b $u)
    ", since a fiber " $n " instantiates is one that would not be there to take it.")
   ((proof)
    "By induction on " $u ", over the indices " $u " with " (&+ $u $1) " in the episode. "
    "At " (&= $u $b) " the step at " (&- $b $1) " is an L-Begin, the episode opening by "
    (Ref "def-58") ", so " (&= (_^ $g $n $b) (Id Γ)) " by Table 1, the index set is empty, "
    "and the claim is " (&simeq_K (^ $gamma $b) (^ $gamma $b)) ". Two facts are used at "
    "each step. An " (^t $edit) " writes control fields alone, and the two rules that write "
    (Dom $F_γ) " leave the tables as they stand, an O-Insert adding an entry with an empty "
    "table and an O-Remove taking one away by its premise, so"
    (MB (&simeq_K (^t+1 $gamma) (app $Ψ^t (^t $gamma))))
    "and, for every fiber " $m ", every map in " (𝔐 (_m $e)) " carries " $simeq_K
    "-related states to " $simeq_K "-related states, since " $simeq_K " implies "
    (_ $simeq (&cup $d_m $p_m)) ", at which " (Ref "lem-57") " makes such a map respect "
    "the relation, and since confinement leaves it moving no binding outside the two "
    "declarations, so that the keys outside the interface stay as related as it found them; "
    "an instantiation adds an empty entry by " (Ref "def-52") "."
    (P "Let step " $u " act on " $n ". Since the episode is open at " $u " and "
       (&+ $u $1) ", " (Ref "lem-59") "(4) excludes an L-Begin and an L-Unload of " $n
       ", and O-Insert and O-Remove read a " $theta_n " that " (_n^u $installed)
       " denies, leaving two cases. Where the rule is L-Iter, L-Finish, or a landing "
       "L-Divert, Table 1 gives " (&= (^u Ψ) (&compose $pr_1 (_n^u $i))) " and "
       (&= (_^ $g $n (&+ $u $1)) (&compose (_n^u $g) $h)) " for the inverse " $h
       " that iteration yields. The witness condition of " (Ref "def-37") " reads "
       (Sim d∪p_n (app $h (app (^u Ψ) (^u $gamma))) (^u $gamma)) ", which is " $simeq_K
       " once " (Ref "lem-57") " adds that neither map moves a binding outside the two "
       "declarations, and the instantiating iteration is the case where the two states "
       "differ in an entry with an empty table that " $simeq_K " does not compare. Since "
       (_n^u $g) " carries " $simeq_K " by the paragraph above,"
       (MB (&simeq_K (app (_^ $g $n (&+ $u $1)) (^ $gamma (&+ $u $1)))
                     (app (@compose (_n^u $g) $h) (app (^u Ψ) (^u $gamma)))
                     (app (_n^u $g) (^u $gamma))))
       "Where the rule is L-Leave, an aborting L-Divert, or an O-Retire of " $n
       ", Table 1 gives " (&= (^u Ψ) (Id Γ)) " and "
       (&= (_^ $g $n (&+ $u $1)) (_n^u $g)) ", so the same equation holds with "
       (&= $h (Id Γ)) ". Either way the induction hypothesis carries over with the index "
       "set unchanged, which is the computation of " (Ref "thm-7") " one step at a time.")
    "Let step " $u " act on " (&!= $m $n) ". Then " (&= (_^ $g $n (&+ $u $1)) (_n^u $g))
    " by Table 1, and " (&in (^u Ψ) (𝔐 (_m $e))) ", or " (&= (^u Ψ) (Id Γ))
    " where the rule is an orchestration rule. Where " $m " and " $n " are not entangled, "
    (Ref "lem-66") " makes " (_m $e) " and " $e_n " independent, and clause (1) of "
    (Ref "def-42") ", read at the finer " $simeq " of " (Ref "def-58") " and hence at "
    $simeq_K ", commutes " (_n^u $g) " with " (^u Ψ) "; where they are entangled, "
    (Ref "lem-67") " commutes the two at " (^u $gamma) ", its first case outright. Either way"
    (MB (&simeq_K (app (_n^u $g) (^ $gamma (&+ $u $1)))
                  (app (_n^u $g) (app (^u Ψ) (^u $gamma)))
                  (app (^u Ψ) (app (_n^u $g) (^u $gamma)))))
    "which is the induction hypothesis with " (^u Ψ) " appended, " (^u Ψ) " carrying "
    $simeq_K "-related states to " $simeq_K "-related states by the paragraph above.")
   ((Corollary #:id "cor-69")
    (B "(Terminal recovery.)") " Let an episode of " $n " open at " $b " and close at " $u
    ". Then, with " (&< $t_1 $..c $t_l) " as in " (Ref "thm-68") ","
    (MBL "(56)" (&simeq_K (^ $gamma (&+ $u $1)) (app Ψ-chain (^ $gamma $b))))
    "In particular " (&= (_^ $sigma $n (&+ $u $1)) $empty) ", which is the premise an "
    "O-Remove of " $n " carries.")
   ((proof)
    "By " (Ref "lem-59") "(4) step " $u " is an L-Unload of " $n ", whose " (^u Ψ) " is "
    (_n^u $g) " by " (Ref "lem-59") "(3), so "
    (&simeq_K (^ $gamma (&+ $u $1)) (app (_n^u $g) (^u $gamma))) " and " (Ref "thm-68")
    " applies. For the table, the fiber enters the episode with " $sigma_n " empty, and the "
    "keys of " $p_n " enter " (Dom $sigma_n) " only by " $n "'s own extensions ("
    (Ref "def-56") "), of which the right side applies none, so the right side leaves "
    $sigma_n " empty; " (Ref "def-33") " relates two coeffect contexts only where their "
    "domains agree, so a table it relates to the empty one is empty.")
   (P "What the two results compare is the tables, so what they assert is bounded by what "
      "the keys of a state bind, and inside each binding by the " (_ $simeq $k)
      " the key's operations induce: each binding is restored only up to what its key's "
      "equivalence forgets, so a monotone allocator is not rewound, a heap's layout "
      (Code "free") " does not restore, and a message already sent stays sent. This is the "
      "bound " (Ref "observational-equivalence") " takes on " (Ref "thm-7") " and for the "
      "same reason, the physical state not being recoverable as it stood; a location the "
      "system reifies at no key lies outside the calculus altogether (" (Ref "def-56")
      "), and " (Ref "system-boundary") " is where a system decides what to reify.")
   (P "The results above therefore assume nothing of the sequence. The witness and respect "
      "conditions of " (_^ $I:fraktur Γ (&cup $d $p)) " are " (Ref "lem-57")
      ", pairwise independence is " (Ref "lem-66") ", and both rest on the components "
      "alone: " (Ref "def-56") " fixes the form of every effect function, the effect "
      "function's witness holds each returned inverse to reverting, and the coeffect's "
      "witness holds each key to commutativity (" (Ref "def-46") "), an interface property "
      (Ref "def-31") " turns into a design procedure.")
   (H4. "Spatial Composability" #:id "spatial-composability")
   (P "Local spatial composability holds a component to its own specification, activating "
      "it only where its dependencies are provided and classifying every context change "
      "against them (" (Ref "specification-and-notification") "). The global form adds what "
      "quantifies over other fibers: a provider withdraws a binding only after every "
      "dependent that resolved it has deactivated, and the resolution a transition installs "
      "its effects against does not shift under it. Two properties of the coeffect side "
      "deliver the two, and they are proved together, being two halves of one invariant, "
      "namely the fixity of " $omega_n " over an episode that " (Ref "lem-59")
      "(2) establishes. The ordering theorem is what that fixity delivers over the part of "
      "the episode in which " $n " is " $Active " and then " $Unloading ", and the "
      "coherence theorem what it delivers over the part in which " $n
      " is installing its effects.")
   ((Theorem #:id "thm-70")
    (B "(Ordering.)") " A fiber begins a transition only where its dependencies are "
    "provided:"
    (MBL "(57)" (&=> (&= (^t $step) (RuleAt "L-Begin" $m)) (&models (^t $gamma) $d_m)))
    "Let further " (bra0 (&cm $b^ $u^)) " be an episode of " $m " with "
    (&= (app (_^ $omega $m $b^) $k) $n) " for some " (&!= $m $n) " and " (&in $k $d_m)
    ", let " (bra0 (&cm $b $u)) " be the episode of " $n " containing " $b^ ", and let "
    $t " range over " (bra0 (&cm $b^ $u^)) ". Then"
    (Ol (Li (&= (app (_m^t $omega) $k) $n) ";")
        (Li (&< $b $b^) ", and " (&< $u^ $u) " if " (bra0 (&cm $b $u)) " closes;")
        (Li (&in $k (Dom (_n^t $sigma))) ", and " (app (_n^t $sigma) $k)
            " moves only by operations at " $k " of fibers declaring " $k ".")))
   ((proof)
    "The first claim is the premise " (&!= (_m^t $target) $bottom) " of L-Begin, which by "
    (Ref "def-53") " gives " (&models (^t $gamma) $d_m) "."
    (P "(1) is " (Ref "lem-59") "(2).")
    (P "For (2), the L-Begin at " (&- $b^ $1) " writes "
       (&= (_^ $omega $m $b^) (_^ $target $m (&- $b^ $1)))
       ", whose values are providers, so " (&= (_^ $theta $n $b^) (Active $- $-))
       "; the L-Begin at " (&- $b $1) " leaves "
       (&= (_^ $theta $n $b) (Reloading $- $- $-)) ", so " (&!= $b $b^)
       " and hence " (&< $b $b^) ", both episodes opening by " (Ref "def-58") ". Let "
       (bra0 (&cm $b $u)) " close and suppose " (&<= $u $u^) ". Then "
       (&in $u (bra0 (&cm $b^ $u^))) ", so " (_^ $installed $m $u) " and, by (1), "
       (&= (app (_^ $omega $m $u) $k) $n) "; that is " (_n^u $relied)
       ", which the L-Unload at " $u " denies. Hence " (&< $u^ $u) ".")
    "For (3), " $n " is the provider of " $k " at " (^ $gamma $b^) ", so "
    (&in $k (Dom (_^ $sigma $n $b^))) ". No L-Unload of " $n " falls in "
    (bra0 (&cm $b^ $u^)) ": where " (bra0 (&cm $b $u)) " closes it falls at "
    (&> $u $u^) " by (2), and where it does not, " (Ref "lem-59") "(4) leaves " $n
    " with no L-Unload at all. Since " (&= (_^ $theta $n $b^) (Active $- $-))
    ", Table 1 therefore leaves L-Leave as the only rule " $n " can be acted on by within "
    (bra0 (&cm $b^ $u^)) ", and its " $Ψ^t " is " (Id Γ) ", so " $n " withdraws nothing "
    "and " (Dom $sigma_n) " is constant there by " (Ref "lem-59") "(1). What a step of "
    "another fiber may move is values at keys its own declarations name (" (Ref "def-56")
    "), so a write to " (app $sigma_n $k) " is an operation at " $k " of a fiber with " $k
    " in its specification.")
   (P "A transition spread over steps could otherwise install effects computed against a "
      "resolution that has changed under it, and two premises prevent that. L-Iter and "
      "L-Finish carry " (&= (Named $target $n $gamma) $omega) ", so a transition proceeds "
      "only while its committed view is still its target view, and L-Divert carries the "
      "negation, so any change to the target view takes the fiber out of the transition. "
      "The two directions of change are not distinguished: a component whose dependency has "
      "gone and one whose dependency has been replaced leave by the same route, because a "
      "target view that has become " $bottom " and one that has become some other fiber "
      "are equally unequal to " $omega ".")
   (P "The landing alternative of L-Divert is what stops this from being a guarantee about "
      "every step: the iteration it lands installs an effect computed against a resolution "
      "that no longer holds. What the rules deliver is therefore a disjunction, and the "
      "second branch is what makes the first safe.")
   ((Theorem #:id "thm-71")
    (B "(Resolution coherence.)") " Let an episode " (bra0 (&cm $b $u)) " of " $n
    " open at " $b " with " (&= (_^ $omega $n $b) $omega) ". Then " $theta_n " is "
    (Reloading $- $- $-) " on an initial interval " (bra0 (&cm $b $r)) " of the episode, "
    "and every iteration of the transition runs against the one resolution " $omega ":"
    (MBL "(58)" (∀ (&in $t (bra0 (&cm $b $r)))
                   (&=> (&in (^t $step) (cur0 (&cm (RuleAt "L-Iter" $n) (RuleAt "L-Finish" $n))))
                        (&= (_n^t $target) $omega))))
    "Where the fiber leaves that interval, so that " (&< $r $u) ", exactly one of the "
    "following holds:"
    (Ol (Li (&= (^ $step $r) (RuleAt "L-Finish" $n)) " and "
            (&= (_^ $theta $n (&+ $r $1)) (Active $- $omega)) ";")
        (Li (&= (^ $step $r) (RuleAt "L-Divert" $n)) ", and the episode closes at some "
            (&> $u $r) " with " (&simeq_K (^ $gamma (&+ $u $1)) (app Ψ-chain (^ $gamma $b)))
            " as in " (Ref "cor-69") ".")))
   ((proof)
    "The L-Begin at " (&- $b $1) " writes " $Reloading ", and by Table 1 it is the one "
    "rule leading into that lifecycle state; its premise " (&= $theta_n $Inactive) " and "
    (Ref "lem-59") "(4) put any second application of it outside the episode. So "
    $Reloading " occupies an initial interval " (bra0 (&cm $b $r)) " of "
    (bra0 (&cm $b $u)) " and is not re-entered. The first claim is then the premise "
    (&= (Named $target $n $gamma) $omega^) " that Table 1 gives L-Iter and L-Finish, "
    "together with " (&= $omega^ $omega) " by " (Ref "lem-59") "(2)."
    (P "For the dichotomy, " (^ $step $r) " is a rule whose premise has "
       (&= $theta_n (Reloading $- $- $-)) " and whose conclusion does not, of which Table 1 "
       "offers L-Finish and L-Divert; the first lands in " (Active $- $omega)
       " and the second in " (Unloading $- $omega) ", from which " (Ref "lem-59")
       "(4) makes an L-Unload the only exit and " (Ref "cor-69") " supplies the equation. "
       "The iteration a landing L-Divert contributes is one of " $n "'s own, hence among "
       "the maps that accumulator withdraws. Where instead " (&= $r $u) ", the sequence "
       "ends with the transition still in flight and the first claim is all that is "
       "asserted."))
   (H4. "Progress" #:id "progress")
   (P "A guard that defers a provider's withdrawal until its dependents are gone delivers "
      (Ref "thm-70") " only if it eventually releases. One relation on the fibers of a "
      "registry carries the argument.")
   ((Definition #:id "def-72")
    "The " (Em "precedence relation") " on the names of a registry is"
    (MBL "(59)" (&:= (&prec $n $m) (&!= (&cap $p_n $d_m) $empty)))
    "so that " $n " may provide a key " $m " declares. It reads " $d " and " $p
    " alone, which by " (Ref "lem-59") "(5) come into existence with a fiber's entry and "
    "are never written again.")
   (P (Ref "thm-73") " and " (Ref "thm-80") " are established on the hypothesis that " $prec " is "
      "acyclic, which is an assumption and not something the definition delivers, "
      (&prec $n $n) " holding of a component that declares a key it provides itself. What "
      $prec " orders is the two fibers' activations and not their lifetimes: "
      (&prec $n $m) " says that " $n " has to become " $Active " before " $m
      " can, whereas that a provider outlives its consumer is " (Ref "thm-70")
      "(2), a theorem about the guarded calculus.")
   (P "A fiber's target view answers to the fiber that created it as well as to its "
      "providers. What a creator writes is " $tau_n ", through the primitive of "
      (Ref "def-52") ", and " $tau " is monotone by " (Ref "lem-59") "(5). A creator can "
      "therefore turn its child's target view at most once over that child's whole "
      "existence.")
   (P "Progress is a claim that some rule applies, so it is formulated over the rules a host "
      "must offer: L-Begin, L-Leave, L-Unload, the landing rules L-Iter and L-Finish, and "
      "L-Divert. It appeals to the aborting alternative of L-Divert nowhere, which "
      (Ref "extensions") " puts to use.")
   ((Theorem #:id "thm-73")
    (B "(Progress.)") " Assume " $prec " acyclic, " (&<= (app $len $e_n) $K)
    " for every " $n ", and the set " $N " of names the sequence ever holds ("
    (Ref "def-65") ") finite; and let every step apply a lifecycle rule. Write " (Sn $n)
    " for the number of steps acting on " $n " and"
    (MBL "(60)" (&:= (Vn $n) (&abs (cur0 (&: $t (&!= (_n^t $target)
                                                     (_^ $target $n (&+ $t $1))))))))
    "for the number of times its target view turns. Then"
    (Ol (Li (I "(No deadlock.)") " " (&neg (^t $quiet)) " implies that some lifecycle "
            "rule applies at " (^t $gamma) ";")
        (Li (I "(Termination.)") " "
            (&<= (Sn $n) (&i* (@+ $K $3) (@+ (Vn $n) $1)))
            ", and both " (Vn $n) " and " (sum $n (Sn $n)) " are finite."))
    "Consequently every maximal sequence of lifecycle steps ends in a quiescent state.")
   ((proof)
    (I "No deadlock.") " Let " (&neg (^t $quiet)) ", so some fiber " $n " satisfies "
    "neither clause of the " $quiet " of " (Ref "def-53") ". Reading Table 1 against the "
    "four kinds it can then be:"
    (Ul (Li (&= (_n^t $theta) $Inactive) " with " (&!= (_n^t $target) $bottom)
            ": L-Begin applies;")
        (Li (&= (_n^t $theta) (Reloading $- $- $omega_n)) " with "
            (&= (_n^t $target) $omega_n) ": whichever of L-Iter and L-Finish the value of "
            (app (_n^t $i) (^t $gamma)) " selects applies;")
        (Li (&= (_n^t $theta) (Reloading $- $- $omega_n)) " with "
            (&!= (_n^t $target) $omega_n) ": L-Divert applies, landing that iteration "
            "rather than aborting it;")
        (Li (&= (_n^t $theta) (Active $- $omega_n)) " with "
            (&!= (_n^t $target) $omega_n) ": L-Leave applies."))
    "Let no fiber be of any of these kinds, leaving some " $m_0 " with "
    (&= (_^ $theta $m_0 $t) (Unloading $- $-)) ". Construct " (&cm $m_0 $m_1 $..h)
    " as follows: given " $m_j " in " $Unloading ", either "
    (&neg (_^ $relied $m_j $t)) ", in which case L-Unload applies to " $m_j
    " and the construction stops, or there are " (&!= $m_j+1 $m_j) " and " $k_j " with "
    (_^ $installed $m_j+1 $t) " and " (&= (app (_^ $omega $m_j+1 $t) $k_j) $m_j)
    ". In the latter case"
    (MB (&sube (&in $k_j (&cap (_ $d $m_j+1) (Dom (_^ $sigma $m_j $t))))
              (&cap (_ $d $m_j+1) (_ $p $m_j))))
    "the second membership being " (Ref "thm-70") "(3) at the episode of " $m_j+1
    " that " $t " lies in, so that " (&prec $m_j $m_j+1) ". Moreover "
    (&!= (_^ $target $m_j+1 $t) (_^ $omega $m_j+1 $t)) ": an " $Unloading
    " fiber is outside the union defining " (_ $sigma $gamma) ", so " $k_j " at "
    (^t $gamma) " is unprovided or provided by a fiber other than " $m_j ". Were "
    $m_j+1 " in " $Active " or " $Reloading " it would then be of one of the four kinds "
    "excluded, so it is in " $Unloading " and the construction continues. The " $m_j
    " are " $prec "-increasing, hence distinct by acyclicity, and " (Dom (^t $F))
    " is finite, so the construction stops."
    (P (I "Termination.") " Two claims bound " (Sn $n) ".")
    (P "(A) Over a maximal interval on which " (_n^t $target) " is constant at "
       $omega^* ", at most " (&+ $K $3) " steps act on " $n ". Reading the " $theta_n
       " columns of Table 1, from " (Active $- $omega) " with " (&!= $omega $omega^*)
       " the fiber takes an L-Leave and an L-Unload and then, if " (&!= $omega^* $bottom)
       ", an L-Begin and at most " (&<= (app $len $e_n) $K) " landings; from "
       $Reloading " against an " (&!= $omega $omega^*) " it takes an L-Divert in place of "
       "the L-Leave, and from any other state a suffix of that sequence. No further "
       "L-Divert or L-Leave falls in the interval, the " $omega " that the L-Begin writes "
       "being " (&= (_n^t $target) $omega^*) " itself, and at " (Active $- $omega^*)
       " and at " $Inactive " with " (&= $omega^* $bottom) " no rule applies at all.")
    (P "(B) If " (&!= (_n^t $target) (_^ $target $n (&+ $t $1))) " and step " $t
       " acts on " $m ", then either " (&prec $m $n) " or step " $t " writes " $tau_n
       ". By " (Ref "def-53") " the value of " (_n $target) " is a function of " $tau_n
       ", of the lifecycle states, and of the domains of the providers' tables, never of "
       "a bound value; a provider satisfies " (&in $k (&cap (Dom $sigma_m) $d_n))
       " and hence " (&prec $m $n) ", and a table's domain changes only at a step acting "
       "on its own fiber by " (Ref "lem-59") "(1). Acyclicity gives " (&!= $m $n)
       " in the first case, and the monotonicity of " (Ref "lem-59") "(5) admits the "
       "second at one " $t " per fiber.")
    "By (A) the interval count bounds " (Sn $n) " as "
    (&<= (Sn $n) (&i* (@+ $K $3) (@+ (Vn $n) $1)))
    ", and by (B) each turn of " (_n $target) " either consumes a step of a fiber strictly "
    $prec "-below " $n " or is the one turn " $tau_n " affords, so "
    (&<= (Vn $n) (&+ $1 (sum (&prec $m $n) (Sn $m)))) ". Since " $prec
    " is acyclic and " $N " is finite, the recursion"
    (MB (&:= (Bn $n) (&i* (@+ $K $3)
                         (pare (&+ $2 (sum (&prec $m $n) (Bn $m)))))))
    "is well founded and defines " $B " with " (&<= (Sn $n) (Bn $n)) "; hence " (Vn $n)
    " is finite and " (&<= (sum $n (Sn $n)) (sum $n (Bn $n)))
    ". By (1) a sequence that cannot be extended is quiescent.")
   (P "Finiteness of " $N " is assumed rather than derived, and one condition on the "
      "components delivers it. The components a host holds are finitely many programs "
      "given before anything runs, so if no component can instantiate, however indirectly, "
      "a fiber of a component that instantiates one of its own, the instantiations form a "
      "tree of bounded depth, and " (&<= (app $len $e_n) $K) " bounds its branching. What "
      "the assumption rules out is a component that instantiates itself without bound.")
   (P "The target records the providing fiber rather than a boolean, and under the "
      "single-source discipline of O-Insert the two drive the same transitions, a key "
      "having one possible provider there. The view supplies the vocabulary of the results "
      "above, " (Ref "thm-70") " and " (Ref "thm-71") " both speaking of the resolution a "
      "fiber activated against, and it is what makes those results survive the scoped "
      "resolution of " (Ref "isolation-and-interception") ", under which one key resolves "
      "to different providers in different realms and the provisions no longer force the "
      "view. The implementation carries that scoping and holds the view in "
      (Code "fiber.committed") " (" (Ref "component-lifecycle") ").")
   (H4. "Confluence" #:id "confluence")
   (P "The results so far are about individual fibers. The property that characterizes the "
      "system as a whole is that its dynamic history leaves no trace: whatever sequence of "
      "activations and deactivations a running system has been through, the state it "
      "quiesces at is the one the same insertions and retirements would have produced had "
      "each component that ends up active been loaded once, in dependency order, and none "
      "ever unloaded. The lifecycle relation is confluent, and the normal form it converges "
      "on is the statically assembled one. This is the analogue, for dynamic composition, "
      "of the consistency with a from-scratch evaluation that change propagation "
      "establishes for incremental computation " (Cites "47") ".")
   (P "The claim is about " $--> " alone. Orchestration steps are inputs, and two sequences "
      "given different inputs land in different places for no interesting reason; what is "
      "at issue is whether the lifecycle rules, which are nondeterministic in which fiber "
      "steps next and in which exit a " $Reloading " fiber takes, can be made to disagree. "
      "Which fiber provides a key is not among the choices, a key having one possible "
      "provider (" (Ref "def-50") "), so the schedule picks orders and exits and nothing "
      "else.")
   (P "Three lemmas are needed first. The first fixes the set of fibers that end up "
      $Active " without reference to any sequence of steps, which is what makes it a "
      "function of the input rather than of the schedule.")
   ((Definition #:id "def-74")
    "A fiber is " (Em "supported") " at " $gamma " when it is not retired, the fiber "
    "instantiating it is supported, and every key it declares is provided by a supported "
    "fiber. The " (Em "support relation") " on " (Dom $F_γ) " is the union of the two "
    "relations those clauses read,"
    (MBL "(61)" (&:= (&lhd $m $n) (&disj (&prec $m $n) (&= (_n $pi) $m))))
    "and where it is well founded (" (Ref "lem-75") ") we write " $A " for the "
    (Em "support set") ", the fibers supported at " $gamma ":"
    (MBL "(62)" (&:= (&in $n $A)
                     (&conj (&neg $tau_n)
                            (@disj (&= (_n $pi) $root) (&in (_n $pi) $A))
                            (∀ (&in $k $d_n) (∃ (&in $m $A) (&in $k $p_m))))))
    "where " (&= (_n $pi) $root) " marks a fiber the orchestrator inserted and "
    (_n $pi) " otherwise the fiber whose activation instantiates " $n ". The clauses read "
    "no field but " (&cm $tau $pi $d $p) ". Both halves relate a fiber to one immediately "
    "below it, a parent rather than an ancestor and a direct provider rather than a "
    "transitive one, since that is what the clauses read; where the results below want an "
    "order they take the transitive closure, whose minimal elements, maximal elements, and "
    "linearizations are those of " $lhd ".")
   (P "The clauses refer to " $A " itself, so the definition is a recursion along " $lhd
      ", and it is the following that makes it one with a solution.")
   ((Lemma #:id "lem-75")
    (B "(Support is well founded.)") " Let " $prec " be acyclic and let " $gamma
    " be reached by a sequence of steps. Then " $lhd " is well founded, and " $A
    " is the one solution of " (Ref "def-74") ", a function of " (&cm $tau $pi $d)
    ", and " $p " alone.")
   ((proof)
    "Order the names of " (Dom $F_γ) " by the index of the O-Insert that introduced each, "
    "which " (Ref "def-58") " supplies by starting the sequence at an empty registry. The "
    "parent half of " $lhd " descends in that index: an O-Insert has "
    (&in $pi (Dom $F_γ)) " as a premise, so a parent pointer names a fiber introduced "
    "earlier, and iterating it reaches the whole ancestry of a name in finitely many steps. "
    "A cycle therefore has to use " $prec ", and since " $prec " is acyclic it has to mix "
    "the two, which needs some " $m " to declare a key that a fiber of " $m "'s own subtree "
    "may provide. Such a fiber is instantiated by an activation of " $m " or of one of "
    $m "'s descendants, hence at a step after the L-Begin of " $m "; that L-Begin has "
    (&models $gamma $d_m) " as a premise, so a fiber providing the key is " $Active
    " already before it, and clause (2) of " (Ref "def-63") " leaves the key no second "
    "possible provider. The fiber that would close the cycle is therefore never "
    "introduced, and the edge is absent from " (Dom $F_γ) ". A well-founded recursion has "
    "one solution, and the clauses read the four fields alone.")
   (P "The last clause reads " $p ", the keys a component may provide, whereas the target "
      "reads " (Dom (_ $sigma $gamma)) ", the keys its fibers have installed, and "
      (Ref "def-48") " relates the two by " (&sube (Dom $sigma_n) $p_n) " alone. The "
      "support set therefore over-approximates the " $Active " fibers in general, and the "
      "condition that closes the gap is the following.")
   ((Definition #:id "def-76")
    "A component " (tu0 $d $p $e) " is " (Em "total on its provision") " when an "
    "activation of it that finishes has installed every key of " $p ", so that "
    (&= (Dom $sigma_n) $p_n) " at every " $Active " fiber instantiating it.")
   (P "This is a condition on the components alone, mentioning no lifecycle state and no "
      "step, and independence (" (Ref "lem-66") ") already bounds how far it can fail: were "
      "a component to install a key only at context states another component's effects "
      "reach, its forward map would not commute with that component's, so the keys a fiber "
      "installs are fixed by its component rather than by the schedule. What totality adds "
      "is that the fixed set is all of " $p " rather than a proper subset of it.")
   ((Lemma #:id "lem-77")
    (B "(Support at quiescence.)") " Let " $prec " be acyclic, let "
    (app $quiet $gamma) ", and let every component of " $gamma " be total on its provision ("
    (Ref "def-76") "). Then the support set is the set of " $Active " fibers:"
    (MBL "(63)" (&= $A (cur0 (&: $n (&= $theta_n (Active $- $-)))))))
   ((proof)
    "Write " $A^ " for the right-hand side. The " $quiet " of " (Ref "def-53") " leaves "
    $Inactive " and " $Active " as the only states and reads"
    (MB (&<==> (&in $n $A^) (&!= (Named $target $n $gamma) $bottom)))
    "By " (Ref "def-53") " the right side holds exactly when " (&neg $tau_n)
    " and every " (&in $k $d_n) " lies in " (Dom (_ $sigma $gamma)) ", and "
    (&= (Dom (_ $sigma $gamma)) (Cup (&in $m $A^) $p_m)) " by " (Ref "def-76")
    ". The middle clause is the one the target no longer carries, and instantiation "
    "supplies it: a fiber with " (&!= (_n $pi) $root) " is instantiated only by an "
    "activation of " (_n $pi) ", and if " (&!in (_n $pi) $A^) " then " (_n $pi)
    " is not " $Active ", so its accumulator has run and retired " $n " by "
    (Ref "def-52") ", giving " $tau_n ". Hence " $A^ " satisfies the clauses of "
    (Ref "def-74") ", and " (Ref "lem-75") " gives them one solution, so "
    (&= $A $A^) ".")
   ((Lemma #:id "lem-78")
    (B "(Transposition.)") " Let " (^t $F) " be well formed and let steps " $t " and "
    (&+ $t $1) " act on distinct fibers " $m " and " $n "."
    (Ol (Li "If both apply an activation rule, namely L-Begin, L-Iter, or L-Finish, "
            (_m $e) " and " $e_n " are independent (" (Ref "def-65") "), and step "
            (&+ $t $1) " is applicable at " (^t $gamma) ", then step " $t " is applicable "
            "at the state step " (&+ $t $1) " produces from " (^t $gamma) ", and the two "
            "orders reach the same " (^ $gamma (&+ $t $2)) ".")
        (Li "If step " $t " applies an activation rule at " $m ", step " (&+ $t $1)
            " an orchestration rule at " $n ", and step " $t " does not instantiate " $n
            ", then the same holds of the two.")))
   ((proof)
    "For (1), by Table 1 the step of " $m " writes " $theta_m " and, within "
    (&in $Ψ^t (𝔐 (_m $e))) ", the tables at keys of " (&cup $d_m $p_m)
    ". It therefore leaves " $theta_n " and " (_n $i) " alone, and by clause (2) of "
    (Ref "def-42") " leaves the inverse and the continuation that " (_n $i)
    " yields alone as well, so only the premises of step " (&+ $t $1) " that mention "
    (_n $target) " remain to be checked. Its retirement half cannot fall, no activation "
    "rule writing a " $tau ". Its resolution half cannot move either: " (_n $target)
    " reads lifecycle states and table domains, of which " $Ψ^t " moves "
    (Dom $sigma_m) " alone (" (Ref "lem-59") "(1)); step " (&+ $t $1)
    " being applicable at " (^t $gamma) " puts every " (&in $k $d_n) " in "
    (Dom (^t $sigma)) ", and clause (2) of " (Ref "def-63") " makes the fiber providing "
    "such a " $k " the only one that can, so " (&!in $k $p_m) " and no domain at a key of "
    $d_n " moves. The same argument in the other direction leaves step " $t
    " applicable. Finally " (&in $Ψ^t (𝔐 (_m $e))) " and "
    (&in (^t+1 Ψ) (𝔐 $e_n)) " commute by clause (1) of " (Ref "def-42")
    ", and the two " $edit "s write control fields of distinct fibers, so the composite "
    "is the same in either order."
    (P "For (2), the orchestration step has " (&= (^t+1 Ψ) (Id Γ)) " by Table 1, so the "
       "two state maps commute outright, and its " (^t+1 $edit) " writes " $tau_n " or "
       (Dom $F_γ) " at " $n " alone, which the activation step neither reads nor writes: "
       "the premises of the latter read " (&cm $theta_m (_m $i) $tau_m) ", and "
       (_m $target) ", and an O-Insert of a fresh " $n " moves no target, a fresh fiber "
       "providing nothing, whereas an O-Retire or O-Remove of " $n " leaves "
       (_ $sigma $gamma) " where it was, " $n " being " $Inactive " in the one case and "
       "unaffected in its table in the other. So step " $t " remains applicable. "
       "Conversely each premise of the orchestration step is either read at " $n
       ", which step " $t " does not write, or is one of the two premises of O-Insert that "
       "a smaller registry only relaxes, whence its applicability at " (^t+1 $gamma)
       " gives its applicability at " (^t $gamma) "; here step " $t " not instantiating "
       $n " is what keeps " $n " present at " (^t $gamma) " where O-Retire and O-Remove "
       "require it."))
   ((Lemma #:id "lem-79")
    (B "(Deletion.)") " Let every component be total on its provision (" (Ref "def-76")
    "), let the sequence of steps reach a quiescent " (^T $gamma) ", let "
    (bra0 (&cm $b $u)) " be an episode of " $n " that closes, let no episode of any " $m
    " with " (&prec $n $m) " close in the sequence, and let no fiber " $n
    " instantiates during " (bra0 (&cm $b $u)) " have an episode. Write " $R
    " for the names those instantiations draw. Then deleting the steps that act on " $n
    " in " (bra0 (&cm $b $u)) ", together with every step acting on a name of " $R
    ", leaves a sequence of steps reaching a state " $simeq_K "-equal to " (^T $gamma)
    " and " $simeq "-equal to it outside " $R ".")
   ((proof)
    (I "The deleted steps leave the state where they found it.") " Let "
    (&< $t_1 $..c $t_l) " be the steps of " (bra0 (&cm $b $u)) " that act on fibers other "
    "than " $n ". " (Ref "cor-69") " reads"
    (MB (&simeq_K (^ $gamma (&+ $u $1)) (app Ψ-chain (^ $gamma $b))))
    "whose right side is what the surviving steps of " (bra0 (&cm $b $u))
    " produce on their own, " (&simeq_K (^ $gamma (&- $b $1)) (^ $gamma $b))
    " and their " $edit "s writing control fields of fibers other than " $n
    " that the deletion does not touch. By Table 1 the deleted steps of " $n
    " edit no field but " $theta_n ", which " (Ref "lem-59") "(4) restores to "
    $Inactive " at " $u " and which it held at " (^ $gamma (&- $b $1)) "."
    (P (I "An invariant carries the suffix.") " Write " (γ′^ $t) " for the state the "
       "surviving steps reach at the point corresponding to " $t ". We claim, for every "
       (&> $t $u) ", that " (&simeq_K (^t $gamma) (γ′^ $t)) ", that every name of " $R
       " is vestigial at " (^t $gamma) " and absent from " (γ′^ $t) ", and that the two "
       "states agree on every field of every name outside " $R ". At "
       (&= $t (&+ $u $1)) " this is the paragraph above together with " (Ref "def-52")
       ", which leaves each name of " $R " retired by the accumulator that ran at " $u
       ", " $Inactive " and holding an empty table, the fibers of " $R
       " having no episode by hypothesis. The induction step is " (Ref "lem-62")
       "(1) applied at each name of " $R " in turn: a step acting outside " $R
       " has the same premises at the two states, reaches states again " $simeq_K
       "-equal, and leaves the entries of " $R " vestigial. A step acting on a name of "
       $R " is one of the deleted ones, and " (Ref "lem-62") "(2) is why it has to be "
       "deleted rather than kept, an O-Retire or O-Remove of an absent name having no "
       "fiber to act on; by (1) again such a step moves no field outside " $R
       ", so dropping it preserves the invariant. Hence the final states are " $simeq_K
       "-equal, and equal outside " $R ".")
    (I "No surviving step loses a premise.") " A step acting on "
    (&!in $m (&cup $R (cur0 $n))) " reads " $n " only through "
    (Named $target $m $gamma) " or " (Named $relied $m $gamma) ". The first depends on "
    $n " when " $m " declares a key " $n " provides, hence " (&prec $n $m) ", and when "
    $n " instantiated " $m ", which puts " (&in $m $R) ". In the first case " $m
    "'s episode does not close, by hypothesis, so it is open at " (^T $gamma) ", where "
    $quiet " gives " (&= $omega_m (_^ $target $m $T)) " and " (Ref "lem-77")
    " puts its values among the " $Active " fibers, which " $n " is not; since a key has "
    "at most one possible provider, " $n " provided no key of " $d_m " at " $m
    "'s L-Begin either. The second reads " $n " only through the values of " $omega_n
    ", and deleting the episode can only make " $relied " false, which relaxes the guard "
    "on L-Unload rather than blocking it. What such a step reads of a name of " $R
    " is covered by the invariant.")
   ((Theorem #:id "thm-80")
    (B "(Confluence.)") " Let a sequence of steps reach a quiescent " (^T $gamma)
    ", let every component be total on its provision (" (Ref "def-76") "), and let " $A
    " be as in " (Ref "def-74") ". Then"
    (Ol (Li (I "(Canonical form.)") " " (^T $gamma) " is reached, up to the names whose "
            "entries the reduction withdraws, from " (^ $gamma $0) " by a sequence that "
            "takes the same orchestration steps in their original order, those at a fiber "
            "the orchestrator inserted preceding every lifecycle step and each of the rest "
            "following the step that instantiated the fiber it acts on, and that takes, for "
            "an enumeration " (&cm $n_1 $..h $n_k) " of " $A " linearizing " $lhd
            ", one episode of each " (_ $n $i) " in that order.")
        (Li (I "(Confluence.)") " Any two such sequences from " (^ $gamma $0)
            " taking the same orchestration steps reach states related, after a renaming "
            "as in " (Ref "lem-61") ", by the " $simeq " of " (Ref "def-58")
            " and hence by " $simeq_K ".")))
   ((proof)
    "For (1), the episodes of the sequence are of two kinds: those that close and those "
    "still open at " (^T $gamma) ", which by " (^T $quiet) " and " (Ref "lem-77")
    " are one episode of each fiber of " $A "."
    (P (I "Closing episodes go first, by induction on their number.") " At each stage pick "
       "a closing episode of a fiber " $n " that is " $lhd "-maximal among the fibers whose "
       "episodes still close; one exists by " (Ref "lem-75") " and the finiteness of " $N
       ". The three hypotheses of " (Ref "lem-79") " are then met. No " $m " with "
       (&prec $n $m) " has a closing episode, by maximality. And no fiber " $n
       " instantiates during " (bra0 (&cm $b $u)) " has an episode: such a fiber is "
       "retired by the accumulator that ran at " $u " (" (Ref "def-52") ") and by "
       (Ref "lem-59") "(5) stays retired, so its target view is " $bottom " and "
       (Ref "lem-77") " puts it outside " $A ", whence it has no episode open at "
       (^T $gamma) "; and " $lhd " relates it to " $n " through its parent pointer, so by "
       "maximality it has no closing one either. The lemma removes the episode, together "
       "with the steps of the names it instantiated, leaving " (^T $gamma) " where it was "
       "up to those names. The measure drops by one, so no closing episode remains.")
    (P (I "A fiber outside " $A " takes no lifecycle step.") " It has no open episode at "
       (^T $gamma) ", by " (Ref "lem-77") " and " (^T $quiet) ", and no closing one now "
       "remains, so it has no episode at all and is " $Inactive " throughout; L-Begin is "
       "the only rule that applies there, and applying it would open an episode.")
    (P (I "Orchestration steps go next.") " An orchestration step at a fiber the "
       "orchestrator inserted moves one place earlier past a lifecycle step of a different "
       "fiber by " (Ref "lem-78") "(2), which applies because a step of a fiber of " $A
       " instantiates no such name: instantiations draw fresh names, whereas the name here "
       "is one an O-Insert of the original sequence introduced. With a lifecycle step of "
       "the same fiber there is nothing to exchange, an O-Insert of " $n " already "
       "preceding every step of " $n " and an O-Retire or O-Remove of " $n " applying only "
       "outside " $A ", which takes no lifecycle step. Moving each to the front in turn "
       "preserves their relative order. An orchestration step at a fiber some activation "
       "instantiated cannot go to the front, its premises requiring that fiber to be "
       "present, so it stays where the instantiation put it; it acts outside " $A
       " by the paragraph above and therefore commutes with everything between it and the "
       "instantiation by the same clause of " (Ref "lem-78") ".")
    (P (I "Episodes are sorted and made contiguous, by induction on " (&abs $A) ".")
       " Let " $n_1 " be " $lhd "-minimal in " $A ". Then " (&= (_ $d $n_1) $empty)
       " and " (&= (_ $pi $n_1) $root) ", since " (Ref "def-74") " puts a provider of a key "
       "of " (_ $d $n_1) " and the fiber instantiating " $n_1 " in " $A " while " $lhd
       " puts both below " $n_1 ". So " (_ $target $n_1) " reads no field of another fiber "
       "and, no orchestration step remaining to write " (_ $tau $n_1) " and no fiber below "
       $n_1 " remaining to retire it, is constant. Every step acting on " $n_1 " is an "
       "activation step, no episode closing, and its remaining premises read "
       (_ $theta $n_1) " and " (_ $i $n_1) ", which by Table 1 only " $n_1 " writes; each "
       "is therefore applicable at every earlier state, and " (Ref "lem-78") " moves it one "
       "place earlier without moving the endpoint. Its independence hypothesis is met "
       "because no fiber entangled with " $n_1 " takes a step in the region "
       "crossed&mdash;" (&= (_ $d $n_1) $empty) " leaves " $n_1 " no provider, and a fiber "
       "declaring a key of " (_ $p $n_1) " has target " $bottom " until " $n_1 " is "
       $Active ", so its steps all follow the last step of " $n_1 "&mdash;and "
       (Ref "lem-66") " makes every other pair independent. The number of steps of other "
       "fibers preceding a step of " $n_1 " drops by one at each application, so the "
       "episode of " $n_1 " becomes an initial contiguous block. The argument repeats on "
       (&\\ $A (cur0 $n_1)) " over the suffix that follows the block, where " $n_1
       " is " $Active " throughout and takes no further step, so it too contributes a "
       "constant " $target "; the providers a later " $n_j " declares lie in earlier "
       "blocks and take no step in the suffix, so the entanglement argument above holds at "
       "every stage. The enumeration this produces linearizes " $lhd " by construction.")
    "For (2), both sequences reduce by (1) to a canonical one, and the two reductions run "
    "over the same " $A " up to a renaming. " (Ref "def-74") " reads " (&cm $tau $pi $d)
    ", and " $p ", of which the last three are written once with a fiber's entry ("
    (Ref "lem-59") "(5)), so what has to be seen is that the same names come into "
    "existence carrying the same " (&cm $d $p) ", and " $pi ", and that the same names are "
    "retired. Insertions the two sequences share by hypothesis. Instantiations they share "
    "as well: an activation of a fiber of " $A " instantiates, at each of its iterations, "
    "the component the iterator names there, which the interleaved steps hold "
    "fixed&mdash;clause (2) of " (Ref "def-42") " for a fiber not entangled with the "
    "activating one (" (Ref "lem-66") "), and " (Ref "lem-67") "(3) leaving an entangled "
    "fiber no " (&!= Ψ (Id Γ)) " while the activation runs&mdash;so the tree of "
    "instantiations below an " $A "-fiber is a function of that fiber's component; the "
    "names those instantiations draw are not shared, and it is here that "
    (Ref "lem-61") " is applied, matching the two trees by a bijection. And a retirement "
    "is either an orchestration step, shared, or the O-Retire an accumulator takes, which "
    "retires exactly the names the same activation instantiated. Two enumerations "
    "linearizing " $lhd " differ by transpositions of incomparable episodes; "
    (Ref "lem-78") " leaves each endpoint unchanged up to the " $simeq " of "
    (Ref "def-58") ", and " (Ref "lem-60") " carries the steps that follow across that "
    "relation, so the two canonical sequences agree. With the termination of "
    (Ref "thm-73") ", the lifecycle relation therefore has unique normal forms.")
   (P "The theorem is what licenses reasoning about a Cordis application as though it were "
      "statically assembled. An orchestrator that adds a component, removes it, replaces a "
      "provider, and undoes the replacement is guaranteed to arrive at the state it would "
      "have obtained by writing the final composition down at the outset, and a component "
      "author reasoning about which coeffects are in scope may reason about the quiescent "
      "state alone. It also delimits the guarantee: it speaks of the state, not of the "
      "emissions the system produced along the way, which is the distinction " (Ref "system-boundary") " "
      "draws between an acquisition, tracked inside the boundary, and an emission, which "
      "crosses it.")
   (H3. "Extensions" #:id "extensions")
   (P "We give four extensions of the calculus, each realized by the implementation of "
      (Ref "implementation-and-case-study") " and each leaving the results of " (Ref "metatheory") " intact.")
   (P (B "Asynchrony.") " The rules are synchronous: the state map " $Ψ^t " of a step ("
      (Ref "def-58") ") is applied whole at that step, and the environment moves only "
      "between one map and the next. In an asynchronous host the iterations and the "
      "inverses yield futures, so a map in flight runs to completion whether or not it is "
      "still wanted, and the aborting alternative of L-Divert is not one such a host can "
      "offer. Such a host is " (Em "inertial") ": of L-Divert it takes the landing "
      "alternative alone, and a fiber whose target view turns during an iteration "
      "deactivates after that iteration lands, from " $Unloading ", holding the inverse it "
      "produced. Inertia is therefore a restriction on which alternative of L-Divert a host "
      "may take; every result of " (Ref "metatheory") " quantifies over all sequences of "
      "steps and so covers the inertial ones, and " (Ref "thm-73") " appeals to the "
      "aborting alternative nowhere, so a host bound by inertia still quiesces. An inverse "
      "in flight calls for no counterpart of inertia: the rules never decline a "
      "deactivation, " $Unloading " being left by L-Unload alone with no premise on the "
      "target view, and a step of another fiber falling within the accumulator's "
      "application commutes with the inverses not yet applied, by the arguments "
      (Ref "thm-68") " rests on (" (Ref "def-65") ", " (Ref "lem-67") ", " (Ref "lem-66")
      "), so an application spread over an interval reaches the state the one-step "
      "application reaches, up to " $simeq_K ". A deactivation may also chain straight "
      "back into an activation: the accumulator runs whatever the target view has become, "
      "and from " $Inactive " an L-Begin may immediately follow, which is the mutual "
      "chaining of " (Code "reload") " and " (Code "unload") " in the implementation "
      "(" (Ref "component-lifecycle") ").")
   (P (B "Failure.") " The effects a component installs reach outside the context that "
      "tracks them, and a location they reach may refuse: a port already bound, a file "
      "that is not there, a peer that does not answer. Refine the iterator so that an "
      "iteration may " (Em "raise") " an error in place of yielding a triple, "
      (&-> Γ (appl $Either Ξ (&c* Γ (par0 Γ->Γ) (Maybe $I:fraktur))))
      " for a set " Ξ " of errors, the witness constraining the " $Right " case alone, a "
      "raise having nothing to undo. A raise exits " $Reloading " by the route of an "
      "aborting L-Divert whose premise on the target view is dropped, the iteration rather "
      "than the environment choosing the abort: the fiber routes into " $Unloading
      " with the accumulator built up to the failing iteration, arrives at " $Inactive
      " having installed nothing (" (Ref "cor-69") "), and the exit writes the error as an "
      (Em "outcome") " on the fiber. The outcome withholds re-entry: L-Begin is read as "
      "requiring an error-free fiber, so an effect function that raised is not retried "
      "against an unchanged environment, and " $quiet " admits a failed fiber whatever its "
      "target view; the failure likewise stays on the fiber rather than propagating to its "
      "parent, leaving siblings running. A retry is a revision: the reinserted fiber of the "
      "Configuration paragraph starts without an outcome. Preservation and recovery hold "
      "unchanged, a raise leaving by the same " $Unloading " route every deactivation "
      "takes. Confluence excludes failed fibers, and has to: whether an iteration raises "
      "depends on the state it meets, so one schedule may fail a fiber where another "
      "completes it, and the two quiescent states then differ in that fiber's lifecycle "
      "state and, by " (Ref "cor-69") ", in nothing else. The " (Code "FAILED")
      " state of the implementation carries this outcome (" (Ref "component-lifecycle") ").")
   (P (B "Isolation.") " " (Ref "components-and-fibers") " reads every key at one shared "
      "realm and names the relaxation a calculus carrying realms would make: provisions "
      "disjoint within a realm rather than outright, each declared key resolved against "
      "the realm of the fiber declaring it. For realms fixed at a fiber's insertion, the "
      "relaxed calculus is the present one read at a larger key set. Take the key set to "
      "be " (&c* $K $R) ", each pair " (tu0 $k $r) " carrying the value set " (V_ $k)
      " and the operations " (A_ $k) " of its underlying key, so that "
      (_ $simeq (tu0 $k $r)) " is " (_ $simeq $k) ", a key commutative in the sense of "
      (Ref "def-44") " is commutative at every realm, and the coeffect at a pair inherits "
      "the witness of its underlying key (" (Ref "def-46") "). A fiber inserted under a "
      "realm table " $rho " then declares and provides pairs, a key " $k " of its "
      "interface standing for " (tu0 $k (app $rho $k)) "; the last premise of O-Insert, "
      "read at pairs, is disjointness within a realm, two fibers providing one key in "
      "different realms provide different pairs, and the one shared realm is the diagonal "
      (tu0 $k $k) ", a key outside " (Dom $rho) " resolving to its own realm ("
      (Ref "def-24") "). Keys are as atomic to the rules as names: no rule computes one, "
      "inspects its structure, or relates two of them by anything but equality, so the "
      "rules and the results of " (Ref "metatheory") " apply at " (&c* $K $R)
      " as they stand. The reading stops at " $isolate " itself (" (Ref "def-25")
      "), which reassigns " $rho " on a running context: under the pairing a reassignment "
      "moves a declaration from one pair to another, and " $d_n " and " $p_n
      " are written once with a fiber's entry (" (Ref "lem-59") "(5)), so a fiber whose "
      "realm turns at runtime is one whose interface has changed, a revision the "
      "Configuration paragraph carries. Interception (" (Ref "def-26") ") calls for no "
      "extension: metadata adjusts how a binding is used rather than what a key resolves "
      "to, is consulted when the binding is accessed, and is discarded with the context "
      "that carries it, so no premise reads it and no field of a fiber holds it.")
   (P (B "Configuration.") " A component of the implementation takes a configuration, and "
      "instantiation binds the payload into the effect function the fiber runs (Section "
      "5.1.3). The calculus therefore carries configuration inside " $e ": one such "
      "component bound to two payloads is two components of " (Ref "def-48")
      ", differing in their effect functions. The declarative layer of " (Ref "declarative-configuration") " "
      "further lets the orchestrator revise a running fiber, replacing its configuration, "
      "reassigning its realms, or disabling and later re-enabling it. Each revision is a "
      "composite of the rules: disabling is an O-Retire, and every other revision retires "
      "the fiber, lets the lifecycle rules deactivate it, removes the entry, children "
      "before parent as O-Remove requires, and reinserts the fiber at the same name, with "
      "the new effect function, the new realm pairs, or, at a re-enablement, the component "
      "unchanged; the name may be reissued, no stale committed view naming a removed fiber "
      "(" (Ref "preservation") "). Dependents follow unprompted: the guard on L-Unload "
      "orders the withdrawal after the deactivations it causes, and the target-view "
      "comparison reactivates each dependent once the reinserted fiber provides the keys "
      "again. Re-enablement takes the composite rather than a rule writing " $tau
      " back to " $bottom ", for two reasons: " (Ref "thm-80") " rests on a fiber an "
      "accumulator retires staying retired (" (Ref "lem-59") "(5)), and " (Ref "def-53")
      " reads no parent pointer, so a fiber un-retired after the accumulator of the fiber "
      "that instantiated it has run would activate with its creator gone. The "
      "implementation keeps the same division: re-enabling an entry instantiates a fresh "
      "fiber, the entry being the identity that survives revision and the fiber the "
      "identity of one enablement. The composite is held to its endpoint rather than to "
      "its steps: by " (Ref "thm-80") " the system quiesces where a load of the revised "
      "configuration from scratch would have left it, and that endpoint is what the "
      "loader's shorter routes answer to, a new payload handed to a component that reloads "
      "only on a material change, a realm moved without reloading its provider (Section "
      "5.2.1).")
   (H2. "Implementation and Case Study" #:id "implementation-and-case-study")
   (P "This section presents " (I "Cordis") ", which realizes the formal models of "
      (Ref "revertible-effects-and-reactive-coeffects") " as a practical programming "
      "abstraction. Cordis is a " (Em "meta-framework") " of spatiotemporal composability: "
      "unlike application frameworks that target a specific domain (e.g., web routing, ORM, "
      "UI rendering), it prescribes no concrete scenario; its sole responsibility is to "
      "supply universal dynamic composition semantics. The implementation is layered into "
      "three tiers: (1) the " (Em "core library") " (" (Ref "core-library") ") implements "
      "the effect and coeffect systems directly; (2) the " (Em "component loader") " ("
      (Ref "component-loader") ") extends the core with configuration reconciliation and "
      "hot module replacement; and (3) application frameworks such as " (I "Koishi") " ("
      (Ref "case-study-koishi") ") build domain-specific functionality on top of the former "
      "two tiers.")
   (H3. "Core Library" #:id "core-library")
   (P "Table 2 summarizes the correspondence between theoretical constructs and their "
      "runtime counterparts. In particular, we use the runtime names introduced below "
      "throughout this section, reserving the theoretical symbols for the formal "
      "correspondence. We also write " (Code "@@name") " for a framework-internal symbol "
      "key, so the brackets in " (Code "ctx[@@store]") " denote symbol-keyed access to an "
      "opaque slot on the context, rather than indexing into a string-keyed map.")
   (RTable
    (Tr #:attr* '((style "border-bottom: 1px solid"))
        (Th #:attr* '((style "text-align: left")) "Theory ("
            (Ref "revertible-effects-and-reactive-coeffects") ", "
            (Ref "a-calculus-of-dynamic-composition") ")")
        (Th #:attr* '((style "text-align: left")) "Implementation"))
    (R2 Γ_∞ (Span (Code "ctx") ", the first-class context"))
    (R2 (&in $gamma Γ) "the context tree together with everything the running system has touched")
    (R2 (&cm $𝔈_Γ $𝔍_Γ) "Effect callback returning / yielding inverses")
    (R2 (Effect $e) (Code "ctx.effect(callback)"))
    (R2 (&cm Σ Σ^iso Σ^inter)
        (Span (Code "ctx[@@store]") ", " (Code "ctx[@@isolate]") ", " (Code "ctx[@@intercept]")))
    (R2 (&cm (app $get $k) (appl $set $k $v))
        (Span (Code "ctx.get(key)") ", " (Code "ctx.set(key, value)")))
    (R2 (appl $isolate $k $r) (Code "ctx.isolate(key, realm)"))
    (R2 (appl $intercept $k $nu) (Code "ctx.intercept(key, metadata)"))
    (R2 #:top? #t (Fib $d $p $e $pi $sigma $tau $theta)
        (Span (Code "fiber") ", the instantiation of a component in " $ℭ_Γ))
    (R2 (Dom $F_γ) (Span "enumerated through " (Code "ctx.registry")))
    (R2 (&: $n $N:fraktur) (Code "fiber.uid"))
    (R2 (&: $d $𝔇_Γ) (Code "fiber.inject"))
    (R2 (&: $p $𝔓_Γ) (Span "the component's " (Code "provide")))
    (R2 (&: $e (_^ $I:fraktur Γ (&cup $d $p))) (Code "fiber.apply"))
    (R2 (&: $pi $N:fraktur)
        (Span (Code "fiber.parent.fiber.uid") ", the fiber owning the context it was "
              "instantiated on"))
    (R2 (Span "derived realization (" (Ref "def-23") ")")
        (Span (Code "fiber.ctx") ", the child context the fiber runs in"))
    (R2 (Span $theta " (" (Ref "def-49") ")")
        (Span (Code "fiber.state") ", the lifecycle state, whose " (Code "LOADING") " is "
              $Reloading " and whose " (Code "FAILED") " carries the error outcome of "
              (Ref "extensions")))
    (R2 (Span $recover ", accumulator " $g) (Span (Code "fiber.dispose") ", the accumulator"))
    (R2 (Span $omega " (" (Ref "def-49") ")")
        (Span (Code "fiber.committed") ", the committed view"))
    (R2 (app (_ $provider $k) $gamma)
        (Span "an " (Code "Impl") " whose provider fiber is " (Code "ACTIVE")))
    (R2 (appl $target $gamma $n)
        (Span (Code "fiber.target") ", recomputed by " (Code "refresh") " (" (AlgRef 5)
              "), where " $bottom " is " (Code "INACTIVE")))
    (R2 (Span (Sans "Future") ", inertia (" (Ref "extensions") ")")
        (Span (Code "fiber.inertia") ", the handle of the transition in flight"))
    (R2 #:top? #t (Span "O-Insert, O-Retire (" (Ref "def-52") ")")
        (Span (Code "ctx.use") " and the inverse of its " (Code "callback") " (" (AlgRef 4)
              ")"))
    (R2 "O-Remove" (Span "the fiber dropped from its runtime, with " (Code "uid") " cleared"))
    (R2 "L-Begin, L-Iter, L-Finish" (Span (Code "execute") "'s iteration loop (" (AlgRef 1) ")"))
    (R2 "L-Divert"
        (Span "the " (Code "guard") " failing at an iteration boundary (" (AlgRef 1) "), or "
              (Code "reload") " chaining into " (Code "unload")))
    (R2 "L-Leave" (Span (Code "refresh") " marking the fiber " (Code "UNLOADING") " (Line 10)"))
    (R2 "L-Unload" (Span (Code "unload") " and its inertial chaining (" (AlgRef 5) ")"))
    (R2 "guard on L-Unload" (Span (Code "unload") " awaiting the notified dependents (Line 25)"))
    (R2 (Span "failure (" (Ref "extensions") ")")
        (Span "the error recorded on the fiber, with its " (Code "target") " set to " $bottom)))
   (FigCaption "Table 2 | Theory-to-implementation correspondence")
   (P "The remainder of this section builds the core library from the bottom up. "
      (Ref "effect-tracking") " realizes revertible effects, the sole primitive through which "
      "a context is mutated; " (Ref "coeffect-operations") " realizes reactive coeffects over "
      "it; " (Ref "component-lifecycle") " composes both into the component lifecycle; and "
      (Ref "context-access") " exposes the context-level operations built on them.")
   (H4. "Effect Tracking" #:id "effect-tracking")
   (P "This section realizes revertible effects (" (Ref "revertible-effects") "). Every "
      "context mutation in Cordis flows through a single primitive, " (Code "ctx.effect")
      ": coeffect provision, component instantiation, and every other context-mutating "
      "operation reduces to a " (Code "ctx.effect") " call, so any operation performed "
      "through the context is automatically tracked and reverted upon component unloading. "
      "Operationally, " (Code "ctx.effect") " is the realization of " $effect^iter_Γ " ("
      (Ref "def-18") "): it takes a callback of type " $𝔍_Γ " and lifts it to "
      (_ $I:fraktur ∂Γ) ", yielding a dispose closure that, when invoked, reverts the "
      "effect. Cordis accepts both " $𝔈_Γ " and " $𝔍_Γ " through this one operation (ad-hoc "
      "polymorphism); we take the iterator form as representative, since a plain effect "
      "function is the degenerate iterator that yields a single inverse. What the operation "
      "does not check is the witness that " $𝔈*_Γ " carries: the callback supplies an "
      "inverse, and that the inverse reverts the effect it accompanies is an obligation on "
      "the component author rather than a property the runtime verifies. " (Ref "thm-68")
      " is where the calculus appeals to it, and " (Ref "system-boundary") " is where the obligation is "
      "delimited. The witness of a coeffect (" (Ref "def-46") ") is unchecked in the same "
      "way: that the operations published at a key commute is an obligation on the "
      "component providing it, discharged by the representation choice of "
      (Ref "coeffect-commutativity") ".")
   (P (AlgRef 1) " shows the construction of " (Code "ctx.effect") ". We write "
      (&compose $f $g) " for the disposer that runs " $f " after " $g ", and " (Code "id")
      " for the no-op; prepending each new inverse therefore yields LIFO recovery.")
   (Algorithm 1 "Effect tracking"
    (Ln 1 0 (Kw "async function") " execute(callback, guard)")
    (Ln 2 1 "iter &larr; callback()")
    (Ln 3 1 "inverse &larr; id")
    (Ln 4 1 (Kw "while") " guard()")
    (Ln 5 2 "(value, done) &larr; " (Kw "await") " iter.next()")
    (Ln 6 2 (Kw "if") " value " (Kw "then") " inverse &larr; value &#8728; inverse")
    (Ln 7 2 (Kw "if") " done " (Kw "then break"))
    (Ln 8 1 (Kw "return") " inverse")
    (Ln 9 0 (Kw "function") " effect(ctx, callback)")
    (Ln 10 1 "armed &larr; true")
    (Ln 11 1 "task &larr; execute(callback, () &#8614; armed)")
    (Ln 12 1 (Kw "async function") " dispose()")
    (Ln 13 2 (Kw "if not") " armed " (Kw "then return"))
    (Ln 14 2 "armed &larr; false")
    (Ln 15 2 "recover &larr; " (Kw "await") " task")
    (Ln 16 2 "recover()")
    (Ln 17 1 "ctx.dispose &larr; dispose &#8728; ctx.dispose")
    (Ln 18 1 (Kw "return") " dispose"))
   (P "The engine " (Code "execute") " drives the callback as an effect iterator ("
      $𝔍_Γ ", " (Ref "def-17") ") and folds the inverse yielded at each step into a single "
      "composite. Before each step it consults a caller-supplied " (Code "guard") "; once "
      "the guard trips, iteration stops and only the inverses accumulated so far remain. "
      "This is the step-boundary interruption of " (Ref "lifecycle") ": the "
      (Maybe $I:fraktur) " continuation is realized by the iterator's " (Code "done")
      " flag together with " (Code "guard") ".")
   (P (Code "ctx.effect") " is a thin wrapper over " (Code "execute") " that adds two "
      "things. First, self-disposal: the guard reports the " (Code "armed") " flag, and the "
      "returned " (Code "dispose") " flips " (Code "armed") " to false, which simultaneously "
      "halts any in-flight iteration and makes recovery fire at most once. Firing twice "
      "would apply an inverse at a state no application of the effect produced, where "
      "nothing holds it to reverting anything. Second, parent composition: "
      (Code "dispose") " is prepended to the enclosing context's accumulated inverse "
      (Code "ctx.dispose") ", so a child effect's inverse is itself an effect on the "
      "parent, which is the recursive structure of " ∂²Γ ". The component level ("
      (Ref "component-lifecycle") ") reuses the same " (Code "execute") " with a guard that "
      "tests the stability of " (Code "fiber.target") " instead of " (Code "armed") ".")
   (H4. "Coeffect Operations" #:id "coeffect-operations")
   (P "This section realizes reactive coeffects (" (Ref "reactive-coeffects") "). All "
      "coeffect operations act on three symbol-keyed slots that each context carries:"
      (Ul (Li (Code "@@store") ": the value store "
              (&: $sigma (&p-> (@: $r $R) (_ $V:script $r)))
              " from realm symbols to typed values;")
          (Li (Code "@@isolate") ": the realm table " (&: $rho (appl (Mi "Map") $K $R))
              " from coeffect keys to realm symbols;")
          (Li (Code "@@intercept") ": the interception table "
              (&: $iota (&-> (@: $k $K) (M_ $k)))
              " assigning each key its metadata.")))
   (P "The first two compose into the two-layer resolution "
      (&-> $k (app $rho $k) (app $sigma (app $rho $k))) ": " (Code "ctx.get(key)") " ("
      (AlgRef 2) ") reads the realm symbol " (app $rho $k) " from " (Code "@@isolate")
      ", then the bound value " (app $sigma (app $rho $k)) " from " (Code "@@store")
      ". The " $rho " indirection lets isolation redirect a key to an independent binding, "
      "whereas " (Code "@@intercept") " is consulted only when a binding is accessed, "
      "adjusting how it is used rather than what it resolves to. We realize these "
      "operations in two parts: (1) " (Em "provision and notification") ", which install or "
      "withdraw bindings and propagate the change to dependents; and (2) "
      (Em "isolation and interception") ", which reshape how a key resolves.")
   (P (B "Provision and notification.") " Since " (appl $set $k $v) " has type "
      (_ $E:fraktur Σ) " (" (Ref "revertible-effects") "), coeffect provision is a "
      (Code "ctx.effect") " call and inherits its automatic tracking and recovery. "
      (AlgRef 2) " implements " (Code "ctx.set(key, value)") ", the concrete "
      (appl $set $k $v) ": the callback binds a value into the store under the realm symbol "
      (app $rho $k) ", and the returned dispose function removes it. Both installation and "
      "removal invoke " (Code "notify") " to propagate the change to dependent components.")
   (Algorithm 2 "Coeffect operations"
    (Ln 1 0 (Kw "function") " get(ctx, key)")
    (Ln 2 1 "realm &larr; ctx[" (Code "@@isolate") "][key] " (Cmt (app $rho $k)))
    (Ln 3 1 (Kw "return") " ctx[" (Code "@@store") "][realm] " (Cmt (app $sigma (app $rho $k))))
    (Ln 4 0 (Kw "function") " set(ctx, key, value)")
    (Ln 5 1 (Kw "function") " callback()")
    (Ln 6 2 "realm &larr; ctx[" (Code "@@isolate") "][key] " (Cmt (app $rho $k)))
    (Ln 7 2 "ctx[" (Code "@@store") "][realm] &larr; value "
        (Cmt (Upd $sigma (app $rho $k) $v)))
    (Ln 8 2 "notify(ctx, [key])")
    (Ln 9 2 (Kw "return function") "()")
    (Ln 10 3 (Kw "delete") " ctx[" (Code "@@store") "][realm] "
        (Cmt (&\\ $sigma (app $rho $k))))
    (Ln 11 3 "notify(ctx, [key])")
    (Ln 12 1 (Kw "return") " ctx.effect(callback)"))
   (P (AlgRef 3) " propagates each binding change to dependents by testing, for each live "
      "fiber, whether a changed key appears in its " (Code "fiber.inject") " and resolves to "
      "the same realm; if so, it calls " (Code "refresh") " (" (Ref "component-lifecycle")
      ") to re-evaluate that fiber against the new state, and it returns the fibers it "
      "re-evaluated so that a caller can wait for them. This is the reactive classification "
      "of " (Ref "def-22") ": a change that flips satisfaction activates or deactivates the "
      "fiber, and " (Code "refresh") "'s idempotence renders a neutral change harmless. The "
      "interaction of this re-evaluation with diverse control flows is developed in "
      (Ref "component-lifecycle") ".")
   (Algorithm 3 "Reactive notification"
    (Ln 1 0 (Kw "function") " notify(ctx, keys)")
    (Ln 2 1 "affected &larr; &empty;")
    (Ln 3 1 (Kw "for") " fiber " (Kw "in") " all_fibers " (Kw "do"))
    (Ln 4 2 (Kw "for") " key " (Kw "in") " keys " (Kw "do"))
    (Ln 5 3 (Kw "if") " key &isin; fiber.inject " (Kw "and") " fiber.ctx["
        (Code "@@isolate") "][key] = ctx[" (Code "@@isolate") "][key] " (Kw "then"))
    (Ln 6 4 "refresh(fiber)")
    (Ln 7 4 "affected &larr; affected &cup; {fiber}")
    (Ln 8 4 (Kw "break"))
    (Ln 9 1 (Kw "return") " affected"))
   (P "A binding counts as available to a dependent only while the fiber that installed it "
      "is " (Code "ACTIVE") ", so " (Code "refresh") " resolves each declared key against an "
      "active provider rather than against the store alone. This is the "
      (Em "provided by") " relation of " (Ref "def-53") ", and it is what makes a withdrawal "
      "visible to dependents one step before it happens: a provider that has entered "
      (Code "UNLOADING") " has stopped providing, so its dependents recompute an "
      "unsatisfied target view and begin their own teardown while its bindings are all "
      "still in place.")
   (P (B "Isolation and interception.") " The two operations do structurally the same "
      "thing: each derives a child context that adjusts one inherited table for "
      (Code "key") ", leaving the parent untouched, so recovery is implicit: discarding the "
      "child context suffices, with no explicit inverse to run. "
      (Code "ctx.isolate(key, realm)") " overrides the realm mapping " $rho " with "
      (Code "realm") ", or a freshly generated symbol by default (realizing " $isolate ", "
      (Ref "def-25") "), so two contexts that assign different symbols to the same key "
      "resolve to independent bindings. " (Code "ctx.intercept(key, metadata)")
      " merges " (Code "metadata") " into the interception table " $iota " (realizing "
      $intercept ", " (Ref "def-27") "): following that definition, the new metadata is "
      "combined with whatever the context already carries for " (Code "key")
      " and takes priority over it.")
   (H4. "Component Lifecycle" #:id "component-lifecycle")
   (P "A component is instantiated as a " (Em "fiber") " by " (Code "ctx.use") ". This "
      "section gives the fiber (introduced in " (Ref "core-library") ") operational meaning "
      "as the inertial state machine of " (Ref "extensions") ". Two fields drive the "
      "algorithm below: " (Code "fiber.parent") ", the parent context of "
      (Code "fiber.ctx") " that forms the component hierarchy (the recursive structure of "
      Γ_∞ ", " (Ref "unified-context") "), and " (Code "fiber.inertia") ", a handle to the "
      "in-flight asynchronous transition (or null if idle).")
   (P (AlgRef 4) " shows component instantiation. A " (Em "component") " pairs a coeffect "
      "specification " (Code "component.inject") " (" $d ") with an effect function "
      (Code "component.apply") "; instantiation binds the component's " (Code "config")
      " into " (Code "fiber.apply") " (Line 9), the config-applied effect function (" $e
      ") that the lifecycle then runs. The " (Code "callback") " function (Line 2) is the "
      "effect tracked in the " (Em "parent") " fiber: when executed, it initiates the "
      "child's lifecycle by calling " (Code "refresh") " (" (AlgRef 5) "); when reverted, "
      "it forces the child's target to " $bottom " and triggers " (Code "unload")
      ". This is the instantiation primitive of " (Ref "def-52") ", with "
      (Code "callback") " as its O-Insert and the closure " (Code "callback")
      " returns as its O-Retire: an instantiation is an ordinary tracked effect of the "
      "parent, so unloading a parent cascades to its children.")
   (Algorithm 4 "Component instantiation"
    (Ln 1 0 (Kw "function") " use(ctx, component, config)")
    (Ln 2 1 (Kw "function") " callback()")
    (Ln 3 2 "refresh(fiber)")
    (Ln 4 2 (Kw "return function") "()")
    (Ln 5 3 "fiber.target &larr; &perp;")
    (Ln 6 3 "unload(fiber)")
    (Ln 7 1 "fiber &larr; Fiber(parent: ctx, inject: component.inject)")
    (Ln 8 1 "fiber.ctx &larr; ctx[fiber &#8614; fiber]")
    (Ln 9 1 "fiber.apply &larr; () &#8614; component.apply(fiber.ctx, config)")
    (Ln 10 1 "ctx.effect(callback)")
    (Ln 11 1 (Kw "return") " fiber"))
   (P (AlgRef 5) " realizes the inertial state machine of " (Ref "extensions")
      ", in which " (Code "reload") " and " (Code "unload") " are inertial: once entered, a "
      "transition runs to completion before the system responds to a target-state change. "
      "It uses two auxiliary lookups over the coeffect store: " (Code "resolve(inject)")
      " returns the bindings the declared keys currently resolve to, and "
      (Code "provided(fiber)") " returns the keys whose binding this fiber installed. The "
      (Code "refresh") " function recomputes " (Code "fiber.target") " from the coeffect "
      "store and, if the fiber is not already in a transition, initiates either a "
      (Code "reload") " or " (Code "unload") " task" (Sup "2") ". The " (Code "reload")
      " function records the current target and executes the component's effect function "
      (Code "apply") ". Upon completion, it checks whether the target still matches: if so, "
      "the fiber enters " (Code "ACTIVE") "; if not (regardless of whether the new target "
      "is " $bottom " or a different set of providers), it chains into " (Code "unload")
      ". Symmetrically, " (Code "unload") " reverts all tracked effects in LIFO order and "
      "then either enters " (Code "INACTIVE") " or chains into " (Code "reload") ". This "
      "mutual recursion implements the inertial property: once a transition begins, it "
      "completes before any new transition can start.")
   (Algorithm 5 "Component lifecycle"
    (Ln 1 0 (Kw "function") " refresh(fiber)")
    (Ln 2 1 "target &larr; " (appl $target $gamma $n))
    (Ln 3 1 (Kw "if") " target = fiber.target " (Kw "then return"))
    (Ln 4 1 "fiber.target &larr; target")
    (Ln 5 1 (Kw "if") " fiber.inertia " (Kw "then return"))
    (Ln 6 1 (Kw "if") " target &ne; &perp; " (Kw "then"))
    (Ln 7 2 "fiber.state &larr; " (Code "LOADING"))
    (Ln 8 2 "fiber.inertia &larr; create_task(reload(fiber))")
    (Ln 9 1 (Kw "else"))
    (Ln 10 2 "fiber.state &larr; " (Code "UNLOADING") " "
        (Cmt (I "out of service before any inverse is scheduled")))
    (Ln 11 2 "fiber.inertia &larr; create_task(unload(fiber))")
    (Ln 12 0 (Kw "async function") " reload(fiber)")
    (Ln 13 1 "target" (Sub "0") " &larr; fiber.target")
    (Ln 14 1 "fiber.committed &larr; resolve(fiber.inject) " (Cmt (I "commit the view")))
    (Ln 15 1 "recover &larr; " (Kw "await") " execute(fiber.apply, () &#8614; fiber.target = target"
        (Sub "0") ")")
    (Ln 16 1 "fiber.dispose &larr; recover &#8728; fiber.dispose")
    (Ln 17 1 (Kw "if") " fiber.target = target" (Sub "0") " " (Kw "then"))
    (Ln 18 2 "fiber.state &larr; " (Code "ACTIVE"))
    (Ln 19 2 "notify(fiber.ctx, provided(fiber))")
    (Ln 20 2 "fiber.inertia &larr; null")
    (Ln 21 1 (Kw "else"))
    (Ln 22 2 "fiber.state &larr; " (Code "UNLOADING"))
    (Ln 23 2 "fiber.inertia &larr; create_task(unload(fiber))")
    (Ln 24 0 (Kw "async function") " unload(fiber)")
    (Ln 25 1 (Kw "await") " all(notify(fiber.ctx, provided(fiber)).map(f &#8614; f.await())) "
        (Cmt (I "drain dependents")))
    (Ln 26 1 (Kw "await") " fiber.dispose()")
    (Ln 27 1 "fiber.dispose &larr; id")
    (Ln 28 1 "fiber.committed &larr; &perp;")
    (Ln 29 1 (Kw "if") " fiber.target = &perp; " (Kw "then"))
    (Ln 30 2 "fiber.state &larr; " (Code "INACTIVE"))
    (Ln 31 2 "fiber.inertia &larr; null")
    (Ln 32 1 (Kw "else"))
    (Ln 33 2 "fiber.state &larr; " (Code "LOADING"))
    (Ln 34 2 "fiber.inertia &larr; create_task(reload(fiber))"))
   (P (Small (Sup "2") (Code "create_task") " schedules an async function to run "
             "concurrently and returns a handle to it (stored in " (Code "fiber.inertia")
             "). We write it explicitly for language independence: with eager scheduling "
             "(e.g., TypeScript promises), the call is implicit and the returned promise is "
             "the handle, whereas with lazy scheduling (e.g., Python coroutines, Rust "
             "futures) the host must spawn the task for it to progress."))
   (P (Code "fiber.target") " is computed by resolving each declared key against the "
      "current coeffect store and tupling the " (Code "uid") " of the fiber that provides "
      "it, so it is a digest of " (appl $target $gamma $n) " (" (Ref "def-53") "). "
      "Identifying a binding by its provider rather than by its value is what makes a "
      "single comparison against the recorded target sufficient: a " (Code "uid")
      " is drawn fresh and never reused, so a provider that is replaced cannot be mistaken "
      "for the one it replaced, even when the two provide equal values. Since "
      (Code "notify") " (" (Ref "coeffect-operations") ") recomputes the target on every "
      "coeffect change, a fiber reloads precisely when one of its declared keys comes to be "
      "provided by a different fiber. A provider that overwrites its own binding in place is "
      "therefore not observed; a component that wants its replacement to propagate "
      "withdraws the binding and installs it afresh.")
   (P "The algorithm operates at two complementary levels. At the " (Em "transition")
      " level, " (Code "reload") " and " (Code "unload") " check the target at completion, "
      "enabling inertial chaining across transitions. At the " (Em "iteration")
      " level within each transition, the effect execution (" (AlgRef 1) ") checks the "
      "target at each iteration boundary, enabling partial rollback within a single "
      "transition. These two mechanisms correspond to the inter-transition chaining of "
      (Ref "extensions") " and the intra-transition staleness check that " (Ref "thm-71")
      " rests on.")
   (P "Three lines carry the coeffect ordering of " (Ref "thm-70") ", and where each of "
      "them sits is what makes the ordering hold. " (Code "reload") " commits the resolved "
      "view at Line 14 and " (Code "unload") " discards it only after every inverse has run, "
      "so a fiber reads the same bindings for as long as it is loaded, its own teardown "
      "included. " (Code "refresh") " marks the fiber " (Code "UNLOADING") " at Line 10 "
      "before the transition task is created, which is the L-Leave step: the fiber stops "
      "providing, and the dependents recompute against that before any of its inverses is "
      "scheduled. " (Code "unload") " then waits at Line 25 for each notified dependent to "
      "reach " (Code "INACTIVE") ", which is the guard on L-Unload; " (Code "notify")
      " admits a dependent only when its declared key resolves to the same realm symbol as "
      "the provider's, which is the runtime form of the guard's demand that the dependent "
      "see the key " (Em "from this fiber") " rather than merely declare it. The wait sits "
      "ahead of the whole recovery rather than inside one of the inverses being waited on, "
      "since " (Code "fiber.dispose") " initiates a fiber's effects concurrently and a wait "
      "placed within one of them would leave the rest unordered. Termination follows "
      (Ref "thm-73") ": a fiber only ever waits on dependents that have already stopped "
      "being satisfiable, and a dependent that is itself a provider waits the same way for "
      "its own, so the provider graph is traversed on demand rather than analyzed in "
      "advance.")
   (H4. "Context Access" #:id "context-access")
   (P "The coeffect operations of " (Ref "coeffect-operations") " form a "
      (Em "reflective") " API: a coeffect is written with " (Code "ctx.set(key, value)")
      " and read with " (Code "ctx.get(key)") ", both keyed by name. Cordis layers a "
      "second, more native way to extend and consume the context on top of this reflective "
      "API: " (Em "property access") ". A component can access a coeffect as the property "
      (Code "ctx[key]") ", as if it were native structure of the context, rather than "
      "through a method call. In TypeScript, Cordis realizes this with a " (Code "Proxy")
      " whose " (Code "get") " trap mediates every property access. " (AlgRef 6) " shows "
      "how a context resolves such an access to a coeffect, atop the primitive "
      (Code "get") " of " (Ref "coeffect-operations") ".")
   (Algorithm 6 "Proxy-mediated context access"
    (Ln 1 0 (Kw "function") " resolve(ctx, key)")
    (Ln 2 1 "fiber &larr; ctx.fiber")
    (Ln 3 1 (Kw "repeat"))
    (Ln 4 2 (Kw "if") " key &isin; fiber.committed " (Kw "then return")
        " fiber.committed[key]")
    (Ln 5 2 (Kw "if") " key &isin; fiber.inject " (Kw "then throw") " "
        (Code "INACTIVE_ACCESS"))
    (Ln 6 2 (Kw "if") " fiber = root " (Kw "then throw") " " (Code "UNDECLARED_ACCESS"))
    (Ln 7 2 "fiber &larr; fiber.parent.fiber"))
   (P (AlgRef 6) " walks the fiber chain upward from the accessing context: at the first "
      "fiber whose committed view binds " (Code "key") ", the access is authorized and that "
      "binding is returned; if the walk reaches a fiber that declares " (Code "key")
      " without having committed it, the fiber is not loaded and the access fails; and if "
      "it reaches the root without any declaration, the access is rejected as undeclared. "
      "This is where the proxy differs from the bare " (Code "ctx.get") ": "
      (Code "ctx.get(key)") " is a lookup against the store that returns the bound value or "
      "nothing and never fails, whereas the proxy resolves against the accessing fiber's "
      "own view and enforces the coeffect specification " $d " at the point of use. Reading "
      "the view rather than the store is also what " (Ref "thm-70") " rests on, since it is "
      "what keeps a dependency readable to a component whose teardown was triggered by that "
      "dependency going away.")
   (P "This rejection is a " (Em "runtime") " check performed at the point of access. "
      "Because a component's coeffect specification " $d " is declared statically, the "
      "same violation is in principle detectable at compile time, by resolving each "
      (Code "ctx[key]") " against the declared " $d " before execution; " (Ref "language-independence-and-selection") " "
      "discusses how a host language's type-level dependency declarations and compile-time "
      "metaprogramming can carry out exactly this mediation.")
   (H3. "Component Loader" #:id "component-loader")
   (P "The core library equips " (Em "component developers") " with imperative primitives "
      "for dynamic composition, such as " (Code "ctx.effect") ", " (Code "ctx.use") ", and "
      (Code "ctx.set") ". A separate concern arises for " (Em "application orchestrators")
      ", who assemble pre-existing components into a running system and adjust the "
      "composition over its lifetime. The " (Em "component loader") " addresses this "
      "concern by introducing a declarative configuration layer: the orchestrator specifies "
      "the desired composition as a persistent data structure, and the loader translates "
      "changes to this specification into the corresponding imperative fiber operations.")
   (H4. "Declarative Configuration" #:id "declarative-configuration")
   (P (Ref "a-calculus-of-dynamic-composition") " decomposes a running system into fibers, "
      "each an instantiation of one component. Everything an instantiation needs can be "
      "declared, so an orchestrator can describe a whole system as a "
      (Em "declarative configuration") ": a persistent record that the loader realizes as "
      "fibers and keeps in step with them.")
   (P (B "Entries.") " A configuration consists of " (Em "entries") ". Each entry specifies "
      "a fiber and manages it, and the binding runs in both directions: the loader responds "
      "to a change in an entry's fields by adjusting the fiber, and a component that revises "
      "its own configuration or disables itself has the change written back to its entry.")
   ((Definition #:id "def-81")
    "An " (Em "entry") " declares a single fiber, recording:"
    (Ul (Li (Code "id") "&mdash;a stable identifier, used as the reconciliation key when its "
            "group's child list changes;")
        (Li (Code "url") "&mdash;the URL of the component module to instantiate;")
        (Li (Code "isolate") "&mdash;an isolation annotation applied to the entry's context;")
        (Li (Code "intercept") "&mdash;an interception annotation applied to the entry's "
            "context;")
        (Li (Code "config") "&mdash;the configuration bound into the component to form its "
            "effect function " (Code "apply") ";")
        (Li (Code "disabled") "&mdash;whether the entry is administratively turned off.")))
   (P "An entry can serve as a faithful specification because what supports a fiber is "
      "exactly what an entry records. The support set of " (Ref "def-74") " reads "
      (&cm $tau $pi $d) ", and " $p " and nothing else, and an entry gives all four: "
      (Code "disabled") " gives " $tau ", the entry's parent in the tree gives " $pi
      ", and " (Code "url") " selects the component which declares " $d " and " $p
      ". The fields the support set leaves unread are the fiber's runtime state, which an "
      "instantiation does not need either, and " (Ref "lem-77") " identifies the support set "
      "with the " $Active " fibers of a quiescent state (" (Ref "def-53") ") as far as each "
      "component installs every key it declares (" (Ref "def-76") ").")
   (P "These entries form a " (Em "configuration tree") " that is the authoritative record "
      "of what the system loads. An entry may be a leaf mapping to a single fiber, or its "
      "component may in turn load further components, making the entry a branch node. "
      "Cordis provides components for such grouped and nested loading: "
      (Code "@cordisjs/group") " takes a list of child entries as its configuration and "
      "loads them as a subgroup, and " (Code "@cordisjs/include") " loads an external "
      "configuration file (YAML or JSON) and grafts its entries in as a nested subtree. Both "
      "are ordinary components resting on the instantiation primitive of " (Ref "def-52")
      " (" (AlgRef 4) "), so a nested tree stays within the calculus and the results below "
      "hold of it.")
   (P (B "Reconciliation.") " When an entry's record changes, the loader reconciles "
      "incrementally rather than tearing the fiber down and rebuilding it wholesale. "
      "Reconciling this way is sound for reasons the metatheory supplies."
      (Ul (Li (Ref "thm-80") " makes the quiescent state a function of the final "
              "configuration alone: whatever instantiations and retirements the loader "
              "performs on the way, and in whatever order, the system quiesces where a load "
              "of the final configuration from scratch would have left it. Which components "
              "end up loaded is read off the declarations only as far as each of them "
              "installs every key it declares (" (Ref "def-76") "); a component that declares "
              "a key and installs it under some configurations alone is one the loader can "
              "still reconcile, but the set of loaded components then answers to those "
              "configurations as well.")
          (Li (Ref "thm-73") " proves that the system does quiesce, so a reconciliation is "
              "complete once its instantiations and retirements have been issued.")
          (Li (Ref "cor-69") " puts a departing fiber's contribution to the state at "
              "nothing, so rebuilding one entry withdraws what its fiber installed and leaves "
              "the fibers around it as they were.")
          (Li (Ref "thm-70") " lets the entries be instantiated together, with no load order "
              "for the orchestrator to arrange: a fiber whose declared keys are not yet "
              "provided waits at its L-Begin, and one whose provider leaves is deactivated "
              "ahead of it. A dependency therefore constrains when a fiber activates rather "
              "than when its module is fetched and evaluated, so the loader loads modules "
              "concurrently, where bringing up a large configuration spends its time.")))
   (P "On top of the fiber that an entry declares, the loader dispatches on which of the "
      "entry's fields changed and applies the least disruptive operation for each."
      (Ul (Li (Code "id") ", " (Code "url") "&mdash;rebuilds the entry, since its identity or "
              "its component has changed;")
          (Li (Code "isolate") "&mdash;reassigns the entry's realms (" (AlgRef 7) ");")
          (Li (Code "intercept") "&mdash;updated in place, as interception metadata is "
              "consulted at read time and needs no reload;")
          (Li (Code "config") "&mdash;handed to the component, which decides how to apply the "
              "new payload, typically by diffing it against the previous one and reloading "
              "only on a material change. In particular, an " (Code "@cordisjs/group")
              " entry's " (Code "config") " is its list of child entries, so it applies the "
              "update as a keyed diff over child " (Code "id") "s, creating, removing, or "
              "updating each child; since updating a surviving child re-enters this same "
              "per-field dispatch, group reconciliation and entry update recurse together "
              "down the tree;")
          (Li (Code "disabled") "&mdash;unloads the fiber when set and reloads it when "
              "cleared.")))
   (P (B "Managed realms.") " Isolation in the core derives a child context overriding the "
      "realm table " $rho " at one key (" (Ref "coeffect-operations") "), which suffices "
      "while the context tree stands still. An entry may be moved between groups at "
      "runtime, so the loader manages realms of its own, and the " $isolate " field selects "
      "between two scoping rules per key. A value of " (Code "true") " selects a "
      (Em "local") " realm, private to the entry and tagged by its " (Code "id")
      ", which the entry carries with it wherever it moves; a string selects a "
      (Em "global") " realm shared by every entry naming that string, so moving such an "
      "entry changes which entries it shares a binding with rather than which realm it "
      "belongs to. A realm is discarded once no entry names it.")
   (P "Reassigning an entry's realms turns on which keys changed realm, whether the entry is "
      "itself the provider at a changed key, and which dependents to notify. The middle "
      "question is the hard one, since a realm symbol may be shared by several fibers of "
      "which only one is the provider. The loader answers it with " (Em "delimiters")
      ": one symbol " $delta_k " per key, under which each context stores a tag of its own. "
      "A delimiter is written on a context and inherited by its descendants, so the entry's "
      "tag and the provider's agree exactly when the two were derived within one " $isolate
      " scope for " $k ", which is the case in which the binding at " $k " is the entry's "
      "own and has to move with it.")
   (Algorithm 7 "Isolation realm reassignment"
    (Ln 1 0 (Kw "function") " patch_isolation(entry, " $rho^ ")")
    (Ln 2 1 $rho " &larr; entry.ctx[" (Code "@@isolate") "]")
    (Ln 3 1 "store &larr; entry.ctx[" (Code "@@store") "]")
    (Ln 4 1 Δ " &larr; " (Set-of $k (&!= (app $rho $k) (app $rho^ $k))) " "
        (Cmt (I "keys whose realm changes")))
    (Ln 5 1 (Kw "for") " " $k " " (Kw "in") " " Δ " " (Kw "do"))
    (Ln 6 2 "entry.ctx[" $delta_k "] &larr; fresh tag")
    (Ln 7 2 "diff[" $k "] &larr; (" (app $rho $k) ", " (app $rho^ $k) ", entry.ctx["
        $delta_k "], store[" (app $rho $k) "].fiber.ctx[" $delta_k "])")
    (Ln 8 1 "entry.ctx[" (Code "@@isolate") "] &larr; " $rho^)
    (Ln 9 1 "reload(entry.fiber)")
    (Ln 10 1 (Kw "for") " " $k " " (Kw "in") " " Δ " " (Kw "do"))
    (Ln 11 2 (tu0 $s_1 $s_2 $d_1 $d_2) " &larr; diff[" $k "]")
    (Ln 12 2 (Kw "if") " " (&= $d_1 $d_2) " " (Kw "and") " store[" $s_1 "] "
        (Kw "and not") " store[" $s_2 "] " (Kw "then") " "
        (Cmt (I "the binding is the entry's own")))
    (Ln 13 3 "store[" $s_2 "] &larr; store[" $s_1 "]")
    (Ln 14 3 (Kw "delete") " store[" $s_1 "]")
    (Ln 15 1 (Kw "function") " affected(fiber, " $k ")")
    (Ln 16 2 (tu0 $s_1 $s_2 $d_1 $d_2) " &larr; diff[" $k "]")
    (Ln 17 2 (Kw "return") " fiber.ctx[" (Code "@@isolate") "][" $k "] &isin; "
        (cur0 (&cm $s_1 $s_2)) " " (Kw "and") " (fiber.ctx[" $delta_k "] = " $d_1 ") &ne; "
        (@= $d_2 $d_1))
    (Ln 18 1 "notify(entry.ctx, " Δ ", affected) "
        (Cmt (I "in place of the realm test of " (AlgRef 3)))))
   (P "The test turns on one property of delimiters. The tag under " $delta_k " is written "
      "on the entry's context and inherited by every context derived from it, and it is "
      "drawn afresh at each reassignment, so for a context " $gamma^
      (MBL "(64)" (&<==> (&= (: $gamma^ (bra0 $delta_k)) $d_1)
                         (: $gamma^ (Mtext "&nbsp;is derived from the entry's context")))))
   (P "Write " (app $own $gamma^) " for that condition, of which " (&= $d_2 $d_1)
      " is the instance at the provider. The reassignment moves the contexts satisfying "
      $own " from " $s_1 " to " $s_2 " and leaves the others where they are, and by the "
      "loop above it moves the binding to " $s_2 " exactly when the provider satisfies "
      $own ". A dependent sees the binding while its own realm at " $k " is the realm the "
      "binding sits in. Where " $own " agrees on the dependent and the provider, both move "
      "or neither does, so the dependent sees the binding afterwards exactly when it saw it "
      "before. Where " $own " separates them, one side moves and the other stays, so the "
      "dependent gains or loses the binding. The inequality is that separation, and the "
      "membership test drops the dependents resolving " $k " in neither realm, which no part "
      "of the move reaches.")
   (H4. "Hot Module Replacement" #:id "hot-module-replacement")
   (P "Hot module replacement (HMR) applies the revertible-effect pattern at the "
      (Em "module") " level: when source files change, typically during development, the "
      "system replaces the affected modules in-place without restarting the process. "
      "Because a fiber already bounds all of its component's effects and coeffects, a module "
      "that is itself a component can be replaced through fiber operations alone: disposing "
      "the old fiber recovers everything the component installed, and a new fiber "
      "instantiated from the reloaded module reinstalls it. HMR therefore needs no "
      "developer-annotated acceptance boundaries, as opposed to Webpack " (Cites "48") " or Vite " (Cites "49") " "
      "HMR.")
   (P "The " (Code "@cordisjs/hmr") " component provides the HMR " (Em "engine")
      ", which operates in three phases.")
   (P (B "Phase 1: Module classification.") " The engine takes two inputs: the "
      (Em "stashed") " set (file URLs whose contents have changed since the last reload) and "
      "the " (Em "externals") " set (modules that cannot be hot-replaced and instead trigger "
      "a full restart). Writing " (Code "get_imports(url)") " for the modules that "
      (Code "url") " directly imports, it classifies the changes' dependency subgraph, "
      "marking each module " (Code "accepted") " or " (Code "declined") ":")
   (Algorithm 8 "Module classification"
    (Ln 1 0 (Kw "function") " classify(stashed, externals)")
    (Ln 2 1 "accepted &larr; stashed")
    (Ln 3 1 "declined &larr; externals")
    (Ln 4 1 "pending &larr; &empty;")
    (Ln 5 1 (Kw "for") " url " (Kw "in") " stashed " (Kw "do"))
    (Ln 6 2 "pending &larr; pending &cup; (get_imports(url) &setminus; (accepted &cup; declined))")
    (Ln 7 1 (Kw "repeat"))
    (Ln 8 2 "progress &larr; false")
    (Ln 9 2 (Kw "for") " url " (Kw "in") " pending " (Kw "do"))
    (Ln 10 3 (Kw "if") " get_imports(url) &cap; accepted &ne; &empty; " (Kw "then"))
    (Ln 11 4 "accepted &larr; accepted &cup; {url}")
    (Ln 12 4 "pending &larr; pending &setminus; {url}")
    (Ln 13 4 "progress &larr; true")
    (Ln 14 3 (Kw "else if") " get_imports(url) &sube; declined " (Kw "then"))
    (Ln 15 4 "declined &larr; declined &cup; {url}")
    (Ln 16 4 "pending &larr; pending &setminus; {url}")
    (Ln 17 4 "progress &larr; true")
    (Ln 18 3 (Kw "else"))
    (Ln 19 4 "pending &larr; pending &cup; (get_imports(url) &setminus; (accepted &cup; declined))")
    (Ln 20 1 (Kw "until not") " progress")
    (Ln 21 1 "declined &larr; declined &cup; pending")
    (Ln 22 1 (Kw "return") " (accepted, declined)"))
   (P "Seeded with the imports of the stashed files, the fixed point accepts a module once "
      "one of its imports is accepted and declines one once all of its imports are "
      "declined; any module left undecided, caught in an import cycle, defaults to declined.")
   (P (B "Phase 2: Stale-entry detection.") " Using " (Code "accepted") " and "
      (Code "declined") ", the engine then filters the component entries down to the "
      (Em "stale") " ones, whose dependency tree reaches a changed module. It walks each "
      "entry's tree with " (Code "get_dependencies") ", which collects the transitive "
      "imports of a module while respecting " (Code "declined") " as a boundary:")
   (Algorithm 9 "Stale-entry detection"
    (Ln 1 0 (Kw "function") " get_dependencies(root, declined)")
    (Ln 2 1 "deps &larr; &empty;")
    (Ln 3 1 (Kw "function") " traverse(url)")
    (Ln 4 2 (Kw "if") " url &isin; deps " (Kw "or") " url &isin; declined " (Kw "then return"))
    (Ln 5 2 "deps &larr; deps &cup; {url}")
    (Ln 6 2 (Kw "for") " child " (Kw "in") " get_imports(url) " (Kw "do") " traverse(child)")
    (Ln 7 1 "traverse(root)")
    (Ln 8 1 (Kw "return") " deps")
    (Ln 9 0 (Kw "function") " detect(entries, accepted, declined)")
    (Ln 10 1 "stale_entries &larr; &empty;")
    (Ln 11 1 (Kw "for") " entry " (Kw "in") " entries " (Kw "do"))
    (Ln 12 2 "tree &larr; get_dependencies(entry.url, declined)")
    (Ln 13 2 (Kw "if") " tree &cap; accepted &ne; &empty; " (Kw "then"))
    (Ln 14 3 "accepted &larr; accepted &cup; tree")
    (Ln 15 3 "stale_entries &larr; stale_entries &cup; {entry}")
    (Ln 16 1 (Kw "return") " stale_entries"))
   (P "An entry is stale exactly when its tree intersects " (Code "accepted")
      "; that tree is then folded into " (Code "accepted") ", so every stale module along "
      "it is invalidated in the next phase.")
   (P (B "Phase 3: Transactional reload.") " Finally, the engine reloads the stale entries. "
      "It invalidates the accepted modules' caches" (Sup "3") ", backing up each removed "
      "module to enable rollback, then re-imports each stale entry's component module by "
      "its " (Code "url") " and swaps in a fresh fiber:")
   (Algorithm 10 "Transactional module reload"
    (Ln 1 0 (Kw "function") " reload(ctx, accepted, stale_entries)")
    (Ln 2 1 "backup &larr; invalidate_caches(accepted)")
    (Ln 3 1 (Kw "try"))
    (Ln 4 2 (Kw "for") " entry " (Kw "in") " stale_entries " (Kw "do"))
    (Ln 5 3 "entry.fiber.dispose()")
    (Ln 6 3 "entry.fiber &larr; ctx.use(import(entry.url), entry.config)")
    (Ln 7 1 (Kw "catch") " error")
    (Ln 8 2 "restore_caches(backup)")
    (Ln 9 2 (Kw "for") " entry " (Kw "in") " stale_entries " (Kw "do"))
    (Ln 10 3 "entry.fiber.dispose()")
    (Ln 11 3 "entry.fiber &larr; ctx.use(backup[entry.url], entry.config)")
    (Ln 12 2 (Kw "throw") " error"))
   (P "The transactional guarantee ensures that the system never enters a half-reloaded "
      "state: if any module fails to import (e.g., due to a syntax error), the caches are "
      "restored and every stale entry is rebuilt from " (Code "backup[entry.url]")
      ", the previous component whose cache was just restored, undoing the swaps already "
      "made.")
   (P (Small (Sup "3") "On Node.js, this means clearing the caches of both the ES module and "
             "CommonJS module systems, since a module imported through the ES loader can "
             "appear in both."))
   (H3. "Case Study: Koishi" #:id "case-study-koishi")
   (P "Koishi is an open-source chatbot application framework built on Cordis" (Sup "4")
      ". Over four years of development, it has accumulated over 4000 community-contributed "
      "plugins" (Sup "5") ", ranging from instant-messaging (IM) adapters and database "
      "drivers to administrative consoles and end-user features. Its scale and diversity "
      "make it a representative validation of Cordis's dynamic composability in a "
      "production setting.")
   (P (Small (Sup "4") "Koishi currently uses Cordis v3. This paper presents Cordis v4, which "
             "refines the effect and coeffect semantics and redesigns the loader; the core "
             "compositional model is shared across both versions."))
   (P (Small (Sup "5") "Koishi uses the term " (I "plugin") " for the concept this paper "
             "formalizes as " (I "component") "."))
   (P (B "Expressiveness and generality of the meta-framework.") " Koishi runs as a "
      "server-side bot whose every feature is realized as a plugin over the context "
      "primitives of " (Ref "core-library") "; Koishi itself contributes only the "
      "chatbot-domain vocabulary. The same model reappears in a wholly different runtime: "
      "Koishi's web console is a second, independent Cordis application whose plugins "
      "compose the primitives of the browser and its user interface rather than those of "
      "the server. The disparate settings above establish two properties of the model of "
      (Ref "revertible-effects-and-reactive-coeffects") ". (1) It is expressive: its "
      "primitives suffice to carry a complete production system, the host framework "
      "supplying only domain vocabulary. (2) It is general: it fixes how effects and "
      "coeffects compose while leaving their meaning to each application, and so "
      "presupposes neither a particular domain nor a particular runtime.")
   (P (B "Temporal composability without cognitive overhead.") " The plugin systems "
      "surveyed in " (Ref "plugin-systems") " cannot unload an individual extension's "
      "effects without restarting the extension host. Koishi routinely performs this "
      "operation: an orchestrator disables a plugin from the console and its effects are "
      "reverted in place; during development, the HMR engine re-applies edited plugins on "
      "save while preserving cache state and live connections elsewhere in the system. "
      "Cordis makes such removal not merely possible but effortless for the plugin author. "
      "Because effects performed through the context are tracked and their inverses "
      "composed automatically (" (Ref "revertible-effects") "), even an inexperienced author "
      "obtains ordered cleanup for a plugin's context-mediated effects without writing an "
      "uninstall path. This achieves the locality of concern whose absence "
      (Ref "plugin-systems") " identifies: correctness that would otherwise rest on each "
      "author's diligence is instead discharged once, by the abstraction.")
   (P (B "Spatial composability across an open ecosystem.") " In contrast to the plugin "
      "systems of " (Ref "plugin-systems") ", where inter-plugin dependencies are largely "
      "absent, Koishi's ecosystem exhibits a genuine dependency topology: IM adapters provide "
      "access to each messaging platform, database drivers provide persistent storage, and "
      "functional plugins declare these as coeffects and access them. Reconfiguring a "
      "provider at runtime, such as switching the storage backend or reconnecting an "
      "adapter, reactivates only the dependents whose resolved dependency changed ("
      (Ref "reactive-coeffects") "); a plugin whose dependency is unavailable stays inactive "
      "until it appears, without erroring. What the case study substantiates is that this "
      "composition holds across independently authored code: a plugin and its dependencies "
      "are typically written by different authors who coordinate on nothing beyond the "
      "coeffect that connects them, so reactive coeffects keep the assembly consistent "
      "across an open ecosystem of independent contributors.")
   (P (B "Threats to validity.") " The evidence here is drawn from a single ecosystem in a "
      "single host language, so it cannot separate the merits of the paradigm from those of "
      "its TypeScript realization or of Koishi's particular domain, and it is observational "
      "rather than a controlled comparison against an alternative architecture. What the "
      "case study establishes is thus an existence-and-adoption result rather than a "
      "quantitative one; measuring the abstraction's overhead and its effect on developer "
      "productivity against a baseline remains future work.")
   (H2. "Discussion" #:id "discussion")
   (P "The formal model and implementation presented in the preceding sections introduce a "
      "programming paradigm for dynamic composability. This section examines how the "
      "paradigm extends to broader engineering concerns, and discusses the design tensions "
      "and open problems.")
   (H3. "System Boundary" #:id "system-boundary")
   (P "Every effect in " (Ref "revertible-effects") " carries an inverse, and what that "
      "inverse amounts to is settled by the " (Em "system boundary") ". The boundary divides "
      "the environment a system runs against into two parts. (1) A location lies "
      (Em "inside") " when the system is able to modify it exclusively and to restore the "
      "state before that modification, so an operation on it is tracked in " Γ " and can be "
      "reverted later. (2) A location lies " (Em "outside") " when either ability fails, so "
      "an operation on it acts as " (Id Γ) " and is therefore neither tracked nor reverted. "
      "This section develops the properties of this boundary and their consequences for "
      "recovery.")
   (P (B "Boundaries from coeffects.") " A coeffect moves the boundary by reifying an "
      "external location: it confines every access to that location to a set of operations "
      "it provides, each of which it can supply an inverse for, so operations that acted as "
      (Id Γ) " come to be tracked in " Γ " and reverted. The boundary is therefore drawn per "
      "location rather than per medium, since both aforementioned abilities are properties "
      "of a location, and reification changes how a location is accessed while leaving its "
      "medium as it was. For example, a memory region lies inside when the system alone "
      "writes it, and outside when other processes write it too; a file lies inside when "
      "only the system can reach it, as with a scratch file under a private path, and "
      "outside when it is a path other programs read or write. Moving the boundary is itself "
      "a trade-off, between whether the environment provides revertible semantics for a "
      "location and what supplying those semantics costs on every access. We take up the "
      "co-design this suggests in " (Ref "co-design-with-languages-and-operating-systems") ".")
   (P (B "Acquisition and emission.") " An operation that reaches outside the boundary "
      "generally proceeds in two stages. (1) In the " (Em "acquisition") " stage, the "
      "operation obtains access and installs a record inside the boundary: " (Code "open")
      " installs a descriptor that " (Code "close") " removes, " (Code "malloc")
      " reserves a block that " (Code "free") " releases, " (Code "fork") " starts a child "
      "process that " (Code "kill") " terminates. The record itself is part of the coeffect "
      "that reifies the location, e.g. an entry in a map it keeps, and installing that entry "
      "is a revertible effect. That record is at the same time the " (Em "channel")
      " along which data can leave. (2) In the " (Em "emission") " stage, the operation "
      "pushes data through that channel, as with the bytes a " (Code "write") " hands to the "
      "file or the datagram a " (Code "send") " puts on the wire, and the push acts as "
      (Id Γ) ", leaving the data where other parties may read and write it. The two stages "
      "therefore fall on opposite sides of the boundary: the acquisition stays inside it, "
      "whereas the emission crosses to the outside.")
   (P (B "Withholding and compensation.") " A system that must nonetheless recover from an "
      "emission has two approaches available. One is to withhold an emission until the state "
      "that produced it is certain to persist, which is the " (Em "output commit problem")
      " of rollback-recovery " (Cites "50") ". The other is " (Em "compensation") " " (Cites "51") ": an action that "
      "restores the state up to an equivalence the application supplies, coarser than the "
      $simeq " of " (Ref "def-33") ", as in deleting a file that was created or refunding a "
      "charge that was made. Such actions compose in the same LIFO order as inverses do, so "
      "the composition of " (Ref "revertible-effects") " transfers to them. The metatheory "
      "does not: the commutation of " (Ref "def-65") " is proved against " $simeq
      " and has to be re-established against the coarser one.")
   (H3. "Service Multiplexing" #:id "service-multiplexing")
   (P "Dynamic component platforms such as OSGi " (Cites "52") " organize composition around "
      (Em "services") ": units of functionality that a provider publishes under an interface "
      "and a consumer binds to. The Cordis coeffect model echoes this notion, with a service "
      "corresponding to the interface behind a key. Components that " (Code "provide")
      " a service are its " (Em "providers") ", and components that " (Code "inject")
      " a service are its " (Em "consumers") ". A single service may be implemented by "
      "multiple providers, and this multiplicity can be realized in two forms. (1) "
      (Em "Exclusive binding") ": several implementations share one interface but at most "
      "one is bound at a time; the orchestrator selects which implementation is bound, and "
      "switching between them requires unloading one provider and loading another, "
      "momentarily perturbing every consumer's dependency. (2) " (Em "Service broker")
      ": a central service that acts as the entrypoint for the interface is injected by both "
      "the backing providers and the consumers, so that multiple providers coexist and the "
      "broker dispatches each request among them. Compared to exclusive binding, the broker "
      "absorbs this perturbation: updating a backing provider leaves the broker in place, so "
      "consumers see no change to their dependency and no reload is triggered.")
   (P "The service broker underlies three capabilities: load balancing, rolling updates, and "
      "cross-process invocation.")
   (P (B "Load balancing.") " When several providers coexist, the broker distributes requests "
      "among them according to a configurable policy (e.g., round-robin, least-loaded, "
      "latency-weighted) or an explicit target named by the consumer. Because providers are "
      "ordinary components, they can be added or removed to scale capacity up or down; each "
      "provider registers with the broker through a revertible effect, so unloading it "
      "reverts the registration and drops it from the broker's routing set automatically.")
   (P (B "Rolling updates.") " Upgrading a service implementation at runtime reduces to a "
      "controlled provider transition " (Cites "53" ", " "54") ". To carry out the transition, the new provider "
      "is loaded as an additional fiber and registers with the broker; once it becomes "
      (Code "ACTIVE") ", traffic is gradually shifted from the old providers to the new one "
      "(e.g., by adjusting selection weights), and the old providers are unloaded once they "
      "no longer carry in-flight requests. This provider transition turns what is "
      "traditionally an infrastructure-level operation (e.g., container orchestration, "
      "blue-green deployment) into an application-level composition pattern.")
   (P (B "Cross-process invocation.") " The service broker can also be applied across "
      "process boundaries " (Cites "55") ". Each process hosts its own Cordis context with local "
      "providers; a coordinating component links them, treating each as a remote provider. "
      "Cross-process service access is mediated by an RPC mechanism that preserves the "
      "interface, making the distribution transparent to consumers. One caveat is that a "
      "cross-process call incurs latency and may fail mid-flight, so exposing it "
      "synchronously would block the caller. An interface intended to be exposed across "
      "processes must therefore be designed against an asynchronous contract.")
   (H3. "Access Control and Sandboxing" #:id "access-control-and-sandboxing")
   (P "Given an application assembled from independent components, securing the application "
      "calls for two complementary mechanisms: (1) constraining what dependencies a "
      "component may access, and (2) sandboxing untrusted code from the host environment. "
      "Cordis supports the first through dependency declarations and interception; the "
      "second requires an external sandbox.")
   (P (B "Capability-based access control.") " The dependency access mechanism ("
      (Ref "context-access") ") already constitutes a form of access control over "
      "proxy-mediated properties: a component can only access dependencies it has declared; "
      "an undeclared access raises an error. This is structurally similar to "
      "capability-based security " (Cites "56" "&ndash;" "58") ", where authority is conferred by possession of "
      "a reference rather than by ambient authority. The " (Code "inject") " declaration acts "
      "as a capability request, and the context proxy acts as a capability mediator. Since "
      "these requests are declared statically, the complete set of proxy-mediated "
      "capabilities a component requires is known before it runs, letting the orchestrator "
      "review and approve them at load time rather than discovering accesses as they "
      "happen.")
   (P "This mediation generalizes to fine-grained policy through the interception "
      "mechanism. Access-control metadata can be carried by contexts or declared by "
      "components (" (Ref "def-26") "), and the provider consults it when the dependency is "
      "invoked to decide whether a request is permitted. For example, a filesystem dependency "
      "may carry metadata declaring which paths a component may read or write, and the "
      "provider checks each call against the metadata. Because this interception lives on "
      "the context rather than in either party's code, an orchestrator can adjust it to "
      "constrain any component's access to a dependency without modifying the provider, "
      "e.g., granting read-only database access to a community component whereas a core "
      "component retains full access. Moreover, since interception affects only how a "
      "dependency is invoked, not whether it is satisfied, it can be installed, "
      "reconfigured, or removed at runtime without triggering any reload or perturbing the "
      "dependency graph.")
   (P (B "Sandboxing untrusted components.") " When a component's code cannot be trusted, "
      "language-level access control is insufficient, since a malicious component with "
      "access to the host runtime can reach the underlying objects directly, rendering such "
      "checks moot. Sandboxing requires an execution boundary beyond the reach of "
      "language-level means, such as software fault isolation " (Cites "59") ", a separate language "
      "runtime, a sandboxed process, or a virtualized container " (Cites "60") ". Whatever the "
      "mechanism, the untrusted component runs in its own sandboxed context and reaches "
      "host-provided dependencies through a bridge, generalizing the cross-process "
      "invocation of " (Ref "service-multiplexing") ": the same transparency argument renders "
      "this bridged access indistinguishable from local injection. On the host side, the "
      "bridge is an ordinary fiber whose capabilities can be attenuated by the access control "
      "described above.")
   (H3. "Language Independence and Selection" #:id "language-independence-and-selection")
   (P "Although Cordis is implemented in TypeScript, the context paradigm is "
      "language-agnostic: spatiotemporal composability is defined only by its two "
      "composability dimensions, and thus can be realized in any language that meets certain "
      "requirements along both. We analyze these requirements along each dimension in turn.")
   (P (B "Temporal composability.") " At its most basic, temporal composability requires "
      (Em "closures") ": a revertible effect pairs an action with an inverse, and that "
      "inverse must be captured as a value, along with the state it restores, so it can be "
      "replayed on teardown. Beyond this, a component's code and the side effects of loading "
      "it must be introducible and retractable at runtime.")
   (P "How a language meets this second requirement depends on its execution model. In "
      "managed runtimes, this takes the form of a programmatic module registry, where a "
      "loaded module can be evicted from the registry and garbage-collected once "
      "unreferenced; Node.js, for instance, exposes such a registry." (Sup "6") " Native code "
      "exposes no module registry, so introduction and retraction take the form of explicit "
      "dynamic linking and unlinking (e.g., " (Code "dlopen") "/" (Code "dlclose")
      " on Unix, " (Code "LoadLibrary") "/" (Code "FreeLibrary") " on Windows) " (Cites "61") ", i.e., "
      "loading object code into a running process and later detaching it. WebAssembly takes "
      "one path or the other depending on its embedder: a module instance is reclaimed by the "
      "host's collector under a managed embedder (e.g., a JavaScript host), or released when "
      "a native embedder drops it (e.g., Wasmtime). Across these mechanisms, the revertible "
      "effects model treats loading as an effect on the context, with inverses that undo the "
      "registration of symbols, types, or handlers the module introduced.")
   (P (Small (Sup "6") "CommonJS exposes the module cache via " (Code "require.cache")
             "; ES modules provide no public eviction API, though modules can still be "
             "managed through engine-internal interfaces."))
   (P (B "Spatial composability.") " Spatial composability requires a mechanism for "
      "components to declare their dependencies and for the runtime to provide and inject "
      "these dependencies. This reduces to a dependency injection (DI) problem " (Cites "39") ", which "
      "manifests at two levels that differ across languages: how dependencies are "
      (Em "typed") " and how their access is " (Em "mediated") ".")
   (P "At the type level, the language should provide a way for developers to express "
      "well-typed dependency access. A consumer obtains a coeffect by reading its key from "
      "the context, so the context type (" (Ref "coeffect-context") ") must record each "
      "key's coeffect. Typeclasses (Haskell) " (Cites "62") " and traits (Rust) " (Cites "63") " achieve this by "
      "letting a provider extend the context type from its own module through an "
      (Code "instance") " or " (Code "impl") " " (Cites "64") ". TypeScript's module augmentation " (Cites "65") " "
      "likewise lets a provider module merge declarations into the context type.")
   (P "At the runtime level, dependency access must be dynamically mediated: the coeffect "
      "behind a key may change as providers are loaded and unloaded, and may be resolved "
      "differently across contexts. The language therefore needs a way to interpose on "
      "access transparently, leaving the consumer's code unchanged, e.g., via JavaScript's "
      (Code "Proxy") " object " (Cites "66") " or Python's descriptor protocol (" (Code "__get__")
      ") " (Cites "67") ". Absent such a primitive, runtime reflection " (Cites "68" ", " "69") " can mediate access "
      "dynamically, at the cost of type safety and developer experience.")
   (P "Across both levels, metaprogramming facilities supply the typing and the mediation "
      "together. Annotations " (Cites "70") " and decorators attach metadata to a declaration, which a "
      "processor expands into the accessor that mediates access; compile-time "
      "metaprogramming (e.g., Rust procedural macros, Scala macros " (Cites "71") ", Zig comptime) emits, "
      "for each dependency, a typed declaration together with such an accessor, dispensing "
      "with a general-purpose interception primitive.")
   (H3. "Mutual Dependencies and Component Granularity"
        #:id "mutual-dependencies-and-component-granularity")
   (P "In the reactive coeffect model, a dependency cycle simply leaves the involved "
      "components permanently inactive: given two components " $A " and " $B ", if " $A
      " requires a key provided by " $B " and " $B " a key provided by " $A ", neither's "
      "satisfaction predicate can ever become true. Unlike deadlock in concurrent systems, "
      "which depends on the schedule and must be detected as it happens, this condition is "
      "predictable from the dependency declarations alone, so a runtime can report it when "
      "components are loaded.")
   (P "In practice, most apparently mutual dependencies can be decomposed into finer-grained "
      "components that eliminate the cycle. Consider two components: a server (providing a "
      "network interface) and an access controller (enforcing authorization policies). The "
      "two components interact bidirectionally: the access controller mediates requests "
      "arriving at the server, and the server exposes an endpoint for modifying "
      "access-control policies. A monolithic design would make each component depend on the "
      "other. However, the two interaction directions are logically independent concerns. "
      "Decomposing them yields four components: server-core, access-control-core, "
      "request-mediation (depending on both cores to apply access control to incoming "
      "requests), and policy-management (depending on both cores to expose policy "
      "modification via the server). Through this approach, the cycle is eliminated because "
      "neither core depends on the other; only the integration components depend on both.")
   (P "This decomposition is always possible in principle, since every bidirectional "
      "interaction can be factored into independent unidirectional bindings, but it "
      "increases the number of components: in the general case, given " $n " mutually "
      "interacting components, the number of integration components can grow quadratically "
      "with " $n ", since each pair of interacting components may require a distinct "
      "component for each direction of interaction. This does not affect correctness or "
      "runtime performance (components are lightweight), and finer granularity can be "
      "beneficial: users gain the ability to load only the specific integration bindings "
      "they need, effectively increasing the system's composability. However, it may affect "
      "developer experience: more components require more configuration, more naming, and "
      "more cognitive overhead in understanding the dependency graph.")
   (P "Mitigating this granularity cost is an engineering concern rather than a theoretical "
      "one. Practical strategies include package bundling (i.e., grouping related "
      "fine-grained components into a single installable unit), convention-based wiring "
      "(i.e., automatically connecting components whose names or types match a pattern), and "
      "scaffold tooling (i.e., generating boilerplate integration components from "
      "declarative specifications). These strategies preserve the formal guarantees of the "
      "acyclic model while reducing the authoring burden to something closer to the "
      "monolithic case.")
   (H3. "Dependency Typing and Versioning" #:id "dependency-typing-and-versioning")
   (P "In the formal model, a dependency link is established purely by key identity: a "
      "component providing key " $k " satisfies any component declaring " $k " in its "
      "dependency set. The type family " (V_ $k) " ensures type-level agreement within a "
      "single compilation unit, but this guarantee breaks down when components are developed "
      "and built independently, which is a common scenario in component ecosystems. This "
      "breakage leads to two distinct problems.")
   (P (B "Interface drift.") " A provider may modify the interface associated with " $k
      " (adding fields, changing method signatures, altering behavioral contracts) between "
      "versions, while a consumer compiled against an earlier interface continues to declare "
      "the same key " $k ". The dependency is satisfied at the coeffect level ("
      (&in $k (Dom $sigma)) "), yet the runtime value no longer conforms to the consumer's "
      "expectations, leading to type errors, method-not-found failures, or silent behavioral "
      "divergence " (Cites "72") ".")
   (P (B "Key collision.") " Two independently developed providers may use the same key name "
      $k " to denote entirely unrelated interfaces. Since key identity alone establishes the "
      "link, a consumer expecting one provider's interface will accept the other's value "
      "without any compatibility check. Unlike interface drift, where the provider and "
      "consumer at least share a common lineage, key collision involves no relationship "
      "whatsoever between the expected and actual types, making the resulting failures "
      "unpredictable and difficult to diagnose.")
   (P "Both problems point to the same gap: the coeffect model provides only "
      (Em "nominal") " linking (by key name) but no " (Em "versioned") " or "
      (Em "structural") " linking (by interface compatibility) " (Cites "73") ". We discuss three "
      "approaches to the gap, from most infrastructure-coupled to most language-agnostic.")
   (P (B "Key namespacing.") " Extending the key space from " $K " to " (&c* $K $P)
      ", where " $P " identifies the interface-defining package, eliminates key collision by "
      "construction: independently developed interfaces with the same local name occupy "
      "distinct keys. This is the most direct solution but also the most coupled: it embeds "
      "the package namespace into the formal model itself, making the system dependent on an "
      "external package registry for key identity.")
   (P (B "Peer dependencies.") " A lighter coupling is to declare version constraints "
      "through the host-language package manager " (Cites "74") ". This is the approach Cordis currently "
      "adopts. Component dependencies are semantically " (Em "peer dependencies")
      ": a component does not bundle its dependencies internally but expects the runtime "
      "context to supply them. Package managers with peer dependency support (e.g., npm) can "
      "enforce version compatibility: if the version of the package providing a key falls "
      "outside a consumer's declared peer range, the incompatibility is caught at install "
      "time rather than surfacing as a runtime failure. However, this approach has two "
      "limitations: (1) it depends on providers faithfully adhering to semantic versioning, "
      "which is an unenforceable convention; (2) package managers typically resolve each "
      "dependency to a single version, which prevents loading components from multiple "
      "versions of the same package within one application.")
   (P (B "Structural compatibility.") " A fully language-agnostic approach would replace the "
      "membership check " (&in $k (Dom $sigma)) " with a compatibility predicate that "
      "verifies the provider's actual interface structurally subsumes the consumer's "
      "expectation. This is analogous to structural subtyping " (Cites "75") ": a provider satisfies a "
      "consumer if the provided interface is a subtype of the required interface. The "
      "challenge lies in defining this predicate language-agnostically: structural "
      "compatibility is straightforward for record types (width subtyping) but becomes "
      "complex for behavioral contracts (e.g., pre/postconditions " (Cites "76") ", effect specifications "
      (Cites "22") "), and undecidable once parametric polymorphism introduces bounded quantification "
      (Cites "77") ".")
   (P "These three approaches address different aspects of the problem. Designing a unified "
      "dependency model that combines these approaches while preserving the dynamic "
      "composition guarantees of the coeffect model remains an open problem.")
   (H3. "Co-Design with Languages and Operating Systems"
        #:id "co-design-with-languages-and-operating-systems")
   (P (Ref "language-independence-and-selection") " identifies the minimum a host language "
      "must supply for the context paradigm. This section takes up the converse question, "
      "what a language or operating system co-designed with the paradigm can offer beyond "
      "that minimum.")
   (P (B "Co-design with languages.") " A language designed around the context paradigm can "
      "improve on a library in two respects: the semantics it gives to contexts, and the "
      "primitives it gives to effects and coeffects.")
   (P "Such a language can make the context implicit again while preserving the context "
      "semantics of " (Ref "the-context-paradigm") ". An imperative language already runs "
      "every statement against an implicit context, and that single context neither tracks "
      "effects nor resolves coeffects. The context paradigm instead distinguishes multiple "
      "contexts, where an operation either modifies the context it runs against or derives "
      "another from it (" (Ref "def-23") "). An in-place realization modifies the ambient "
      "context, just as an imperative language does. A derived realization instead "
      "introduces a separate context, for which the language must provide a construct. "
      "Making the context implicit brings both an ergonomic and a safety benefit. (1) In a "
      "library realization, every function involving effects or coeffects takes the context "
      "as an ordinary argument or a receiver, as in " (Ref "core-library") ". Where the "
      "language supplies the context implicitly, functions no longer need to take it. (2) "
      "Every context carries its own lifecycle state and committed view ("
      (Ref "components-and-fibers") "). A library realization passes a context as an "
      "ordinary variable, so a component may reach another component's context by mistake, "
      "through a closure or a global variable. An effect it installs there then leaks out of "
      "its own lifecycle, and a coeffect it reads there escapes its dependency specification. "
      "Making the context implicit closes both.")
   (P "Such a language can also make effects and coeffects known to its compiler. (1) For "
      "effects, an effect iterator (" (Ref "def-17") ") allocates a closure at every step to "
      "hold the inverse together with the state it restores. With syntax for performing an "
      "effect, a compiler can emit a single state machine for the whole iteration and hold "
      "those inverses in its frame. (2) For coeffects, the coeffect specification can be "
      "admitted into the type system, with two benefits. First, a dependency cycle is "
      "reported at compile time instead of being left to the runtime ("
      (Ref "mutual-dependencies-and-component-granularity") "). Second, a dependency can be "
      "compared by the structure of its type rather than by key identity alone, as row types "
      "do " (Cites "28") ", which is type-level support for the structural compatibility of "
      (Ref "dependency-typing-and-versioning") ".")
   (P (B "Co-design with operating systems.") " " (Ref "the-coarse-grained-workaround")
      " observes a coarse-grained substitute for dynamic composability, where the operating "
      "system supplies temporal composability at the granularity of a process, and the "
      "container orchestrator above it supplies spatial composability at the granularity of "
      "a service. An operating system co-designed with the paradigm would support "
      "fine-grained composition, by making the coeffect specification a component declares "
      "the whole of what it can reach, and by providing its own resources as coeffects.")
   (P "Such an operating system can supply the sandbox that "
      (Ref "access-control-and-sandboxing") " defers to a mechanism outside the language. It "
      "does so by bounding a component to the dependencies it declares, supplying them when "
      "the component is loaded and leaving nothing else reachable from within it, as a "
      "WebAssembly module receives its imports from its embedder at instantiation " (Cites "78") ". It "
      "can also provide the coeffect isolation and interception of "
      (Ref "isolation-and-interception") " as abilities of its own, binding a key differently "
      "for each component and mediating the accesses it supplies.")
   (P "Such an operating system can also provide its own resources as coeffects. A resource "
      "lying outside the boundary is made revertible where the runtime records each "
      "acquisition against the component that made it (" (Ref "system-boundary") "), and "
      "every runtime keeps a record of its own. An operating system that provides the "
      "resource as a coeffect keeps that record once, since it is the party that hands the "
      "resource out and can attribute it to the component that asked. Memory and file "
      "descriptors are the immediate candidates, and tracking them for the sake of recovery "
      "has been done at the kernel interface " (Cites "79" ", " "80") ". Furthermore, an operating system can "
      "make revertible some of the operations " (Ref "system-boundary") " can only withhold "
      "or compensate for. A system that performs a write to persistent storage "
      "transactionally can roll it back " (Cites "81") ", and one built on copy-on-write or immutable "
      "storage reaches an earlier state by moving a pointer " (Cites "82" ", " "83") ".")
   (H2. "Related Work" #:id "related-work")
   (P "Dynamic composability intersects several established research areas. We survey the "
      "most relevant lines of work and distinguish our contribution from each of them.")
   (H3. "Effect and Coeffect Systems" #:id "effect-and-coeffect-systems")
   (P (Ref "preliminaries") " reviewed effects and coeffects as the theoretical pillars "
      "underlying our work. We first situate the monadic effect systems now common in "
      "industrial practice, then survey three research lines that extend effects and "
      "coeffects in directions relevant to Cordis: recasting algebraic effects as "
      "capabilities, giving effects a reversible semantics, and unifying effects and "
      "coeffects under a single graded discipline.")
   (P (B "Monadic effect systems.") " One family of libraries encodes effects in the type "
      "systems of existing general-purpose languages, representing them as monadic values "
      "that a runtime executes. ZIO in Scala " (Cites "84") " models a computation as "
      (Code "ZIO[R,E,A]") " and Effect-TS in TypeScript " (Cites "85") " as " (Code "Effect&lt;A,E,R&gt;")
      ", a generic type whose parameters describe its result, its typed errors, and the "
      "services its context must supply; the fp-ts library " (Cites "86") " encodes the same error and "
      "requirement channels through Reader-based monad transformers. Two traits separate "
      "these systems from Cordis. First, the tracking costs a monadic embedding: a program "
      "obtains it only by being written inside the effect type, whereas Cordis tracks "
      "effects as an overlay over ordinary host code. Second, a requirement is discharged by "
      "interpretation, an installed service that supplies its operations, and when that "
      "service is withdrawn what its operations performed remains in place; Cordis instead "
      "pairs each effect with an inverse and re-resolves requirements as providers come and "
      "go (" (Ref "revertible-effects") ", " (Ref "reactive-coeffects") ").")
   (P (B "Algebraic effects as capabilities.") " Algebraic effects (" (Ref "effects")
      ") make effect operations visible to the type system. The extension closest to our "
      "work is Brachth&auml;user et al.'s Effekt language, which reinterprets effect types as "
      (Em "capabilities") " " (Cites "87" ", " "88") ": an effect type expresses what a computation requires "
      "from its context rather than what side effects it may produce. This perspective, like "
      "ours, treats the context as a mediator of capabilities. Cordis and Effekt differ in "
      "two respects. (1) In purpose, algebraic effects make effects visible to enable "
      (Em "modular interpretation") ", giving one operation many handler semantics, whereas "
      "Cordis makes them visible to enable " (Em "tracking and reversion") ", pairing every "
      "context transformation with an inverse. (2) In setting, Effekt disciplines effects "
      "statically at the type level, defaulting to scope-based reasoning in which "
      "capabilities are second-class and confined to their lexical scope, and recovering "
      "first-class use through boxing, which lifts that restriction by tracking captured "
      "capabilities in types; Cordis instead disciplines effects at runtime, aiming at "
      "complete resource recovery on component removal; "
      (Ref "co-design-with-languages-and-operating-systems") " takes up what a language that "
      "made the context second class in this sense would offer.")
   (P (B "Reversible effect semantics.") " A parallel line gives effects a reversible "
      "semantics rather than an interpretive one. Heunen et al. " (Cites "89") " model side effects in a "
      "reversible setting by adapting Hughes' arrows to " (Em "dagger arrows") " and "
      (Em "inverse arrows") ", capturing effects such as serialization and mutable store "
      "whose operations admit inverses. This is the formal account closest to our revertible "
      "effects: both pair each effect with the means to undo it rather than discharging it "
      "through a handler. The two differ in where reversibility resides, and in how much of "
      "it they demand. Heunen et al. work in a denotational, categorical setting where "
      "reversibility is a global property, guaranteed by construction since every "
      "computation is invertible, and the inverse is two-sided and recovered from the "
      "categorical structure. Cordis tracks inverses at runtime and requires less of them: "
      "not that the whole computation be reversible, but that each atomic effect admit a "
      "one-sided inverse, supplied by the caller at the point of application rather than "
      "derived, from which the inverse of any composite follows by composition ("
      (Ref "revertible-effects") ").")
   (P (B "Graded types as unified effects and coeffects.") " Orchard et al. " (Cites "90") " proposed "
      (Em "graded modal types") " as an umbrella notion encompassing both effect reasoning "
      "(via graded monads) and coeffect reasoning (via graded comonads), realized in the "
      "Granule language, demonstrating that a single type system can track both what a "
      "computation does and what it needs; more recent work extends coeffects to imperative "
      "Java-like languages " (Cites "91" ", " "92") " and to call-by-push-value " (Cites "93") ". All of these operate at "
      "the type level: effects and coeffects are static annotations checked at compile time "
      "over lexically fixed scopes. Our contribution is orthogonal to this analysis: we lift "
      "the same two notions to runtime mechanisms, which lets Cordis handle dynamic "
      "composition. Temporal retraction and spatial dependency are re-resolved as the set of "
      "loaded components evolves, instead of being settled once over a fixed program text.")
   (H3. "Programming Paradigms" #:id "programming-paradigms")
   (P "The context paradigm (" (Ref "the-context-paradigm") ") mediates every effect and "
      "coeffect through an explicit context. This section first compares it with the "
      "functional and imperative treatments of side effects, and then with two established "
      "paradigms, one sharing our terminology and the other our treatment of crosscutting "
      "concerns.")
   (P (B "Explicit threading and implicit mutation.") " Purely functional languages make "
      "effects explicit in types: the " (Code "State") " monad " (&-> $S (tu0 $A $S))
      " " (Cites "23") " threads the environment through every computation, securing equational "
      "reasoning at the cost of the threading itself, every function on the call path "
      "accepting and returning the state whether or not it touches it; the monadic effect "
      "systems of " (Ref "effect-and-coeffect-systems") " are this pole in industrial form. "
      "Imperative languages leave effects and dependencies implicit at the call site, so "
      "reading what a call does to the system means reading its implementation transitively, "
      "and moving or removing a call may silently break distant invariants. The context "
      "paradigm takes the traceability of the first treatment and the ergonomics of the "
      "second: effects and coeffects pass through a context the component holds, so each "
      "operation is attributable to the context it was invoked on and hence to the "
      "component, and everything else stays ordinary host code. The paradigm is in this "
      "sense an overlay, realizable atop a language of either style: it fixes each "
      "operation's denotation and leaves its realization to the host language, in place "
      "where the host mutates and derived where it stays pure (" (Ref "def-23") ").")
   (P (B "Context-oriented programming.") " COP " (Cites "94" ", " "95") " equips a language with "
      (Em "layers") "&mdash;partial method and class definitions that are activated and "
      "deactivated at runtime according to the execution context, so that behavior adapts "
      "without the base code naming its context dependencies " (Cites "96") ". COP and Cordis coincide "
      "in treating context as a first-class, runtime-mutable entity and in activating and "
      "deactivating behavior dynamically, but the resemblance is nominal. In COP, "
      (Q "context") " denotes the ambient execution situation (e.g., location, user, mode), "
      "and activation changes method dispatch within a dynamically scoped extent; a layer "
      "neither tracks the side effects it induces nor reverts them, and activation is not "
      "governed by dependency satisfaction. In Cordis, the context is the " Γ_∞
      " entity mediating effects and coeffects: activation runs a component's revertible "
      "effects and is driven by reactive coeffect satisfaction (" (Ref "reactive-coeffects")
      "), and deactivation reverts them in full. COP varies what behavior runs; Cordis "
      "composes and reverts what effects and dependencies a component installs. Their "
      "difference is one of trade-off. COP folds activation into the host language's method "
      "dispatch, gaining dynamically-scoped layer extents at the cost of language "
      "specificity, whereas Cordis, as a language-agnostic overlay, resolves activation "
      "reactively over a shared context. Cordis can thus express as a coeffect only COP's "
      "global, value-driven fragment: context-dependent selection among implementations, "
      "but not dynamically-scoped activation.")
   (P (B "Aspect-oriented programming.") " AOP " (Cites "97" ", " "98") " modularizes a crosscutting concern "
      "into an " (Em "aspect") ": a " (Em "pointcut") " that quantifies over "
      (Em "join points") " selected in the base program, and " (Em "advice") " woven in at "
      "each. Cordis addresses the same problem of contextual behavior that would otherwise "
      "scatter across components, but its analogue of an aspect is a coeffect: a shared "
      "point of mediation many components declare a dependence on, so that crosscutting "
      "behavior can be reshaped there without editing any of them. The two paradigms then "
      "differ on two axes. (1) " (Em "Declaration versus obliviousness") ": an AOP pointcut "
      "is oblivious and quantified, matching arbitrary join points whose code is unaware it "
      "is advised, whereas Cordis confines crosscutting to the coeffects each component "
      "declares, so its reach is exactly that declared surface. This yields determinacy and "
      "traceability: an application orchestrator can inspect and govern what cross-cuts a "
      "component at the configuration layer, without reading or analyzing its source, "
      "whereas an AOP concern is legible only through the aspects that quantify over it. (2) "
      (Em "Lifecycle integration") ": a crosscutting change in Cordis is carried by a "
      "component's effects, reverted when the component unloads and propagated reactively to "
      "its dependents, so it is one move within the dynamic composition model; dynamic-AOP "
      "systems " (Cites "99" ", " "100") " can also weave and unweave at runtime, but as a standalone "
      "operation, neither bound to a component's lifecycle nor triggering re-resolution "
      "among the advised code.")
   (H3. "Temporal Composability" #:id "related-temporal-composability")
   (P "Temporal composability concerns replacing or removing a component in a running "
      "program while recovering the effects it installed. Prior approaches divide by how "
      "they treat a departing component's state and effects: carrying state forward to a "
      "successor version, recovering effects through developer-authored cleanup, reversing "
      "effects automatically within a scope fixed in advance, or reclaiming resources from a "
      "record the runtime accumulates by interposing on an interface.")
   (P (B "Stateful forward migration.") " A broad family of systems replaces components in a "
      "running program without downtime by carrying their state forward across versions. "
      "All observe the same timing discipline: a component may be swapped only once it "
      "reaches a safe, interaction-free point. Kramer and Magee established this criterion "
      "as " (Em "quiescence") " " (Cites "53") ", which Vandewoude et al. later relaxed to the less "
      "disruptive " (Em "tranquility") " " (Cites "54") "; our rolling-update pattern ("
      (Ref "service-multiplexing") ") enforces it by draining in-flight requests before "
      "unloading a provider. Dynamic software updating (DSU) then migrates state forward "
      "through hand-written transformation functions: Hicks et al.'s general-purpose DSU for "
      "C " (Cites "101") ", Stoyle et al.'s type-safe update points via con-freeness analysis " (Cites "102") ", and "
      "Hayden et al.'s Kitsune " (Cites "103") " all map old-version data to new-version "
      "representations, inheriting heap objects, open files, and connections in place while "
      "re-initializing whatever is left unmigrated. The same discipline extends to persistent "
      "state: Overeem et al. " (Cites "104") " convert a running event store's data between schema "
      "versions through hand-written upgrade operations while keeping the system available. "
      "Erlang/OTP " (Cites "15") " takes the same stance at the process level, migrating state through "
      (Code "code_change/3") " and recovering from faults by restarting supervised processes "
      "rather than reverting their effects; JavaScript's Hot Module Replacement (e.g., "
      "webpack " (Cites "48") ", Vite " (Cites "49") ") does the same at the module level, handing state forward "
      "through the " (Code "module.hot") " or " (Code "import.meta.hot") " API across a "
      "reload. Compared with Cordis's module replacement (" (Ref "component-loader")
      "), these approaches migrate in-memory state more gracefully: Cordis reverts the old "
      "component's tracked effects and reapplies the new component's from a clean slate, so "
      "a component's own in-memory state does not survive a reload unless placed in a "
      "longer-lived dependency, and layering DSU-style forward migration atop revertible "
      "effects is future work. Cordis's approach is nonetheless more general in two "
      "respects: it needs no hand-written migration functions of the kind DSU and HMR "
      "require, and it supports unloading a component entirely and recovering its resources, "
      "not merely updating one in place.")
   (P (B "Developer-authored recovery.") " A second family recovers a component's effects "
      "through cleanup or compensation logic that the developer writes by hand. Plugin "
      "lifecycle conventions (e.g., OSGi " (Cites "52") ", Eclipse's extension points, IntelliJ and "
      "VSCode) delegate cleanup to developer-written unload callbacks; the Command pattern "
      (Cites "105") " encapsulates an operation together with an " (Code "undo") " method for "
      "undo/redo stacks; the saga model " (Cites "51") " structures a long-lived transaction as steps "
      "each paired with a compensating action; algebraic effect handlers can attach "
      "finalizers that run on teardown " (Cites "106") "; and event sourcing " (Cites "107") " retracts state by "
      "appending compensating events rather than executing an inverse at all. In all of them "
      "the inverse is an unenforced duty, decoupled from the operation, so that a forgotten "
      "one leaks resources silently (as documented empirically in " (Ref "plugin-systems")
      "). React's " (Code "useEffect") " hook " (Cites "108") " comes closest to pairing an effect with "
      "its inverse structurally, returning a cleanup the runtime invokes before each "
      "re-execution and on unmount. Its shortfall is composability: a hook may be called "
      "only at the top level of a component or another hook, never inside a conditional, "
      "loop, or nested function, and its effect body accepts neither an async function nor "
      "an iterator. Effects thus cannot be assembled from other effects or interleaved with "
      "control flow, leaving nothing from which a composite inverse could be derived. Cordis "
      "effects carry no such restriction: they are ordinary operations that compose freely "
      "and may run asynchronously, and require a hand-written inverse only for each atomic "
      "effect, from which the inverse of any composite is derived by composition, so that "
      "assembling existing effects requires writing no inverses at all. This structural "
      "pairing of every effect with its inverse makes complete recovery an invariant of the "
      "system rather than a matter of developer discipline.")
   (P (B "Statically scoped reversal.") " A third family reverses effects automatically, by "
      "construction, but confines reversal to a scope fixed in advance. Software "
      "transactional memory " (Cites "109" ", " "110") ", descended from hardware transactional memory " (Cites "111") ", "
      "records a read/write log so that a group of memory operations either commits or "
      "aborts, rolling memory back to its pre-transaction state. Reversible computing, from "
      "Landauer and Bennett's thermodynamic analyses " (Cites "112" ", " "113") " to reversible languages such "
      "as Janus " (Cites "114") ", goes further and makes every step of a whole computation globally "
      "invertible. Reversible process calculi build backtracking into the semantics itself: "
      "RCCS " (Cites "115") " carries a memory alongside each process and admits a step to be taken back "
      "when the past it leads to is causally equivalent, and Phillips and Ulidowski " (Cites "116") " "
      "derive reversible operators for CCS, ACP, and CSP uniformly while preserving their "
      "forward operational semantics. Their causal-consistency criterion is the concurrent "
      "counterpart of the order Cordis's recovery follows, an accumulator applying a "
      "component's own inverses in last-in-first-out order and the guard of "
      (Ref "lifecycle") " deferring a provider's withdrawal until its consumers have "
      "deactivated (" (Ref "thm-70") "). The reach, however, is fixed by the semantics, every "
      "action performed remaining undoable, whereas a Cordis component supplies an inverse "
      "for each atomic effect and its accumulator brings the context back to where its "
      "composition began. Linear types " (Cites "117") ", RAII " (Cites "4") ", and Rust's ownership system " (Cites "63") " tie "
      "a resource's release to a lexical region. Each fixes the scope and reach of reversal "
      "statically; Cordis, by contrast, fixes no such scope in advance: it reverts arbitrary "
      "context operations over a component's lifecycle, and treats lexical resource "
      "management as complementary, appropriate for local resources within a single "
      "component. Verification supplies the same pairing at the granularity of a data "
      "structure. Kim and Rinard specify and verify an inverse for every state-changing "
      "operation of a collection of set and map implementations, together with the "
      "conditions under which two operations commute, reasoning on abstract state so that "
      "orders leaving equivalent rather than identical structures count as commuting " (Cites "118") ". "
      "Both of the ingredients " (Ref "attaining-independence") " requires of a coeffect are "
      "therefore mechanically checkable at the interfaces most keys publish, and their reason "
      "for preferring an inverse to a saved copy of the state is the one "
      (Ref "revertible-effects") " acts on. Their inverses do not compose, each being "
      "verified for one operation, whereas a Cordis accumulator carries the inverses of a "
      "whole lifecycle.")
   (P (B "Interposed reclamation.") " A fourth family reclaims what a component acquired "
      "without the component itself supplying the inverses, by recording its acquisitions at "
      "an interface the runtime controls. Nooks " (Cites "79") " wraps every call crossing the boundary "
      "between the Linux kernel and its loadable extensions, so that the kernel objects an "
      "extension touches pass through an object tracker whose record tells the recovery "
      "manager what to release when the extension fails; shadow drivers " (Cites "80") " tap the same "
      "calls from the other side, recording the requests and configuration that determine a "
      "driver's state so that a restarted instance can be restored to it. Akeso " (Cites "119") " "
      "obtains the record by compiler instrumentation instead, dividing kernel execution "
      "into nestable recovery domains that log their state changes and cross-thread "
      "dependencies, and rolling a faulting request back together with every domain that "
      "depends on it. Reclamation thus follows from a record the runtime maintains rather "
      "than from cleanup the developer remembers to write, which makes this family the "
      "closest systems-level precedent for revertible effects. It differs from Cordis in "
      "vocabulary and in reach. The platform fixes what can be recorded, whether as release "
      "code per kernel object type, one shadow per driver class, or an inverse per "
      "instrumented allocator, so a component may hold only resources the platform already "
      "knows how to release; a Cordis component instead introduces effects of its own and "
      "supplies an inverse for each atomic one (" (Ref "revertible-effects") "). Reclamation "
      "is likewise bounded by a request that commits or a restart of the same extension, "
      "whereas Cordis reverts over a component's whole lifetime and propagates removal to its "
      "dependents, which release their own effects in turn (" (Ref "reactive-coeffects") ").")
   (H3. "Spatial Composability" #:id "related-spatial-composability")
   (P "Spatial composability concerns how a component's dependencies on others are declared "
      "and bound. Prior mechanisms divide by how binding responds to change: wiring "
      "dependencies once at initialization, reacting to the availability of whole "
      "components, or propagating change at the granularity of individual values.")
   (P (B "Initialization-time dependency wiring.") " Two established mechanisms wire "
      "components together at initialization time. Dependency injection frameworks " (Cites "39") " "
      "(e.g., Spring " (Cites "120") ", Guice, Angular, Inversify) inject dependencies into components at "
      "initialization, and UI framework context (e.g., Vue.js's " (Code "provide/inject")
      " and React's Context API) passes them along a component tree. Some support dynamic "
      "scoping (e.g., Spring's prototype/request scopes, Angular's hierarchical injectors), "
      "but neither re-resolves reactively: when a provider is replaced or removed at "
      "runtime, existing dependents are neither deactivated nor re-initialized, and none "
      "offers lifecycle management of the kind our component state machine provides. "
      "Cordis's reactive coeffects (" (Ref "reactive-coeffects") ") supply this: the "
      "notification mechanism triggers lifecycle transitions whenever the satisfaction "
      "predicate changes.")
   (P (B "Availability-reactive component models.") " The closest precedent to our reactive "
      "coeffects reacts to service availability. OSGi's Declarative Services and iPOJO "
      (Cites "121" ", " "122") " let components declare provided and required services, with the runtime "
      "automatically activating and deactivating them as services appear and disappear; "
      "iPOJO's Gravity project " (Cites "122") " explicitly targets autonomous runtime adaptation to "
      "changing service availability, and its provide/require model directly prefigures "
      "Cordis's " (Code "ctx.provide/ctx.get") " pattern. R-OSGi " (Cites "55") " extends the same "
      "abstraction transparently to distributed settings via RPC, mapping network failures "
      "to service-withdrawal events, a pattern " (Ref "service-multiplexing") " discusses as "
      "an extension of the Cordis model. All these systems recover through a deactivation "
      "callback, which is limited in two ways. First, the callback is hand-written, so "
      "resource safety rests on developer discipline and a forgotten one leaks silently. "
      "Second, the callback is synchronous: should teardown require an asynchronous exchange "
      "with the departing dependency, the frameworks offer no protocol to await it, forcing a "
      "blocking wait against a reference that may already be stale. Cordis's reactive "
      "coeffects close both gaps: deactivation reverts the dependents' accumulated effects, "
      "and its inertial " $Unloading " state (" (Ref "extensions") ") runs asynchronous "
      "teardown to completion before acting on further change.")
   (P (B "Value-level reactivity.") " Functional reactive programming (FRP) " (Cites "123") " and its "
      "modern incarnations (e.g., signals " (Cites "124" ", " "125") " in SolidJS, Vue's reactivity system, "
      "Angular Signals) propagate change at a " (Em "value-level") " granularity: when a "
      "signal changes, derived computations are re-evaluated synchronously or under a "
      "scheduler " (Cites "126") ". Cordis's reactive coeffects act at a " (Em "component-level")
      " granularity, adding asynchronous lifecycle semantics that value-level propagation "
      "does not model. The same granularity difference runs the other way for consistency: "
      "propagating in a turn, in an order the dependency graph fixes, lets FRP require that "
      "no derived computation read a mixture of updated and stale inputs, which is "
      (Em "glitch freedom") " " (Cites "127") ", whereas Cordis has no counterpart of a turn, "
      "orchestration actions arriving one at a time, and guarantees only that no single "
      "transition straddles two resolutions of its coeffects (" (Ref "thm-71") "). The two "
      "are complementary rather than competing: a Cordis coeffect can itself carry reactive "
      "values, and a component updates on only the parts it actually consumes, refining "
      "component-level reactivity into finer-grained reactive coeffects that span both "
      "levels.")
   (H2. "Conclusion" #:id "conclusion")
   (P "We have presented a formal foundation for dynamic composability by lifting the "
      "classical concepts of effects and coeffects to runtime mechanisms. "
      (Em "Revertible effects") " address local temporal composability: every context "
      "transformation carries an inverse that the runtime holds, and both tracking and "
      "recovery preserve composition, so the context is recovered upon component removal. "
      (Em "Reactive coeffects") " address local spatial composability: every context change "
      "is classified against a component's coeffect specification as activating, "
      "deactivating, or neutral, and the classification drives its activation and "
      "deactivation. We then unify the effect context and the coeffect context into a single "
      "context type and mediate every effect and coeffect through it, yielding a discipline "
      "we call the " (Em "context paradigm") "; the mediation induces an observational "
      "equivalence up to which the effects of distinct components attain independence. "
      "Combining these mechanisms into the notion of a " (Em "component") ", we give a "
      "calculus of dynamic composition whose metatheory carries spatiotemporal composability "
      "from a single component to a whole system of interleaved components. We realize this "
      "paradigm as the " (I "Cordis") " meta-framework, with a core library providing effect "
      "tracking and coeffect resolution, as well as a declarative component loader with "
      "configuration reconciliation and hot module replacement. The Koishi case study "
      "validates the design of Cordis in a production system with over 4000 community "
      "plugins.")
   (P "Beyond human-curated plugin ecosystems, a compelling direction for future validation "
      "is self-evolving agent harnesses (" (Ref "self-evolving-agent-harnesses") "), where an "
      "AI agent generates and replaces its own harness components continuously and with "
      "little human oversight. Applying Cordis in such a setting would validate the temporal "
      "guarantees of complete recovery under rapid component replacement, as well as the "
      "spatial guarantees of dependency coordination under frequent topological change. Such "
      "validation would demonstrate the paradigm's applicability as a foundation for "
      "recoverable, coordinated, and continuous self-evolution in agent harnesses and other "
      "autonomous systems.")
   (H2 #:attr* '((id "references")) "References")
   (keyword-apply
    Table
    '(#:attr*)
    '(((style "width: 100%; border-collapse: collapse")))
    (list
    (Bib 1 "D. L. Parnas, &ldquo;On the criteria to be used in decomposing systems into modules,&rdquo; " (I "Communications of the ACM") ", vol. 15, no. 12, pp. 1053&ndash;1058, 1972, doi: 10.1145/361598.361623.")
    (Bib 2 "D. Birsan, &ldquo;On Plug-ins and Extensible Architectures,&rdquo; " (I "ACM Queue") ", vol. 3, no. 2, pp. 40&ndash;46, 2005, doi: 10.1145/1053331.1053345.")
    (Bib 3 "B. Burns, B. Grant, D. Oppenheimer, E. Brewer, and J. Wilkes, &ldquo;Borg, Omega, and Kubernetes,&rdquo; " (I "Communications of the ACM") ", vol. 59, no. 5, pp. 50&ndash;57, 2016, doi: 10.1145/2890784.")
    (Bib 4 "B. Stroustrup, " (I "The Design and Evolution of C++") ". Addison-Wesley, 1994.")
    (Bib 5 "S. Marlow, S. Peyton Jones, A. Moran, and J. Reppy, &ldquo;Asynchronous Exceptions in Haskell,&rdquo; in " (I "Proceedings of the ACM SIGPLAN 2001 Conference on Programming Language Design and Implementation") ", in PLDI '01. New York, NY, USA: Association for Computing Machinery, 2001, pp. 274&ndash;285. doi: 10.1145/378795.378858.")
    (Bib 6 "L. Cardelli, &ldquo;Program Fragments, Linking, and Modularization,&rdquo; in " (I "Proceedings of the 24th ACM SIGPLAN-SIGACT Symposium on Principles of Programming Languages (POPL 1997)") ", ACM Press, 1997, pp. 266&ndash;277. doi: 10.1145/263699.263735.")
    (Bib 7 "C. Szyperski, " (I "Component Software: Beyond Object-Oriented Programming") ", 2nd ed. Addison-Wesley, 2002.")
    (Bib 8 "R. Lopopolo, &ldquo;Harness Engineering: Leveraging Codex in an Agent-First World.&rdquo; [Online]. Available: " (Url "https://openai.com/index/harness-engineering/"))
    (Bib 9 "Anthropic, &ldquo;Harness Design for Long-Running Application Development.&rdquo; [Online]. Available: " (Url "https://www.anthropic.com/engineering/harness-design-long-running-apps"))
    (Bib 10 "L. Wang " (I "et al.") ", &ldquo;A Survey on Large Language Model Based Autonomous Agents,&rdquo; " (I "Frontiers of Computer Science") ", vol. 18, no. 6, p. 186345, 2024, doi: 10.1007/s11704-024-40231-1.")
    (Bib 11 "Y. Qin " (I "et al.") ", &ldquo;Tool Learning with Foundation Models,&rdquo; " (I "ACM Computing Surveys") ", 2025, doi: 10.1145/3704435.")
    (Bib 12 "C. Packer, V. Fang, S. G. Patil, K. Lin, S. Wooders, and J. E. Gonzalez, &ldquo;MemGPT: Towards LLMs as Operating Systems,&rdquo; " (I "CoRR") ", vol. abs/2310.08560, 2023.")
    (Bib 13 "T. Guo " (I "et al.") ", &ldquo;Large Language Model Based Multi-Agents: A Survey of Progress and Challenges,&rdquo; in " (I "Proceedings of the Thirty-Third International Joint Conference on Artificial Intelligence") ", in IJCAI 2024. 2024, pp. 8048&ndash;8057. doi: 10.24963/ijcai.2024/890.")
    (Bib 14 "T. Cai, X. Wang, T. Ma, X. Chen, and D. Zhou, &ldquo;Large Language Models as Tool Makers,&rdquo; in " (I "Proceedings of the Twelfth International Conference on Learning Representations") ", in ICLR 2024. 2024. [Online]. Available: " (Url "https://openreview.net/forum?id=qV83K9d5WB"))
    (Bib 15 "J. Armstrong, &ldquo;Making Reliable Distributed Systems in the Presence of Software Errors,&rdquo; Doctoral dissertation, 2003. [Online]. Available: " (Url "https://erlang.org/download/armstrong_thesis_2003.pdf"))
    (Bib 16 "E. Moggi, &ldquo;Notions of computation and monads,&rdquo; " (I "Information and Computation") ", vol. 93, no. 1, pp. 55&ndash;92, 1991, doi: 10.1016/0890-5401(91)90052-4.")
    (Bib 17 "G. Plotkin and J. Power, &ldquo;Adequacy for Algebraic Effects,&rdquo; in " (I "Foundations of Software Science and Computation Structures") ", F. Honsell and M. Miculan, Eds., Berlin, Heidelberg: Springer Berlin Heidelberg, 2001, pp. 1&ndash;24.")
    (Bib 18 "T. Petricek, D. Orchard, and A. Mycroft, &ldquo;Coeffects: unified static analysis of context-dependence,&rdquo; in " (I "Proceedings of the 40th International Conference on Automata, Languages, and Programming - Volume Part II") ", in ICALP'13. Riga, Latvia: Springer-Verlag, 2013, pp. 385&ndash;397. doi: 10.1007/978-3-642-39212-2_35.")
    (Bib 19 "M. Gaboardi, S.-ya Katsumata, D. Orchard, F. Breuvart, and T. Uustalu, &ldquo;Combining effects and coeffects via grading,&rdquo; in " (I "Proceedings of the 21st ACM SIGPLAN International Conference on Functional Programming") ", in ICFP 2016. Nara, Japan: Association for Computing Machinery, 2016, pp. 476&ndash;489. doi: 10.1145/2951913.2951939.")
    (Bib 20 "A. Church, &ldquo;A Formulation of the Simple Theory of Types,&rdquo; " (I "The Journal of Symbolic Logic") ", vol. 5, no. 2, pp. 56&ndash;68, 1940, doi: 10.2307/2266170.")
    (Bib 21 "B. C. Pierce, " (I "Types and Programming Languages") ". MIT Press, 2002.")
    (Bib 22 "J. M. Lucassen and D. K. Gifford, &ldquo;Polymorphic Effect Systems,&rdquo; in " (I "Proceedings of the 15th ACM SIGPLAN-SIGACT Symposium on Principles of Programming Languages") ", in POPL '88. San Diego, California, USA: Association for Computing Machinery, 1988, pp. 47&ndash;57. doi: 10.1145/73560.73564.")
    (Bib 23 "P. Wadler, &ldquo;Monads for functional programming,&rdquo; in " (I "Program Design Calculi") ", M. Broy, Ed., Berlin, Heidelberg: Springer Berlin Heidelberg, 1993, pp. 233&ndash;264.")
    (Bib 24 "G. Plotkin and J. Power, &ldquo;Notions of Computation Determine Monads,&rdquo; in " (I "Foundations of Software Science and Computation Structures") ", Berlin, Heidelberg: Springer Berlin Heidelberg, 2002, pp. 342&ndash;356. doi: 10.1007/3-540-45931-6_24.")
    (Bib 25 "G. Plotkin and M. Pretnar, &ldquo;Handlers of Algebraic Effects,&rdquo; in " (I "Programming Languages and Systems (ESOP)") ", Berlin, Heidelberg: Springer Berlin Heidelberg, 2009, pp. 80&ndash;94. doi: 10.1007/978-3-642-00590-9_7.")
    (Bib 26 "M. Pretnar, &ldquo;An Introduction to Algebraic Effects and Handlers. Invited tutorial paper,&rdquo; " (I "Electron. Notes Theor. Comput. Sci.") ", vol. 319, no. C, pp. 19&ndash;35, Dec. 2015, doi: 10.1016/j.entcs.2015.12.003.")
    (Bib 27 "D. Leijen, &ldquo;Koka: Programming with Row Polymorphic Effect Types,&rdquo; " (I "Electronic Proceedings in Theoretical Computer Science") ", vol. 153, pp. 100&ndash;126, Jun. 2014, doi: 10.4204/eptcs.153.8.")
    (Bib 28 "D. Leijen, &ldquo;Type directed compilation of row-typed algebraic effects,&rdquo; in " (I "Proceedings of the 44th ACM SIGPLAN Symposium on Principles of Programming Languages") ", in POPL '17. Paris, France: Association for Computing Machinery, 2017, pp. 486&ndash;499. doi: 10.1145/3009837.3009872.")
    (Bib 29 "A. Bauer and M. Pretnar, &ldquo;Programming with algebraic effects and handlers,&rdquo; " (I "Journal of Logical and Algebraic Methods in Programming") ", vol. 84, no. 1, pp. 108&ndash;123, Jan. 2015, doi: 10.1016/j.jlamp.2014.02.001.")
    (Bib 30 "K. Sivaramakrishnan " (I "et al.") ", &ldquo;Retrofitting parallelism onto OCaml,&rdquo; " (I "Proc. ACM Program. Lang.") ", vol. 4, no. ICFP, Aug. 2020, doi: 10.1145/3408995.")
    (Bib 31 "T. Petricek, D. Orchard, and A. Mycroft, &ldquo;Coeffects: a calculus of context-dependent computation,&rdquo; in " (I "Proceedings of the 19th ACM SIGPLAN International Conference on Functional Programming") ", in ICFP '14. Gothenburg, Sweden: Association for Computing Machinery, 2014, pp. 123&ndash;135. doi: 10.1145/2628136.2628160.")
    (Bib 32 "T. Uustalu and V. Vene, &ldquo;Comonadic Notions of Computation,&rdquo; " (I "Electronic Notes in Theoretical Computer Science") ", vol. 203, no. 5, pp. 263&ndash;284, 2008, doi: 10.1016/j.entcs.2008.05.029.")
    (Bib 33 "A. Brunel, M. Gaboardi, D. Mazza, and S. Zdancewic, &ldquo;A Core Quantitative Coeffect Calculus,&rdquo; in " (I "Proceedings of the 23rd European Symposium on Programming Languages and Systems - Volume 8410") ", Berlin, Heidelberg: Springer-Verlag, 2014, pp. 351&ndash;370. doi: 10.1007/978-3-642-54833-8_19.")
    (Bib 34 "J. Reed and B. C. Pierce, &ldquo;Distance makes the types grow stronger: a calculus for differential privacy,&rdquo; " (I "SIGPLAN Not.") ", vol. 45, no. 9, pp. 157&ndash;168, Sep. 2010, doi: 10.1145/1932681.1863568.")
    (Bib 35 "M. Abadi, A. Banerjee, N. Heintze, and J. G. Riecke, &ldquo;A core calculus of dependency,&rdquo; in " (I "Proceedings of the 26th ACM SIGPLAN-SIGACT Symposium on Principles of Programming Languages") ", in POPL '99. San Antonio, Texas, USA: Association for Computing Machinery, 1999, pp. 147&ndash;160. doi: 10.1145/292540.292555.")
    (Bib 36 "D. E. Denning, &ldquo;A lattice model of secure information flow,&rdquo; " (I "Commun. ACM") ", vol. 19, no. 5, pp. 236&ndash;243, May 1976, doi: 10.1145/360051.360056.")
    (Bib 37 "U. Dal Lago and F. Gavazzo, &ldquo;A relational theory of effects and coeffects,&rdquo; " (I "Proc. ACM Program. Lang.") ", vol. 6, no. POPL, Jan. 2022, doi: 10.1145/3498692.")
    (Bib 38 "R. P. James and A. Sabry, &ldquo;Yield: Mainstream Delimited Continuations,&rdquo; in " (I "First International Workshop on the Theory and Practice of Delimited Continuations (TPDC 2011)") ", 2011, pp. 20&ndash;32. [Online]. Available: " (Url "https://homes.luddy.indiana.edu/sabry/files/yield.pdf"))
    (Bib 39 "M. Fowler, &ldquo;Inversion of Control Containers and the Dependency Injection pattern.&rdquo; [Online]. Available: " (Url "https://martinfowler.com/articles/injection.html"))
    (Bib 40 "A. M. Pitts and I. D. B. Stark, &ldquo;Observable Properties of Higher Order Functions that Dynamically Create Local Names, or What's New?,&rdquo; in " (I "Mathematical Foundations of Computer Science 1993 (MFCS 1993)") ", in Lecture Notes in Computer Science, vol. 711. Springer, 1993, pp. 122&ndash;141. doi: 10.1007/3-540-57182-5\\_8.")
    (Bib 41 "G. D. Plotkin, &ldquo;LCF Considered as a Programming Language,&rdquo; " (I "Theoretical Computer Science") ", vol. 5, no. 3, pp. 223&ndash;255, 1977, doi: 10.1016/0304-3975(77)90044-5.")
    (Bib 42 "D. R. Ghica, K. Muroya, and T. Waugh Ambridge, &ldquo;A Robust Graph-Based Approach to Observational Equivalence,&rdquo; " (I "Logical Methods in Computer Science") ", vol. 21, no. 2, p. 8:1&ndash;8:95, 2025, doi: 10.46298/LMCS-21(2:8)2025.")
    (Bib 43 "M. Shapiro, N. Preguiça, C. Baquero, and M. Zawirski, &ldquo;A Comprehensive Study of Convergent and Commutative Replicated Data Types,&rdquo; technical report RR-7506, 2011.")
    (Bib 44 "X. Leroy and S. Blazy, &ldquo;Formal Verification of a C-like Memory Model and Its Uses for Verifying Program Transformations,&rdquo; " (I "Journal of Automated Reasoning") ", vol. 41, no. 1, pp. 1&ndash;31, 2008, doi: 10.1007/s10817-008-9099-0.")
    (Bib 45 "A. T. Clements, M. F. Kaashoek, N. Zeldovich, R. T. Morris, and E. Kohler, &ldquo;The Scalable Commutativity Rule: Designing Scalable Software for Multicore Processors,&rdquo; in " (I "Proceedings of the 24th ACM Symposium on Operating Systems Principles") ", 2013, pp. 1&ndash;17. doi: 10.1145/2517349.2522712.")
    (Bib 46 "A. W. Mazurkiewicz, &ldquo;Trace Theory,&rdquo; in " (I "Petri Nets: Applications and Relationships to Other Models of Concurrency, Advances in Petri Nets 1986, Part II") ", in Lecture Notes in Computer Science, vol. 255. Springer, 1987, pp. 279&ndash;324. doi: 10.1007/3-540-17906-2_30.")
    (Bib 47 "U. A. Acar, G. E. Blelloch, and R. Harper, &ldquo;Adaptive functional programming,&rdquo; " (I "ACM Transactions on Programming Languages and Systems") ", vol. 28, no. 6, pp. 990&ndash;1034, 2006, doi: 10.1145/1186632.1186634.")
    (Bib 48 "webpack, &ldquo;Hot Module Replacement.&rdquo; [Online]. Available: " (Url "https://webpack.js.org/api/hot-module-replacement/"))
    (Bib 49 "Vite, &ldquo;HMR API.&rdquo; [Online]. Available: " (Url "https://vite.dev/guide/api-hmr"))
    (Bib 50 "E. N. (M. Elnozahy, L. Alvisi, Y.-M. Wang, and D. B. Johnson, &ldquo;A Survey of Rollback-Recovery Protocols in Message-Passing Systems,&rdquo; " (I "ACM Computing Surveys") ", vol. 34, no. 3, pp. 375&ndash;408, 2002, doi: 10.1145/568522.568525.")
    (Bib 51 "H. Garcia-Molina and K. Salem, &ldquo;Sagas,&rdquo; in " (I "Proceedings of the 1987 ACM SIGMOD International Conference on Management of Data") ", in SIGMOD '87. 1987, pp. 249&ndash;259. doi: 10.1145/38713.38742.")
    (Bib 52 "OSGi Alliance, " (I "OSGi Core Release 8") ". OSGi Alliance, 2020. [Online]. Available: " (Url "https://docs.osgi.org/specification/osgi.core/8.0.0/"))
    (Bib 53 "J. Kramer and J. Magee, &ldquo;The Evolving Philosophers Problem: Dynamic Change Management,&rdquo; " (I "IEEE Transactions on Software Engineering") ", vol. 16, no. 11, pp. 1293&ndash;1306, 1990, doi: 10.1109/32.60317.")
    (Bib 54 "Y. Vandewoude, P. Ebraert, Y. Berbers, and T. D'Hondt, &ldquo;Tranquility: A Low Disruptive Alternative to Quiescence for Ensuring Safe Dynamic Updates,&rdquo; " (I "IEEE Transactions on Software Engineering") ", vol. 33, no. 12, pp. 856&ndash;868, 2007, doi: 10.1109/tse.2007.70733.")
    (Bib 55 "J. S. Rellermeyer, G. Alonso, and T. Roscoe, &ldquo;R-OSGi: Distributed Applications Through Software Modularization,&rdquo; in " (I "Proceedings of the ACM/IFIP/USENIX 8th International Middleware Conference") ", in Middleware '07. 2007, pp. 1&ndash;20. doi: 10.1007/978-3-540-76778-7_1.")
    (Bib 56 "J. B. Dennis and E. C. Van Horn, &ldquo;Programming Semantics for Multiprogrammed Computations,&rdquo; " (I "Communications of the ACM") ", vol. 9, no. 3, pp. 143&ndash;155, 1966, doi: 10.1145/365230.365252.")
    (Bib 57 "M. S. Miller, K.-P. Yee, and J. Shapiro, &ldquo;Capability Myths Demolished,&rdquo; technical report SRL2003&ndash;2, 2003. [Online]. Available: " (Url "http://zesty.ca/capmyths/usenix.pdf"))
    (Bib 58 "R. N. M. Watson, J. Anderson, B. Laurie, and K. Kennaway, &ldquo;Capsicum: Practical Capabilities for UNIX,&rdquo; in " (I "Proceedings of the 19th USENIX Security Symposium") ", 2010, pp. 29&ndash;46. [Online]. Available: " (Url "https://www.usenix.org/legacy/events/sec10/tech/full_papers/Watson.pdf"))
    (Bib 59 "R. Wahbe, S. Lucco, T. E. Anderson, and S. L. Graham, &ldquo;Efficient Software-Based Fault Isolation,&rdquo; in " (I "Proceedings of the 14th ACM Symposium on Operating Systems Principles") ", in SOSP '93. 1993, pp. 203&ndash;216. doi: 10.1145/168619.168635.")
    (Bib 60 "A. Barth, A. P. Felt, P. Saxena, and A. Boodman, &ldquo;Protecting Browsers from Extension Vulnerabilities,&rdquo; in " (I "Proceedings of the 17th Annual Network and Distributed System Security Symposium") ", in NDSS '10. 2010. [Online]. Available: " (Url "https://www.ndss-symposium.org/ndss2010/protecting-browsers-extension-vulnerabilities/"))
    (Bib 61 "W. W. Ho and R. A. Olsson, &ldquo;An Approach to Genuine Dynamic Linking,&rdquo; " (I "Software: Practice and Experience") ", vol. 21, no. 4, pp. 375&ndash;390, 1991, doi: 10.1002/SPE.4380210404.")
    (Bib 62 "P. Wadler and S. Blott, &ldquo;How to Make Ad-hoc Polymorphism Less Ad Hoc,&rdquo; in " (I "Proceedings of the 16th ACM SIGPLAN-SIGACT Symposium on Principles of Programming Languages") ", in POPL '89. 1989, pp. 60&ndash;76. doi: 10.1145/75277.75283.")
    (Bib 63 "F. Klock and N. Matsakis, &ldquo;The Rust Language and Type System,&rdquo; in " (I "ACM SIGPLAN ML Family Workshop") ", Gothenburg, Sweden, Sep. 2014.")
    (Bib 64 "D. Dreyer, R. Harper, M. M. T. Chakravarty, and G. Keller, &ldquo;Modular Type Classes,&rdquo; in " (I "Proceedings of the 34th ACM SIGPLAN-SIGACT Symposium on Principles of Programming Languages") ", in POPL '07. 2007, pp. 63&ndash;70. doi: 10.1145/1190216.1190229.")
    (Bib 65 "Microsoft, &ldquo;Declaration Merging.&rdquo; [Online]. Available: " (Url "https://www.typescriptlang.org/docs/handbook/declaration-merging.html"))
    (Bib 66 "T. Van Cutsem and M. S. Miller, &ldquo;Proxies: Design Principles for Robust Object-oriented Intercession APIs,&rdquo; in " (I "Proceedings of the 6th Symposium on Dynamic Languages") ", in DLS '10. 2010, pp. 59&ndash;72. doi: 10.1145/1869631.1869638.")
    (Bib 67 "R. Hettinger, &ldquo;Descriptor HowTo Guide.&rdquo; [Online]. Available: " (Url "https://docs.python.org/3/howto/descriptor.html"))
    (Bib 68 "P. Maes, &ldquo;Concepts and Experiments in Computational Reflection,&rdquo; in " (I "Conference on Object-Oriented Programming Systems, Languages, and Applications (OOPSLA)") ", 1987, pp. 147&ndash;155. doi: 10.1145/38765.38821.")
    (Bib 69 "G. Bracha and D. M. Ungar, &ldquo;Mirrors: design principles for meta-level facilities of object-oriented programming languages,&rdquo; in " (I "Proceedings of the 19th Annual ACM SIGPLAN Conference on Object-Oriented Programming, Systems, Languages, and Applications (OOPSLA)") ", 2004, pp. 331&ndash;344. doi: 10.1145/1028976.1029004.")
    (Bib 70 "R. Rouvoy and P. Merle, &ldquo;Leveraging component-based software engineering with Fraclet,&rdquo; " (I "Annals of Telecommunications") ", vol. 64, no. 1&ndash;2, pp. 65&ndash;79, 2009, doi: 10.1007/s12243-008-0072-z.")
    (Bib 71 "E. Burmako, &ldquo;Scala Macros: Let Our Powers Combine!,&rdquo; in " (I "Proceedings of the 4th Workshop on Scala") ", in SCALA@ECOOP '13. 2013, p. 3:1&ndash;3:10. doi: 10.1145/2489837.2489840.")
    (Bib 72 "S. Raemaekers, A. van Deursen, and J. Visser, &ldquo;Semantic Versioning and Impact of Breaking Changes in the Maven Repository,&rdquo; " (I "Journal of Systems and Software") ", vol. 129, pp. 140&ndash;158, 2017, doi: 10.1016/j.jss.2016.04.008.")
    (Bib 73 "P. Lam, J. Dietrich, and D. J. Pearce, &ldquo;Putting the Semantics into Semantic Versioning,&rdquo; in " (I "Proceedings of the 2020 ACM SIGPLAN International Symposium on New Ideas, New Paradigms, and Reflections on Programming and Software") ", in Onward! '20. 2020, pp. 157&ndash;179. doi: 10.1145/3426428.3426922.")
    (Bib 74 "P. Abate, R. Di Cosmo, R. Treinen, and S. Zacchiroli, &ldquo;Dependency Solving: A Separate Concern in Component Evolution Management,&rdquo; " (I "Journal of Systems and Software") ", vol. 85, no. 10, pp. 2228&ndash;2240, 2012, doi: 10.1016/j.jss.2012.02.018.")
    (Bib 75 "L. Cardelli, &ldquo;Structural Subtyping and the Notion of Power Type,&rdquo; in " (I "Proceedings of the 15th ACM SIGPLAN-SIGACT Symposium on Principles of Programming Languages") ", in POPL '88. 1988, pp. 70&ndash;79. doi: 10.1145/73560.73566.")
    (Bib 76 "B. Meyer, &ldquo;Applying \"Design by Contract\",&rdquo; " (I "Computer") ", vol. 25, no. 10, pp. 40&ndash;51, 1992, doi: 10.1109/2.161279.")
    (Bib 77 "B. C. Pierce, &ldquo;Bounded Quantification is Undecidable,&rdquo; " (I "Information and Computation") ", vol. 112, no. 1, pp. 131&ndash;165, 1994, doi: 10.1006/inco.1994.1055.")
    (Bib 78 "A. Haas " (I "et al.") ", &ldquo;Bringing the web up to speed with WebAssembly,&rdquo; in " (I "Proceedings of the 38th ACM SIGPLAN Conference on Programming Language Design and Implementation (PLDI)") ", ACM, 2017, pp. 185&ndash;200. doi: 10.1145/3062341.3062363.")
    (Bib 79 "M. M. Swift, B. N. Bershad, and H. M. Levy, &ldquo;Improving the reliability of commodity operating systems,&rdquo; in " (I "Proceedings of the 19th ACM Symposium on Operating Systems Principles (SOSP)") ", ACM, 2003, pp. 207&ndash;222. doi: 10.1145/945445.945466.")
    (Bib 80 "M. M. Swift, M. Annamalai, B. N. Bershad, and H. M. Levy, &ldquo;Recovering device drivers,&rdquo; " (I "ACM Transactions on Computer Systems") ", vol. 24, no. 4, pp. 333&ndash;360, 2006, doi: 10.1145/1189256.1189257.")
    (Bib 81 "D. E. Porter, O. S. Hofmann, C. J. Rossbach, A. Benn, and E. Witchel, &ldquo;Operating System Transactions,&rdquo; in " (I "Proceedings of the 22nd ACM Symposium on Operating Systems Principles (SOSP)") ", ACM, 2009, pp. 161&ndash;176. doi: 10.1145/1629575.1629591.")
    (Bib 82 "O. Kiselyov and C.-chieh Shan, &ldquo;Delimited Continuations in Operating Systems,&rdquo; in " (I "Modeling and Using Context (CONTEXT 2007)") ", in Lecture Notes in Computer Science, vol. 4635. Springer, 2007, pp. 291&ndash;302. doi: 10.1007/978-3-540-74255-5_22.")
    (Bib 83 "E. Dolstra and A. Löh, &ldquo;NixOS: a purely functional Linux distribution,&rdquo; in " (I "Proceedings of the 13th ACM SIGPLAN International Conference on Functional Programming (ICFP)") ", ACM, 2008, pp. 367&ndash;378. doi: 10.1145/1411204.1411255.")
    (Bib 84 "ZIO, &ldquo;ZIO: Type-safe, composable asynchronous and concurrent programming for Scala.&rdquo; [Online]. Available: " (Url "https://zio.dev/"))
    (Bib 85 "Effect, &ldquo;Effect: A TypeScript library for building robust applications.&rdquo; [Online]. Available: " (Url "https://effect.website/"))
    (Bib 86 "G. Canti, &ldquo;fp-ts: Functional programming in TypeScript.&rdquo; [Online]. Available: " (Url "https://github.com/gcanti/fp-ts"))
    (Bib 87 "J. I. Brachthäuser, P. Schuster, and K. Ostermann, &ldquo;Effects as capabilities: effect handlers and lightweight effect polymorphism,&rdquo; " (I "Proc. ACM Program. Lang.") ", vol. 4, no. OOPSLA, 2020, doi: 10.1145/3428194.")
    (Bib 88 "J. I. Brachthäuser, P. Schuster, E. Lee, and A. Boruch-Gruszecki, &ldquo;Effects, capabilities, and boxes: from scope-based reasoning to type-based reasoning and back,&rdquo; " (I "Proc. ACM Program. Lang.") ", vol. 6, no. OOPSLA1, 2022, doi: 10.1145/3527320.")
    (Bib 89 "C. Heunen, R. Kaarsgaard, and M. Karvonen, &ldquo;Reversible Effects as Inverse Arrows,&rdquo; in " (I "Proceedings of the Thirty-Fourth Conference on the Mathematical Foundations of Programming Semantics (MFPS XXXIV)") ", in Electronic Notes in Theoretical Computer Science, vol. 341. 2018, pp. 179&ndash;199. doi: 10.1016/j.entcs.2018.11.009.")
    (Bib 90 "D. Orchard, V.-B. Liepelt, and H. Eades III, &ldquo;Quantitative program reasoning with graded modal types,&rdquo; " (I "Proc. ACM Program. Lang.") ", vol. 3, no. ICFP, 2019, doi: 10.1145/3341714.")
    (Bib 91 "R. Bianchini, F. Dagnino, P. Giannini, E. Zucca, and M. Servetto, &ldquo;Coeffects for sharing and mutation,&rdquo; " (I "Proc. ACM Program. Lang.") ", vol. 6, no. OOPSLA2, Oct. 2022, doi: 10.1145/3563319.")
    (Bib 92 "R. Bianchini, F. Dagnino, P. Giannini, and E. Zucca, &ldquo;A Java-like calculus with heterogeneous coeffects,&rdquo; " (I "Theoretical Computer Science") ", vol. 971, p. 114063, 2023, doi: 10.1016/j.tcs.2023.114063.")
    (Bib 93 "C. Torczon, E. Suárez Acevedo, S. Agrawal, J. Velez-Ginorio, and S. Weirich, &ldquo;Effects and Coeffects in Call-by-Push-Value,&rdquo; " (I "Proc. ACM Program. Lang.") ", vol. 8, no. OOPSLA2, Oct. 2024, doi: 10.1145/3689750.")
    (Bib 94 "R. Hirschfeld, P. Costanza, and O. Nierstrasz, &ldquo;Context-oriented Programming,&rdquo; " (I "Journal of Object Technology") ", vol. 7, no. 3, pp. 125&ndash;151, 2008, doi: 10.5381/jot.2008.7.3.a4.")
    (Bib 95 "P. Costanza and R. Hirschfeld, &ldquo;Language constructs for context-oriented programming: an overview of ContextL,&rdquo; in " (I "Proceedings of the 2005 Symposium on Dynamic Languages (DLS '05)") ", ACM, 2005, pp. 1&ndash;10. doi: 10.1145/1146841.1146842.")
    (Bib 96 "G. Salvaneschi, C. Ghezzi, and M. Pradella, &ldquo;Context-oriented programming: A software engineering perspective,&rdquo; " (I "Journal of Systems and Software") ", vol. 85, no. 8, pp. 1801&ndash;1817, 2012, doi: 10.1016/j.jss.2012.03.024.")
    (Bib 97 "G. Kiczales " (I "et al.") ", &ldquo;Aspect-Oriented Programming,&rdquo; in " (I "ECOOP'97 &mdash; Object-Oriented Programming, 11th European Conference") ", in Lecture Notes in Computer Science, vol. 1241. Springer, 1997, pp. 220&ndash;242. doi: 10.1007/BFb0053381.")
    (Bib 98 "G. Kiczales, E. Hilsdale, J. Hugunin, M. Kersten, J. Palm, and W. G. Griswold, &ldquo;An Overview of AspectJ,&rdquo; in " (I "ECOOP 2001 &mdash; Object-Oriented Programming, 15th European Conference") ", in Lecture Notes in Computer Science, vol. 2072. Springer, 2001, pp. 327&ndash;353. doi: 10.1007/3-540-45337-7_18.")
    (Bib 99 "A. Popovici, T. Gross, and G. Alonso, &ldquo;Dynamic Weaving for Aspect-Oriented Programming,&rdquo; in " (I "Proceedings of the 1st International Conference on Aspect-Oriented Software Development (AOSD 2002)") ", ACM, 2002, pp. 141&ndash;147. doi: 10.1145/508386.508404.")
    (Bib 100 "J. Bonér, &ldquo;What Are the Key Issues for Commercial AOP Use: How Does AspectWerkz Address Them?,&rdquo; in " (I "Proceedings of the 3rd International Conference on Aspect-Oriented Software Development (AOSD 2004)") ", ACM, 2004, pp. 5&ndash;6. doi: 10.1145/976270.976273.")
    (Bib 101 "M. Hicks, J. T. Moore, and S. Nettles, &ldquo;Dynamic Software Updating,&rdquo; in " (I "Proceedings of the ACM SIGPLAN 2001 Conference on Programming Language Design and Implementation") ", in PLDI '01. 2001, pp. 13&ndash;23. doi: 10.1145/378795.378798.")
    (Bib 102 "G. Stoyle, M. Hicks, G. Bierman, P. Sewell, and I. Neamtiu, &ldquo;Mutatis Mutandis: Safe and Predictable Dynamic Software Updating,&rdquo; in " (I "Proceedings of the 32nd ACM SIGPLAN-SIGACT Symposium on Principles of Programming Languages") ", in POPL '05. 2005, pp. 183&ndash;194. doi: 10.1145/1040305.1040321.")
    (Bib 103 "C. M. Hayden, K. Saur, E. K. Smith, and M. Hicks, &ldquo;Kitsune: Efficient, General-Purpose Dynamic Software Updating for C,&rdquo; " (I "ACM Trans. Program. Lang. Syst.") ", vol. 36, no. 4, 2014, doi: 10.1145/2629460.")
    (Bib 104 "M. Overeem, M. Spoor, and S. Jansen, &ldquo;The Dark Side of Event Sourcing: Managing Data Conversion,&rdquo; in " (I "IEEE 24th International Conference on Software Analysis, Evolution and Reengineering") ", in SANER '17. 2017, pp. 193&ndash;204. doi: 10.1109/SANER.2017.7884621.")
    (Bib 105 "E. Gamma, R. Helm, R. Johnson, and J. Vlissides, " (I "Design Patterns: Elements of Reusable Object-Oriented Software") ". Boston, MA: Addison-Wesley, 1994.")
    (Bib 106 "D. Leijen, &ldquo;Algebraic Effect Handlers with Resources and Deep Finalization,&rdquo; technical report MSR-TR-2018-10, Apr. 2018. [Online]. Available: " (Url "https://www.microsoft.com/en-us/research/publication/algebraic-effect-handlers-resources-deep-finalization/"))
    (Bib 107 "M. Fowler, &ldquo;Event Sourcing.&rdquo; 2005.")
    (Bib 108 "J. Lee, J. Ahn, and K. Yi, &ldquo;React-tRace: A Semantics for Understanding React Hooks,&rdquo; " (I "Proc. ACM Program. Lang.") ", vol. 9, no. OOPSLA2, pp. 471&ndash;498, 2025, doi: 10.1145/3763067.")
    (Bib 109 "N. Shavit and D. Touitou, &ldquo;Software Transactional Memory,&rdquo; in " (I "Proceedings of the Fourteenth Annual ACM Symposium on Principles of Distributed Computing") ", in PODC '95. 1995, pp. 204&ndash;213. doi: 10.1145/224964.224987.")
    (Bib 110 "T. Harris, S. Marlow, S. Peyton Jones, and M. Herlihy, &ldquo;Composable Memory Transactions,&rdquo; in " (I "Proceedings of the Tenth ACM SIGPLAN Symposium on Principles and Practice of Parallel Programming") ", in PPoPP '05. 2005, pp. 48&ndash;60. doi: 10.1145/1065944.1065952.")
    (Bib 111 "M. Herlihy and J. E. B. Moss, &ldquo;Transactional Memory: Architectural Support for Lock-Free Data Structures,&rdquo; in " (I "Proceedings of the 20th Annual International Symposium on Computer Architecture") ", in ISCA '93. 1993, pp. 289&ndash;300. doi: 10.1145/165123.165164.")
    (Bib 112 "R. Landauer, &ldquo;Irreversibility and Heat Generation in the Computing Process,&rdquo; " (I "IBM Journal of Research and Development") ", vol. 5, no. 3, pp. 183&ndash;191, 1961, doi: 10.1147/rd.53.0183.")
    (Bib 113 "C. H. Bennett, &ldquo;Logical Reversibility of Computation,&rdquo; " (I "IBM Journal of Research and Development") ", vol. 17, no. 6, pp. 525&ndash;532, 1973, doi: 10.1147/rd.176.0525.")
    (Bib 114 "T. Yokoyama and R. Glück, &ldquo;A Reversible Programming Language and its Invertible Self-Interpreter,&rdquo; in " (I "Proceedings of the 2007 ACM SIGPLAN Workshop on Partial Evaluation and Semantics-Based Program Manipulation") ", in PEPM '07. 2007, pp. 144&ndash;153. doi: 10.1145/1244381.1244404.")
    (Bib 115 "V. Danos and J. Krivine, &ldquo;Reversible Communicating Systems,&rdquo; in " (I "CONCUR 2004 &mdash; Concurrency Theory, 15th International Conference") ", in Lecture Notes in Computer Science, vol. 3170. Springer, 2004, pp. 292&ndash;307. doi: 10.1007/978-3-540-28644-8_19.")
    (Bib 116 "I. Phillips and I. Ulidowski, &ldquo;Reversing Algebraic Process Calculi,&rdquo; in " (I "Foundations of Software Science and Computation Structures, 9th International Conference (FOSSACS 2006)") ", in Lecture Notes in Computer Science, vol. 3921. Springer, 2006, pp. 246&ndash;260. doi: 10.1007/11690634_17.")
    (Bib 117 "P. Wadler, &ldquo;Linear Types Can Change the World!,&rdquo; in " (I "Programming Concepts and Methods: Proceedings of the IFIP Working Group 2.2/2.3 Working Conference") ", North-Holland, 1990, pp. 561&ndash;581. [Online]. Available: " (Url "https://homepages.inf.ed.ac.uk/wadler/papers/linear/linear.ps"))
    (Bib 118 "D. Kim and M. C. Rinard, &ldquo;Verification of Semantic Commutativity Conditions and Inverse Operations on Linked Data Structures,&rdquo; in " (I "Proceedings of the 32nd ACM SIGPLAN Conference on Programming Language Design and Implementation") ", 2011, pp. 528&ndash;541. doi: 10.1145/1993498.1993561.")
    (Bib 119 "A. Lenharth, V. S. Adve, and S. T. King, &ldquo;Recovery domains: an organizing principle for recoverable operating systems,&rdquo; in " (I "Proceedings of the 14th International Conference on Architectural Support for Programming Languages and Operating Systems (ASPLOS)") ", ACM, 2009, pp. 49&ndash;60. doi: 10.1145/1508244.1508251.")
    (Bib 120 "C. Walls, " (I "Spring in Action") ", 6th ed. Manning Publications, 2022. [Online]. Available: " (Url "https://www.manning.com/books/spring-in-action-sixth-edition"))
    (Bib 121 "C. Escoffier, R. S. Hall, and P. Lalanda, &ldquo;iPOJO: an Extensible Service-Oriented Component Framework,&rdquo; in " (I "IEEE International Conference on Services Computing") ", 2007, pp. 474&ndash;481. doi: 10.1109/SCC.2007.74.")
    (Bib 122 "H. Cervantes and R. S. Hall, &ldquo;Autonomous Adaptation to Dynamic Availability Using a Service-Oriented Component Model,&rdquo; in " (I "Proceedings of the 26th International Conference on Software Engineering") ", in ICSE '04. 2004, pp. 614&ndash;623. doi: 10.1109/ICSE.2004.1317483.")
    (Bib 123 "C. Elliott and P. Hudak, &ldquo;Functional Reactive Animation,&rdquo; in " (I "Proceedings of the Second ACM SIGPLAN International Conference on Functional Programming") ", in ICFP '97. 1997, pp. 263&ndash;273. doi: 10.1145/258948.258973.")
    (Bib 124 "G. H. Cooper and S. Krishnamurthi, &ldquo;Embedding Dynamic Dataflow in a Call-by-Value Language,&rdquo; in " (I "Programming Languages and Systems (ESOP 2006)") ", in Lecture Notes in Computer Science, vol. 3924. Springer, 2006, pp. 294&ndash;308. doi: 10.1007/11693024_20.")
    (Bib 125 "I. Maier and M. Odersky, &ldquo;Deprecating the Observer Pattern with Scala.React,&rdquo; technical report EPFL-REPORT-176887, 2012. [Online]. Available: " (Url "https://infoscience.epfl.ch/record/176887"))
    (Bib 126 "E. Bainomugisha, A. L. Carreton, T. Van Cutsem, W. De Meuter, and others, &ldquo;A Survey on Reactive Programming,&rdquo; " (I "ACM Comput. Surv.") ", vol. 45, no. 4, 2013, doi: 10.1145/2501654.2501666.")
    (Bib 127 "A. Margara and G. Salvaneschi, &ldquo;On the Semantics of Distributed Reactive Programming: The Cost of Consistency,&rdquo; " (I "IEEE Trans. Software Eng.") ", vol. 44, no. 7, pp. 689&ndash;711, 2018, doi: 10.1109/TSE.2018.2833109.")))
   )))
