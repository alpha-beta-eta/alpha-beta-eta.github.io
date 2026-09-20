#lang racket
(provide control_structures.html)
(require SMathML "control_structures_figures.rkt")
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...)
     (Table
      (Tr (Td x) ...)
      ...))))
(define (Row . x*) (apply Tr (map Td x*)))
(define (Href url . html*)
  (keyword-apply A '(#:attr*) `(((href ,url))) html*))
(define (Center . html*)
  (keyword-apply Div '(#:attr*) '(((style "text-align: center"))) html*))
(define (CTable #:attr* [attr* '()] . html*)
  (keyword-apply Table '(#:attr*) `(((style "margin: auto") . ,attr*)) html*))
(define ((Color c) . html*)
  (keyword-apply Span '(#:attr*) `(((style ,(string-append "color: " c)))) html*))
(define Green (Color "#5BD35B"))
(define Red (Color "#FF6B6B"))
(define Blue (Color "#6EA8FE"))
(define (Ms s n) (: (I s) (Sub n)))
(define (Cs n) (Ms "s" n))
(define (Cbe n) (Ms "be" n))
(define split1 (&split 1))
(define split2 (&split 2))
(define split8 (&split 8))
(define (kw s) (Mi s))
(define (It s) (Mi s #:attr* '((mathvariant "italic"))))
(define (Tt s) (Mi s #:attr* '((mathvariant "monospace"))))
(define (Bi s) (Mi s #:attr* '((mathvariant "bold-italic"))))
(define $begin (kw "begin"))
(define $end (kw "end"))
(define $while (kw "while"))
(define $do (kw "do"))
(define $for (kw "for"))
(define $step (kw "step"))
(define $until (kw "until"))
(define $goto (kw "goto"))
(define $go (kw "go"))
(define $to (kw "to"))
(define $fi (kw "fi"))
(define $proc (It "proc"))
(define $be (It "be"))
(define $be_1 (_ $be $1))
(define $be_2 (_ $be $2))
(define $be_n (_ $be $n))
(define $be^ (&prime $be))
(define $gbar (Mo "&#x2AFF;"))
(define $star (Mo "*"))
(define $bang (Mo "!"))
(define $qmark (Mo "?"))
(define $ndash (Mo "&ndash;"))
(define $swarr (Mo "&swarr;"))
(define $searr (Mo "&searr;"))
(define $UnderBrace (Mo "&UnderBrace;"))
(define $L:script_1 (_ $L:script $1))
(define $L:script_2 (_ $L:script $2))
(define $C:script_1 (_ $C:script $1))
(define $C:script_2 (_ $C:script $2))
(define (alt . x*)
  (apply : (add-between x* $\|)))
(define (Tab align #:attr* [attr* '()] . row*)
  `(mtable ((columnalign ,align) . ,attr*)
           . ,(map (lambda (r)
                     `(mtr () . ,(map (lambda (c) `(mtd () ,c)) r)))
                   row*)))
(define (Lbl s) (Mtext (string-append "(" s ")")))
(define $let (kw "let"))
(define $in* (kw "in"))
(define $rec (kw "rec"))
(define $andk (kw "and"))
(define $nil (kw "nil"))
(define $cons (kw "cons"))
(define $head (kw "head"))
(define $tail (kw "tail"))
(define $lazy (kw "lazy"))
(define $op (It "op"))
(define $op* (^ $op $star))
(define $eval (Tt "eval"))
(define $def* (It "def"))
(define $ell (Mi "&ell;"))
(define $ell_1 (_ $ell $1))
(define $ell_2 (_ $ell $2))
(define $≜ (Mo "&triangleq;"))
(define $e^^ (&Prime $e))
(define $C^^ (&Prime $C))
(define $->eps (^ $-> $epsilon))
(define $->* (^ $-> $star))
(define $->+ (^ $-> $+))
(define $->fin (^ $-> (Mtext "fin")))
(define $->adm (^ $-> (It "adm")))
(define $=adm (^ $= (It "adm")))
(define $->v (_ $-> $v))
(define $->v* (_^ $-> $v $star))
(define $->n* (_^ $-> $n $star))
(define $~> (Mo "&zigrarr;"))
(define $approx (Mo "&approx;"))
(define $!approx (Mo "&napprox;"))
(define $par (Mo "&parallel;"))
(define $subty (Mo "&lt;:"))
(define $sep (Mo "&lowast;"))
(define $wand (Mo "&minus;&lowast;"))
(define $nlArr (Mo "&nlArr;"))
(define $nrArr (Mo "&nrArr;"))
(define $mod (Mi "mod"))
(define-infix*
  (&star $star)
  (&->eps $->eps)
  (&->* $->*)
  (&->+ $->+)
  (&->fin $->fin)
  (&->adm $->adm)
  (&=adm $=adm)
  (&->v $->v)
  (&->v* $->v*)
  (&->n* $->n*)
  (&~> $~>)
  (&≜ $≜)
  (&approx $approx)
  (&!approx $!approx)
  (&par $par)
  (&subty $subty)
  (&sep $sep)
  (&wand $wand))
(define $hole (bra0 $))
(define (Plug C e) (: C (bra0 e)))
(define (Subst e x e1) (: e (bra0 (&:= x e1))))
(define (Lam x . e*) (: $lambda x $. (apply split2 e*)))
(define (Ap . x*) (apply split2 x*))
(define (If a b c) (split2 $if a $then b $else c))
(define (Let x e1 e2) (split2 $let (&= x e1) $in* e2))
(define (LetRec x e1 e2) (split2 $let $rec (&= x e1) $in* e2))
(define (Prog . x*) (cur0 (apply &\; x*)))
(define (Rule . j*)
  (define-values (p* c*) (split-at-right j* 1))
  (~ #:attr* '((displaystyle "true")) (apply (&split 4) p*) (car c*)))
(define (Txt . x*)
  (apply : (map (lambda (x) (if (string? x) (Mtext x) x)) x*)))
(define $quad (Mspace #:attr* '((width "1em"))))
(define (Side . x*) (: $quad (apply Txt x*)))
(define (BigPar s) (Mo s #:attr* '((stretchy "true") (symmetric "true") (minsize "7em"))))
(define (Den . x*) (&db0 (apply : x*)))
(define (DenAp x . arg*) (apply Ap (Den x) arg*))
(define (Cps e) (app $C:script e))
(define (Cbn e) (app $N:script e))
(define (Cps1 e k) (appl $C:script_1 e k))
(define (Cps2 e) (app $C:script_2 e))
(define (Ers e) (app $E:script e))
(define (Mon e) (app $M:script e))
(define (Psi e) (app Ψ e))
(define (Upd s x v) (: s (bra0 (&\|-> x v))))
(define (Mod x y) (split2 x $mod y))
(define $lfp (Bi "lfp"))
(define (BIf a b c) (split2 (Bi "if") a (Bi "then") b (Bi "else") c))
(define $Btrue (Bi "true"))
(define $Bfalse (Bi "false"))
(define $Store (It "Store"))
(define $Int (It "Int"))
(define $Res (It "Res"))
(define $Env (It "Env"))
(define $Label (It "Label"))
(define $Variable (It "Variable"))
(define $skip (kw "skip"))
(define $break* (kw "break"))
(define $notk (kw "not"))
(define $intk (Tt "int"))
(define (Ubrace x label) (__ (__ x $UnderBrace) label))
(define (pp l) (Mrow #:attr* '((mathcolor "#6E6EDB")) (@ (It l))))
(define (Post s l) (^ s (pp l)))
(define (PreP s l) (Mmultiscripts s (Mprescripts) '(none ()) (pp l)))
(define (Cases . row*)
  (: $lc (apply Tab "left left" row*)))
(define $callcc (kw "callcc"))
(define $throw* (kw "throw"))
(define $delim (kw "delim"))
(define $capture (kw "capture"))
(define (RedM x) (Mrow #:attr* '((mathcolor "red")) x))
(define $raise* (kw "raise"))
(define $try* (kw "try"))
(define $with* (kw "with"))
(define $match* (kw "match"))
(define $exnk (Tt "exn"))
(define $unitk (Tt "unit"))
(define (Try e1 x e2) (split2 $try* e1 $with* (&-> x e2)))
(define (Match e . case*) (split2 $match* e $with* (apply alt case*)))
(define (Case p e) (&-> p e))
(define $perform* (kw "perform"))
(define $continue* (kw "continue"))
(define $handle* (kw "handle"))
(define (Handle e r f) (split2 $handle* e $with* (&cm r f)))
(define $e_ret (_ $e (It "ret")))
(define $e_eff (_ $e (It "eff")))
(define $k_0^ (_prime $k $0))
(define $h_0^ (_prime $h $0))
(define $k_m^ (_prime $k $m))
(define $h_m^ (_prime $h $m))
(define $val* (kw "val"))
(define (Do x M N) (split2 $do (&lArr x M) $in* N))
(define $ret* (Tt "ret"))
(define $bind* (Tt "bind"))
(define (Ty . x*)
  (define-values (a* b*) (split-at-right x* 1))
  (&entailL (apply &cm a*) (car b*)))
(define (Up* t) (: $uarr t))
(define (UUp t) (: $uArr t))
(define (Inj i v) (app (_ (Tt "inj") i) v))
(define $Exn (It "Exn"))
(define $Cont (It "Cont"))
(define $RefT (It "Ref"))
(define $StringT (It "String"))
(define $UnitT (It "Unit"))
(define $State (It "State"))
(define $unit* (Tt "()"))
(define $01 (bra0 (&cm $0 $1)))
(define $Loc (It "Loc"))
(define $Val (It "Val"))
(define $Eff (It "Eff"))
(define $Type (It "Type"))
(define $phi* (Mi "&phiv;"))
(define (Vec x) (^^ x $->))
(define $vec-v (Vec $v))
(define $vec-x (Vec $x))
(define (EffOp F args y M) (app F (&\; args (: y $. M))))
(define (EffOp0 F args) (app F args))
(define (Star v) (^ v $star))
(define $us (Mi "_"))
(define (With H M) (split2 $with* H $handle* M))
(define (Sub* x s) (_ x (It s)))
(define (EArr s p t) (: s $ndash (bra0 p) $-> t))
(define (TE t p) (: t $bang p))
(define $Pre (Tt "Pre"))
(define $Abs (Tt "Abs"))
(define (Pre* t) (app $Pre t))
(define (RowE F p rest) (&\; (&: F p) rest))
(define (LRule label . j*) (split2 (apply Rule j*) (Lbl label)))
(define (LAx label x) (split2 x (Lbl label)))
(define (TyR G a e t b) (&entailL (&\; G a) (&: e (&\; t b))))
(define (SArr s a t b) (&-> (&\; s a) (&\; t b)))
(define $boolk (Tt "bool"))
(define $cont* (Tt "cont"))
(define $eff* (Tt "eff"))
(define $prompt* (Tt "prompt"))
(define (HT P c Q) (split1 (cur0 P) c (cur0 Q)))
(define (HS P c Q) (split1 (bra0 P) c (bra0 Q)))
(define (HQ P c Q J) (split1 (cur0 P) c (cur0 Q) (cur0 J)))
(define (MapTo K P) (bra0 (&\|-> K P)))
(define $norm (Tt "norm"))
(define (Exit s x) (app (Tt s) x))
(define $emp (Tt "emp"))
(define (Pure . x*) (ang0 (apply : x*)))
(define (Pt l v) (&\|-> l v))
(define $lwb0 (Mo "&#x2983;" #:attr* '((stretchy "false"))))
(define $rwb0 (Mo "&#x2984;" #:attr* '((stretchy "false"))))
(define (cur2 x) (Mrow $lwb0 x $rwb0))
(define (HH P p Q) (split1 (cur2 P) p (cur2 Q)))
(define (PQ Psi Q) (split1 (ang0 Psi) (cur0 Q)))
(define (HP P e Psi Q) (split1 (cur0 P) e (PQ Psi Q)))
(define $iscont (It "iscont"))
(define (IsCont . x*) (apply split2 $iscont x*))
(define $ishandler (It "ishandler"))
(define $allows (It "allows"))
(define (Allows Psi Fv Q) (split2 Psi $allows Fv (cur0 Q)))
(define (Proto x Fv P y w Q)
  (split1 (: $bang x) Fv (: (cur0 P) $.) (: $qmark y) (@ w) (cur0 Q)))
(define $alloc (kw "alloc"))
(define $free* (kw "free"))
(define $ref* (kw "ref"))
(define $call1cc (kw "call1cc"))
(define $discard (kw "discard"))
(define $discontinue (kw "discontinue"))
(define (Deref x) (: $bang x))
(define $incr (Tt "incr"))
(define $swap (Tt "swap"))
(define $tally (Tt "tally"))
(define $yield (Tt "yield"))
(define $ready (Tt "ready"))
(define $terminate (Tt "terminate"))
(define $coroutine (Tt "coroutine"))
(define $Flip (Tt "Flip"))
(define $Abort (Tt "Abort"))
(define $Next (Tt "Next"))
(define $Reset (Tt "Reset"))
(define $Count (It "Count"))
(define Ψ_1 (_ Ψ $1))
(define Ψ_2 (_ Ψ $2))
(define Ψ^ (&prime Ψ))
(define (Ind k . x*) (apply : (Mspace #:attr* `((width ,(format "~aem" k)))) x*))
(define (Call f) (: f $unit*))
(define (TR P e Q) (list (cur0 P) (split1 e (cur0 Q))))
(define (Fa x . p*) (split1 (: $forall x $cm) (apply : p*)))
(define (Ex x . p*) (split1 (: $exists x $cm) (apply : p*)))
(define $Pure (Tt "Pure"))
(define $Op (Tt "Op"))
(define $set (Tt "set"))
(define $run (Tt "run"))
(define $get (Tt "get"))
(define $choose (Tt "choose"))
(define $fold (Tt "fold"))
(define $list (Tt "list"))
(define $Get (Tt "Get"))
(define $Set (Tt "Set"))
(define $Fail (Tt "Fail"))
(define $fail (Tt "fail"))
(define $string (Tt "string"))
(define $flip (Tt "flip"))
(define $fmap (Tt "fmap"))
(define $state (Tt "state"))
(define $ref (Tt "ref"))
(define $map (Tt "map"))
(define $fix (Tt "fix"))
(define $case (Tt "case"))
(define $use (Tt "use"))
(define $obs (Tt "obs"))
(define $nondet (Tt "nondet"))
(define $lookup (Tt "lookup"))
(define $continuation (Tt "continuation"))
(define $assign (Tt "assign"))
(define $Error (Tt "Error"))
(define $Choose (Tt "Choose"))
(define $C5 (Tt "C5"))
(define $C2 (Tt "C2"))
(define $B5 (Tt "B5"))
(define $B2 (Tt "B2"))
(define $Fib (It "Fib"))
(define $fact (It "fact"))
(define $Exp (It "Exp"))
(define $stop (It "stop"))
(define $Odd (It "Odd"))
(define $Even (It "Even"))
(define $Map (It "Map"))
(define $Fold (It "Fold"))
(define $Compose (It "Compose"))
(define $call (kw "call"))
(define-@lized-op*
  (@\; &\;)
  (@cup &cup)
  (@Lam Lam)
  (@Ap Ap)
  (@If If)
  (@Let Let)
  (@Try Try)
  (@Do Do)
  (@Fa Fa)
  (@Plug Plug)
  (@Upd Upd)
  (@Inj Inj)
  (@DenAp DenAp)
  (@EArr EArr)
  (@SArr SArr)
  (@RowE RowE))
(define rs:pure (LRule "pure" (&=> $P (Ap $Q $v)) (HT $P $v $Q)))
(define rs:let (LRule "let" (HT $P $e_1 $R) (Fa $v (HT (Ap $R $v) (Subst $e_2 $x $v) $Q)) (HT $P (Let $x $e_1 $e_2) $Q)))
(define rs:fun (LRule "fun" (HT $P (Subst $e $x $v) $Q) (HT $P (Ap (@Lam $x $e) $v) $Q)))
(define rs:cond (LRule "cond" (HT (&sep $P (Pure (&= $v $true))) $e_1 $Q) (HT (&sep $P (Pure (&= $v $false))) $e_2 $Q) (HT $P (If $v $e_1 $e_2) $Q)))
(define rs:alloc (LAx "alloc" (HT $emp $alloc (Lam $ell (Pt $ell $us)))))
(define rs:deref (LAx "deref" (HT (Pt $ell $v) (Deref $ell) (Lam $r (&sep (Pure (&= $r $v)) (Pt $ell $v))))))
(define rs:assign (LAx "assign" (HT (Pt $ell $us) (&:= $ell $v) (Lam $us (Pt $ell $v)))))
(define rs:free (LAx "free" (HT (Pt $ell $us) (Ap $free* $ell) (Lam $us $emp))))
(define rs:frame (LRule "frame" (HT $P $e $Q) (HT (&sep $P $R) $e (Lam $v (&sep (Ap $Q $v) $R)))))
(define rs:conseq (LRule "consequence" (&=> $P $P^) (HT $P^ $e $Q^) (Fa $v (&=> (Ap $Q^ $v) (Ap $Q $v))) (HT $P $e $Q)))
(define rs:seq (LRule "seq" (HT $P $e_1 (Lam $us $R)) (HT $R $e_2 $Q) (HT $P (&\; $e_1 $e_2) $Q)))
(define :call/cc (Code "call/cc"))
(define :goto (Code "goto"))
(define :call1cc (Code "call1cc"))
(define :if (Code "if"))
(define :then (Code "then"))
(define :else (Code "else"))
(define :for (Code "for"))
(define :while (Code "while"))
(define :call-with-current-continuation (Code "call-with-current-continuation"))
(define :out (Code "out"))
(define :imul (Code "imul"))
(define :edx (Code "edx"))
(define :jnz (Code "jnz"))
(define :mov (Code "mov"))
(define :jmp (Code "jmp"))
(define :again (Code "again"))
(define :begin_loop (Code "begin_loop"))
(define :end_loop (Code "end_loop"))
(define :X1 (Code "X1"))
(define :X2 (Code "X2"))
(define :DO (Code "DO"))
(define :I (Code "I"))
(define :N (Code "N"))
(define :GOTO (Code "GOTO"))
(define :Y (Code "Y"))
(define :X (Code "X"))
(define :IF (Code "IF"))
(define :ELSE (Code "ELSE"))
(define :m (Code "m"))
(define :n (Code "n"))
(define :p (Code "p"))
(define :a (Code "a"))
(define :case (Code "case"))
(define :switch (Code "switch"))
(define :match (Code "match"))
(define :do (Code "do"))
(define :repeat (Code "repeat"))
(define :until (Code "until"))
(define :true (Code "true"))
(define :exit (Code "exit"))
(define :break (Code "break"))
(define :continue (Code "continue"))
(define :next (Code "next"))
(define :pc (Code "pc"))
(define :return (Code "return"))
(define :A (Code "A"))
(define :B (Code "B"))
(define :C (Code "C"))
(define :call (Code "call"))
(define :CALL (Code "CALL"))
(define :QUADRATIC (Code "QUADRATIC"))
(define :COMMON (Code "COMMON"))
(define :D (Code "D"))
(define :x1 (Code "x1"))
(define :x2 (Code "x2"))
(define :quadratic (Code "quadratic"))
(define :b (Code "b"))
(define :c (Code "c"))
(define :interpolate (Code "interpolate"))
(define :test (Code "test"))
(define :k (Code "k"))
(define :i (Code "i"))
(define :F (Code "F"))
(define :J (Code "J"))
(define :h (Code "h"))
(define :f (Code "f"))
(define :g (Code "g"))
(define :j (Code "j"))
(define :terminate (Code "terminate"))
(define :throw (Code "throw"))
(define :try (Code "try"))
(define :List.iter (Code "List.iter"))
(define :t (Code "t"))
(define :hasNext (Code "hasNext"))
(define :map (Code "map"))
(define :Done (Code "Done"))
(define :x (Code "x"))
(define :yield (Code "yield"))
(define :elements (Code "elements"))
(define :produce (Code "produce"))
(define :let (Code "let"))
(define :catch (Code "catch"))
(define :skip (Code "skip"))
(define :end (Code "end"))
(define :int (Code "int"))
(define :cps_fact (Code "cps_fact"))
(define :tree_iter (Code "tree_iter"))
(define :ready (Code "ready"))
(define :count (Code "count"))
(define :k1 (Code "k1"))
(define :r (Code "r"))
(define :false (Code "false"))
(define :fail (Code "fail"))
(define :lo (Code "lo"))
(define :hi (Code "hi"))
(define :callcc (Code "callcc"))
(define :pred (Code "pred"))
(define :tree_search (Code "tree_search"))
(define :None (Code "None"))
(define :exn (Code "exn"))
(define :handler (Code "handler"))
(define :k2 (Code "k2"))
(define :assert_ (Code "assert_"))
(define :choose (Code "choose"))
(define :raise (Code "raise"))
(define :l (Code "l"))
(define :delim (Code "delim"))
(define :control (Code "control"))
(define :prompt (Code "prompt"))
(define :shift (Code "shift"))
(define :reset (Code "reset"))
(define :capture (Code "capture"))
(define :delimcc (Code "delimcc"))
(define :control0 (Code "control0"))
(define :shift0 (Code "shift0"))
(define :tree_enumerator (Code "tree_enumerator"))
(define :More (Code "More"))
(define :printf (Code "printf"))
(define :d1 (Code "d1"))
(define :d2 (Code "d2"))
(define :d3 (Code "d3"))
(define :Unchanged (Code "Unchanged"))
(define :run (Code "run"))
(define :pair_map (Code "pair_map"))
(define :V (Code "V"))
(define :E (Code "E"))
(define :with (Code "with"))
(define :signals (Code "signals"))
(define :std::unexpected (Code "std::unexpected"))
(define :noexcept (Code "noexcept"))
(define :throws (Code "throws"))
(define :RuntimeException (Code "RuntimeException"))
(define :Error (Code "Error"))
(define :IOException (Code "IOException"))
(define :writeList (Code "writeList"))
(define :sort (Code "sort"))
(define :compare (Code "compare"))
(define :CanThrow-E (Code "CanThrow[E]"))
(define :CanThrow (Code "CanThrow"))
(define :q (Code "q"))
(define :parse_int (Code "parse_int"))
(define :Conversion_error (Code "Conversion_error"))
(define :lst (Code "lst"))
(define :sum_stringlist (Code "sum_stringlist"))
(define :safe_sum_stringlist (Code "safe_sum_stringlist"))
(define :perform (Code "perform"))
(define :eff (Code "eff"))
(define :Print (Code "Print"))
(define :discontinue (Code "discontinue"))
(define :Next (Code "Next"))
(define :Yield (Code "Yield"))
(define :Terminate (Code "Terminate"))
(define :send (Code "send"))
(define :recv (Code "recv"))
(define :ch (Code "ch"))
(define :v (Code "v"))
(define :sn (Code "sn"))
(define :handle (Code "handle"))
(define :bool (Code "bool"))
(define :ret (Code "ret"))
(define :bind (Code "bind"))
(define :val (Code "val"))
(define :get (Code "get"))
(define :set (Code "set"))
(define :print (Code "print"))
(define :ys (Code "ys"))
(define :Nothing (Code "Nothing"))
(define :Pure (Code "Pure"))
(define :Get (Code "Get"))
(define :Op (Code "Op"))
(define :fmap (Code "fmap"))
(define :Flip (Code "Flip"))
(define :fold (Code "fold"))
(define :Tau (Code "Tau"))
(define :flip (Code "flip"))
(define :state (Code "state"))
(define :Throwable (Code "Throwable"))
(define :r.current (Code "r.current"))
(define :use_impure (Code "use_impure"))
(define :use (Code "use"))
(define :set_to_zero (Code "set_to_zero"))
(define :coroutine (Code "coroutine"))
(define :obs (Code "obs"))
(define :data (Code "data"))
(define :full (Code "full"))
(define :consume (Code "consume"))
(define :tally (Code "tally"))
(define :unit (Code "unit"))
(define :Abort (Code "Abort"))
(define control_structures.html
  (TnTmPrelude
   #:title "编程语言中的控制结构"
   #:css "styles.css"
   (H1. "编程语言中的控制结构")
   (P "Xavier Leroy (xavierleroy.org). 原文标题为"
      (Q "Control structures in programming languages: from goto to algebraic effects")
      ", 本页译自其在线版本"
      (Href "https://xavierleroy.org/control-structures/book/" "https://xavierleroy.org/control-structures/book/")
      ".")
   (H2 "翻译术语对照")
   (set-attr*
    (SimpleTable
     ("英文" "中文")
     ("control structure" "控制结构")
     ("control flow" "控制流")
     ("street organ / Jacquard loom" "街头风琴 / Jacquard提花织机")
     ("punched card" "穿孔卡片")
     ("actor" "演员")
     ("program counter (PC)" "程序计数器")
     ("branch instruction" "分支指令")
     ("conditional branch" "条件分支")
     ("self-modifying code" "自修改代码")
     ("instruction set architecture (ISA)" "指令集架构")
     ("assembly language / assembler" "汇编语言 / 汇编器")
     ("mnemonic" "助记符")
     ("label" "标签")
     ("macro-assembler / macro-instruction" "宏汇编器 / 宏指令")
     ("flowchart" "流程图")
     ("counted loop" "计数循环")
     ("general loop" "通用循环")
     ("computed jump" "计算跳转")
     ("three-way arithmetic branch" "三路算术分支")
     ("block-structured" "块结构的")
     ("statement" "语句")
     ("conditional" "条件语句")
     ("scope" "作用域")
     ("compositionality" "组合性")
     ("guard / Guarded Command Language" "卫式 / 卫式命令语言")
     ("loop and a half" "一个半循环")
     ("early exit" "提前退出")
     ("multi-level exit" "多层退出")
     ("structured control instruction" "结构化控制指令")
     ("generator" "生成器")
     ("structured programming" "结构化编程")
     ("goto elimination problem" "goto消除问题")
     ("spaghetti code" "面条代码")
     ("linear probing" "线性探测")
     ("basic block" "基本块")
     ("fall-through" "直落")
     ("transition function" "转移函数")
     ("folklore result" "民间结果")
     ("minimization operator" "极小化算子")
     ("reduction / reducible" "归约 / 可归约的")
     ("control-flow graph (CFG)" "控制流图")
     ("intermediate representation (IR)" "中间表示")
     ("dominate / dominator / immediate dominator" "支配 / 支配者 / 直接支配者")
     ("dominator tree" "支配树")
     ("back edge / forward edge" "回边 / 前向边")
     ("natural loop / loop header" "自然循环 / 循环头")
     ("self-loop / predecessor / successor" "自环 / 前驱 / 后继")
     ("reverse postorder" "逆后序")
     ("subroutine / subprogram" "子例程 / 子程序")
     ("procedure / function" "过程 / 函数")
     ("return address" "返回地址")
     ("call stack" "调用栈")
     ("pass by value / by reference / by name" "以值 / 以引用 / 以名字传递")
     ("call by name / call by value" "按名调用 / 按值调用")
     ("copy rule" "复制规则")
     ("Jensen's device" "Jensen技巧")
     ("hygienic macro expansion" "卫生宏展开")
     ("reentrancy" "可重入性")
     ("lexical / dynamic scoping" "词法 / 动态作用域")
     ("lifetime" "生存期")
     ("first-class value" "第一级值")
     ("runtime environment" "运行时环境")
     ("activation record / stack frame" "活动记录 / 栈帧")
     ("access link" "访问链")
     ("closure" "闭包")
     ("free variable" "自由变量")
     ("garbage collection" "垃圾回收")
     ("alternate return point" "备选返回点")
     ("exception / handler" "异常 / 处理器")
     ("internal / external iterator" "内部 / 外部迭代器")
     ("higher-order function" "高阶函数")
     ("cursor" "游标")
     ("inversion of control" "控制反转")
     ("same fringe problem" "相同边缘问题")
     ("enumeration" "枚举")
     ("direct style" "直接风格")
     ("yield" "产出")
     ("comprehension" "推导式")
     ("dispatcher" "分派器")
     ("Duff's device" "Duff技巧")
     ("stackful / stackless" "有栈 / 无栈")
     ("coroutine" "协程")
     ("asymmetric (semi-) / symmetric (full) coroutine" "非对称 (半) / 对称 (完全) 协程")
     ("cooperative thread / scheduler" "协作式线程 / 调度器")
     ("round-robin" "轮转")
     ("livelock" "活锁")
     ("trampoline" "蹦床")
     ("one-shot delimited continuation" "单发定界延续")
     ("declarative language" "声明式语言")
     ("dataflow programming / dataflow graph" "数据流编程 / 数据流图")
     ("spreadsheet" "电子表格")
     ("sharing" "共享")
     ("acyclicity condition" "无环条件")
     ("combinatorial circuit" "组合电路")
     ("reduction rule" "归约规则")
     ("confluence" "合流性")
     ("evaluation strategy" "求值策略")
     ("call by need / lazy evaluation" "按需调用 / 惰性求值")
     ("tail-recursive" "尾递归")
     ("strict" "严格")
     ("function abstraction / application" "函数抽象 / 函数应用")
     ("curried function" "curry化函数")
     ("fixed-point combinator" "不动点组合子")
     ("beta reduction" "beta归约")
     ("weak / strong reduction" "弱归约 / 强归约")
     ("diverge / divergence" "发散")
     ("thunk / memoized thunk" "thunk / 记忆化的thunk")
     ("context / hole" "上下文 / 洞")
     ("head reduction" "头部归约")
     ("reduction context" "归约上下文")
     ("evaluation order" "求值顺序")
     ("graph rewriting / term rewriting" "图重写 / 项重写")
     ("continuation" "延续")
     ("continuation-passing style (CPS)" "延续传递风格")
     ("program point" "程序点")
     ("denotational semantics / denotation" "指称语义 / 指称")
     ("store / store transformer" "存储 / 存储变换器")
     ("least fixed point" "最小不动点")
     ("loop unrolling equation" "循环展开方程")
     ("environment" "环境")
     ("administrative reduction / redex" "管理归约 / 可约式")
     ("atom / serious expression" "原子 / 严肃表达式")
     ("one-pass" "单趟")
     ("indifference" "无关性")
     ("semantic preservation" "语义保持")
     ("stuck / go wrong" "卡住 / 出错")
     ("colon translation" "冒号翻译")
     ("callback / event loop" "回调 / 事件循环")
     ("cooperative multithreading" "协作式多线程")
     ("double-barreled CPS transformation" "双管CPS变换")
     ("backtracking / choice point" "回溯 / 选择点")
     ("parser / parser combinator" "分析器 / 分析器组合子")
     ("greedy / non-greedy" "贪婪 / 非贪婪")
     ("measure" "测度")
     ("control operator" "控制算子")
     ("abstract machine" "抽象机")
     ("reify" "具体化")
     ("undelimited / delimited continuation" "无界 / 定界延续")
     ("prompt / delimiter" "提示符 / 定界符")
     ("composable continuation" "可组合的延续")
     ("subcontext" "子上下文")
     ("nondeterminism" "非确定性")
     ("structured exception handling" "结构化异常处理")
     ("sharing combinator" "共享组合子")
     ("exception-returning style (ERS)" "异常返回风格")
     ("sum type / Church encoding / eliminator" "和类型 / Church编码 / 消去子")
     ("uncaught / checked / unchecked exception" "未捕获 / 受检 / 不受检异常")
     ("capability" "能力")
     ("implicit argument" "隐式实参")
     ("erased class" "擦除类")
     ("second-class value" "第二级值")
     ("effect handler / user-defined effect" "效应处理器 / 用户定义效应")
     ("algebraic effect" "代数效应")
     ("deep / shallow handler" "深 / 浅处理器")
     ("linear continuation" "线性延续")
     ("stack switching" "栈切换")
     ("channel / rendez-vous" "信道 / 会合")
     ("promise / future" "承诺 / 期值")
     ("overlapping I/O" "重叠I/O")
     ("monad / monad transformer" "单子 / 单子变换器")
     ("computational lambda-calculus" "计算lambda演算")
     ("Kleisli triple" "Kleisli三元组")
     ("monadic laws" "单子定律")
     ("equational theory / congruence" "等式理论 / 同余关系")
     ("monadic transformation" "单子变换")
     ("partiality / nondeterminism" "部分性 / 非确定性")
     ("reader / writer monad" "reader / writer单子")
     ("monad polymorphism / type class" "单子多态 / 类型类")
     ("comonad / coeffect" "余单子 / 余效应")
     ("applicative structure" "应用式结构")
     ("intermediate result" "中间结果")
     ("free monad / freer monad" "自由单子 / 更自由单子")
     ("functor / fmap" "函子 / fmap")
     ("interaction tree" "交互树")
     ("inductive / coinductive" "归纳 / 余归纳")
     ("weak bisimilarity" "弱互模拟")
     ("carrier / operation / law" "载体 / 运算 / 定律")
     ("theory / model / free model" "理论 / 模型 / 自由模型")
     ("morphism" "态射")
     ("semilattice" "半格")
     ("semantic effect handler" "语义效应处理器")
     ("scoped effect" "作用域效应")
     ("type discipline / type system / typing rule" "类型纪律 / 类型系统 / 类型规则")
     ("type checker / type safety" "类型检查器 / 类型安全")
     ("preservation / progress" "保持 / 进展")
     ("parametric polymorphism / type variable" "参数多态 / 类型变量")
     ("value restriction / syntactic value" "值限制 / 句法值")
     ("type and effect system" "类型与效应系统")
     ("latent effect" "潜在效应")
     ("subtyping / contravariance / covariance" "子类型 / 逆变 / 协变")
     ("row / row polymorphism / presence" "行 / 行多态 / 存在性")
     ("permutation / absorption" "置换 / 吸收")
     ("open / closed row" "开放 / 封闭行")
     ("deductive verification / program logic" "演绎验证 / 程序逻辑")
     ("assertion / precondition / postcondition / invariant" "断言 / 前条件 / 后条件 / 不变式")
     ("Hoare triple (strong / weak)" "(强 / 弱) Hoare三元组")
     ("verification condition" "验证条件")
     ("partial correctness" "部分正确性")
     ("variant / ghost variable" "变式 / 幽灵变量")
     ("entailment / hypothetical judgment" "蕴涵 / 假言判断")
     ("implication / implies" "推出")
     ("exit type" "退出类型")
     ("separation logic" "分离逻辑")
     ("footprint" "足迹")
     ("separating conjunction / separating implication" "分离合取 / 分离推出")
     ("magic wand" "魔杖")
     ("aliasing" "别名")
     ("frame rule" "框架规则")
     ("small / large rule" "小 / 大规则")
     ("local triple" "局部三元组")
     ("one-shot / multi-shot continuation" "单发 / 多发延续")
     ("affine" "仿射")
     ("effect protocol" "效应协议")
     ("quadruple" "四元组")
     ("verification outline" "验证概要")
     ("substructural type system" "子结构类型系统"))
    'align "center")
   (H2 #:attr* '((id "sec2")) "前言")
   (P "本书基于我于2024年1月至3月在巴黎法兰西公学院 (Collège de France) 讲授的一门名为"
      (Q (I "Structures de contrôle")) "的课程. 法兰西公学院公开课程的目标之一是讲授"
      (Q "正在进行中的研究") ", 也就是说, 让相当广泛的听众能够接触到最新的研究成果. "
      "对于我2024年的课程, 所说的最新成果是: Bauer, Pretnar等人在21世纪10年代发现了效应处理器这种用于函数式编程语言的新控制算子, "
      "以及2022年它被集成进OCaml语言.")
   (P "当然, 研究成果并不是凭空出现的. 因此, 理解它们的最好方式往往是追溯导致这些成果的思想的历史. "
      "就效应处理器而言, 这段历史尤其漫长而丰富. 它不仅包括21世纪00年代的代数效应理论和20世纪90年代的单子理论与实践, "
      "还包括20世纪70年代和80年代函数式语言中" :call/cc "和其他控制算子的出现, "
      "以及自20世纪60年代末开始的, 把延续作为语义工具和编程手段的研究.")
   (P "我本可以沿着这条线索来组织课程. 但我选择把它放在编程语言中的控制结构这一更广阔的背景之中; "
      "控制结构是语言提供给程序员, 用来表达计算的顺序与交错的构造. "
      "这一直是编程语言及编程实践演化中的一个关键方面: 从Fortran (1957) 和Algol (1960), 到20世纪60年代末的"
      (Q :goto "语句有害论") "之争, 再到20世纪70年代和80年代涌现的大量高级控制结构 (异常, 协程, 生成器, 线程, 控制算子, 等等).")
   (P "因此, 我的课程原本打算作为效应处理器的实践与理论的高级导论, 后来演变成也包含一种透过控制结构这面透镜, "
      "以历史和比较的眼光看待编程语言的视角.")
   (P "在写作本书时, 我希望进一步探索这种方法, 并与更广泛的英语读者分享. 比较的视角仍然远不完整: "
      "它侧重于命令式语言和函数式语言, 对面向对象只是顺带提及, 而完全略去了逻辑编程. "
      "不过, 本书不只是描述编程语言的特性并用程序例子加以说明: 它还涵盖了编程语言理论中的一些主题, "
      "如操作语义, 类型系统和程序逻辑, 它们从另一个角度阐明了控制结构. "
      "我希望读者会像我写作本书时一样, 觉得这种看待编程语言的视角富有教益, 卓有成效.")
   (H3 #:attr* '((id "sec3")) "致谢")
   (P "许多人帮助我准备了这本书. " (Ref "sec:seplog-call1cc") "中描述的" :call1cc
      "算子的分离逻辑, 是在与Paulo de Vilhena的讨论中产生的. Jean-Christophe Filliâtre校读了本书的整个初稿. "
      "他敏锐的眼光, 撰写教科书的经验以及深刻的反馈极大地改进了本书. 本书写作提案的匿名审稿人提供了宝贵的反馈, "
      "尽管它们往往带有对抗性. Alve Björk, François Pottier, KC Sivaramakrishnan和Paulo de Vilhena校读了本书的部分内容, "
      "指出了大量错误. Luc Maranget帮助准备了本书的HTML版本. 特别感谢剑桥大学出版社的编辑总监David Tranah, "
      "他不仅接纳了我的写书计划, 还亲自做了文字编辑, 引导我领会英语的种种微妙之处以及PDF无障碍规则. "
      "感谢你们所有人帮助出版这本书!")
   (P "巴黎, 2026年5月" (Br) "Xavier Leroy")
   (H2 #:attr* '((id "sec4")) "引言")
   (H3 #:attr* '((id "sec5")) "控制可编程设备")
   (P "最早的可编程设备, 即街头风琴和Jacquard提花织机, 于18世纪出现在欧洲. 两者都由穿孔卡片控制. "
      "卡片上有孔或无孔, 决定了演奏哪些音符, 选中哪些线. 卡片被划分成若干行, 这些行被顺序地, 一行接一行地执行. "
      "如图" (Href "#fig:intro-1" "0.1") "所示, 卡片常常形成一个环, 最后一张卡片的末端固定在第一张卡片的开头, "
      "使得乐曲或图案无限地重复.")
   (Div #:attr* '((id "fig:intro-1"))
        (Center (Img #:attr* '((src "https://xavierleroy.org/control-structures/book/main001.png")
                               (alt "Jacquard控制装置")
                               (style "width: 600px; max-width: 100%; height: auto"))))
        (Center "图0.1: 织机的Jacquard控制装置, 其穿孔卡片排成一个环. (CC BY-NC-SA, Heinz Nixdorf MuseumsForum.)"))
   (P "我愿意认为, 计算机编程中" (Em "顺序") "和" (Em "循环")
      "的概念直接源于风琴和织机对穿孔卡片的这种处理. 无论如何, 自20世纪40年代中期现代计算机" --
      "程序存放在内存中的可编程电子计算器" -- "出现以来, 这两个概念就一直在其中发挥着至关重要的作用. "
      "即使在今天, 机器码程序仍然由存放在内存中, 一条接一条顺序执行的处理器指令组成, 只有"
      (Em "分支") "或" (Em "跳转") "指令例外, 它们使执行在指定的代码地址处继续. (例子见图"
      (Href "#fig:intro-2" "0.2") ".)")
   (Div #:attr* '((id "fig:intro-2"))
        x86-fib.svg
        (Center "图0.2: 计算Fibonacci数并把它们送到输出端口32的x86机器码. 控制流由左侧的箭头表示. "
                "PC 15处到PC 10的跳转构成了一个无限循环."))
   (H3 #:attr* '((id "sec6")) "编程语言中的控制")
   (P "最早的编程语言 (汇编语言, autocoder, Fortran I, " $..h ") 呈现的是一种机器式的控制观: 基本指令顺序执行; "
      "无条件和条件跳转, 如著名的" :goto "命令, 使得计算可以被重复或跳过. "
      "到20世纪50年代末, 这种方法的局限已经显露出来, 促使后来的编程语言, 如Algol 60及其众多后代, 引入更高层的"
      (Em "控制结构") ":"
      (Ul (Li "首先是子例程, 过程和函数, 用来把代码分解成可以独立开发和理解的中等规模的单元;")
          (Li "然后是结构化的控制构造, 如条件语句 (" :if "-" :then "-" :else
              "), 计数循环 (" :for ") 和通用循环 (" :while "), 它们可以自由嵌套, 并带来优雅的语言文法;")
          (Li "再后来是其他形式的非局部控制, 如协程, 协作式或并发线程, 异常, 对象和演员 (actor), "
              "它们强调在分别编写的代码组件之间交错控制.")))
   (P "与此同时, 出现了其他的编程范式, 如函数式编程 (Lisp, 1960) 和逻辑编程 (Prolog, 1972). "
      "这些语言大体上让控制保持隐式: 源代码着重定义要计算哪些值或谓词, 而不是如何计算它们. "
      "然而, 控制在这些语言中依然存在, 只是以不同的形式出现: 体现在程序执行所用的求值策略和归结策略中; "
      "对函数式语言而言, 还体现在它们能够把控制流表示为称为延续的函数值, 并能够把自定义的控制结构编写为操纵延续的库函数.")
   (H3 #:attr* '((id "sec7")) "从控制的角度研究编程语言")
   (P "本书是一次穿越编程语言的设计空间与历史时间的旅程, 由控制的概念和范式引导. 我们将尝试回答这样一些问题:"
      (Ul (Li "提供给程序员用来表达和约束计算顺序的语言构造有哪些? 这些构造的表达能力如何? 它们在不同语言之间如何比较?")
          (Li "这些语言构造使哪些源程序的结构, 组织和风格成为可能或受到鼓励? 结构化编程是关于消除" :goto
              "语句, 还是关于让源代码而不是流程图成为程序的主要描述? 声明式编程是关于把控制决策留给编译器, "
              "还是关于让程序更接近数学规范?")
          (Li "编程语言理论对控制能说些什么? 程序逻辑与控制结构之间有什么联系? "
              "控制如何融入更一般的效应框架, 如类型与效应系统, 单子以及代数效应理论?")))
   (P "我们的方法主要是描述性的, 常常是比较性的, 有时是形式化的, 但绝不是规定性的. "
      "它在时间线上跨越了从1947年 (第一个汇编语言被开发出来) 到2022年 (效应处理器首次被集成进一种主流编程语言) 的时期. "
      "它还跨越了从编程例子到编程语言理论的整个谱系.")
   (H3 #:attr* '((id "sec8")) "本书概要")
   (P "本书的其余部分分为四个部分.")
   (P (B "第I部分: 命令式语言的控制结构")
      "描述并比较传统的命令式语言和面向对象语言的控制结构, 并展示其历史演化."
      (Ul (Li (Ref "ch:early") "从无结构的跳转开始, 接着讨论结构化的条件语句和循环, 以及它们可能带有的提前退出.")
          (Li (Ref "ch:structured") "回顾20世纪60年代末的结构化编程运动, 并讨论" :goto
              "消除问题, " (Em "即") "只用结构化控制编程的问题.")
          (Li (Ref "ch:nonlocal") "描述子例程, 过程和函数, 它们为代码的组织与复用提供了语言支持. "
              "这一章还讨论了它们与非局部跳转和异常的交互.")
          (Li (Ref "ch:inverting") "研究在独立的程序片段之间反转或对称化控制的机制, 如迭代器, 生成器, 协程和协作式多线程.")))
   (P (B "第II部分: 函数式语言的控制算子")
      "专门讨论函数式编程语言, 以及它们把控制流作为称为" (Em "延续")
      "的数据来操纵的能力, 这使得以库的形式定义自定义控制结构成为可能."
      (Ul (Li (Ref "ch:fun") "分几步介绍纯函数式编程, 从电子表格开始, 并讨论求值策略和操作语义.")
          (Li (Ref "ch:continuations") "介绍延续最初被引入时的样子: 作为表达指称语义和操作语义的语义工具.")
          (Li (Ref "ch:progr-cont") "表明延续对函数式编程同样有用: 以延续传递风格 (CPS) 编写的程序可以定义高级控制结构, "
              "如异常, 迭代器, 协程和线程.")
          (Li (Ref "ch:control-operators") "描述Scheme中的" :call-with-current-continuation
              "等控制算子, 它使所有函数式程序 (即使不是以CPS编写的) 都能够捕获和操纵延续.")))
   (P (B "第III部分: 从异常和单子到代数效应与处理器")
      "描述函数式语言控制算子领域的一项新近发展, 即" (Em "效应处理器") ", 以及其背后的理论, 即"
      (Em "代数效应") "."
      (Ul (Li (Ref "ch:exceptions") "开启我们通往代数效应与处理器的旅程: 在函数式语言的背景下形式化异常与异常处理, "
              "并讨论未捕获异常问题的解决方案.")
          (Li (Ref "ch:using-effects") "描述用户定义效应的效应处理器, 这是一种结合了异常和定界延续的某些方面的控制算子; "
              "这一章还描述了它们在OCaml语言中的集成.")
          (Li (Ref "ch:monads") "讨论单子, 它对效应的传播和顺序化给出了一个通用的解释, "
              "也是把效应纳入Haskell等原本纯的函数式语言的一种流行方式.")
          (Li (Ref "ch:algebraic-effects") "描述代数效应及其处理器的理论, 它扩展了单子理论, 对效应的产生和处理给出了一个通用的解释. "
              "这构成了" (Ref "ch:using-effects") "中描述的效应处理器的基础.")))
   (P (B "第IV部分: 关于控制与效应的推理")
      "展示如何使用类型系统和程序逻辑, 建立关于控制与效应的安全性和正确性性质."
      (Ul (Li (Ref "ch:types") "描述带效应的语言的类型系统: 在存在高级控制结构时确保数据安全的简单类型系统, "
              "以及还能确保控制安全, 确保不存在未捕获异常和未处理效应的更丰富的类型与效应系统.")
          (Li (Ref "ch:hoare") "回顾Hoare逻辑, 即第一个用于演绎验证的程序逻辑, 并展示如何把它扩展到第I部分讨论的各种控制结构.")
          (Li (Ref "ch:seplog") "讨论为函数式语言和命令式语言中的控制算子定义程序逻辑的困难, "
              "并描述几种基于分离逻辑的新近方法; 分离逻辑是Hoare逻辑的一个扩展, 便于推理资源.")))
   (H3 #:attr* '((id "sec9")) "如何阅读本书")
   (P "本书假定读者熟悉一种命令式编程语言, 如C, C++, Java或Python, 以及一种函数式编程语言, 如Haskell, OCaml, Scheme或SML. "
      "配套网站" (Href "https://xavierleroy.org/control-structures/" (Code "https://xavierleroy.org/control-structures/"))
      "收集了本书给出的代码例子, 并提供了运行它们的说明. 技术性较强的章节还假定读者具备一些编程语言理论的知识, "
      "这些知识可以在电子教科书" (I "Programming Languages Foundations") " (Pierce等人, 2025) 等处找到.")
   (P "本书有多种读法. 主要对编程语言之间的比较及其历史演化感兴趣的读者, 可以集中阅读"
      (Ref "ch:early") "至" (Ref "ch:fun") "和" (Ref "ch:control-operators") "至" (Ref "ch:using-effects")
      ". 对函数式编程及其对延续的使用感兴趣的读者, 可以跳过第I部分, 集中阅读"
      (Ref "ch:fun") "至" (Ref "ch:using-effects") ". 熟悉其中部分内容, 但想更多了解代数效应相关的新近发展的读者, "
      "可以从第III部分开始, 集中阅读" (Ref "ch:exceptions") "至" (Ref "ch:seplog")
      ". 最后, 对编程语言基础及其在支持程序验证中的应用感兴趣的读者, 会喜欢"
      (Ref "ch:continuations") ", " (Ref "ch:control-operators") "以及" (Ref "ch:monads") "至" (Ref "ch:seplog") ".")
   (P "技术难度并不是在全书中线性增加的. 它在每个部分之内, 而且常常在每一章之内逐渐增加. "
      "觉得某段内容过于技术化的读者, 不妨跳到下一章, 甚至下一部分.")
   (H2. "早期编程语言" #:id "ch:early")
   (H3. "处理器中的控制流" #:id "sec12")
   (P "今天的大多数计算设备都是存储程序的可编程计算机, "
      "也就是说, 描述计算的程序与它所操作的数据一起存放在内存中. "
      "这种计算机组织方式被称为" (Q "von Neumann架构")
      ", 因为它最早由von Neumann (1945) 在一份技术报告中描述. "
      "Turing (1946) 描述了一种类似的架构.")
   (P (B "程序计数器与分支. ")
      "在von Neumann架构中, 中央处理器 (CPU) 有一个特殊的寄存器, 即"
      (Em "程序计数器") " (PC), 它保存着包含下一条要执行的指令的内存字的地址. "
      "大多数指令 (算术和逻辑运算, 内存读写, 等等) 在执行时会递增PC, "
      "使其指向内存中的下一条指令. 这保证了存放在内存中的指令被"
      (Em "顺序") "执行. 与之相对, " (Em "分支指令")
      "显式地设置PC的值, 使得跳转到程序中的任意一点成为可能.")
   (P "例如, 以下x86处理器家族的机器码在输出端口32上产生阶乘数"
      (&fact $1) ", " (&fact $2) ", " $..h ", " (&fact $n) ", " $..h
      ". (真正的机器码是第2列中的十六进制数. "
      "第3列给出了机器码的反汇编, 以帮助理解.)"
      (CodeB " 0:   b8 01 00 00 00          mov  eax, 1  ; eax contains n!
 5:   ba 01 00 00 00          mov  edx, 1  ; edx contains n
10:   e7 40                   out  32, eax
12:   83 c2 01                add  edx, 1
15:   0f af c2                imul eax, edx
18:   eb f6                   jmp  10"))
   (P "{译注: " (Code "e7 40") "编码的是" (Code "out 0x40, eax") ", 即端口64, 而非正文与反汇编所写的端口32 (端口32应编码为"
      (Code "e7 20") "). 下面第二段代码同此.} "
      "随着前五条指令顺序执行, PC依次取值0, 5, 10, 12, 15和18. "
      "由两个字节" (Code "eb f6") "编码的" (Code "jmp 10")
      "指令把PC重新设为10, 从而围绕" :out ", " (Code "add")
      "和" :imul "指令形成了一个无限循环.")
   (P (B "条件分支. ")
      "现代处理器提供" (Em "条件分支")
      "指令: 若寄存器上的某个条件为真, 则把PC设为给定的值; "
      "若条件为假, 则顺序继续执行.")
   (P "例如, 以下是一个计数循环, 给定寄存器" :edx "中的" $n
      ", 它计算" (&fact $n) "并将其输出:"
      (CodeB " 0:   b8 01 00 00 00          mov  eax, 1
 5:   0f af c2                imul eax, edx
 8:   83 ea 01                sub  edx, 1
11:   75 f8                   jnz  5         ; jump to 5 if not 0
13:   e7 40                   out  32, eax"))
   (P "写作" :jnz "的指令在前一个结果不为零时分支, 否则顺序继续执行. "
      "它使得" :imul "/" (Code "sub") "循环体被执行" $n "次, "
      "直到寄存器" :edx "降为零. 然后执行从" :jnz
      "后面的" :out "指令继续.")
   (P (B "历史上的替代方案: 自修改代码. ")
      "条件分支指令并不属于von Neumann和Turing最初的设计. "
      "相反, 两位作者都依赖于代码存放在内存中这一事实, "
      "因此代码可以在程序执行期间通过写入相应的内存位置而被修改. "
      "这被称为" (Em "自修改代码") ".")
   (P "例如, 以下展示了如何在寄存器" :edx
      "为1时向前跳转100个字节, 而在" :edx
      "为0时顺序继续执行: 先合成相应的" (Code "jmp +100") "或"
      (Code "jmp +0") "指令, 再执行它."
      (CodeB " 0:   6b c2 64                imul eax, edx, 100
 3:   88 05 01 00 00 00       mov  1(rip), al
 9:   eb ??                   jmp  ??    ; dynamically modified"))
   (P "紧跟在操作码" (Code "eb") "之后的字节是分支目标的相对地址. "
      :mov "指令向这个字节写入0 (若" :edx "为0) 或100 (若"
      :edx "为1). 然后它递增PC并执行位于9的" :jmp
      "指令, 该指令分支到PC 11 (若" :edx "为0) 或111 (若"
      :edx "为1).")
   (P "自修改代码难以构造, 并且会降低流水线处理器的性能. "
      "正因如此, 在20世纪50年代, 条件分支指令和变址寻址成为了处理器指令集的标配, "
      "取代了自修改代码最常见的两种用途.")
   (H3. "机器语言, 汇编语言" #:id "sec:early-machine")
   (Div #:attr* '((id "fig:early-powerpc-bc"))
        powerpc-bc.svg
        (Center "图1.1: Power指令集架构的" (Q "条件分支")
                "指令. (来源: OpenPOWER Foundation, "
                (I "Power Instruction Set Architecture") ", version 3.1C, 2024.)"))
   (P (B "机器语言")
      "是可以由CPU电路直接在硬件中执行的编程语言. "
      "机器语言程序由程序指令的位级编码构成, 这些编码就是执行期间指令存放在内存中的样子. "
      "每个指令集架构 (ISA) 都定义了自己的机器语言. "
      "许多ISA把每条指令编码为一个32位的字; 有些则使用变长编码. "
      "这些编码记载于ISA的参考手册中. "
      "例如, 图" (Href "#fig:early-powerpc-bc" "1.1")
      "展示了Power ISA中条件分支指令的编码. "
      "在编码这条指令的32位字中, 有些位 (操作码) 是固定的, 用于识别该指令. "
      "其他位则编码分支的条件, 分支的目标, 以及对" (Code "LR") "和"
      (Code "CTR") "寄存器可能产生的副作用.")
   (P (B "汇编语言")
      "是机器语言的一种文本表示, 人类读写起来容易得多, "
      "但又与机器语言足够接近, 使得一个称为" (Em "汇编器")
      "的简单程序可以自动将汇编语言翻译成可执行的机器码. "
      "第一个汇编器出现于1947年Kathleen Booth在ARC计算机上的工作中.")
   (P "汇编语言使用" (Em "助记符") "来命名处理器指令 (如上面例子中用到的"
      :mov ", " :imul ", " :jmp "助记符), 并使用"
      (Em "标签") "来命名程序点和分支目标. 它还支持用" (Em "注释")
      "为代码编写文档. 注释会被汇编器忽略, 但对人类理解和维护代码有很大帮助.")
   (P "下面是用x86汇编语言重写的上述" (&fact $n) "的计算. "
      "注释以分号字符" (Q (Code ";")) "开头."
      (CodeB "; Compute factorial of n.
; n is passed in edx.
; n! is left in eax.
; edx is clobbered.
        mov  eax, 1           ; initialize eax to 1
again:  imul eax, edx         ; multiply eax by n
        dec  edx              ; decrement n
        jnz  again            ; repeat while n is not 0
                              ; here, eax contains n!"))
   (P "注意这里使用了一个名为" :again "的符号标签来表示"
      :imul "指令的位置, 这使得跳转到该位置很容易表达, 如条件分支"
      (Code "jnz again") ".")
   (P "虽然汇编语言比机器语言好用得多, 但它仍然与指令集架构一一对应: "
      "每个操作码对应处理器支持的一条指令; 每行源代码文本产生一条二进制编码的机器指令.")
   (P (B "宏汇编器, 或者按IBM的叫法, autocoder, ")
      "是复杂的汇编器, 它们在与处理器指令对应的操作码之外还支持额外的操作码, "
      "从而为程序员提供更丰富的汇编语言. "
      "这些扩展的操作码也称为宏指令, 在翻译成机器码的过程中被展开为固定的处理器指令序列.")
   (P "宏指令常被用来简洁清晰地编写各种类型的循环. "
      "例如, 一个寄存器" (Code "ecx") "从0取到99的计数循环可以用两条宏指令"
      :begin_loop "和" :end_loop "来表达, 其展开如右侧所示:"
      (CodeB "; Source code               ; Code after macro-expansion
                                  mov ecx, 0
begin_loop lbl, ecx, 0      lbl:
...                               ...
...                               ...
end_loop lbl, ecx, 100            inc ecx
                                  cmp ecx, 100
                                  jne lbl"))
   (P :begin_loop "初始化循环下标寄存器, 并把一个标签关联到循环体的第一条指令. "
      :end_loop "递增循环下标, 若下标尚未达到终值, 则重新执行循环体.")
   (P (B "流程图")
      "是用汇编语言编程的重要工具. 程序流程图是一个程序或程序片段的图形表示, "
      "用方框表示基本的计算步骤, 用箭头表示控制流. "
      "例如, 下面是一个打印五个" (Q "星号") "字符的计数循环的流程图:")
   flowchart-stars.svg
   (P "在1945年到1985年这段时期, 从最早的现代计算机到结构化编程被广泛采用, "
      "流程图一直是设计程序和为程序编写文档的首选方式. "
      "流程图省略了许多细节, 例如实现各个方框的确切指令序列, 它们在代码中出现的顺序, "
      "以及用来实现控制流的标签和分支. 这是流程图的长处: "
      "它们呈现了比汇编代码更高层次, 更不杂乱的程序视图. "
      "这也是流程图的短处: 把流程图翻译成汇编代码需要大量的手工工作, "
      "而且随着程序的变化, 很难让流程图与代码保持同步.")
   (H3. "FORTRAN" #:id "sec14")
   (P (B "表达式. ")
      "IBM于1957年推出的Fortran I是第一个支持以代数记法书写一般表达式的编程语言. "
      "(其名称由此而来, 它代表" (Q "FORmula TRANslator")
      ".) 例如, 二次方程"
      (&= (&+ (&i* $A (^ $x $2)) (&i* $B $x) $C) $0)
      "的解" :X1 "和" :X2 "可以在Fortran中简洁地表达:"
      (CodeB "D = SQRT(B*B - 4*A*C)
X1 = (-B + D) / (2*A)
X2 = (-B - D) / (2*A)"))
   (P "用基本的处理器指令实现这些表达式, 并用寄存器或临时变量保存中间结果, "
      "这是Fortran编译器的工作. 作为参考, 以下是上述计算的AArch64汇编代码:"
      (CodeB "ldr d0, B              fsub d0, d0, d1        fadd d3, d1, d0
fmul d0, d0, d0        fsqrt d0, d0           fdiv d3, d3, d2
ldr d1, A              ldr d1, B              str d3, X1
fmov d2, #4.0          fneg d1, d1            fsub d3, d1, d0
fmul d1, d1, d2        ldr d2, A              fdiv d3, d3, d2
ldr d2, C              fmov d3, #2.0          str d3, X2
fmul d1, d1, d2        fmul d2, d2, d3"))
   (P (B :DO "循环. ")
      "Fortran I的另一个值得注意之处是引入了编程语言中的第一个控制结构: "
      :DO "计数循环."
      (CodeB "     DO 100 I = 1, N
     ...
     ...
100  ..."))
   (P "这段代码重复执行从" :DO "命令到标签100 (含) 之间的各行, "
      "{译注: 原文写作" (Q "label 100 (excluded)") ". 在Fortran中, " :DO
      "循环的范围包括标号为100的那条语句本身, 因此惯用法是让这条语句为" (Code "CONTINUE") ".} "
      "变量" :I "依次取值1, 2, " $..h ", " :N
      ". 循环体不应修改" :I ", 尽管有些编译器容忍这样做.")
   (P "除了为一种常见的编程惯用法提供简洁的记法之外, " :DO
      "记法还可以被编译成高效的机器码. 最初的Fortran I编译器把循环测试放在循环体的末尾, "
      "并进行了有限形式的循环不变代码外提和寻址强度削减. "
      "适用于" :DO "循环的其他优化还包括循环展开和向量化.")
   (P (B "Fortran中的控制. ")
      "除了" :DO "循环, Fortran I还支持无条件跳转到某个标签的"
      :GOTO "命令. 例如, 一个无限循环写作如下形式:"
      (CodeB "100  ...
     ...
     GOTO 100"))
   (P :GOTO "命令还支持计算跳转, 即跳转到一个其值存放在变量中的标签, "
      "以及" (Code "ASSIGN") "命令, 它把一个变量设为某个标签的值. 例如:"
      (CodeB "ASSIGN 100 TO DEST
...
GOTO DEST"))
   (P "Fortran I通过一种不寻常的三路算术分支" (Code "IF (X) L1, L2, L3")
      "来支持条件跳转, 它在" (&< $X $0) "时分支到" (Code "L1") ", 在"
      (&= $X $0) "时分支到" (Code "L2") ", 在" (&> $X $0) "时分支到"
      (Code "L3") ". 例如, 以下代码片段把" :Y "设为" :X
      "的绝对值:"
      (CodeB "     Y = X
     IF (X) 701, 702, 702
701  Y = -Y
702  ..."))
   (P "我们熟悉的带Boolean条件的" :IF "命令是在Fortran IV (1961) 中引入的, "
      "同时引入的还有Boolean运算符以及返回Boolean值的比较运算" (Code ".EQ.") " (等于), "
      (Code ".LT.") " (小于), 等等. 例如, " :X
      "的绝对值的计算可以写成如下形式:"
      (CodeB "Y = X
IF (X .LT. 0)  Y = -Y"))
   (P :IF "后面只能跟一条命令 (" :IF "和" :DO
      "除外), 并且没有" :ELSE "子句. 更复杂的条件命令必须用"
      :IF $..h :GOTO "和标签来表达:"
      (CodeB "     IF (X .LT. 0)  GOTO 100
     Y = X
     GOTO 101
100  Y = -X
101"))
   (P "Fortran 77增加了块结构的条件语句" :IF $..h :ELSE
      $..h (Code "END IF") ", 于是前面的例子可以更清楚地写成"
      (CodeB "IF (X .LT. 0) THEN
    Y = -X
ELSE
    Y = X
END IF"))
   (P "Fortran 90增加了块结构的计数循环" :DO $..h (Code "END DO")
      "以及通用循环" (Code "DO WHILE") $..h (Code "END DO") ". "
      "{译注: 原文写作Fortran 99, 但并不存在这个版本; 这两种循环是在Fortran 90中标准化的.}")
   (H3. "ALGOL 60" #:id "sec15")
   (P (B "结构化语句. ")
      "在Fortran和大多数其他编程语言中, 像" (Code "(1 + X) * Y")
      "这样的表达式是用运算符 (" (Code "+") ", " (Code "*") ") 把常量 (这里是"
      (Code "1") ") 和变量 (" :X ", " :Y
      ") 组合起来形成的. 1960年推出的Algol编程语言把这种做法推广到命令, "
      "命令也称为" (Q "语句") ", 下面记作" $s ". 语句由如下的基本命令构建:"
      (Ul (Li "赋值: " (Code "x := expr"))
          (Li "过程调用: " (Code "proc(arg1, arg2)")))
      "然后, 这些基本命令可以用如下的" (Em "控制结构") "组合起来:"
      (Ul (Li "顺序 (块): " (Code "begin " (Cs "1") "; " (Cs "2") "; … end"))
          (Li "条件语句: " (Code "if " (I "be") " then " (Cs "1") " else " (Cs "2")))
          (Li "计数循环: " (Code "for i := " (Ms "e" "1") " step " (Ms "e" "2")
                              " until " (Ms "e" "3") " do " (I "s")))
          (Li "通用循环: " (Code "while " (I "be") " do " (I "s")))))
   (P "这里, " $e "代表一个算术表达式, " $be "代表一个Boolean表达式. 块"
      (Code "begin … end") "还可以声明局部变量和局部标签. 例如, 以下块语句把"
      :m "设为数组" (Code "a[1:n]") "中的最大值, 并把" :p
      "设为该值在" :a "中的位置."
      (CodeB "begin
  integer i;
  m := min_int; p := 0;
  for i := 1 step 1 until n do
    if a[i] >= m then begin p := i; m := a[i] end
end"))
   (P (B "看待编程语言的全新视角. ")
      "与汇编语言指令或Fortran命令不同, Algol语句本质上是递归的, 可以嵌套到任意深度. "
      "这催生了描述编程语言的新方式, 这些方式适应了这种递归性, 并强调组合性.")
   (P "在句法层面, Algol是第一个用形式文法定义的编程语言, 该文法以Backus-Naur范式写成. "
      "以下是一个简化的类Algol语言的文法:"
      (CTable
       (Row "语句:" $s $::= (&:= $x $e))
       (Row "" "" $\| (appl $proc $e_1 $..h $e_n))
       (Row "" "" $\| (split2 $begin (&\; $s_1 $..h $s_n) $end))
       (Row "" "" $\| (split2 $if $be $then $s_1 (bra0 (split2 $else $s_2))))
       (Row "" "" $\| (split2 $while $be $do $s))
       (Row "" "" $\| (split2 $for (&:= $x $e_1) $step $e_2 $until $e_3 $do $s))
       (Row "算术表达式:" $e $::= (alt $c $x (&+ $e_1 $e_2) $..h))
       (Row "Boolean表达式:" $be $::= (alt $true $false (&< $e_1 $e_2) $..h)))
      "因此, Algol编译器是最早使用递归或基于栈的句法分析算法的编译器.")
   (P "在语义层面, Algol普及了这样一种思想: "
      "一个命令的含义由其子命令的含义组合而决定. "
      "这一思想起初是非形式的, 后来在Strachey, Scott等人关于指称语义的工作中被赋予了精确的数学形式 (见" (Ref "sec:densem-reminder") ").")
   (P (B "非结构化控制. ")
      "除了控制结构之外, Algol还支持跳转到附着在语句上的标签" $L "的"
      :goto ":"
      (CTable
       (Row "语句:" $s $::= $..h "")
       (Row "" "" $\| (&: $L $s) (Span "带标签" $L "的语句"))
       (Row "" "" $\| (alt (split2 $goto $L) (split2 $go $to $L) (split2 $go $L))
            (Span "跳转到标签" $L))))
   (P "1963年修订的Algol报告使用" :goto "的拼法, 而1976年的报告使用"
      (Code "go to") ", 并且许多编译器也接受" (Code "go") ".")
   (P "每个标签都有一个" (Em "作用域")
      ", 即包围该标签定义的最近的块. 一条" :goto
      "语句只能跳转到当前在作用域内的标签, " (Em "即")
      "定义在与该" :goto "语句相同的块中或某个外围块中的标签. "
      "因此, " :goto "不能从块外跳入块内.")
   (CTable
    (Row "块内跳转 ✔" "跳出块 ✔" "跳入块 ✘")
    (Row (CodeB "begin
  integer i;
L:...
  goto L
end")
         (CodeB "begin
  integer i;
  ... goto L ...
end;
L: ...")
         (CodeB "goto L;
begin
  integer i;
L:...
end")))
   (P (B "以Algol的风格结合控制结构与goto跳转")
      "很快成为在教科书和期刊中描述算法的首选方式. "
      "早在1960年, Communications of the ACM这本在计算机科学早期发挥了重要作用的期刊, "
      "就规定发表新算法时要使用Algol而不是流程图.")
   (P #:attr* '((id "ex:binary-search-algol"))
      "作为这种Algol风格的一个例子, 下面是在有序数组" (Code "a[1:n]") "中的二分查找."
      (CodeB "begin
    integer low, high, mid;
    low := 1; high := n;
    while low &lt;= high do begin
        mid := low + (high - low) / 2;
        if x &lt; a[mid] then high := mid - 1
        else if x > a[mid] then low := mid + 1
        else goto FOUND
    end;
  NOTFOUND:
    ...
  FOUND:
    ...
end"))
   (P "我们在许多命令式语言和面向对象语言中都能看到" :goto
      "与控制结构的这种结合: Algol 68, Pascal, Ada, Simula, PL/I, C, C++, C#, Perl, Go, "
      $..h " 只有结构化控制而没有" :goto
      "语句的命令式语言相对较少: Modula-2 (1980), Eiffel (1986), Modula-3 (1988), "
      "Python (1991), Java (1995), Rust (2012), Swift (2014).")
   (H3. "条件语句与循环" #:id "sec16")
   (P "Algol 60引入的控制结构 (块, 条件语句, 计数循环, 通用循环) "
      "出现在其后的大多数 (如果不是全部的话) 命令式语言之中. "
      "人们提出了这些控制结构的许多变体和扩展, 并将其纳入了某些语言.")
   (P (B "条件语句的各种形式. ")
      "许多语言提供" (Code "elif") "或" (Code "elseif")
      "构造, 以便于编写嵌套的" :if $..h :then $..h
      :else "条件语句:"
      (CodeB "if " (Cbe "1") " then " (Cs "1") " elif " (Cbe "2") " then "
             (Cs "2") " elif … else " (Cs "n")))
   (P "级联Boolean测试的另一种句法是Lisp的" (Code "cond") "构造:"
      (CodeB "(cond (" (Cbe "1") " " (Cs "1") ") (" (Cbe "2") " " (Cs "2")
             ") … (t " (Cs "n") "))"))
   (P "对整数类型或枚举类型的值的情况分析由Pascal的" :case
      "构造 (左), C及类C语言的" :switch "构造 (中), 以及Python的"
      :match "构造 (右) 提供:")
   (CTable
    (Row (CodeB "case grade of
  'A' : " (Cs "1") "
  'B', 'C': " (Cs "2") "
  'D' : " (Cs "3") "
  'F' : " (Cs "4") "
end")
         (CodeB "switch (grade) {
  case 'A': " (Cs "1") "; break;
  case 'B':
  case 'C': " (Cs "2") "; break;
  case 'D': " (Cs "3") "; break;
  case 'F': " (Cs "4") "; break;
}")
         (CodeB "match grade:
  case 'A' : " (Cs "1") "
  case 'B' | 'C': " (Cs "2") "
  case 'D' : " (Cs "3") "
  case 'F' : " (Cs "4"))))
   (P "大多数函数式语言 (Haskell, OCaml, SML, " $..h ") 和一些命令式语言 (Rust, Swift, C#, "
      $..h ") 中的模式匹配扩展了情况分析, 使其能够解构数据类型并把值绑定到变量.")
   (P "Dijkstra的卫式命令语言 (一种用于程序规范与精化的记法) 有一个非确定性的选择构造, "
      "它执行命令" $s_1 ", " $..h ", " $s_n "中对应的卫式" $be_1 ", " $..h ", "
      $be_n "为真的某一个:"
      (MB (Tab "right left center left"
               (list $if $be_1 $-> $s_1)
               (list $gbar $be_2 $-> $s_2)
               (list $ $..v $ $..v)
               (list $gbar $be_n $-> $s_n)
               (list $fi $ $ $)))
      "如果有多个卫式为真, 那么相应的命令中的任何一个都可能被执行. "
      "如果没有卫式为真, 那么程序中止. Occam语言中使用了一个类似的构造来描述基于通道的通信.")
   (P (B "循环的各种形式. ")
      :while "循环在每次迭代开始时测试循环条件. "
      "因此, 如果条件一开始就为假, 循环体可能一次也不执行. "
      "另一种做法是在每次迭代结束时测试循环条件, 这样循环体总是至少执行一次. "
      "这在类C语言中写作" :do $..h :while ", 在Pascal中写作"
      :repeat $..h :until ". 以下程序等价关系成立:"
      (CodeB "do " (I "s") " while " (I "be") "          ≈   " (I "s") "; while " (I "be") " do " (I "s") "
repeat " (I "s") " until " (I "be") "      ≈   " (I "s") "; while not " (I "be") " do " (I "s") "
while " (I "be") " do " (I "s") "          ≈   if " (I "be") " then do " (I "s") " while " (I "be") "
                       ≈   if " (I "be") " then repeat " (I "s") " until not " (I "be")))
   (P "注意" :repeat $..h :until "颠倒了循环条件的含义, 从"
      (Q :true "表示继续") "变成了" (Q :true "表示停止") ".")
   (P "有时, 在循环体的中间测试循环条件是有用的, 这样循环体的一部分总是在测试条件之前执行. "
      "这种惯用法被称为" (Q "一个半循环") ". Forth语言有一个"
      (Code "BEGIN") $..h (Code "WHILE") $..h (Code "REPEAT")
      "构造来表达这一模式. 在Ada中, 我们可以写"
      (CodeB "loop " (Cs "1") "; exit when " (I "be") "; " (Cs "2") " end loop"))
   (P "它等价于" (Code (Cs "1") "; while not " (I "be") " do begin " (Cs "2") "; "
                      (Cs "1") " end")
      "{译注: 原文此处写作" (Code "while " (I "be"))
      ", 漏掉了" (Code "not") ", 应为笔误.}, 前提是" $s_1 "不包含"
      :exit "语句. "
      "其他语言则为此使用带提前退出的无条件循环 (见" (Ref "sec:early-exits") ").")
   (P "无条件循环只在循环体触发退出时才停止, 某些语言为其提供了专门的句法: Ada中的"
      (Code "loop") $..h (Code "end loop") ", Go中的" (Code "for {") $..h
      (Code "}") ". 其他语言则使用条件平凡的循环, 如" (Code "while true do") "或"
      :repeat $..h (Code "until false") ".")
   (P "在PL/I和Algol 68中, 计数" :for "循环可以带有额外的"
      :while "条件. Algol 68有一个非常一般的" :do
      "循环, 它涵盖了无条件循环, " :while "循环和" :for "循环:"
      (CodeB "[FOR " (I "index") " ]  [FROM " (I "first") " ]  [BY " (I "increment")
             " ]  [TO " (I "last") " ]  [WHILE " (I "condition") "]
 DO " (I "statements") " OD")
      "任何一个或全部带方括号的子句都可以省略.")
   (P "更现代的语言有这样的" :for
      "循环: 它们不只是在一个数的范围上迭代, 而是在任意的值的容器上迭代, "
      "如数组, 列表或生成器 (见" (Ref "sec:generators") "). 例如在Python中, 这写作"
      (CodeB "for " (I "item") " in " (I "collection") ": " (I "s"))
      "在Java中, 这会写作"
      (CodeB "for (" (I "Type") " " (I "item") ": " (I "collection") ") { " (I "s") " }"))
   (H3. "从循环和块中提前退出" #:id "sec:early-exits")
   (P "用Algol或Algol风格的伪代码编写算法的经验表明, " :goto
      "语句的许多用途是在循环条件变为假或循环下标达到终值之前, 提前终止"
      :while "或" :for "循环的执行. (前面的"
      (Href "#ex:binary-search-algol" "二分查找例子") "就是如此.)")
   (P "许多编程语言提供一条命令, 它退出外围的循环并跳转到循环之后的程序点, "
      "从而立即终止循环. 这条命令在C, C++, Java和Python中写作" :break
      "; 在Ada和Fortran 90中写作" :exit "; 在Perl中写作" (Code "last")
      "; 在Forth中写作" (Code "leave")
      ". 例如, 以下是一个Java循环, 它对交互输入的数求和, 直到遇到一个负数为止:"
      (CodeB "while (true) {
    number = input.nextNumber();
    // if number is negative, the loop terminates
    if (number &lt; 0) break;
    sum += number;
}"))
   (P "这些语言中有几种还提供另一条命令, 它停止外围循环的当前迭代并立即开始下一次迭代. "
      "这在C, C++, Java和Python中写作" :continue "; 在Fortran 90中写作"
      (Code "cycle") "; 在Perl中写作" :next "; 在Forth中写作"
      :again ".")
   (P "Python提供了一种方式来区分循环是正常退出还是通过执行" :break
      "命令退出: " :else "子句, 它只在循环正常退出时执行, 而会被"
      :break "命令跳过. 例如:"
      (CodeB "for n in numbers:
    if n &lt; 0:
        print(\"Negative number found\"); break
else:
    print(\"No negative number found\")"))
   (P "有时, 我们希望终止的不是紧邻的外围循环, 而是更外层的外围循环. "
      "在Bourne shell中, 要终止的循环由其相对位置标识: "
      (Code "break " (I "N")) "终止" $N "层外围循环. "
      "在Ada, Java和Rust中, 要终止的循环由标签标识: 每个循环可以带一个标签, 而"
      (Code "break " (I "L")) "终止直到并包括标签为" $L "的循环在内的所有循环.")
   (P "例如, 以下Java代码在一个矩阵中搜索正元素:"
      (CodeB "        elt = 0;
search: for (int x = 0; x &lt; dimx; x++)
             for (int y = 0; y &lt; dimy; y++) {
                 elt = mat[x][y];
                 if (elt > 0) break search;
             }"))
   (P "类似地, 以下Java代码在长度为" :n "的字符串" (Code "haystack")
      "中搜索长度为" :m "的子串" (Code "needle") ":"
      (CodeB "search: for (int i = 0; i &lt;= n - m; i++) {
           for (int j = 0; j &lt; m; j++)
             if (haystack.charAt(i + j) != needle.charAt(j))
               continue search;
           return true;   // found
        }
        return false;     // not found"))
   (P "这些所谓的" (Em "多层退出")
      "在结构化控制表达能力的研究中扮演着重要角色, 如" (Ref "sec:structured-reductions")
      "和" (Ref "sec:structured-reducibility") "所示.")
   (P "在概念上, 有时在实践中也是如此, 能够退出一个或多个外围的" (Em "块")
      " (而不只是循环), 跳过这些块中位于退出点之后的语句, 是有用的. "
      "Rust允许程序员在块上设置标签" $L ", 并用" (Code "break " (I "L"))
      "退出这个块. 在C和C++中, 块可以写成退化的循环" (Code "do … while(0)")
      ", 但只支持单层的" :break ".")
   (P "WebAssembly以统一的方式处理循环和块, 它们合称为" (Q "结构化控制指令") ". "
      "一条" (Code "br " (I "N")) "指令跳转到第" (&+ $N $1)
      "个外围结构化控制指令: 如果它是块, 则跳到其末尾; 如果它是循环, 则跳到其开头. "
      "这种惯用法同时支持多层" :break "和多层" :continue ".")
   (H3. "深入阅读" #:id "sec18")
   (P "Pratt和Zelkowitz (2000) 的教科书"
      (I "Programming Languages: Design and Implementation")
      "从控制结构和数据结构的角度比较了12种编程语言. "
      "它也是对本书通篇所用的编程语言概念的一个极好的入门.")
   (P "Carpenter和Doran (1977) 描述了Turing的ACE指令集架构, "
      "以及它与von Neumann的EDVAC架构的不同之处.")
   (P "Backus (1998) 讲述了他和他的IBM团队如何设计Fortran I, II和III. "
      "Padua (2000) 描述了Fortran I编译器, 它是"
      (Q "第一次证明了可以从高级语言自动生成高效的机器码") ".")
   (P "Algol 60从未拥有庞大的用户群, 但它对我们今天使用的编程语言产生了巨大的影响. "
      "正如Speed (2000) 幽默地写道, 它是"
      (Q "你从未用过的最伟大的计算机语言, 编程语言家族树的老祖宗") ". "
      "Rutishauser (1967) (可在线获取) 对Algol 60作了全面的描述, 并附有历史注记.")
   (H2. "结构化编程" #:id "ch:structured")
   (H3. "一场运动与一场争议" #:id "sec20")
   (P "如今, " (Q "结构化编程") "指的是一种毫无争议的做法: "
      "用高层的控制结构 (条件语句, 循环, " $..h ") 而不是低层的" :goto
      "跳转来编写程序. 然而, 在1965" -- "1975年间, 结构化编程曾是诸多争论的主题, "
      "它既是一场走向软件新视角的运动, 也是一场关于如何编写好程序的争议.")
   (P (B "结构化编程运动")
      "推动了我们看待软件的方式的一次根本转变. 在20世纪60年代初, "
      "对程序的标准看法是: 流程图是高层描述, 而汇编代码或其他低层编程是该描述的具体实现.")
   (P "结构化编程倡导把程序看作用高级语言编写的, 经过构造的, 有结构的源文本. "
      "这份源文本应当本身就能被理解, 无需参考流程图或其他外部文档, "
      "并且应当支持对程序进行推理, 起初是非形式的, 后来是数学的 (使用程序逻辑).")
   (P "这场运动的宣言是Dahl等人 (1972) 的著作" (I "Structured programming")
      ". 该书的三篇论文引入了对现代软件工程产生深远影响的高层编程概念: "
      "形式化方法, 程序精化, 数据结构, 类型代数, 对象与类, 以及协程. "
      "从这本书的视角看, 程序应该用还是不用" :goto "来编写, 是一个无关紧要的细节.")
   (P (B "结构化控制争议")
      "关注的问题比结构化编程运动窄得多. 它是两种编程风格之间的争论: 一方是通过朴素地转写流程图而得到的, 含有大量"
      :goto "语句的程序; 另一方是完全或几乎完全使用控制结构 (条件语句, 循环, "
      $..h ") 的程序, 它们不借助流程图而直接写成. 这场争论以口号"
      (Em "Go to statement considered harmful")
      " (goto语句有害论) 而闻名, 该口号出自Dijkstra (1968) 一篇著名论文的标题.")
   (P (B "早期的踪迹. ")
      "Knuth (1974) 列举了计算机文献中结构化编程的早期踪迹. "
      "例如, 1966年, Dewey Val Schorre提到用文本的, 对缩进敏感的提纲代替流程图来为汇编代码编写文档:")
   (Blockquote
    (P "自1960年夏天以来, 我一直以提纲的形式编写程序, 用缩进的约定来表示控制流. "
       "我从未觉得有必要通过使用" (B "go") "语句来打破这些约定.")
    (P "我过去把这些提纲作为程序的原始文档保存, 而不是使用流程图" $..h
       " 然后我会根据提纲用汇编语言编写程序. 比起流程图, 每个人都更喜欢这些提纲."))
   (P "1963年, Peter Naur批评了" :goto "语句和流程图的使用:")
   (Blockquote
    (P "如果你仔细观察, 就会发现, 一个向回看的" (B "go to")
       "语句实际上是一个隐藏的" (B "for") "语句, 这种情况出奇地常见. "
       "而当你把" (B "for") "子句插入它应在的位置时, 你会高兴地发现算法的清晰度提高了.")
    (P "如果 [一门编程课程的] 目的是教授Algol编程, 那么在我看来, 使用流程图弊大于利."))
   (P (B "点燃争议. ")
      "点燃结构化控制争议的, 是Dijkstra的简短通讯" (Em "Go to statement considered harmful")
      " (Dijkstra, 1968). 他把它作为一封没有标题的信寄给了Communications of the ACM的编辑; "
      "如今著名的标题是编辑加上的. 以典型的Dijkstra风格, 这篇文字一开头就石破天惊:")
   (Blockquote
    (P "多年来, 我一直熟知这样一个观察: 程序员的水平是他们所写程序中" (B "go to")
       "语句密度的递减函数. 最近我发现了为什么" (B "go to")
       "语句的使用会产生如此灾难性的后果, 并且我确信, " (B "go to")
       "语句应当从所有" (Q "更高级") "的编程语言 (" (Em "即")
       "除了也许纯机器码之外的一切) 中废除. 当时我并没有太重视这一发现; "
       "我现在之所以提交我的考虑以供发表, 是因为在最近的几次讨论中谈到了这个话题, 有人敦促我这样做."))
   (P "这篇论文接着描述了Dijkstra关于为什么应当废除" :goto "的"
      (Q "杀手级论证") ". 它涉及在程序执行中" (Q "知道我们身在何处")
      "的困难, 以及描述从程序开头到当前执行点所走过的路径并对其进行推理的困难.")
   (P "对于由一串基本操作组成的程序, 当前程序点就足以描述执行路径. 对于"
      :if "-" :then "-" :else
      "条件语句, 我们还需要知道之前那些条件的Boolean值. "
      "如果程序点位于一个或多个结构化循环内部, 我们还需要知道这些循环已经执行了多少次. 考虑:"
      (CodeB "while (x &lt; y) {         ⇐ 2nd iteration
  while (a[x] != 0) {   ⇐ 5th iteration
    if (x == 0) {       ⇐ was true
      ...
    }
    if (y == 0) {
      ...               ⇐ you are here
    }
  }
}"))
   (P "用Dijkstra的话说, 执行路径完全由一小组坐标描述: 两个循环的迭代次数, 每次迭代中"
      (Code "x == 0") "测试的Boolean值, 以及当前程序点.")
   (P "然而, 如果程序使用任意的" (B "go to") "语句, 那么正如Dijkstra所写, "
      (Q "要找到一组有意义的坐标来描述进程的进展就变得极其困难") ". 考虑:"
      (CodeB "if (x == 0) {
  L: ...;
}
if (y == 0) {
  ...
  goto L;
}"))
   (P "这条" :goto "语句创造了一个与两个条件语句部分重叠的循环, 使得可能的执行路径难以描述. "
      "这种执行路径错综复杂的程序通常被称为" (Q "面条代码") ", 原因在视觉上是显而易见的.")
   (H3. "没有goto的编程" #:id "sec21")
   (P "没有" :goto "语句的编程是20世纪70年代初许多研究的主题: 首先, "
      "要评估纯粹的结构化编程是否真的是表达程序结构的最佳方式, 而不是有节制地使用"
      :goto "; 然后, 要设计在现有程序中消除" :goto
      "语句的方法, 或者逐个处理, 或者通过程序变换系统地进行.")
   (P "Knuth的综述" (Em "Structured Programming with " (B "go to") " Statements")
      " (Knuth, 1974) 在精心挑选的例子上讨论了消除" :goto
      "的效果, 指出它可能降低代码的清晰度或者降低性能, 特别是当它导致代码片段重复或者增加Boolean标志时.")
   (P "下面是一个改编自Knuth的例子: 使用线性探测向散列表中插入. 散列表由两个数组表示: 包含键的"
      (Code "A[N]") "和包含相关联的值的" (Code "B[N]") "."
      (CodeB "void add(key k, data d)
{
    int i = hash(k);
    while (1) {
        if (A[i] == 0) goto notfound;
        if (A[i] == k) goto found;
        i = i + 1; if (i >= N) i = 0;
    }
  notfound: A[i] = k;
     found: B[i] = d;
}"))
   (P "这段C代码非常简洁, 但由于有" (Code "notfound") "和" (Code "found")
      "这两个标签, 它相当地自我说明. 不过, 它确实包含两条" :goto "语句.")
   (P "我们可以用一个没有提前退出也没有" :goto "的结构化" :while
      "循环来重写它, 如下:"
      (CodeB "void add(key k, data d)
{
    int i = hash(k);
    while (! (A[i] == 0 || A[i] == k)) {
        i = i + 1; if (i >= N) i = 0;
    }
    if (A[i] == 0) A[i] = k;
    B[i] = d;
}"))
   (P "然而, 测试" (Code "A[i] == 0") "被重复了, 除非编译器进行激进的优化, 否则可能导致运行时开销.")
   (P "另一种尝试使用带有通过" :break "语句实现的 (结构化的) 提前退出的"
      :while "循环:"
      (CodeB "void add(key k, data d)
{
    int i = hash(k);
    while (1) {
        if (A[i] == 0) { A[i] = k; B[i] = d; break; }
        if (A[i] == k) {           B[i] = d; break; }
        i = i + 1; if (i >= N) i = 0;
    }
}"))
   (P "这里最终被重复的是数据的存储" (Code "B[i] = d") ", 它同时出现在"
      (Q "未找到") "和" (Q "找到") "两个分支中. 不过, 这并不会显著影响可读性或性能.")
   (P "另一个更现代的, 在C代码中难以避免" :goto
      "语句的例子是带资源释放的错误处理. 这是用C编写的系统代码中的一种常见惯用法: 当发生错误时, 用"
      :goto "跳转到释放迄今为止所获取资源的代码, 使得这段资源释放代码可以在所有错误之间以及与无错误的情况共享.")
   (P "考虑一个打开文件并分配临时内存的函数:"
      (CodeB "       int retcode = -1;    // error
       int fd = open(filename, O_RDONLY);
       if (fd == -1) goto err1;
       char * buf = malloc(bufsiz);
       if (buf == NULL) goto err2;
       ...
       if (something goes wrong) goto err3;
       ...
       retcode = 0;    // success
err3: free(buf);
err2: close(fd);
err1: return retcode;"))
   (P "函数的收尾部分在返回错误/成功代码之前释放资源" (Code "buf") "和" (Code "fd")
      ", 它只写了一次; 各种错误情况根据在出错之前分配了哪些资源, 分别跳转到标签"
      (Code "err3") ", " (Code "err2") "或" (Code "err1") ".")
   (P "这段代码很容易改写成不使用" :goto "的形式, 但代价是重复资源的释放, 并且有不一致地释放资源的风险:"
      (CodeB "int fd = open(filename, O_RDONLY);
if (fd == -1) return -1;
char * buf = malloc(bufsiz);
if (buf == NULL) { close(fd); return -1; }
...
if (something goes wrong) {
    free(buf); close(fd); return -1;
}
...
free(buf); close(fd); return 0;"))
   (P "与前一个例子一样, 带提前退出的循环使我们能够在避免" :goto
      "语句的同时共享错误处理代码. 这些循环是退化的 (" (Code "do ... while(0)")
      "恰好执行其循环体一次); 它们扮演的是带提前退出的块的角色."
      (CodeB "int retcode = -1;    // error
do { int fd = open(filename, O_RDONLY);
     if (fd == -1) break;
     do { char * buf = malloc(bufsiz);
          if (buf == NULL) break;
          do { ...
               if (something goes wrong) break;
               ...
               retcode = 0;    // success
          } while (0); free(buf);
     } while (0); close(fd);
} while(0); return retcode;"))
   (P "这些例子表明, " :goto
      "语句可以被结构化构造所取代, 但这可能需要额外的运行时测试或代码重复. "
      "情况总是如此吗? 本章的剩余部分将回答这个问题.")
   (H3. "结构化编程的表达能力" #:id "sec22")
   (P "在结构化编程争议中扮演核心角色的一个技术问题是" (Q :goto "消除问题")
      ": 是否总是可以把一个非结构化的程序 (用" :goto "和" :if
      $..h :goto "写成) 变换为一个等价的结构化程序 (使用Algol风格的块, 条件语句和循环)?")
   (P "事实证明, 如果我们允许结构化程序拥有比原程序更多的变量, 那么这个问题有一个简单的解答:")
   ((Theorem #:id "structured:th1")
    "任何非结构化程序 (或者等价地, 任何流程图) 都等价于一个只含单个"
    :while "循环和一个额外整数变量的结构化程序.")
   (P "通过从原程序显式地构造出结构化程序, 这个结果很容易证明. 考虑一个非结构化程序, 它由顺序计算"
      $s_1 ", " $s_2 ", " $..h ", " $s_n " (通常是赋值和过程调用的序列) 组成, 控制由标签1, 2, "
      $..h ", " $n ", 无条件跳转" (Code "goto ℓ") "以及条件跳转"
      (Code "if " (I "b") " then goto ℓ") "表达, 其中" $b "是一个Boolean表达式."
      (CodeB "1: " (Cs "1") "
   if " (Ms "b" "1") " then goto 3
2: " (Cs "2") "
   goto 4
3: " (Cs "3") "
4: " (Cs "4") "
   if " (Ms "b" "4") " then goto 1"))
   (P "首先, 我们把程序重新整理为一组基本块: 每个顺序计算都系统地以一个无条件跳转"
      (Code "goto ℓ") "或一个双路条件跳转" (Code "if " (I "b") " then goto ℓ"
                                                  (Sub "1") " else goto ℓ" (Sub "2"))
      "结尾. 这把直落 (fall-through) 行为具体化为跳到紧随其后的标签的显式跳转. "
      "我们还添加了一个特殊的标签" (Q "0") "来表示程序的结尾. 在上面的例子中, 这样得到:"
      (CodeB "1: " (Cs "1") "
   if " (Ms "b" "1") " then goto 3 else goto 2
2: " (Cs "2") "
   goto 4
3: " (Cs "3") "
   goto 4
4: " (Cs "4") "
   if " (Ms "b" "4") " then goto 1 else goto 0"))
   (P "接下来, 我们引入一个新的整数变量" :pc
      " (程序计数器), 它的取值范围是标签0, 1, " $..h ", " $n
      ", 表示下一个要执行的基本块. " :goto "语句变成对" :pc
      "的赋值. 基本块变成关于" :pc "的值的多路条件语句的各个分支."
      (CodeB "case pc of
    1: " (Cs "1") "
       if " (Ms "b" "1") " then pc := 3 else pc := 2
    2: " (Cs "2") "
       pc := 4
    3: " (Cs "3") "
       pc := 4
    4: " (Cs "4") "
       if " (Ms "b" "4") " then pc := 1 else pc := 0
end case"))
   (P "最后, 我们添加一个" :while "循环, 它重复执行这条" :case
      "语句, 直到" :pc "为零, 此时程序终止."
      (CodeB "pc := 1;
while pc != 0 do
  case pc of
    1: " (Cs "1") "
       if " (Ms "b" "1") " then pc := 3 else pc := 2
    2: " (Cs "2") "
       pc := 4
    3: " (Cs "3") "
       pc := 4
    4: " (Cs "4") "
       if " (Ms "b" "4") " then pc := 1 else pc := 0
  end case
end while"))
   (P "上述构造可以被看作一个转移函数的迭代. 转移函数由多路条件语句" :case
      "实现; 它执行由变量" :pc "指定的基本块, 并相应地更新" :pc
      "和其他变量. 迭代由" :while "循环实现, 它不断执行转移, 直到"
      :pc "为零.")
   (P "这一构造有几种已知的变体: 整数变量" :pc "可以用多个Boolean变量代替; 多路"
      :case "条件语句可以用级联的" :if "-" :then "-"
      :else "条件语句代替.")
   (P (B "一个民间结果. ")
      (Ref "structured:th1") "常被归功于C. Böhm和G. Jacopini. 然而, 他们1966年的文章"
      (Em "Flow diagrams, Turing machines and languages with only two formation rules")
      " (Böhm和Jacopini, 1966) 证明的是一个较弱的结果 (任何流程图都可以被改写成一个含有多个"
      :while "循环和Boolean辅助变量的结构化程序), 并且使用的是基于局部图重写的更复杂的证明.")
   (P (Ref "structured:th1") "以及上面概述的简单证明出现于1967年D. C. Cooper致Comm. ACM编辑的一封信中 (Cooper, 1967). "
      "正如Harel (1980) 所描述的, 自1967年以来, 这个定理及其简单证明在几十篇, 可能几百篇论文和教科书中作为"
      (Q "结构化编程的数学依据")
      "被提及, 很少被归功于Cooper, 常常被归功于Böhm和Jacopini, 也常常根本没有注明出处.")
   (P "Harel把这个结果追溯到S. C. Kleene 1936年的证明: 每个部分递归函数都是某个原始递归函数的极小化. "
      "在这里, 原来的流程图是部分递归函数, 基于" :case
      "的转移函数是原始递归函数, 而" :while "循环是Kleene的极小化算子.")
   (H3. "控制结构之间的归约" #:id "sec:structured-reductions")
   (P "作为" :goto "消除问题的推广, Kosaraju (1974) 引入了两种语言之间"
      (Em "控制结构的归约") "的概念.")
   (P "考虑两种编程语言" $L:script_1 "和" $L:script_2
      ", 它们支持相同的基本命令 (赋值, 过程调用, " $..h
      "), 但控制结构不同 (例如, 一种有结构化的条件语句和循环, 而另一种只有"
      :goto "和" :if "-" :goto ").")
   ((Definition #:id "def:kosaraju")
    (B "[Kosaraju] ")
    "如果对于每个" $L:script_1 "程序, 都存在一个等价的" $L:script_2
    "程序, 它具有相同的基本命令 (没有代码重复) 并且不使用额外的变量, 那么称" $L:script_1
    (Em "可归约到") $L:script_2 ".")
   (P (B "例1: ")
      "在每次迭代结束时进行循环测试的" :do "-" :while
      "循环不能Kosaraju归约到在每次迭代开始时进行循环测试的" :while
      "循环. 事实上, 为了消除"
      (CodeB "do " (I "s") " while " (I "b"))
      "我们要么必须重复" $s ", 如"
      (CodeB "begin " (I "s") "; while " (I "b") " do " (I "s") " end")
      "要么使用一个额外的Boolean变量, 如"
      (CodeB "loop := true; while loop do begin " (I "s") "; loop := " (I "b") " end"))
   (P "与之相对, " :do "-" :while "循环可以归约到带提前退出 ("
      :break ") 的" :while "循环:"
      (CodeB "while true do begin " (I "s") "; if not " (I "b") " then break end")
      "Kosaraju设定的两个条件都成立: 没有重复基本命令" $s ", 也没有额外的变量.")
   (P (B "例2: ")
      "无环流程图不能归约到结构化的" :if "-" :then "-" :else
      "条件语句. 嵌套的条件语句天然地描述基本命令的树; "
      "然而, 如果不借助代码重复或额外的Boolean变量, 它们就无法刻画无环图中存在的基本命令的共享. "
      "例如, 考虑下面的流程图:")
   flowchart-acyclic.svg
   (P "使用结构化的条件语句, 我们要么必须重复命令" $s_2 ":"
      (CodeB "if " (I "a") "
then if " (I "b") " then " (Cs "1") " else " (Cs "2") "
else if " (I "c") " then " (Cs "2") " else " (Cs "3"))
      "要么添加一个Boolean变量, 记录我们之后是否需要执行" $s_2 ":"
      (CodeB "do_s2 := false
if " (I "a") "
then if " (I "b") " then " (Cs "1") " else do_s2 := true
else if " (I "c") " then do_s2 := true else " (Cs "3") ";
if do_s2 then " (Cs "2")))
   (P "然而, 如果我们的目标语言还有带提前退出的块" (Code "block") " " $..h " "
      :break " " $..h " " (Code "endblock")
      ", 那么我们就有了一个真正的Kosaraju归约:"
      (CodeB "block
    if " (I "a") "
    then if " (I "b") " then begin " (Cs "1") "; break end else skip
    else if " (I "c") " then skip else begin " (Cs "3") "; break end;
    " (Cs "2") "
endblock"))
   (P "正如上面的例子所表明的, 提前退出循环 (" :break "语句) 和多层退出 ("
      (Code "break " (I "N")) ", 其中" $N "是要退出的嵌套循环的层数) 会带来很大的差别. "
      "Kosaraju (1974) 证明了带提前退出的循环的语言不能归约到只有普通循环的语言, "
      "并且带有" (&+ $N $1) "层退出的语言不能归约到只带有" $N "层或更少层退出的语言.")
   (H3. "可归约的控制流图" #:id "sec:structured-CFG")
   (P "控制流图 (CFG) 是流程图的形式化. 在编译器中, CFG常被用作程序的中间表示 (IR): "
      "它们既能表示结构化控制也能表示非结构化控制, 并且支持许多程序变换, 静态分析和优化.")
   (P "CFG是一个有向图. CFG的一个结点是一个基本块: 一串基本命令 (赋值, 函数调用, 等等), "
      "以一个控制转移结尾, 如无条件分支, 条件分支, 或函数返回. CFG的边表示所有这样可能的转移. "
      "一个结点如果以无条件分支结尾, 就有一条出边; 如果以" :if "-" :then
      "-" :else "条件语句结尾, 就有两条; 如果以" $N "路条件语句结尾, 就有" $N
      "条; 如果以函数返回结尾, 就没有出边.")
   (P "例如, 下面是一个小的结构化程序及其对应的CFG:")
   (CTable
    (Row (CodeB "for (i = 0; i &lt; 5; i++)
{
  printf(\"*\");
}")
         cfg-for-loop.svg))
   (P (B "支配的概念")
      "对于分析CFG的结构很有用. 我们说CFG的结点" $A (Em "支配") "结点" $B ", 如果"
      $A "必然在" $B "之前执行: 从入口结点到" $B "的每条路径都经过" $A ". 考虑这个CFG:")
   cfg-dominance.svg
   (P "每个结点都支配它自己. 入口结点" $A "支配所有结点. 结点" $D "支配" $E
      ", 因为除了经过" $D "之外没有其他办法到达" $E ". 与之相对, " $B "不支配" $D
      ", 因为路径" (: $A $C $D) "避开了" $B "; 同样, " $C "也不支配" $D ". 类似地, "
      $D "和" $E "都不支配" $A ", 因为平凡路径" $A "避开了" $D "和" $E ".")
   (P "支配导出了CFG边的一种分类. 我们说一条边" (&-> $U $V) "是" (Em "回边")
      ", 如果它的目标" $V "支配它的源" $U "; 否则, 它是一条" (Em "前向边")
      ". 在上面的例子中, 边" (&-> $E $A) "是回边, 其他所有边都是前向边.")
   (P "回边天然地对应于CFG中的循环: 如果我们有一条边" (&-> $U $V) ", 并且" $V "支配"
      $U ", 那么我们也有一条路径" (&->* $V $U) ", 因而有一个环"
      (: $U $-> $V $->* $U) ". 然而, 并非所有循环都涉及回边. 在上面的例子中, 结点"
      $B "和" $C "之间有一个循环, 但两者都不支配对方.")
   (P (B "可归约的CFG")
      "是所有循环都涉及回边的那些CFG. 更精确地说, 一个CFG是" (Em "可归约的")
      ", 如果它的前向边构成一个无环图.")
   (P "在上面的例子中, 这个CFG不是可归约的, 因为在擦去回边" (&-> $E $A) "之后, 结点"
      $B "和" $C "之间仍然有一个环. 然而, 下面这个没有从" $C "到" $B
      "的边的CFG是可归约的: 删去回边" (&-> $E $A) "之后不再有环.")
   cfg-reducible.svg
   (P "可归约性还有其他几种等价的定义. 例如, 一个CFG是可归约的当且仅当通过反复应用下面的变换T1和T2, "
      "它可以被收缩为单个结点且没有边:")
   cfg-t1-t2.svg
   (P "T1移除自环, T2把结点" $B "与它唯一的前驱" $A "合并.")
   (P "可归约的CFG比一般的CFG更容易分析和优化, 原因之一是每个循环都是一个" (Em "自然循环")
      ", 并且只有一个" (Em "循环头") ". 形式地说, 一个循环" $L
      "是一个强连通的结点集合. 它是一个自然循环, 如果存在一个结点" (&in $H $L)
      " (循环头), 它支配" $L "中的每个结点, 并且" $L "中的每个结点都有一条停留在" $L
      "内的到" $H "的路径.")
   cfg-natural-loop.svg
   (P "在上面的例子中, " (: $A $B $C) "是一个以" $A "为循环头的自然循环. "
      "虽然它在" $B "和" $C "处有两个出口, 但它只能通过" $A "进入. 与之相对, "
      (: $D $E $F) "不是自然循环, 因为它可以从两个不同的地方进入: 顶部的" $D
      "或中间的" $E ". 因此, " $D "不支配" $E ", 也就没有循环头.")
   (H3. "可归约性与结构化控制" #:id "sec:structured-reducibility")
   (P "结构化控制与CFG的可归约性密切相关. 在一个方向上, 到目前为止我们见过的所有控制结构在编译之后都产生可归约的CFG. "
      "这包括条件语句 (" :if "-" :then "-" :else ", 多路"
      :switch "), 循环 (测试在开头, 在末尾或在中间), 以及提前退出 ("
      :return ", " :break ", " :continue
      "). 事实上, 所有这些构造都产生带有唯一循环头的自然循环. "
      "为了得到一个不可归约的CFG, 我们需要一个可以从两个不同的地方进入的循环: "
      "要么是一个有" :goto "跳入其内部的结构化循环, 要么是一个完全由" :goto
      "语句构成的非结构化循环. 如果我们的源语言不支持一般的" :goto
      ", 不可归约的CFG就不会出现.")
   (P "在另一个方向上, 我们有下面的定理, 它由Peterson等人 (1973) 首先证明并发表:")
   ((Theorem #:id "structured:th2")
    "可归约控制流图的语言可以Kosaraju归约到一种具有块结构控制的语言, 该语言包含条件语句, 块, 无限循环, 以及多层退出 ("
    (Code "break " (I "N")) "和" (Code "continue " (I "N")) ").")
   (P "Peterson等人的证明是构造性的: 它概述了一个算法, 给定一个可归约的CFG, 构造出一个等价的结构化程序. "
      "然而, 这个算法由三趟组成, 相当复杂. Ramsey (2022) 最近发表了一个更简单的单趟算法, "
      "它通过对给定CFG的" (Em "支配树") "进行归纳来进行.")
   (P "支配树与CFG有相同的结点. 结点" $A "的子结点是以" $A "为直接支配者的那些结点" $B
      ", 意思是: " (&!= $A $B) ", " $A "支配" $B ", 并且在" $A "和" $B "之间没有支配者"
      (Q "插在中间") " (如果" $A "支配" $X "且" $X "支配" $B ", 那么" (&= $X $A) "或"
      (&= $X $B) ").")
   cfg-dominator-tree.svg
   (P "例如, 上面左边的CFG有右边所示的支配树. 结点" $A "有四个子结点: " $B "和" $D
      ", 它们是" $A "在CFG中的直接后继; 还有" $E "和" $F ", 它们不是直接后继, 但可以从"
      $A "经两条不同的路径到达.")
   (P "Ramsey的算法通过在支配树上递归来进行. 对于每个结点, 产生一条结构化命令, "
      "其中合并了为该结点的每个子结点产生的结构化命令. 我们从根" $A "开始. "
      "它是一个循环头, 因此生成一个循环:"
      (CodeB "loop { ... }"))
   (P $A "在支配树中有两个子结点" $B "和" $D ", 它们是CFG中的直接后继. 因此, 生成一个关于"
      $A "的条件语句, 以" $B "和" $D "作为" (Q "then") "和" (Q "else") "分支. 然而, "
      $A "在支配树中还有另外两个子结点" $E "和" $F ", 我们需要把它们恰好放在块之后, 以便可以用"
      :break "语句跳转到它们. 这样得到如下的形状:"
      (CodeB "loop {
  block {
    block {
      if (" (I "A") ") { /* placeholder for " (I "B") " */ }
         else { /* placeholder for " (I "D") " */ }
    }
    /* placeholder for " (I "E") " */
  }
  /* placeholder for " (I "F") " */
}"))
   (P "注意" $E "必须放在内层块中, 而" $F "放在外层块中, 因为" $E "会流向" $F
      ". Ramsey的算法使用CFG的逆后序编号来确定块的这种嵌套.")
   (P "现在我们对四棵子支配树进行递归, 把得到的命令插入上面标记为" $B ", " $D ", " $E
      "和" $F "的占位处. 我们得到:"
      (CodeB "loop {
  block {
    block {
      if (" (I "A") ") { if (" (I "B") ") { " (I "C") " ... } else { ... } }
         else { if (" (I "D") ") { ... } else { ... } }
    }
    " (I "E") " ...
  }
  " (I "F") " ...
}"))
   (P "剩下要做的就是用实现CFG所规定的控制转移的命令来填充这些省略号. "
      "如果控制只是直落, 这些命令可以什么都没有; 或者是" (Code "break " (I "N"))
      ", 以终止" $N "个外围的块或循环; 或者是" (Code "continue " (I "N"))
      ", 以重新开始第" $N "个外围循环. 在这里, " $C "需要接着执行" $F
      ", 隔着两个外围块, 因此需要一条" (Code "break 2") "命令. " $D "的" (Q "then")
      "分支接着执行" $E ", 隔着一个块, 因此我们使用" (Code "break 1") ". " $D "的"
      (Q "else") "分支接着执行循环头" $A ", 因此我们使用" (Code "continue 1")
      ". 最终, 我们得到如下的结构化程序:"
      (CodeB "loop {
  block {
    block {
      if (" (I "A") ") { if (" (I "B") ") { " (I "C") "; break 2; } else { break 1; } }
         else { if (" (I "D") ") { break 1; } else { continue 1; } }
    }
    " (I "E") ";
  }
  " (I "F") "; break 1;
}"))
   (P "算法完整的Haskell代码及其正确性的证明概要, 请读者参阅 (Ramsey, 2022).")
   (H3. "深入阅读" #:id "sec26")
   (P "Knuth的综述 (Knuth, 1974) 对20世纪60年代末和70年代初关于结构化编程的争论作了很好的历史总结. "
      "它作为一位20世纪70年代的专家程序员的非常平衡的观点也很有意思, 这些观点涉及"
      :goto "语句的恰当使用, 以及对替代性的结构化编程惯用法的更好的语言支持.")
   (P "许多编译器教科书都讨论了控制流图及其作为中间表示的用途. Cooper和Torczon (2004) "
      "很好地概述了控制流图 (第5.2节) 以及支配与支配树, 包括它们与静态单赋值 (SSA) 中间表示的关联 (第9.2节和第9.3节). "
      "Aho等人 (2006) 的第9.6节更详细地讨论了循环, 支配者和可归约性.")
   (P "Ramsey (2022) 精彩地解释了可归约CFG到结构化程序的翻译, 包括一个Haskell参考实现以及对早期工作的广泛讨论. "
      "Ramshaw (1988) 报告了在一个规模可观的代码库 (TeX的Pascal源代码) 中消除" :goto
      "语句, 同时尽可能保留原代码结构的工作. 从机器码反编译到高级结构化语言时也会出现类似的问题 "
      "(Brumley等人, 2013; Yakdan等人, 2015).")
   (H2. "非局部控制: 子例程, 过程, 函数" #:id "ch:nonlocal")
   (H3. "用于代码复用的子例程" #:id "sec:nonlocal-subroutines")
   (P "许多程序会不止一次地进行某些计算. 例如, 一个计算几何应用可能需要求解多个二次方程. "
      "我们怎样才能只把下面的代码写一次, 而在每次需要求解二次方程时简单地" (Q "调用它") "呢?"
      (CodeB "D = SQRT(B*B - 4*A*C)
X1 = (-B - D) / (2*A)
X2 = (-B + D) / (2*A)"))
   (P "在计算机的早期, 程序被称为" (Q "例程") " (routine); 因此, 可复用的代码片段自然地被称为"
      (Q "子例程") " (subroutine), 后来又称为" (Q "子程序") " (subprogram).")
   (P (B "汇编语言中的子例程. ")
      "子例程可以在任何具有" (Q "计算跳转") "指令的语言中实现. "
      "例如, 下面是一个用某种汇编语言写成的求解二次方程的子例程的大纲:"
      (CodeB "; Solve quadratic equation AX^2 + BX + C = 0
; Input: A in r1, B in r2, C in r3, return address in r4
; Output: solutions in r1 and r2
quadratic:
        mul r5, r2, r2     ; compute solutions
        ...
        jmp r4             ; return to caller"))
   (P "除了三个参数" :A ", " :B "和" :C
      "之外, 这个子例程还接受第四个参数, 即子例程完成时应当跳转到的代码地址. "
      "子例程的每次调用都会在跳转到子例程的第一条指令之前设置这个返回地址:"
      (CodeB "        mov r4, L100       ; set return address
        jmp quadratic      ; invoke subroutine
L100:   ...                ; execution resumes here"))
   (P "大多数指令集架构都提供一条" :call
      "指令, 它跳转到给定的代码地址, 同时把下一条指令的地址存放在一个寄存器中或栈上. "
      "单条" :call "指令就足以调用一个子例程:"
      (CodeB "call quadratic, r4   ; first invocation
...                  ; execution resumes here
...
call quadratic, r4   ; second invocation
...                  ; execution resumes here"))
   (P "嵌套的子例程, " (Em "即") "调用其他子例程的子例程, 可以通过把不同的返回地址存放在不同的寄存器"
      (Code "r4") ", " (Code "r5") "等中来处理, 或者通过把返回地址保存在内存中, 通常是在调用栈上.")
   (P (B "Fortran I中的子例程. ")
      "Fortran I有计算跳转 (" (Code "GOTO DEST") "命令, 其中" (Code "DEST")
      "是一个变量) 以及把一个变量设为某个标签的值的能力 (" (Code "ASSIGN LBL TO DEST")
      "命令). 这足以用和汇编语言中相同的方式编写子例程, 用变量来传递参数和返回地址. 例如:"
      (CodeB "200    D = SQRT(B*B - 4*A*C)
       X1 = (-B + D) / (2*A)
       X2 = (-B - D) / (2*A)
       GOTO RETADDR"))
   (P "下面是对这个子例程的一次调用:"
      (CodeB "1000   A = 3
       B = -8
       C = 1
       ASSIGN 1010 TO RETADDR
       GOTO 200
1010   PRINT X1"))
   (H3. "过程与函数" #:id "sec:nonlocal-procedures")
   (P "上面描述的简单子例程不便于代码复用: 子例程和主程序共享所有的变量, "
      "需要非常小心地在不同的子程序中使用不同的变量名. 1958年的Fortran II, 以及紧随其后1960年的Algol, "
      "为代码复用引入了更好的语言支持: " (Em "过程") "和" (Em "函数")
      ". 今天几乎所有的编程语言中都能找到这种支持.")
   (P (B "Fortran II中的子例程与函数. ")
      "Fortran II支持三种带显式参数的子程序: 子例程, 简单函数和一般函数.")
   (P "子例程对应于我们现在所说的过程: 接受参数并且可以从多个位置调用的命令. "
      "例如, 下面是用Fortran II写的二次方程求解器:"
      (CodeB "SUBROUTINE QUADRATIC(A, B, C, X1, X2)
    D = SQRT(B*B - 4*A*C)
    X1 = (-B + D) / (2*A)
    X2 = (-B - D) / (2*A)
    RETURN
END"))
   (P "下面是对这个过程的一次调用:"
      (CodeB "CALL QUADRATIC(1.0, -2.0, 5.0, Y1, Y2)"))
   (P :CALL "命令不仅进行控制到子例程以及返回到调用之后那一点的转移, 还进行参数的传递. "
      "作为变量或数组的实参以引用传递. 因此, 在" :QUADRATIC "中对变量" :X1
      "和" :X2 "的赋值实际上是对调用者中变量" (Code "Y1") "和" (Code "Y2")
      "的赋值. 其他实参以值传递. 因此, " :QUADRATIC "中的变量" :A ", "
      :B "和" :C "被初始化为" (Code "1.0") ", " (Code "-2.0") "和"
      (Code "5.0") ". {译注: 对这组实参, 判别式" (&= (&- (&i* (Mn "2.0") (Mn "2.0")) (&i* $4 (Mn "1.0") (Mn "5.0"))) (Mn "-16.0"))
      "为负, 因此" (Code "SQRT") "的实参是负数, 方程没有实根. 这个例子只用来说明参数传递.}")
   (P "所有变量都是某个子程序或主程序的局部变量, 除非它们被声明为" :COMMON
      ". 在上面的例子中, " :QUADRATIC "中对" :D
      "的赋值不会影响调用者中的变量" :D ", 因为它们是两个不同的变量.")
   (P "Fortran II中的简单函数只是带参数的表达式. 例如, 一个在两个值" :A "和"
      :B "之间进行线性插值的函数可以定义为"
      (CodeB "INTPOL(X) = A * X + B * (1 - X)")
      "并且可以像内建函数" (Code "SIN") ", " (Code "COS") "等一样在表达式中使用:"
      (CodeB "X2 = INTPOL(0.5)
X3 = INTPOL(0.3333) - INTPOL(0.6666)"))
   (P "另一方面, 一般函数和子例程一样由一条或多条命令组成. 为了向其调用者返回一个值, "
      "函数会设置与函数同名的变量. 例如, 下面是一个计算并返回一个数组中数的平均值的函数:"
      (CodeB "FUNCTION AVRG(ARR, N)
DIMENSION ARR(N)
    SUM = ARR(1)
    DO 10 I = 2, N
    SUM = SUM + ARR(I)
10  CONTINUE
    AVRG = SUM / FLOATF(N)
    RETURN
END"))
   (P "注意标号10的语句之后那一行对" (Code "AVRG") "的赋值: 正是它定义了这个函数返回的值. "
      "{译注: 原文写作" (Q "line 10") ", 但这条赋值是清单的第7行, 紧跟在标号为10的语句之后.}")
   (P "一般函数和简单函数一样在表达式中调用:"
      (CodeB "X = AVRG(A, 20) + AVRG(B, 10)"))
   (P (B "Algol 60中的过程")
      "类似于Fortran II的子例程和一般函数. 粗略地说, 一个过程是一个带参数的块语句; "
      "它可以选择性地带有一个返回值, 从而可以作为函数使用. 然而, 与Fortran II不同, "
      "Algol 60根据参数的声明方式, 以值或者以名字传递参数. 此外, 过程可以是递归的, "
      "可以嵌套在其他过程中, 也可以作为实参传递给其他过程.")
   (P "下面是作为Algol过程的二次方程求解器:"
      (CodeB "procedure quadratic(a, b, c, x1, x2);
     value a, b, c;
     real a, b, c, x1, x2;
begin
  real d;
  d := sqrt(b * b - 4 * a * c);
  x1 := (-b + d) / (2 * a);
  x2 := (-b - d) / (2 * a)
end;"))
   (P "两个参数" :x1 "和" :x2 "没有被声明为" (Code "value")
      ", 因此以名字传递. 于是, 在" :quadratic "中对" :x1 "和"
      :x2 "的赋值会影响调用者提供的实参, 而对" :a ", " :b "和"
      :c "的赋值在" :quadratic "之外不会有任何效果.")
   (P "下面是积分的一种朴素计算, 写成一个以函数为参数的函数:"
      (CodeB "real procedure integral(f, a, b, steps);
    value a, b, steps;
    real procedure f; real a, b; integer steps;
begin
    real sum;
    sum := 0;
    for x := a step (b - a) / steps until b do
        sum := sum + f(x);
    integral := sum / steps
end"))
   (P "下面是一个使用" (Code "integral") "的例子, 它还展示了嵌套的过程:"
      (CodeB "real procedure test(a, b);
    value a, b;  real a, b;
    begin
        real procedure interpolate(x);
            value x; real x;
        begin
            interpolate := a * x + b * (1 - x)
        end;
        test := integral(interpolate, 0.0, 10.0, 200)
    end"))
   (P "注意, 内层过程" :interpolate "可以访问外围过程" :test "的变量"
      :a ", " :b ".")
   (P (B "Algol 60中的实参传递")
      "由著名的" (Em "复制规则") "规定, 它在" (I "Report on the Algorithmic Language ALGOL 60")
      " (Backus等人, 1960) 中是这样给出的:")
   (Blockquote
    (P "任何未在value列表中列出的形式参数, 在整个过程体中都被替换为相应的实际参数 [" $..h
       "] 通过这一过程插入的标识符与过程体中已经存在的其他标识符之间可能的冲突, "
       "将通过对所涉及的形式标识符或局部标识符作适当的系统性更改来避免 [" $..h
       "] 最后, 如上修改过的过程体被插入到过程 [调用] 语句的位置并执行."))
   (P "这一描述让人联想到lambda演算及相关函数式语言中的按名调用 (见" (Ref "sec:fun-FUN") "), "
      "以及Scheme等语言中的卫生宏展开. 然而, 与lambda演算不同, Algol是一门命令式语言; "
      "与复制规则相结合, 这会导致令人惊讶的行为! 考虑下面的求和函数:"
      (CodeB "real procedure sum(k, l, u, ak)
      value l, u;  integer k, l, u;  real ak;
   begin
      real s;
      s := 0;
      for k := l step 1 until u do
         s := s + ak;
      sum := s
   end;"))
   (P "这个函数非常灵活, 可以用来"
      (Ul (Li "对大小为" :m "的数组" :A "的元素求和: "
              (Code "sum(i, 1, m, A[i])"))
          (Li "计算从" (^ $1 $2) "到" (^ $n $2) "的平方和: "
              (Code "sum(i, 1, n, i * i)"))
          (Li "对矩阵" :A "的元素求和: "
              (Code "sum(i, 1, m, sum(j, 1, m, A[i,j]))"))))
   (P "在这三个例子中, 复制规则把循环下标" :k "替换为" :i ", 并把实参"
      (Code "ak") "替换为一个依赖于" :i
      "的表达式. 因此, 循环进行的正是所期望的求和. (这个技巧被称为" (Q "Jensen技巧") ".)")
   (P "复制规则也可能产生一些不想要的, 难以通过阅读代码猜到的效果. 考虑下面的过程:"
      (CodeB "procedure swap(a, b)
    integer a, b;
    begin
        integer temp;
        temp := a;
        a := b;
        b := temp
    end;"))
   (P "这个过程并不总是交换它的实参! 例如, " (Code "swap(A[i], A[j])")
      "如预期那样工作, 但根据复制规则, " (Code "swap(i, A[i])") "等价于"
      (CodeB "begin integer temp; temp := i; i := A[i]; A[i] := temp end")
      "对" :i "的赋值干扰了随后对" (Code "A[i]") "的赋值.")
   (P "由于复制规则的这些微妙之处, 也由于它难以正确而高效地实现, Algol家族中后来的语言, "
      "如Algol 68, Pascal, Ada, C和C++, 都放弃了按名调用, 而使用按值调用和按引用调用的组合.")
   (H3. "函数的设计维度与实现策略" #:id "sec30")
   (P (B "术语. ")
      "在本章的剩余部分, 我们用" (Q "函数")
      "作为子程序, 子例程, 过程和函数的统称. 子例程和过程可以被看作不返回值的函数, 就像类C语言中"
      (Code "void") "类型的函数.")
   (P (B "设计维度. ")
      "大多数编程语言都支持函数, 其表达能力和易用性各不相同. 可以识别出以下设计维度:"
      (Ul (Li (B "实参传递语义: ")
              "实参是以值, 以引用, 以指针, 以复制入/复制出, 还是以名字传递.")
          (Li (B "递归与可重入性: ")
              "由于递归, 并发或其他形式的可重入性, 对同一个函数的多个调用能否同时处于活动状态.")
          (Li (B "嵌套: ")
              "Algol和Pascal等语言支持嵌套函数, 其中内层函数可以访问外层函数的局部变量, 如"
              (Ref "sec:nonlocal-procedures") "中的" :interpolate "/" :test
              "例子. 其他语言, 如Fortran和C, 只限于" (Q "扁平")
              "函数, 除了其局部变量之外只能访问全局变量.")
          (Li (B "变量作用域: ")
              "大多数语言遵循词法作用域的规则, 其中变量的值由离它最近的外围绑定决定. "
              "然而, 在Bourne shell, Logo或早期版本的Lisp等动态作用域语言中, "
              "变量的值是该变量最近一次执行的绑定的值.")
          (Li (B "变量生存期: ")
              "一个变量可以在整个程序执行期间保持其值, 或者只在一个块的执行期间保持其值. 例如, 在C中, 声明为"
              (Code "static") "的局部变量以整个程序执行为其生存期, 尽管其作用域仅限于声明它的块.")
          (Li (B "函数作为值: ")
              "在函数式语言中, 函数是第一级值: 就像数一样, 函数可以作为实参或结果传给其他函数或从其他函数返回, "
              "也可以存放在数据结构中. 在光谱的另一端, 在Fortran中, 函数和子例程不能作为值使用, 只能被调用. "
              "介于两者之间, Algol和Pascal支持把过程作为实参传给其他过程, 但不支持过程作为值的其他用法.")))
   (P "这些设计选择与执行期间用于表示" (Em "运行时环境")
      "的实现技术密切相关. 运行时环境为在程序中给定点处于作用域内的变量指派值. "
      "在编译后的代码中, 环境用各种类型的存储来具体实现: 处理器寄存器, 固定的内存位置, "
      "调用栈中的位置, 垃圾回收的或显式管理的堆中的位置, 等等. "
      "取决于实现环境所用的策略, 上面列出的函数的某些特性可能被支持, 也可能不被支持.")
   (P (B "静态分配的环境. ")
      "这是最早的Fortran编译器所使用的策略. 环境由全局的, 静态分配的内存位置表示: 每个"
      :COMMON "变量一个位置; 函数的每个变量和参数一个位置; "
      "每个函数一个位置, 用于保存该函数在其调用者中的返回地址. 考虑左边的程序:")
   (CTable
    (Row (CodeB "DIMENSION " (Blue "A") "(10)

SUBROUTINE F(" (Green "A") ", " (Green "N") ")
  ... " (Green "I") " ... " (Green "J") "...

SUBROUTINE G(" (Red "X") ", " (Red "Y") ")
  COMMON " (Blue "A") "
  ... " (Blue "A") " ... " (Red "I") " ... " (Red "J") " ...")
         env-static.svg))
   (P "环境的表示显示在右边. 注意, 全局变量" :A "和子例程" :F "的参数"
      :A "被放在不同的内存位置, 因为它们代表不同的程序变量; " :F "和"
      (Code "G") "的局部变量" :I "和" :J "也是如此.")
   (P "这种实现技术非常简单: 用于表示环境的所有内存都在链接时静态分配; 程序执行期间不发生动态分配. "
      "它的主要局限在于不支持递归和其他形式的可重入性. 例如, 如果上面的函数" :F
      "是递归的, 那么就会有局部变量" :A ", " :N ", " :I ", "
      :J "的多个绑定同时处于活动状态, 还有" :F
      "的调用者中的多个返回地址需要记录; 这需要对变量绑定和返回地址进行动态内存分配, 通常是在栈上.")
   (P (B "作为栈帧的环境. ")
      "这种方法使用一个由" (Em "活动记录") " (也称为" (Em "栈帧")
      ") 构成的栈. 每次函数调用都把一个新的帧压入栈中. 这个帧包含被调用函数的参数, "
      "局部变量和返回地址的值. 当函数返回时, 这个帧被弹出栈. 全局变量仍然是静态分配的.")
   (P "考虑左边的Algol递归过程和右边的栈:")
   (CTable
    (Row (CodeB "procedure g(" (Red "x") ", " (Red "y") ")
  integer " (Red "x") ", " (Red "y") "; value " (Red "x") ", " (Red "y") ";
begin
  integer " (Red "i") ", " (Red "j") ";
  ...
end;
procedure f(" (Green "n") ")
  integer " (Green "n") "; value " (Green "n") ";
begin
  integer " (Green "i") ";
  if n = 0 then f(1)
           else g(...)
end")
         env-stack.svg))
   (P "栈向下增长. 从另一个过程, 比如说" :h ", 以实参0对" :f
      "的第一次调用, 压入一个帧, 其中有一个返回到" :h "中的返回地址, 以及"
      :f "的变量" :n "和" :i "的绑定. 然后过程" :f
      "递归地调用自身, 压入第二个帧, 其中有一个返回到" :f "中的返回地址, 以及"
      :n "和" :i "的绑定. " :f "以实参1进行的第二次活动调用"
      :g ", 压入显示在栈底的第三个帧, 其中有一个在" :f "中的返回地址, 以及"
      :g "的变量和参数的绑定.")
   (P "这种基于栈的环境实现在今天的编程语言实现中几乎被普遍使用. 它天然地支持递归. "
      "如果禁止嵌套函数, 像C那样而不像Algol那样, 那么它也支持函数作为第一级值: "
      "函数的值就是一个代码指针, 指向函数代码的入口点. 由于非嵌套过程的所有自由变量都是静态分配的全局变量, "
      "{原注: 函数的自由变量是在函数体和参数中被引用但未被定义的变量.} "
      "因此在调用函数时无需向它传递环境中动态分配的部分.")
   (P (B "嵌套函数的栈帧. ")
      "在嵌套函数的情形中, 如Algol, 一个函数必须能够访问其外围函数的局部变量. "
      "这可以通过按照函数的嵌套关系把栈帧链接起来实现: 一次函数活动的栈帧包含一个称为"
      (Em "访问链") "的指针, 指向紧邻的外围函数最近一次活动的栈帧. "
      "通过遍历这条栈帧链, 可以取得对一个函数可见的任何变量的值.")
   (P "考虑前一个例子的如下变体, 其中过程" :g "现在嵌套在过程" :f "内部:")
   (CTable
    (Row (CodeB "procedure f(" (Green "n") ")
  integer " (Green "n") "; value " (Green "n") ";
begin
  integer " (Green "i") ";
  procedure g(" (Red "x") ", " (Red "y") ")
    integer " (Red "x") ", " (Red "y") "; value " (Red "x") ", " (Red "y") ";
  begin
    integer " (Red "j") ";
    ...
  end;
  if n = 0 then f(1)
           else g(...)
end")
         env-access-link.svg))
   (P "注意从" :g "的帧指向" :f "最近一次调用的帧的访问链 (橙色箭头), "
      :f "是包围" :g "的过程. 这个链接使" :g "能够访问在"
      :f "中声明的变量" :i "和" :n ". 同样, " :f
      "的两个帧都包含一个访问链, 指向包围" :f
      "的过程 (如果有的话) 最近的帧, 如果没有外围过程, 则是一个空指针. "
      "还要注意, 访问链并不按照栈帧在调用栈上出现的顺序来链接它们: "
      "一个函数的调用者一般不是紧邻的外围函数, 如上面例子中对" :f "的递归调用所示. "
      "{译注: 原图中" :g "的帧里画的局部变量是" :i ", 但在这个嵌套版本中" :g
      "只声明了" :j " (" :i "属于" :f "), 这里已改为" :j ".}")
   (P "在这种方法中, 函数值不能仅仅表示为代码指针, 因为现在函数的自由变量可以是其他函数的局部变量, "
      "其值要在动态分配的栈帧中寻找. 因此, 函数值必须表示为" (Em "闭包")
      ": 由指向函数代码的指针和指向对应于外围函数的栈帧链的指针构成的序对. "
      "然而, 这些函数闭包的生存期很短: 一旦某个外围函数返回, 栈帧链就失效了. "
      "正因如此, Algol和Pascal允许把函数作为实参传给其他函数, 但不允许作为函数结果返回, "
      "也不允许存放在数据结构中.")
   (P (B "堆分配的闭包与对象. ")
      "为了去除对函数的这些限制, 并能够把它们用作第一级值, "
      "我们需要在一个不遵循栈规则的内存堆中分配函数闭包和运行时环境的某些部分. "
      "这样, 闭包就不会在函数返回时失效; 如果堆使用自动内存管理 (垃圾回收), "
      "它们在整个程序执行期间都保持可用; 如果使用手动内存管理, 则保持可用直到被程序释放.")
   (P "朴素地, 我们可以为所有函数调用在堆上分配所有活动记录. 然而, 这可能代价高昂. "
      "更好的替代方案是只在堆上分配运行时环境中函数闭包实际需要的那些部分, 即函数的自由变量的值. "
      "这是今天大多数函数式语言所采用的方法: 一个函数闭包是一个堆分配的记录, "
      "其第一个字段包含指向函数代码的指针, 其余字段包含函数的自由变量的值. "
      "仍然使用活动记录的栈来存储返回地址以及没有被函数闭包捕获的变量绑定.")
   (P "例如, 考虑OCaml函数" (Code "fun x -> a * x + b") ", 其中" :a "和"
      :b "是在函数之外绑定的自由变量. 当这个函数在" :a "为2且" :b
      "为5的上下文中被求值时, 以下函数闭包会在堆上被构造出来:")
   closure-heap.svg
   (P "这里函数的代码以C句法显示. 它是一个封闭的函数, 以闭包本身作为第一个实参, 从中可以取得自由变量"
      :a "和" :b "的值. 例如, 把这个闭包" :c "应用于实参8, 就相当于调用函数"
      (Code "c->code") "并把" :c "作为一个额外的实参传给它, 如" (Code "c->code(c, 8)") ".")
   (P "面向对象编程语言也使用这种自应用语义. 一个对象 (类的一个实例) 的运行时表示类似于函数闭包的运行时表示: "
      "一个记录, 包含类的实例变量的值, 外加一个指向把方法名映射到代码指针的" (Q "v-table")
      "的指针. 实现一个方法的代码会得到一个指向该对象的指针作为额外的实参, 使方法能够访问实例变量. "
      "从这个角度看, 函数闭包可以被看作只有单个" (Code "apply")
      "方法的对象, 而对象可以被看作有多个入口点 (每个方法一个) 的函数闭包.")
   (H3. "函数调用周围的控制流" #:id "sec:procedures-control-flow")
   (P (B "简单的函数调用. ")
      "在Fortran II中, 函数调用周围的控制流很简单: 当函数返回时, 执行总是从句法上紧跟在调用之后的命令继续. "
      "换言之, 调用" (Code "CALL " (I "proc") "(" (Ms "e" "1") ", …, " (Ms "e" "n") ")")
      "是一条基本命令, 就像赋值" (Code (I "x") " = " (I "e"))
      "一样, 只不过调用不保证终止. 此外, 由于代码标签是函数局部的, 一个函数不能用"
      :goto "跳转到另一个函数.")
   (P (B "多个返回点. ")
      "在Fortran 77中, 一个子例程除了" :CALL
      "之后的那一点之外还可以有其他返回点. 这些备选返回点是作为额外实参传递的标签.")
   (P "例如, 下面是一个二次方程求解器, 如果没有实数解, 它就返回到一个备选点:"
      (CodeB "SUBROUTINE QUADRATIC(A, B, C, X1, X2, *)
    D = B*B - 4*A*C
    IF (D .LT. 0) RETURN 1
    D = SQRT(D)
    X1 = (-B + D) / (2*A)
    X2 = (-B - D) / (2*A)
    RETURN
END"))
   (P "下面是一个使用的例子:"
      (CodeB "    CALL QUADRATIC(1.0, -2.0, 12.5, X1, X2, *99)
    ...
99  WRITE (*,*) 'Error - no real solutions'
    STOP"))
   (P "参数列表中的每个" (Code "*") " (星号) 字符代表一个备选返回点. 它对应于" :CALL
      "的实参列表中的一个标签 (这里是" (Code "*99") "). " (Code "RETURN 1") "语句的意思是"
      (Q "分支到第一个备选返回点") ", 而普通的" (Code "RETURN") "语句的意思是"
      (Q "分支到默认的返回点") ". {译注: 原文的标号写作" (Code "99:") ", 但Fortran的语句标号后面不加冒号, 这里已删去.}")
   (P (B "非局部goto. ")
      "在Algol 60及其后代中, 只要" :goto "处于标签" $L "的定义的作用域内, 一条"
      (Code "goto " (I "L")) "命令就可以跳出一个或多个外围的块. 即使" :goto "与"
      $L "的定义在不同的过程中, 只要遵守作用域约束, 这也行得通.")
   (P "考虑下面的Algol程序:"
      (CodeB "begin
    procedure fatal_error;
    begin
        writeln('Fatal error, exiting');
        goto terminate
    end;
    ...
  terminate:
end"))
   (P "在程序中任何地方对" (Code "fatal_error") "的任何调用都会打印一条错误信息, 并跳转到位于程序最末尾的"
      :terminate "标签, 使程序立即终止.")
   (P "Algol还支持把标签作为实参传给过程. 这可以用来实现Fortran 77风格的带多个返回点的过程. "
      "例如, 下面是一个带错误处理的二次方程求解器:"
      (CodeB "procedure quadratic(a, b, c, x1, x2, err);
     value a, b, c;
     real a, b, c, x1, x2;
     label err;
begin
  real d;
  d := b * b - 4 * a * c;
  if d &lt; 0 then goto err;
  d := sqrt(d);
  x1 := (-b + d) / (2 * a);
  x2 := (-b - d) / (2 * a)
end;"))
   (P "Pascal不支持把标签作为函数实参, 但可以通过传递一个过程体为跳转到所需标签的"
      :goto "的过程来达到同样的效果.")
   (P "非局部" :goto "的这种用法比Fortran 77的多个返回点更强大: 传给" :quadratic
      "的标签" (Code "err") "不一定定义在" :quadratic
      "的调用者中, 而可以定义在任何外围函数中. 因此, " (Code "goto err")
      "不一定返回到调用者, 而可以跳转到调用栈中的任何地方.")
   (P (B "异常. ")
      "这种通过" (Q "跳出函数") "来发出错误信号的惯用法, 在C++, Java, Python或OCaml等语言中也可以用"
      (Em "异常") "来实现. 异常与异常处理将在" (Ref "ch:exceptions") "中详细讨论. 简而言之, 异常由两个语言构造支持. "
      "第一个在Java中写作" :throw ", 它抛出一个异常: 这会停止当前的计算并跳转到该异常的一个处理器. "
      "第二个构造写作" (Code "try " (Cs "1") " catch (" (I "ex") ") " (Cs "2"))
      ", 它拦截在命令" $s_1 "执行期间抛出的异常" (Code (I "ex")) "并执行命令" $s_2 ".")
   (P "下面是Java中用异常进行错误报告和错误处理的一个例子:"
      (CodeB "static double[] quadratic(double a, double b, double c) throws NoSolution
{
   double d = b * b - 4 * a * c;
   if (d &lt; 0) throw new NoSolution();
   ...
}
static void solve(double a, double b, double c)
{
    try {
      double[] sols = quadratic(a, b, c);
      System.out.println(\"Solutions: \" + sols[0] + \", \" + sols[1]);
    } catch (NoSolution e) {
      System.out.println(\"No real solutions\");
    } finally {
      System.out.println(\"I'm done!\");
    }
}")
      "{译注: 原文代码中的字符串拼接写作" (Code "++") ", Java中应为" (Code "+") ", 应为笔误.}")
   (P "当一个异常由" :throw "语句抛出时, 会动态地在调用栈中搜索一个带有能处理该异常的"
      :try "语句的调用者函数. 一些" :try "语句可能被跳过 (如果它们不能处理该异常), 但它们的"
      (Code "finally") "子句总是会被执行.")
   (P "异常与非局部" :goto "的主要区别在于, 异常的处理器, " (Em "即") :throw
      "语句的目标, 完全是动态确定的, 而" :goto "语句的目标由" :goto
      "语句本身确定. 这使得异常更加灵活, 更容易使用, 但也导致控制流更难预测, 并且有更大的风险忘记处理某个异常. "
      (Ref "sec:exn-checked") "将更详细地讨论这些问题以及可能的解决办法.")
   (H3. "深入阅读" #:id "sec32")
   (P "Scott和Aldrich (2025) 的第9章很好地概述了子例程, 参数传递模式, 结构化异常及其基于栈的实现. "
      "Pratt和Zelkowitz (2000) 的第9.3节也讨论了参数传递的各种语义及其实现. "
      "Aho等人 (2006) 的第7章给出了运行时环境的实现技术以及它们所支持的不同类型的函数的更多细节.")
   (P "使用闭包来实现具有词法绑定的第一级函数源于Landin (1964), 并由Scheme语言 (Sussman和Steele, 1975) 推广开来. "
      "Appel (1998) 的第15章描述了使用闭包的函数式语言的编译. "
      "这可以与同一本书第14章中所描述的面向对象语言的编译作比较.")
   (H2. "控制反转: 迭代器, 生成器, 协程" #:id "ch:inverting")
   (H3. "迭代器" #:id "sec:iterators")
   (P "程序常常需要遍历一个数据结构, 并对结构中的每个元素执行某个动作. "
      "例如, 下面是打印一个整数链表的元素的C代码:"
      (CodeB "for (list l = lst; l != NULL; l = l->tail)
    printf(\"%d\\n\", l->head);"))
   (P "这段代码混合了两个关注点: 遍历链表, 以及对每个元素执行" (Q "打印") "动作. "
      (Em "迭代器") "是更好地分离这两个关注点的一种方式. "
      "它们对数据结构的遍历进行抽象, 使其更容易与不同的动作一起复用.")
   (P "迭代器有两种形式: 函数式语言偏爱的" (Em "内部迭代器")
      ", 以及命令式语言和面向对象语言偏爱的" (Em "外部迭代器") ".")
   (P (B "内部迭代器")
      "是高阶函数, 它们以要迭代的数据结构和要应用于数据结构元素的函数作为实参. "
      "最简单的链表迭代器在OCaml中称为" :List.iter
      ", 它把一个函数应用于每个链表元素, 并丢弃函数的结果. 我们可以用它来打印一个整数链表:"
      (CodeB "List.iter (fun n -> printf \"%d\\n\" n) lst"))
   (P "链表上还有许多其他有用的迭代器, 例如" (Code "List.map")
      ", 它把一个函数应用于链表的每个元素并返回结果的链表, 以及" (Code "List.fold_left")
      ", 它使用一个双参数函数对链表进行归约. 它们的OCaml类型和定义如下:"
      (CodeB "let rec iter : ('a -> unit) -> 'a list -> unit =
  fun f l ->
    match l with [] -> () | h :: t -> f h; iter f t

let rec map : ('a -> 'b) -> 'a list -> 'b list =
  fun f l ->
    match l with [] -> [] | h :: t -> f h :: map f t

let rec fold_left : ('res -> 'a -> 'res) -> 'res -> 'a list -> 'res =
  fun f accu l ->
    match l with [] -> accu | h :: t -> fold_left f (f accu h) t")
      "{译注: 原文" (Code "fold_left") "的递归调用写作" (Code "fold_left f (f accu h) l")
      ", 应为" :t ", 应为笔误.}")
   (P (B "外部迭代器")
      "是" (Q "游标") "对象, 它们以一种抽象的, 与数据结构无关的方式表示数据结构内的位置. "
      "例如在Java中, 迭代器对象有两个方法: " :next
      ", 它返回当前位置的值并把迭代器移到下一个位置; 以及" :hasNext
      ", 它指出是否还有下一个元素, 或者我们已经到达结构的末尾. 迭代器通常在"
      :hasNext "为真时重复执行的循环中使用:"
      (CodeB "for (Iterator&lt;Integer> i = lst.iterator(); i." (Red "hasNext()") "; ) {
    System.out.println(i." (Red "next()") ");
}"))
   (P "{译注: 原文写作" (Code "Iterator&lt;Int>") ", 但Java中没有" (Code "Int") "类型, 这里已改为" (Code "Integer") ".} "
      "这种编程惯用法如此常见, 以至于Java (1.5及以后的版本) 为它提供了专门的支持:"
      (CodeB "for (int n : lst) { System.out.println(n); }"))
   (P "Python提供了许多使用迭代器的构造和库函数: 不仅有" :for
      "循环, 还有推导式以及许多聚合操作, 如" (Code "sum") ", " (Code "min") ", "
      (Code "max") "和" :map ".")
   (P (B "控制反转. ")
      "这两种迭代器之间有一个根本的区别: 内部迭代器是调用用户提供的动作的函数, "
      "而外部迭代器是其方法被用户提供的代码调用的对象. 这种区别被称为" (Em "控制反转")
      ", 常被概括为一句口号: " (Q "别给我们打电话, 我们会打给你!"))
   (P "外部迭代器提供的反转了的控制使得同时遍历多个数据结构变得容易. "
      "以内部迭代的风格做到这一点通常需要编写新的迭代器, 而它们可能很难实现. 例如, 考虑"
      (Q "相同边缘问题") ": 判断两棵二叉搜索树是否包含相同的值的集合, 即使这两棵树的平衡方式不同. "
      "下面是一个使用外部迭代器的简单Java解法:"
      (CodeB "boolean same_fringe(TreeSet&lt;T> s1, TreeSet&lt;T> s2) {
    Iterator&lt;T> i1 = s1.iterator();
    Iterator&lt;T> i2 = s2.iterator();
    while (i1.hasNext() &amp;&amp; i2.hasNext()) {
        if (! i1.next().equals(i2.next())) return false;
    }
    return ! i1.hasNext() &amp;&amp; ! i2.hasNext();
}"))
   (P "使用对两棵树的直接递归来解决相同边缘问题要困难得多. 鼓励读者尝试一下.")
   (P (B "实现外部迭代器")
      "在面向对象语言中很容易: 只需在遍历数据结构时用迭代器对象的实例变量来" (Q "记住我们身在何处") ".")
   (P "例如, 下面是一个数组上的Java迭代器:"
      (CodeB "class ArrayIterator&lt;T> {
    private T[] arr;
    private " (Red "int i") ";
    boolean hasNext() { return " (Red "i &lt; arr.length") "; }
    T next() { T res = " (Red "arr[i]") "; " (Red "i++;") " return res; }
    ArrayIterator(T [] arr) { this.arr = arr; " (Red "this.i = 0") "; }
}"))
   (P "我们标出了代码中那些在使用普通" :for "循环直接遍历数组时也会出现的部分:"
      (CodeB "for (" (Red "int i = 0") "; " (Red "i &lt; arr.length") "; " (Red "i++") ") {
    process(" (Red "arr[i]") ");
}"))
   (P "在Scheme和OCaml这样的函数式-命令式语言中, 迭代器也很容易实现. "
      "例如, 下面是一个用OCaml写的数组上的迭代器:"
      (CodeB "let array_iterator (arr: 'a array) : unit -> 'a option =
    let " (Red "i = ref 0") " in
    fun () ->
        if !i >= Array.length arr
        then None
        else (let res = arr.(!i) in " (Red "incr i") "; Some res)"))
   (P (Code "array_iterator arr")
      "的结果是一个函数, 它在每次调用时返回数组的下一个元素 (如果有的话). "
      "迭代中的位置保存在内部的可变状态中 (即引用" :i ", 它在该函数中是自由的).")
   (P "我们还可以定义一个Python风格的" :next
      "函数, 它适用于任何迭代器, 并抛出一个异常来表示迭代结束:"
      (CodeB "exception StopIteration
let next (iter: unit -> 'a option) : 'a =
  match iter() with Some x -> x | None -> raise StopIteration"))
   (P "在纯函数式语言中, " :next
      "操作不能更新作为实参传入的游标; 相反, 它应当在返回当前元素的同时返回一个指向下一个元素的游标. "
      "这就导致把迭代器呈现为枚举, " (Em "即") "按需求值的元素列表. 例如, 在OCaml中:"
      (CodeB "type 'a iter = unit -> 'a enum
 and 'a enum = Done | More of 'a * 'a iter"))
   (P "如果" :i "是一个迭代器, " (Code "i ()")
      "会触发对枚举头部的求值, 其结果要么是" :Done " (如果我们到达了迭代的末尾), 要么是"
      (Code "More(x, j)") " (如果迭代中的下一个元素是" :x ", 而迭代的其余部分是"
      :j "). 我们可以用这种风格编写数组和树上的迭代器:"
      (CodeB "let array_iterator (arr: 'a array) : 'a iter =
  let rec iter i () =
    if i >= Array.length arr then Done else More(arr.(i), iter (i+1))
  in iter 0

type 'a tree = Leaf | Node of 'a tree * 'a * 'a tree

let tree_iterator (t: 'a tree) : 'a iter =
  let rec iter t k () =
    match t with
    | Leaf -> k
    | Node(l, x, r) -> iter l (More(x, iter r k)) ()
  in iter t Done"))
   (P "用纯的迭代器编程类似于用列表编程. 例如, 下面又是" (Q "相同边缘")
      "问题, 这次表达为比较两个按需求值的列表:"
      (CodeB "let rec same_iter (i1: 'a iter) (i2: 'a iter) : bool =
  match i1(), i2() with
  | Done, Done -> true
  | More(h1, t1), More(h2, t2) -> h1 = h2 &amp;&amp; same_iter t1 t2
  | _, _ -> false

let same_fringe (t1: 'a tree) (t2: 'a tree): bool =
    same_iter (tree_iterator t1) (tree_iterator t2)"))
   (P (Ref "sec:cps-iterators") "展示了一种系统的方法, 利用函数式程序的所谓CPS变换, 从内部迭代器推导出纯的外部迭代器. "
      "控制算子也可以用于这一目的, 如" (Ref "sec:control-delimited-examples") "和" (Ref "sec:handlers-control-inversion") "所示.")
   (H3. "生成器" #:id "sec:generators")
   (P "生成器是以" (Q "直接风格") "编写的迭代器, 与上面" (Ref "sec:iterators")
      "所描述的显式风格相对; 在显式风格中, 实例变量或其他可变状态显式地把迭代状态从一次调用带到下一次调用. "
      "在直接风格中, 生成器被写成一个普通的函数, 它一个接一个地" (Em "产出") "多个结果.")
   (P "例如, 下面是一个迭代数组的Python生成器:"
      (CodeB "def elements(a):
    for i in range(len(a)):
        " (Red "yield a[i]")))
   (P :yield "语句产生迭代中的下一个值, 并把控制交还给迭代器的使用者. 然而, 与普通函数中的"
      :return "语句不同, " :yield "还会保存" :elements
      "的执行状态 (即局部变量" :a "和" :i ", 以及紧跟在" :yield
      "之后的程序点). 当请求迭代的另一个值时, " :elements "的执行从它停下的地方, 即紧跟在"
      :yield "语句之后, 继续. 当" :elements "函数在" :for
      "循环结束之后返回时, 迭代结束.")
   (P "以典型的Python风格, 生成器可以在" :for "循环中使用:"
      (CodeB "for i in elements([1,2,3]): print(i)"))
   (P "它也可以更显式地使用, 用" :next "语句来取得迭代中的下一个值:"
      (CodeB "g = elements([1,2])     # returns a generator
print(next(g))          # prints \"1\"
print(next(g))          # prints \"2\"
print(next(g))          # raises the StopIteration exception"))
   (P "这种带有一次产生一个值的" :yield
      "关键字的生成器风格, 是1975年随CLU语言引入的. CLU生成器只能在" :for
      "循环中使用, 不是第一级值, 但享有一种高效的, 基于栈的实现 (Atkinson等人, 1978). "
      "字符串处理语言Icon大量使用生成器, 它们被呈现为具有多个值的表达式, 并且可以作为第一级值使用 (Griswold, 1988). "
      "Python语言普及了" :yield
      "风格的生成器, 尽管它们是在Python的设计过程中很晚才加入的 (Schemenauer等人, 2001).")
   (P (B "按需生成一个无穷序列")
      "是生成器的一种典型用法. 例如, 下面是一个产生素数序列的Python生成器:"
      (CodeB "def primes():
    \"\"\"Generator for prime numbers\"\"\"
    p = [2]; " (Red "yield 2") "
    m = 3
    while True:
        i = 0
        while i &lt; len(p) and p[i] * p[i] &lt;= m:
            if m % p[i] == 0: break
            i += 1
        else:
            p.append(m); " (Red "yield m") "
        m += 2"))
   (P "这个算法测试相继的奇数3, 5, 7, " $..h
      "是否为素数, 用局部数组" :p "保存已经找到的素数. "
      "{译注: 原文称之为筛法 (sieve), 但它其实是用已经找到的素数做试除, 并不是筛法.} 注意这个无限循环 ("
      (Code "while True") "): 迭代自身永远不会结束; 是生成器的使用者最终停止调用"
      :next ". 例如, 下面用" (Code "primes") "生成器来对一个数进行素因数分解:"
      (CodeB "def factor(n):
    \"\"\"Print the prime number factorization of n\"\"\"
    pr = primes()
    while n > 1:
        p = next(pr)
        while n % p == 0: print(p); n = n // p"))
   (P (B "编译生成器. ")
      "生成器通常被实现为迭代器对象. 生成器的每个局部变量都成为对象的一个实例变量, 使其在对"
      :next "方法的多次调用之间持续存在. " :yield "语句变成从next方法的"
      :return "语句. 然而, 我们需要记住在生成器代码中" (Q "我们身在何处")
      ", 以便下一次对" :next "的调用从上一次调用停下的地方继续. "
      "为此, 我们需要一个额外的实例变量, 在下面的例子中称为" :pc
      ", 如果目标语言支持Fortran I风格的计算跳转, 它包含一个标签的地址, 否则包含程序点的某种其他标识符.")
   (P "例如, 考虑下面这个带有两条" :yield "语句的Python生成器:"
      (CodeB "def generator():
    n = 0
    while True:
        yield n; yield (-n); n += 1"))
   (P "下面是它作为迭代器对象在带GNU扩展 (第一级标签和计算" :goto ") 的C++中的实现:"
      (CodeB "class Generator {
  int n;
  void * pc = NULL;
public:
  int next(void) {
    if (pc) goto *pc;
    n = 0;
    while (1) {
      pc = &amp;&amp;next1; return n; next1:
      pc = &amp;&amp;next2; return (-n); next2:
      n += 1;
    }
  }
};"))
   (P "每条" :yield "语句都变成一条" :return "语句, 后面跟着一个唯一的标签, "
      (Em "例如") (Code "next1") ". 变量" :pc "在返回之前被设为这个标签的地址, 如"
      (Code "pc = &amp;&amp;next1") ". 在下一次调用时, 位于" :next "方法开头的分派器"
      (Code "if (pc) goto *pc") "会分支到先前执行的" :return "之后的标签. 当"
      :next "第一次被调用时, " :pc
      "为空, 生成器的代码被正常进入, 并从头开始执行, 直到它到达一条" :yield "语句.")
   (P "这一实现也可以用不带第一级标签的普通C++写出, 用唯一的整数作为标签, 用一条" :switch
      "语句作为分派器:"
      (CodeB "class Generator {
  int n;
  enum { START, NEXT1, NEXT2 } pc = START;
public:
  int next(void) {
    switch (pc) {
    case START:
      n = 0;
      while (1) {
        pc = NEXT1; return n; case NEXT1:
        pc = NEXT2; return (-n); case NEXT2:
        n += 1;
      }
    }
  }
};"))
   (P "这段代码利用了C和C++中" :switch "语句的一个奇特特性: " :case "和"
      (Code "default") "声明被当作" :goto "标签处理, 并且可以在其他控制结构内部声明, 如本例中的"
      (Code "while (1)") "循环. 这种编程惯用法被称为" (Q "Duff技巧") ".")
   (P (B "有栈生成器与无栈生成器. ")
      "如果" :yield "语句只出现在生成器的体中, 我们就说这个生成器是" (Em "无栈的")
      "; 如果" :yield "语句也可以出现在从生成器体中调用的函数里, 我们就说它是"
      (Em "有栈的") ". 到目前为止见过的所有生成器例子都是无栈的. "
      "作为有栈生成器的一个例子, 考虑遍历一棵二叉树以枚举其结点上的值. 用伪代码表示:"
      (CodeB "tree_elements(t) = traverse(t)
     where rec traverse(t) =
         if t is a node then
             traverse(t.left)
             yield t.value
             traverse(t.right)
         endif"))
   (P "语句" (Code "yield t.value") "在对" (Code "traverse") "的" $n "层递归调用内部执行, 其中"
      $n "是相应结点的深度.")
   (P "上面描述的生成器实现仅限于无栈生成器. 为了支持有栈生成器, 我们需要设法在返回一个值之前, "
      "把从生成器到" :yield "的那段调用栈存放到持久存储中, 然后在调用" :next
      "函数时恢复那段调用栈. " (Q "有栈")
      "这一术语就来自这种在生成器的多次运行之间持久保存部分调用栈的需要. "
      "实现有栈生成器要么需要目标语言中的特定支持, 如控制算子 (" (Ref "ch:control-operators") "和" (Ref "sec:handlers-control-inversion") "), "
      "要么需要更复杂的程序变换, 如翻译到CPS (" (Ref "sec:CPS-transformation") ").")
   (P "Python生成器总是无栈的: 在句法上, 任何包含" :yield
      "语句的函数本身就是一个生成器, 与可能调用了该函数的任何生成器无关. "
      "例如, 考虑上面二叉树遍历的朴素Python转写:"
      (CodeB "def tree_elements(t):
    if t:
        tree_elements(t.left)
        yield t.value
        tree_elements(t.right)"))
   (P "这并不会遍历这棵树: 递归调用" (Code "tree_elements(t.left)") "和"
      (Code "tree_elements(t.right)") "返回两个未被使用的新生成器; 因此, 不会产出来自"
      (Code "t.left") "或" (Code "t.right") "的任何值, 只会产出顶部结点" :t "处的值.")
   (P "通过在对" (Code "tree_elements") "的递归调用上使用Python构造" (Code "yield from")
      ", 可以让这个例子正常工作:"
      (CodeB "def tree_elements(t):
    if t:
        yield from tree_elements(t.left)
        yield t.value
        yield from tree_elements(t.right)"))
   (P (Code "yield from " (I "g")) "的行为类似于" (Code "for v in " (I "g") ": yield v")
      ". 生成器" (Code (I "g"))
      "产生的值被转发并插入到当前生成器所产生的值的序列中. 因此, 树中深度为" $n
      "的结点的值会被转发" $n "次. 这可能不如有栈迭代器的真正实现高效, 但仍然与上面描述的作为迭代器对象的简单无栈实现相容.")
   (H3. "协程与协作式线程" #:id "sec36")
   (P (Q "协程") "一词由Conway (1963) 引入, 用来描述" (Q "充当主程序的子例程")
      ", 后来Dahl等人 (1972) 用它来指" (Q "一种组合两段程序的方法 [" $..h "] 它们在某种意义上在同一层次上运作")
      ", 与之相对的是Algol过程, 后者强加了一种" (Q "主从关系的形式")
      ". 如今, " (Q "协程化") "指的是超出函数调用与返回的, 多个代码片段交错执行的所有形式. "
      "更具体地说, 我们可以区分:"
      (Ul (Li "非对称协程, 也称为半协程. 它们提供两种控制转移操作, 一种用于调用另一个协程, 另一种 ("
              :yield ") 用于挂起当前协程并把控制交还给调用它的协程. "
              "迭代器和生成器都属于此类. 事实上, 非对称协程可以被看作有栈生成器的另一个名字.")
          (Li "对称协程, 也称为完全协程. 所有协程都处于" (Q "同一层次")
              ". 当一个协程挂起其执行时, 它会显式地指明控制必须传递给哪个其他协程. "
              "这种协程可以在Simula和Modula-2中找到.")
          (Li "协作式线程. 它们与对称协程的相似之处在于所有线程都处于" (Q "同一层次")
              ", 并且通过执行一条" :yield "语句来选择何时挂起执行. 然而, "
              :yield "并不指定哪个其他线程将恢复执行. 相反, " :yield
              "把控制交还给一个调度器, 由调度器从所有就绪的线程中选择重新启动哪一个.")))
   (P (B "对称协程与线程. ")
      "下面是一个对称协程的例子, 用类Python的句法写成. 这是一个生产者-消费者方案, "
      "其中一个协程生产物品并把它们加入一个队列, 另一个协程消费这些物品."
      (CodeB "q = Queue(maxsize = 100)

" (Red "coroutine") " produce():
    while True:
        while not q.full(): item = build(); q.put(item)
        " (Red "yield to consume") "

" (Red "coroutine") " consume():
    while True:
        while not q.empty(): item = q.get(); use(item)
        " (Red "yield to produce") "

produce()"))
   (P "把它与用协作式线程编写的同一个生产者-消费者方案相比较:"
      (CodeB (Red "thread") " produce():
    while True:
        if not q.full(): item = build(); q.put(item)
        " (Red "yield") "

" (Red "thread") " consume():
    while True:
        if not q.empty(): item = q.get(); use(item)
        " (Red "yield") "

spawn(produce); spawn(consume)"))
   (P "基于协程的代码完全规定了生产者与消费者之间计算的交错: 首先生产者用物品填满队列; "
      "然后它才把控制转移给消费者, 消费者清空队列, 然后重新启动生产者. 与之相对, "
      "基于线程的代码把计算交错的一部分留给了调度器: 在其中一个" :while "循环的每次迭代中, "
      :yield "语句可以把控制传给另一个线程, 也可以在当前线程内继续. "
      "轮转调度策略保证程序会取得进展, 但其他不那么公平的策略可能导致" (Q "活锁")
      ", 即某个线程永远无法取得进展. (这段代码也可以改写为使用条件变量, 从而无论调度策略如何都能防止活锁.)")
   (P (B "协程的表达能力. ")
      "乍一看, 似乎非对称协程, 对称协程和协作式线程实现的是不同类型的控制转移, 而且没有哪一种能涵盖另外两种. "
      "de Moura和Ierusalimschy (2009) 的分析表明并非如此. 他们为协程识别出三个设计维度: 非对称"
      (Em "与") "对称 (取决于" :yield "的含义); 有栈" (Em "与") "无栈 (取决于"
      :yield "可以出现在哪里); 以及第一级值" (Em "与") "受限的用法 (例如只能在"
      :for "循环中使用). 然后, 他们证明了非对称的, 有栈的, 第一级的协程具有"
      (Em "单发定界延续") "的表达能力, 因此可以编码对称协程, 协作式线程以及许多其他高级控制结构. "
      "定界延续和单发 (线性) 限制将在" (Ref "sec:control-delimited") "和" (Ref "sec:effects-delimited-continuations") "中描述. 现在, 我们只描述其中两种编码.")
   (P "为了用非对称协程编码对称协程, 我们把每条" (Code "yield to " (I "C")) "语句 (其中" $C
      "是一个协程标识符) 替换为产出值" $C "的一条" :yield ". 这条" :yield
      "把控制交还给一个" (Em "蹦床") ": 一个平凡的调度器, 它立即把控制交给由" :yield
      "产生的值" $C ". 例如, 上面展示的用对称协程实现的生产者-消费者变成:"
      (CodeB "def produce_gen():
    global consume
    while True:
        while not q.full(): item = build(); q.put(item)
        " (Red "yield consume") "

def consume_gen():
    global produce
    while True:
        while not q.empty(): item = q.get(); use(item)
        " (Red "yield produce") "

produce = produce_gen()
consume = consume_gen()

c = produce
while True: c = next(c)"))
   (P "变量" :c "保存接下来要执行的协程的值. 它被初始化为第一个要运行的协程, 在我们的例子中是"
      :produce ". 然后, 蹦床通过调用" (Code "next(c)") "反复把控制传给协程" :c
      ", 并用" (Code "next(c)") "返回的值, 即下一个要执行的协程, 更新" :c ".")
   (P "为了用非对称协程编码协作式线程, 我们编写一个调度器, 它维护一个协程的集合, 每个线程一个协程, "
      "并反复地从这个集合中选出一个协程" :c ", 用" (Code "next(c)")
      "重新启动它, 然后把它放回集合中. 例如, 下面是一个轮转调度器:"
      (CodeB "q = Queue()
q.put(produce); q.put(consume)     # spawning two threads
while not q.empty():
    c = q.get()
    try:
        next(c)
        q.put(c)
    except StopIteration:
        pass"))
   (P "我们的调度器处理了线程正常返回而不是通过" :yield
      "语句返回的情形: 在这种情形下, 它认为该线程已经终止, 不再把它放回队列.")
   (H3. "深入阅读" #:id "sec37")
   (P "Scott和Aldrich (2025) 很好地介绍了迭代器 (第6.5节) 和协程 (第9.5节). "
      "Dahl等人 (1972) 的第3章描述了Simula的" (Q "层次化程序结构")
      ", Simula是同时引入了协程和面向对象的类的语言. "
      "Johnson和Foote (1988) 是最早指出控制反转在设计良好的面向对象框架中的作用的论文之一. "
      "de Moura和Ierusalimschy (2009) 在一个基于定界延续的统一框架中描述了各种类型的协程.")
   (H2. "函数式语言" #:id "ch:fun")
   (H3. "声明式语言: 摆脱控制?" #:id "sec40")
   (P "到目前为止, 我们一直理所当然地认为, 源代码必须显式地描述程序中计算的先后顺序, "
      "而编程语言必须提供控制结构来表达这种顺序. 然而, 这一假设受到了" (Em "声明式语言")
      "的质疑: 它们在源代码中让计算的先后顺序基本上保持隐式, 并依靠编译器来确定正确的计算顺序. "
      "换言之, 声明式语言强调的是" (Em "什么") " (要计算什么?), 而不是" (Em "如何")
      " (如何把计算分解为基本步骤? 以什么顺序执行这些步骤?).")
   (P "声明式方法的一个例子是SQL这样的数据库查询语言: 查询描述的是要从数据库中取出哪些记录; "
      "如何搜索数据库则留给数据库管理系统来决定. 其他声明式编程范式包括逻辑编程 (Prolog, Datalog), "
      "纯函数式编程 (Haskell, Agda), 以及数据流编程 (Simulink, Lustre). "
      "Verilog和VHDL这样的硬件描述语言在本质上也是声明式的.")
   (P "声明式语言于20世纪70年代被引入, 其目标是简化编程, 用Backus (1978) 的话说, 是"
      (Q "把它从von Neumann风格中解放出来")
      ". 在20世纪80年代, 关注点转向了并行计算: 人们希望声明式语言比标准的命令式语言更容易并行执行, "
      "这恰恰是因为前者在调度计算方面给了编译器更大的灵活性. 自20世纪90年代以来, "
      "声明式语言因其安全性以及与形式化验证的接近而受到认可.")
   (P "声明式语言能否不需要控制结构? 它们是否把程序员从在程序中表达控制的负担中" (Q "解放")
      "出来了? 本章试图在纯函数式编程的背景下回答这些问题, 为此考察三种表达能力逐渐增强的小语言: "
      "XL, 一种电子表格语言; APP, 一种函数与值相区分的应用式语言; 以及FUN, 一种函数作为值的函数式语言.")
   (H3. "XL: 表达式与电子表格" #:id "sec:fun-spreadsheet")
   (P (B "带共享的表达式. ")
      "考虑下面这个算术表达式与方程的语言, 昵称为" (Q "XL") ":"
      (CTable
       (Row "表达式:" $e $::= (alt $0 (Mn "1.2") (Mn "3.1415") $..h) "常量")
       (Row "" "" $\| (alt $x $y $z $..h) "变量")
       (Row "" "" $\| (appl $op $e_1 $..h $e_n) "原始运算")
       (Row "程序:" $p $::= (Prog (&= $x_1 $e_1) $..h (&= $x_n $e_n)) "方程的集合")))
   (P "像" (&+ $x $1) "和" (&c* $y $z) "这样的算术表达式是用+, " $- ", "
      $c* ", /等原始运算从常量和变量构建起来的. 程序是变量与表达式之间的方程的集合.")
   (P "使用通过方程绑定到表达式的变量, 刻画了一种计算共享的概念. 例如, 两个程序"
      (MB (Tab "right left"
               (list $p_1 (: $= (Prog (&= $x (&c* $2 $3)) (&= $y (&+ $x $x)))))
               (list $p_2 (: $= (Prog (&= $x (&c* $2 $3))
                                      (&= $y (&+ (@c* $2 $3) (@c* $2 $3))))))))
      "计算出相同的结果 (在稍后会精确化的意义上), 但" $p_1 "可以只求值" (&c* $2 $3)
      "一次, 并在" (&+ $x $x) "的求值中共享结果6, 而" $p_2 "要对" (&c* $2 $3) "求值三次.")
   (P (B "电子表格")
      ", 例如图" (Href "#fig:fun-1" "5.1") "所示的那个, 可以被看作方程集合的可视化展示:"
      (MB (Tab "left left left"
               (list (&= $B2 (Mn "235")) $..h (&= $B5 (Mn "232")))
               (list (&= $C2 (Mn "128")) $..h (&= $C5 (Mn "132")))
               (list (&= (Tt "D2") (&- $B2 $C2)) $..h
                     (&= (Tt "D5") (&- $B5 $C5)))
               (list (&= (Tt "B6") (appl (Tt "SUM") $B2 $..h $B5))
                     (&= (Tt "C6") (appl (Tt "SUM") $C2 $..h $C5))
                     (&= (Tt "B7") (appl (Tt "AVERAGE") (Tt "D2") $..h (Tt "D5")))))))
   (P "变量就是电子表格的单元格" (Code "B2") ", " (Code "C6") "等. 包含手动输入的值的单元格表示平凡方程"
      (&= (It "variable") (It "constant")) ". 包含公式的单元格产生非平凡方程"
      (&= (It "variable") (It "formula")) ".")
   (Div #:attr* '((id "fig:fun-1"))
        spreadsheet.svg
        (Center "图5.1: 一个简单的电子表格."))
   (P (B "无环条件. ")
      "我们希望XL程序易于求值. 这意味着要避免难以求解的方程, 例如"
      (&= $x (&+ (&- (^ $x $3) (&i* $2 (^ $x $2))) $2)) ". 我们走得更远, 排除所有这样的方程"
      (&= $x $e) ": 其中" $e "直接地或通过其他方程间接地依赖于" $x ", 如下面的例子所示:"
      (MB (Tab "left left"
               (list (Mtext "✘") (cur0 (&= $x (&+ $x $1))))
               (list (Mtext "✘") (Prog (&= $x (&+ $y $1)) (&= $y (&- $x $1))))))
      "换言之, 方程中不能含有依赖环. 这一无环条件成立, 当且仅当程序不仅可以写成方程的集合, 还可以写成方程的"
      (Em "有序列表")
      (MB (&\; (&= $x_1 $e_1) $..h (&= $x_n $e_n)))
      "其中能出现在" $e_i "中的变量只有满足" (&< $j $i) "的变量" $x_j ".")
   (Div #:attr* '((id "fig:fun-2"))
        spreadsheet-circuit.svg
        (Center "图5.2: 作为组合电路的电子表格."))
   (Div #:attr* '((id "fig:fun-3"))
        spreadsheet-dataflow.svg
        (Center "图5.3: 作为数据流图的电子表格. (" Σ "代表" (Code "SUM") "运算符, " $A
                "代表" (Code "AVERAGE") "运算符.)"))
   (P (B "电路与数据流图. ")
      "图" (Href "#fig:fun-2" "5.2") "和图" (Href "#fig:fun-3" "5.3") "展示了图"
      (Href "#fig:fun-1" "5.1") "中的电子表格的两种替代呈现. 第一种是电路, 其中变量 (单元格) 用导线表示, "
      "运算符用门表示. 无环条件对应于电路中没有回路. 换言之, 这必须是一个组合电路.")
   (P "另一种替代呈现是数据流图: 一个有向无环图 (DAG), 以常量和运算符为结点, "
      "边表示数据的流动 (从一个结点流向需要其值的运算符). 无环条件对应于图中没有环. "
      "{译注: 原图的箭头从运算符指向操作数, 与这里的说法相反. 图5.3已按正文改为从操作数指向运算符.}")
   (P (B "程序求值. ")
      "对一个XL程序" (Prog (&= $x_1 $e_1) $..h (&= $x_n $e_n)) "求值, 就是确定每个变量" $x_i
      "的数值" $v_i ". 这些值就是在相应电子表格的单元格中显示的值.")
   (P "不必限定某个特定的求值算法, 我们可以把所有可能的求值描述为对程序的相继的" (Em "归约")
      ". 每次归约把程序重写为另一个更简单的程序. 当程序被重写为平凡方程的集合"
      (Prog (&= $x_1 $v_1) $..h (&= $x_n $v_n)) "时, 求值过程就完成了, 从中变量" $x_i "的值"
      $v_i "一目了然. 下面是可以使用的两条" (Em "归约规则") ":"
      (MB (Tab "right left left right"
               (list $x (: $-> $e) (Txt "若" (&= $x $e) "是一个方程") (Lbl "unfold"))
               (list (appl $op $v_1 $..h $v_n) (: $-> $v)
                     (Txt "若" (&= $v (appl $op* $v_1 $..h $v_n))) (Lbl "prim")))))
   (P "这些规则可以应用于方程右侧的任何地方. 规则 (unfold) 类似于Algol的" (Q "复制规则") " ("
      (Ref "sec:nonlocal-procedures") "): 它说明变量" $x "总是可以被替换为通过一个方程与" $x
      "相关联的表达式" $e ".")
   (P "规则 (prim) 描述了应用于值" $v_1 ", " $..h ", " $v_n "的运算符" $op
      "的求值, 它被替换为其结果值" $v ". 我们把运算符" $op "的解释记作" $op*
      ". 例如, 如果我们把" (^ $+ $star) "取为32位浮点数的浮点加法, 那么我们有"
      (&-> (&+ (Mn "123000") (Mn "0.005")) (Mn "123000.008")) ".")
   (P "下面是一个归约序列的例子:"
      (MB (Tab "right left left"
               (list (Prog (&= $x $1) (&= $y (&c* (@+ $x $x) $3)))
                     (: $-> (Prog (&= $x $1) (&= $y (&c* (@+ $1 $x) $3))))
                     (Txt "(由针对" $x "的 (unfold))"))
               (list $ (: $-> (Prog (&= $x $1) (&= $y (&c* (@+ $1 $1) $3))))
                     (Txt "(由针对" $x "的 (unfold))"))
               (list $ (: $-> (Prog (&= $x $1) (&= $y (&c* $2 $3))))
                     (Txt "(由针对+的 (prim))"))
               (list $ (: $-> (Prog (&= $x $1) (&= $y $6)))
                     (Txt "(由针对" $c* "的 (prim))")))))
   (P "在给定的程序中, 归约规则常常可以应用于不同的子表达式, 从而为这个程序产生多个归约序列:"
      (MB (Tab "center center center"
               (list $ (Prog (&= $x (&+ $1 $1)) (&= $y (&+ $x $2))) $)
               (list $swarr $ $searr)
               (list (Prog (&= $x $2) (&= $y (&+ $x $2))) $
                     (Prog (&= $x (&+ $1 $1)) (&= $y (&+ (@+ $1 $1) $2))))
               (list $darr $ $darr)
               (list $..c $ $..c)
               (list $darr $ $darr)
               (list (Prog (&= $x $2) (&= $y $4)) $ (Prog (&= $x $2) (&= $y $4))))))
   (P "然而, 所有的归约序列都终止于同一个完全求值的程序. 这是规则 (prim) 和 (unfold) 的如下"
      (Em "合流性质") "的一个推论:")
   ((Theorem #:id "fun:confluence")
    (B "[合流性] ")
    "如果" (&-> $p $p_1) "且" (&-> $p $p_2) ", 那么存在一个程序" $p^ "使得"
    (&->* $p_1 $p^) "且" (&->* $p_2 $p^) ".")
   (P (B "求值策略. ")
      "虽然所有归约序列都产生相同的结果, 但有些序列比其他序列代价更高" -- "有时是指数级地更高. 考虑下面的程序:"
      (MB (Prog (&= $x_0 $1) (&= $x_1 (&+ $x_0 $x_0)) $..h
                (&= $x_n (&+ (_ $x (&- $n $1)) (_ $x (&- $n $1)))))))
   (P "使用" (Q "按名调用") "求值策略, 我们在进行任何算术求值之前把每个" $x_i
      "替换为它的定义. 这会产生一个中间状态"
      (MB (Prog (&= $x_0 $1) (&= $x_1 (&+ $1 $1)) (&= $x_2 (&+ (@+ $1 $1) (@+ $1 $1)))
                (&= $x_3 (&+ (@+ (@+ $1 $1) (@+ $1 $1))
                             (@+ (@+ $1 $1) (@+ $1 $1))))
                $..h))
      "其大小为" (app $O:script (^ $2 $n)) ", 之后在求值完成之前还需要通过规则 (prim) 进行"
      (app $O:script (^ $2 $n)) "次归约.")
   (P "使用" (Q "按值调用") "求值策略, 我们在把" $x_i "替换为" $v_i "之前, 先把定义" $x_i
      "的表达式归约为一个值" $v_i ". 这会产生如下的中间状态:"
      (MB (Tab "left"
               (list (Prog (&= $x_0 $1) (&= $x_1 $2) (&= $x_2 (&+ $x_1 $x_1)) $..h
                           (&= $x_n (&+ (_ $x (&- $n $1)) (_ $x (&- $n $1))))))
               (list (Prog (&= $x_0 $1) (&= $x_1 $2) (&= $x_2 $4) (&= $x_3 (&+ $x_2 $x_2)) $..h
                           (&= $x_n (&+ (_ $x (&- $n $1)) (_ $x (&- $n $1))))))
               (list $..v)
               (list (Prog (&= $x_0 $1) (&= $x_1 $2) (&= $x_2 $4) $..h (&= $x_n (^ $2 $n))))))
      "我们只需要" (&i* $2 $n) "次归约就能对程序求值.")
   (P "对于本节中的XL语言, " (Q "按值调用") "策略是最优的. 这一策略由规则 (unfold) 的如下限制刻画:"
      (MB (Tab "right left left right"
               (list $x (: $-> $v) (Txt "若" (&= $x $v) "是一个方程且" $v "是一个值")
                     (Lbl "unfold-val")))))
   (P "如果程序被表示为一个尊重依赖关系的有序列表, 那么这一策略可以由下面的求值函数实现, "
      "它返回最终的, 完全求值的程序:"
      (MB (Tab "right left"
               (list (app $eval $epsilon) (: $= $epsilon))
               (list (app $eval (&\; (&= $x $e) $p))
                     (: $= (@\; (&= $x $v) (app $eval (Subst $p $x $v)))
                        (Txt "&nbsp;其中&nbsp;") (&= $v (app $eval $e)))))))
   (P "我们把封闭表达式" $e " (不包含任何变量的表达式) 的值记作" (app $eval $e)
      ", 它通过反复应用规则 (prim) 在线性时间内得到.")
   (H3. "APP: 表达式与用户定义的函数" #:id "sec:fun-APP")
   (P (B "添加函数定义. ")
      "现在我们扩展" (Ref "sec:fun-spreadsheet") "中的XL语言, 使其能够定义带有一个或多个参数"
      $x_1 ", " $..h ", " $x_n "的函数" $F ", 并在表达式中调用这些函数."
      (CTable
       (Row "表达式:" $e $::= (alt $true $false $0 (Mn "1.2") $..h) "常量")
       (Row "" "" $\| (alt $x $y $z $..h) "变量")
       (Row "" "" $\| (If $e_1 $e_2 $e_3) "条件表达式")
       (Row "" "" $\| (appl $op $e_1 $..h $e_n) "原始运算")
       (Row "" "" $\| (appl $F $e_1 $..h $e_n) "函数应用")
       (Row "定义:" $def* $::= (&= $x $e) "变量定义")
       (Row "" "" $\| (&= (appl $F $x_1 $..h $x_n) $e) "函数定义")
       (Row "程序:" $p $::= (&\; $def* $..h $def*) "")))
   (P "为了让例子更有趣, 我们还添加了Boolean值和条件表达式" (If $e_1 $e_2 $e_3) ", 它根据"
      $e_1 "的真值返回" $e_2 "的值或" $e_3 "的值.")
   (P "为了便于求值, 我们把程序写成定义的有序列表, 并附加如下约束: 一个定义只能提及函数参数以及由之前的定义所定义的变量, "
      "但可以提及之后定义的函数. 这一准则保证了不存在不经过函数应用的依赖环, 同时仍然允许递归函数.")
   (P "例如, 下面是一个计算Fibonacci数列的函数" $F ", 以及该数列中第20个数的定义" $x ":"
      (MB (Tab "right left"
               (list (app $F $n) (: $= (If (&<= $n $1) $n (&+ (app $F (&- $n $1)) (app $F (&- $n $2))))))
               (list $x (: $= (app $F (Mn "20"))))))
      "下面是Fibonacci数列的另一种定义, 更接近于迭代算法:"
      (MB (Tab "right left"
               (list (appl $G $n $a $b) (: $= (If (&= $n $0) $a (appl $G (&- $n $1) $b (&+ $a $b)))))
               (list (app $F $n) (: $= (appl $G $n $0 $1)))
               (list $x (: $= (app $F (Mn "20")))))))
   (P "注意APP语言支持一般递归. 计算可能不终止 (" (Em "例如") "上面例子中的"
      (appl $G $-1 $0 $1) "). 事实上, APP包含Kleene的部分递归函数, 因而是Turing完全的.")
   (P (B "APP中的控制结构. ")
      "一方面, APP语言在本质上无疑是声明式的. 特别地, 其中没有计算的显式顺序, "
      "只有迫使某些运算符先于其他运算符求值的数据依赖. 例如, 在表达式" (&c* (@+ $1 $2) $3)
      "中, 加法必须在乘法之前执行.")
   (P "另一方面, APP确实支持两种基本的控制结构: 条件语句和循环. 条件语句由表达式" (If $e_1 $e_2 $e_3)
      "支持, 它类似于命令式语言中的" :if $..h :then $..h :else "语句 ("
      (Em "即") "根据Boolean表达式" $e_1 "的值执行" :then "分支或" :else "分支).")
   (P "循环由" (Em "尾递归") "函数支持, " (Em "即") "递归调用作为函数的最后一个动作执行的函数. "
      "例如, 下面的尾递归函数"
      (MB (&= (appl $G $n $a $b) (If (&= $n $0) $a (appl $G (&- $n $1) $b (&+ $a $b)))))
      "类似于下面的命令式循环"
      (CodeB "while (n != 0) {
    n = n - 1; tmp = a + b; a = b; b = tmp;
}
return a;"))
   (P "许多类型的循环都可以表达为尾递归函数, 包括" :for "循环, " :while "循环, "
      :do $..h :while "循环, 以及单层的" :break "和" :continue ".")
   (P "相互递归的函数可以表达更复杂形式的循环, 这些循环在命令式语言中需要" :goto "跳转. 例如,"
      (MB (Tab "right left"
               (list (app $F $n) (: $= (If (&< $n $0) (app $Odd (&- (&- $n) $1)) (app $Even $n))))
               (list (app $Even $n) (: $= (If (&= $n $0) $true (app $Odd (&- $n $1)))))
               (list (app $Odd $n) (: $= (If (&= $n $0) $false (app $Even (&- $n $1)))))))
      "类似于下面的非结构化命令式代码, 其控制流图是不可归约的:"
      (CodeB "       if (n &lt; 0) { n = -n - 1; goto Odd; } else { goto Even; }
Even:  if (n == 0) return true;
       n = n - 1;
 Odd:  if (n == 0) return false;
       n = n - 1;
       goto Even;"))
   (P "更一般地, 正如McCarthy (1960, 第6节) 所观察到的, 任何流程图都可以表达为一组相互递归的函数.")
   (P (B "求值策略. ")
      "为了让条件语句和循环如预期那样工作, 我们必须对" (Em "求值策略") "施加约束, 而不仅仅是"
      (Q "满足数据依赖的任意求值顺序") ". 举一个平凡的例子, " :if $..h :then $..h
      :else "条件表达式不能在选择其中一个值之前同时对" :then "和" :else
      "分支求值; 否则, 像"
      (MB (&= (appl $G $n $a $b) (If (&= $n $0) $a (appl $G (&- $n $1) $b (&+ $a $b)))))
      "这样的循环对于任何" $n "的值都会发散 (不终止), 以" (&- $n $1) ", " (&- $n $2) ", " $..h
      "对" $G "进行无穷多次递归调用的求值.")
   (P "显然, 条件表达式" (If $e_1 $e_2 $e_3) "不能在它的三个实参上是" (Q "严格")
      "的: " $e_1 "应当首先被求值为一个Boolean值" $b ", 然后才开始对" $e_2 " (若" $b "为" $true
      ") 或" $e_3 " (若" $b "为" $false ") 求值. 函数应用该如何求值就不那么明显了: "
      "它们应当在实参上是" (Q "严格") "的吗? 我们将在下一节中回到这个问题, 在那里它将在更丰富的FUN语言的背景下讨论.")
   (H3. "FUN: 作为第一级值的函数" #:id "sec:fun-FUN")
   (Div #:attr* '((id "fig:FUN-syntax"))
        (CTable
         (Row "常量:" $c $::= (alt $true $false $0 (Mn "1.2") $..h) "")
         (Row "表达式:" $e $::= $c "常量")
         (Row "" "" $\| (alt $x $y $z $..h) "变量")
         (Row "" "" $\| (Lam $x $e) "函数抽象")
         (Row "" "" $\| (Ap $e_1 $e_2) "函数应用")
         (Row "" "" $\| (If $e_1 $e_2 $e_3) "条件表达式"))
        (Center "图5.4: 玩具函数式语言FUN的抽象句法."))
   (P (B "表达式中的函数抽象. ")
      "用用户定义的函数扩展" (Ref "sec:fun-spreadsheet") "中的XL语言的另一种方式, 是在表达式" $e
      "的语言中加入函数抽象" (Lam $x $e) "和函数应用" (Ap $e_1 $e_2)
      ". 无需区分函数名和变量名: 变量" $x "可以表示任何值, 包括函数. 与APP中不同, "
      "函数可以嵌套, 并且可以引用外围函数的自由变量.")
   (P "这一扩展称为FUN, 其句法总结在图" (Href "#fig:FUN-syntax" "5.4") "中. 表达式" (Lam $x $e)
      "表示把实参" $x "映射到结果" $e "的函数. 一个接受" $n "个实参" $x_1 ", " $..h ", " $x_n
      "的函数可以定义为" (: $lambda $x_1 $. $lambda $x_2 $..h $lambda $x_n $. $e) ". 把这样一个函数"
      $f "应用于" $n "个实参" $e_1 ", " $..h ", " $e_n ", 写作" $n "次单实参应用"
      (MB (&= (Ap $f $e_1 $e_2 $..c $e_n) (Ap (@ (: $..c (@Ap (@Ap $f $e_1) $e_2) $..c)) $e_n)) ".")
      "{译注: 原文写作" (&- $n $1) "次. 右边的项中共有" $n "个应用结点, 每个结点各接受一个实参, 这里已改为" $n "次.}")
   (P "像" $f "这样的多实参函数被称为" (Em "curry化") "函数, 以纪念逻辑学家H. B. Curry. "
      "如果我们把运算符 (+, " $- ", 等等) 作为常量加入, 我们也可以把像" (&+ $x $y)
      "这样的算术运算看作像" (Ap (@Ap (@ $+) $x) $y) "这样的curry化函数应用.")
   (P "图" (Href "#fig:FUN-syntax" "5.4")
      "中的句法不包括定义, 并且似乎缺少对递归的支持. 正如后面将要解释的, "
      "这些特性可以用FUN语言的核心构造来表达. 尽管如此, 下面的例子仍将使用递归定义.")
   (P (B "高阶函数. ")
      "在FUN语言中, 函数是" (Em "第一级值") ": 它们可以用在任何可以使用数值或Boolean值的地方, 包括作为其他函数的实参.")
   (P "以函数为实参的函数被称为" (Em "高阶函数") ". 它们提供了组合和复用子程序的新方式. 例如, 函数复合"
      (&compose $f $g) "可以定义为一个高阶函数, 函数的幂" (&compose $f $..c $f)
      " (" $n "次) 也是如此:"
      (MB (Tab "right left"
               (list $Compose (: $= (Lam $f (Lam $g (Lam $x (app $f (Ap $g $x)))))))
               (list $Exp (: $= (Lam $f (Lam $n (If (&= $n $0) (Lam $x $x)
                                                           (Ap $Compose $f (@Ap $Exp $f (@- $n $1)))))))))))
   (P "下面是一个通用的循环, 它从" $x "开始迭代函数" (It "step") ", 直到谓词" $stop "变为真:"
      (MB (&= (It "Iter") (Lam $stop (Lam (It "step") (Lam $x (If (Ap $stop $x) $x
                                                                       (Ap (It "Iter") $stop (It "step") (@Ap (It "step") $x)))))))))
   (P "高阶函数可以表达对列表等数据结构的通用遍历. 例如, " $Map "把一个函数应用于列表的每个元素, 而"
      $Fold "使用一个双参数函数来归约一个列表."
      (MB (Tab "right left"
               (list $Map (: $= (Lam $f (Lam $ell (split2 $if (&= $ell $nil) $then $nil $else)))))
               (list $ (Ap $cons (@Ap $f (@Ap $head $ell)) (@Ap $Map $f (@Ap $tail $ell))))
               (list $Fold (: $= (Lam $f (Lam $a (Lam $ell (split2 $if (&= $ell $nil) $then $a $else))))))
               (list $ (Ap $Fold $f (@Ap $f $a (@Ap $head $ell)) (@Ap $tail $ell))))))
   (P (B "编码定义. ")
      "上面的例子把FUN程序展示为定义的列表" (&\; (&= $x_1 $e_1) $..h (&= $x_n $e_n))
      ". 然而, 没有必要把这些定义包含在FUN的抽象句法中, 因为它们可以被编码为表达式.")
   (P "非递归定义" (&\; (&= $x $e) $..h) "变成一个" :let "绑定" (Let $x $e $..h)
      ", 它不过是一个函数应用:"
      (MB (&≜ (Let $x $e $e^) (Ap (@Lam $x $e^) $e)))
      "简单递归定义" (&= $f $e) "变成一个" (Code "let rec") "绑定" (LetRec $f $e $e^)
      ", 后者本身用一个不动点组合子" $Y "来定义:"
      (MB (&≜ (LetRec $f $e $e^) (Let $f (Ap $Y (@Lam $f $e)) $e^)))
      "例如, 上面展示的" $Exp "函数定义如下:"
      (MB (&= $Exp (Ap $Y (@Lam $E (Lam $f (Lam $n (If (&= $n $0) (Lam $x $x)
                                                            (Ap $Compose $f (@Ap $E $f (@- $n $1))))))))))
      "不动点组合子" $Y "可以定义为"
      (MB (&≜ $Y (Lam $f (Ap (@Lam $x (Ap $f (@Lam $v (Ap $x $x $v))))
                                (@Lam $x (Ap $f (@Lam $v (Ap $x $x $v))))))))
      "最后, 相互递归的定义可以用简单递归的定义来表达. 这里, 我们展示两个相互递归的定义"
      (&\; (&= $f $e_1) (&= $g $e_2)) "的编码."
      (MB (Tab "right center left"
               (list (split2 $let $rec (&= $f $e_1) $andk (&= $g $e_2) $in* $e) $≜
                     (split2 $let $rec (&= $f (Lam $g $e_1)) $in*))
               (list $ $ (split2 $let $rec (&= $g (Let $f (Ap $f $g) $e_2)) $in*))
               (list $ $ (Let $f (Ap $f $g) $e)))))
   (P (B "归约规则. ")
      "与" (Ref "sec:fun-spreadsheet") "中一样, 我们把FUN表达式的求值看作一个归约序列. "
      "每次归约重写表达式, 以执行一步计算. 下面是我们需要的归约规则:"
      (MB (Tab "right left left"
               (list (Ap (@Lam $x $e) $e^) (: $-> (Subst $e $x $e^)) (Lbl "&beta;"))
               (list (If $true $e_1 $e_2) (: $-> $e_1) (Lbl "if-true"))
               (list (If $false $e_1 $e_2) (: $-> $e_2) (Lbl "if-false"))
               (list (Ap $op $v_1 $..c $v_n)
                     (: $-> $v (Mtext "&nbsp;若&nbsp;") (&= $v (appl $op* $v_1 $..h $v_n)))
                     (Lbl "prim")))))
   (P "规则" (&-> (Ap (@Lam $x $e) $e^) (Subst $e $x $e^))
      "被称为lambda演算的beta归约. 它刻画了函数应用的本质: 在函数体" $e "中, 形式参数" $x
      "被替换为实际参数" $e^ ".")
   (P "在规则 (prim) 以及其他地方, 我们用" $v "表示一个值, 它可以是常量或函数抽象."
      (CTable (Row "值:" $v $::= (alt $c (Lam $x $e)))))
   (P "下面是一些归约序列的例子. 我们取" (&= Δ (Lam $x (Ap $x $x))) "以及" (&= Ω (Ap Δ Δ)) "."
      (MB (Tab "right left left"
               (list (Ap Δ (@Lam $x $x))
                     (: $-> (Subst (@Ap $x $x) $x (Lam $x $x)) $= (Ap (@Lam $x $x) (@Lam $x $x))
                        $-> (Lam $x $x))
                     (Lbl "i"))
               (list Ω (: $-> (Subst (@Ap $x $x) $x Δ) $= (Ap Δ Δ) $= Ω $-> Ω $-> Ω $-> $..c)
                     (Lbl "ii"))
               (list (Ap (@Lam $x $0) Ω) (: $-> $0) (Lbl "iii"))
               (list (Ap (@Lam $x $0) Ω)
                     (: $-> (Ap (@Lam $x $0) Ω) $-> (Ap (@Lam $x $0) Ω) $-> $..c)
                     (Lbl "iv")))))
   (P "如例子 (ii) 和 (iv) 所示, 有些项具有无穷的归约序列, 这意味着发散 (不终止). 如例子 (iii) 和 (iv) 所示, "
      "取决于我们在每一步选择归约哪个子项, 同一个项可以既有有穷的归约序列, 也有无穷的归约序列.")
   (P "这些例子表明, 仅凭归约规则并不能唯一确定一个FUN程序的含义. "
      "因此, 我们必须规定一种归约策略, 约束在求值表达式时归约规则可以在何处, 何时应用.")
   (P (B "求值策略. ")
      "所有函数式编程语言都只使用" (Em "弱归约") ": 它们禁止在函数抽象内部 (" (Q "在lambda之下")
      ") 以及在条件表达式的" :then "和" :else "分支中进行归约; 相反, 它们等到函数被应用, 或者"
      :if "-" :then "-" :else "的Boolean条件已知之后, 才进一步归约. 正如"
      (Ref "sec:fun-APP") "结尾所提到的, 非弱的归约, 也称为" (Em "强归约")
      ", 与一般递归结合起来是有问题的, 因为它们常常导致不终止.")
   (P "把我们自己限制在弱归约上, 对于函数应用仍然留有策略上的选择:"
      (Ul (Li (B "按值调用") ": 函数实参在被代入函数体中的参数之前先被求值为一个值.")
          (Li (B "按名调用") ": 函数实参不经求值就被传递, 并原样代入函数体; "
              "只有当函数体使用其参数时它才被求值, 并且参数每被使用一次就求值一次.")
          (Li (B "按需调用") ", 也称为" (Em "惰性求值")
              ": 函数实参不经求值就被传递, 并在函数体第一次需要其参数的值时被求值; "
              "求值的结果被缓存起来, 这样下次需要参数的值时就不再重新求值.")))
   (P "按名调用尽可能地避免发散, 但可能重复计算. 例如, 把递归的Fibonacci函数记作" $Fib
      ", 把一个发散的表达式记作" Ω ", 我们有:"
      (MB (Tab "right left"
               (list (Ap (@Lam $x $0) Ω) (: $-> $0))
               (list (Ap (@Lam $x (&+ $x $x)) (@Ap $Fib (Mn "20")))
                     (: $-> (&+ (Ap $Fib (Mn "20")) (Ap $Fib (Mn "20")))))
               (list $ (: $->+ (&+ (Mn "6765") (Ap $Fib (Mn "20"))) $->+ (&+ (Mn "6765") (Mn "6765"))
                          $-> (Mn "13530"))))))
   (P "按值调用避免了重复求值, 例如上面最后一个例子中" (Ap $Fib (Mn "20"))
      "的重复求值, 但它可能不必要地发散:"
      (MB (Tab "right left"
               (list (Ap (@Lam $x $0) Ω) (: $-> (Ap (@Lam $x $0) Ω) $-> (Ap (@Lam $x $0) Ω) $-> $..h))
               (list (Ap (@Lam $x (&+ $x $x)) (@Ap $Fib (Mn "20")))
                     (: $->+ (Ap (@Lam $x (&+ $x $x)) (Mn "6765")) $-> (&+ (Mn "6765") (Mn "6765"))
                        $-> (Mn "13530"))))))
   (P "按需调用试图兼得两者之长: 它像按名调用一样避免发散, 又像按值调用一样避免重复求值. "
      "然而, 求值的共享伴随着概念上的困难和实现上的代价."
      (let ((shared (lambda (a) (__ (&+ a a) (Mtext "&nwarr; 共享 &nearr;")))))
        (MB (Tab "right left"
                 (list (Ap (@Lam $x $0) Ω) (: $-> $0))
                 (list (Ap (@Lam $x (&+ $x $x)) (@Ap $Fib (Mn "20")))
                       (: $-> (shared (Ap $Fib (Mn "20"))) $->+ (shared (Mn "6765"))
                          $-> (Mn "13530")))))))
   (P (Ap $Fib (Mn "20")) "的两次出现来自对同一个变量" $x
      "的代换. 因此, 它们的求值是共享的: 当其中一次出现的求值以值6765终止时, 另一次出现也就已知具有值6765.")
   (P "Haskell使用按需调用作为函数应用的默认策略. 大多数其他函数式编程语言 (Lisp, Scheme, SML, OCaml, 等等) "
      "使用按值调用, 所有现代命令式语言和面向对象语言也是如此. 按名调用在Algol 60中扮演了重要角色 (见"
      (Ref "sec:nonlocal-procedures") "); 如今, 它只用于编译时的宏展开和模板展开.")
   (P (B "编码求值策略. ")
      "即使我们的语言是按值调用的, 我们也可以通过把实参" $e "作为" (Em "thunk")
      "传递来实现按名调用的语义: thunk是函数" (Lam $z $e) ", 其中" $z "是一个未在" $e
      "中使用的新变量. 只要我们坚持弱归约, " $e "在thunk " (Lam $z $e) "中就不会被归约, 直到它被应用于一个哑实参.")
   (P "这一思想产生了一个系统的程序变换" (app $N:script $e) ", 它保证" $e "中所有函数应用都使用按名调用:"
      (MB (Tab "right left"
               (list (app $N:script $x) (: $= (Ap $x (@ $))))
               (list (app $N:script (Lam $x $e)) (: $= (Lam $x (app $N:script $e))))
               (list (app $N:script (Ap $e_1 $e_2)) (: $= (Ap (app $N:script $e_1) (@Lam $z (app $N:script $e_2)))))
               (list (app $N:script $c) (: $= $c))
               (list (app $N:script (If $e_1 $e_2 $e_3))
                     (: $= (If (app $N:script $e_1) (app $N:script $e_2) (app $N:script $e_3)))))))
   (P "如果我们使用记忆化的thunk (OCaml中的" (Code "lazy " (I "e")) ") 代替普通的thunk "
      (Lam $z $e) ", 我们就得到按需调用而不是按名调用.")
   (P "在按名调用或按需调用的语言中实现按值调用更具挑战性. 一种方法是使用CPS (延续传递风格) 变换, "
      "如" (Ref "sec:CPS-transformation") "所解释的. Haskell提供了强制对函数实参求值的原始操作, 例如" (Code "seq") "运算符和"
      (Code "$!") "严格应用运算符.")
   (H3. "上下文下的归约" #:id "sec:fun-red-ctx")
   (P "我们如何以数学的精确性来形式化和定义一种求值策略? 本书通篇采用的方法是用受限上下文下的归约来定义求值.")
   (P (B "上下文. ")
      "一个" (Em "上下文") "是一个带洞的表达式, 洞记作" $hole ". 例如, "
      (&c* (@+ $1 $hole) $3) "是一个上下文.")
   (P "如果" $C "是一个上下文而" $e "是一个表达式, 那么" (Plug $C $e) "表示把" $C "中的洞" $hole
      "替换为" $e "所得到的表达式. 例如, 如果" (&= $C (&c* (@+ $1 $hole) $3)) "且"
      (&= $e (&/ $2 $5)) ", 那么" (&= (Plug $C $e) (&c* (@+ $1 (&/ $2 $5)) $3)) ".")
   (P (B "上下文下的归约. ")
      "利用上下文, 我们可以更精确地解释到目前为止我们所做的" (Q "在表达式中的任何地方")
      "应用归约规则是什么意思. 我们把" (Em "整个程序的归约") (&-> $p $p^) "定义为在" (Em "归约上下文")
      $C "下的" (Em "头部归约") (&->eps $e $e^) ", 如下."
      (MB (Rule (&= $p (Plug $C $e)) (&->eps $e $e^) (&= (Plug $C $e^) $p^) (&-> $p $p^))))
   (P "用更多的话来说, 归约一个程序" $p "按如下方式进行:"
      (Ol (Li "把" $p "分解为" (Plug $C $e) ", 其中" $C "是一个上下文, " $e "是" $p
              "的一个可以被归约的子表达式;")
          (Li "把一条归约规则" (Q "在顶部") "应用于" $e " (" (Em "即") "应用于" $e "本身, 而不是"
              $e "的某个子表达式), 得到" $e^ ";")
          (Li "在" $C "中把" $e "替换为" $e^ ", 得到归约后的程序" (&= $p^ (Plug $C $e^)) ".")))
   (P "例如, 如果" (&->eps (&+ $1 $2) $3) "是一个头部归约, 那么使用上下文" (&= $C (&c* $4 $hole))
      ", 有" (&-> (&c* $4 (@+ $1 $2)) (&c* $4 $3)) ".")
   (P "如果我们允许任何上下文用作归约上下文" $C ", 那么整个程序的归约可以发生在程序中的任何地方. "
      "然而, 通过限制哪些上下文" $C "可以用作归约上下文, 我们就可以约束归约可以发生的位置, 从而规定一种归约策略.")
   (P (B "弱归约")
      "由下面的归约上下文文法描述:"
      (MB (&::= $C (alt $hole (Ap $C $e) (Ap $e $C) (If $C $e_2 $e_3))))
      "这一文法不允许" (Lam $x $C) ", " (If $e_1 $C $e_2) "或" (If $e_1 $e_2 $C)
      "作为归约上下文. 因此, 归约不能发生在函数体中 (" (Q "在lambda之下") ") 或者条件表达式的"
      :then "或" :else "分支中.")
   (P "FUN的头部归约规则就是" (Ref "sec:fun-FUN") "中描述的四条规则:"
      (MB (Tab "right left left"
               (list (Ap (@Lam $x $e) $e^) (: $->eps (Subst $e $x $e^)) (Lbl "&beta;"))
               (list (If $true $e_1 $e_2) (: $->eps $e_1) (Lbl "if-true"))
               (list (If $false $e_1 $e_2) (: $->eps $e_2) (Lbl "if-false"))
               (list (Ap $op $v_1 $..c $v_n)
                     (: $->eps $v (Mtext "&nbsp;若&nbsp;") (&= $v (appl $op* $v_1 $..h $v_n)))
                     (Lbl "prim")))))
   (P (B "按值调用")
      "通过把β头部归约替换为下面的规则得到"
      (MB (: (Ap (@Lam $x $e) $v) $->eps (Subst $e $x $v)
             (Side "(" (_ (Mtext "&beta;") $v) ")")))
      "这阻止了一个应用的归约, 直到它的实参已被求值为一个值" $v ". 这就是按值调用的本质.")
   (P "可选地, 我们可能想为应用" (Ap $e_1 $e_2) "规定一种" (Em "求值顺序")
      ". 从左到右的求值, 即在实参部分" $e_2 "之前先求值函数部分" $e_1 ", 由下面的归约上下文文法强制:"
      (MB (&::= $C (alt $hole (Ap $C $e) (Ap $v $C) (If $C $e_2 $e_3))))
      "我们允许" (Ap $v $C) "作为上下文, 但不允许" (Ap $e $C) ": 只有当函数部分已经被求值之后, 应用的实参部分才能被归约.")
   (P "对称地, 从右到左的求值通过取下面的文法来强制"
      (MB (&::= $C (alt $hole (Ap $C $v) (Ap $e $C) (If $C $e_2 $e_3)))))
   (P (B "按名调用")
      "使用不受限制的β规则"
      (MB (: (Ap (@Lam $x $e) $e^) $->eps (Subst $e $x $e^) (Side "(&beta;)")))
      "这使得把实参" $e^ "不经求值地传给函数成为可能. 此外, 按名调用通过如下限制求值上下文, 保证实参不能在被传递之前求值:"
      (MB (&::= $C (alt $hole (Ap $C $e) (If $C $e_2 $e_3))))
      "不存在允许在" (Ap (@Lam $x $e) $e^) "中归约" $e^ "的上下文; 这里唯一能发生的归约是 (β) 规则.")
   (P (B "按需调用")
      "很难用归约规则来描述. 问题在于β规则" (&->eps (Ap (@Lam $x $e) $e^) (Subst $e $x $e^))
      ": 函数体" $e "中参数" $x "的所有出现必须共享同一个实参" $e^ ", 以保证当" $x "的一次出现被替换为"
      $e^ "的值" $v "时, 所有其他出现也都被替换. 一种解决办法是用有向无环图 (DAG) 而不是项来表示表达式, "
      "并把归约规则看作图重写规则而不是项重写规则. 这种方法使用与按名调用相同的归约规则和相同的归约上下文.")
   (P "Ariola等人 (1995) 发展了按需调用的另一种方法, 使用项中的变量绑定来表示共享. "
      "表达式的语言被扩充了显式的" :let "绑定:"
      (CTable (Row "表达式:" $e $::= (alt $..h (Let $x $e_1 $e_2)))))
   (P "函数应用把函数实参" :let "绑定到函数参数, 而不是把一个代入另一个:"
      (MB (&->eps (Ap (@Lam $x $e) $e^) (Let $x $e^ $e))))
   (P "只有当实参" $e^ "已被归约为一个值" $v "时, 这个值" $v "才能代换" $x ":"
      (MB (&->eps (Let $x $v (Plug $C $x)) (Let $x $v (Plug $C $v)))))
   (P "还提供了其他规则, 用来把" :let "绑定提升到表达式的顶部:"
      (MB (Tab "right left"
               (list (Ap (@Let $x $e_1 $e_2) $e) (: $->eps (Let $x $e_1 (Ap $e_2 $e))))
               (list (Ap $e (@Let $x $e_1 $e_2)) (: $->eps (Let $x $e_1 (Ap $e $e_2))))
               (list (If (@Let $x $e_1 $e_2) $e^ $e^^) (: $->eps (Let $x $e_1 (If $e_2 $e^ $e^^))))
               (list (Let $x (@Let $y $e_1 $e_2) (Plug $C $x))
                     (: $->eps (Let $y $e_1 (Let $x $e_2 (Plug $C $x))))))))
   (P "归约上下文是按名调用的那些, 再扩充两种针对" :let "绑定的情形:"
      (MB (Tab "right center left"
               (list (&cm $C $C^) $::= (alt $hole (Ap $C $e) (If $C $e_2 $e_3)))
               (list $ $\| (alt (Let $x $e $C) (Let $x $C (Plug $C^ $x)))))))
   (P "上下文" (Let $x $C (Plug $C^ $x)) "刻画了按需调用的本质: 只有当程序的其余部分需要变量" $x
      "的值才能取得进展时, " (Em "即") "只有当程序的其余部分可以写成" (Plug $C^ $x) " (对于某个求值上下文"
      $C^ ") 时, 我们才能归约绑定到" $x "的表达式. 由于上下文是递归的, 这两种" :let
      "上下文可以刻画任意长的依赖链, 如" (Let $x $C (Let $y (Plug $C^ $x) (Plug $C^^ $y))) ".")
   (H3. "深入阅读" #:id "sec45")
   (P "Abelson和Sussman (1996) 的教科书" (I "Structure and Interpretation of Computer Programs")
      "的第1章是从函数式视角介绍声明式编程的经典之作. Van Roy和Haridi (2004) 的教科书更详细地讨论了声明式编程, "
      "特别是从逻辑编程和关系式编程的视角.")
   (P "Pierce (2002) 的第1部分解释了无类型函数式语言 (例如我们的玩具语言FUN) 及其形式语义. "
      "归约上下文的使用由Wright和Felleisen (1994) 引入, 并在Harper (2016) 的第5章中被再次解释, "
      "并与其他风格的操作语义作了比较.")
   (P "Peyton Jones (1987) 的第2部分描述了使用图归约实现惰性求值.")
   (H2. "延续与CPS变换" #:id "ch:continuations")
   (H3. "延续的概念" #:id "sec:continuations-notion")
   (P (B "程序点的延续. ")
      "考虑程序执行中的一个点. 这个程序点在该程序中的" (Em "延续")
      ", 是执行到达该点之后, 为完成整个程序的执行而仍需进行的计算序列.")
   (P "延续常常可以在编程语言内部表示为一条命令或一个函数. (见下面的例子.) "
      "延续也可以是一个语义对象, 如下面" (Ref "sec:continuations-densem") "所示.")
   (P (B "基于语句的语言中延续的例子. ")
      "考虑下面四个程序, 它们用一种带结构化控制的Algol风格命令式语言写成:"
      (MB (Tab "right center left"
               (list $p_1 $= (&\; (Post $s_1 "a") $s_2))
               (list $p_2 $= (&\; (split2 $if $be $then (PreP $s_1 "b") $else (PreP $s_2 "c")) $s_3))
               (list $p_3 $= (split2 $while $be $do (Post (PreP $s "d") "e")))
               (list $p_4 $= (split2 $for (&:= $i $1) $to (Mn "10") $do (PreP $s "f"))))))
   (P "程序点记作" (pp "a") ", " (pp "b") ", 等等, 它们或者标记一条语句" $s "执行的开始, 如"
      (PreP $s "a") ", 或者标记" $s "执行的结束, 如" (Post $s "b") ".")
   (P "在程序" $p_1 "中, " (pp "a") "的延续是语句" $s_2 ": 一旦执行到达" $s_1
      "的结尾, 序列" (&\; $s_1 $s_2) "就继续执行" $s_2 ", 到达程序的结尾.")
   (P "在" $p_2 "中, " (pp "b") "的延续是" (&\; $s_1 $s_3) ", 而" (pp "c") "的延续是"
      (&\; $s_2 $s_3) ". 当条件语句的" :then "分支" $s_1 "执行完毕后, 我们仍需执行" $s_3
      ". " :else "分支" $s_2 "也是如此.")
   (P "在" $p_3 "中, " (pp "d") "的延续是" (&\; $s (split2 $while $be $do $s))
      ", 因为我们需要执行循环体" $s ", 然后重新执行" :while "循环, 直到" $be
      "为假. 出于同样的原因, " (pp "e") "的延续是循环" (split2 $while $be $do $s) ".")
   (P "在" $p_4 "中, " (pp "f") "的延续是"
      (&\; $s (split2 $while (&!= $i (Mn "10")) $do (@\; (&:= $i (&+ $i $1)) $s)))
      ". 我们需要执行计数循环的循环体" $s ", 然后对递增的" $i "的值重新执行循环体, 直到" $i
      "达到上界10.")
   (P (B "子表达式的延续. ")
      "在函数式语言中, 程序是表达式, 程序点通常标记一个子表达式求值的结束. 因此, 我们把程序" $p
      "的子表达式" $e "的延续看作一个函数"
      (MB (&\|-> (Txt $e "的值") (Txt $p "的值")))
      "这个函数刻画了: 一旦我们得到了" $e "的值, 为完成" $p "的求值并产生其值, 还需要进行的计算.")
   (P (B "基于表达式的语言中延续的例子. ")
      "考虑一个从左到右求值的算术表达式语言, 以及程序"
      (MB (&= $p (&c* (@+ $1 $2) (@+ $3 $4))))
      $1 "在" $p "中的延续是函数" (Lam $v (&c* (@+ $v $2) (@+ $3 $4)))
      ". 直观地说, 在把1求值为一个值" $v "之后, 我们仍需计算" (Q "加2") ", 然后" (Q "乘以3 + 4") ".")
   (P (&+ $1 $2) "在" $p "中的延续是函数" (Lam $v (&c* $v (@+ $3 $4)))
      ". 一旦我们求出了" (&+ $1 $2) ", 我们仍需计算" (Q "乘以3 + 4") ".")
   (P (&+ $3 $4) "在" $p "中的延续是函数" (Lam $v (&c* $3 $v)) ", 而不是"
      (Lam $v (&c* (@+ $1 $2) $v)) ". 由于求值是从左到右进行的, 我们在开始求值"
      (&+ $3 $4) "之前先求值" (&+ $1 $2) ". 因此, 当我们把" (&+ $3 $4) "求值为"
      $v "时, 我们已经把" (&+ $1 $2) "求值为3了, 剩下要计算的只有" (&c* $3 $v) ".")
   (P "注意, 延续依赖于求值策略. 如果我们选择从右到左求值, 那么" (&+ $1 $2) "在" $p "中的延续将是"
      (Lam $v (&c* $v $7)) ", 而" (&+ $3 $4) "的延续将是"
      (Lam $v (&c* (@+ $1 $2) $v)) ".")
   (P (B "延续与跳转. ")
      "延续的概念可以帮助我们理解跳转 (" :goto ", " :break ", " :return
      ", 抛出异常, 等等) 与其他命令 (赋值, 条件语句, 等等) 之间的区别.")
   (P "考虑一条命令" (Post (PreP $s "a") "b") "及其两个程序点, 开头的" (pp "a") "和结尾的" (pp "b")
      ". 如果" $s "不包含任何跳转, 那么" (pp "a") "的延续总是" $s "后接" (pp "b") "的延续. 如果" $s
      "是一个跳转, 情况就不是这样了:")
   (CTable
    #:attr* '((border "1"))
    (Row (Span "如果" $s "是" $..h) (Span (pp "a") "的延续是" $..h))
    (Row (Code "goto " (I "L")) (Span "标签" $L "的延续"))
    (Row :break "外围循环的延续")
    (Row :return "对当前函数最近一次调用的延续")
    (Row :throw (Span "最近的" :try "的" :catch "子句的延续")))
   (P "例如, 在"
      (MB (&\; (split2 $while $be $do (@\; (split2 $if $be^ $then (PreP $break* "a")) $s_1)) $s_2))
      "中, " (pp "a") "的延续就是" $s_2 ", 而不是" (&\; $s_1 (: $while $..h) $s_2) ".")
   (H3. "指称语义回顾" #:id "sec:densem-reminder")
   (P "指称语义由Christopher Strachey, Dana Scott, Christopher Wadsworth等人在20世纪60年代末引入, "
      "是一种以数学的精确性定义程序含义的方法. 指称语义以组合的方式为编程语言的每个句法元素 "
      "(表达式, 语句, 函数, " $..h ") 关联一个数学对象.")
   (P "例如, 一个涉及变量的整数算术表达式" $e "的含义可以定义为从存储到整数的函数, 其中存储把整数关联到变量:"
      (MB (: (&: (Den $e) (&-> $Store $Int)) (Side "其中") $quad
             (&= $Store (&->fin $Variable $Int)))))
   (P "这个指称函数通过对" $e "的结构进行归纳和情况分析来定义. 例如:"
      (MB (Tab "right left left"
               (list (DenAp $c $sigma) (: $= $c) (Txt "若" $c "是一个常量"))
               (list (DenAp $x $sigma) (: $= (app $sigma $x)) (Txt "若" $x "是一个变量"))
               (list (DenAp (&+ $e_1 $e_2) $sigma)
                     (: $= (Mod (@+ (DenAp $e_1 $sigma) (DenAp $e_2 $sigma)) (^ $2 (Mn "32")))) $)
               (list (DenAp (&star $e_1 $e_2) $sigma)
                     (: $= (Mod (@c* (DenAp $e_1 $sigma) (DenAp $e_2 $sigma)) (^ $2 (Mn "32")))) $))))
   (P "这个例子使用32位无符号算术, 所以所有算术运算都是模" (^ $2 (Mn "32")) "进行的.")
   (P "语句" $s "的指称语义在一阶近似下是一个" (Em "存储变换器") ": 一个把" $s "执行" (Q "之前")
      "的存储映射到" $s "执行" (Q "之后") "的存储的函数."
      (MB (&: (Den $s) (&-> $Store $Store))))
   (P "例如, 考虑赋值" (&:= $x (&+ $x $1)) ". 以存储" $sigma "开始, 它终止于存储"
      (&= $sigma^ (Upd $sigma $x (Mod (@+ (app $sigma $x) $1) (^ $2 (Mn "32")))))
      ", 也就是这样一个存储: 它把" $x "映射到" (Mod (@+ (app $sigma $x) $1) (^ $2 (Mn "32")))
      " (" $x "的初始值加一), 并把所有其他变量" $y "映射到" (app $sigma $y) ".")
   (P "语句的语义还必须考虑发散: 不终止的语句, 例如无限循环 (" (Code "while true")
      "). 我们用" $bottom " (读作" (Q "bottom") ") 来表示发散. 因此, 指称函数的形式是"
      (MB (&: (Den $s) (&-> $Store (&+ $Store (cur0 $bottom))))))
   (Div #:attr* '((id "fig:IMP-syntax"))
        (CTable
         (Row "算术表达式:" $e $::= (alt $0 $1 $2 $..h) "常量")
         (Row "" "" $\| $x "变量")
         (Row "" "" $\| (alt (&+ $e_1 $e_2) (&c* $e_1 $e_2)) "和, 积")
         (Row "Boolean表达式:" $be $::= (alt $true $false) "常量")
         (Row "" "" $\| (alt (&= $e_1 $e_2) (&< $e_1 $e_2)) "比较")
         (Row "" "" $\| (alt (Ap $notk $e) (split2 $e_1 $andk $e_2)) "否定, 合取")
         (Row "命令:" $s $::= $skip "什么也不做")
         (Row "" "" $\| (&:= $x $e) "赋值")
         (Row "" "" $\| (&\; $s_1 $s_2) "顺序")
         (Row "" "" $\| (split2 $if $be $then $s_1 $else $s_2) "条件语句")
         (Row "" "" $\| (split2 $while $be $do $s) "通用循环")
         (Row "" "" $\| (split2 $begin (&\; $s_1 (&: $L $s_2)) $end) "块作用域的标签声明")
         (Row "" "" $\| (Ap $goto $L) "跳转到一个标签"))
        (Center "图6.1: 玩具命令式语言IMP: 抽象句法."))
   (P "考虑图" (Href "#fig:IMP-syntax" "6.1") "所示的玩具语言IMP. 下面是其结构化语句的指称语义:"
      (MB (Tab "right left"
               (list (DenAp $skip $sigma) (: $= $sigma))
               (list (DenAp (&:= $x $e) $sigma) (: $= (Upd $sigma $x (DenAp $e $sigma))))
               (list (DenAp (&\; $s_1 $s_2) $sigma)
                     (: $= (Cases (list $bottom (Txt "若" (&= (DenAp $s_1 $sigma) $bottom)))
                                  (list (Ap (Den $s_2) (@DenAp $s_1 $sigma)) (Txt "否则")))))
               (list (DenAp (split2 $if $be $then $s_1 $else $s_2) $sigma)
                     (: $= (Cases (list (DenAp $s_1 $sigma) (Txt "若" (&= (DenAp $be $sigma) $Btrue)))
                                  (list (DenAp $s_2 $sigma) (Txt "若" (&= (DenAp $be $sigma) $Bfalse))))))
               (list (Den (split2 $while $be $do $s))
                     (: $= (Ap $lfp (@ (: $lambda $d $. $lambda $sigma $.
                                          (BIf (DenAp $be $sigma) (app $d (DenAp $s $sigma)) $sigma)))))))))
   (P "在" :while "的情形中, " $lfp "表示给定算子的最小不动点, 序关系为对所有" $sigma "有"
      (&< $bottom $sigma) ". 这一定义保证了" :while "循环的指称为" $bottom
      "当且仅当循环不终止, 并且它满足循环展开方程"
      (MB (&= (Den (split2 $while $be $do $s))
              (Den (split2 $if $be $then (@\; $s (split2 $while $be $do $s)) $else $skip)))))
   (H3. "基于延续的指称语义" #:id "sec:continuations-densem")
   (P "在" (Ref "sec:continuations-notion") "的结尾, 我们提到可以把" (Code "goto " (I "L"))
      "语句看作调用标签" $L "的延续. 作为朝这个方向迈出的第一步, 我们现在在语句的指称语义中把延续显式化. "
      "我们不再以所谓的" (Em "直接风格") "书写指称函数"
      (MB (&: (Den $s) (&-> $Store $Res)))
      "而是以所谓的" (Em "延续传递风格") "来书写"
      (MB (&: (Den $s) (&-> $Store (Ubrace (@-> $Store $Res) (Mtext "延续")) $Res))))
   (P "这里, 我们用" $Res "表示" (&+ $Store (cur0 $bottom)) ", 即一次执行的结果: 要么是最终状态, 要么是发散.")
   (P "语义的形式是" (DenAp $s $sigma $k) ", 其中" $sigma "是" $s "执行" (Q "之前") "的状态, 而" $k
      "是" $s "的延续的指称, 它是一个函数, 以" $s "执行" (Q "之后")
      "的状态为实参, 返回程序执行结束时的状态. 换言之, " (Den $s) "计算出" $s "执行" (Q "之后")
      "的状态并把它传给" $k ", 由" $k "产生整个程序执行结束时的状态. " (Den $s) "的定义变为:"
      (MB (Tab "right left"
               (list (DenAp $skip $sigma $k) (: $= (app $k $sigma)))
               (list (DenAp (&:= $x $e) $sigma $k) (: $= (app $k (Upd $sigma $x (DenAp $e $sigma)))))
               (list (DenAp (&\; $s_1 $s_2) $sigma $k)
                     (: $= (Ap (Den $s_1) $sigma (@Lam $sigma^ (DenAp $s_2 $sigma^ $k)))))
               (list (DenAp (split2 $if $be $then $s_1 $else $s_2) $sigma $k)
                     (: $= (Cases (list (DenAp $s_1 $sigma $k) (Txt "若" (&= (DenAp $be $sigma) $Btrue)))
                                  (list (DenAp $s_2 $sigma $k) (Txt "若" (&= (DenAp $be $sigma) $Bfalse))))))
               (list (DenAp (split2 $while $be $do $s) $sigma $k) (: $= (app $k^ $sigma)))
               (list (Mtext "其中")
                     (&= $k^ (Ap $lfp (@Lam $k^ (Lam $sigma^ (BIf (DenAp $be $sigma^) (DenAp $s $sigma^ $k^) (app $k $sigma^))))))))))
   (P "对于" :skip "和赋值这样的基本命令, 指称函数只是计算出语句之后的存储, 并把它传给延续" $k ".")
   (P "对于顺序, " (DenAp (&\; $s_1 $s_2) $sigma $k) "以初始存储" $sigma "和延续"
      (Lam $sigma^ (DenAp $s_2 $sigma^ $k)) "计算" $s_1 "的指称, 而这个延续以" $s_1
      "结束时的存储作为初始存储, 以" $k "作为延续, 计算" $s_2 "的指称. 注意, " $s_1 "从" $sigma
      "开始时发散的情形无需特殊处理: 在这种情形下, 我们安排" (DenAp $s_1 $sigma $k^) "产生" $bottom
      ", 并且永不调用延续" $k^ ". {译注: 这里的" $k^ "泛指传给" $s_1 "的延续, 在上面顺序语句的规则中它就是"
      (Lam $sigma^ (DenAp $s_2 $sigma^ $k)) "; 它与下面" :while "规则中定义的" $k^ "无关.}")
   (P "对于" :if "-" :then "-" :else "条件语句, 我们只需视情况对" (Q "then")
      "或" (Q "else") "分支递归, 并给它们相同的初始存储和相同的延续.")
   (P "对于" (Code "while " (I "be") " do " (I "s")) "循环, 循环体" $s
      "的指称必须被给予一个延续, 它重新执行循环直到" $be "为假. 为此, 我们用一个最小不动点来定义一个延续"
      $k^ ", 使得"
      (MB (&= (app $k^ $sigma^)
              (Cases (list (app $k $sigma^) (Txt "若" (&= (DenAp $be $sigma^) $Bfalse)))
                     (list (DenAp $s $sigma^ $k^) (Txt "若" (&= (DenAp $be $sigma^) $Btrue))))))
      "{译注: 原文此式的条件中写作" (Den $e) ", 应为" (Den $be) ", 应为笔误.}")
   (P "然后我们把" $k^ "应用于循环开始时的存储" $sigma ". 如果循环不终止, 最小不动点产生" $bottom
      ". 如果循环终止, 最终的存储" $sigma^ "被传给初始延续" $k ".")
   (H3. "标签与跳转的指称语义" #:id "sec50")
   (P "既然语句的指称语义能够访问该语句的延续, 我们就可以扩展它来处理标签和" :goto
      "跳转. 为此, 我们给指称函数添加一个参数: 一个把延续关联到标签的环境" $rho ". 延续"
      (app $rho $L) "就是" (Code "goto " (I "L")) "所调用的延续, 而不是当前延续" $k ".")
   (P "更精确地说, 指称函数现在具有类型"
      (MB (&: (Den $s) (&-> $Env $Store (Ubrace (@-> $Store $Res) (Mtext "延续")) $Res)))
      "其中" (&= $Res (&+ $Store (cur0 $bottom))) "同前, 而"
      (&= $Env (&->fin $Label (@-> $Store $Res))) ".")
   (P "对于基本命令, 顺序, 条件语句和循环, 指称语义基本不变: 只是添加了环境参数" $rho "并把它传播到子语句."
      (MB (Tab "right left"
               (list (DenAp $skip $rho $sigma $k) (: $= (app $k $sigma)))
               (list (DenAp (&:= $x $e) $rho $sigma $k) (: $= (app $k (Upd $sigma $x (DenAp $e $sigma)))))
               (list (DenAp (&\; $s_1 $s_2) $rho $sigma $k)
                     (: $= (Ap (Den $s_1) $rho $sigma (@Lam $sigma^ (DenAp $s_2 $rho $sigma^ $k)))))
               (list (DenAp (split2 $if $be $then $s_1 $else $s_2) $rho $sigma $k)
                     (: $= (Cases (list (DenAp $s_1 $rho $sigma $k) (Txt "若" (&= (DenAp $be $sigma) $Btrue)))
                                  (list (DenAp $s_2 $rho $sigma $k) (Txt "若" (&= (DenAp $be $sigma) $Bfalse))))))
               (list (DenAp (split2 $while $be $do $s) $rho $sigma $k) (: $= (app $k^ $sigma)))
               (list (Mtext "其中")
                     (&= $k^ (Ap $lfp (@Lam $k^ (Lam $sigma^ (BIf (DenAp $be $sigma^) (DenAp $s $rho $sigma^ $k^) (app $k $sigma^))))))))))
   (P :goto "语句忽略当前延续" $k ". 相反, 它重新启动在" $rho "中与" $L "相关联的延续."
      (MB (&= (DenAp (Ap $goto $L) $rho $sigma $k) (app (app $rho $L) $sigma))))
   (P "在" (Code "begin") $..h :end "块中对标签" $L "的定义, 在环境中把" $L "的延续关联到" $L
      ", 然后在这个扩展后的环境中计算块的指称."
      (MB (Tab "right left"
               (list (DenAp (split2 $begin (&\; $s_1 (&: $L $s_2)) $end) $rho $sigma $k)
                     (: $= (DenAp (&\; $s_1 $s_2) $rho^ $sigma $k)))
               (list (Mtext "其中") (&= $rho^ (Upd $rho $L $k^)))
               (list (Mtext "且") (&= $k^ (Lam $sigma^ (DenAp $s_2 $rho^ $sigma^ $k)))))))
   (P "注意扩展后的环境" $rho^ "与相关联的延续" $k^ "之间的相互递归. (这可以更形式地写成一个最小不动点.) "
      "它反映了这样一个事实: " $s_2 "可以包含到" $L "的跳转, 从而形成循环, 而循环的指称必然涉及最小不动点.")
   (H3. "CPS变换" #:id "sec:CPS-transformation")
   (P "在指称语义中, 延续被表示为数学对象, 例如对于IMP这样的简单语言是 (集合论中的) 函数, "
      "对于涉及作为第一级值的函数或延迟计算的更丰富的语言, 则是Scott domain中的连续函数. "
      "另一种做法是, 对于支持带自由变量的函数作为第一级值的编程语言, 延续可以表示为编程语言本身的函数. "
      "这种把延续具体化的方式被称为" (Em "CPS变换") ", 其中CPS代表" (Em "延续传递风格")
      " (continuation-passing style). CPS变换有许多用途: 支持高级的函数式编程惯用法, 如" (Ref "ch:progr-cont") "所示; "
      "为控制算子 (函数式语言中跳转的对应物) 给出语义, 如" (Ref "ch:control-operators") "所示; 还可以用来规定函数式语言所遵循的求值策略, 如我们现在所解释的.")
   (P (B "CPS变换的形式. ")
      "表达式" $e "的变换结果是一个从延续到程序最终值的函数:"
      (MB (&-> (Ubrace (@-> (Txt $e "的值") (Mtext "最终值")) (Mtext "延续")) (Mtext "最终值"))))
   (P "更具体地说, " $e "的变换结果是一个函数" (: $lambda $k $..h) ", 它"
      (Ul (Li "以一个函数" $k " (延续) 为实参;")
          (Li "把" $e "归约为一个值" $v " (遵循给定的策略);")
          (Li "以把" $k "应用于" $v "结束 (作为尾调用).")))
   (P "例如, 常量" $c "的变换结果是" (Lam $k (Ap $k $c)) ". 由于" $c "已经是一个值, 它可以被直接传给延续.")
   (P "这个变换产生的是延续传递风格 (CPS) 的函数: 这些函数不向其调用者返回值, 而总是以调用作为额外实参给出的延续结束. "
      "在CPS变换之后获得一个表达式的值的唯一方法, 是把变换后的表达式应用于恒等延续" (Lam $x $x) ".")
   (P "CPS变换同样适用于无类型语言和有类型语言. 不过, 考虑它对类型的影响是很有意思的. 例如, 如果表达式" $e
      "具有基本类型" :int ", 那么它的变换结果具有类型" (&-> (@-> $intk $R) $R) ", 其中" $R
      "是" (Q "结果类型") ", " (Em "即") "整个程序的类型, 而" (&-> $intk $R) "是期待一个类型为"
      :int "的值的延续的类型. (一般情形见" (Ref "sec:types-simple") ".)")
   (P (B "按值调用的CPS变换. ")
      "考虑" (Ref "sec:fun-FUN") "中引入的函数式语言FUN. 假设采用按值调用的求值策略: 函数实参在传给函数之前先被归约为值. "
      "相应的CPS变换记作" $C:script ", 通过对表达式的递归和情况分析来定义:"
      (MB (Tab "right left"
               (list (Cps $c) (: $= (Lam $k (Ap $k $c))))
               (list (Cps $x) (: $= (Lam $k (Ap $k $x))))
               (list (Cps (Lam $x $e)) (: $= (Lam $k (Ap $k (@Lam $x (Cps $e))))))
               (list (Cps (Ap $e_1 $e_2))
                     (: $= (Lam $k (Ap (Cps $e_1) (@Lam $v_1 (Ap (Cps $e_2) (@Lam $v_2 (Ap $v_1 $v_2 $k))))))))
               (list (Cps (If $e_1 $e_2 $e_3))
                     (: $= (Lam $k (Ap (Cps $e_1) (@Lam $v_1 (If $v_1 (Ap (Cps $e_2) $k) (Ap (Cps $e_3) $k))))))))))
   (P "在按值调用中, 变量被绑定到值. 因此, 变量的变换方式与常量相同: 变量" $x "的变换结果是" (Lam $k (Ap $k $x)) ".")
   (P "函数抽象" (Lam $x $e) "也是值, 因此可以被直接传给延续" $k ". 然而, 函数体" $e
      "必须被变换, 以得到一个接受两个实参的函数" (: $lambda $x $. $lambda $k $..h) ", 两个实参分别是参数" $x
      "和这次调用的延续" $k ".")
   (P "对于条件表达式" (If $e_1 $e_2 $e_3) ", 我们需要" $e_1 "的Boolean值. 因此, 变换后的项调用" (Cps $e_1)
      ", 给它一个延续" (: $lambda $v_1 $..h) ", 该延续把" $e_1 "的值绑定到变量" $v_1 ", 然后在"
      (&= $v_1 $true) "时调用" (Ap (Cps $e_2) $k) ", 在" (&= $v_1 $false) "时调用" (Ap (Cps $e_3) $k) ".")
   (P "函数应用" (Ap $e_1 $e_2) "遵循类似的模式: 我们既需要" $e_1 "的值 (以知道调用哪个函数), 也需要" $e_2
      "的值 (因为我们使用按值调用). 因此, 变换结果以一个延续" (: $lambda $v_1 $..h) "调用" (Cps $e_1)
      ", 该延续把" $e_1 "的值绑定到" $v_1 ", 然后以一个延续" (: $lambda $v_2 $..h) "调用" (Cps $e_2)
      ", 后者把" $e_2 "的值绑定到" $v_2 ", 最后执行真正的应用" (Ap $v_1 $v_2 $k) ", 把应用的延续" $k "传给函数.")
   (P (B "管理归约. ")
      "上面的CPS变换产生的项包含明显冗余的计算, 比我们手写的项更冗长. 例如, 在应用" (Ap $f $x) " (其中" $f "和"
      $x "是变量) 的情形中, 我们得到"
      (MB (&= (Cps (Ap $f $x))
              (Lam $k (Ap (@Lam $k_1 (Ap $k_1 $f))
                          (@Lam $v_1 (Ap (@Lam $k_2 (Ap $k_2 $x)) (@Lam $v_2 (Ap $v_1 $v_2 $k))))))))
      "而不是期望的变换结果" (Lam $k (Ap $f $x $k)) ".")
   (P "通过在CPS变换的结果上进行所谓的" (Em "管理归约") $->adm ", 可以避免这种冗长. 这些归约是β归约, 它们移除变换引入的"
      (Q "管理性可约式") ". 特别地, 每当" $a "是一个" (Em "原子") " (变量或值, 即常量或λ抽象) 时, 我们有"
      (MB (&->adm (Ap (@Lam $k (Ap $k $a)) (@Lam $x $e)) (Ap (@Lam $x $e) $a) (Subst $e $x $a))))
   (P "另一种做法是, 我们可以使用Danvy等人 (2007) 的" (Em "单趟") "CPS变换, 它产生不含管理性可约式的项. "
      "这个单趟变换由两个函数定义: 针对原子" $a "的" (Psi $a) ", 以及针对一般表达式" $e "的" (Cps1 $e $k)
      ", 其中" $k "是一个表示延续的原子. 我们用" $s "表示一个" (Q "严肃") "表达式, " (Em "即") "不是原子的表达式."
      (MB (Tab "right left"
               (list (Psi $c) (: $= $c))
               (list (Psi $x) (: $= $x))
               (list (Psi (Lam $x $e)) (: $= (Lam $x (Lam $k (Cps1 $e $k)))))
               (list (Cps1 $a $k) (: $= (Ap $k (Psi $a))))
               (list (Cps1 (Ap $a_1 $a_2) $k) (: $= (Ap (Psi $a_1) (Psi $a_2) $k)))
               (list (Cps1 (Ap $a_1 $s_2) $k) (: $= (Cps1 $s_2 (Lam $v_2 (Ap (Psi $a_1) $v_2 $k)))))
               (list (Cps1 (Ap $s_1 $a_2) $k) (: $= (Cps1 $s_1 (Lam $v_1 (Ap $v_1 (Psi $a_2) $k)))))
               (list (Cps1 (Ap $s_1 $s_2) $k)
                     (: $= (Cps1 $s_1 (Lam $v_1 (Cps1 $s_2 (Lam $v_2 (Ap $v_1 $v_2 $k)))))))
               (list (Cps1 (If $a $e_1 $e_2) $k) (: $= (If (Psi $a) (Cps1 $e_1 $k) (Cps1 $e_2 $k))))
               (list (Cps1 (If $s $e_1 $e_2) $k)
                     (: $= (Cps1 $s (Lam $v (If $v (Cps1 $e_1 $k) (Cps1 $e_2 $k))))))))
      "{译注: 原文" (Cps1 (Ap $a_1 $s_2) $k) "一行的右侧写作" (Ap (Psi $a_1) $v $k) ", 应为" $v_2 ", 应为笔误.}")
   (P (B "按值调用CPS变换的例子. ")
      "在下面的例子中, " $f ", " $g ", " $h ", " $x ", " $y "都是变量. 结果是在管理归约之后给出的, 如符号"
      $=adm "所示. 我们有:"
      (MB (&=adm (Cps (Ap $f (@Ap $g $x))) (Lam $k (Ap $g $x (@Lam $v (Ap $f $v $k)))))))
   (P "注意CPS变换是如何把求值顺序显式化的: 首先, 实参" (Ap $g $x) "被计算并绑定到变量" $v "; 然后, " $f
      "被应用于" $v ". 同样地,"
      (MB (&=adm (Cps (Ap $f (@If $y (Ap $g $x) (Ap $h $x))))
                 (Lam $k (Ap (@Lam $k^ (If $y (Ap $g $x $k^) (Ap $h $x $k^))) (@Lam $v (Ap $f $v $k)))))))
   (P "这里, 中间延续" (Lam $v (Ap $f $v $k)) "被绑定到变量" $k^ ", 并根据Boolean值" $y "用于对" $g "和" $h "的调用.")
   (P "举一个更现实的例子, 假设FUN语言扩展了递归函数定义, 写作" (Code "let rec") ". 下面是阶乘函数及其CPS变换:"
      (MB (Tab "left"
               (list (Cps (LetRec $fact (Lam $n (If (&= $n $0) $1 (&c* $n (app $fact (&- $n $1))))) $..h)))
               (list (Ind 1 $=adm (split2 $let $rec (&= $fact (: $lambda $n $. $lambda $k $.)))))
               (list (Ind 3 (If (&= $n $0) (Ap $k $1) (Ap $fact (@- $n $1) (@Lam $v (Ap $k (@c* $n $v))))))))))
   (P "注意, 与原函数不同, 变换后的函数是尾递归的: " :else "分支直接以实参" (&- $n $1)
      "和一个延续调用" $fact ", 该延续会先把结果乘以" $n ", 再把它传给原来的延续" $k ".")
   (P (B "按名调用的CPS变换. ")
      "作为按值调用的替代, 我们也可以用按名调用来求值FUN程序: 函数应用的实参" $e "不经求值就传给函数, 并绑定到函数参数"
      $x "; 只有当需要" $x "的值时, 实参" $e "才被求值; 此外, 求值不共享, 所以每次需要" $x "时都要重新求值" $e
      ". 求值策略的这一改变反映在按名调用的CPS变换" $N:script "中:"
      (MB (Tab "right left"
               (list (Cbn $c) (: $= (Lam $k (Ap $k $c))))
               (list (Cbn $x) (: $= $x))
               (list (Cbn (Lam $x $e)) (: $= (Lam $k (Ap $k (@Lam $x (Cbn $e))))))
               (list (Cbn (Ap $e_1 $e_2)) (: $= (Lam $k (Ap (Cbn $e_1) (@Lam $v_1 (Ap $v_1 (Cbn $e_2) $k))))))
               (list (Cbn (If $e_1 $e_2 $e_3))
                     (: $= (Lam $k (Ap (Cbn $e_1) (@Lam $v_1 (If $v_1 (Ap (Cbn $e_2) $k) (Ap (Cbn $e_3) $k)))))))))
      "{译注: 原文条件表达式一行的右侧写作" (Ap $e_1 $..h) ", 应为" (Ap (Cbn $e_1) $..h) ", 应为笔误.}")
   (P "这些情形与按值调用变换" $C:script "的类似, 只是变量和函数应用的情形不同. 对于函数应用" (Ap $e_1 $e_2)
      ", 实参" $e_2 "不被求值; 相反, 它的CPS变换结果" (Cbn $e_2) "被传给函数. 这推迟了" $e_2
      "的求值, 因为CPS变换结果是一个函数" (: $lambda $k $..h) ", 它要等待一个延续" $k "才继续进行" $e_2 "的求值.")
   (P "由于函数实参是作为CPS变换后的项传递的, 所有变量也都被绑定到CPS变换后的项. 因此, 变量" $x "的变换结果就是"
      $x ". 把这与按值调用的翻译相比较. 在按值调用中, 变量" $x "被绑定到一个值, 所以它的CPS变换结果"
      (Lam $k (Ap $k $x)) "接受一个延续" $k "并立即把它应用于值" $x ". 在按名调用中, 变量" $x
      "被绑定到一个CPS变换后的项, 所以它必须被应用于一个延续" $k "才能产生" $x "的值. 因此, " $x "的CPS翻译是"
      (Lam $k (Ap $x $k)) ", 它可以化简为" $x ".")
   (P (B "按名调用CPS变换的例子. ")
      "函数应用" (Ap $f $x) " (其中" $f "和" $x "是变量) 变成"
      (MB (&=adm (Cbn (Ap $f $x)) (Lam $k (Ap $f (@Lam $v (Ap $v $x $k)))))))
   (P "即使" $f "是一个变量, 它也表示一个任意的计算, 所以在" $v "可以被应用之前, 它必须先被求值为一个值" $v
      ". 实参" $x "被原样传递, 因为它已经是一个CPS变换后的项.")
   (P "考虑更复杂的应用" (Ap $f (@Ap $g $x)) ". 其CPS变换是"
      (MB (&=adm (Cbn (Ap $f (@Ap $g $x)))
                 (Lam $k (Ap $f (@Lam $v (Ap $v (@Lam $k^ (Ap $g (@Lam $v^ (Ap $v^ $x $k^)))) $k)))))))
   (P "同样, " $f "被应用于一个延续, 以取得它的值" $v ". 实参" (Ap $g $x) "以CPS变换后的形式, 不经求值地传给" $v ".")
   (H3. "CPS变换的语义性质" #:id "sec52")
   (P (B "CPS项的形状. ")
      "CPS变换产生的项具有一种特定的形状, 由下面的文法描述:"
      (CTable
       (Row "原子:" $a $::= (alt $x $c (Lam $v $b) (Lam $x (Lam $k $b))))
       (Row "函数体:" $b $::= (alt $a (Ap $a_1 $a_2) (Ap $a_1 $a_2 $a_3)))))
   (P "我们有单实参的函数 (延续) 或双实参的函数 (CPS变换后的函数), 它们的体由对一个或两个实参的函数应用构成. "
      "在这些应用中, 函数部分和实参部分都是" (Em "原子") ", " (Em "即") "变量, 常量或函数抽象.")
   (P "注意, 函数应用在CPS函数内部总是处于尾位置. (前提是我们把双实参应用" (Ap $a_1 $a_2 $a_3)
      "当作单个应用, 而不是两个curry化的应用" (Ap (@Ap $a_1 $a_2) $a_3) ".) "
      "因此, CPS变换后的项可以不使用调用栈来求值: 传给函数调用的延续扮演了基于栈的求值器中栈帧的角色.")
   (P "对于任何源项" $e ", CPS变换结果" (Cps $e) "和" (Cbn $e) "都是原子, 而它们对初始延续的应用"
      (Ap (Cps $e) (@Lam $x $x)) "和" (Ap (Cbn $e) (@Lam $x $x)) "都是函数体. 使用单趟的优化CPS变换时, 若"
      $k "是一个原子, 则" (Cps1 $e $k) "是一个函数体.")
   (P (B "对求值策略的无关性. ")
      "Plotkin (1975) 等人形式化地研究CPS变换的动机之一, 是把按名调用和按值调用这样的求值策略在变换后的项中显式化, "
      "而不是依赖操作语义来实现所需的求值策略. 事实上, 我们有如下结果, Plotkin (1975) 称之为无关性:")
   ((Theorem #:id "cps:indifference")
    (B "[无关性] ")
    "CPS变换后的程序在按名调用, 按值调用以及任何弱归约策略下的求值都完全相同.")
   (P "我们证明这一结果对任何封闭的函数体" $b "成立. 它具有形式" $a_1 "或" (Ap $a_1 $a_2) "或" (Ap $a_1 $a_2 $a_3)
      ", 其中各个" (_ $a $i) "是封闭的原子, " (Em "即") "值. 因此, 在各个" (_ $a $i)
      "中不能发生弱归约, 唯一能发生的归约位于" $b "的顶部:"
      (MB (Tab "right left"
               (list (Ap (@Lam $v $b^) $a_2) (: $-> (Subst $b^ $v $a_2)))
               (list (Ap (@Lam $x (Lam $k $b^)) $a_2 $a_3)
                     (: $-> (Ap (@Lam $k (Subst $b^ $x $a_2)) $a_3)
                        $-> (: $b^ (bra0 (&cm (&:= $x $a_2) (&:= $k $a_3)))))))))
   (P "由于实参是值, 这些beta归约在按名调用和按值调用中都是有效的. 由于原子在以原子代换变量之下是稳定的, 归约的结果是一个封闭的函数体.")
   (P "这表明对于一个封闭的函数体, 只可能有一个弱归约序列. 现在, 如果" $e "是一个封闭的源项, 那么它的CPS变换结果应用于初始延续, 即"
      (Ap (Cps $e) (@Lam $x $x)) "或" (Ap (Cbn $e) (@Lam $x $x)) ", 是一个封闭的函数体. 所期望的结果随之得出.")
   (P (B "语义保持. ")
      "Plotkin (1975) 的另一个重要结果是CPS变换保持程序的含义: 把表达式" $e "的按值调用CPS变换结果" (Cps $e)
      "应用于初始延续" (Lam $x $x) ", 与使用按值调用语义求值原表达式" $e "产生相同的结果. 这一结果对按名调用也成立.")
   ((Theorem #:id "cps:preservation")
    (B "[CPS变换保持语义] ")
    "对于所有的项" $e "和常量" $c ","
    (Ul (Li (&->v* $e $c) "当且仅当" (&->* (Ap (Cps $e) (@Lam $x $x)) $c))
        (Li (&->n* $e $c) "当且仅当" (&->* (Ap (Cbn $e) (@Lam $x $x)) $c))))
   (P "在上面的陈述中, " $->v "是按值调用归约, " (_ $-> $n) "是按名调用归约, 而" $-> "是没有固定策略的弱归约.")
   (P "我们首先概述Danvy等人 (2007) 的单趟优化按值调用CPS变换的语义保持证明, 它避免了管理归约带来的一些困难. "
      "我们首先证明源层面的按值调用归约可以被CPS变换结果的弱归约所模拟: 如果" (&->v $e $e^) ", 那么对于任何延续"
      $k ", 有" (&->+ (Cps1 $e $k) (Cps1 $e^ $k)) ". 这对头部归约" (&->v (Ap (@Lam $x $e) $v) (Subst $e $x $v))
      "成立, 因为"
      (MB (Tab "right left"
               (list (Cps1 (Ap (@Lam $x $e) $v) $k)
                     (: $= (Ap (@Lam $x (Lam $k^ (Cps1 $e $k^))) (Psi $v) $k)))
               (list $ (: $-> (Ap (@Lam $k^ (: (Cps1 $e $k^) (bra0 (&:= $x (Psi $v))))) $k)))
               (list $ (: $-> (: (Cps1 $e $k^) (bra0 (&cm (&:= $x (Psi $v)) (&:= $k^ $k))))
                          $= (Cps1 (Subst $e $x $v) $k))))))
   (P "这一结果通过对" $C "的结构进行归纳和情况分析, 推广到上下文下的归约" (&->v (Plug $C $e) (Plug $C $e^)) ".")
   (P "对于卡住的源项, " (Em "即") "不是值并且不能被归约的项, 例如" (Ap $c $v)
      " (一个常量被当作函数来应用), 类似的结果也成立: 如果" $e "卡住了, 那么" (Cps1 $e $k) "也卡住了.")
   (P "把这些放在一起, 我们有三种情形:"
      (Ol (Li "如果" (&->v* $e $v) "且" $v "是一个值, 那么" (&->* (Cps1 $e (Lam $x $x)) (Psi $v)) ";")
          (Li "如果" $e "发散 (无穷地归约), 那么" (Cps1 $e (Lam $x $x)) "发散;")
          (Li "如果" $e "出错 (归约到一个卡住的项), 那么" (Cps1 $e (Lam $x $x)) "出错.")))
   (P "性质 (1) 证明了" (&->v* $e $c) "推出" (&->* (Cps1 $e (Lam $x $x)) $c)
      ". 对于反方向的推出, 我们使用无关性定理: 如果" (Cps1 $e (Lam $x $x)) "归约到" $c
      ", 它就不能归约到任何其他值, 也不能发散或出错; 因此, 必然有" (&->v* $e $c) ", 否则 (1), (2) 或 (3) 之一就会为假.")
   (P "上面概述的证明并不直接适用于标准的按值调用CPS变换" (Cps $e) ", 因为一般而言, " (&->v $e $e^) "并不推出"
      (&->+ (Ap (Cps $e) $k) (Ap (Cps $e^) $k)) ". 为了绕过这个问题, Plotkin (1975) 定义了" (&: $e $k) ", 即"
      (Em "冒号翻译") ", 它是" (Ap (Cps $e) $k) "中某些精心选择的管理性可约式被归约之后的结果. 我们有"
      (&->* (Ap (Cps $e) $k) (&: $e $k)) ", 并且若" (&->v $e $e^) "则" (&->+ (&: $e $k) (&: $e^ $k))
      ". 利用这些性质, 我们可以证明上面性质 (1), (2) 和 (3) 的类似物, 从而得出结论.")
   (H3. "深入阅读" #:id "sec53")
   (P "Nielson和Nielson (2007) 的教科书很好地介绍了IMP这样的一阶语言的操作语义和指称语义. "
      "Winskel (1993) 的教科书走得更远, 包括为FUN这样的高阶语言给出指称语义所需的domain理论的要素.")
   (P "Reynolds (1993) 给出了延续概念的历史叙述, 表明它曾被多次发现, 既用于给出Algol 60的跳转的语义, 也作为函数式语言的一种实现技术.")
   (P "Friedman和Wand (2008) 的第5章和第6章很好地介绍了函数式语言中的延续以及CPS变换. "
      "Danvy和Filinski (1992) 深入研究了CPS变换.")
   (H2. "延续编程" #:id "ch:progr-cont")
   (P "延续传递风格 (CPS) 在" (Ref "ch:continuations")
      "中是作为一种语义工具引入的, CPS变换使函数式语言中的归约策略显式化. 在本章中, 我们将表明, "
      "CPS及其变体在函数式语言中也是一种有用的编程技术, 它让函数能够访问其调用的延续. "
      "这使得在任何函数式语言中都能把许多高级控制结构 (生成器, 协程, 回溯, 等等) 实现为库函数.")
   (H3. "以CPS编写函数" #:id "sec:writing-in-CPS")
   (P "CPS的决定性特征是, 函数不正常地返回其结果; 相反, 它们总是把结果传给作为额外实参给出的延续. "
      "例如, 考虑以标准的直接风格用OCaml写成的朴素阶乘函数:"
      (CodeB "let rec fact n =
  if n = 0 then 1 else n * fact (n-1)"))
   (P "在延续传递风格 (CPS) 中, 这个函数接受一个额外的实参" :k ", 即以计算结果来调用的延续:"
      (CodeB "let rec cps_fact n " (Red "k") " =
  if n = 0 then " (Red "k 1") " else cps_fact (n-1) (fun r -> " (Red "k (n * r)") ")"))
   (P "注意类型的变化: 直接风格的函数是" (&-> $intk $intk) ", 而CPS函数是"
      (: $forall $alpha $. (&-> $intk (@-> $intk $alpha) $alpha)) ". 这里, " $alpha
      "是延续最终结果的类型. 它由传给" :cps_fact "的延续决定.")
   (P "上面的函数" :cps_fact "可以通过把" (Ref "sec:CPS-transformation") "中的某个按值调用CPS变换应用于"
      (Code "fact") "的定义而机械地得到. 然而, CPS变换被设计为应用于整个程序, 而CPS编程往往是有选择地引入延续: "
      "不是针对所有函数, 而只针对那些能从CPS中受益的函数. 例如, 不必把" :cps_fact
      "的所有调用者都转换为CPS, 有些调用者可以保持直接风格, 调用" (Code "cps_fact n (fun r -> r)")
      "作为" (Code "fact n") "的等价物.")
   (P "为什么要以CPS编写函数? 一个原因是CPS中的递归函数在常数栈空间中运行: 所有递归调用都是尾调用. "
      "这并不意味着它们在常数空间中运行: 在直接风格中会被分配在栈上的活动记录, 在CPS中被 (以函数闭包的形式) 分配在堆上. "
      "对于人为限制栈大小的语言实现, 使用堆空间而不是栈空间仍然可能是有利的.")
   (P "但是以CPS编程的主要动机与这些实现上的考虑无关: 它是为了让CPS函数能够以除了用最终结果调用之外的方式来操纵它们的延续.")
   (H3. "迭代器" #:id "sec:cps-iterators")
   (P "考虑结点上带值的二叉树:"
      (CodeB "type 'a tree = Leaf | Node of 'a tree * 'a * 'a tree"))
   (P "下面是树上的一个内部迭代器 (按" (Ref "sec:iterators") "的术语):"
      (CodeB "let rec tree_iter (f: 'a -> unit) (t: 'a tree) =
  match t with
  | Leaf -> ()
  | Node(l, x, r) -> tree_iter f l; f x; tree_iter f r"))
   (P "我们用CPS重写它, 给" :tree_iter "和实参" :f "都加上延续实参:"
      (CodeB "let rec tree_iter (f: 'a -> (unit -> 'b) -> 'b)
                    (t: 'a tree) (k: unit -> 'b) =
  match t with
  | Leaf -> k ()
  | Node(l, x, r) ->
      tree_iter f l (fun () -> f x (fun () -> tree_iter f r k))"))
   (P "如上面的类型所示, 函数" :f "不仅以树的一个元素" :x "为实参, 还以一个延续为实参, 该延续刻画了对"
      :x "之后的树元素的遍历. 如果" :f "以标准的CPS编写, 它会对" :x "做些什么, 然后调用"
      :k ", 如"
      (CodeB "tree_iter (fun x k -> print_int x; k ()) some_tree (fun () -> ())"))
   (P "然而, " :f "可以以不同的方式使用" :k ". 例如, 它可以把" :k
      "存放在一个引用中供以后使用, 从而得到树上的一个Python风格的生成器 (命令式外部迭代器):"
      (CodeB "let tree_generator (t: 'a tree) : unit -> 'a =
  let rec next =
    ref (fun () ->
      tree_iter (fun x k -> " (Red "next := k") "; x)
                t
                (fun () -> raise StopIteration))
  in fun () -> !next ()"))
   (P "当" (Code "tree_generator t") "返回的生成函数第一次被调用时, " :tree_iter "开始遍历树, 在树的最左元素"
      :x "上调用" (Code "fun x k -> ...") ". 这个函数把遍历的延续存放在引用" :next "中, 然后把"
      :x "返回给调用者. 对生成函数的后续调用将从遍历停下的地方重新开始, 在中序遍历的下一个元素处停下并返回它.")
   (P "我们也可以从" :tree_iter "函数得到一个纯函数式的外部迭代器, 用按需计算的列表作为结果:"
      (CodeB "type 'a enum = Done | More of 'a * (unit -> 'a enum)

let tree_enumerator (t: 'a tree) : 'a enum =
  tree_iter (fun x k -> More(x, k)) t (fun () -> Done)"))
   (P "给定一棵非空树" :t ", 调用" (Code "tree_enumerator t") "返回" (Code "More(x, k)") ", 其中"
      :x "是" :t "的最左元素, 而把" :k "应用于" (Code "()") "会枚举" :t "的后续元素.")
   (H3. "异步与并发编程" #:id "sec:cps-async")
   (P "以CPS编写的计算可以在程序中的任何一点挂起自身, 方法是把延续存放在全局数据中并完全放弃控制. "
      "然后, 调度器或图形用户界面 (GUI) 这样的外部代理可以在时机到来时重新启动这个延续.")
   (P "考虑一个以CPS编写的GUI应用中的对话框:")
   dialog-box.svg
   (P (CodeB "dialog_box_yesno
  (sprintf \"%s already exist.\\nDo you want to replace it?\" filename)
  (function Yes -> ...
          | No  -> ...)"))
   (P "函数" (Code "dialog_box_yesno") "可以把给定的延续作为回调附加到" (Q "Yes") "和" (Q "No")
      "按钮上, 然后把控制交还给主事件循环. 这样, 在对话框显示期间, GUI仍然保持响应.")
   (P "推广这一模式, 我们可以很容易地为CPS计算实现协作式多线程. 挂起的线程表示为" (Code "unit -> unit")
      "延续, 并存放在一个名为" :ready "的全局队列中. " (Code "schedule") "函数重新启动这些挂起线程中的一个."
      (CodeB "let ready : (unit -> unit) Queue.t = Queue.create ()

let schedule () =
  match Queue.take_opt ready with
  | None -> ()
  | Some k -> k ()"))
   (P "这个线程库提供三个操作: " :yield ", 挂起调用它的线程并重新启动另一个线程; " :terminate
      ", 停止调用它的线程的执行, 但保持其他线程运行; 以及" (Code "spawn f") ", 在一个新线程中启动计算" (Code "f()") "."
      (CodeB "let yield (k: unit -> unit) = Queue.add k ready; schedule()
let terminate () = schedule ()
let spawn (f: unit -> unit) = Queue.add f ready"))
   (P "注意" :yield "以一个延续为实参, 这迫使调用者必须以CPS编写. 例如, 下面是一个进程, 它以给定的前缀打印从1到"
      :count "的整数, 每次打印后让出控制:"
      (CodeB "let process name count =
  let rec proc n =
    if n > count then terminate () else begin
      printf \"%s%d \" name n;
      yield (fun () -> proc (n + 1))
    end
  in proc 1"))
   (P "单独运行时, " (Code "process") "的行为是顺序的: " (Code "process \"A\" 5") "打印" (Code "A1 A2 A3 A4 A5")
      ". 当多个进程并发运行时, 它们在" :yield "点处交错执行. 例如,"
      (CodeB "spawn (fun () -> process \"A\" 5);
spawn (fun () -> process \"B\" 3);
process \"C\" 6")
      "打印" (Code "C1 A1 B1 C2 A2 B2 C3 A3 B3 C4 A4 C5 A5 C6") ".")
   (H3. "错误与异常" #:id "sec:cps-exceptions")
   (P "以CPS编写的函数可以接受多个延续, 而不只是一个. 每个延续对应于退出函数的一种不同方式, 这与Fortran 77子例程的多个返回点不无相似 (见"
      (Ref "sec:procedures-control-flow") "). 例如, 下面是一个带有两个延续的二次方程求解器, 一个用于有实数解的情形, 一个用于另一种情形:"
      (CodeB "let quadratic a b c k1 k2 =
  let d = b *. b -. 4. *. a *. c in
  if d &lt; 0.0 then k2 () else begin
    let d = sqrt d in
    let x1 = (-. b +. d) /. (2. *. a)
    and x2 = (-. b -. d) /. (2. *. a) in
    k1 x1 x2
  end"))
   (P "我们还选择把两个根" :x1 "和" :x2 "作为两个实参传给延续" :k1 ", 而不是作为一个序对"
      (Code "(x1, x2)") ", 以表明可以用这种方式返回多个结果. " :quadratic "的一个典型用法是:"
      (CodeB "quadratic a b c
  (fun x1 x2 -> printf \"Solutions: %g %g\\n\" x1 x2)
  (fun () -> printf \"No real solutions\\n\")"))
   (P "这种使用两个延续的技术, 一个用于成功情形, 一个用于失败情形, 可以通过CPS变换的一个称为" (Em "双管CPS变换")
      "的变体来实现结构化异常; 见" (Ref "sec:exceptions-ERS-CPS") ".")
   (H3. "回溯" #:id "sec:cps-backtracking")
   (P "与异常一样, Prolog风格的回溯也可以用两个延续来实现, 一个用于成功, 一个用于失败, 后者触发回溯到最后一个选择点. "
      "与异常的主要区别在于, 成功延续除了返回的值之外, 还以失败延续为实参.")
   (P "例如, 考虑正则表达式匹配. 一个正则表达式分析器是一个函数, 它接受一个单词" $w " (一个字符列表) 以及两个延续"
      (_ $k (It "succ")) "和" (_ $k (It "fail")) ". 如果" $w "可以分解为" (&= $w (: $w_1 $. $w_2)) ", 其中" $w_1
      "匹配该正则表达式, 那么" (_ $k (It "succ")) "被应用于" $w_2 " (输入的其余部分) 和" (_ $k (It "fail"))
      ". 否则, 调用" (_ $k (It "fail")) ". 这反映在下面的OCaml类型中:"
      (CodeB "type 'a parser = char list -> 'a success -> 'a failure -> 'a
and 'a success = char list -> 'a failure -> 'a
and 'a failure = unit -> 'a"))
   (P "下面是针对单个字符 (" (Code "char") "), 空单词 (" (Code "epsilon") ") 以及空语言 (" (Code "empty") ") 的分析器:"
      (CodeB "let char c : 'a parser = fun w succ fail ->
  match w with
  | c' :: w' when c' = c -> succ w' fail
  | _ -> fail ()

let epsilon : 'a parser = fun w succ fail -> succ w fail

let empty : 'a parser = fun w succ fail -> fail ()"))
   (P "下面是分析器组合子, 给定正则表达式" $r "和" $r^ "的分析器, 它们构造连接 ("
      (: $r $. $r^) "), 选择 (" (&\| $r $r^) ") 和重复 (" (^ $r $star) ") 的分析器:"
      (CodeB "let seq (r: 'a parser) (r': 'a parser) : 'a parser =
  fun w succ fail ->
    r w (fun w' fail' -> r' w' succ fail') fail

let alt (r: 'a parser) (r': 'a parser) : 'a parser =
  fun w succ fail ->
    r w succ (fun () -> r' w succ fail)

let rec star (r: 'a parser) : 'a parser =
  fun w succ fail ->
    r w (fun w' fail' ->
           if List.length w' &lt; List.length w
           then star r w' succ fail'
           else fail' ())
        (fun () -> succ w fail)"))
   (P "重复" (Code "star r") "总是成功: 要么通过匹配" :r "然后再次匹配" (Code "star r")
      ", 要么通过匹配空串. 然而, 在匹配" :r "时, 我们必须确保至少匹配了输入的一个字符, 因此有检查"
      (Code "List.length w' &lt; List.length w") ", 并在检查失败时回溯.")
   (P "上面" (Code "star r") "的实现遵循贪婪策略: 它尝试尽可能多次地匹配" :r ", 然后在失败时退回. 下面是"
      (Code "star r") "的另一种实现, 它遵循非贪婪策略, 尝试尽可能少次地匹配" :r "."
      (CodeB "let rec star (r: 'a parser) : 'a parser =
  fun w succ fail ->
  succ w (fun () ->
    r w (fun w' fail' ->
           if List.length w' &lt; List.length w
           then star r w' succ fail' else fail' ())
        fail)"))
   (P "为了判断一个单词是否匹配一个正则表达式, 我们以一个返回" :false
      "的失败延续, 以及一个在所有字符都已匹配时返回" :true "否则回溯的成功延续, 来调用它的分析器:"
      (CodeB "let matches w r =
  r w (fun w' fail -> if w' = [] then true else fail ())
      (fun () -> false)"))
   (P "作为一个需要回溯的例子, 考虑用单词" (&= $w (Tt "ab")) "去匹配" (@ (: $a:monospace $\| $a:monospace $. $b:monospace))
      ": 第一个选择" :a "产生一个部分匹配, 留下" :b "未匹配; 需要回溯来尝试第二个选择"
      (: $a:monospace $. $b:monospace) ", 它完全匹配" $w ".")
   (H3. "生成, 过滤与计数" #:id "sec:cps-counting")
   (P "以标准CPS编写的函数从不检查它作为实参接受的延续的结果: 该函数要么在尾位置调用延续, 要么把它包装在另一个延续中. "
      "这反映在函数的类型中, 它常常在延续的返回类型上是多态的, 如" (Ref "sec:writing-in-CPS") "中的"
      :cps_fact "例子.")
   (P "对于某些应用, 让函数使用其延续返回的值可能是有用的, 这可以看作延续对传给它的结果是否合适的一种反馈. 例如, 延续可以返回一个Boolean值, 其中"
      :true "表示" (Q "你给我的结果是正确的") ", 而" :false "表示" (Q "请给我另一个结果") ".")
   (P "下面是用这种风格重写的上述正则表达式匹配例子. 现在一个分析器只有一个类型为" (Code "char list -> bool")
      "的延续, 它以输入单词的其余部分 (未匹配的后缀) 为实参, 若这一剩余输入被识别则返回" :true ", 否则返回"
      :false ". 分析器本身在输入单词被完全匹配时返回" :true ", 否则返回" :false "."
      (CodeB "type parser = char list -> (char list -> bool) -> bool

let char c : parser = fun w k ->
  match w with
  | c' :: w' when c' = c -> k w'
  | _ -> false

let epsilon : parser = fun w k -> k w

let empty : parser = fun w k -> false

let seq (r: parser) (r': parser) : parser = fun w k ->
  r w (fun w' -> r' w' k)

let alt (r: parser) (r': parser) : parser = fun w k ->
  r w k || r' w k

let rec star (r: parser) : parser = fun w k ->
  r w (fun w' -> List.length w' &lt; List.length w &amp;&amp; star r w' k)
  || k w

let matches w (r: parser) : bool =
  r w (fun w' -> w' = [])"))
   (P "在" (Ref "sec:cps-backtracking") "的代码中, 回溯是通过调用" :fail "延续触发的; 在这里, 它是通过返回"
      :false "触发的. Boolean" (Q "或") " (" (Code "||") "运算符) 用于在第一个选择失败时尝试另一个选择.")
   (P "延续不必返回表示是否找到解的Boolean值, 也可以返回整数, 计算存在多少个解. 在这种风格中, "
      "基本函数枚举若干种可能性, 把它们传给延续, 并对返回的计数求和.")
   (P "例如, 下面是一个枚举Boolean值的函数, 以及另一个枚举" :lo "和" :hi "之间整数的函数:"
      (CodeB "let bool k = k false + k true

let rec int lo hi k =
  if lo &lt;= hi then k lo + int (lo + 1) hi k else 0"))
   (P "我们可以用" :int "生成器来枚举三个6面骰子的所有掷法, 并计算有多少种掷法的结果是16或以上. (答案是10.)"
      (CodeB "int 1 6 (fun d1 -> int 1 6 (fun d2 -> int 1 6 (fun d3 ->
   if d1 + d2 + d3 >= 16 then 1 else 0)))"))
   (P "举一个更有趣的例子, 我们可以枚举所有高度为" :h "的AVL平衡二叉树, 用延续" :k "来度量它们:"
      (CodeB "let rec avltree h k =
  if h &lt; 0 then 0
  else if h = 0 then k Leaf
  else avltree2 (h-1) (h-1) k
       + avltree2 (h-2) (h-1) k
       + avltree2 (h-1) (h-2) k
and avltree2 hl hr k =
  avltree hl (fun l -> avltree hr (fun r -> k (Node(l, 0, r))))"))
   (P "在AVL树中, 一个结点的两棵子树的高度之差至多为一. 因此, 如果一棵树的高度为" $h ", 那么它的两棵子树的高度为"
      (&- $h $1) ", " (&- $h $1) "或" (&- $h $1) ", " (&- $h $2) "或" (&- $h $2) ", " (&- $h $1)
      ". 辅助函数" (Code "avltree2") "生成值为0且子树高度分别为" (Code "hl") "和" (Code "hr")
      "的结点 (非空树). 通过求值" (Code "avltree 4 (fun _ -> 1)") ", 我们得知高度为4的AVL树有315棵.")
   (P "最后, 延续不必返回整数的解计数, 也可以返回表示为" $01 "范围内浮点数的概率. 于是, 延续" :k
      "扮演了函数所枚举的不同可能性的测度的角色. 例如, 下面是使用测度而不是计数的, 针对Boolean值以及["
      :lo ", " :hi "]范围内整数的枚举器:"
      (CodeB "let bool k = 0.5 *. (k false +. k true)

let int lo hi k =
  let rec sum i = if i &lt;= hi then k i +. sum (i + 1) else 0.0
  in sum lo /. float (hi - lo + 1)"))
   (P "然后, 我们可以如下计算三个6面骰子恰好掷出15点的概率. (答案约为4.6%.)"
      (CodeB "int 1 6 (fun d1 -> int 1 6 (fun d2 -> int 1 6 (fun d3 ->
   if d1 + d2 + d3 = 15 then 1.0 else 0.0)))"))
   (H3. "深入阅读" #:id "sec61")
   (P "Friedman和Wand (2008) 的第5章和第6章展示了延续编程的其他例子, 特别是用于为具有异常或并发的语言编写解释器.")
   (P "CPS也可以用作函数式语言优化编译器中的中间表示, 如RABBIT (Steele, 1978) 和SML/NJ (Appel, 1992) 编译器. "
      "Kennedy (2007) 讨论了在基于CPS的中间表示上易于进行的高级编译器优化.")
   (H2. "控制算子" #:id "ch:control-operators")
   (P "控制算子是某些函数式语言提供的语言构造, 它们允许表达式捕获自己的延续, 把它们作为第一级值来操纵, 并在以后重新启动它们.")
   (P "控制算子使得把高级控制结构 (异常, 回溯, 协作式线程, 等等) 编写为库函数成为可能, 这些库函数可以在以直接风格编写的程序中使用. "
      "有了控制算子, 就无需像" (Ref "ch:progr-cont") "中那样把程序重写为延续传递风格, 才能使用这些用户定义的高级控制结构.")
   (H3. "Landin的J算子" #:id "sec:Landin-J")
   (P "第一个发表的控制算子出现在Landin (1965) 的工作中, 该工作通过翻译到他的ISWIM语言来给出Algol 60的语义.")
   (P "ISWIM是所有现代严格函数式语言 (Scheme, Common Lisp, SML, OCaml, 等等) 的先驱. "
      "它基于按值调用的lambda演算, 并扩展了原始数据类型和运算. 与lambda演算一样, 而与早期的Lisp系统不同, "
      "ISWIM保证函数抽象中自由变量的静态作用域. ISWIM的语义以操作的风格定义, 使用一个称为SECD的抽象机 (Landin, 1966). "
      "SECD是第一个使用函数闭包来表示具有自由变量静态作用域的第一级函数的函数式语言实现.")
   (P "Landin (1965) 概述了通过把Algol 60翻译到带有某些扩展的ISWIM来解释Algol 60. "
      "为了处理在多个函数环境之间共享的可变变量, Landin加入了ML风格的引用. 为了处理非局部的" :goto
      "跳转, 他加入了一个名为" :J " (取自" (Q "jump") ") 的控制算子.")
   (P :J "算子可以被看作C或Java等语言中" :return "语句的推广. 对"
      (Ap $J (@Lam $x $e) $v) "的求值计算" (Ap (@Lam $x $e) $v)
      "的值, 并把它直接返回给当前函数的调用者, 跳过当前函数体中仍需进行的计算. 例如, 考虑:"
      (MB (Let $f (Lam $n (&+ $n (Ap $J (@Lam $x (&c* $x $2)) $3))) (Ap $f $4))))
   (P "对" (Ap $J (@Lam $x (&c* $x $2)) $3) "求值将返回值" (&= $6 (&c* $3 $2)) "作为"
      (Ap $f $4) "的结果, 而忽略" (&+ $n $..h) "的计算. Thielecke (1998) 把" $J
      "算子描述为修改它作为实参接受的函数 (这里是" (Lam $x (&c* $x $2))
      "), 使得修改后的函数不再返回到它被调用的点, 而是返回到外围函数 (这里是" (: $lambda $n $..h) ") 被调用的点.")
   (P "作为特例, " (Ap $J (@Lam $x $x) $v) "的行为类似于C或Java中的" (Code "return " (I "v"))
      ". 例如, 下面是返回整数" :n "的绝对值的一种绕弯子的方式:"
      (MB (Lam $n (&- (@If (&>= $n $0) (Ap $J (@Lam $x $x) $n) $n)))))
   (P "这在ISWIM中等价于下面的C代码:"
      (CodeB "int abs(int x) {
    if (x >= 0) return x;
    return -x;
}"))
   (P :J "算子可以用来编码Algol风格的标签和" :goto "语句."
      (MB (Tab "right center left"
               (list (split2 $begin (&\; $s_1 (&: $L $s_2)) $end) $~>
                     (Ap (@Lam $z (LetRec $L (Ap $J (@Lam $z $s_2)) (&\; $s_1 (Ap $L (@ $))))) (@ $)))
               (list (Ap $goto $L) $~> (Ap $L (@ $))))))
   (P "标签" $L "变成一个" (&-> $unitk $unitk) "的函数, 它跳出定义" $L "的块. 定义标签" $L "的块变成一个"
      (&-> $unitk $unitk) "的函数, 它立即被应用于单位值, 并把" $L "绑定到一个执行带标签语句" $s_2
      "并退出该函数的函数. " $L "的绑定是递归的, 以便" $s_2 "可以跳转到" $L ".")
   (P "把这种对" :goto "跳转的翻译与" (Ref "sec:continuations-densem")
      "中描述的基于延续的指称语义相比较. 在这两种情形中, 标签都被解释为一个函数, 它执行带标签的语句并退出定义该标签的块. "
      "得益于控制算子" :J ", 延续在这种翻译中保持隐式, 而在指称语义中它们被显式化, 作为指称函数的额外参数.")
   (H3. "以当前延续调用 (callcc)" #:id "sec:control-callcc")
   (P "最著名的控制算子是Scheme语言中的" (Q "call-with-current-continuation") ", 常缩写为" :call/cc "或"
      :callcc ". 它允许一个表达式以函数的形式捕获它自己的延续. 这个算子以各种名字出现在文献中: Reynolds (1998) "
      "(最初发表于1972年) 中的" (Code "escape") ", Sussman和Steele (1975) 中的" :catch "和" :throw
      ", 以及大约1982年Scheme语言中的" :call-with-current-continuation ".")
   (P "表达式" (app $callcc (Lam $k $e)) "按如下方式求值:"
      (Ul (Li "这个表达式的延续被具体化为一个第一级值.")
          (Li "这个延续作为实参传给" (Lam $k $e) ", 把" $k "绑定到这个延续并求值表达式" $e ".")
          (Li "如果" $e "的求值没有调用" $k ", 那么" $e "的值作为整个" (app $callcc (Lam $k $e)) "表达式的值返回.")
          (Li "如果在" $e "的求值期间或之后的任何时候, " $k "以值" $v "被调用 (写作" (Ap $throw* $k $v)
              "), 那么求值就像" (app $callcc (Lam $k $e)) "返回了值" $v "那样继续: " :callcc
              "表达式的延续被重新安装, 并以" $v "作为该表达式的值恢复执行.")))
   (P "上面这种延续是抽象值, 需要" :throw "算子来调用它们的表述, 是ML风格语言中所用的. 在Scheme中, 没有"
      :throw "算子: 延续就是函数, 只需应用它们即可调用.")
   (P "例如, 下面是" (Ref "sec:Landin-J") "中提到的计算整数" :n "绝对值的绕弯子的方式, 用" :callcc
      "和" :throw "写成:"
      (CodeB "let abs n =
  callcc (fun k -> - (if n >= 0 then throw k n else n))"))
   (P "如果" :n "是非负的, " (Code "throw k n") "构造直接从" (Code "abs") "返回" :n ", 跳过"
      (Q "取相反数") "运算.")
   (P "下面是一个更有趣的例子. 假设我们有一个二叉树等数据结构上的命令式内部迭代器:"
      (MB (&: (Tt "tree_iter") (Fa $alpha (&-> (@-> $alpha $unitk) (Ap $alpha (Tt "tree")) $unitk)))))
   (P "使用" :callcc ", 我们可以用这个迭代器来遍历一棵树, 一旦找到满足谓词" :pred
      "的元素就停下, 并返回找到的元素:"
      (CodeB "let tree_search (pred: 'a -> bool) (t: 'a tree) : 'a option =
  callcc (fun k ->
    tree_iter (fun x -> if pred x then throw k (Some x)) t;
    None)"))
   (P "由" :callcc "捕获并绑定到" :k "的延续是对" :tree_search "的调用的延续. 如果树"
      :t "中没有元素满足" :pred ", 遍历" :tree_iter "正常终止, 并把" :None
      "返回给调用者. 另一方面, 如果遍历碰到一个使得" (Code "pred x") "为" :true "的元素" :x
      ", 延续" :k "就以" (Code "Some x") "为实参被调用, 中止遍历, 并把" (Code "Some x") "作为"
      (Code "tree_search pred t") "的值返回.")
   (P "使用异常也可以达到同样的效果:"
      (CodeB "let tree_search (type a) (pred: a -> bool) (t: a tree) : a option =
  let exception Found of a in
  try
    tree_iter (fun x -> if pred x then raise (Found x)) t;
    None
  with Found x -> Some x"))
   (P "与异常不同, " :callcc "还提供了挂起一个计算并在以后重新启动它的能力. 让我们添加第二个" :callcc
      ", 它在我们产生" (Code "Some x") "结果的那一点捕获遍历的延续:"
      (CodeB "let tree_search (pred: 'a -> bool) (t: 'a tree)
                : ('a * unit cont) option =
  callcc (fun k ->
    tree_iter
      (fun x ->
        if pred x then callcc (fun k' -> throw k (Some(x, k'))))
      t;
    None)"))
   (P "现在, " :tree_search "的调用者不仅收到第一个满足" :pred "的元素" :x
      ", 还收到一个延续" (Code "k'") ", 调用它会从遍历停下的地方重新开始, 使得" :tree_search
      "再次返回, 带着树中下一个满足" :pred "的元素. 例如:"
      (CodeB "match tree_search pred t with
| None -> printf \"Done\\n\"
| Some(x, k') -> printf \"Found %d\\n\" x; throw k' ()"))
   (P "尽管没有递归, 这段代码会逐个打印" :t "中所有满足" :pred "的元素, 然后打印" (Q :Done)
      ". 每次找到一个元素" :x ", 它就被打印出来, 然后调用延续" (Code "k'") ", 以"
      (Code "tree_search pred t") "的下一个结果重新开始这个" :match ". 只有当" :tree_search
      "返回" :None "时, " :match "才终止.")
   (H3. "用callcc实现控制结构" #:id "sec:control-callcc-examples")
   (P "我们现在展示三个可以用" :callcc "定义为库的控制结构的例子: 异常, 协作式线程, 以及通过回溯实现的非确定性.")
   (P (B "异常. ")
      "异常处理器可以表示为期待一个异常描述符的延续. (在OCaml中, 异常描述符的类型是" :exn ", 我们把期待类型为"
      :exn "的值的延续的类型写作" (Code "exn cont") ".) 我们在一个全局变量中维护一个活动处理器的栈:"
      (CodeB "let handlers : exn cont Stack.t = Stack.create()"))
   (P "为了抛出一个异常, 我们从这个栈中弹出一个处理器, 并以给定的异常值重新启动它:"
      (CodeB "let raise exn =
  if Stack.is_empty handlers then fatal_error \"unhandled exception\";
  throw (Stack.pop handlers) exn"))
   (P "下面的" (Code "trywith body handler") "等价于OCaml中的" (Code "try body() with exn -> handler exn")
      ": 它求值" (Code "body()") ", 捕获在这次求值期间抛出的异常, 并把它们传给" :handler "."
      (CodeB "let trywith body handler =
  callcc (fun k1 ->
    handler (
      callcc (fun k2 ->
        Stack.push k2 handlers;
        let res = body() in
        ignore (Stack.pop handlers);
        throw k1 res)))"))
   (P "这里捕获了两个延续: " :k1 "用于在" (Code "body()") "正常终止时返回其值, " :k2 "用于把一个异常值传给"
      :handler ". 后一个延续" :k2 "在" (Code "body()") "求值期间被压入处理器栈. 注意, 如果"
      (Code "body()") "正常返回, " :handler "不会被调用, 因为" (Code "throw k1 res") "跳过了" :handler
      "的应用; 只有当延续" :k2 "被抛出时, " (Em "即") "抛出一个异常时, 它才会被调用.")
   (P (B "协作式多线程. ")
      "下面的协作式线程实现类似于" (Ref "sec:cps-async") "中的实现, 关键的区别在于" :yield "使用"
      :callcc "来取得它的延续, 而不是把那个延续作为显式实参接受."
      (CodeB "let ready : (unit -> unit) Queue.t = Queue.create ()
let schedule () =
  match Queue.take_opt ready with
  | None -> ()
  | Some k -> k ()
let yield () =
  callcc (fun k ->
    Queue.add (fun () -> throw k ()) ready;
    schedule())
let terminate () = schedule ()
let spawn (f: unit -> unit) = Queue.add f ready"))
   (P "因此, " :yield "的调用者无需以CPS编写: 它们以直接风格编写, 是普通的命令式计算. 例如, 下面是一个进程, 它以给定的前缀打印从1到"
      :count "的整数, 每次打印后让出控制:"
      (CodeB "let process name count =
  for n = 1 to count do
    printf \"%s%d \" name n;
    yield ()
  done;
  terminate ()"))
   (P "我们仍然可以交错执行多个这样的进程:"
      (CodeB "spawn (fun () -> process \"A\" 5);
spawn (fun () -> process \"B\" 3);
process \"C\" 6")
      "这会打印" (Code "C1 A1 B1 C2 A2 B2 C3 A3 B3 C4 A4 C5 A5 C6") ".")
   (P (B "选择点与回溯. ")
      "Prolog风格的解搜索可以呈现为一个非确定性的函数式程序: " (Code "choice")
      "在若干种可能性中选择一种, 使得之后的断言都得到满足. 下面是一个例子 (由Matt Might提供): 找一个边长"
      :a ", " :b ", " :c "都是整数的直角三角形."
      (CodeB "let a = choose [1;2;3;4;5;6;7] in
let b = choose [1;2;3;4;5;6;7] in
let c = choose [1;2;3;4;5;6;7] in
(* Make sure that it is a right triangle *)
assert_ (c * c = a * a + b * b);
(* Force side a to be the shortest side *)
assert_ (a &lt; b);
(* Print the solution found *)
printf \"%d %d %d\\n\" a b c"))
   (P "这可以用回溯来实现: 一个失败的" :assert_ "回溯到最后一个" :choose
      "点, 使它从程序员提供的候选列表中取出下一个值, 并重新执行后续的计算. 如果列表已经用尽, 执行就回溯到前一个"
      :choose "点. 我们维护一个回溯点的栈, 回溯点表示为期待单位值的延续:"
      (CodeB "let backtrack : unit cont Stack.t = Stack.create()
let fail () =
  throw (Stack.top backtrack) ()
let assert_ b =
  if not b then fail ()"))
   (P :fail "函数跳转到最后一个回溯点. 与异常的" :raise "函数不同, " :fail
      "不会把回溯点从栈中移除, 因为将来还可能再次回溯到它. 断言检查 (" :assert_ "函数) 只是在Boolean条件为假时失败."
      (CodeB "let choose_aux l =
  callcc (fun k -> Stack.push k backtrack);
  match !l with
  | [] -> ignore (Stack.pop backtrack); fail ()
  | hd :: tl -> l := tl; hd
let choose (l: 'a list) : 'a = choose_aux (ref l)"))
   (P :choose "函数使用" :callcc "捕获一个延续并把它压入回溯栈. 这个延续分支到上面所示的" :match
      "构造, 后者返回列表引用" :l "中下一个可能的值, 并把它从列表中移除. 如果" :l "为空, "
      :choose "就把它的延续从回溯栈中移除并调用" :fail ", 使得回溯到前一个选择点. 最终效果是, "
      (Code "choose l") "枚举" :l "的元素, 并把它们逐个返回给调用者.")
   (H3. "callcc的语义" #:id "sec:control-semantics-callcc")
   (P (B "CPS变换. ")
      "为" :callcc "给出语义的一种方式是进行CPS变换, 使延续在变换后的程序中显式化. 我们从"
      (Ref "sec:CPS-transformation") "中的按值调用CPS变换开始:"
      (MB (Tab "right left"
               (list (Cps $c) (: $= (Lam $k (Ap $k $c))))
               (list (Cps $x) (: $= (Lam $k (Ap $k $x))))
               (list (Cps (Lam $x $e)) (: $= (Lam $k (Ap $k (@Lam $x (Cps $e))))))
               (list (Cps (Ap $e_1 $e_2))
                     (: $= (Lam $k (Ap (Cps $e_1) (@Lam $v_1 (Ap (Cps $e_2) (@Lam $v_2 (Ap $v_1 $v_2 $k))))))))
               (list (Cps (If $e_1 $e_2 $e_3))
                     (: $= (Lam $k (Ap (Cps $e_1) (@Lam $v_1 (If $v_1 (Ap (Cps $e_2) $k) (Ap (Cps $e_3) $k)))))))))
      "并把它扩展如下, 以处理" :callcc "和" :throw ":"
      (MB (Tab "right left"
               (list (Cps (Ap $callcc $e)) (: $= (Lam $k (Ap (Cps $e) (@Lam $f (Ap $f $k $k))))))
               (list (Cps (Ap $throw* $e_1 $e_2))
                     (: $= (Lam $k (Ap (Cps $e_1) (@Lam $k_1 (Ap (Cps $e_2) (@Lam $v_2 (Ap $k_1 $v_2)))))))))))
   (P "对于" (Ap $callcc $e) ", 延续" $k "被" (Em "复制") ": 它一次用作" $f " (即" $e "的值) 的实参, 一次用作把" $f "应用于" $k
      "的延续. {译注: 原文的公式写作" (Lam $k (Ap (Cps $e) $k $k)) ", 这是错的: " (Ap (Cps $e) $k) "会把" $e "的值" $f
      "交给" $k ", 得到的是" (Ap $k $f $k) "而不是" (Ap $f $k $k) ". 正确的规则应先用延续" (Lam $f (Ap $f $k $k))
      "取得" $e "的值, 这里已改正. 下面" :yield "的CPS结果也只有按正确的规则才能得到.} 对于" (Ap $throw* $e_1 $e_2)
      ", 延续" $k "被" (Em "丢弃") ": 执行以求值" $e_1 "得到的延续" $k_1
      "继续. 这与其他语言构造 (变量, 抽象, 应用) 形成对比, 它们的CPS变换" (Em "线性地") "使用延续: 每个" $k "参数恰好被使用一次.")
   (P "例如, 考虑" (Ref "sec:control-callcc-examples") "中协作式多线程库的函数" :yield ":"
      (CodeB "let yield () =
  callcc (fun k ->
    Queue.add (fun () -> throw k ()) ready;
    schedule())"))
   (P "经过CPS变换并化简管理性可约式之后, 我们得到"
      (CodeB "let yield () k =
  Queue.add (fun () k' -> k ()) ready
    (fun () -> schedule () k)"))
   (P "函数" :yield "现在把它的延续作为显式参数" :k "接受. 被压入" :ready "队列的函数重新启动"
      :k ", 而忽略它自己的延续参数" (Code "k'") ".")
   (P (B "归约语义. ")
      :callcc "的语义也可以用操作的风格来定义, 如" (Ref "sec:fun-red-ctx") "中那样使用上下文下的归约.")
   (P "延续与归约上下文密切相关: 如果程序" $p "可以分解为" (&= $p (Plug $C $e)) ", 其中" $C "是一个归约上下文, 而" $e
      "可以由一条头部归约规则归约, 那么" $e "在" $p "中的延续恰好是" (Lam $x (Plug $C $x)) " (其中" $x "是一个未被" $C
      "绑定的变量), " (Em "即") "被具体化为函数的上下文" $C ". 因此, 我们有如下针对" :callcc "和"
      :throw "的归约规则:"
      (MB (Tab "right left"
               (list (Plug $C (Ap $callcc (@Lam $k $e)))
                     (: $-> (Plug $C (Ap (@Lam $k $e) (@Lam $x (Plug $C $x))))))
               (list (Plug $C (Ap $throw* (@Lam $x (Plug $C^ $x)) $v))
                     (: $-> (Ap (@Lam $x (Plug $C^ $x)) $v))))))
   (P "这两条规则不是头部归约" $->eps ": 它们应用于整个程序, 而不是在上下文之下.")
   (P "注意" :callcc "规则是如何复制上下文" $C "的: 一次用作" (Lam $k $e) "的实参, 一次用作"
      (Ap (@Lam $k $e) (@Lam $x (Plug $C $x))) "的上下文. 同样, " :throw "规则完全丢弃了上下文" $C
      ", 把应用" (Ap (@Lam $x (Plug $C^ $x)) $v) "带到程序的顶层. {译注: 原文的" :throw "规则把被具体化的延续写作"
      (Lam $x $k) ", 意义不明. 被抛向的延续是由" :callcc "具体化的某个上下文" (Lam $x (Plug $C^ $x))
      ", 下面的例子用的也正是这种形式, 这里已改正.}")
   (P "例如, 考虑程序"
      (MB (&= $p (&c* $2 (Ap $callcc (@Lam $k (&+ $1 (Ap $throw* $k $0)))))))
      "使用上下文" (&= $C (&c* $2 $hole)) "下的" :callcc "规则, 它归约如下:"
      (MB (Tab "right left"
               (list $p (: $-> (&c* $2 (Ap (@Lam $k (&+ $1 (Ap $throw* $k $0))) (@Lam $x (&c* $2 $x))))))
               (list $ (: $-> (&c* $2 (@+ $1 (Ap $throw* (@Lam $x (&c* $2 $x)) $0))))))))
   (P "这时, 我们使用上下文" (&= $C (&c* $2 (@+ $1 $hole))) "下的" :throw "规则, 得到"
      (MB (: $-> (Ap (@Lam $x (&c* $2 $x)) $0) $-> (&c* $2 $0) $-> $0)))
   (H3. "定界延续" #:id "sec:control-delimited")
   (P "由" :callcc "捕获的延续是" (Em "无界的") ": 它们一直延伸到程序执行的结束. "
      "调用这样的延续永远不会返回值, 就像抛出异常永远不会返回值一样.")
   (P "对于延续的某些应用, 例如" (Ref "sec:cps-counting") "中" (Q "生成, 过滤与计数") "的例子, 必须使用"
      (Em "定界的") "延续. 定界延续在被调用时会返回一个值, 就像普通函数一样. 此外, 它表示的是从当前点" $A
      "到程序执行中之后的某一点" $B "的计算, 而不是到程序执行结束的计算. 点" $B "在文献中被称为" (Q "提示符")
      ", 并且提供了一个特殊的构造" :delim "用于在一个表达式求值期间" (Q "设置提示符") ".")
   (P "换言之, 正如表达式" $e "的无界延续是函数"
      (MB (&\|-> (Txt $e "的值") (Mtext "整个程序的值")))
      $e "的定界延续是函数"
      (MB (&\|-> (Txt $e "的值") (Txt "外围" $delim "表达式的值"))))
   (P "人们已经提出了许多处理定界的, 可组合的延续的控制算子, 例如Felleisen (1988) 的" :control "/"
      :prompt ", Danvy和Filinski (1990) 的" :shift "/" :reset
      ", 以及" (Ref "ch:using-effects") "中描述的效应处理器. 这些方法提供两个用于定界和捕获延续的算子, 下面我们记作" :delim "和"
      :capture "."
      (Ul (Li (Ap $delim $e_0) "的求值与" $e_0 "一样, 只是把" $e_0 "求值的结束记录为当前的提示符.")
          (Li (Ap $capture (@Lam $k $e)) "捕获从" (Ap $capture (@Lam $k $e))
              "求值的结束到当前提示符, " (Em "即") "由" :delim
              "标记的最近的程序点, 的那段延续. 这个定界延续可以看作函数"
              (MB (&-> (Txt (Ap $capture (@Lam $k $e)) "的值") (Txt "外围" (Ap $delim $e_0) "的值")))
              "这个延续作为实参传给" (Lam $k $e) ", 使它在" $e "的求值期间被绑定到" $k ".")
          (Li $e "的值成为外围" (Ap $delim $e_0) "构造的值.")))
   (P "作为一个人为的例子, 考虑程序"
      (MB (&= $p (&c* $2 (Ap $delim (@+ $1 (Ap $capture (@Lam $k (Ap $k (@Ap $k $0)))))))))
      "被捕获的延续" $k "是" (Lam $x (&+ $1 $x)) ". 它表示一旦我们得到" (Ap $capture (@ $..h)) "的值" $x
      ", 为产生" (Ap $delim (@ $..h)) "的实参的值仍需进行的计算. 然后, " (Ap $k (@Ap $k $0))
      "被求值, 得到值2. 这个值作为" (Ap $delim (@ $..h)) "的结果直接返回. 因此, 整个程序求值为"
      (&= (&c* $2 $2) $4) ". 更具体地说, 我们有如下的归约序列:"
      (MB (Tab "right left"
               (list $p (: $-> (&c* $2 (Ap $delim (@Ap (@Lam $k (Ap $k (@Ap $k $0))) (@Lam $x (&+ $1 $x)))))))
               (list $ (: $-> (&c* $2 (Ap $delim (@Ap (@Lam $x (&+ $1 $x)) (@Ap (@Lam $x (&+ $1 $x)) $0))))))
               (list $ (: $->+ (&c* $2 (Ap $delim $2)) $-> (&c* $2 $2) $-> $4)))))
   (P "上面概述的" :capture "的语义是Felleisen (1988) 的" :control
      "算子的语义. 正如下一节所讨论的, 人们还提出了其他语义.")
   (P "另一些方案支持多个提示符, " :delim "和" :capture "以一个提示符标识符为实参, 使得" :capture
      "可以在多个提示符中选择一个来界定所捕获的延续. Gunter等人 (1995) 的" (Code "cupto") "方案以及Kiselyov (2012) 的OCaml扩展"
      :delimcc "就是如此. {译注: 原文此处写作" (Code "delim/cc") ", 而" (Ref "sec71") "中写作"
      :delimcc ", 后者是该库的名字.}")
   (H3. "定界延续算子的语义" #:id "sec:control-delimited-semantics")
   (P "正如无界的, 整个程序的延续与归约上下文密切对应, 定界延续与不含定界符的归约子上下文密切对应. 考虑下面两种归约上下文的文法:"
      (CTable
       (Row "完全归约上下文:" $C $::= (alt $hole (Ap $C $e) (Ap $v $C) (If $C $e_1 $e_2) (RedM (Ap $delim $C))))
       (Row "无定界符的归约上下文:" $D $::= (alt $hole (Ap $D $e) (Ap $v $D) (If $D $e_1 $e_2)))))
   (P "如果我们可以把整个程序" $p "分解为" (&= $p (Plug $C (Ap $delim (Plug $D $e)))) ", 其中" $e
      "是一个可以被头部归约的表达式, 我们就找到了" $e "的定界延续: 它是" (Lam $x (Plug $D $x)) ", 也就是子上下文" $D
      "的具体化. " $D "不包含" :delim "构造这一事实保证了这个定界延续止于最近的外围" :delim ".")
   (P "这一讨论提示了" :delim "的两条头部归约规则:"
      (MB (Tab "right left"
               (list (Ap $delim $v) (: $->eps $v))
               (list (Ap $delim (@Plug $D (Ap $capture (@Lam $k $e))))
                     (: $->eps $..h (Side "(可能有若干种变体, 见下文)"))))))
   (P "虽然第二条规则涉及一个子上下文" $D ", 但这两条规则都是头部归约规则: 它们可以在任何求值上下文" $C "之下应用.")
   (P "第一条规则" (&->eps (Ap $delim $v) $v) "是显然的: 当" :delim
      "的实参已被完全求值, 不会再捕获任何延续时, 就可以删去" :delim ". 第二条规则定义了" :capture
      "的语义, 它有四种不同的形式, 反映了文献中研究过的四种不同的定界控制算子:"
      (let ((lhs (Ap $delim (@Plug $D (Ap $capture (@Lam $k $e))))))
        (MB (Tab "right left left"
                 (list lhs (: $->eps (Ap (RedM $delim) (@Ap (@Lam $k $e) (@Lam $x (Plug $D $x)))))
                       (Lbl "control"))
                 (list lhs (: $->eps (Ap (RedM $delim) (@Ap (@Lam $k $e) (@Lam $x (Ap (RedM $delim) (Plug $D $x))))))
                       (Lbl "shift"))
                 (list lhs (: $->eps (Ap (@Lam $k $e) (@Lam $x (Plug $D $x))))
                       (Lbl "control0"))
                 (list lhs (: $->eps (Ap (@Lam $k $e) (@Lam $x (Ap (RedM $delim) (Plug $D $x)))))
                       (Lbl "shift0"))))))
   (P "这些规则在两个方面有所不同, 上面用红色突出显示: 原来外围的" :delim "是被保留 (" :control ", "
      :shift ") 还是被移除 (" :control0 ", " :shift0 "); 以及被捕获的延续是否被包在一个"
      :delim "中 (" :shift ", " :shift0 ") 或者不被包住 (" :control ", "
      :control0 "). 如果" :capture "的体" $e "包含其他" :capture
      "操作, 第一个选择就很重要. 如果被捕获的延续包含其他" :capture "操作, 第二个选择就很重要.")
   (P "特别地, Felleisen (1988) 的" :control "算子保留包围" :capture "的" :delim
      ", 但不在被捕获的延续周围添加定界符. 这就是" (Ref "sec:control-delimited") "中那个人为例子所用的语义.")
   (P "与之相对, Danvy和Filinski (1990) 的" :shift "算子不仅保留包围" :capture "的" :delim
      ", 还在被捕获的延续周围包上一个新的" :delim ". 这强制实施了一种定界符的静态作用域, 并允许对" :shift
      "算子进行细粒度的静态类型检查 (见" (Ref "sec:types-simple") ").")
   (P (Q "零") "形式 (" :shift0 ", " :control0
      ") 对编程来说不那么方便, 但更适合作为形式化研究或低层实现的基本构件. 特别地, " :control ", "
      :shift "和" :shift0 "都可以平凡地用" :control0 "来定义.")
   (H3. "用定界延续实现控制结构" #:id "sec:control-delimited-examples")
   (P "接续" (Ref "sec:control-callcc-examples") ", 我们现在说明如何使用定界控制算子来实现控制反转, 带回溯的非确定性, 以及生成与计数. "
      "这些例子对" :capture "算子使用" :shift "语义.")
   (P (B "迭代器的控制反转. ")
      "与" (Ref "sec:cps-iterators") "中一样, 考虑二叉树上的一个内部迭代器:"
      (CodeB "type 'a tree = Leaf | Node of 'a tree * 'a * 'a tree
let rec tree_iter (f: 'a -> unit) (t: 'a tree) =
  match t with
  | Leaf -> ()
  | Node(l, x, r) -> tree_iter f l; f x; tree_iter f r"))
   (P "使用定界延续, 我们可以复用" :tree_iter "来得到树的一个纯函数式的外部迭代器:"
      (CodeB "type 'a enum = Done | More of 'a * (unit -> 'a enum)
let tree_enumerator (t: 'a tree) : 'a enum =
  delim (tree_iter (fun x -> capture (fun k -> More(x, k)));
         Done)"))
   (P "对于树的每个元素" :x ", " :capture "算子捕获一个延续" :k ", 并使" (Code "More(x, k)")
      "作为整个" :delim "表达式的值返回, " (Em "即") "作为" :tree_enumerator "函数的结果. 延续" :k
      "从" :capture "表达式的返回点" -- "树遍历的下一步" -- "延伸到被定界的表达式的结尾" -- "最后的"
      :Done "值. 因此, 应用延续" :k "会重新开始" :tree_iter "遍历, 产生下一个" :More
      "枚举元素, 或者在遍历结束, " :tree_iter "正常终止时产生" :Done ".")
   (P "上面的控制反转遵循与" (Ref "sec:cps-iterators") "中所示相同的逻辑, 只是我们不必把" :tree_iter
      "重写为延续传递风格 (CPS). 相反, 我们使用直接风格的" :tree_iter ", 依靠" :capture "和"
      :delim "来构建所需的延续.")
   (P (B "选择点与回溯. ")
      (Ref "sec:control-callcc-examples") "中引入的用于Prolog风格搜索与回溯的" :choose ", " :fail
      "和" :assert_ "很容易用定界延续实现:"
      (CodeB "let choose l = capture (fun k -> List.iter k l)
let fail () = capture (fun k -> ())
let assert_ b = if not b then fail ()"))
   (P "非确定性的计算必须被包在" :delim "构造中:"
      (CodeB "delim (let a = choose [1;2;3;4;5;6;7] in
       let b = choose [1;2;3;4;5;6;7] in
       let c = choose [1;2;3;4;5;6;7] in
       assert_ (c * c = a * a + b * b);
       assert_ (a &lt; b);
       printf \"%d %d %d\\n\" a b c)"))
   (P "由" :choose ", " :fail "和" :assert_ "捕获的计算从这些函数的返回点开始, 延伸到"
      :delim "块的结尾. " :choose "把它的延续替换为一个" :List.iter
      ", 对每个可能的值执行一次延续. 例如, 第一个" :choose "变成"
      (CodeB "delim (List.iter (fun a -> let b = ... in ...) [1;2;3;4;5;6;7])"))
   (P "同样, " (Code "fail ()") " (等价于" (Code "choose []") ") 只是把它的延续替换为" (Code "()")
      ", 使得直到" :delim "所界定的那一点为止的其余计算被跳过, 并开始" :List.iter "的下一轮. 例如, 如果"
      (Code "assert_ (c * c = a * a + b * b)") "失败, " (Code "assert_ (a &lt; b)") "和" :printf
      "语句都不会执行, 而会尝试" :c "的下一个值.")
   (P "与" (Ref "sec:control-callcc-examples") "中所示的基于" :callcc
      "的实现相比, 我们不需要用可变数据结构来表示回溯点的栈以及" :choose
      "点中迭代的当前状态: 由" :choose "和" :fail "实现的定界延续的组合足以刻画搜索的当前状态.")
   (P (B "生成与计数. ")
      (Ref "sec:cps-counting") "展示了如何使用显式的整数值延续来生成值的集合, 让每个值经过延续, 并组合延续返回的计数, 通常是对它们求和. "
      "定界延续算子使得以直接风格实现这一惯用法变得容易, 而无需在程序中显式化延续. 例如, 下面是两个生成函数, 一个针对Boolean值, 另一个针对["
      :lo ", " :hi "]范围内的整数."
      (CodeB "let bool () = capture (fun k -> k false + k true)
let int lo hi =
  capture (fun k ->
    let rec sum i =
      if i &lt;= hi then k i + sum (i + 1) else 0
    in sum lo)"))
   (P "我们可以用" :int "生成器来枚举三个6面骰子的所有掷法, 并计算有多少种掷法的结果是16或以上:"
      (CodeB "delim (let d1 = int 1 6 and d2 = int 1 6 and d3 = int 1 6
       in if d1 + d2 + d3 >= 16 then 1 else 0)"))
   (P "这读起来非常像" (Q "在[1,6]中挑一个" :d1 ", 在[1,6]中挑一个" :d2 ", 在[1,6]中挑一个"
                        :d3 ", 然后若" (Code "d1 + d2 + d3 ≥ 16") "则返回1, 否则返回0")
      ". 但实际发生的是, " :d1 ", " :d2 "和" :d3 "的所有可能值都被尝试了, 并且所有0/1结果都被求和.")
   (P "生成函数也可以是递归的. 例如, 下面是一个高度为" :h "的二叉树的生成器, 结点上带有高度."
      (CodeB "let rec bintree h =
  capture (fun k ->
    if h &lt; 0 then 0 else
    if h = 0 then k Leaf else
    if bool ()
    then k (Node(bintree (h-1), h, bintree (int 0 (h-1))))
    else k (Node(bintree (int 0 (h-2)), h, bintree (h-1))))"))
   (P "对于递归情形" (&> $h $0) ", 我们分别生成左子树高度为" (&- $h $1) "且右子树高度" (: $<= (&- $h $1))
      "的树, 以及右子树高度为" (&- $h $1) "且左子树高度" (: $< (&- $h $1)) "的树. 这样就产生了所有高度为"
      $h "的树, 并且没有重复.")
   (H3. "定界延续的CPS变换" #:id "sec:control-delimited-CPS")
   (P "项" $e "的通常的CPS变换以一个延续" $k "为实参. 这个延续从" $e
      "求值的结束延伸到整个程序的结束. 为了处理定界延续算子, 这个延续" $k "需要被分解为一个部分延续的列表"
      $k_0 ", " $..h ", " $k_n ", 其中" $n "是外围定界符的个数. 延续" $k_0 "从" $e "求值的结束延伸到第一个外围定界符; "
      $k_1 "从那里延伸到下一个外围定界符; 依此类推, 直到" $k_n ", 它延伸到整个程序的结束.")
   (P "我们可以把这" (&+ $n $1) "个部分延续组合成一个列表" (li0 $k_0 $..h $k_n)
      ", 作为单个实参传给CPS变换后的表达式. Materzok和Biernacki (2011) 则选择以curry化的形式, 把这些延续作为"
      (&+ $n $1) "个不同的实参传递. 换言之, 被" $n "个定界符包围的表达式" $e "的CPS变换结果" (Cps $e) "应当被应用"
      (&+ $n $1) "次, 分别应用于延续" $k_0 ", " $..h ", " $k_n ":"
      (MB (Ap (Cps $e) $k_0 $k_1 $..h $k_n)))
   (P "此外, 当延续" $k_0 "最终被触发时, 它期待的实参不仅有" $e "的值, 还有其余的延续" $k_1 ", " $..h ", " $k_n
      ". 换言之, 如果" $e "不使用控制算子就归约到常量" $c ", 我们应当有"
      (MB (&->* (Ap (Cps $e) $k_0 $k_1 $..h $k_n) (Ap $k_0 $c $k_1 $..h $k_n))))
   (P "这推广了标准CPS变换的一个性质: 若" (&->* $e $c) ", 则" (&->* (Ap (Cps $e) $k) (Ap $k $c)) ".")
   (P "对于核心语言构造, 变换就是" (Ref "sec:CPS-transformation") "中标准的按值调用变换:"
      (MB (Tab "right left"
               (list (Cps $c) (: $= (Lam $k (Ap $k $c))))
               (list (Cps $x) (: $= (Lam $k (Ap $k $x))))
               (list (Cps (Lam $x $e)) (: $= (Lam $k (Ap $k (@Lam $x (Cps $e))))))
               (list (Cps (Ap $e_1 $e_2))
                     (: $= (Lam $k (Ap (Cps $e_1) (@Lam $v_1 (Ap (Cps $e_2) (@Lam $v_2 (Ap $v_1 $v_2 $k))))))))
               (list (Cps (If $e_1 $e_2 $e_3))
                     (: $= (Lam $k (Ap (Cps $e_1) (@Lam $v_1 (If $v_1 (Ap (Cps $e_2) $k) (Ap (Cps $e_3) $k))))))))))
   (P "借助curry化函数应用的魔力, 当" (Cps $e) "被应用于不止一个延续时, 这个翻译仍然是正确的. 例如, 如果" $e "是常量" $c ","
      (MB (: (Ap (Cps $c) $k_0 $k_1 $..h $k_n) $= (Ap (@Lam $k (Ap $k $c)) $k_0 $k_1 $..h $k_n)
             $-> (Ap $k_0 $c $k_1 $..h $k_n))))
   (P "定界符在列表顶部添加一个平凡的延续:"
      (MB (&= (Cps (Ap $delim $e)) (Ap (Cps $e) (@Lam $x (Lam $k (Ap $k $x)))))))
   (P "如果" $e "不捕获延续就归约到一个常量, 我们有期望的归约序列:"
      (MB (Tab "right left"
               (list (Ap (Cps (Ap $delim $e)) $k_0 $k_1 $..h $k_n)
                     (: $= (Ap (Cps $e) (@Lam $x (Lam $k (Ap $k $x))) $k_0 $..h $k_n)))
               (list $ (: $->* (Ap (@Lam $x (Lam $k (Ap $k $x))) $c $k_0 $..h $k_n)))
               (list $ (: $->* (Ap $k_0 $c $k_1 $..h $k_n))))))
   (P "对称地, capture算子把第一个延续具体化为一个值, 并把它从延续列表中移除:"
      (MB (&= (Cps (Ap $capture (@Lam $k $e))) (Lam $k (Cps $e)))))
   (P "根据这一定义, 我们有"
      (MB (&-> (Ap (Cps (Ap $capture (@Lam $k $e))) $k_0 $k_1 $..h $k_n)
               (Ap (Subst (Cps $e) $k $k_0) $k_1 $..h $k_n))))
   (P "换言之, " $e "的求值以" $k_1 ", 即最近的定界符" (Q "之后") "的延续, 继续进行. 直到那个定界符为止的延续" $k_0
      ", 被捕获为" $e "的参数" $k ". 这实现了" :capture "的" :control0 "语义.")
   (H3. "深入阅读" #:id "sec71")
   (P "Butterick (2025) 的" (Q "Continuations") "一章是探索Scheme中" :call/cc "及其他控制算子的一个良好起点. "
      "Friedman (1988) 是关于" :call/cc "及其诸多应用的经典教程. Hillerström (2021) 的Appendix A对人们提出的许多控制算子给出了统一的表述, "
      "既包括无界延续的, 也包括定界延续的.")
   (P :callcc "及其他控制算子的高效实现是具有挑战性的. Clinger等人 (1999) 描述了几种把第一级延续与传统调用栈结合起来的方法. "
      "Gasbichler和Sperber (2002) 展示了定界延续可以比" :callcc "更高效地实现. Kiselyov (2012) 描述了OCaml的定界延续实现"
      :delimcc ", 本章的例子就是用它运行的. SML/NJ编译器 (Appel, 1992) 使用CPS变换和无栈实现来提供零开销的"
      :callcc ".")
   (H2. "异常" #:id "ch:exceptions")
   (P "正如" (Ref "sec:procedures-control-flow") "中提到的, 在C++, Java, Python和OCaml等编程语言中, "
      "异常和异常处理器是用于报告错误以及从函数和方法中提前退出的一种流行机制. 这一机制呈现为两个语言构造:"
      (Ul (Li "第一个构造在Java中写作" :throw ", 在OCaml中写作" :raise
              ", 它抛出一个异常. 这会停止当前的计算, 并跳转到该异常的紧邻外围处理器.")
          (Li "第二个构造写作" :try "或" :catch ", 它处理这样抛出的异常. 为举例起见使用OCaml句法, "
              (Try $e_1 $E $e_2) "求值表达式" $e_1 "并返回其值. 如果" $e_1 "抛出异常" $E ", 则改为求值" $e_2
              "并返回其值. 如果" $e_1 "抛出的是" $E "以外的异常, 该异常就被" (Q "向上") "传播到下一个外围处理器.")))
   (P "这种处理异常的方式被称为" (Em "结构化异常处理") ", 以区别于早期的, 类似" :goto
      "跳转的非结构化异常处理机制, 例如C中的信号处理器或Basic中的" (Code "ON ERROR GOTO") "指令.")
   (P "结构化异常处理于1972年出现在Lisp的MacLisp方言中, 带有" (Code "THROW") ", " (Code "CATCH") "和"
      (Code "UNWIND-PROTECT") "构造. 然而, 是Goodenough (1975) 的一篇著名论文使这种方法流行起来, "
      "它展示了这种方法如何解决早期非结构化错误处理机制的若干问题. 1975年的CLU是第一个明确以结构化异常处理为设计内容的语言, "
      "随后是1978年的LCF ML (SML, OCaml及其他严格函数式语言的祖先), 1980年的Ada, 1990年的C++, 1995年的Java, 以及此后的其他语言.")
   (H3. "异常编程" #:id "sec74")
   (P (B "报告与处理错误. ")
      "下面是一些说明异常用法的OCaml例子. 异常的主要用途是报告错误, 或者更一般地, 报告函数无法产生其返回类型的有意义结果的情况. 再次考虑二次方程求解器:"
      (CodeB (Red "exception No_solution") "
let quadratic (a: float) (b: float) (c: float) : float * float =
  let d = b *. b -. 4. *. a *. c in
  if d &lt; 0.0 then " (Red "raise No_solution") ";
  let d = sqrt d in
  ((-. b +. d) /. (2. *. a), (-. b -. d) /. (2. *. a))"))
   (P "如果没有实数解, " :quadratic "就抛出" (Code "No_solution") "异常. 这种情形可以通过捕获这个异常来处理:"
      (CodeB "try
  let (x1, x2) = quadratic a b c in
  printf \"Solutions: %g %g\\n\" x1 x2
with No_solution ->
  printf \"No real solutions\\n\""))
   (P "报告错误还有其他方式. " :quadratic "函数可以返回一个option类型的值" (Code "(float * float) option")
      ", 其中" :None "表示" (Q "无解") ", 而" (Code "Some(x1, x2)") "表示" (Q :x1 "和" :x2 "是解")
      ". 更花哨一点, 它可以接受两个延续, 一个用于成功情形, 一个用于错误情形, 如" (Ref "sec:cps-exceptions")
      "所示. 对于哪种方法更好并没有共识: 返回option类型避免了" (Ref "sec:exn-checked")
      "中描述的未捕获异常的问题, 但可能比抛出异常更冗长, 代价也更高 (就内存分配而言).")
   (P (B "提前退出. ")
      "异常可以实现许多种" (Q "提前退出") "构造. 例如, 类C语言的" :break "和" :continue "语句可以用局部异常来代替:"
      (CodeB "let exception Break in
let exception Continue in
try
    for i = lo to hi do
        try
            ... raise Break ... raise Continue ...
        with Continue -> ()
    done
with Break -> ()"))
   (P "在" :for "循环的体中, " (Code "raise Continue") "中止当前迭代并开始下一次迭代, 而" (Code "raise Break")
      "终止整个循环. 更一般地, 在同一个函数中抛出和处理的异常与" (Ref "ch:early") "和" (Ref "ch:structured")
      "中讨论的多层退出密切对应.")
   (P "异常也可以用来提前退出对递归函数的嵌套调用. 考虑计算一个整数列表的积. 一旦我们在列表中发现一个零, 就可以返回零作为结果. 下面是做到这一点的一种方式:"
      (CodeB "let list_product l =
    let exception Zero in
    let rec product = function
      | [] -> 1
      | 0 :: _ -> " (Red "raise Zero") "
      | n :: l -> n * product l
    in
    try product l with " (Red "Zero -> 0")))
   (P "如果我们在列表中发现了一个零, 那么还没有执行任何整数乘法: 所有乘法都在等待对" (Code "product")
      "的递归调用返回, 当" (Code "Zero") "异常被抛出时它们都被跳过.")
   (P (B "返回特殊结果. ")
      "下面是一个例子 (由G. Huet提供), 其中异常被用来支持函数调用的结果与实参之间共享内存, 而不是每次都分配新的内存. 在这种方法中, 任何类型为"
      (&-> $tau $tau) " (对于某个类型" $tau ") 的函数都可以抛出" :Unchanged
      "异常, 告诉其调用者它的结果等于它的实参, 因此实参可以被复用. 下面的" :run
      "组合子把以这种风格编写的函数变回纯的, 无异常的函数:"
      (CodeB "let run fn arg = try fn arg with Unchanged -> arg"))
   (P "然而, " :Unchanged "异常可以被" (Em "共享组合子") "用来复用为表示序对, 列表或其他数据结构而分配的内存. 考虑下面的"
      :pair_map "函数, 它把函数" :f "和" :g "应用于一个序对的两个分量:"
      (CodeB "let pair_map (f: 'a -> 'a) (g: 'b -> 'b) (p: 'a * 'b) : 'a * 'b =
  try
    let x = f (fst p) in (x, run g (snd p))
  with Unchanged ->
    let y = g (snd p) in (fst p, y)"))
   (P "如果" (Code "f (fst p)") "和" (Code "g (snd p)") "都抛出" :Unchanged "异常, " :pair_map
      "也抛出" :Unchanged ", 意味着序对" :p "可以被复用. 在这种情形下不分配新的序对. 否则, "
      "分配一个新的序对, 并尽可能多地与原序对" :p "共享: 得益于" :run "组合子, 若" :f "抛出"
      :Unchanged ", 则复用" (Code "fst p") "作为第一个分量; 若" :g "抛出" :Unchanged
      ", 则复用" (Code "snd p") "作为第二个分量.")
   (P "下面是把同样的技术应用于列表而不是序对:"
      (CodeB "let rec list_map (f: 'a -> 'a) (l: 'a list) : 'a list =
  match l with
  | [] -> raise Unchanged
  | x :: l ->
      try
        let x' = f x in x' :: run (list_map f) l
      with Unchanged ->
        x :: list_map f l"))
   (P "如果" :f "在" :l "的每个元素上都抛出" :Unchanged ", " (Code "list_map") "也抛出"
      :Unchanged ", 表示整个列表" :l "可以被复用. 否则, 返回的列表会复用输入列表" :l
      "的尽可能长的后缀. 更精确地说, 假设" :l "是" (bra0 (&\; $x_1 $..h $x_n)) ", 且" :f "在"
      $x_i ", " $..h ", " $x_n "上抛出" :Unchanged ". 那么, " (Code "list_map f") "在" :l
      "的后缀" (&= (Tt "l&prime;") (bra0 (&\; $x_i $..h $x_n))) "上的递归调用抛出" :Unchanged ", 因此"
      (Code "run (list_map f) l'") "返回" (Code "l'") ". 于是, 只分配了" (&- $i $1) "个新的列表单元来存放"
      (Ap $f:monospace $x_1) ", " $..h ", " (Ap $f:monospace (_ $x (&- $i $1))) ".")
   (P "使用类型为" (&-> $tau (Ap $tau (Tt "shared"))) "的函数而不是异常, 也可以达到同样程度的共享, 其中类型"
      (Code "shared") "定义为"
      (CodeB "type 'a shared = Changed of 'a | Unchanged"))
   (P "然而, 这种替代方法会引起 (" (Code "Changed") "结果的) 短命分配, 而基于异常的方法不需要这些分配. 此外, 把一个类型为"
      (&-> $tau $tau) "的普通函数转换为类型为" (&-> $tau (Ap $tau (Tt "shared"))) "的保持共享的函数需要大量的重写. 与之相对, "
      (Code "raise Unchanged") "语句可以逐步地加到现有的函数中.")
   (H3. "异常的语义" #:id "sec:exceptions-semantics")
   (P "考虑图" (Href "#fig:FUN-syntax" "5.4") "中的FUN语言, 扩展了" :raise "和一种简单形式的" :try ":"
      (CTable
       (Row "表达式:" $e $::= (alt $c $x (Lam $x $e) (Ap $e_1 $e_2)) "")
       (Row "" "" $\| (Ap $raise* $e) (Span "以值" $e "抛出异常"))
       (Row "" "" $\| (Try $e_1 $x $e_2) "处理异常")))
   (P "这里, " (Try $e_1 $x $e_2) "捕获在" $e_1 "求值期间抛出的所有异常; 它把异常值绑定到" $x "并求值" $e_2 ". 由" $e_2
      "负责对" $x "进行区分, 并决定是处理这个异常还是用" (Ap $raise* $x) "重新抛出它. 例如, 如果我们用字符串作为异常值, 就可以如下只处理名为"
      (Code "\"E\"") "的异常而不处理其他异常:"
      (MB (Try $e_1 $x (If (&= $x (Tt "\"E\"")) $e_2 (Ap $raise* $x)))))
   (P "在OCaml和SML中, 异常值属于可扩展的数据类型" :exn ", 每个异常对应于这个类型的一个构造子. 假设FUN扩展了数据构造子和模式匹配, 我们可以如下只处理异常"
      $E "而不处理其他异常:"
      (MB (Try $e_1 $x (Match $x (Case $E $e_2) (Case $us (Ap $raise* $x))))))
   (P :try "的操作语义由下面两条头部归约规则简洁地刻画:"
      (MB (Tab "right left"
               (list (@Try $v $x $e_2) (: $->eps $v))
               (list (@Try (Ap $raise* $v) $x $e_2) (: $->eps (Subst $e_2 $x $v))))))
   (P "第一条规则对应于" :try "的体的求值没有抛出异常的情形. 第二条规则对应于求值平凡地抛出一个异常" $v
      "的情形. 它必须辅以把异常" (Q "向上") "传播的头部归约规则:"
      (MB (Tab "right left"
               (list (Ap (@Ap $raise* $v) $e) (: $->eps (Ap $raise* $v)))
               (list (Ap $v^ (@Ap $raise* $v)) (: $->eps (Ap $raise* $v)))
               (list (If (Ap $raise* $v) $e_2 $e_3) (: $->eps (Ap $raise* $v)))
               (list (Ap $raise* (@Ap $raise* $v)) (: $->eps (Ap $raise* $v))))))
   (P "归约上下文必须被扩展, 以允许在" :try "的体中以及" :raise "的实参中进行归约:"
      (CTable
       (Row "归约上下文:" $C $::= (alt $hole (Ap $C $e) (Ap $v $C) (If $C $e_1 $e_2)))
       (Row "" "" $\| (alt (Try $C $x $e_2) (Ap $raise* $C)))))
   (P "通过使用不含" :try "的归约子上下文" $D ", 类似于" (Ref "sec:control-delimited-semantics")
      "中使用的无定界符子上下文, 我们可以避免对异常传播规则的需要:"
      (CTable
       (Row (Span "不含" :try "的归约上下文:") $D $::= (alt $hole (Ap $D $e) (Ap $v $D) (If $D $e_1 $e_2)))
       (Row "" "" $\| (Ap $raise* $D))))
   (P "于是, 任何通过上面的异常传播规则归约到" (Ap $raise* $v) "的子表达式, 都可以对某个适当的不含" :try "的上下文" $D
      "写成" (Plug $D (Ap $raise* $v)) ". 因此, 下面两条头部归约规则就足以表达" :try "的语义:"
      (MB (Tab "right left"
               (list (@Try $v $x $e_2) (: $->eps $v))
               (list (@Try (Plug $D (Ap $raise* $v)) $x $e_2) (: $->eps (Subst $e_2 $x $v))))))
   (H3. "针对异常的ERS变换与CPS变换" #:id "sec:exceptions-ERS-CPS")
   (P "为异常给出语义的另一种方式是翻译到纯函数式语言. 我们现在展示两种翻译, 一种使用和类型, 另一种使用双重延续.")
   (P (B "ERS变换. ")
      "函数可以不抛出异常, 而是返回如下和类型的值"
      (CodeB "type 'a res = V of 'a | E of exn"))
   (P "函数正常产生值" $v "时返回" (Ap $V:monospace $v) ", 因异常" $x "而提前停止时返回" (Ap $E:monospace $x) ". 这里, "
      :exn "代表异常值的类型.")
   (P "这种" (Em "异常返回风格") " (exception-returning style, ERS) 可以被系统化为一种程序变换: ERS变换" $E:script
      ". 表达式" $e "的变换结果" (Ers $e) "求值为一个类型为" (Code "res") "的值, 它要么是表示正常终止的" :V
      ", 要么是表示因异常而异常终止的" :E "."
      (MB (Tab "right left"
               (list (Ers $c) (: $= (Ap $V:monospace $c)))
               (list (Ers $x) (: $= (Ap $V:monospace $x)))
               (list (Ers (Lam $x $e)) (: $= (Ap $V:monospace (@Lam $x (Ers $e)))))
               (list (Ers (Ap $e_1 $e_2))
                     (: $= (split2 $match* (Ers $e_1) $with* (alt (Case (Ap $E:monospace $x) (Ap $E:monospace $x)) (&-> (Ap $V:monospace $f) $)))))
               (list $ (Ind 2
                          (Match (Ers $e_2) (Case (Ap $E:monospace $x) (Ap $E:monospace $x)) (Case (Ap $V:monospace $v) (Ap $f $v)))))
               (list (Ers (If $e_1 $e_2 $e_3))
                     (: $= (split2 $match* (Ers $e_1) $with* (alt (Case (Ap $E:monospace $x) (Ap $E:monospace $x)) (&-> (Ap $V:monospace $v) $)))))
               (list $ (Ind 2 (If $v (Ers $e_2) (Ers $e_3))))
               (list (Ers (Ap $raise* $e))
                     (: $= (Match (Ers $e) (Case (Ap $E:monospace $x) (Ap $E:monospace $x)) (Case (Ap $V:monospace $v) (Ap $E:monospace $v)))))
               (list (Ers (Try $e_1 $x $e_2))
                     (: $= (Match (Ers $e_1) (Case (Ap $E:monospace $x) (Ers $e_2)) (Case (Ap $V:monospace $v) (Ap $V:monospace $v))))))))
   (P "对于除" :try "之外的所有构造, 子表达式产生的任何" :E "结果都立即作为该表达式的结果返回, 从而把异常向上传播. 对于"
      (Ap $raise* $e) ", " $e "的正常值" (Ap $V:monospace $v) "被转变为异常值" (Ap $E:monospace $v) ", 从而具体体现出抛出了一个异常. 对于"
      (Try $e_1 $x $e_2) ", " $e_1 "的正常值" (Ap $V:monospace $v) "被原样作为" :try "的值返回, 而异常值" (Ap $E:monospace $x)
      "则导致" $e_2 "被求值.")
   (P (B "双管CPS变换. ")
      "正如" (Ref "sec:cps-exceptions") "中的例子所示, 以延续传递风格 (CPS) 编写的函数可以接受两个延续, 对应于退出函数的两种方式: 成功时或出错时.")
   (P "这种技术可以推广为" (Ref "sec:CPS-transformation") "中按值调用CPS变换的一个变体, 称为" (Em "双管CPS变换")
      ". 表达式" $e "的变换结果" (Cps2 $e) "以两个延续为实参, 一个 (下面记作" $k ") 在" $e "求值没有抛出异常时被应用于" $e
      "的值, 另一个 (记作" $k^ ") 在" $e "抛出异常时被调用. 对于核心语言构造, " $k "的用法同" (Ref "sec:CPS-transformation")
      "中的按值调用CPS变换" $C:script ", 而" $k^ "被原样传播到子计算:"
      (MB (Tab "right left"
               (list (Cps2 $c) (: $= (Lam $k (Lam $k^ (Ap $k $c)))))
               (list (Cps2 $x) (: $= (Lam $k (Lam $k^ (Ap $k $x)))))
               (list (Cps2 (Lam $x $e)) (: $= (Lam $k (Lam $k^ (Ap $k (@Lam $x (Cps2 $e)))))))
               (list (Cps2 (Ap $e_1 $e_2))
                     (: $= (Lam $k (Lam $k^ (Ap (Cps2 $e_1)
                                                 (@Lam $v_1 (Ap (Cps2 $e_2) (@Lam $v_2 (Ap $v_1 $v_2 $k $k^)) $k^))
                                                 $k^)))))
               (list (Cps2 (If $e_1 $e_2 $e_3))
                     (: $= (Lam $k (Lam $k^ (Ap (Cps2 $e_1)
                                                 (@Lam $v_1 (If $v_1 (Ap (Cps2 $e_2) $k $k^) (Ap (Cps2 $e_3) $k $k^)))
                                                 $k^))))))))
   (P "抛出异常总是调用第二个延续" $k^ ", 要么以异常值为实参, 要么因为表达式" $e "抛出了异常:"
      (MB (&= (Cps2 (Ap $raise* $e)) (Lam $k (Lam $k^ (Ap (Cps2 $e) $k^ $k^))))))
   (P :try $..h :with "异常处理器改变错误延续" $k^ ", 使其调用指定的处理器:"
      (MB (&= (Cps2 (Try $e_1 $x $e_2)) (Lam $k (Lam $k^ (Ap (Cps2 $e_1) $k (@Lam $x (Ap (Cps2 $e_2) $k $k^))))))))
   (P (B "变换之间的同构. ")
      "考虑基本类型为" $iota "的表达式" $e ". 它的ERS变换结果" (Ers $e) ", 双管CPS变换结果" (Cps2 $e) ", 以及其ERS变换结果的CPS变换结果"
      (Cps (Ers $e)) "分别具有如下类型:"
      (MB (Tab "right left"
               (list (Ers $e) (: $: (&+ $iota $exnk)))
               (list (Cps2 $e) (: $: $forall $alpha $. (&-> (@-> $iota $alpha) (@-> $exnk $alpha) $alpha)))
               (list (Cps (Ers $e)) (: $: $forall $alpha $. (&-> (@-> (@+ $iota $exnk) $alpha) $alpha))))))
   (P "我们把ERS结果的类型" (Ap $iota (Tt "res")) "记作" (&+ $iota $exnk) ". (关于程序变换对类型的影响的更一般讨论, 见" (Ref "sec:types-simple") ".)")
   (P (Cps2 $e) "的类型是类型" (&+ $iota $exnk) "的" (Em "Church编码") "的类型. 在这种编码中, 类型为" (&+ $iota $exnk)
      "的值由它的消去子表示, 消去子是一个接受两个函数的函数, 一个函数处理" $iota "情形 (类型为" (&-> $iota $alpha)
      "), 另一个处理" :exn "情形 (类型为" (&-> $exnk $alpha) "). 事实上, " (Ap (Cps2 $e) $k_1 $k_2) "的行为类似于"
      (MB (Match (Ers $e) (Case (Ap $V:monospace $v) (Ap $k_1 $v)) (Case (Ap $E:monospace $x) (Ap $k_2 $x)))))
   (P "类似地, 在" (Cps (Ers $e)) "中作为延续类型出现的类型" (&-> (@+ $iota $exnk) $alpha) "同构于类型"
      (&c* (@-> $iota $alpha) (@-> $exnk $alpha)) ". 换言之, 接受一个期待和类型" (&+ $iota $exnk)
      "实参的延续, 等价于接受两个延续, 一个期待" $iota "实参, 另一个期待" :exn "实参. 更精确地说, "
      (Ap (Cps2 $e) $k_1 $k_2) "的行为类似于"
      (MB (Ap (Cps (Ers $e)) (@Lam $x (Match $x (Case (Ap $V:monospace $v) (Ap $k_1 $v)) (Case (Ap $E:monospace $x) (Ap $k_2 $x)))))))
   (H3. "受检异常" #:id "sec:exn-checked")
   (P "在用异常编程时, 一个常见的错误是忘记处理程序可能抛出的某个异常. 如果程序确实抛出了这个异常, 它就会突然终止. 例如, 这样的"
      (Em "未捕获异常") "是OCaml程序失败的一个常见原因.")
   (P "为了降低这种风险, 一些编程语言支持" (Em "受检异常") ":"
      (Ul (Li "程序员为每个函数或方法标注一个异常的集合;")
          (Li "语言实现 (静态地或动态地) 检查: 任何一个函数可能抛出的 (由它自己或经由它调用的某个函数抛出), 且它自己不处理的异常, 都出现在这个声明的异常集合中.")))
   (P "受检异常背后的一般思想是, 一个函数可能抛出的异常是其接口的一部分, 就像其实参和结果的类型一样.")
   (P (B "CLU中的受检异常. ")
      "使结构化异常处理流行起来的语言CLU要求每个函数都有异常声明, 如下面的例子所示:"
      (CodeB "sign = proc (x: int) returns(int) " (Red "signals(zero, neg(int))") "
    if x &lt; 0 then signal neg(x)
    elseif x = 0 then signal zero
    else return(x)
    end
end sign"))
   (P "任何从函数中逃逸的异常都必须在该函数的" :signals
      "子句中声明. 此外, 这样的异常必须由函数的调用者处理: 不存在把异常沿调用栈自动向上传播直到找到处理器的机制; 调用者如果想把异常向上传播, 必须显式地重新抛出它.")
   (P "Liskov和Snyder (1979) 从软件工程的角度为这种异常方法辩护:")
   (Blockquote
    (P "虽然让调用者知道函数发出的异常是恰当的 (这些异常是该函数所实现的抽象的一部分), 但被调用者不应该知道在被调用函数的实现中所使用的那些函数发出的异常."))
   (P "CLU的异常方法也支持一种基于Fortran 77风格的多个返回点的实现: 对于每个声明的异常, 调用者传递一个额外的实参, 即调用者中该异常的处理器的代码标签. 例如, 上面的"
      (Code "sign") "函数除了" :x "之外还会接受两个额外的实参, 一个是" (Code "zero") "处理器的标签, 一个是"
      (Code "neg") "处理器的标签.")
   (P "CLU编译器并不静态地检查一个函数可能抛出的所有异常都在其" :signals "子句中声明了. 相反, 如果一个函数抛出了未在其"
      :signals "子句中声明的异常, 这个异常就被转换为一个致命错误, 中止程序执行. (在CLU的后来版本中, 该异常被转变为一个特殊的, 不受检的"
      (Code "failure") "异常, 沿调用栈向上传播.) 正如Liskov和Snyder (1979) 所解释的, 这允许程序员不必声明或处理那些"
      (Q "按设计不可能发生") "的异常. 他们给出了下面的例子:"
      (CodeB "if ~ stack$empty(s) then
    ...
    x := stack$pop(s)
    ...
end"))
   (P "由于代码显式地测试了栈" (Code "s") "不为空, " (Code "pop") "操作不可能抛出" (Q "空栈")
      "异常. 强迫程序员把" (Q "空栈") "声明为当前函数可能抛出的异常之一, 将会适得其反.")
   (P (B "C++中的受检异常. ")
      "结构化异常大约在1990年被加入C++, 使用如今为人熟知的模型: 异常沿调用栈向上传播, 直到找到处理器. 函数和方法可以选择性地声明一个它们 (或它们调用的函数和方法) 可能抛出的异常集合:"
      (CodeB "int f(int x) " (Red "throw(my_exception, some_other_exception)") "
{
     ...
     if (x &lt; 0) throw new my_exception();
     ...
}"))
   (P "没有" :throw "子句意味着可以抛出任何异常.")
   (P "与CLU中一样, 异常的检查完全是动态的. 不存在对" :throw "子句的静态验证. 一个从函数中逃逸, 但未在该函数的"
      :throw "子句中声明的异常, 被转换为一个致命错误 (对库函数" :std::unexpected "的调用)."
      (CodeB "int f(int x) throw(my_exception)
{
  if (x &lt; 0) throw new my_exception();
  return -x;
}
int g(int x) throw()
{
  return f(x);
}")
      "{译注: 原文代码中" (Code "throw new my_exception()") "之后漏掉了分号.}")
   (P "这段代码在编译时不会产生错误. 然而, 执行" (Code "g(-1)") "会触发对" :std::unexpected "的调用.")
   (P "C++受检异常的实际经验总体上是负面的: " :throw "声明对程序的安全性并没有多少增益 (因"
      :std::unexpected "而中止执行并不本质上好于因未捕获异常而中止), 却增加了可观的运行时开销 (用于检查不允许逃逸的异常).")
   (P "因此, C++的2011年修订版弃用了" :throw "子句, 并引入了一种简化的声明" :noexcept
      ", 用来标记不抛出任何异常的函数和方法. " :noexcept "声明的实施仍然是动态的, 但与完整的" :throw
      "子句相比, 运行时开销更低, 优化收益更高. 最后, C++ 2017完全移除了" :throw "子句, 只留下" :noexcept ".")
   (P (B "Java中的受检异常. ")
      "1995年推出的Java是第一个具有静态检查异常的主流编程语言, 它遵循" (Ref "sec:types-effect-simple") "中描述的" (Q "类型与效应系统") "方法.")
   (P "每个可能抛出异常的方法都必须有一个" :throws
      "子句, 列出可能逃逸的异常类, 无论它们是由该方法还是由它调用的某个方法抛出的. (作为特例, 属于" :RuntimeException
      "和" :Error "类的异常是不受检的, 无需声明.) 没有" :throws "子句意味着没有受检异常可以从该方法中逃逸.")
   (P "Java编译器检查: 任何由方法" $M "抛出的, 或者在" $M "调用的方法的" :throws "子句中提到的异常, 要么在" $M
      "中被处理, 要么在" $M "的" :throws "子句中声明. 考虑:"
      (CodeB "void writeList() " (Red "throws IOException") " {
  PrintWriter out = new PrintWriter(new FileWriter(...));
  ...
  out.close();
}"))
   (P "由于" (Code "FileWriter") "的构造器和方法在Java标准库中被声明为可能抛出" :IOException ", "
      :writeList "方法必须在其" :throws "子句中提到" :IOException ". 省略" :throws
      "子句将导致编译时错误. 声明" (Code "throws Exception") " (其中" (Code "Exception") "是" :IOException
      "的超类) 是正确的, 但不那么精确.")
   (P "避免声明" :IOException "可能从" :writeList "方法中逃逸的唯一方法, 是在" :writeList
      "内部处理这个异常:"
      (CodeB "void writeList() {
  " (Red "try") " {
    PrintWriter out = new PrintWriter(new FileWriter(...));
    ...
    out.close();
  } " (Red "catch (IOException e)") " {
    logger.error(\"I/O error: \" + e.toString());
    return;
  }
}"))
   (P "在这种情形下, 不需要" :throws "子句, 编译器知道没有受检异常可以从" :writeList "中逃逸.")
   (P (B "静态检查异常的经验. ")
      "Java是第一个提供静态的, 由编译器强制实施的异常检查的主流语言. 这提供了有用的安全保证: 一个在其" (Code "main")
      "入口点上没有" :throws "标注而能通过编译的程序, 永远不会在运行时因未捕获异常而崩溃 (除非是来自" :Error
      "或" :RuntimeException "类的不受检异常). 然而, Java风格的受检异常也带来了编程和软件工程上的问题, 如下所述. "
      "也许正因如此, Java之后推出的大多数语言都采用了不同的方法: C#, Scala (直到版本3) 和Kotlin使用不受检异常; Rust和Go不支持异常, 而是通过返回值报告错误.")
   (P "异常规范的一个实际问题是, 它们往往会" (Q "泄漏") "穿过软件抽象层. 考虑某个库" $A "中的方法" $m ", 它调用另一个库" $B
      "中的方法" $k ". 默认情况下, " $k "可能抛出的任何异常都必须在" $m "的" :throws "子句中声明. 这既包括标准异常, 也包括在"
      $B "中声明的异常, 后者于是出现在" $A "的方法的类型中. 这使得" $A "的API不稳定: 如果" $B "改变了它的异常行为, 或者" $B
      "后来被另一个库" $C "取代, " $A "的API中的" :throws "子句就会改变. 更实际地说, 当我们组合几个大型库时, 这还可能导致非常长的"
      :throws "子句.")
   (P "另一种做法是, " $A "的方法" $m "可以捕获对" $B "的方法" $k "的调用可能抛出的所有异常, 然后要么重新抛出一个" $A
      "的异常, 要么尽其所能地在局部处理" $B "的异常. 这两种做法都使" $m "的代码更大, 更不清晰. 第二种做法" --
      "有时被称为" (Q "Pokémon异常处理") ", 源于口号" (Q "gotta catch 'em [exceptions] all") " (要把 [异常] 全部抓住)" --
      "常常导致关键的异常被忽略或处理不当.")
   (P "最后, 静态检查异常还使得定义和复用泛型类变得困难. 考虑一个泛型的数组排序函数:"
      (CodeB "interface MyComparator&lt;A> {
  int compare(A x, A y);
}
interface MySort&lt;A> {
  void sort(A[] arr, MyComparator&lt;A> cmp);
}"))
   (P "由于没有" :throws "声明, " :sort "方法不能与可能抛出异常的" :compare "方法一起使用. 为了使"
      :sort "更可复用, 我们需要把" (Code "MyComparator") "和" (Code "MySort") "两个接口都参数化于一个可能由"
      :compare "抛出的异常类" :E ":"
      (CodeB "interface MyComparator&lt;A, E extends Throwable> {
  int compare(A x, A y) throws E;
}
interface MySort&lt;A, E extends Throwable> {
  void sort(A[] arr, MyComparator&lt;A,E> cmp) throws E;
}"))
   (P "{译注: 原文这里的方法名写作" (Code "sort_array") ", 与前一版本和正文中的" :sort "不一致, 这里已统一为" :sort ".} "
      "新版本使用起来更麻烦, 并且不能完全取代之前的版本: 它不容易表达" :compare
      "不抛出异常这一常见情形. " (Ref "sec:types-subtyping") "和" (Ref "sec:types-row-polymorphism") "描述了关于异常声明的其他形式的类型多态.")
   (H3. "异常能力" #:id "sec78")
   (P "在函数和方法的类型中追踪可能逃逸的异常, 并不是静态地保证所有异常都被处理, 程序不会因未捕获异常而停止的唯一方式. "
      "另一种方式是, 如果我们不处于某个异常的处理器的 (动态) 作用域内, 就禁止抛出该异常. 这种替代方法由实验性语言Effekt (Brachthäuser等人, 2020) 引入, "
      "现在作为Scala 3中的一个选项可用 (Odersky等人, 2021).")
   (P "在这种替代方法中, 为了抛出异常" $E ", 函数必须具有这样做的" (Em "能力") ". 在Scala中, 这种能力是一个类型为"
      (Code "CanThrow[" (I "E") "]") "的特殊的, 不透明的值.")
   (P "这个特殊值由" :try "处理器产生. 更精确地说, " (Code "try " (I "e") " catch case " (I "E"))
      "构造产生一个" (Code "CanThrow[" (I "E") "]") "能力, 并使它对表达式" $e "可用. 然后, 这个能力通过" (Em "隐式函数实参")
      " (Scala的另一个高级特性) 被传播到抛出异常" $E "的程序点.")
   (P (B "异常能力与隐式实参. ")
      "考虑下面的Scala 3函数声明:"
      (CodeB "def m(x : T) : U throws E"))
   (P "表面上看, 它像一个Java风格的异常声明" (Q :m "可以抛出异常" :E) ". 然而, 这个声明的实际含义是"
      (Q "当" :m "被调用时, 必须给它能力" :CanThrow-E ", 使它能够抛出异常" :E)
      ". 事实上, 上面的声明是下面写法的语法糖"
      (CodeB "def m(x : T) (using CanThrow[E]): U"))
   (P "这表示" :m "有一个类型为" (Code "T") "的显式实参和一个类型为" :CanThrow-E "的隐式实参. 函数"
      :m "只能从包含类型为" :CanThrow-E "的值的上下文中调用. 然后这个值会被自动传给" :m ". (实际上, "
      :CanThrow "是一个" (Em "擦除类") ", 意思是它在运行时没有表示. 在运行时并没有为隐式实参实际传递任何值给" :m
      ", 但静态类型检查器会确保在每个调用点都能提供这个隐式实参.)")
   (P "考虑一个更大的程序片段:"
      (CodeB "def m(x : T) : U throws E =
  ... throw E ...
def p(x : T) : V throws E =
  ... m(x) ...
def q(x : T) : W =
  try
    p(x)
  catch
    case e : E => 0"))
   (P "这里, " :m "作为隐式实参收到一个" :CanThrow-E "能力, 它用这个能力来抛出" :E "异常. 没有这个能力, "
      (Em "即") "没有" (Code "throws E") "子句, 在" :m "中就不会有类型为" :CanThrow-E "的值可用, 类型检查器就会拒绝"
      (Code "throw E") "表达式.")
   (P "函数" :p "调用" :m ". 因此, 它需要一个" :CanThrow-E "能力来传给" :m ", 由于"
      (Code "throws E") "子句, 它作为隐式实参收到了这个能力.")
   (P "最后, " :q "在一个" (Code "try...catch case e : E") "构造的体中调用" :p ". " :try
      "隐式地创建一个类型为" :CanThrow-E "的值, 并使它在" (Code "p(x)") "的求值期间可用. 这个值就是作为隐式实参传给"
      :p "的那个值. " :q "的声明中不需要" (Code "throws E") "子句, 因为" :CanThrow-E "能力是在"
      :q "内部创建的, 而不是由" :q "的调用者传入的.")
   (P (B "与高阶函数的交互. ")
      "在上面的例子中, " :throws "子句看起来与Java风格的异常声明完全一样; 只是叙述不同, 涉及的是 (在概念上) 传给函数的能力, 而不是可能逃逸的异常集合. "
      "基于能力的方法的新颖之处和意义, 在我们考虑高阶函数时才显现出来: 以其他函数为实参的函数, 而这些其他函数可能抛出也可能不抛出异常. 考虑高阶函数"
      :map ", 它把给定的函数应用于给定列表的每个元素:"
      (CodeB "class List[A]
  def map[B](f: A => B): List[B]"))
   (P :map "及其实参" :f "都没有附带" :throws "子句. 在Java的异常声明模型中, 这意味着" :map
      "只能应用于纯函数 (不抛出异常的函数), 并且它自己从不抛出异常. 在Scala的能力模型中, " :map
      "的这个声明意味着它不需要任何" :CanThrow "能力, 因此" :map "自己不抛出异常. 然而, 如果在" :map
      "被应用的那一点所需的能力可用, " :map "就可以应用于一个需要抛出异常的函数" :f ":"
      (CodeB "def m(x : T) : U throws E =
  ... throw E ...
def map_m(xs : List[T]) : List[U] throws E =
  xs.map(m)"))
   (P "在" (Code "xs.map(m)") "中, " :m "从传给" (Code "map_m") "的那个能力中取得它的隐式" :CanThrow-E
      "实参. 然后它可以作为一个类型为" (Code "T => U") ", 没有隐式实参的简单函数传给" :map ". "
      "{译注: 原文写作" (Code "list[T]") "和" (Code "list[U]") ", 但上面声明的类名是" (Code "List") ", 这里已改正.}")
   (P (B "能力逃逸的问题. ")
      "为了让基于能力的方法是安全的, " :CanThrow-E "能力必须只在异常" :E "的处理器的动态作用域内可用. 否则, 异常"
      :E "就可能在没有处理器可用的上下文中被抛出, 导致程序因未捕获异常而停止. 在当前的Scala 3实现中, " :CanThrow
      "能力是第一级值, 很容易使它们逃出生成这些值的" :try $..h :catch "构造, 例如把这些能力藏在函数里面. 考虑:"
      (CodeB "def m(x : T) : Int throws E =
  ... throw E ...
def escape(x : T) : Int =
  (try () => m(x) catch case e : E => 0) ()"))
   (P :try "块返回一个函数" (Code "() => m(x)") ", 它捕获了一个" :CanThrow-E "能力. 把这个函数应用于"
      (Code "()") "会调用" :m ", 而" :m "可能抛出" :E ", 中止程序.")
   (P "为了解决这个问题, 防止能力逃出生成它们的" :try "块, Brachthäuser等人 (2020) 把能力当作" (Em "第二级值")
      ", 限制了它们的使用方式. 不幸的是, 他们还需要把函数当作第二级值, 这限制了函数的用处. Boruch-Gruszecki等人 (2023) "
      "研究了一种更灵活的方法, 其中函数类型被丰富, 以追踪函数可能捕获的能力.")
   (H3. "深入阅读" #:id "sec79")
   (P "是否, 何时以及如何在程序中使用结构化异常处理, 仍然是一个悬而未决的争论. Stroustrup (2019) 在C++的背景下总结了其中许多问题. "
      "Monperrus等人 (2014) 研究了在一些流行的Java包中异常处理是如何被使用的.")
   (H2. "用户定义效应的效应处理器" #:id "ch:using-effects")
   (P "本章描述用户定义效应的效应处理器, 这是一种把定界延续与异常结合起来的控制算子. 效应处理器由Bauer和Pretnar (2015) "
      "作为一种编程语言构造引入, 它建立在较早的代数效应理论之上, 该理论将在" (Ref "ch:algebraic-effects") "中介绍.")
   (H3. "从异常到效应" #:id "sec:effects-examples")
   (P (B "用异常捕获错误. ")
      "正如" (Ref "ch:exceptions") "所示, 异常常被用来报告阻止函数返回正常结果的错误. 例如, 下面是一个用OCaml写的"
      :parse_int "函数, 它把字符串转换为整数, 若字符串不能被识别为整数, 则抛出" :Conversion_error "异常:"
      (CodeB "type exn += Conversion_error: string -> exn
let parse_int s =
  match int_of_string_opt s with
  | Some n -> n
  | None   -> raise (Conversion_error s)"))
   (P "这个异常是用" (Code "type exn += ") $..h "句法声明的, 意思是异常的类型" :exn "被扩展了一个新的构造子"
      :Conversion_error ". 这个声明等价于" (Ref "ch:exceptions") "中使用的声明" (Code "exception Conversion_error of string")
      ", 但它强调了" :exn "类型的可扩展性, 并给出了异常构造子" :Conversion_error "的类型.")
   (P "我们可以用" :parse_int "来转换一个字符串列表并计算它们的和:"
      (CodeB "let sum_stringlist lst =
  lst |> List.map parse_int |> List.fold_left (+) 0
let safe_sum_stringlist lst =
  match sum_stringlist lst with
  | res -> res
  | exception Conversion_error s ->
      printf \"Bad input: %s\\n\" s; max_int"))
   (P "如果列表" :lst "包含一个不合法的字符串, 就会抛出" :Conversion_error "异常, 中止" :sum_stringlist
      ". 这个异常在" :safe_sum_stringlist "中被处理, 方法是打印一条错误信息并返回一个默认结果.")
   (P (B "用效应修正错误. ")
      "我们用一个用户定义效应代替异常, 重新审视上面的例子."
      (CodeB "type " (Red "_ eff") " += Conversion_error: " (Red "string -> int eff") "
let parse_int s =
  match int_of_string_opt s with
  | Some n -> n
  | None   -> " (Red "perform") " (Conversion_error s)"))
   (P "区别很小: 使用" :perform "代替" :raise "来发出效应, 并且效应的声明扩展的是" :eff "类型而不是"
      :exn "类型. 不过要注意, " :eff "类型由一个类型参数化, 在" :Conversion_error "效应的情形中是"
      :int ", 它表示效应的返回类型. 更显著的区别出现在效应的处理方式中:"
      (CodeB "let sum_stringlist lst =
  lst |> List.map parse_int |> List.fold_left (+) 0
let safe_sum_stringlist lst =
  match sum_stringlist lst with
  | res -> res
  | " (Red "effect") " Conversion_error s, " (Red "k") " ->
      printf \"Bad input: %s, replaced with 0\\n\" s;
      " (Red "continue k 0")))
   (P "效应处理器 (" :match "构造的" (Code "effect") "部分) 不仅收到效应的值" (Code "Conversion_error s")
      ", 还收到一个延续" :k ", 它可以用这个延续在执行" :Conversion_error
      "效应的那一点重新开始计算. 这里, 处理器打印一条错误信息, 然后以值0重新启动延续. 这使得" :parse_int "返回0, 而"
      :sum_stringlist "继续处理" :lst "的后续元素. 例如:"
      (CodeB "# let n = safe_sum_stringlist [\"1\"; \"xxx\"; \"2\"; \"yyy\"]
Bad input: xxx, replaced with 0
Bad input: yyy, replaced with 0
val n : int = 3")
      "{译注: 原文这段输出中写作" (Code "Bad input xxx") ", 漏掉了冒号, 与上面" :printf "的格式串不符.}")
   (P (B "捕获与变换效应. ")
      "效应处理器在如何响应效应方面有很大的自由. 因此, 同一段执行效应的代码在不同的处理器中执行时可以有截然不同的行为. "
      "下面这个取自Pretnar (2015) 的例子说明了这一点. 考虑一个效应" :Print ", 当我们想产生一些输出时就执行它."
      (CodeB "type _ eff += Print : string -> unit eff
let print (s: string) : unit = perform (Print s)
let abc () = print \"a\"; print \"b\"; print \"c\""))
   (P "没有处理器, 这段代码是没有用的: 运行" (Code "abc()") "会因未捕获的" :Print "效应而停止. 我们需要在一个为"
      :Print "效应给出解释的处理器中运行它.")
   (P "下面的处理器执行计算" (Code "f()") ", 把" :Print "效应转变为终端上的实际输出:"
      (CodeB "let output (f: unit -> unit) : unit =
  match f () with
  | () -> print_newline()
  | effect Print s, k ->  print_string s; continue k ()"))
   (P "不出所料, " (Code "output abc") "在终端上打印" (Code "abc") ". 但另一个处理器可以把" (Code "f()") "的所有"
      :Print "效应收集到一个字符串中, 并在最后返回这个字符串:"
      (CodeB "let collect (f: unit -> unit) : string =
  match f () with
  | () -> \"\"
  | effect Print s, k ->  s ^ continue k ()"))
   (P "现在, " (Code "collect abc") "会返回字符串" (Code "\"abc\"") ". 注意类型的变化: 虽然计算" :f "的类型仍然是"
      (Code "unit -> unit") ", 处理器却产生一个字符串, 方法是把" (Code "f()") "的返回值" (Code "()") "变为空串, 并收集由"
      :continue "产生的字符串值.")
   (P "处理器也可以选择在做一些处理之后重新发出" :Print "效应. 例如, 下面的处理器把计算" :f "产生"
      :Print "效应的顺序颠倒过来."
      (CodeB "let reverse f =
  match f () with
  | () -> ()
  | effect Print s, k ->  continue k (); print s"))
   (P "运行" (Code "collect (fun () -> reverse abc)") "返回字符串" (Code "\"cba\"") ". 另外, 我们还可以给每次输出加上一个序号:"
      (CodeB "let number f =
  begin match f () with
  | () -> (fun lineno -> ())
  | effect Print s, k ->
      (fun lineno ->
         print (sprintf \"%d:%s\\n\" lineno s);
         continue k () (lineno + 1))
  end 1"))
   (P "同样要注意类型的变化: 这个处理器的类型是" (Code "int -> unit") ", 其中" :int "参数是当前行号; 它被应用于初始行号1.")
   (P (B "深处理器与浅处理器. ")
      "效应处理器有两种形式, " (Q "深") "的和" (Q "浅") "的. 深处理器在被处理的计算正常终止之前一直保持活动. 如果它捕获了一个效应并用"
      :continue "重新启动延续, 它还会处理之后的效应. 与之相对, 浅处理器在被处理的计算正常终止或执行一个效应时就立即消失; "
      "它不会处理重新启动的延续所执行的效应.")
   (P "OCaml的" :match $..h (Code "with effect") "构造实现的是深效应处理器; 因此, 到目前为止展示的所有例子都使用深处理. "
      "在OCaml中, 浅处理以" (Code "Effect.Shallow") "库中的函数的形式提供. 如果上面的" :safe_sum_stringlist
      "例子使用浅处理器而不是深处理器, 那么"
      (CodeB "safe_sum_stringlist [\"1\"; \"xxx\"; \"2\"]")
      "仍然会修正" (Code "xxx") "上的错误并仍然返回3, 但"
      (CodeB "safe_sum_stringlist [\"1\"; \"xxx\"; \"2\"; \"yyy\"]")
      "将不会修正" (Code "yyy") "上的错误, 因为那时浅处理器已经不再活动, 所以它会因一个未处理的" :Conversion_error "效应而停止.")
   (H3. "效应处理器与定界延续" #:id "sec:effects-delimited-continuations")
   (P "效应处理器能表达的远不止可重新启动的异常: 与" (Ref "sec:control-delimited")
      "中的控制算子一样, 效应处理器捕获可以作为第一级值使用的定界延续.")
   (P (B "处理器捕获的延续. ")
      "考虑一个包围表达式" $e "的效应" $F "的处理器:"
      (CodeB "match " (I "e") " with effect " (I "F") " " (I "x") ", " (I "k") " -> " (I "h") " | …"))
   (P "当" $e " (或它调用的某个函数) 执行效应" $F "时, 被捕获并绑定到" $k "的延续从" (Ap $perform* (@Ap $F $v))
      "表达式延伸到" $e "求值的结束. 换言之, 处理器充当了这个延续的定界符.")
   (P "当延续通过" (Ap $continue* $k $w) "被应用于值" $w "时, " $e "的求值就像" (Ap $perform* (@Ap $F $v))
      "返回了值" $w "那样重新开始. 在到目前为止见过的例子中, 延续" $k "都是在处理器" $h
      "内部被应用的. 然而, 这个延续是一个第一级值: 处理器" $h "也可以把它作为结果的一部分返回, 或者把它存放在一个数据结构中. (见"
      (Ref "sec:handlers-control-inversion") "和" (Ref "sec:handlers-threads") "中的例子.)")
   (P (B "延续的类型. ")
      "在OCaml中, 上面例子里延续" $k "的类型是" (Ap (tu0 $alpha $beta) $continuation) ", 其中" $alpha
      "是它期待的值的类型, " $beta "是它产生的结果的类型. 类型" $alpha "由效应" $F "的类型"
      (&-> $gamma (Ap $alpha $eff*)) "决定. 类型" $beta "与被处理的表达式" $e "的类型相同. 总结如下:"
      (CTable
       (Row "被处理的效应:" $F (&: $ (&-> $gamma (Ap $alpha $eff*))))
       (Row "被处理的表达式:" $e (&: $ $beta))
       (Row "延续:" $k (&: $ (Ap (tu0 $alpha $beta) $continuation)))
       (Row "发出:" :perform (&: $ (&-> (Ap $alpha $eff*) $alpha)))
       (Row "重新启动:" :continue (&: $ (&-> (Ap (tu0 $alpha $beta) $continuation) $alpha $beta)))))
   (P (B "OCaml中的线性延续. ")
      "OCaml的效应处理器实现有一个限制: 延续必须被" (Em "线性地") "使用, 也就是恰好一次. 换言之, 由效应处理器捕获的延续" $k
      "只能通过" (Ap $continue* $k $v) "重新启动一次. 第二次把" :continue "应用于" $k "时会抛出一个特殊的异常. 此外, 如果延续"
      $k "不需要被重新启动, 就应当用" (Ap (Tt "discontinue") $k $e) " (其中" $e "是一个异常值) 显式地丢弃它, 以便其资源被正确地终结.")
   (P "这一线性条件并不属于效应处理器的概念: 其他实现, 例如Eff和Koka, 支持可以被多次应用的完全延续. 然而, OCaml的线性延续与OCaml编译器所进行的许多优化相容, "
      "而当一个延续可以被多次执行时, 这些优化就会失效. 此外, 线性延续可以通过在多个栈之间切换来高效地实现, 避免复制调用栈的部分内容的代价. "
      "再次考虑一个包围表达式" $e "的效应" $F "的处理器:"
      (CodeB "match " (I "e") " with effect " (I "F") " " (I "x") ", " (I "k") " -> " (I "h") " | …"))
   (P "如图" (Href "#fig:handlers-stacks" "10.1") "所示, 处理器在初始栈" $S "上执行. 它创建一个新栈" $S^
      "来执行被处理的表达式" $e ". 当" $e "执行效应" $F "时, 控制被交还给在栈" $S "上运行的处理器" $h ". 定界延续" $k
      "就由栈" $S^ "本身表示. 当" $k "通过" (Ap $continue* $k $v) "被重新启动时, 我们切换回栈"
      $S^ "并恢复" $e "的执行. 执行在栈" $S^ "和" $S "之间不断交替, 直到被处理的表达式" $e
      "正常终止或延续" $k "被" :discontinue "丢弃, 那时辅助栈" $S^ "被释放. 由于" $k "是线性使用的, 栈"
      $S^ "可以被原地修改, 不需要为防止将来的修改而复制.")
   (Div #:attr* '((id "fig:handlers-stacks"))
        handler-stacks.svg
        (Center "图10.1: OCaml中使用的基于栈的效应处理器实现 (Sivaramakrishnan等人, 2021)."))
   (H3. "控制反转" #:id "sec:handlers-control-inversion")
   (P "效应处理器使得对内部迭代器和其他高阶函数进行控制反转变得容易, 把它们变成外部迭代器和生成器.")
   (P (B "从内部迭代器到函数式外部迭代器. ")
      "接续" (Ref "sec:cps-iterators") "中的例子, 再次考虑二叉树类型以及树上的一个内部迭代器, 它把给定的函数应用于树中的每个值:"
      (CodeB "type 'a tree = Leaf | Node of 'a tree * 'a * 'a tree"))
   (P "下面是树上的一个内部迭代器 (按" (Ref "sec:iterators") "的术语):"
      (CodeB "let rec tree_iter (f: 'a -> unit) (t: 'a tree) =
  match t with
  | Leaf -> ()
  | Node(l, x, r) -> tree_iter f l; f x; tree_iter f r"))
   (P "我们想推导出一个纯函数式的外部迭代器" :tree_enumerator ", 它逐个返回树的元素. 下面是期望的类型:"
      (CodeB "type 'a enum = Done | More of 'a * (unit -> 'a enum)
val tree_enumerator : 'a tree -> 'a enum"))
   (P "我们只需对树的每个元素执行一个效应, 下面称为" :Next ". 然后, " :Next "的处理器将构建出期望的枚举."
      (CodeB "let tree_enumerator (type elt) (t: elt tree) : elt enum =
  let module M = struct
    type _ eff += Next : elt -> unit eff
  end in
  match tree_iter (fun x -> perform (M.Next x)) t with
  | () -> Done
  | effect M.Next x, k -> More(x, continue k)"))
   (P "我们用一个名为" (Code "M") "的局部模块来生成一个新的" :Next "效应, 它对" :tree_enumerator
      "的每次调用都保持局部, 并且与树元素的类型" (Code "elt") "相匹配. 然后, 我们用" :tree_iter "对树" :t
      "的每个元素" :x "执行效应" (Code "Next x") ".")
   (P "处理器有两种情形. 如果" :tree_iter "正常返回, 树的遍历就结束了, 不再有树元素需要返回, 我们返回" :Done
      ". 如果" :tree_iter "执行了" (Code "Next x") "效应, 我们返回一个" :More "构造子, 它携带值" :x
      "以及部分应用" (Code "continue k") "得到的函数. 当这个函数被应用时, " :tree_iter
      "遍历从它停下的地方重新开始, 产生更多的树元素, 并最终停止.")
   (P "这段代码的逻辑与" (Ref "sec:cps-iterators") "中" :tree_enumerator "例子的逻辑相同. 然而, 在那个例子中, 内部迭代器"
      :tree_iter "是以CPS编写的, 使得被迭代的函数可以把它的延续作为参数之一来访问. 在这里, " :tree_iter
      "是以直接风格编写的, 延续是用效应处理器捕获的.")
   (P (B "从内部迭代器到命令式生成器. ")
      "作为" :tree_enumerator "产生的纯函数式枚举的替代, 我们也可以以Python生成器的风格, 使用内部可变状态来逐个生成树的元素:"
      (CodeB "let tree_generator (type elt) (t: elt tree) : unit -> elt =
  let module M = struct
    type _ eff += Next : elt -> unit eff
  end in
  let rec next = ref (fun () ->
    match tree_iter (fun x -> perform (M.Next x)) t with
    | () -> raise StopIteration
    | effect M.Next x, k -> next := continue k; x)
  in fun () -> !next()"))
   (P "内部引用" :next "保存一个类型为" (Code "unit -> elt") "的函数. 每次调用这个函数, 它都返回树的下一个元素, 并更新"
      :next "以继续遍历树. 起初, " :next "函数在" (Code "tree_iter (fun x -> perform (Next x)) t")
      "周围建立一个处理器. 这个处理器捕获" :Next "效应, 更新" :next "使其将会重新开始树的遍历, 并返回当前的树元素. 当树的所有元素都已返回时, 抛出"
      (Code "StopIteration") "异常.")
   (P (B "一般的控制反转. ")
      "上面描述的方法并不特定于树的遍历, 也不特定于内部迭代器: 它们可以用来把任意计算变成Python风格的命令式生成器或函数式枚举器. "
      "所讨论的计算以一个函数" :yield "为参数, 用它把值发送给外部世界. 例如, 下面是一个发送区间["
      (&- $n:monospace) ", " $n:monospace "]中所有数的函数:"
      (CodeB "let numbers n ~yield =
    yield 0;
    for i = 1 to n do yield i; yield (-i) done"))
   (P "我们可以给它一个显示其实参的函数来测试它:"
      (CodeB "numbers 10 ~yield: (printf \"%d\\n\")"))
   (P "我们也可以用下面的通用函数把它变成一个Python风格的生成器:"
      (CodeB "let generator (type elt) (f: yield: (elt -> unit) -> unit)
                : unit -> elt =
  let module M = struct
    type _ eff += Next : elt -> unit eff
  end in
  let rec next = ref (fun () ->
    match f ~yield:(fun x -> perform (M.Next x)) with
    | () -> raise StopIteration
    | effect M.Next x, k -> next := (fun () -> continue k ()); x)
  in fun () -> !next()"))
   (P "我们也可以生成一个函数式的枚举:"
      (CodeB "let enumerator (type elt) (f: yield: (elt -> unit) -> unit)
                 : elt enum =
  let module M = struct
    type _ eff += Next : elt -> unit eff
  end in
  match f ~yield:(fun x -> perform (M.Next x)) with
  | () -> Done
  | effect M.Next x, k -> More(x, fun () -> continue k ())"))
   (H3. "协作式多线程" #:id "sec:handlers-threads")
   (P "用户定义效应和效应处理器使得把协作式多线程实现为一个库变得容易: 许多同步和通信机制都很容易用效应来实现, "
      "而且性能相当好, 特别是有了OCaml的线性延续及其基于栈切换的实现.")
   (P (B "派生与让出. ")
      "与" (Ref "sec:cps-async") "和" (Ref "sec:control-callcc-examples") "中一样, 我们用三个函数引入多线程: "
      (Code "spawn f") ", 在一个新线程中启动计算" (Code "f()") "; " :yield ", 挂起调用它的线程并重新启动另一个线程; 以及"
      :terminate ", 中止当前线程. 由于我们尚未决定调度算法, 我们把这三个函数实现为发出效应:"
      (CodeB "type _ eff +=
  | Spawn : (unit -> unit) -> unit eff
  | Yield : unit eff
  | Terminate : unit eff
let spawn f = perform (Spawn f)
let yield () = perform Yield
let terminate () = perform Terminate"))
   (P "这些函数的实际行为由" (Code "run f") "决定, 它是一个包围多线程计算" (Code "f()") "的效应处理器, 处理" (Code "Spawn") ", "
      :Yield "和" :Terminate "效应并调度线程. 它使用一个就绪线程的队列, 线程表示为" (Code "unit -> unit") "函数."
      (CodeB "let runnable : (unit -> unit) Queue.t = Queue.create()
let suspend f = Queue.add f runnable
let restart () =
  match Queue.take_opt runnable with
  | None -> ()
  | Some f -> f ()"))
   (P "下面是我们的调度器:"
      (CodeB "let rec run (f: unit -> unit) =
  match f() with
  | () -> restart()
  | effect Spawn f, k -> suspend (continue k); run f
  | effect Terminate, k -> discontinue k Exit; restart ()
  | effect Yield, k -> suspend (continue k); restart ()"))
   (P "如果当前正在执行的线程终止或执行" :Terminate "效应, 我们重新启动在" (Code "runnable")
      "队列中找到的第一个就绪线程. 如果没有就绪线程, 就意味着最后一个运行的线程正在退出, 于是整个多线程计算终止.")
   (P "如果当前正在执行的线程执行" :Yield "效应来挂起它的执行, 我们把" (Code "continue k") ", " (Em "即")
      "那个在" :yield "点之后重新启动当前线程的" (Code "unit -> unit") "函数, 作为就绪线程加入队列, 然后重新启动另一个就绪线程"
      -- "或者, 如果没有其他就绪线程, 就重新启动刚刚挂起自己的那个线程.")
   (P "最后, 如果执行" (Code "Spawn f") "效应来请求创建一个新线程, 调度器就挂起当前正在执行的线程并把控制交给" :f
      ". 必须使用" (Code "run f") "而不只是" (Code "f()") ", 以便在" (Code "f()") "执行期间执行的效应得到正确处理.")
   (P "我们也可以选择一种不同的调度策略, 其中" :f "被保存起来留待将来执行, 而当前线程继续执行:"
      (CodeB "  | effect Spawn f, k -> suspend (fun () -> run f); continue k ()"))
   (P "这个简单的调度器已经足以交错执行多个以直接风格编写的线程:"
      (CodeB "let process name count =
  for n = 1 to count do
    printf \"%s%d \" name n;
    yield ()
  done
let _ =
  run (fun () ->
    spawn (fun () -> process \"A\" 5);
    spawn (fun () -> process \"B\" 3);
    process \"C\" 6)"))
   (P "这段代码打印" (Code "A1 B1 A2 C1 B2 A3 C2 B3 A4 C3 A5 C4 C5 C6") ".")
   (P (B "通信信道. ")
      "我们现在添加对通信信道的支持, 它允许线程在交换值的同时同步它们的执行. 我们提供一个承载类型为" $alpha "的值的通信信道类型"
      (Ap $alpha (Tt "channel")) ", 一个创建信道的函数" (Code "new_channel") ", 以及两个函数" :send "和" :recv
      ", 分别向信道发送值和从信道接收值. 我们以π演算的风格实现" (Q "会合") "式通信: 在一个信道上" :send
      "会阻塞, 直到另一个线程在同一个信道上调用" :recv "; 然后, 一个值被传递, 两个线程都可以重新开始.")
   (P "每个信道由两个队列组成, 一个存放阻塞在" :send "操作上的线程, 一个存放阻塞在" :recv
      "操作上的线程. 在任何给定时刻, 这两个队列中至少有一个是空的."
      (CodeB "type 'a channel = {
    senders: ('a * (unit, unit) continuation) Queue.t;
    receivers: ('a, unit) continuation Queue.t
  }
let new_channel () =
  { senders = Queue.create(); receivers = Queue.create() }"))
   (P :send "和" :recv "操作被变成效应, 因为它们必须由调度器处理."
      (CodeB "type _ eff +=
  | Send : 'a channel * 'a -> unit eff
  | Recv : 'a channel -> 'a eff
let send ch v = perform (Send(ch, v))
let recv ch = perform (Recv ch)"))
   (P "为了处理" (Code "Send") "和" (Code "Recv") "效应, 我们给调度器添加两种情形:"
      (CodeB "let rec run (f: unit -> unit) =
  match f () with
    ...
  | effect Send(ch, v), k ->
      begin match Queue.take_opt ch.receivers with
      | Some rc -> suspend (continue k); continue rc v
      | None    -> Queue.add (v, k) ch.senders; restart()
      end
  | effect Recv ch, k ->
      begin match Queue.take_opt ch.senders with
      | Some(v, sn) -> suspend (continue sn); continue k v
      | None        -> Queue.add k ch.receivers; restart()
      end"))
   (P "如果当前线程在信道" :ch "上发送值" :v ", 并且至少有一个线程在等待从这个信道接收, 那么这个线程" (Code "rc")
      "就被从接收者队列中移除, 并以值" :v "重新启动. 然而, 如果没有线程在等待从信道" :ch "接收, 我们就把当前线程加入"
      :ch "的发送者队列, 并重新启动另一个线程.")
   (P "从信道" :ch "接收值是类似的: 如果至少有一个线程" :sn "在等待发送值" :v ", 线程" :sn
      "就变为就绪, 我们把" :v "返回给当前线程; 如果没有发送者, 我们就挂起当前线程, 把它加入接收者队列, 并重新启动另一个线程.")
   (P "上面的调度器给予接收者优于发送者的优先权. (比较两个" (Code "Some") "情形.) 不同的调度决策可以很容易地实现.")
   (P (B "承诺. ")
      "另一种线程间通信机制是" (Em "承诺") ", 也称为" (Em "期值")
      ". 一个承诺是一个正在被计算, 然后对所有线程可用的值. 我们用它的当前值 (起初为" :None ") 以及等待接收这个值的线程列表来表示一个承诺:"
      (CodeB "type 'a promise = {
  mutable value: 'a option;
  mutable waiters: ('a, unit) continuation list
}
let new_promise () : 'a promise = { value = None; waiters = [] }"))
   (P "承诺上有两种操作: " (Code "await") ", 阻塞直到承诺的值可用, 然后返回那个值; 以及" (Code "notify")
      ", 设置承诺的值. 照例, 我们用效应来表示这些操作:"
      (CodeB "type _ eff +=
  | Await  : 'a promise -> 'a eff
  | Notify : 'a promise * 'a -> unit eff
let await (p: 'a promise) : 'a = perform (Await p)
let notify (p: 'a promise) (v: 'a): unit = perform (Notify(p, v))"))
   (P "承诺的用途之一是在一个新线程中异步地计算值. 计算的结果通过一个承诺来提供."
      (CodeB "let async (f: unit -> 'a) : 'a promise =
  let p = new_promise() in
  spawn (fun () -> f () |> notify p);
  p"))
   (P "照例, 我们给" :run "处理器添加情形, 以实现承诺上的两种操作:"
      (CodeB "let rec run (f: unit -> unit) =
  match f () with
    ...
  | effect Notify(p, v), k ->
      p.value &lt;- Some v;
      List.iter
        (fun p -> suspend (fun () -> continue p v))
        p.waiters;
      p.waiters &lt;- [];
      suspend (continue k);
      restart ()
  | effect Await p, k ->
      match p.value with
      | Some v -> continue k v
      | None -> p.waiters &lt;- k :: p.waiters; restart()"))
   (P (Code "Await") "效应要么在承诺的值已经确定时返回该值, 要么把调用它的线程加入该承诺的等待者列表并重新启动另一个线程. "
      (Code "Notify") "效应设置承诺的值, 并以这个值重新启动所有等待的线程.")
   (P (B "重叠I/O. ")
      "用效应处理器实现的协作式线程的一个引人注目的用途是" (Em "重叠的输入/输出操作")
      ": 线程可以发起I/O操作并挂起, 直到操作完成. 这样, 任何时候只有一个线程在运行, 但同时有许多I/O操作在进行. Dolan等人 (2017) "
      "描述了这种方法的一个教科书式实现. OCaml库Eio (" (Href "https://github.com/ocaml-multicore/eio" "https://github.com/ocaml-multicore/eio")
      ") 提供了这种方法的一个工业级实现.")
   (H3. "效应处理器的语义" #:id "sec:effects-semantics")
   (P "我们现在给出效应处理器的一种操作语义. 考虑FUN语言的如下扩展:"
      (CTable
       (Row "表达式:" $e $::= (alt $c $x (Lam $x $e) (Ap $e_1 $e_2)) "")
       (Row "" "" $\| (Ap $perform* $e) (Span "执行效应" $e))
       (Row "" "" $\| (Handle $e $e_ret $e_eff) (Span "处理" $e "中的效应"))))
   (P "表达式" (Ap $perform* $e) "中断当前的求值, 并分支到下一个外围的" :handle ".")
   (P "表达式" (Handle $e $e_ret $e_eff) "求值体" $e ". 如果" $e "不执行效应就求值为值" $v ", 那么" $e_ret
      "情形被应用于" $v ". 如果" $e "执行了效应" $f ", 那么另一种情形" $e_eff "被应用于" (tu0 $f $k) ", 其中" $f "是效应的值, 而"
      $k "是" :perform "的延续, 由" :handle "界定.")
   (P "效应处理器的归约语义接近于定界延续的归约语义 (" (Ref "sec:control-delimited-semantics") ") 和异常的归约语义 ("
      (Ref "sec:exceptions-semantics") "). 除了完全归约上下文" $C ", 我们还使用不含处理器的上下文" $D "来帮助我们界定延续:"
      (CTable
       (Row "归约上下文:" $C $::= (alt $hole (Ap $C $e) (Ap $v $C) (Ap $perform* $C) (Handle $C $e_ret $e_eff)))
       (Row "不含处理器的上下文:" $D $::= (alt $hole (Ap $D $e) (Ap $v $D) (Ap $perform* $D)))))
   (P "于是我们有如下两条" :handle "的头部归约规则:"
      (MB (Tab "right left"
               (list (Handle $v $e_ret $e_eff) (: $->eps (Ap $e_ret $v)))
               (list (Handle (Plug $D (Ap $perform* $v)) $e_ret $e_eff)
                     (: $->eps (Ap $e_eff (tu0 $v (Lam $x (Plug $D $x)))))))))
   (P "注意子上下文" $D "如何变成定界延续" (Lam $x (Plug $D $x)) ", 并与效应值" $v "一起被传给效应处理器" $e_eff ".")
   (P "上面的第二条规则描述的是" (Q "浅") "的效应处理, 其中处理器在处理一个效应之后就消失了. " (Q "深")
      "的效应处理通过在延续" $D "周围重新安装处理器来实现:"
      (MB (Tab "right left"
               (list (Handle (Plug $D (Ap $perform* $v)) $e_ret $e_eff) $)
               (list $ (: $->eps (Ap $e_eff (tu0 $v (Lam $x (Handle (Plug $D $x) $e_ret $e_eff)))))))))
   (P "把浅处理器的归约规则与异常处理器的规则 (" (Ref "sec:exceptions-semantics") ") 以及定界延续的规则 ("
      :control0 "类型的, 见" (Ref "sec:control-delimited-semantics") ") 相比较是很有意思的:"
      "{译注: 原文此处的两个节号写反了, 写作异常见第8.6节, 定界延续见第9.2节; 这里已改正.}"
      (MB (Tab "right left"
               (list (Handle (Plug $D (Ap $perform* $v)) $e_1 $e_2) (: $->eps (Ap $e_2 (tu0 $v (Lam $x (Plug $D $x))))))
               (list (Try (Plug $D (Ap $raise* $v)) $x $e_2) (: $->eps (Subst $e_2 $x $v)))
               (list (Ap $delim (@Plug $D (Ap $capture (@Lam $k $e))))
                     (: $->eps (Ap (@Lam $k $e) (@Lam $x (Plug $D $x))))))))
   (P "我们看到, 异常处理器就是不把上下文" $D "捕获为延续的效应处理器. 定界延续的控制算子捕获的延续与效应处理器相同. "
      "然而, 接收这个延续的表达式来自程序中不同的地方: 在效应处理器的情形中来自处理器, 而在定界延续的情形中来自" :capture
      ". 形式语义中的这一细微差别导致了编程风格和便利性上的显著差别: 在处理效应的地方决定如何对待一个效应, 往往比在执行效应的地方决定更自然, 更灵活.")
   (H3. "效应处理器的CPS变换" #:id "sec86")
   (P "Hillerström等人 (2020) 把效应处理器的CPS变换定义为" (Ref "sec:control-delimited-CPS")
      "中描述的定界控制算子的CPS变换的扩展. 在定界控制的情形中, 嵌套在" $n "个定界符之内的表达式" $e "的变换结果" (Cps $e) "以"
      (&+ $n $1) "个定界延续" $k_0 ", " $..h ", " $k_n "为实参. 为了支持效应处理器, Hillerström等人 (2020) 把这种方法与"
      (Ref "sec:exceptions-ERS-CPS") "中的双管CPS结合起来: 每个定界延续" (_ $k $i) "被拆分为两个延续, 用于正常返回的值的" (_ $k $i)
      "和用于所执行的效应的" (_ $h $i) ". 因此, 嵌套在" $n "个效应处理器之内的表达式的CPS变换结果" (Cps $e) "应当被应用于"
      (&+ (&i* $2 $n) $2) "个延续:"
      (MB (Ap (Cps $e) $k_0 $h_0 $k_1 $h_1 $..h $k_n $h_n))
      "其中各个" (_ $k $i) "是正常延续, 各个" (_ $h $i) "是效应处理延续.")
   (P "对于核心FUN语言, CPS变换就是" (Ref "sec:CPS-transformation") "中熟悉的按值调用变换:"
      (MB (Tab "right left"
               (list (Cps $c) (: $= (Lam $k (Ap $k $c))))
               (list (Cps $x) (: $= (Lam $k (Ap $k $x))))
               (list (Cps (Lam $x $e)) (: $= (Lam $k (Ap $k (@Lam $x (Cps $e))))))
               (list (Cps (Ap $e_1 $e_2))
                     (: $= (Lam $k (Ap (Cps $e_1) (@Lam $v_1 (Ap (Cps $e_2) (@Lam $v_2 (Ap $v_1 $v_2 $k))))))))
               (list (Cps (If $e_1 $e_2 $e_3))
                     (: $= (Lam $k (Ap (Cps $e_1) (@Lam $v_1 (If $v_1 (Ap (Cps $e_2) $k) (Ap (Cps $e_3) $k))))))))))
   (P "注意, 变换后的项只作用于第一个值延续 (上面记作" $k_0 "的那个). 当" (Cps $e) "被完全应用于" (&+ (&i* $2 $n) $2)
      "个延续时, 其余" (&+ (&i* $2 $n) $1) "个延续不受核心FUN构造的变换影响. 例如, 下面是常量" $c "的完全应用的翻译:"
      (MB (Tab "right center left"
               (list (Ap (Cps $c) $k_0 $h_0 $k_1 $h_1 $..h $k_n $h_n) $=
                     (Ap (@Lam $k (Ap $k $c)) $k_0 $h_0 $k_1 $h_1 $..h $k_n $h_n))
               (list $ $-> (Ap $k_0 $c $h_0 $k_1 $h_1 $..h $k_n $h_n)))))
   (P "我们看到, 第一个正常延续" $k_0 "被应用于表达式的值" $c "以及延续栈的其余部分.")
   (P "下面是执行效应的CPS变换:"
      (MB (&= (Cps (Ap $perform* $e))
              (Ap (Cps $e) (@Lam $f (Lam $k (Lam $h (Ap $h (tu0 $f (Lam $x (Ap $k $x $h)))))))))))
   (P "变换后的代码首先把" $e "求值为一个值" $f ", 即效应的值. 然后它从延续栈中弹出第一个值延续" $k "和第一个效应延续" $h
      ", 并把" $h "应用于序对" (tu0 $f (Lam $x (Ap $k $x $h))) ". 这里, " (Lam $x (Ap $k $x $h)) "是被包装为函数的部分延续" $k
      ", 可供效应处理器使用. 当这个函数被应用时, " $k "以" $h "作为它的第一个延续. 这实现了深效应处理: 当延续被重新启动时, 当前的效应处理器"
      $h "保持在原位.")
   (P "例如, 考虑" (Ap $perform* $f) ", 其中" $f "是一个常量:"
      (MB (Tab "right center left"
               (list (Ap (Cps (Ap $perform* $f)) $k_0 $h_0 $k_1 $h_1 $..h $k_n $h_n) $ $)
               (list $ $= (Ap (@Lam $k (Ap $k $f)) (@Lam $f (Lam $k (Lam $h (Ap $h (tu0 $f (Lam $x (Ap $k $x $h)))))))
                              $k_0 $h_0 $k_1 $h_1 $..h $k_n $h_n))
               (list $ $->* (Ap $h_0 (tu0 $f (Lam $x (Ap $k_0 $x $h_0))) $k_1 $h_1 $..h $k_n $h_n)))))
   (P "之后, 延续函数" (Lam $x (Ap $k_0 $x $h_0)) "可以在一个不同的延续栈" (Ap $k_0^ $h_0^ $..h $k_m^ $h_m^) "中以值" $v "重新启动:"
      (MB (&->* (Ap (@Lam $x (Ap $k_0 $x $h_0)) $v $k_0^ $h_0^ $..h $k_m^ $h_m^)
                (Ap $k_0 $v $h_0 $k_0^ $h_0^ $..h $k_m^ $h_m^))))
   (P "延续" $k_0 "就像" (Ap $perform* $f) "返回了" $v "那样被调用, 带着原来的效应处理器" $h_0 " (因为是深效应处理), 后面跟着新的延续栈.")
   (P "最后, 下面是效应处理器的CPS变换:"
      (MB (&= (Cps (Handle $e $e_ret $e_eff))
              (Ap (Cps $e) (@Lam $v (Lam $h (Ap (Cps $e_ret) $v))) (Cps $e_eff)))))
   (P "效应处理器在向延续栈添加两个延续之后求值" (Cps $e) ": 一个值延续" (Lam $v (Lam $h (Ap (Cps $e_ret) $v)))
      ", 它从栈中弹出" $h " (新的处理器延续) 并求值" $e_ret "; 以及一个效应延续, 它就是处理器表达式" $e_eff "的变换结果.")
   (P "在" $e "不执行效应就归约到常量" $c "的情形中, 我们有如下求值:"
      (MB (Tab "right center left"
               (list (Ap (Cps (Handle $e $e_ret $e_eff)) $k_0 $h_0 $..h $k_n $h_n) $ $)
               (list $ $= (Ap (Cps $e) (@Lam $v (Lam $h (Ap (Cps $e_ret) $v))) (Cps $e_eff) $k_0 $h_0 $..h $k_n $h_n))
               (list $ $->* (Ap (@Lam $v (Lam $h (Ap (Cps $e_ret) $v))) $c (Cps $e_eff) $k_0 $h_0 $..h $k_n $h_n))
               (list $ $->* (Ap (Cps $e_ret) $c $k_0 $h_0 $..h $k_n $h_n)))))
   (P "在" $e "执行一个效应的情形中, " :perform "把效应延续, " (Em "即") (Cps $e_eff) ", 应用于由一个效应值和一个延续值构成的序对"
      (tu0 (_ $v $f) (_ $k $f)) ", 导致对"
      (MB (Ap (Cps $e_eff) (tu0 (_ $v $f) (_ $k $f)) $k_0 $h_0 $..h $k_n $h_n))
      "的求值, 这正是" $e_eff "对" (tu0 (_ $v $f) (_ $k $f)) "的应用.")
   (H3. "深入阅读" #:id "sec87")
   (P "Pretnar (2015) 的教程是对效应处理器编程的一个很好的入门. Dolan等人 (2017) 和Hillerström (2021, 第2章) "
      "说明了如何使用效应处理器来编写调度器和操作系统服务, 扩展了" (Ref "sec:handlers-threads") "中的多线程例子.")
   (P "目前, 效应处理器得到一种主流语言OCaml (" (Href "https://ocaml.org/" "https://ocaml.org")
      ") 以及三种实验性语言Eff (" (Href "https://www.eff-lang.org/" "https://www.eff-lang.org/") "), Effekt ("
      (Href "https://effekt-lang.org/" "https://effekt-lang.org/") ") 和Koka ("
      (Href "https://koka-lang.github.io/" "https://koka-lang.github.io")
      ") 的支持. 某些形式的效应处理也作为Haskell, JavaScript和其他语言的库提供. Sivaramakrishnan等人 (2021) 描述了OCaml中效应处理器的设计与实现. "
      "Koka的设计与实现在Leijen (2014), Leijen (2017), Xie和Leijen (2021) 中有所描述.")
   (H2. "单子" #:id "ch:monads")
   (P "单子是函数式语言中一种流行的编程模式: 它们允许程序员表达语言并不原生支持的效应, 例如Haskell中的可变状态和OCaml中的无界延续. "
      "单子也是一种强大的语义工具: 它们为编程语言中效应的传播和顺序化提供了一种通用的描述. "
      "本章对单子的介绍侧重于语义方面, 因为它们是" (Ref "ch:algebraic-effects") "中介绍的代数效应理论的出发点.")
   (H3. "语义与程序变换中的共性" #:id "sec:monads-commonalities")
   (P (B "指称语义")
      "的做法是把数学对象" (Den $s) "关联到句法对象, 例如命令式语言的语句" $s ". 正如" (Ref "sec:densem-reminder") "和"
      (Ref "sec:continuations-densem") "所示, 指称的domain取决于我们需要描述的编程语言的特性. 例如, 对于简单的命令式语言IMP, 我们考虑过四种不同的domain:"
      (MB (Tab "right left right"
               (list (Den $s) (&: $ (&-> $Store $Store)) (Lbl "1"))
               (list (Den $s) (&: $ (&-> $Store (&+ $Store (cur0 $bottom)))) (Lbl "2"))
               (list (Den $s) (&: $ (&-> $Store (@-> $Store (&+ $Store (cur0 $bottom))) (&+ $Store (cur0 $bottom)))) (Lbl "3"))
               (list (Den $s) (&: $ (&-> $Env $Store (@-> $Store (&+ $Store (cur0 $bottom))) (&+ $Store (cur0 $bottom)))) (Lbl "4")))))
   (P "在 (1) 中, 我们从一个简单的想法开始: 语句" $s "是一个" (Em "存储变换器") ", 其中存储把变量映射到值. 在 (2) 中, 我们加入"
      (Q "bottom") " (" $bottom ") 结果来解释不终止的循环. 在 (3) 中, 我们转向延续传递风格 (CPS), 它把语句" $s
      "的延续显式化. 最后, 在 (4) 中, 我们加入一个" (Em "环境") "作为参数, " (Em "例如") "用来把延续关联到代码标签.")
   (P "随着指称的domain改变, 基本语句的指称也随之改变, 尽管它们的直观语义保持不变. 例如, 下面是" :skip " ("
      (Q "什么也不做") ") 和" (&:= $x $e) " (赋值) 在上述四种domain中的指称:"
      (MB (Tab "right left left left right" #:attr* '((columnspacing "0.8em 2em 0.8em 0.8em"))
               (list (DenAp $skip $sigma) (: $= $sigma)
                     (DenAp (&:= $x $e) $sigma) (: $= (: $sigma (bra0 (&:= $x (DenAp $e $sigma))))) (Lbl "1), (2"))
               (list (DenAp $skip $sigma $k) (: $= (Ap $k $sigma))
                     (DenAp (&:= $x $e) $sigma $k) (: $= (Ap $k (: $sigma (bra0 (&:= $x (DenAp $e $sigma)))))) (Lbl "3"))
               (list (DenAp $skip $rho $sigma $k) (: $= (Ap $k $sigma))
                     (DenAp (&:= $x $e) $rho $sigma $k) (: $= (Ap $k (: $sigma (bra0 (&:= $x (DenAp $e $sigma)))))) (Lbl "4")))))
   (P "在所有情形中, " (Den $skip) "都原样返回初始存储" $sigma ", 而" (Den (&:= $x $e)) "返回更新了" $x
      "的值之后的" $sigma ", 但返回这些存储的方式各不相同.")
   (P "在顺序" (&\; $s_1 $s_2) "这样的控制结构的情形中, 这一现象更加明显."
      (MB (Tab "right left right"
               (list (DenAp (&\; $s_1 $s_2) $sigma) (: $= (Ap (Den $s_2) (@DenAp $s_1 $sigma))) (Lbl "1"))
               (list (DenAp (&\; $s_1 $s_2) $sigma)
                     (: $= (Cases (list $bottom (Txt "若" (&= (DenAp $s_1 $sigma) $bottom)))
                                  (list (Ap (Den $s_2) (@DenAp $s_1 $sigma)) (Txt "否则"))))
                     (Lbl "2"))
               (list (DenAp (&\; $s_1 $s_2) $sigma $k) (: $= (Ap (Den $s_1) $sigma (@Lam $sigma^ (DenAp $s_2 $sigma^ $k)))) (Lbl "3"))
               (list (DenAp (&\; $s_1 $s_2) $rho $sigma $k) (: $= (Ap (Den $s_1) $rho $sigma (@Lam $sigma^ (DenAp $s_2 $rho $sigma^ $k)))) (Lbl "4"))))
      "{译注: 原文 (3) 和 (4) 的右侧漏掉了" (Den $s_1) "的实参" $sigma " (以及" $rho "), 这里按" (Ref "sec:continuations-densem") "和" (Ref "sec50") "补上.}")
   (P "在所有情形中, " $s_1 "执行结束时的存储 (如果它终止的话) 成为" $s_2
      "执行的初始存储. 然而, 用数学语言表达这一直观有四种不同的方式.")
   (P "这时的问题是: " (Em "我们能否为赋值和顺序这样的基本构造给出指称语义, 使得当语义domain改变时, 语义方程可以保持不变?"))
   (P (B "程序变换") "是为编程语言给出语义的另一种方式, 方法是把它们翻译到更简单, 更好理解的语言. 例如, "
      (Ref "sec:CPS-transformation") "中的CPS变换阐明了函数式语言中按名调用与按值调用之间的区别.")
   (P "与指称语义的情形一样, 针对FUN这样的函数式语言的程序变换也有一些共性. 考虑" (Ref "sec:CPS-transformation")
      "中的按值调用CPS变换" $C:script ", " (Ref "sec:exceptions-ERS-CPS") "中的双管CPS变换" $C:script_2 ", 以及同样出自"
      (Ref "sec:exceptions-ERS-CPS") "的ERS (异常返回风格) 变换" $E:script
      ". {译注: 原文此处两次写作第8.4节, 应为第9.3节.} 下面是对常量, 变量和函数抽象的翻译:"
      (MB (Tab "right left right left right left"
               (list (Cps $c) (: $= (Lam $k (Ap $k $c))) (Cps $x) (: $= (Lam $k (Ap $k $x)))
                     (Cps (Lam $x $e)) (: $= (Lam $k (Ap $k (@Lam $x (Cps $e))))))
               (list (Cps2 $c) (: $= (Lam $k (Lam $k^ (Ap $k $c)))) (Cps2 $x) (: $= (Lam $k (Lam $k^ (Ap $k $x))))
                     (Cps2 (Lam $x $e)) (: $= (Lam $k (Lam $k^ (Ap $k (@Lam $x (Cps2 $e)))))))
               (list (Ers $c) (: $= (Ap $V:monospace $c)) (Ers $x) (: $= (Ap $V:monospace $x))
                     (Ers (Lam $x $e)) (: $= (Ap $V:monospace (@Lam $x (Ers $e))))))))
   (P "在所有情形中, 表达式的值都被立即作为结果返回, 但值的返回方式在三种变换之间各不相同: 把它传给延续 (" $C:script
      "), 或传给第一个延续 (" $C:script_2 "), 或把它包在一个" :V "构造子中 (" $E:script ").")
   (P "类似地, 下面是对函数应用的翻译:"
      (MB (Tab "right left"
               (list (Cps (Ap $e_1 $e_2))
                     (: $= (Lam $k (Ap (Cps $e_1) (@Lam $f (Ap (Cps $e_2) (@Lam $v (Ap $f $v $k))))))))
               (list (Cps2 (Ap $e_1 $e_2))
                     (: $= (Lam $k (Lam $k^ (Ap (Cps2 $e_1) (@Lam $f (Ap (Cps2 $e_2) (@Lam $v (Ap $f $v $k $k^)) $k^)) $k^)))))
               (list (Ers (Ap $e_1 $e_2))
                     (: $= (split2 $match* (Ers $e_1) $with* (alt (Case (Ap $E:monospace $x) (Ap $E:monospace $x)) (&-> (Ap $V:monospace $f) $)))))
               (list $ (Ind 2
                          (Match (Ers $e_2) (Case (Ap $E:monospace $x) (Ap $E:monospace $x)) (Case (Ap $V:monospace $v) (Ap $f $v))))))))
   (P "三种变换都先求值函数" $e_1 ", 把它的值绑定到变量" $f ", 然后求值实参" $e_2 ", 把它的值绑定到" $v ", 最后把" $f "应用于"
      $v ". 这些变换的区别在于它们如何绑定一次求值所产生的值, 以及如何处理产生异常的求值. "
      "{译注: 原文" (Cps2 (Ap $e_1 $e_2)) "最内层的应用写作" (Ap $f $v $k) ". 在双桶CPS中, 函数同时接受值延续和异常延续 (见"
      (Ref "sec:exceptions-ERS-CPS") "), 应为" (Ap $f $v $k $k^) ", 这里已改正.}")
   (P "这时的问题是: " (Em "尽管这些变换以不同的方式表示计算, 并处理不同的语言扩展, 我们能否在多个程序变换之间共享函数抽象和函数应用等基本构造的变换定义?"))
   (H3. "单子与计算lambda演算" #:id "sec:monads-comput-lc")
   (P "Eugenio Moggi通过引入" (Em "计算lambda演算") "及其基于" (Em "单子")
      "的范畴语义, 对上面两个问题给出了肯定的回答 (Moggi, 1989; Moggi, 1991). 计算lambda演算旨在充当指称语义和程序变换的"
      (Q "元语言") ": 它是书写指称方程" (&= (Den $s) $..h) "和变换方程" (&= (Cps $e) $..h) "右侧的语言.")
   (P (B "句法. ")
      "我们对计算lambda演算使用如下句法:"
      (CTable
       (Row "值:" $v $::= $c "常量")
       (Row "" "" $\| $x "变量")
       (Row "" "" $\| (Lam $x $M) "函数抽象")
       (Row "计算:" (&cm $M $N) $::= (Ap $v_1 $v_2) "函数应用")
       (Row "" "" $\| (If $v $M $N) "条件")
       (Row "" "" $\| (Ap $val* $v) "平凡计算")
       (Row "" "" $\| (Do $x $M $N) "计算的顺序化")
       (Row "" "" $\| $..h "单子特定的操作")))
   (P "这种句法在" (Em "值") "和" (Em "计算") "之间保持严格的区分. 值是计算产生的最终结果; 计算是最终产生值的过程, 但在途中可能执行各种"
      (Em "效应") ", 例如发散 (不终止), 输入输出, 异常, 回溯 (非确定性), 等等. 用Paul Blain Levy令人难忘的话来说: "
      (Q "值存在; 计算行事") ".")
   (P "值包括常量 (Boolean值, 整数, 等等), 变量和函数抽象. 计算包括函数应用和" :if "-" :then "-" :else
      "条件. 由于应用的函数部分和实参部分都被强制为值, 应用使用按值调用, 并且对求值顺序不敏感. " (Ap $val* $v) "是立即产生值" $v
      "的平凡计算. " (Do $x $M $N) "顺序地执行计算" $M "和" $N ", 在" $N "的执行期间" $x "被绑定到" $M
      "产生的值. 这负责传播效应. 通过添加更多计算的构造子, 可以产生不同种类的效应, 如" (Ref "sec:monads-examples") "所示.")
   (P (B "类型. ")
      "值与计算之间的区分在计算lambda演算的类型系统中也很明显, 其中类型" (Ap $T $A) "表示产生类型为" $A "的值的计算."
      (CTable
       (Row "值类型:" $A $::= $iota (Span "基本类型 (" :bool ", " :int ", " $..h ")"))
       (Row "" "" $\| (&-> $A $B) "函数类型")
       (Row "计算类型:" $B $::= (Ap $T $A) (Span "产生" $A "值的计算"))))
   (P "图" (Href "#fig:monads-comput-lc-typing" "11.1") "总结了类型规则.")
   (Div #:attr* '((id "fig:monads-comput-lc-typing"))
        (MB ((&split 2) (Ty Γ (&: $x (app Γ $x)))
                        (Ty Γ (&: $true $boolk))
                        (Ty Γ (&: $false $boolk))
                        (Rule (Ty Γ (&: $x $A) (&: $M $B)) (Ty Γ (&: (Lam $x $M) (&-> $A $B))))))
        (MB ((&split 2) (Rule (Ty Γ (&: $v_1 (&-> $A $B))) (Ty Γ (&: $v_2 $A)) (Ty Γ (&: (Ap $v_1 $v_2) $B)))
                        (Rule (Ty Γ (&: $v $boolk)) (Ty Γ (&: $M $B)) (Ty Γ (&: $N $B)) (Ty Γ (&: (If $v $M $N) $B)))))
        (MB ((&split 2) (Rule (Ty Γ (&: $v $A)) (Ty Γ (&: (Ap $val* $v) (Ap $T $A))))
                        (Rule (Ty Γ (&: $M (Ap $T $A))) (Ty Γ (&: $x $A) (&: $N $B)) (Ty Γ (&: (Do $x $M $N) $B)))))
        (Center "图11.1: 计算lambda演算的类型规则."))
   (P (B "Kleisli三元组. ")
      "在计算lambda演算中, 不同类型的效应可以通过对类型构造子" $T "的不同解释来建模. 例如, " (&= (Ap $T $X) $X)
      "给出一个没有效应的纯语言, 其中计算就是一个值; 而" (&= (Ap $T $X) (app $P:script $X)) " (" $X
      "的集合) 建模非确定性, 其中计算产生一个可能值的集合.")
   (P $T "的任何解释都必须伴有适当的" :ret "和" :bind "操作: 对所有类型" $X ", " $Y ","
      (MB (Tab "right left"
               (list $ret* (&: $ (&-> $X (Ap $T $X))))
               (list $bind* (&: $ (&-> (Ap $T $X) (@-> $X (Ap $T $Y)) (Ap $T $Y)))))))
   (P (Ap $ret* $v) ", 在Moggi (1991) 中也写作" (app $eta $v) ", 把一个值注入到计算的世界中. 它定义了计算lambda演算中"
      (Ap $val* $v) "构造的语义.")
   (P (Ap $bind* $M $F) ", 在Moggi (1991) 中也写作" (app (^ $F $star) $M) ", 把一个从值到计算的函数"
      (&: $F (&-> $X (Ap $T $Y))) "变换为一个从计算到计算的函数" (&: (^ $F $star) (&-> (Ap $T $X) (Ap $T $Y)))
      ", 并把它应用于计算" $M ". 于是, " (Do $x $M $N) "的语义由" (Ap $bind* $M (@Lam $x $N)) "给出.")
   (P "合在一起, " (tu0 $T $ret* $bind*) "必须构成一个所谓的" (Em "Kleisli三元组") ". 特别地, " :ret "和"
      :bind "必须满足如下三条定律:"
      (MB (Tab "right left right"
               (list (Ap $bind* (@Ap $ret* $v) $F) (: $= (Ap $F $v)) (Lbl "M1"))
               (list (Ap $bind* $M (@Lam $x (Ap $ret* $x))) (: $= $M) (Lbl "M2"))
               (list (Ap $bind* (@Ap $bind* $M $F) $G) (: $= (Ap $bind* $M (@Lam $x (Ap $bind* (@Ap $F $x) $G)))) (Lbl "M3")))))
   (P "粗略地说, (M1) 和 (M2) 说明" :ret "是" :bind "的中性元, 而 (M3) 说明" :bind "是结合的.")
   (P "由于下面给出的原因, Kleisli三元组的这三条定律在编程语言领域被称为" (Q "三条单子定律") ".")
   (P (B "与单子的联系. ")
      "在范畴论中, 一个" (Em "单子") "是一个三元组" (tu0 $T $eta $mu) ", 其中" $T "是一个函子, 并且"
      (MB (Tab "right left"
               (list (app $T $f) (: $: (&-> (Ap $T $X) (Ap $T $Y)) (Side "若" (&: $f (&-> $X $Y)))))
               (list $eta (&: $ (&-> $X (Ap $T $X))))
               (list $mu (&: $ (&-> (Ap $T (@Ap $T $X)) (Ap $T $X))))
               (list (&\; $eta $mu) (: $= (It "id") $= (&\; (app $T $eta) $mu)))
               (list (&\; (app $T $mu) $mu) (: $= (&\; $mu $mu))))))
   (P "为了直观, 可以把" $T "想象为一个容器类型, 例如" (&= (Ap $T $X) (app $P:script $X)) " (" $X "的集合). 那么, " $eta
      "就是把一个元素" $x "注入到一个单元素容器" (cur0 $x) "中, 而" $mu "是把容器的容器" (Q "压平") "为一个容器:"
      (MB (&= (app $mu $M) (Union (&in $x $M) $x))))
   (P "给定一个单子 " (tu0 $T $eta $mu) ", 我们可以通过取下面的定义, 在" $T "上定义一个Kleisli三元组"
      (MB (Tab "right left"
               (list (Ap $ret* $v) (: $= (app $eta $v)))
               (list (Ap $bind* $a $f) (: $= (app $mu (Ap (app $T $f) $a)))))))
   (P "对称地, 给定一个Kleisli三元组" (tu0 $T $ret* $bind*) ", 我们可以通过取下面的定义, 在" $T "上定义一个单子"
      (MB (Tab "right left"
               (list (app $T $f) (: $= (Lam $M (Ap $bind* $M (@Lam $x (app $ret* (Ap $f $x)))))))
               (list (app $eta $v) (: $= (Ap $ret* $v)))
               (list (app $mu $M) (: $= (Ap $bind* $M (@Lam $x $x)))))))
   (P "单子与Kleisli三元组之间的联系如此紧密, 以至于编程语言领域的人用" (Q "单子") "一词来指Kleisli三元组: "
      "编程语言中的单子是一个配备了满足上述三条定律 (M1), (M2) 和 (M3) 的" :ret "和" :bind "操作的类型构造子" $T ".")
   (P (B "等式理论. ")
      "为计算lambda演算给出归约语义并没有多大用处: 这样的语义会在很大程度上依赖于用来解释" :val "和" :do
      "的特定单子. 相反, Moggi (1991) 为计算lambda演算发展了一套" (Em "等式理论") ", 它可以证明两个项在计算上是等价的. 项之间的等价记作"
      $equiv ", 它是一个包含如下规则的同余关系:"
      (MB (Tab "right left right"
               (list (Ap (@Lam $x $M) $v) (: $equiv (Subst $M $x $v)) (Lbl "&beta;"))
               (list (If $true $M $N) (: $equiv $M) $)
               (list (If $false $M $N) (: $equiv $N) $)
               (list (Do $x (Ap $val* $v) $M) (: $equiv (Subst $M $x $v)) (Lbl "M1"))
               (list (Do $x $M (Ap $val* $x)) (: $equiv $M) (Lbl "M2"))
               (list (Do $x (@Do $y $M $N) $P) (: $equiv (Do $y $M (@Do $x $N $P))) (Lbl "M3")))))
   (P "前三条等价是函数应用和条件语句的熟悉的归约规则的" (Q "对称化") "版本. 后三条等价就是三条单子定律.")
   (H3. "单子的例子" #:id "sec:monads-examples")
   (P "我们现在描述几个实现各种效应的单子. 每个单子由它的Kleisli三元组" (tu0 $T $ret* $bind*)
      "以及它添加到计算lambda演算中的特定操作来描述, 例如异常单子的异常抛出和异常处理.")
   (P (B "部分性. ")
      (MB (Tab "right center left"
               (list (Ap $T $X) $= (&+ $X (cur0 $bottom)))
               (list (Ap $ret* $v) $= $v)
               (list (Ap $bind* $M $F) $= (Cases (list $bottom (Txt "若" (&= $M $bottom))) (list (Ap $F $M) (Txt "否则")))))))
   (P "部分性单子支持不终止的计算, 用特殊的" (Q "bottom") "结果" $bottom "来表示它们. 这个单子中典型的操作是一个不动点组合子"
      (MB (&: $fix (&-> (@-> (@-> $A (Ap $T $B)) (@-> $A (Ap $T $B))) (@-> $A (Ap $T $B)))))
      "这个单子也可以用来表示致命错误, 其中" $bottom "表示一个不可捕获的异常.")
   (P (B "非确定性. ")
      (MB (Tab "right center left"
               (list (Ap $T $X) $= (: (app $P:script $X) (Side "(" $X "的集合)")))
               (list (Ap $ret* $v) $= (cur0 $v))
               (list (Ap $bind* $M $F) $= (Union (&in $v $M) (Ap $F $v))))))
   (P "非确定性单子支持可以产生多个不同结果的计算, 例如随机抽取, 也支持失败而不产生结果的计算. 计算被表示为值的集合. 这个单子的操作包括"
      :choose " (非确定性选择) 和" :fail " (失败)."
      (MB (Tab "right center left right center left" #:attr* '((columnspacing "0.8em 0.8em 3em 0.8em 0.8em"))
               (list $choose $: (&-> (Ap $T $A) (Ap $T $A) (Ap $T $A))
                     $fail $: (Ap $T $A))
               (list (Ap $choose $M $N) $= (&cup $M $N) $ $fail $= $empty))))
   (P (B "异常. ")
      (MB (Tab "right center left"
               (list (Ap $T $X) $= (&+ $X $Exn))
               (list (Ap $ret* $v) $= (Inj $1 $v))
               (list (Ap $bind* (@Inj $1 $v) $F) $= (Ap $F $v))
               (list (Ap $bind* (@Inj $2 $e) $F) $= (Inj $2 $e)))))
   (P "异常单子支持要么产生一个值, 要么抛出一个异常的计算. " (Ap $bind* $M $F) "传播" $M "抛出的异常, 跳过" $F
      "的求值. 主要的操作是" :raise ", 用来抛出一个异常, 以及" :handle ", 用来捕获并处理一个计算中产生的异常:"
      (MB (Tab "right center left right center left" #:attr* '((columnspacing "0.8em 0.8em 3em 0.8em 0.8em"))
               (list (Tt "raise") $: (&-> $Exn (Ap $T $A))
                     (Tt "handle") $: (&-> (Ap $T $A) (@-> $Exn (Ap $T $A)) (Ap $T $A)))
               (list (Ap (Tt "raise") $e) $= (Inj $2 $e)
                     (Ap (Tt "handle") $M $F) $=
                     (Cases (list (Inj $1 $v) (Txt "若" (&= $M (Inj $1 $v))))
                            (list (Ap $F $v) (Txt "若" (&= $M (Inj $2 $v)))))))))
   (P (B "延续. ")
      (MB (Tab "right center left"
               (list (Ap $T $X) $= (&-> (@-> $X $Res) $Res))
               (list (Ap $ret* $v) $= (Lam $k (Ap $k $v)))
               (list (Ap $bind* $M $F) $= (Lam $k (Ap $M (@Lam $x (Ap $F $x $k))))))))
   (P "延续单子把类型为" (Ap $T $A) "的计算的延续显式化为一个函数" (&-> $A $Res) ", 其中" $Res
      "是整个程序结果的类型. 这个单子支持" :callcc "这样的控制算子:"
      (MB (Tab "right center left right center left" #:attr* '((columnspacing "0.8em 0.8em 3em 0.8em 0.8em"))
               (list (Tt "callcc") $: (&-> (@-> (Ap $Cont $A) (Ap $T $A)) (Ap $T $A))
                     (Tt "throw") $: (&-> (Ap $Cont $A) $A (Ap $T $B)))
               (list (Ap (Tt "callcc") $F) $= (Lam $k (Ap $F $k $k))
                     (Ap (Tt "throw") $k $v) $= (Lam $k^ (Ap $k $v))))))
   (P "我们把期待类型为" $A "的值的延续的类型" (&-> $A $Res) "记作" (Ap $Cont $A) ".")
   (P (B "可变状态. ")
      (MB (Tab "right center left"
               (list (Ap $T $X) $= (&-> $Store (&c* $X $Store)))
               (list (Ap $ret* $v) $= (Lam $sigma (tu0 $v $sigma)))
               (list (Ap $bind* $M $F) $= (Lam $sigma (Let (tu0 $x $sigma^) (Ap $M $sigma) (Ap $F $x $sigma^)))))))
   (P "状态单子支持命令式变量和可变数据结构. 内存状态由一个存储表示: 一个从内存位置到其当前值的映射. "
      "一个计算以其初始存储作为额外的参数, 并以其最终存储作为额外的结果返回. " (Ap $bind* $M $F) "操作在求值中传递存储, 把"
      $M "的最终存储作为初始存储交给" $F ".")
   (P "状态单子中典型的操作是" :get ", 用来读取一个引用 (内存位置) 的当前值, 以及" :set ", 用来更新一个引用的值."
      (MB (Tab "right center left right center left" #:attr* '((columnspacing "0.8em 0.8em 3em 0.8em 0.8em"))
               (list $get $: (&-> (Ap $RefT $A) (Ap $T $A))
                     $set $: (&-> (Ap $RefT $A) $A (Ap $T $UnitT)))
               (list (Ap $get $ell) $= (Lam $sigma (tu0 (app $sigma $ell) $sigma))
                     (Ap $set $ell $v) $= (Lam $sigma (tu0 $unit* (Upd $sigma $ell $v))))))
      "{译注: 原文" :set "的类型写作" (&-> (Ap $RefT $A) $A (Ap $T $A)) ", 但" :set "返回的是"
      (Code "()") ", 所以应为" (Ap $T $UnitT) ".}")
   (P (B "环境. ")
      (MB (Tab "right center left"
               (list (Ap $T $X) $= (&-> $Env $X))
               (list (Ap $ret* $v) $= (Lam $rho $v))
               (list (Ap $bind* $M $F) $= (Lam $rho (Ap $F (@Ap $M $rho) $rho))))))
   (P "环境单子, 也称为reader单子, 是状态单子的一个更简单的版本, 其中计算以一个环境" $rho
      " (一个从引用到值的映射) 为实参, 但不返回修改后的环境. 因此, " (Ap $bind* $M $F) "把同一个环境" $rho "传给" $M "和" $F ".")
   (P "典型的环境单子操作是" (Ap $lookup $ell) ", 用来取得环境中与" $ell "相关联的值, 以及"
      (Ap $assign $ell $v $M) ", 用来在求值" $M "所用的环境中临时把" $ell "设为" $v "."
      (MB (Tab "right center left right center left" #:attr* '((columnspacing "0.8em 0.8em 3em 0.8em 0.8em"))
               (list $lookup $: (&-> (Ap $RefT $A) (Ap $T $A))
                     $assign $: (&-> (Ap $RefT $A) $A (Ap $T $B) (Ap $T $B)))
               (list (Ap $lookup $ell) $= (Lam $rho (app $rho $ell))
                     (Ap $assign $ell $v $M) $= (Lam $rho (Ap $M (Upd $rho $ell $v)))))))
   (P (B "输出. ")
      (MB (Tab "right center left"
               (list (Ap $T $X) $= (&c* $X $StringT))
               (list (Ap $ret* $v) $= (tu0 $v $epsilon))
               (list (Ap $bind* $M $F) $= (Let (tu0 $x $w_1) $M (Let (tu0 $y $w_2) (Ap $F $x) (tu0 $y (: $w_1 $. $w_2))))))))
   (P "输出单子, 也称为writer单子或日志单子, 收集计算期间输出的字符串. " :ret "产生空输出" $epsilon ", 而"
      (Ap $bind* $M $F) "连接" $M "和" $F "产生的输出. 这个单子中典型的操作是" :print ", 用来输出给定的字符串:"
      (MB (Tab "right center left"
               (list (Tt "print") $: (&-> $StringT (Ap $T $UnitT)))
               (list (Ap (Tt "print") $s) $= (tu0 $unit* $s))))
      "writer单子可以使用任何幺半群 (配备了一个连接运算和一个单位元的类型) 来代替字符串.")
   (P (B "概率. ")
      "对于非确定性的计算, 我们还可以为计算的可能结果指派概率. 例如, 我们可以提供一个有偏的掷硬币操作" (Ap $flip $p)
      ", 它以概率" $p "返回" :true ", 以概率" (&- $1 $p) "返回" :false ".")
   (P "分布单子通过为每个可能的结果值指派一个概率来扩展非确定性单子. 于是, 可能结果的集合" (app $P:script $X) "变成一个函数"
      (&-> $X $01) ", 它对每个" (&: $x $X) "给出得到" $x "作为结果的概率. 这些概率之和必须为1."
      (MB (Tab "right center left"
               (list (Ap $T $X) $= (&-> $X $01))
               (list (Ap $ret* $v) $= (Lam $x (If (&= $x $v) $1 $0)))
               (list (Ap $bind* $M $F) $= (Lam $x (sum $v (&d* (Ap $M $v) (Ap $F $v $x)))))
               (list (Ap $flip $p) $= (Lam $x (If $x $p (&- $1 $p)))))))
   (P "特别地, " (Ap $bind* $M $F) "返回值" $x "的概率是, 对所有中间值" $v "求和: " $M "返回" $v "且" (Ap $F $v) "返回" $x "的联合概率.")
   (P "期望单子通过把延续当作可能结果集合" (app $P:script $X) "上的一个测度" (&: $mu (&-> $X $01))
      "来扩展延续单子. (这种方法的例子见" (Ref "sec:cps-counting") ".)"
      (MB (Tab "right center left"
               (list (Ap $T $X) $= (&-> (@-> $X $01) $01))
               (list (Ap $ret* $v) $= (Lam $mu (Ap $mu $v)))
               (list (Ap $bind* $M $F) $= (Lam $mu (Ap $M (@Lam $x (Ap $F $x $mu)))))
               (list (Ap $flip $p) $= (Lam $mu (&+ (&d* $p (Ap $mu $true)) (&d* (@- $1 $p) (Ap $mu $false))))))))
   (P (B "组合效应的单子. ")
      "不存在组合两个单子的一般构造. 然而, 给定两个或更多我们想同时支持的效应, 通常很容易想出一个合适的单子. "
      "下面是一些组合效应的单子的例子. (我们把" :ret "和" :bind "的定义留给读者作为练习.)"
      (Ul (Li "状态与异常: " (&= (Ap $T $X) (&-> $State (&c* (@+ $X $Exn) $State))))
          (Li "状态与延续: " (&= (Ap $T $X) (&-> $State (@-> $X $State $Res) $Res)))
          (Li "异常与延续, 使用" (Ref "sec:exceptions-ERS-CPS") "中的双管CPS方法: "
              (&= (Ap $T $X) (&-> (@-> $X $Res) (@-> $Exn $Res) $Res))
              " {译注: 原文此处写作第8.4节, 应为第9.3节.}")
          (Li "非确定性与延续, 使用" (Ref "sec:cps-backtracking") "中" (Q "成功延续与失败延续的方法") ": "
              (&= (Ap $T $X) (&-> (@-> $X (@-> $UnitT $Res) $Res) (@-> $UnitT $Res) $Res))
              ". 这里, " (&-> $UnitT $Res) "是失败延续, 而" (&-> $X (@-> $UnitT $Res) $Res) "是成功延续.")))
   (P "另一种做法是, 可以用一个" (Em "单子变换器") "把一个单子的特性添加到作为实参交给该变换器的任何单子上. 例子见Newbern等人 (2025).")
   (H3. "单子变换" #:id "sec92")
   (P "单子变换把一个函数式语言翻译到计算lambda演算中. 下面是核心FUN语言表达式" $e "的翻译" (Mon $e) ":"
      (MB (Tab "right left"
               (list (Mon $c) (: $= (Ap $val* $c)))
               (list (Mon $x) (: $= (Ap $val* $x)))
               (list (Mon (Lam $x $e)) (: $= (Ap $val* (@Lam $x (Mon $e)))))
               (list (Mon (Ap $e_1 $e_2)) (: $= (Do $f (Mon $e_1) (Do $v (Mon $e_2) (Ap $f $v)))))
               (list (Mon (If $e_1 $e_2 $e_3)) (: $= (Do $b (Mon $e_1) (If $b (Mon $e_2) (Mon $e_3))))))))
   (P "这个翻译不依赖于用来给出计算lambda演算中" :val "和" :do "构造含义的特定单子. 然而, 如果我们使用延续单子, "
      (Ap $val* $v) "就变成" (Lam $k (Ap $k $v)) ", 而" (Do $x $M $N) "变成" (Lam $k (Ap $M (@Lam $x (Ap $N $k))))
      ", 我们就重新得到了按值调用CPS变换" $C:script ". 类似地, 如果我们使用异常单子, 就重新得到了ERS变换" $E:script ".")
   (P (B "按值调用与按名调用. ")
      "虽然与目标单子无关, 但一个单子变换刻画了一种特定的求值策略. 上面的变换" $M:script "实现的是按值调用: 函数应用" (Ap $e_1 $e_2)
      "的实参" $e_2 "在被传给函数" $e_1 "之前被 (用一个" :do "绑定) 归约为值; 因此, 变量" $x "被绑定到值. 与之相对, 下面是一个实现按名调用的单子翻译"
      (Cbn $e) ":"
      (MB (Tab "right left"
               (list (Cbn $c) (: $= (Ap $val* $c)))
               (list (Cbn $x) (: $= (Ap $x $unit*)))
               (list (Cbn (Lam $x $e)) (: $= (Ap $val* (@Lam $x (Cbn $e)))))
               (list (Cbn (Ap $e_1 $e_2)) (: $= (Do $f (Cbn $e_1) (Ap $f (@Lam $unit* (Cbn $e_2))))))
               (list (Cbn (If $e_1 $e_2 $e_3)) (: $= (Do $b (Cbn $e_1) (If $b (Cbn $e_2) (Cbn $e_3))))))))
   (P "按名调用的本质在于, 变量被绑定到计算而不是值, 并且函数应用" (Ap $e_1 $e_2) "的实参" $e_2 "以" (Cbn $e_2)
      "的形式不经求值地传递. 为了适应我们的计算lambda演算的句法限制, 我们需要传递thunk" (Lam $unit* (Cbn $e_2)) "而不是计算"
      (Cbn $e_2) ", 并把这些thunk应用于" (Code "()") "以恢复底层的计算. 这与我们在" (Ref "sec:fun-FUN")
      "中用来在按值调用语言中编码按名调用的技巧相同.")
   (P (B "向FUN添加效应. ")
      "在保持核心FUN语言的翻译不变的同时, 我们可以向翻译中添加情形, 以处理FUN的新构造扩展. 例如, 为了用可能发散的递归函数定义扩展FUN, 我们添加如下情形:"
      (MB (&= (Mon (split2 $let $rec (&= (Ap $f $x) $e_1) $in* $e_2))
              (Do $f (app $fix (Lam $f (Lam $x (Mon $e_1)))) (Mon $e_2))))
      "并在一个部分性单子中解释变换后的项. "
      "{译注: 按照上文" (Code "fix") "的类型, " (app $fix (Lam $f (Lam $x (Mon $e_1)))) "是一个类型为"
      (&-> $A (Ap $T $B)) "的值, 而不是计算, 所以严格说来不能直接写在" (Do $f $..h $..h) "中. 可以改写为"
      (Ap (@Lam $f (Mon $e_2)) (@ (app $fix (Lam $f (Lam $x (Mon $e_1)))))) ", 或者把它包在" :ret "里. 原文如此.} "
      "类似地, 为了用异常处理扩展FUN, 我们向翻译中添加两种情形:"
      (MB (Tab "right left"
               (list (Mon (Ap $raise* $e)) (: $= (Do $v (Mon $e) (Ap (Tt "raise") $v))))
               (list (Mon (Try $e_1 $x $e_2)) (: $= (Ap (Tt "handle") (Mon $e_1) (@Lam $x (Mon $e_2)))))))
      "并在一个异常单子中解释变换后的项.")
   (P (B "类型. ")
      "单子变换" $M:script "保持可以指派给源FUN项的简单类型, 意思如下:"
      (MB ((&split 1) (Txt "若" (Ty Γ (&: $e $tau)) ", 则")
                      (Ty (Up* Γ) (&: (Mon $e) (Ap $T (Up* $tau))))))
      "这里, " (Up* $tau) "是把简单类型" $tau "中的函数结果类型都加上前缀" $T "后得到的类型:"
      (MB ((&split 3) (&= (Up* $iota) $iota)
                      (&= (Up* (@-> $sigma $tau)) (&-> (Up* $sigma) (Ap $T (Up* $tau)))))))
   (P "特别地, 例如, 如果" $e "是一个类型为" :bool "的封闭程序, 那么它的单子翻译" (Mon $e) "是一个类型为"
      (Ap $T $boolk) "的封闭程序.")
   (P "按名调用变换" $N:script "也保持简单类型. 与按值调用的唯一区别是, 自由变量和函数实参现在是挂起的计算, 所以它们的类型必须加上前缀"
      (&-> $unitk $T) ". 更精确地说:"
      (MB ((&split 1) (Txt "若" (Ty Γ (&: $e $tau)) ", 则")
                      (Ty (UUp Γ) (&: (Cbn $e) (Ap $T (Up* $tau))))))
      "其中"
      (MB (Tab "right center left"
               (list (Up* $iota) $= $iota)
               (list (Up* (@-> $sigma $tau)) $= (&-> (UUp $sigma) (Ap $T (Up* $tau))))
               (list (UUp $tau) $= (&-> $unitk (Ap $T (Up* $tau))))))
      "{译注: 原文此处的类型判断写作" (Mon $e) ", 应为" (Cbn $e) ".}")
   (P (B "语义保持. ")
      "单子变换" $M:script "保持FUN的按值调用语义, 变换" $N:script "也保持按名调用语义.")
   ((Theorem #:id "monads:preservation")
    "对于所有的项" $e "和常量" $c ","
    (Ul (Li "若" (&->v* $e $c) ", 则" (&equiv (Mon $e) (Ap $val* $c)))
        (Li "若" (&->n* $e $c) ", 则" (&equiv (Cbn $e) (Ap $val* $c)))))
   (P "我们概述按值调用情形的证明. 首先, 我们定义FUN值" $v "的翻译" (OverBar $v) "为"
      (MB ((&split 3) (&= (OverBar $c) $c) (&= (OverBar (Lam $x $e)) (Lam $x (Mon $e)))))
      "这一定义使我们可以加强论断: 如果" (&->v* $e $v) "且" $v "是一个值, 那么" (&equiv (Mon $e) (Ap $val* (OverBar $v))) ".")
   (P "其次, 我们证明" $M:script "的两条有用的句法性质: 若" $v "是一个值, 则"
      (MB (Tab "right left right"
               (list (Mon $v) (: $= (Ap $val* (OverBar $v))) (Lbl "A"))
               (list (Mon (Subst $e $x $v)) (: $= (Subst (Mon $e) $x (OverBar $v))) (Lbl "B")))))
   (P "最后, 我们证明如果" (&->v $e $e^) ", 那么" (&equiv (Mon $e) (Mon $e^)) ". 结果由" $equiv
      "的传递性以及性质 (A) 和 (B) 得出. 我们展示β归约的情形."
      (MB (Tab "right left right"
               (list (Mon (Ap (@Lam $x $e) $v)) (: $= (Do $f (Mon (Lam $x $e)) (Do $y (Mon $v) (Ap $f $y)))) $)
               (list $ (: $= (Do $f (Ap $val* (@Lam $x (Mon $e))) (Do $y (Ap $val* (OverBar $v)) (Ap $f $y)))) (Txt "(由A)"))
               (list $ (: $equiv (Do $y (Ap $val* (OverBar $v)) (Ap (@Lam $x (Mon $e)) $y))) (Txt "(由M1)"))
               (list $ (: $equiv (Ap (@Lam $x (Mon $e)) (OverBar $v))) (Txt "(由M1)"))
               (list $ (: $equiv (Subst (Mon $e) $x (OverBar $v))) (Txt "(由&beta;)"))
               (list $ (: $= (Mon (Subst $e $x $v))) (Txt "(由B)")))))
   (H3. "单子编程" #:id "sec93")
   (P "延续最初是作为一种语义工具引入的 (" (Ref "ch:continuations") "), 但很快就在函数式语言中以延续传递风格编程而流行起来 ("
      (Ref "ch:progr-cont") "). 类似地, 单子由Moggi (1989) 作为一种语义工具引入, 但随着Wadler (1992) 以及Haskell语言社区的工作, "
      "很快成为一种重要的函数式编程技术. 在这种单子风格的编程中, 程序以纯函数式的风格编写, 引用一个单子的" :ret ", "
      :bind "和特定操作, 然后与该单子的一个适当的实现链接起来, 这些实现通常由标准库提供.")
   (P (B "使用非原生的效应. ")
      "在函数式编程中使用单子的第一个原因, 是提供所用函数式语言并不原生支持的效应. 例如, Haskell是一种纯函数式语言, "
      "所以它原生支持部分性 (一般递归函数), 但不支持其他效应. 输入/输出, 可变状态, 错误/异常以及控制算子都是通过标准库中定义的单子提供的 (Newbern等人, 2025). "
      "这些单子中有些是用纯Haskell实现的; 另一些, 例如IO单子, 使用命令式的实现, 并有编译器和运行时系统的特殊支持, 但单子接口保证了它们的行为就像纯函数式实现一样.")
   (P "再举一个例子, OCaml原生支持I/O, 可变状态和异常, 但在OCaml 5引入效应处理器之前并不提供控制算子. "
      "在此之前, 用于轻量级线程和异步I/O的Lwt和Async库依赖于一种使用延续单子的单子编程风格 (Vouillon, 2008).")
   (P "最后, 面向证明的函数式语言F*原生只支持纯的, 终止的程序. 所有效应, 包括部分性 (一般递归), 都通过一个单子的层次结构提供, "
      "这个层次结构也组织了函数被规范和验证的方式 (Swamy等人, 2016).")
   (P (B "用单子组织程序. ")
      "单子鼓励这样一种编程风格: 一些低层细节被单子隐藏起来, 从而突出代码的高层结构.")
   (P "例如, 许多枚举问题最好表达为列表单子中的非确定性计算. 考虑构造一个给定列表的所有排列的列表的问题. 下面是一个直接的, 非单子的Haskell解法:"
      (CodeB "permut :: [a] -> [[a]]
permut [] = [[]]
permut (x:xs) = concat (map (insert x) (permut xs))
insert :: a -> [a] -> [[a]]
insert x [] = [[x]]
insert x (y:ys) = (x:y:ys) : map (y:) (insert x ys)"))
   (P "由于有着对列表的列表的各种操作, 这段代码做了什么并不是一目了然的. 下面是同一个算法, 重新表达为在List单子中执行的非确定性计算 ("
      (Q "找出给定列表的任意一个排列") "):"
      (CodeB "permut :: [a] -> [[a]]
permut [] = [[]]
permut (x:xs) = do ys &lt;- permut xs; insert x ys"))
   (P "上面的代码更容易读懂: 为了找到" (Code "x:xs") "的一个排列, 找到" (Code "xs") "的一个排列" :ys ", 并把"
      :x "插入到" :ys "中的任意位置. 我们也可以让" (Code "insert") "更清晰:"
      (CodeB "insert :: a -> [a] -> [[a]]
insert x ys =
  return (x:ys) ++
  case ys of
    [] -> []
    y:ys -> do zs &lt;- insert x ys; return (y:zs)"))
   (P "这段代码读作: 为了把" :x "插入到" :ys "中的任意位置, 要么把它插入到头部 (" (Code "x:ys")
      "), 要么在" :ys "非空时把" :x "插入到" :ys "的尾部中的任意位置.")
   (P "再举一个例子, 考虑在一个OCaml程序中回溯诸如对引用和数组赋值这样的命令式动作的问题. 一种解决办法 (由Paul-Elliot Anglès d’Auriac提供) 是定义一个"
      (Q "可撤销") "计算的单子, 把计算看作由计算的值和一个用于撤销计算所执行的命令式动作的" (Q "undo") "函数构成的序对:"
      (CodeB "type 'a undo = 'a * (unit -> unit)
let ret (x: 'a) : 'a undo = (x, (fun () -> ()))
let bind (m: 'a undo) (f: 'a -> 'b undo) : 'b undo =
  let (x, undo1) = m in
  let (y, undo2) = f x in
  (y, (fun () -> undo2(); undo1()))
let array_set (arr: 'a array) (idx: int) (new_v: 'a) : unit undo =
  let old_v = arr.(idx) in
  arr.(idx) &lt;- new_v;
  ((), (fun () -> arr.(idx) &lt;- old_v))"))
   (P "undo单子是writer单子的一个变体, 用类型为" (Code "unit -> unit") "的undo函数代替字符串作为输出. " :ret
      "操作产生恒等的undo函数" (Code "fun () -> ()") ". 像数组赋值" (Code "array_set") "这样的命令式操作产生恢复数组先前状态的函数. "
      :bind "操作 (以正确的顺序) 复合两个顺序执行的计算的undo函数.")
   (P (B "单子多态. ")
      "许多单子函数可以与任何单子一起使用, 或者与任何支持某种特定效应的单子一起使用. 得益于Haskell的类型类机制, 这样的单子多态函数在Haskell中很容易定义和复用. "
      "例如, 下面是一个列表上的通用单子" :map "函数:"
      (CodeB "mmap :: Monad m => (t -> m a) -> [t] -> m [a]
mmap f [] = return []
mmap f (x:xs) = do y &lt;- f x; ys &lt;- mmap f xs; return (y:ys)"))
   (P "注意" (Code "mmap") "的类型: 它适用于" (Code "Monad") "类型类的任何实例" :m
      ". 与异常单子一起使用时, 它传播被映射的函数所抛出的异常. 与I/O单子一起使用时, 它把该函数执行的I/O操作顺序化. "
      "与恒等单子一起使用时, 它等价于标准的, 非单子的列表" :map "函数.")
   (P "再举一个例子, 考虑下面的" (Code "liftM2") "操作, 它把一个双参数的纯函数提升为一个单子函数:"
      (CodeB "liftM2 :: Monad m => (t1 -> t2 -> b) -> m t1 -> m t2 -> m b
liftM2 f xx yy = do x &lt;- xx; y &lt;- yy; return (f x y)"))
   (P "与Maybe单子一起使用时, 若实参为" (Code "Just x") "和" (Code "Just y") ", " (Code "liftM2 f") "返回"
      (Code "Just (f x y)") ", 若有任一实参为" :Nothing ", 则返回" :Nothing ". 但与List单子一起使用时, "
      (Code "liftM2 f l1 l2") "返回" :f "应用于" (Code "l1") "的一个元素和" (Code "l2") "的一个元素的所有应用的列表. 例如, "
      (Code "liftM2 (+) [1,2,3] [4,5,6,7]") "是" (Code "[5,6,7,8,6,7,8,9,7,8,9,10]") ".")
   (H3. "深入阅读" #:id "sec94")
   (P "关于单子编程有许多教程. Wadler (1995) 是最早的教程之一, 但仍然是一个很好的入门. Newbern等人 (2025) 深入介绍了Haskell中的单子编程, "
      "包括使用单子变换器来构造支持多种效应的单子. Clarkson等人 (2025, 第8.8节) 描述了OCaml中的单子编程.")
   (P "除了单子, 函数式编程中还有其他受范畴论启发的" (Q "设计模式") ": 余单子 (Uustalu和Vene, 2008), 应用式结构 (McBride和Paterson, 2008), "
      "以及arrow (Hughes, 2000). 应用式结构和arrow提供了组合带效应的计算的方式, 它们比单子的" :bind
      "操作所固有的严格顺序化更灵活. 余单子描述" (Q "余效应") ", " (Em "即") "计算依赖于其环境的方式.")
   (P (Ref "ch:algebraic-effects") "中介绍的代数效应理论可以被看作单子理论之后的下一步: 单子只解释效应的传播和顺序化, 而代数效应还解释效应的产生和处理.")
   (H2. "代数效应" #:id "ch:algebraic-effects")
   (P (Ref "ch:monads") "中描述的单子理论为效应的传播和顺序化提供了一种通用的描述. 然而, 它对于效应如何产生和实现只字未提. 相反, 每个单子提供自己特定的操作及其实现.")
   (P "本章研究的代数效应理论扩展了单子理论, 它为效应的产生和处理提供了一种通用的描述, 不依赖于给定单子的具体细节. 这一理论启发了"
      (Ref "ch:using-effects") "中描述的控制算子效应处理器, 并为其提供了形式基础.")
   (H3. "单子程序的通用语义" #:id "sec:alg-gen-sem")
   (P (B "一个单子语言. ")
      "作为本节的贯穿例子, 考虑" (Ref "sec:monads-comput-lc") "中的计算lambda演算, 配备了状态单子的操作" :get "和" :set
      ", 以及非确定性单子的操作" :choose "和" :fail "."
      (CTable
       (Row "值:" $v $::= (alt $c $x (Lam $x $M)) "")
       (Row "计算:" (&cm $M $N) $::= (alt (Ap $v_1 $v_2) (If $v $M $N)) "")
       (Row "" "" $\| (alt (Ap $val* $v) (Do $x $M $N)) "")
       (Row "" "" $\| (alt (Ap $get $ell) (Ap $set $ell $v)) "可变状态")
       (Row "" "" $\| (alt (Ap $choose $M $N) $fail) "非确定性")))
   (P "这时, 我们还没有为状态单子与非确定性单子的组合选定语义: 也许我们会在失败时回溯状态, 也许我们会持久保存状态, 并让它贯穿各个选择点. "
      "我们能否在让带效应的操作保持未解释的同时, 仍然求值我们语言中的" :do "绑定, 函数调用和条件构造?")
   (P (B "中间结果. ")
      "为了对上面的问题给出肯定的回答, 我们定义一个中间结果的类型" (Ap $R $X) ". 它描述了最终返回一个类型为" $X "的值的所有可能的"
      :get ", " :set ", " :choose "和" :fail "操作序列."
      (MB (Tab "right center left"
               (list (Ap $R $X) $::= (&: $Pure (&-> $X (Ap $R $X))))
               (list $ $\| (&: $Get (&-> $Loc (@-> $Val (Ap $R $X)) (Ap $R $X))))
               (list $ $\| (&: $Set (&-> $Loc $Val (Ap $R $X) (Ap $R $X))))
               (list $ $\| (&: $Choose (&-> (Ap $R $X) (Ap $R $X) (Ap $R $X))))
               (list $ $\| (&: $Fail (Ap $R $X))))))
   (P "这个类型对每个操作有一个构造子, 外加用于立即返回一个类型为" $X "的值的平凡计算的构造子" :Pure
      ". 每个构造子带有的类型为" (Ap $R $X) "的实参的个数, 等于程序继续执行的方式的个数: " (Ap $choose $M $N)
      "有两种方式 (" $M "方式和" $N "方式); " :fail "有零种方式 (执行被中止); " :set
      "有一种方式; 而" :get "继续执行的方式与被读取的位置中可能的值一样多, 我们用一个函数" (&-> $Val (Ap $R $X)) "来表示.")
   (P (B "可能效应的树. ")
      "中间结果可以被看作一个程序可能执行的所有效应的树形表示. 例如, 考虑下面的程序:"
      (MB (Tab "left left"
               (list $choose (@Do $us (Ap $set $ell $0) (Do $x (Ap $get $ell) (Ap $val* (@+ $x $1)))))
               (list $ (@Ap $choose (@Ap $val* $0) $fail)))))
   (P "它的中间结果是下面这棵树, 树的结点包含类型" $R "的构造子:")
   effect-tree.svg
   (P "由于我们没有解释" :set "和" :get "操作, 我们并不知道在" (Ap $set $ell $0) "之后, "
      (Ap $get $ell) "只能返回0. 相反, 我们把" (Ap $get $ell) "所有可能的值" $x "都作为" :Get
      "结点的子树来考虑, 并对每个这样的" $x "的值特化" (Ap $val* (@+ $x $1)) ".")
   (P (B "中间结果的单子. ")
      "中间结果的类型" (Ap $R $X) "是一个单子, 其" :ret "和" :bind "定义如下."
      (MB (Tab "right left"
               (list (Ap $ret* $x) (: $= (Ap $Pure $x)))
               (list (Ap $bind* (@Ap $Pure $v) $f) (: $= (Ap $f $v)))
               (list (Ap $bind* (@Ap $Get $ell $k) $f) (: $= (Ap $Get $ell (@Lam $v (Ap $bind* (@Ap $k $v) $f)))))
               (list (Ap $bind* (@Ap $Set $ell $v $R) $f) (: $= (Ap $Set $ell $v (@Ap $bind* $R $f))))
               (list (Ap $bind* (@Ap $Choose $R_1 $R_2) $f) (: $= (Ap $Choose (@Ap $bind* $R_1 $f) (@Ap $bind* $R_2 $f))))
               (list (Ap $bind* $Fail $f) (: $= $Fail))))
      "{译注: 原文这里的类型写作" (Ap $T $X) ", 并且写作" (&= (Ap $ret* $x) $x) "以及" (Ap $Get $ell (@Lam $v (Ap $bind* (@Ap $k $ell) $f)))
      ", 分别应为" (Ap $R $X) ", " (Ap $Pure $x) "和" (Ap $k $v) ", 应为笔误.}")
   (P "换言之, " (Ap $bind* $R $f) "把树" $R "中的每个叶子" (Ap $Pure $x) "替换为" (Ap $f $x) ". 很容易验证三条单子定律成立.")
   (P (B "一种指称语义. ")
      "利用中间结果, 我们可以为我们的单子语言给出一种指称语义. 类型为" (Ap $T $X) "的单子计算" $M "的指称" (Den $M) "是一个类型为"
      (Ap $R $X) "的中间结果."
      (MB (Tab "right left"
               (list (Den (Ap $v_1 $v_2)) (: $= (Ap (Star $v_1) (Star $v_2))))
               (list (Den (If $v $M_1 $M_2)) (: $= (If (Star $v) (Den $M_1) (Den $M_2))))
               (list (Den (Ap $val* $v)) (: $= (Ap $Pure (Star $v))))
               (list (Den (Do $x $M_1 $M_2)) (: $= (Ap $bind* (Den $M_1) (@Lam $x (Den $M_2)))))
               (list (Den (Ap $get $ell)) (: $= (Ap $Get $ell (@Lam $v (Ap $Pure $v)))))
               (list (Den (Ap $set $ell $v)) (: $= (Ap $Set $ell (Star $v) (@Ap $Pure $unit*))))
               (list (Den (Ap $choose $M_1 $M_2)) (: $= (Ap $Choose (Den $M_1) (Den $M_2))))
               (list (Den $fail) (: $= $Fail))))
      "其中值" $v "的指称" (Star $v) "定义为"
      (MB ((&split 2) (&= (Star $c) $c) (&= (Star $x) $x)
                      (&= (Star (@Lam $x $M)) (Lam $x (Den $M))))))
   (P (B "解释带效应的操作. ")
      "指称语义" (Den $M) "与" :get ", " :set ", " :choose "和" :fail
      "操作的语义无关. 这些操作的语义可以" (Em "事后") "定义为对中间结果的一次" (Q "fold") "遍历, 下面记作" :run ".")
   (P "如果我们选择在选择点处回溯存储, " :run "的类型是" (&-> (Ap $R $X) $Store (app $P:script $X)) ", 并定义为"
      (MB (Tab "right left"
               (list (Ap $run (@Ap $Pure $v) $s) (: $= (cur0 $v)))
               (list (Ap $run (@Ap $Get $ell $k) $s) (: $= (Ap $run (@Ap $k (@Ap $s $ell)) $s)))
               (list (Ap $run (@Ap $Set $ell $v $R) $s) (: $= (Ap $run $R (@Upd $s $ell $v))))
               (list (Ap $run $Fail $s) (: $= $empty))
               (list (Ap $run (@Ap $Choose $R_1 $R_2) $s) (: $= (&cup (Ap $run $R_1 $s) (Ap $run $R_2 $s)))))))
   (P "然而, 我们也可以选择只有一个在各个选择点之间保持的存储. 在这种情形下, " :run "的类型是"
      (&-> (Ap $R $A) $Store (&c* (app $P:script $A) $Store)) ", 我们取"
      (MB (Tab "right left"
               (list (Ap $run (@Ap $Pure $v) $s) (: $= (tu0 (cur0 $v) $s)))
               (list (Ap $run (@Ap $Get $ell $k) $s) (: $= (Ap $run (@Ap $k (@Ap $s $ell)) $s)))
               (list (Ap $run (@Ap $Set $ell $v $R) $s) (: $= (Ap $run $R (@Upd $s $ell $v))))
               (list (Ap $run $Fail $s) (: $= (tu0 $empty $s)))
               (list (Ap $run (@Ap $Choose $R_1 $R_2) $s) (: $= (tu0 (&cup $V_1 $V_2) $s_2)))
               (list $ (Side "其中&nbsp;" (&= (Ap $run $R_1 $s) (tu0 $V_1 $s_1)) "&nbsp;且&nbsp;"
                            (&= (Ap $run $R_2 $s_1) (tu0 $V_2 $s_2)))))))
   (H3. "自由单子" #:id "sec:alg-free-monads")
   (P (B "自由单子. ")
      (Ref "sec:alg-gen-sem") "中使用的中间结果类型" (Ap $R $X) "是范畴论中一个更一般的构造的实例: " (Em "自由单子")
      ". 它可以描述为如下的类型" (Ap $R $X) "."
      (MB (Tab "right center left"
               (list (Ap $R $X) $::= (&: $Pure (&-> $X (Ap $R $X))))
               (list $ $\| (&: $Op (&-> (Ap $F (@Ap $R $X)) (Ap $R $X)))))))
   (P "我们只有一个构造子" :Op ", 它接受单个类型为" (Ap $F (@Ap $R $X)) "的实参来描述所有感兴趣的操作. 类型构造子"
      (&: $F (&-> $Type $Type)) "是一个" (Em "函子") ": 它带有一个函子式的映射操作"
      (MB (&: $fmap (Fa (&cm $A $B) (&-> (@-> $A $B) (@-> (Ap $F $A) (Ap $F $B))))))
      "它把任何函数" (&-> $A $B) "提升为一个函数" (&-> (Ap $F $A) (Ap $F $B)) ".")
   (P "通过取下面的" $F ", 我们可以重新得到" (Ref "sec:alg-gen-sem") "中使用的类型" $R
      (MB (Tab "right center left"
               (list (Ap $F $X) $= (&: $Get (&-> $Loc (@-> $Val $X) (Ap $F $X))))
               (list $ $\| (&: $Set (&-> $Loc $Val $X (Ap $F $X))))
               (list $ $\| (&: $Choose (&-> $X $X (Ap $F $X))))
               (list $ $\| (&: $Fail (Ap $F $X))))))
   (P "相应的" :fmap "操作不出所料是"
      (MB (Tab "right left"
               (list (Ap $fmap $f (@Ap $Get $ell $g)) (: $= (Ap $Get $ell (@Lam $x (Ap $f (@Ap $g $x))))))
               (list (Ap $fmap $f (@Ap $Set $ell $v $a)) (: $= (Ap $Set $ell $v (@Ap $f $a))))
               (list (Ap $fmap $f (@Ap $Choose $a_1 $a_2)) (: $= (Ap $Choose (@Ap $f $a_1) (@Ap $f $a_2))))
               (list (Ap $fmap $f $Fail) (: $= $Fail))))
      "{译注: 原文" :Get "一行的右侧写作" (Ap $fmap $f (@Ap $g $x)) ", " (Code "Set") "一行漏掉了实参" $v
      ", 这里已改正.}")
   (P "用函子" $F "来表述自由单子, 使得可以借助" :fmap "通用地定义" :ret "和" :bind "操作."
      (MB (Tab "right left"
               (list (Ap $ret* $v) (: $= (Ap $Pure $v)))
               (list (Ap $bind* (@Ap $Pure $v) $f) (: $= (Ap $f $v)))
               (list (Ap $bind* (@Ap $Op $phi*) $f) (: $= (Ap $Op (@Ap $fmap (@Lam $x (Ap $bind* $x $f)) $phi*)))))))
   (P (B "更自由的单子. ")
      "Kiselyov和Ishii (2015) 的更自由单子 (freer monad) 是单子程序的中间执行结果类型的另一种通用构造."
      (MB (Tab "right center left"
               (list (Ap $R $X) $= (&: $Pure (&-> $X (Ap $R $X))))
               (list $ $\| (&: $Op (Fa $B (&-> (Ap $Eff $B) (@-> $B (Ap $R $X)) (Ap $R $X))))))))
   (P "这里, " (Ap $Eff $B) "是产生类型为" $B "的结果的效应的类型. 每个效应对应于类型" $Eff
      "的一个构造子. 添加新的效应意味着用新的构造子扩展类型" $Eff ", 就像OCaml中用户定义效应的表述那样 (" (Ref "ch:using-effects") ").")
   (P "如果" $phi* "的类型是" (Ap $Eff $B) ", 那么" (Ap $Op $phi* $k) "的子树是对每个" (&: $b $B) "的" (Ap $k $b)
      ". 子树与" $B "中的元素一样多. 实参" $k "充当效应" $phi* "的" (Em "延续") ", 它以效应的返回值为实参, 并产生描述其余执行的子树.")
   (P "例如, 下面是可变状态和非确定性的效应构造子:"
      (MB (Tab "right left left"
               (list $Get (&: $ (&-> $Loc (Ap $Eff $Val))) (Mtext "(每个可能的值一棵子树)"))
               (list $Set (&: $ (&-> $Loc $Val (Ap $Eff $unitk))) (Mtext "(一棵子树)"))
               (list $Fail (&: $ (Ap $Eff (Tt "empty"))) (Mtext "(没有子树)"))
               (list $Flip (&: $ (Ap $Eff $boolk)) (Mtext "(两棵子树)")))))
   (P "我们可以用" :Flip "效应来编码" :choose "操作:"
      (MB (&≜ (Ap $choose $R_1 $R_2) (Ap $Op $Flip (@Lam $b (If $b $R_1 $R_2))))))
   (P "用类型构造子" $Eff "来表述更自由单子, 同样使得可以通用地定义" :ret "和" :bind ":"
      (MB (Tab "right left"
               (list (Ap $ret* $v) (: $= (Ap $Pure $v)))
               (list (Ap $bind* (@Ap $Pure $v) $f) (: $= (Ap $f $v)))
               (list (Ap $bind* (@Ap $Op $phi* $k) $f) (: $= (Ap $Op $phi* (@Lam $x (Ap $bind* (@Ap $k $x) $f))))))))
   (P "注意, 我们不再需要一个函子及其" :fmap "操作来定义" :bind ".")
   (P (B "在更自由单子中解释带效应的操作. ")
      "我们可以使用下面这个在更自由单子类型上的通用" (Q "fold") ", 来解释由该类型的一个项所描述的效应:"
      (MB (Tab "right left"
               (list (&: $fold (@-> $A $B)) (: $-> (@Fa $C (&-> (Ap $Eff $C) (@-> $C $B) $B)) $-> (Ap $R $A) $-> $B))
               (list (Ap $fold $f $g (@Ap $Pure $v)) (: $= (Ap $f $v)))
               (list (Ap $fold $f $g (@Ap $Op $phi* $k)) (: $= (Ap $g $phi* (@Lam $x (Ap $fold $f $g (@Ap $k $x)))))))))
   (P :fold "解释以两个函数为实参: 处理纯计算的" $f ", 以及处理效应的" $g ".")
   (P "对于可变状态和非确定性, 在选择点处回溯状态的那种解释通过取下面的定义得到"
      (MB (Tab "right left"
               (list $f (&: $ (&-> $A $Store (app $P:script $A))))
               (list (Ap $f $x $s) (: $= (cur0 $x)))
               (list $g (&: $ (&-> (Ap $Eff $B) (@-> $B $Store (app $P:script $A)) $Store (app $P:script $A))))
               (list (Ap $g (@Ap $Get $ell) $k $s) (: $= (Ap $k (@Ap $s $ell) $s)))
               (list (Ap $g (@Ap $Set $ell $v) $k $s) (: $= (Ap $k $unit* (Upd $s $ell $v))))
               (list (Ap $g $Flip $k $s) (: $= (&cup (Ap $k $false $s) (Ap $k $true $s))))
               (list (Ap $g $Fail $k $s) (: $= $empty)))))
   (P "另一种解释, 即在选择点处保持状态, 留作练习.")
   (P "注意" :fold "的定义中存在的" (Em "控制反转") ": 在句法上, 看起来是程序调用了单子的操作 (" :get ", "
      :set ", 等等); 在操作上, 却是这些操作的实现 (函数" :g ") 按需求值程序, 用延续" $k "来重新开始求值.")
   (P (B "交互树. ")
      "交互树 (Xia等人, 2020) 是更自由单子的类型" (Ap $R $X) "的一个" (Em "余归纳")
      "版本. 交互树可以有无穷的分支, 这使它们能够描述发散 (不终止的计算). 它们是通过余归纳地解释下面的类型定义得到的, "
      (Em "即") "把它解释为最大不动点, 而不是归纳定义所用的最小不动点."
      (MB (Tab "right center left"
               (list (Ap $R $A) $= (&: $Pure (&-> $A (Ap $R $A))))
               (list $ $\| (&: $Op (Fa $B (&-> (Ap $Eff $B) (@-> $B (Ap $R $A)) (Ap $R $A)))))
               (list $ $\| (&: (Tt "Tau") (&-> (Ap $R $A) (Ap $R $A)))))))
   (P "构造子" :Tau "表示不执行任何效应的一步计算. 静默的发散 (" (Em "例如") "无限循环) 由无穷的" :Tau "步骤序列表示:"
      (MB (: (&= $bottom (Ap (Tt "Tau") $bottom)) (Side "也就是说,") $quad
             (&= $bottom (Ap (Tt "Tau") (@Ap (Tt "Tau") (@Ap (Tt "Tau") (@ $..c))))))))
   (P "无穷的交互树也可以包含无穷多个效应. 考虑非确定性程序"
      (MB (split2 $let $rec (&= (Ap $f $unit*) (If (Ap $flip $unit*) $0 (Ap $f $unit*)))))
      "它的交互树是"
      (MB (&= $X (Ap $Op $Flip (@Lam $b (If $b (Ap $Pure $0) (Ap (Tt "Tau") $X))))))
      "其中有一个无穷分支, 对应于" :flip "总是返回" :false "的情形.")
   (P "用" :Tau "表示静默计算步骤对于刻画静默发散是必要的, 但这导致仅在所执行的静默步骤数目上有所不同的程序具有不同的交互树. "
      "这通常是不希望的. 因此, 交互树被认为在" (Em "弱互模拟") "的意义下相等, " (Em "即") "可以移除有穷的" :Tau
      "步骤序列. 把弱互模拟记作" $approx ","
      (MB (&approx (Ap $Pure $v) (Ap (Tt "Tau") (@Ap $Pure $v))
                   (Ap (Tt "Tau") (@Ap (Tt "Tau") (@Ap $Pure $v))) $..c))
      "然而, " (&!approx (Ap $Pure $v) $bottom) ", 因为" $bottom "是一个无穷的" :Tau "步骤序列.")
   (P "在下文中, 我们用" (Q "交互树") "既指" (Q "更自由单子的项") " (归纳定义的), 也指" (Q "Xia等人 (2020) 意义上的交互树") " (余归纳定义的).")
   (H3. "代数回顾" #:id "sec:alg-reminder")
   (P "我们现在回顾代数中的一些概念, 它们有助于理解为什么自由单子是自由的, 以及为什么代数效应是代数的. Bauer (2018) 给出了更详细的论述.")
   (P (B "代数结构. ")
      "一个代数结构 (例如群, 环, 幺半群, 等等) 由以下内容描述:"
      (Ul (Li "一个" (Em "载体") ": 结构的元素的集合 (或类型);")
          (Li "这个集合上的" (Em "运算") ";")
          (Li "这些运算所满足的" (Em "方程") ", 也称为" (Em "定律") ".")))
   (P "例如, 一个" (Em "幺半群") "是" (tu0 $T $epsilon $d*) ", 其中"
      "{译注: 原文此处写作" (Q "幺半群 (或半群)") ". 半群不要求有单位元, 与幺半群并不相同, 这里删去了括号中的说法.}"
      (MB (Tab "right left left"
               (list $epsilon (&: $ $T) (Mtext "是单位元"))
               (list $d* (&: $ (&-> $T $T $T)) (Mtext "是复合运算"))))
      "并且下面三个方程成立:"
      (MB (Tab "right left left"
               (list (&d* $epsilon $x) (: $= $x) (Mtext "左单位元"))
               (list (&d* $x $epsilon) (: $= $x) (Mtext "右单位元"))
               (list (&d* (@d* $x $y) $z) (: $= (&d* $x (@d* $y $z))) (Mtext "结合律")))))
   (P "同样, 一个" (Em "群") "是" (tu0 $T $0 $+ $-) ", 其中"
      (MB (Tab "right left left"
               (list $0 (&: $ $T) (Mtext "单位元"))
               (list $+ (&: $ (&-> $T $T $T)) (Mtext "复合"))
               (list $- (&: $ (&-> $T $T)) (Mtext "逆"))
               (list (&+ $0 $x) (: $= (&+ $x $0) $= $x) (Mtext "左单位元和右单位元"))
               (list (&+ (@+ $x $y) $z) (: $= (&+ $x (@+ $y $z))) (Mtext "结合律"))
               (list (&+ (@- $x) $x) (: $= (&+ $x (@- $x)) $= $0) (Mtext "左逆和右逆")))))
   (P (B "理论与模型. ")
      "讨论代数结构时, 记住理论与其模型之间的区别是有用的. 一个" (Em "理论") "只是运算符的签名 (名字和类型) 以及它们必须满足的方程. "
      "一个理论的" (Em "模型") "是对载体以及满足这些方程的运算的一个定义.")
   (P "例如, 幺半群的理论是"
      (MB (Tab "right left right left" #:attr* '((columnspacing "0.8em 3em 0.8em"))
               (list $epsilon (&: $ $T) (&d* $epsilon $x) (: $= (&d* $x $epsilon) $= $x))
               (list $d* (&: $ (&-> $T $T $T)) (&d* (@d* $x $y) $z) (: $= (&d* $x (@d* $y $z))))))
      "下面这些结构" (Q "是幺半群") ": 更精确地说, 它们是幺半群理论的模型."
      (MB (Tab "left left"
               (list (tu0 $NN $0 $+) (Mtext "自然数, 带加法"))
               (list (tu0 $RR $1 $c*) (Mtext "实数, 带乘法"))
               (list (tu0 (&-> $T $T) (It "id") $compose) (Mtext "自函数, 带复合")))))
   (P (B "自由幺半群. ")
      "给定一个集合 (一个" (Q "字母表") ") " $A ", " (Em "A上的自由幺半群") "是" (tu0 (^ $A $star) $epsilon $d*) ", 其中"
      (Ul (Li "载体" (^ $A $star) "是" (Q $A "上的单词") "的集合, " (Em "即") $A "的有穷列表;")
          (Li "单位元" $epsilon "是空列表;")
          (Li "复合运算" $d* "是列表连接.")))
   (P "例如, 如果" (&= $A (en0 $1 $2 $3)) ", 那么" (Q "12") ", " (Q "333") "和" (Q "2") "都是单词, 并且我们有"
      (MB (&= (&d* (Mn "12") (@d* (Mn "333") $2)) (&d* (@d* (Mn "12") (Mn "333")) $2) (Mn "123332"))))
   (P "还有其他载体包含" $A "的幺半群, 例如上面例子中的" (tu0 $NN $0 $+) ". 然而, " $A "上的自由幺半群是所有载体包含" $A "的幺半群中"
      (Q "最简单") "的, 或者说" (Q "约束最少") "的. 这一直观可以精确地数学化: 对于任何满足" (&sube $A $B) "的幺半群"
      (tu0 $B $0 $+) ", 存在一个从自由幺半群" (tu0 (^ $A $star) $epsilon $d*) "到" (tu0 $B $0 $+)
      "的" (Em "态射") " " Φ ". {译注: 原文说这个态射把自由幺半群" (Q "注入") "到" $B "中, 但" Φ "一般不是单射, 例如取"
      (&sube $A $NN) ", 有" (&= (app Φ (Q "12")) $3 (app Φ (Q "3"))) ". 这里已改为" (Q "从……到……的态射") ".} 函数" (&: Φ (&-> (^ $A $star) $B)) "定义为"
      (MB ((&split 3) (&= (app Φ $epsilon) $0)
                      (&= (app Φ (: $a_1 $a_2 $..h $a_n)) (&+ $a_1 $a_2 $..c $a_n)))))
   (P "这就是以0为初始值, 在列表" (: $a_1 $a_2 $..h $a_n) "上对运算+进行的" (Q "fold") ". 函数" Φ
      "是一个幺半群态射, 因为它与两个幺半群运算交换: 由定义有" (&= (app Φ $epsilon) $0) ", 并且由+的结合律有"
      (&= (app Φ (&d* $w_1 $w_2)) (&+ (app Φ $w_1) (app Φ $w_2))) ".")
   (P (B "自由模型. ")
      "自由幺半群以及用幺半群态射对它的刻画, 是代数理论的自由模型这一一般概念的特例.")
   (P "考虑一个理论" $T:script "以及一个感兴趣的元素的集合" $X ". 由" $X "生成的" $T:script "的一个" (Em "自由模型") "是一个" $T:script "模型" $M
      "以及一个函数" (&: $eta (&-> $X (app (It "carrier") $M))) ", 使得:")
   (Blockquote
    (P "对于每个其他的" $T:script "模型" $M^ "以及函数" (&: $eta^ (&-> $X (app (It "carrier") $M^))) ", 存在唯一的态射"
       (&: Φ (&-> $M $M^)) "使得" (&= $eta^ (&compose Φ $eta)) "."))
   (P "在前面由" $A "生成的自由幺半群的例子中, 另一个幺半群是满足" (&sube $A $B) "的" (tu0 $B $0 $+) ", " $eta "是平凡的注入"
      (&-> $A (^ $A $star)) ", 而" $eta^ "是平凡的注入" (&-> $A $B) ".")
   (P "为熟悉的代数结构构造自由模型是很有启发的. 例如, 由集合" $X "生成的自由Abel群是元素" (&in $x_i $X) "以整数系数" (&in $c_i $ZZ)
      "构成的线性组合" (&+ (: $c_1 $x_1) $..c (: $c_n $x_n)) "的集合, 或者换言之, 是把" $x "映射到其系数" (app $c $x) "的函数" $c
      "的类型" (&-> $X $ZZ) ", 配备逐点运算. "
      "{译注: 原文此处写作" (Q "自由群") ". 用整数系数线性组合构造的是自由Abel群; 一般的自由群由约化的单词构成.}"
      (MB (Tab "right center left"
               (list $0 $≜ (Lam $x $0))
               (list (&+ $c_1 $c_2) $≜ (Lam $x (&+ (app $c_1 $x) (app $c_2 $x))))
               (list (&- $c) $≜ (Lam $x (&- (app $c $x))))
               (list (app $eta $x) $≜ (Lam $y (If (&= $y $x) $1 $0))))))
   (H3. "作为代数结构的单子" #:id "sec:alg-monads")
   (P (B "一个单子的代数理论. ")
      "我们可以按照" (Ref "sec:alg-reminder") "中代数理论的风格定义一个单子的理论. 运算有" :ret ", " :bind
      ", 以及对单子特有的每个效应" $F "的运算" (OverBar $F) " (" (Em "例如") "状态单子的" :get "和" :set "). 下面是这些运算的签名:"
      (MB (Tab "right left"
               (list $ret* (&: $ (&-> $X (Ap $T $X))))
               (list $bind* (&: $ (&-> (Ap $T $X) (@-> $X (Ap $T $Y)) (Ap $T $Y))))
               (list (OverBar $F) (: (&: $ (&-> $A (@-> $B (Ap $T $X)) (Ap $T $X))) (Side "若" (&: $F (&-> $A $B))))))))
   (P "在" (OverBar $F) "的情形中, " $A "是效应" $F "的实参类型, " $B "是它的结果类型. 因此, 运算" (OverBar $F)
      "以效应的实参 (类型为" $A ") 和一个接收效应结果的延续 (类型为" (&-> $B (Ap $T $X)) ") 为实参.")
   (P "上面的签名稍微拓宽了代数理论的概念: 载体是一个参数化的类型" (Ap $T $X) "而不是一个简单类型, 并且运算以函数为实参. 尽管如此, "
      (Ref "sec:alg-reminder") "中的基本概念仍然适用, 特别是结构之间态射的概念.")
   (P "单子理论的方程是三条单子定律, 外加一条" (OverBar $F) "与" :bind "之间的交换律. (可以添加更多方程来刻画特定的效应; 见"
      (Ref "sec:alg-lang") ".)"
      (MB (Tab "right left"
               (list (Ap $bind* (@Ap $ret* $v) $f) (: $= (Ap $f $v)))
               (list (Ap $bind* $M $ret*) (: $= $M))
               (list (Ap $bind* (@Ap $bind* $M $f) $g) (: $= (Ap $bind* $M (@Lam $x (Ap $bind* (@Ap $f $x) $g)))))
               (list (Ap $bind* (@Ap (OverBar $F) $x $k) $g) (: $= (Ap (OverBar $F) $x (@Lam $y (Ap $bind* (@Ap $k $y) $g))))))))
   (P (B "自由单子是自由的. ")
      "很容易看出, " (Ref "sec:alg-free-monads") "中的自由单子和更自由单子都是这个单子理论的模型. 下面我们集中讨论更自由单子. 载体" $T
      "是如下的交互树归纳类型:"
      (MB (Tab "right center left"
               (list (Ap $T $A) $= (&: $Pure (&-> $A (Ap $T $A))))
               (list $ $\| (&: $Op (Fa $B (&-> (Ap $Eff $B) (@-> $B (Ap $T $A)) (Ap $T $A))))))))
   (P "特定的运算" $F "就是类型" $Eff "的构造子. " :ret ", " :bind "和" (OverBar $F) "运算定义为"
      (MB (Tab "right left"
               (list (Ap $ret* $v) (: $= (Ap $Pure $v)))
               (list (Ap $bind* (@Ap $Pure $v) $f) (: $= (Ap $f $v)))
               (list (Ap $bind* (@Ap $Op (@Ap $F $x) $k) $f) (: $= (Ap $Op (@Ap $F $x) (@Lam $y (Ap $bind* (@Ap $k $y) $f)))))
               (list (Ap (OverBar $F) $x $k) (: $= (Ap $Op (@Ap $F $x) $k))))))
   (P "理论的四个方程很容易由" :bind "的定义得出. 因此, 更自由单子是单子理论的一个模型.")
   (P "我们现在证明更自由单子是由感兴趣的效应集合" $F "生成的一个自由模型. 考虑对于同一个效应集合" $F "的另一个模型"
      (&= $M (tu0 $T^ (&prime $ret*) (&prime $bind*) (^ (OverBar $F) $prime)))
      ". 我们定义一个从更自由单子到" $M "的态射" Φ ":"
      (MB (Tab "right left"
               (list Φ (&: $ (&-> (Ap $T $X) (Ap $T^ $X))))
               (list (app Φ (Ap $Pure $v)) (: $= (Ap (&prime $ret*) $v)))
               (list (app Φ (Ap $Op (@Ap $F $x) $k))
                     (: $= (Ap (^ (OverBar $F) $prime) $x (app Φ $k))
                        (Side "其中&nbsp;" (&= (app Φ $k) (Lam $y (app Φ (Ap $k $y))))))))))
   (P "这个态射与单子运算交换. 对于" :ret "和" (OverBar $F) ", 这直接由定义得出:"
      (MB (Tab "right left"
               (list (app Φ (Ap $ret* $v)) (: $= (app Φ (Ap $Pure $v)) $= (Ap (&prime $ret*) $v)))
               (list (app Φ (Ap (OverBar $F) $x $k)) (: $= (app Φ (Ap $Op (@Ap $F $x) $k)) $= (Ap (^ (OverBar $F) $prime) $x (app Φ $k)))))))
   (P "对于" :bind ", 我们对交互树进行归纳和情况分析:"
      (MB (Tab "right left right"
               (list (app Φ (Ap $bind* (@Ap $Pure $v) $f)) (: $= (app Φ (Ap $f $v))) (Txt "(定义)"))
               (list $ (: $= (Ap (&prime $bind*) (@ (app Φ (Ap $Pure $v))) (app Φ $f))) (Txt "(第1条定律)"))
               (list (app Φ (Ap $bind* (@Ap $Op (@Ap $F $x) $k) $f))
                     (: $= (app Φ (Ap $Op (@Ap $F $x) (@Lam $y (Ap $bind* (@Ap $k $y) $f))))) (Txt "(定义)"))
               (list $ (: $= (Ap (^ (OverBar $F) $prime) $x (@Lam $y (app Φ (Ap $bind* (@Ap $k $y) $f))))) (Txt "(定义)"))
               (list $ (: $= (Ap (^ (OverBar $F) $prime) $x (@Lam $y (Ap (&prime $bind*) (@ (app Φ (Ap $k $y))) (app Φ $f))))) (Txt "(归纳假设)"))
               (list $ (: $= (Ap (&prime $bind*) (@Ap (^ (OverBar $F) $prime) $x (app Φ $k)) (app Φ $f))) (Txt "(第4条定律)"))
               (list $ (: $= (Ap (&prime $bind*) (app Φ (Ap $Op (@Ap $F $x) $k)) (app Φ $f))) (Txt "(定义)")))))
   (H3. "一个代数效应语言" #:id "sec:alg-lang")
   (P "在单子的代数表述的基础上, 我们现在定义一个小语言, 它不仅像Moggi的计算lambda演算那样解释效应的传播, 还解释效应的产生.")
   (P (B "这个语言")
      "用一个执行效应的构造扩展了计算lambda演算."
      (CTable
       (Row "值:" $v $::= (alt $x $c (Lam $x $M)) "")
       (Row "计算:" (&cm $M $N) $::= (Ap $v $v^) "应用")
       (Row "" "" $\| (If $v $M $N) "条件")
       (Row "" "" $\| (Ap $val* $v) "平凡计算")
       (Row "" "" $\| (Do $x $M $N) "顺序化")
       (Row "" "" $\| (EffOp $F $vec-v $y $M) "执行效应")))
   (P "计算" (EffOp $F $vec-v $y $M) "以实参" $vec-v " (零个, 一个或多个值) 执行效应" $F ". 效应产生一个结果值, 它在延续" $M
      "中被绑定到" $y ".")
   (P "我们把" (EffOp $F $vec-v $y (app $val* $y)) "记作" (EffOp0 $F $vec-v) ", 也就是带有立即返回效应值的平凡延续的效应" $F ".")
   (P (B "通用定律. ")
      "沿用" (Ref "sec:monads-comput-lc") "中的同样方法, 我们为代数效应语言配备一套" (Em "等式理论")
      ", 用来证明两个计算是等价的. 这套理论包含如下通用定律:"
      (MB (Tab "right left right"
               (list (Ap (@Lam $x $M) $v) (: $equiv (Subst $M $x $v)) (Lbl "&beta;"))
               (list (If $true $M $N) (: $equiv $M) $)
               (list (If $false $M $N) (: $equiv $N) $)
               (list (Do $x (Ap $val* $v) $M) (: $equiv (Subst $M $x $v)) (Lbl "M1"))
               (list (Do $x $M (Ap $val* $x)) (: $equiv $M) (Lbl "M2"))
               (list (Do $x (@Do $y $M $N) $P) (: $equiv (Do $y $M (@Do $x $N $P))) (Lbl "M3"))
               (list (Do $x (EffOp $F $vec-v $y $M) $N) (: $equiv (EffOp $F $vec-v $y (Do $x $M $N))) (Lbl "M4")))))
   (P "前六条定律是计算lambda演算的定律, 其中定律 (M1), (M2) 和 (M3) 反映了熟悉的三条单子定律. 最后一条定律 (M4) 来自单子的代数表述 ("
      (Ref "sec:alg-monads") "), 它使执行效应" $F "然后绑定其结果的两种方式相等. 特别地, (M4) 和 (M1) 推出"
      (MB (&equiv (EffOp $F $vec-v $y $M) (Do $y (EffOp0 $F $vec-v) $M))))
   (P "对于某些效应族, 上面的定律是完备的: 带效应的计算之间不再有其他等价成立. 输入/输出效应 (" :print "和" (Code "read")
      "效应) 就是如此, 它们从不交换或抵消. Plotkin和Power (2003) 的深刻洞见在于, 其他效应, 例如可变状态或非确定性, 可以通过向等式理论中添加特定的定律来刻画.")
   (P (B "可变状态的定律. ")
      "实现可变状态的" :get "和" :set "效应有着丰富的等式理论. 首先, 在位置" $ell "被设为值" $v "之后, " $ell "包含" $v
      ", 而每个其他位置" (&!= (&prime $ell) $ell) "保持不变. 这些所谓的" (Q "好变量性质") "由下面两条定律刻画:"
      (MB (Tab "right left"
               (list (EffOp $set (&cm $ell $v) $us (EffOp $get $ell $z $M))
                     (: $equiv (EffOp $set (&cm $ell $v) $us (Subst $M $z $v))))
               (list (EffOp $set (&cm $ell $v) $us (EffOp $get (&prime $ell) $z $M))
                     (: $equiv (EffOp $get (&prime $ell) $z (EffOp $set (&cm $ell $v) $us $M))
                        (Side "若" (&!= (&prime $ell) $ell)))))))
   (P "这两条定律足以执行有状态的程序并确定其最终值. 例如, 假设" (&!= (&prime $ell) $ell) ","
      (MB (Tab "right left"
               (list (Do $us (EffOp0 $set (&cm $ell $0)) (Do $us (EffOp0 $set (&cm (&prime $ell) $1)) (EffOp0 $get $ell))) $)
               (list $ (: $equiv (Do $us (EffOp0 $set (&cm $ell $0)) (EffOp $get $ell $x (Do $us (EffOp0 $set (&cm (&prime $ell) $1)) (Ap $val* $x))))))
               (list $ (: $equiv (Do $us (EffOp0 $set (&cm $ell $0)) (Do $us (EffOp0 $set (&cm (&prime $ell) $1)) (Ap $val* $0))))))))
   (P "为了得到可变状态的完备刻画, 我们必须添加如下定律:"
      (MB (Tab "right left right"
               (list (EffOp $get $ell $y (EffOp $get (&prime $ell) $z $M))
                     (: $equiv (EffOp $get (&prime $ell) $z (EffOp $get $ell $y $M))) $)
               (list (EffOp $set (&cm $ell $v) $y (EffOp $set (&cm (&prime $ell) $v^) $z $M))
                     (: $equiv (EffOp $set (&cm (&prime $ell) $v^) $z (EffOp $set (&cm $ell $v) $y $M))
                        (Side "若" (&!= (&prime $ell) $ell))) $)
               (list (EffOp $get $ell $y (EffOp $get $ell $z $M)) (: $equiv (EffOp $get $ell $y (Subst $M $z $y))) (Mtext "(两次读)"))
               (list (EffOp $get $ell $y (EffOp $set (&cm $ell $y) $us $M)) (: $equiv $M) (Mtext "(读后写回)"))
               (list (EffOp $set (&cm $ell $v_1) $us (EffOp $set (&cm $ell $v_2) $us $M))
                     (: $equiv (EffOp $set (&cm $ell $v_2) $us $M)) (Mtext "(两次写)")))))
   (P (B "非确定性的定律. ")
      "非确定性单子的操作" :fail "和" :choose "也享有丰富的等式理论. 首先, " :fail "是吸收的, 因为它不返回值, 因而忽略它的延续:"
      (MB (: (&= (EffOp $fail $ $y $M) (EffOp0 $fail $)) (Side "对所有" $M)))
      "其次, " :fail "是" :choose "的单位元:"
      (MB ((&split 2) (&= (Ap $choose $M (EffOp0 $fail $)) (Ap $choose (EffOp0 $fail $) $M) $M)
                      (Mtext "(单位元)")))
      "第三, " :choose "是幂等的, 交换的和结合的:"
      (MB (Tab "right left right"
               (list (Ap $choose $M $M) (: $= $M) (Mtext "(幂等)"))
               (list (Ap $choose $M $N) (: $= (Ap $choose $N $M)) (Mtext "(交换)"))
               (list (Ap $choose (@Ap $choose $M $N) $P) (: $= (Ap $choose $M (@Ap $choose $N $P))) (Mtext "(结合)")))))
   (P "在我们的语言中, " (Ap $choose $M $N) "被编码为" (EffOp $flip $ $y (If $y $M $N)) ", 其中" :flip
      "是非确定性地返回" :true "或" :false "的效应. 因此, 上面的定律应当读作" :flip "的定律; 但那样它们就变得难读得多.")
   (P "上面的定律是一个" (Em "半格") "的定律, 其中" :choose "充当并运算, " :fail
      "充当单位元. 它们对应于使用结果的集合来实现非确定性单子. 如果改用结果的列表, 如Haskell的List单子, 那么结果的顺序和重数就很重要. "
      "因此, 必须移除" (Q "幂等") "和" (Q "交换") "定律. 于是剩下的定律就是一个" (Em "幺半群") "的定律, 其中" :choose
      "是复合运算, " :fail "是单位元.")
   (P (B "指称语义. ")
      "我们为每个计算" $M "关联一棵交互树" (Den $M) ":"
      (MB (Tab "right left"
               (list (Den (Ap $v_1 $v_2)) (: $= (Ap (Star $v_1) (Star $v_2)) (Side "或") $quad (Ap (Tt "Tau") (@Ap (Star $v_1) (Star $v_2)))))
               (list (Den (If $v $M_1 $M_2)) (: $= (If (Star $v) (Den $M_1) (Den $M_2))))
               (list (Den (Ap $val* $v)) (: $= (Ap $Pure (Star $v))))
               (list (Den (Do $x $M_1 $M_2)) (: $= (Ap $bind* (Den $M_1) (@Lam $x (Den $M_2)))))
               (list (Den (EffOp $F $vec-v $y $M)) (: $= (Ap $Op (@Ap $F $vec-v) (@Lam $y (Den $M))))))))
   (P "如果我们想支持一般递归和部分性, 就需要使用余归纳的交互树, 并在可能导致发散的地方 (例如函数应用) 加入" :Tau "步骤. 否则, 归纳的交互树就足够了.")
   (P "为了得到计算" $M "的执行结果, 我们使用" (Ref "sec:alg-free-monads") "中树上的" (Q "fold") "操作, 在一个适当的单子中解释树" (Den $M) ":"
      (MB (&≜ (Ap $run $M) (Ap $fold $f $g (Den $M))))
      "其中" $f "和" $g "为交互树的构造子" :Pure "和" :Op "提供解释.")
   (P "很容易验证这个语义满足等式理论的定律: 若" (&equiv $M $N) ", 则" (&= (Ap $run $M) (Ap $run $N))
      ". 对于七条通用定律, 我们有更强的结果: 若" (&equiv $M $N) ", 则" (&= (Den $M) (Den $N)) ". 这由" (Den $d*)
      "的定义以及交互树上" :bind "的定义得出.")
   (P "对于某些效应特有的定律, 验证还涉及" :fold "以及解释函数" $f "和" $g "的定义. 例如, 在非确定性的情形中, 我们定义"
      (MB (Tab "right left"
               (list (Ap $f $x) (: $= (cur0 $x)))
               (list (Ap $g $fail $k) (: $= $empty))
               (list (Ap $g $flip $k) (: $= (&cup (Ap $k $false) (Ap $k $true))))))
      "然后, 经过化简, 上面所示的非确定性定律由集合并的基本性质得出:"
      (MB (Tab "right left right"
               (list (&cup $X $empty) (: $= (&cup $empty $X) $= $X) (Mtext "(单位元)"))
               (list (&cup $X $X) (: $= $X) (Mtext "(幂等)"))
               (list (&cup $X $Y) (: $= (&cup $Y $X)) (Mtext "(交换)"))
               (list (&cup $X (@cup $Y $Z)) (: $= (&cup (@cup $X $Y) $Z)) (Mtext "(结合)")))))
   (P "类似地, 可变存储的定律由传递存储的实现中存储更新的标准性质得出.")
   (H3. "语义效应处理器" #:id "sec:alg-sem-effect-handlers")
   (P "在" (Ref "sec:alg-free-monads") "和" (Ref "sec:alg-lang") "中, 表示计算" $M "所执行的效应的交互树" (Den $M)
      ", 是通过在树上" (Q "fold") "解释函数" $f "和" $g ", 在我们所选择的单子中被解释的:"
      (MB (Tab "right left"
               (list (&: $fold (@-> $A $B)) (: $-> (@Fa $C (&-> (Ap $Eff $C) (@-> $C $B) $B)) $-> (Ap $R $A) $-> $B))
               (list (Ap $fold $f $g (@Ap $Pure $v)) (: $= (Ap $f $v)))
               (list (Ap $fold $f $g (@Ap $Op $phi* $k)) (: $= (Ap $g $phi* (@Lam $x (Ap $fold $f $g (@Ap $k $x)))))))))
   (P "到目前为止, 我们选择进行单次" (Q "fold") "来一次性处理所有效应, 并直接产生程序的最终含义. 然而, 这样的" (Q "fold")
      "也可以产生一棵化简后的交互树作为结果. 我们把这种从交互树到交互树的变换称为" (Em "语义效应处理器") ", 简称" (Em "效应处理器") ".")
   (P "效应处理器可以复合. 这使得一个处理器可以只处理效应的一个子集, 而在结果中保留其他效应不变. 处理器也可以选择通过把一个效应翻译为其他效应来实现它. "
      "在这两种情形中, 它都期望与另一个能解释剩余效应的处理器复合.")
   (P "例如, 下面是一个针对实现可变状态的" :get "和" :set "效应的处理器:"
      (MB (Tab "right left"
               (list $state (&= (&: $ (&-> (Ap $R $A) $Store (Ap $R $A))) (Ap $fold (Sub* $f "state") (Sub* $g "state"))))
               (list (Ap (Sub* $f "state") $v) (: $= (Lam $sigma (Ap $Pure $v))))
               (list (Ap (Sub* $g "state") (@Ap $get $ell) $k) (: $= (Lam $sigma (Ap $k (app $sigma $ell) $sigma))))
               (list (Ap (Sub* $g "state") (@Ap $set $ell $v) $k) (: $= (Lam $sigma (Ap $k $unit* (Upd $sigma $ell $v)))))
               (list (Ap (Sub* $g "state") $phi* $k)
                     (: $= (Lam $sigma (Ap $Op $phi* (@Lam $x (Ap $k $x $sigma))))
                        (Side "对所有其他效应" $phi*))))))
   (P "这个处理器添加了一个存储" $sigma "作为参数, 用它把" :get "解释为存储访问, 把" :set
      "解释为存储更新. 因此, 结果的交互树中不包含任何" :get "或" :set "效应. 所有其他效应" $phi*
      "都在结果交互树中被重新发出, 并且保持存储不变.")
   (P "再举一个例子, 下面是一个针对实现非确定性的" :fail "和" :flip "效应的处理器:"
      (MB (Tab "right left"
               (list $nondet (&= (&: $ (&-> (Ap $R $A) (Ap $R (@ (app $P:script $A))))) (Ap $fold (Sub* $f "nondet") (Sub* $g "nondet"))))
               (list (Ap (Sub* $f "nondet") $v) (: $= (Ap $Pure (cur0 $v))))
               (list (Ap (Sub* $g "nondet") $fail $k) (: $= (Ap $Pure $empty)))
               (list (Ap (Sub* $g "nondet") $flip $k)
                     (: $= (Ap $bind* (@Ap $k $true) (@Lam $x_1 (Ap $bind* (@Ap $k $false) (@Lam $x_2 (Ap $Pure (@cup $x_1 $x_2))))))))
               (list (Ap (Sub* $g "nondet") $phi* $k) (: $= (Ap $Op $phi* $k) (Side "对所有其他效应" $phi*))))))
   (P "复合" :state "和" (Code "nondet") "处理器有两种不同的方式:"
      (MB (Tab "right left"
               (list (Ap (_ $run $1) $t $sigma) (: $= (Ap $nondet (@Ap $state $t $sigma))))
               (list (Ap (_ $run $2) $t $sigma) (: $= (Ap $state (@Ap $nondet $t) $sigma)))))
      "{译注: 原文这两行中写作" (Code "store") ", 应为上面定义的处理器" :state ".}")
   (P "给定一棵类型为" (Ap $R $A) "的树" $t ", 两种复合都返回一棵类型为" (Ap $R (@ (app $P:script $A))) "的树. 此外, 如果" $t "除了"
      :get ", " :set ", " :fail "和" :flip "之外不包含其他效应, 两种复合都返回一棵平凡的树"
      (Ap $Pure $s) ", 其中所有效应都已被处理, 产生最终的结果集合" $s ". 然而, 这两种复合在存在非确定性时实现了状态的两种不同语义: "
      (_ $run $1) "在" :fail "导致" :flip "被重新执行时回溯存储, 而" (_ $run $2) "在整个执行中传递单个存储.")
   (H3. "一个代数效应与处理器的语言" #:id "sec:alg-lang-handlers")
   (P "导致发现作为控制算子的效应处理器的第二个深刻洞见来自Plotkin和Pretnar (2013), 他们不仅引入了把效应处理器看作交互树变换器的思想, "
      "还展示了这些效应处理器可以在程序内部定义, 只需对" (Ref "sec:alg-lang") "中的代数效应语言作一个小小的扩展.")
   (P (B "处理器的句法. ")
      "扩展后的语言具有如下句法:"
      (CTable
       (Row "值:" $v $::= (alt $x $c (Lam $x $M)) "")
       (Row "计算:" (&cm $M $N) $::= (Ap $v $v^) "")
       (Row "" "" $\| (If $v $M $N) "")
       (Row "" "" $\| (Ap $val* $v) "")
       (Row "" "" $\| (Do $x $M $N) "")
       (Row "" "" $\| (EffOp $F $vec-v $y $M) "")
       (Row "" "" $\| (With $H $M) "(效应处理器)")
       (Row "处理器:" $H $::= (curb (Tab "left"
                                        (list (: (&-> (app $val* $x) (Sub* $M "val")) $\;))
                                        (list (: (&-> (EffOp0 $F_1 (&\; $vec-x $k)) $M_1) $\;))
                                        (list $..v)
                                        (list (&-> (EffOp0 $F_n (&\; $vec-x $k)) $M_n)))) "")))
   (P "新的语言构造" (With $H $M) "按处理器" $H "的描述处理计算" $M "执行的某些效应. 表" (Href "#tbl:alg-handler" "12.1")
      "给出了这个构造的非形式语义, 这取决于" $M "是正常终止, 还是执行了某个效应" (_ $F $i) ", 还是执行了另一个效应, 以及我们对效应处理使用"
      (Q "浅") "语义还是" (Q "深") "语义.")
   (Div #:attr* '((id "tbl:alg-handler"))
        (CTable
         #:attr* '((border "1"))
         (Row (Span $M "的行为") "浅处理" "深处理")
         (Row (Span "以值" $v "终止") (Span "在" (&= $x $v) "下求值" (Sub* $M "val")) (Span "在" (&= $x $v) "下求值" (Sub* $M "val")))
         (Row (Span "执行效应" (EffOp (_ $F $i) $vec-v $y $N))
              (Span "在" (&= $vec-x $vec-v) "且" (&= $k (Lam $y $N)) "下求值" $M_i)
              (Span "在" (&= $vec-x $vec-v) "且" (&= $k (Lam $y (With $H $N))) "下求值" $M_i))
         (Row (Span "执行效应" (EffOp $F $vec-v $y $N) ", 其中" (&!in $F (en0 $F_1 $..h $F_n)))
              "执行同一个效应"
              (Span "执行效应" (EffOp $F $vec-v $y (With $H $N)))))
        (Center "表12.1: " (With $H $M) "的行为, 其中"
                (&= $H (cur0 (&\; (&-> (app $val* $x) (Sub* $M "val")) $..h
                                  (&-> (EffOp0 (_ $F $i) (&\; $vec-x $k)) $M_i) $..h))) "."))
   (P (B "效应处理器的指称语义. ")
      "效应处理器的指称" (Den $H) "是一个交互树的变换器, 因此" :with "构造的指称语义就是这个变换器的一次应用:"
      (MB (&= (Den (With $H $M)) (Ap (Den $H) (Den $M))))
      "在深处理的情形中, 这个变换器是对树的一次" (Q "fold") "遍历; 在浅处理的情形中, 它是在树的顶部进行的一次" (Q "case") "分析:"
      (MB (&= (Den $H) (Cases (list (Ap $fold (_ (Den $H) (It "ret")) (_ (Den $H) (It "eff"))) (Mtext "(深处理器)"))
                              (list (Ap $case (_ (Den $H) (It "ret")) (_ (Den $H) (It "eff"))) (Mtext "(浅处理器)"))))))
   (P (Q "fold") "与" (Q "case") "之间的区别在它们的定义和类型中都很明显:"
      (MB (Tab "right left"
               (list (&: $fold (@-> $A $B)) (: $-> (@Fa $C (&-> (Ap $Eff $C) (@-> $C $B) $B)) $-> (Ap $R $A) $-> $B))
               (list (&: $case (@-> $A $B)) (: $-> (@Fa $C (&-> (Ap $Eff $C) (@-> $C (Ap $R $A)) $B)) $-> (Ap $R $A) $-> $B))
               (list (Ap $fold $f $g (@Ap $Pure $v)) (: $= (Ap $case $f $g (@Ap $Pure $v)) $= (Ap $f $v)))
               (list (Ap $fold $f $g (@Ap $Op $phi* $k)) (: $= (Ap $g $phi* (@Lam $x (Ap $fold $f $g (@Ap $k $x))))))
               (list (Ap $case $f $g (@Ap $Op $phi* $k)) (: $= (Ap $g $phi* $k)))))
      "{译注: 原文" :case "的类型中, " $g "的第二个实参写作" (&-> $C $A) ". 由于" :case
      "把树的延续" $k "原样传给" $g ", 它的类型应为" (&-> $C (Ap $R $A)) ", 这里已改正.}")
   (P "对于处理器" (&= $H (cur0 (&\; (&-> (app $val* $x) (Sub* $M "val")) (&-> (EffOp0 $F_1 (&\; $vec-x $k)) $M_1) $..h
                                     (&-> (EffOp0 $F_n (&\; $vec-x $k)) $M_n))))
      ", 用于正常终止的语义" (_ (Den $H) (It "ret")) "和用于因未处理的效应而终止的语义" (_ (Den $H) (It "eff")) "为"
      (MB (Tab "right left left"
               (list (Ap (_ (Den $H) (It "ret")) $x) (: $= (Den (Sub* $M "val"))) $)
               (list (Ap (_ (Den $H) (It "eff")) (@Ap $F_i $vec-x) $k) (: $= (Den $M_i)) (Side "对于" (&= $i (&cm $1 $..h $n))))
               (list (Ap (_ (Den $H) (It "eff")) (@Ap $F $vec-x) $k) (: $= (Ap $Op (@Ap $F $vec-x) $k))
                     (Side "若" (&!in $F (en0 $F_1 $..h $F_n)))))))
   (H3. "深入阅读" #:id "sec103")
   (P "Bauer (2018) 的课程讲义比我在本章中所能给出的更详细地解释了代数效应与处理器的代数本质.")
   (P "正如Plotkin和Power (2008) 所展示的, 以及Bauer (2018) 第4节所重新解释的, 效应的一种" (Em "余代数")
      "解释可以用来解释" (Q "硬件") "效应或" (Q "真实世界") "效应, 例如在程序之外执行, 不能被程序回滚的I/O. "
      "于是, 一个计算的完整语义被描述为" (Q "软件") "效应的一个模型与" (Q "硬件") "效应的一个余模型之间的张量积.")
   (P "代数效应理论在本质上是" (Q "一阶") "的, 因为它不考虑以计算 (而不仅仅是值) 为实参的带效应的操作. 非确定性单子的" (Ap $choose $M $N)
      "操作可以通过编码" (If $flip $M $N) "来解释. 但异常单子的" (Code "trywith")
      "操作无法表示为一阶效应. 人们提出了若干理论来解释这些高阶效应, 例如Yang等人 (2022) 的作用域效应.")
   (H2. "类型与效应系统" #:id "ch:types")
   (P "类型系统常被应用于编程语言, 以提高程序的可靠性和清晰度. 它们防止许多常见的编程错误, 并描述程序组件的接口.")
   (P "类型系统提供数据完整性的保证, 例如" (Q "数组的所有元素具有相同的类型") "或" (Q "函数只被应用于预期类型的实参")
      ". 它们也可以提供关于控制流的保证. 例如, 有些类型系统保证程序终止, 另一些则保证程序可能抛出的所有异常都在程序内部被处理, 从而避免"
      (Ref "sec:exn-checked") "中描述的未捕获异常问题.")
   (P "本章从两个视角考察类型系统与控制结构之间的相互作用. 首先, 它探讨如何扩展纯语言的简单类型系统, 以支持高级控制结构 (异常, 延续, 用户定义效应), "
      "同时仍然保证数据完整性. 其次, 它讨论类型与效应系统如何追踪控制效应, 以确保关于控制流的安全保证, 例如不存在未捕获的异常或未处理的效应.")
   (H3. "类型系统回顾" #:id "sec106")
   (P (B "类型系统. ")
      "一种" (Em "类型纪律") "把程序所操纵的值组织成" (Em "类型") ". 这些类型包括"
      (Ul (Li "基本类型, 例如整数的" :int ", Boolean值的" :bool ", 字符串的" (Code "string") ", 等等;")
          (Li "复合类型, 例如" (&-> $boolk $intk) " (从Boolean值到整数的函数) 或" (Ap $string $list) " (字符串的同质列表).")))
   (P (Em "类型系统") "把类型关联到程序所操纵的值, 并确保这些类型是一致的. 例如, 一个类型为" (&-> $boolk $intk)
      "的函数只能被应用于Boolean值, 而不能被应用于字符串. 同样, 一个整数不能被当作函数来应用.")
   (P "对于FUN这样的表达式语言, 类型系统通常由一组" (Em "类型规则") "定义: 这些公理和推理规则定义了一个谓词"
      (Ty Γ (&: $e $tau)) ", 意思是" (Q "在假设" Γ "下, 表达式" $e "具有类型" $tau) ". 环境" Γ "是一个从变量" $x_i
      "到其类型" (_ $tau $i) "的部分映射.")
   (Div #:attr* '((id "fig:types-FUN"))
        (CTable (Row "类型:" (&cm $tau $sigma) $::= (alt $boolk $intk $..h) "基本类型")
               (Row "" "" $\| (&-> $sigma $tau) "函数类型"))
        (MB (split8 (LRule "var" (&= (app Γ $x) $tau) (Ty Γ (&: $x $tau)))
                    (LRule "const" (&in $c (en0 $true $false)) (Ty Γ (&: $c $boolk)))
                    (LRule "abstr" (Ty Γ (&: $x $sigma) (&: $e $tau)) (Ty Γ (&: (Lam $x $e) (&-> $sigma $tau))))))
        (MB (split8 (LRule "app" (Ty Γ (&: $e_1 (&-> $sigma $tau))) (Ty Γ (&: $e_2 $sigma)) (Ty Γ (&: (Ap $e_1 $e_2) $tau)))
                    (LRule "cond" (Ty Γ (&: $e_1 $boolk)) (Ty Γ (&: $e_2 $tau)) (Ty Γ (&: $e_3 $tau)) (Ty Γ (&: (If $e_1 $e_2 $e_3) $tau)))))
        (Center "图13.1: FUN语言的类型代数与类型规则."))
   (P "图" (Href "#fig:types-FUN" "13.1") "展示了FUN语言的类型规则. 规则 (var) 说明变量" $x "的类型就是类型环境中与" $x
      "相关联的类型. 规则 (const) 说明" :true "和" :false "具有类型" :bool ". 规则 (abstr) 说明, 如果在假设"
      $x "具有类型" $sigma "之下函数体" $e "具有类型" $tau ", 那么函数" (Lam $x $e) "具有类型" (&-> $sigma $tau)
      ". 规则 (app) 说明一个类型为" (&-> $sigma $tau) "的函数可以被应用于一个类型为" $sigma "的实参, 产生一个类型为" $tau
      "的结果. 最后, 规则 (cond) 说明, 如果条件" $e_1 "具有类型" :bool "并且两个分支" $e_2 "和" $e_3 "都具有类型" $tau
      ", 那么条件表达式" (If $e_1 $e_2 $e_3) "具有类型" $tau ".")
   (P (B "类型检查. ")
      "虽然类型可以在程序执行期间" (Em "动态地") "检查, 但通过在程序执行之前进行编译时分析来" (Em "静态地")
      "检查类型, 可以获得更强的保证. 所讨论的程序分析称为" (Em "类型检查器")
      ". 它把类型关联到表达式和变量, 并验证类型规则得到遵守. 在FUN的类型系统这样的简单类型系统中, 所有类型都可以从一个不带标注的程序中推断出来. "
      "更丰富的类型系统需要在程序中提供一些类型信息, 例如函数参数的类型, " (Em "即") "写成" (: $lambda (&: $x $tau) $. $e) "而不只是" (Lam $x $e) ".")
   (P (B "类型安全")
      "是这样一种性质: 良类型的程序" (Q "不会出错") " (Milner, 1978), " (Em "即") "不会执行一个未定义的操作, 例如"
      (Q (Ap $true $false)) " (把Boolean值" :true "应用于Boolean值" :false ", 仿佛" :true
      "是一个函数). 相反, 一个良类型的程序要么终止于一个值, 要么安全地发散.")
   (P "Wright和Felleisen (1994) 引入的一种证明类型安全的方法, 是关于语言的归约语义证明类型系统的如下两条性质:"
      (Ul (Li (Em "保持") " (类型被归约保持): 若" (Ty $ (&: $e $tau)) "且" (&-> $e $e^) ", 则" (Ty $ (&: $e^ $tau)) ".")
          (Li (Em "进展") " (良类型程序的进展): 若" (Ty $ (&: $e $tau)) ", 则" $e "要么是一个值, 要么可以归约.")))
   (P "更多细节以及沿这一思路对FUN的类型安全的证明, 见Pierce (2002) 的第8.3节和第9.3节.")
   (H3. "高级控制结构的简单类型" #:id "sec:types-simple")
   (P (B "异常. ")
      "为异常定类型的主要问题是确保抛出异常的代码与捕获异常的代码在异常值的类型上达成一致. 一种简单的解决办法是使用异常值的一个固定类型"
      :exn ". 这导致如下的类型规则:"
      (MB (split8 (Rule (Ty Γ (&: $e $exnk)) (Ty Γ (&: (Ap $raise* $e) $tau)))
                  (Rule (Ty Γ (&: $e_1 $tau)) (Ty Γ (&: $x $exnk) (&: $e_2 $tau)) (Ty Γ (&: (Try $e_1 $x $e_2) $tau))))))
   (P "表达式" (Ap $raise* $e) "从不产生值, 所以它具有所有可能的类型" $tau ". 另一种看法是, 在多态类型系统 (" (Ref "sec:types-polymorphic-issues")
      ") 中, " :raise "可以被看作一个具有多态类型" (Fa $alpha (&-> $exnk $alpha)) "的预定义函数.")
   (P "在OCaml以及ML家族的其他函数式语言中, " :exn "类型是一个可扩展的数据类型, 声明一个异常就相当于向类型" :exn
      "添加一个构造子. 例如, 声明"
      (CodeB "exception Error of string")
      "等价于"
      (CodeB "type exn += Error of string")
      "并引入了类型为" (&-> $string $exnk) "的构造子" :Error ".")
   (P "在Java以及其他面向对象语言中, " :exn "类型的角色由" :Throwable "类扮演. 声明一个异常就相当于定义"
      :Throwable "的一个子类.")
   (P (B "异常的类型安全")
      "可以使用保持与进展论证以及" (Ref "sec:exceptions-semantics") "中异常的归约语义直接证明. (证明见Wright和Felleisen (1994).) "
      "一种更简单的证明类型安全的方式是观察到" (Ref "sec:exceptions-ERS-CPS") "中的ERS (异常返回风格) 变换不仅保持语义, 而且在如下意义上保持类型:"
      (MB (split8 (Txt "若" (Ty Γ (&: $e $tau)) ", 则") (Ty (OverBar Γ) (&: (Ers $e) (&+ (OverBar $tau) $exnk))))))
   (P "我们把类型为" $tau "的值在ERS变换之后的类型记作" (OverBar $tau) ", 即:"
      (MB (Tab "right left"
               (list (OverBar $iota) (: $= $iota (Side "对所有基本类型" $iota " (" $boolk ", " $exnk ", 等等)")))
               (list (OverBar (&-> $sigma $tau)) (: $= (&-> (OverBar $sigma) (&+ (OverBar $tau) $exnk)))))))
   (P "因此, 如果" $e "是一个基本类型为" $iota "的封闭程序, 那么它的ERS变换结果" (Ers $e) "具有类型" (&+ $iota $exnk)
      ", 并且要么发散, 要么终止于一个类型为" (&+ $iota $exnk) "的值. 这意味着" $e "要么发散, 要么正常终止于一个类型为" $iota
      "的值, 要么因未捕获的异常而终止. 这种类型是安全的, 因为" $e "不会" (Q "出错") ", 但它并不能阻止" $e "抛出一个异常却忘记处理它.")
   (P (B "效应处理器. ")
      "上面所示的异常的简单类型可以很容易地扩展到用户定义效应和效应处理器, 保证类型安全, 但不保证不存在未处理的效应. 主要的区别在于, 与抛出异常不同, 执行一个效应可以返回一个值.")
   (P "与OCaml中一样, 我们引入返回类型为" $tau "的值的效应的参数化类型" (Ap $tau $eff*) ". 声明一个效应就相当于用一个新的构造子扩展类型"
      :eff ", 如" (Ref "sec:effects-examples") "所示. " (Ref "sec:effects-semantics") "中" :perform "和"
      :handle "构造的类型规则如下:"
      (MB (Rule (Ty Γ (&: $e (Ap $tau $eff*))) (Ty Γ (&: (Ap $perform* $e) $tau))))
      (MB (Rule (Ty Γ (&: $e $sigma)) (Ty Γ (&: $e_ret (&-> $sigma $tau)))
                (: (Ty Γ (&: $e_eff (&-> (Ap $alpha $eff*) (@-> $alpha $tau) $tau))) (Side "对所有类型" $alpha))
                (Ty Γ (&: (Handle $e $e_ret $e_eff) $tau)))))
   (P :perform "以一个类型为" (Ap $tau $eff*) "的效应为实参, 返回一个类型为" $tau "的结果. 在" (Handle $e $e_ret $e_eff)
      "中, 正常处理器" $e_ret "具有类型" (&-> $sigma $tau) ", 因为它以" $e "的值 (类型为" $sigma ") 为实参, 并产生" :handle
      "构造的返回值 (类型为" $tau "). 效应处理器" $e_eff "的类型更微妙. 它必须接受任何类型为" (Ap $alpha $eff*) "的效应作为第一个实参; 因此有"
      (Q "对所有类型" $alpha) "的量化. 第二个实参是一个定界延续, 期待一个类型为" $alpha "的实参 (即相应" :perform
      "的返回值), 并产生一个类型为" $tau "的结果. " $e_eff "的结果具有类型" $tau ", 即处理器结果的类型.")
   (P "上面的类型是" (Q "深") "处理器的类型. 对于" (Q "浅") "处理器, 延续的类型是" (&-> $alpha $sigma) "而不是" (&-> $alpha $tau)
      ", 因为它不被处理器覆盖, 因此产生与被处理的计算" $e "相同类型" $sigma "的值.")
   (P (B "以当前延续调用 (callcc). ")
      (Ref "sec:control-callcc") "中的" :callcc "和" :throw "算子可以按如下方式定类型:"
      (MB (split8 (Rule (Ty Γ (&: $k (Ap $tau $cont*)) (&: $e $tau)) (Ty Γ (&: (Ap $callcc (@Lam $k $e)) $tau)))
                  (Rule (Ty Γ (&: $e_1 (Ap $tau $cont*))) (Ty Γ (&: $e_2 $tau)) (Ty Γ (&: (Ap $throw* $e_1 $e_2) $sigma))))))
   (P "类型" (Ap $tau $cont*) "是期待一个类型为" $tau "的实参的延续的类型. 在" :call/cc "的Scheme表述中, 延续是从不返回的函数, 而"
      :throw "算子就是函数应用, 那么" (Ap $tau $cont*) "就会是一个函数类型, 例如" (&-> $tau (: $forall $alpha $. $alpha))
      ". (由于延续不返回, 可以假设其结果具有任何类型, 就像抛出异常的情形一样.)")
   (P "在上面的表述中, " :throw "是一个把类型为" (Ap $tau $cont*) "的延续应用于类型为" $tau "的实参的算子. 在"
      (Ap $callcc (@Lam $k $e)) "中, " $k "被绑定到一个" (Ap $tau $cont*) "延续, 其中" $tau "既是" $e "的类型, 也是整个"
      :callcc "表达式的类型.")
   (P "在SML/NJ中, " :callcc "和" :throw "不是语言构造, 而是具有多态类型的预定义库函数:"
      (MB (Tab "right left"
               (list $callcc (&: $ (Fa $alpha (&-> (@-> (Ap $alpha $cont*) $alpha) $alpha))))
               (list $throw* (&: $ (Fa (: $alpha $beta) (&-> (Ap $alpha $cont*) $alpha $beta)))))))
   (P (B "callcc的类型安全. ")
      "我们可以使用" (Ref "sec:control-semantics-callcc") "中的归约语义以及基于保持与进展的证明 (Wright和Felleisen, 1994) 来证明"
      :callcc "和" :throw "的类型安全. 另一种类型安全的证明利用了这样一个事实: " (Ref "sec:CPS-transformation")
      "中的按值调用CPS变换在如下意义上保持类型:"
      (MB (split8 (Txt "若" (Ty Γ (&: $e $tau)) ", 则") (Ty (OverBar Γ) (&: (Cps $e) (&-> (@-> (OverBar $tau) $R) $R))))))
   (P "这里, " $R "是" (Q "结果类型") ", " (Em "即") "整个程序的类型, 而" (OverBar $tau) "是类型为" $tau "的值在CPS变换之后的类型:"
      (MB (Tab "right left"
               (list (OverBar $iota) (: $= $iota (Side "对所有基本类型" $iota)))
               (list (OverBar (&-> $sigma $tau)) (: $= (&-> (OverBar $sigma) (@-> (OverBar $tau) $R) $R)))
               (list (OverBar (Ap $tau $cont*)) (: $= (&-> (OverBar $tau) $R))))))
   (P "特别地, 如果" $p "是整个程序, 有" (Ty $ (&: $p $R)) "并且" $R "是一个基本类型, 那么我们有"
      (Ty $ (&: (Ap (Cps $p) (@Lam $x $x)) $R)) ". 这保证了变换后的程序" (Cps $p) "应用于初始延续" (Lam $x $x) "时执行不会出错.")
   (P (B "多提示符定界延续. ")
      "只要界定延续的" (Q "提示符") "具有固定的, 静态已知的类型, 定界延续的控制算子就很容易进行类型检查. 当支持多个提示符时, 这不成问题, "
      "因为我们可以为所需的每种延续类型创建一个新的提示符. 遵循Gunter等人 (1995), 我们引入一个可以界定类型为" $tau "的计算的提示符的类型"
      (Ap $tau $prompt*) ", 以及三个预定义的操作:"
      (MB (Tab "right left"
               (list (Tt "new_prompt") (&: $ (Fa $alpha (&-> $unitk (Ap $alpha $prompt*)))))
               (list $delim (&: $ (Fa $alpha (&-> (Ap $alpha $prompt*) (@-> $unitk $alpha) $alpha))))
               (list $capture (&: $ (Fa (: $alpha $beta) (&-> (Ap $alpha $prompt*) (@-> (@-> $beta $alpha) $alpha) $beta)))))))
   (P (Ap $delim $p $f) ", 在Gunter等人 (1995) 中写作" (Ap $set $p $f) ", 在提示符" $p "被设置为" :delim
      "表达式返回的程序点的情况下求值" (Code (I "f") "()") ". 提示符的类型" (Ap $alpha $prompt*) "必须与" (Code (I "f") "()") "的类型"
      $alpha "一致.")
   (P (Ap $capture $p (@Lam $k $e)) ", 也写作" (Ap (Tt "cupto") $p (@Lam $k $e)) ", 捕获从当前程序点延伸到同一个提示符" $p
      "的最近定界符" (Ap $delim $p) "的定界延续. 它把延续绑定到" $k ", 返回到" (Ap $delim $p) "点, 然后求值" $e ". 如果"
      :capture "表达式具有类型" $beta ", 而提示符" $p "具有类型" (Ap $alpha $prompt*) ", 那么最近的定界符" (Ap $delim $p)
      "具有类型" $alpha ". 因此, 定界延续具有类型" (&-> $beta $alpha) ". 如果" $e "正常返回, 它的值成为" :delim
      "表达式的值. 因此, 它必须具有类型" $alpha ".")
   (P #:attr* '((id "sec:typing-shift")) (B "单提示符定界延续的细粒度类型. ")
      "有些定界延续的控制算子只支持一个提示符. " :control "/" :prompt " (Felleisen, 1988) 和" :shift "/"
      :reset " (Danvy和Filinski, 1990) 就是如此. 在这种情形下, 为提示符使用一个固定的类型是不现实的. 相反, Danvy和Filinski (1989) 描述了"
      :shift "/" :reset "的一个类型系统, 它不仅追踪当前变量和当前表达式的类型, 还追踪提示符的类型. 由于" :shift
      "表达式可以移动提示符并改变它的类型, 提示符的类型被记录两个, 一个在表达式执行之前, 一个在执行之后. 于是类型关系变为"
      (MB (TyR Γ $alpha $e $tau $beta))
      "其中" $tau "是" $e "返回的值的类型, " $alpha "是" $e "求值之前原来的结果类型, " $beta "是" $e "求值之后新的结果类型. "
      (Q "结果类型") "是外围求值上下文的类型, " (Em "即") "最近的提示符的类型. 理解两个结果类型" $alpha "和" $beta "的一种方式是观察到, "
      $e "的定界CPS变换结果具有类型" (&-> (@-> (OverBar $tau) (OverBar $alpha)) (OverBar $beta)) ".")
   (P "函数类型" (&-> $sigma $tau) "变成" (SArr $sigma $alpha $tau $beta) ", 以追踪函数应用之前和之后的结果类型. 变换到CPS之后, 具有上述类型的函数将具有类型"
      (&-> (OverBar $sigma) (@-> (OverBar $tau) (OverBar $alpha)) (OverBar $beta)) "."
      (MB (split8 (Rule (TyR (tu0 Γ (&: $x $sigma)) $alpha $e $tau $beta)
                        (TyR Γ $delta (Lam $x $e) (@SArr $sigma $alpha $tau $beta) $delta))
                  (Rule (TyR Γ $delta $e_1 (@SArr $sigma $alpha $tau $epsilon) $beta)
                        (TyR Γ $epsilon $e_2 $sigma $delta)
                        (TyR Γ $alpha (Ap $e_1 $e_2) $tau $beta)))))
   (P "函数应用的类型规则在结果类型的演变中反映了从左到右的求值顺序: 求值" $e_1 "时从" $beta "到" $delta ", 然后求值" $e_2 "时从" $delta
      "到" $epsilon ", 最后应用函数时从" $epsilon "到" $alpha ". "
      "{译注: 按照上面" (Q $alpha "是求值之前的结果类型, " $beta "是求值之后的结果类型") "的约定, 规则的前提实际上是"
      $e_1 "从" $delta "到" $beta ", " $e_2 "从" $epsilon "到" $delta ", 应用从" $alpha "到" $epsilon
      "; 这句话是按求值顺序把结果类型链" (&cm $beta $delta $epsilon $alpha) "倒过来读的. 原文两处的方向就不一致.}"
      (MB (split8 (Rule (TyR Γ $sigma $e $sigma $tau) (TyR Γ $alpha (Ap (kw "reset") $e) $tau $alpha))
                  (Rule (TyR (tu0 Γ (&: $k (SArr $tau $delta $alpha $delta))) $sigma $e $sigma $beta)
                        (TyR Γ $alpha (Ap (kw "shift") (@Lam $k $e)) $tau $beta)))))
   (P :reset "定界符安装一个新的结果类型" $sigma ", 它也是被定界的表达式" $e "的类型, 并确保在" (Ap (kw "reset") $e)
      "的求值期间当前结果类型" $alpha "保持不变.")
   (P :shift "算子捕获的延续从" :shift "表达式求值的结束 (类型为" $tau ") 延伸到期待一个类型为" $alpha
      "的结果的定界符. 注意, 延续不会移动提示符; 因此, 它是一个从" $tau "到" $alpha "的函数, 两个结果类型都是同一个类型" $delta ".")
   (H3. "参数多态带来的问题" #:id "sec:types-polymorphic-issues")
   (P (B "参数多态. ")
      "有些FUN表达式有许多不同的类型. 例如, " (Lam $x $x) "对任何类型" $tau "都具有类型" (&-> $tau $tau)
      ". 为了一次表达所有这些类型, 我们可以引入" (Em "类型变量") $alpha "和" (Em "多态类型") (Fa $alpha $tau) "."
      (CTable (Row "类型:" (&cm $tau $sigma) $::= (alt $boolk $intk $..h) "基本类型")
             (Row "" "" $\| (&-> $sigma $tau) "函数类型")
             (Row "" "" $\| $alpha "类型变量")
             (Row "" "" $\| (Fa $alpha $tau) "多态类型")))
   (P "于是, " (Lam $x $x) "具有类型" (Fa $alpha (&-> $alpha $alpha)) ", 并且可以与这个多态类型的任何"
      (Em "实例") ", 即对某个类型" $tau "的任何类型" (&-> $tau $tau) ", 一起使用. 下面两条类型规则刻画了这种风格的参数多态:"
      (MB (split8 (LRule "gen" (: (Ty Γ (&: $e $tau)) (Side $alpha "在" Γ "中不自由")) (Ty Γ (&: $e (Fa $alpha $tau))))
                  (LRule "inst" (Ty Γ (&: $e (Fa $alpha $tau))) (Ty Γ (&: $e (Subst $tau $alpha $sigma)))))))
   (P "出于类型推断的原因, Haskell, OCaml和SML等语言把 (gen) 规则限制于" :let "绑定的表达式. 这与下面的讨论无关.")
   (P (B "多态引用问题. ")
      "使用上述规则 (gen) 和 (inst) 的参数多态对于纯函数式语言是完全类型安全的. 然而, 在存在ML风格语言中的引用这样的可变数据结构时, 它是不可靠的. 考虑:"
      (CodeB "let f = ref (fun x -> x) in
f := (fun x -> x + 1);
!f \"hello\""))
   (P "如果我们像规则 (gen) 所允许的那样, 给" :f "类型" (Fa $alpha (Ap (@-> $alpha $alpha) $ref))
      ", 我们就可以先以类型" (Ap (@-> $intk $intk) $ref) "使用" :f ", 把后继函数存放在" :f
      "中, 然后以类型" (Ap (@-> $string $string) $ref) "使用" :f ", 以类型"
      (&-> $string $string) "读回后继函数. 然而, 程序在求值" (Code "\"hello\" + 1") "时出错.")
   (P "为了避免这种不可靠性, 人们提出了对参数多态的许多限制. SML 97和OCaml (带有一些扩展) 使用的是" (Em "值限制")
      ": 只有句法值, 即常量, 变量, 函数抽象, 以及应用于值的构造子, 才能把它们的类型泛化. 这由下面受限的类型泛化规则刻画."
      (CTable (Row "句法值:" $v $::= (alt $c $x (Lam $x $e) (Ap $C $v_1 $..c $v_n))))
      (MB (LRule "gen-val" (: (Ty Γ (&: $v $tau)) (Side $alpha "在" Γ "中不自由") (Side $v "是句法值"))
                 (Ty Γ (&: $v (Fa $alpha $tau))))))
   (P "有了值限制, 上面例子中的引用" :f "就不能得到一个多态类型, 因为" (Code "ref (fun x -> x)") "不是一个句法值. 它只能得到一个单态类型, 例如"
      (Ap (@-> $intk $intk) $ref) "或" (Ap (@-> $string $string) $ref)
      ", 但不能同时以这两种类型使用. 然而, 几乎所有有用的多态定义都是函数定义, 例如"
      (CodeB "let compose f g = fun x -> f (g x)")
      "这些定义是句法值; 它们仍然可以被赋予多态类型.")
   (P (B "多态callcc问题. ")
      "直到1991年, 人们都认为上面描述的参数多态问题是引用和其他可变数据结构所特有的. 那一年, Harper和Lillibridge展示了一个涉及"
      :callcc "但不涉及可变数据的类似问题. 考虑:"
      (CodeB "type 'a attempt = { current: 'a; retry: 'a -> unit }
let r =
    callcc (fun k ->
        let rec retry f =
            throw k { current = f; retry = retry } in
        { current = (fun x -> x); retry = retry }) in
r.current \"hello\";
r.retry (fun x -> x + 1)"))
   (P "在这个例子中, " :callcc "被用来回溯" :r "的定义, 并以两个不同的函数" :r.current "执行"
      (Code "r.current \"hello\"") "两次. 更精确地说, " :callcc "首先正常返回, 把" :r.current "绑定到恒等函数. 应用"
      (Code "r.current \"hello\"") "是安全的. 接着, " (Code "r.retry") "被调用, 捕获的延续" :k "被重新启动, " :callcc
      "再次返回, 把" :r.current "绑定到后继函数. 于是应用" (Code "r.current \"hello\"") "在求值" (Code "\"hello\" + 1") "时出错.")
   (P "没有值限制时, 这个例子是良类型的. 使用" (Ref "sec:types-simple") "中" :callcc "和" :throw "的类型, 定义"
      :r "的表达式对任何类型" $alpha "都具有类型" (Ap (@-> $alpha $alpha) (Tt "attempt")) ". 规则 (gen) 允许我们给"
      :r "多态类型" (Fa $alpha (Ap (@-> $alpha $alpha) (Tt "attempt"))) ", 使得两个调用"
      (Code "r.current \"hello\"") "和" (Code "r.retry (fun x -> x + 1)") "都是良类型的. 有了值限制, " :r
      "的类型保持单态, 因为表达式" (Code "callcc (") $..h (Code ")") "不是一个值. 于是, 这个例子是不良类型的.")
   (P "CPS变换为这一现象提供了一些启示. 在存在不受限制的 (gen) 规则时, CPS变换的类型保持要求: 若" (&: $e $tau) "且"
      (&: (Cps $e) (&-> (@-> (OverBar $tau) $R) $R)) ", 则" (Cps $e) "也具有类型"
      (&-> (@-> (@Fa $alpha (OverBar $tau)) $R) $R) ". 对于" :callcc
      "的应用, 这并不成立, 类似于上面例子的反例表明了这一点 (Harper和Lillibridge, 1993). 然而, 如果" $e "是一个句法值" $v
      ", 这就成立, 此时" (&= (Cps $e) (Lam $k (Ap $k (Psi $v)))) ", 其中" (Psi $v) "是一个类型为" (OverBar $tau)
      "的句法值, 由规则 (gen-val), 它也具有类型" (Fa $alpha (OverBar $tau)) ".")
   (H3. "受检异常的一个简单类型与效应系统" #:id "sec:types-effect-simple")
   (P (B "类型与效应系统")
      "扩展了常规的类型系统, 使其能够追踪在求值一个表达式时可能执行的" (Em "效应")
      ". 它们由Lucassen和Gifford (1988) 在FX-87语言的背景下引入, 作为检测可以并行求值的子表达式的一种方式, 因为这些子表达式的效应互不干扰. "
      "类型与效应系统也可以用来提高软件的可靠性, 方法是证明不存在未捕获异常这样的不希望的效应.")
   (P "类型与效应系统定义一个四元类型关系" (Ty Γ (&: $e (TE $tau $phi*))) ", 它的意思是, 在假设" Γ "下, 表达式" $e "具有值类型"
      $tau "和效应类型" $phi* ". 值类型描述表达式返回的值. 它们是描述值的集合的熟悉的类型表达式, 例如" :int "或"
      (&-> $boolk $boolk) ". 效应类型描述在" $e "的求值期间可能发生的效应. 起初, 我们只考虑两种效应类型: 若" $e
      "的求值不执行任何效应, 则为" (Q "纯的") "; 若它的求值可能执行某些效应, 则为" (Q "不纯的") ". 更精确的效应类型将在"
      (Ref "sec:types-subtyping") "中讨论.")
   (P (B "用类型与效应系统追踪纯性. ")
      "我们现在给出FUN加上异常的一个简单类型与效应系统. 值类型和效应类型如下:"
      (CTable (Row "值类型:" (&cm $tau $sigma) $::= (alt $boolk $..h) "基本类型")
             (Row "" "" $\| $exnk "异常的类型")
             (Row "" "" $\| (EArr $sigma $phi* $tau) (Span "函数类型 (" (&= $phi* (Mtext "潜在效应")) ")"))
             (Row "效应类型:" $phi* $::= $0 "纯计算 (没有异常)")
             (Row "" "" $\| $1 "不纯的计算 (可能抛出异常)")))
   (P "效应系统的一个决定性特征是丰富了的函数类型" (EArr $sigma $phi* $tau) ", 其中" $sigma "是实参值的类型, " $tau "是结果值的类型, 而"
      $phi* "是函数的" (Em "潜在效应") ", " (Em "即") "函数被应用时可能执行的效应. 这在函数抽象的类型规则中很明显:"
      (MB (LRule "abstr" (Ty Γ (&: $x $sigma) (&: $e (TE $tau $phi*))) (Ty Γ (&: (Lam $x $e) (TE (EArr $sigma $phi* $tau) $0))))))
   (P "函数体" $e "的效应" $phi* "就是函数抽象" (Lam $x $e) "的潜在效应. 表达式" (Lam $x $e) "本身是纯的: 它已经是一个值, 因此它的求值不能执行效应."
      (MB (split8 (LRule "var" (&= (app Γ $x) $tau) (Ty Γ (&: $x (TE $tau $0))))
                  (LRule "const" (&in $c (en0 $true $false)) (Ty Γ (&: $c (TE $boolk $0)))))))
   (P "与函数抽象一样, 变量和常量也被认为是纯的."
      (MB (LRule "sub" (Ty Γ (&: $e (TE $tau $0))) (Ty Γ (&: $e (TE $tau $1))))))
   (P "任何纯的表达式在需要满足其所在上下文时, 也可以被看作不纯的."
      (MB (LRule "cond" (Ty Γ (&: $e_1 (TE $boolk $phi*))) (Ty Γ (&: $e_2 (TE $tau $phi*))) (Ty Γ (&: $e_3 (TE $tau $phi*)))
                 (Ty Γ (&: (If $e_1 $e_2 $e_3) (TE $tau $phi*))))))
   (P "条件表达式" (If $e_1 $e_2 $e_3) "只有当" $e_1 ", " $e_2 "和" $e_3 "都是纯的时才是纯的. 如果这些表达式中有一个可能抛出异常, 条件表达式也可能抛出异常. "
      "我们通过给这三个表达式和条件表达式指派同一个效应" $phi* "来刻画这一约束. 由于用规则 (sub) 总是可以给纯的表达式效应1, 规则 (cond) 正确地处理了三个表达式中部分而非全部是纯的情形."
      (MB (LRule "app" (Ty Γ (&: $e_1 (TE (EArr $sigma $phi* $tau) $phi*))) (Ty Γ (&: $e_2 (TE $sigma $phi*)))
                 (Ty Γ (&: (Ap $e_1 $e_2) (TE $tau $phi*))))))
   (P "类似地, 函数应用" (Ap $e_1 $e_2) "只有当" $e_1 "和" $e_2 "都是纯的, 并且求值" $e_1 "所得的函数具有潜在效应0时才是纯的. 我们通过给"
      $e_1 ", " $e_2 ", 函数的潜在效应以及应用" (Ap $e_1 $e_2) "指派同一个效应" $phi* "来刻画这一约束."
      (MB (LRule "raise" (Ty Γ (&: $e (TE $exnk $phi*))) (Ty Γ (&: (Ap $raise* $e) (TE $tau $1))))))
   (P "抛出异常是一种效应. 因此, " (Ap $raise* $e) "是一个不纯的表达式, 效应类型为1."
      (MB (LRule "try" (Ty Γ (&: $e_1 (TE $tau $1))) (Ty Γ (&: $x $exnk) (&: $e_2 (TE $tau $phi*)))
                 (Ty Γ (&: (Try $e_1 $x $e_2) (TE $tau $phi*)))))
      (MB (LRule "try-pure" (Ty Γ (&: $e_1 (TE $tau $0))) (Ty Γ (&: $x $exnk) (&: $e_2 (TE $tau (_ $phi* $2))))
                 (Ty Γ (&: (Try $e_1 $x $e_2) (TE $tau $0))))))
   (P "异常处理器" (Try $e_1 $x $e_2) "捕获" $e_1 "可能抛出的所有异常. 唯一能逃逸的异常是由" $e_2 "抛出的那些. 因此, " $e_1
      "的效应被忽略, 而" :try "的效应就是" $e_2 "的效应. 此外, 如果" $e_1 "可以被赋予效应0, 那么我们知道" $e_1 "是纯的. 在这种情形下, "
      $e_2 "从不被求值, 整个" :try "表达式是纯的.")
   (P (B "类型安全与受检异常. ")
      "上面的类型与效应系统可以用来证明不存在未捕获的异常: 如果一个程序" $p "可以被赋予效应0 (" (Em "即") (Ty $ (&: $p (TE $tau $0)))
      "), 那么" $p "的执行不会因未捕获的异常而停止; " $p "可能抛出的所有异常都在" $p "内部被处理. 这可以通过首先证明保持性质来证明:"
      (MB (: (Txt "保持: 若&nbsp;") (Ty $ (&: $e (TE $tau $phi*))) (Txt "&nbsp;且&nbsp;") (&-> $e $e^)
             (Txt ", 则&nbsp;") (Ty $ (&: $e^ (TE $tau $phi*))))))
   (P "现在, 假设" (Ty $ (&: $p (TE $tau $phi*))) "并且" $p "因未捕获的异常而停止, 意思是对某个异常值" $v "有" (&->* $p (Ap $raise* $v))
      ". 由保持性质, " (Ty $ (&: (Ap $raise* $v) (TE $tau $phi*))) ". 由 (raise) 类型规则, " $phi* "必须为1. 由此可知, 如果"
      (Ty $ (&: $p (TE $tau $0))) ", 那么" $p "不会因未捕获的异常而停止.")
   (P (B "简单类型与效应的一个局限. ")
      "根据规则 (abstr) 和 (sub), 像" (Lam $x (&+ $x $1)) "这样的纯函数可以具有任何潜在效应" $phi* ". 然而, 如果" (&= $phi* $0)
      ", 这个函数只能在纯的上下文中被调用; 如果" (&= $phi* $1) ", 它只能在不纯的上下文中被调用. 这可能是一种限制. 考虑:"
      (CodeB "let use_pure (f: int –[0]→ int) = f 2 + f 3
let use_impure (f: int –[1]→ int) = if ... then f 4 else raise E"))
   (P "那么, 函数" (Lam $f:monospace (&+ (Ap (Tt "use_pure") $f:monospace) (Ap (Tt "use_impure") $f:monospace))) "是不良类型的: 要么" :f
      "被赋予类型" (EArr $intk $0 $intk) ", 而对" :use_impure "的调用是不良类型的; 要么" :f "被赋予类型"
      (EArr $intk $1 $intk) ", 而对" (Code "use_pure") "的调用是不良类型的.")
   (P "这个简化的例子表明, 我们需要支持对函数潜在效应的多态的类型与效应系统. 这可以通过子类型多态或参数多态来实现, 如"
      (Ref "sec:types-subtyping") "和" (Ref "sec:types-row-polymorphism") "所解释的.")
   (H3. "效应类型上的子类型" #:id "sec:types-subtyping")
   (P (B "效应的格. ")
      "效应类型天然地从" (Q "效应较少") "到" (Q "效应较多") "排序. 我们用符号" $sube "表示效应类型之间的偏序. 纯性, "
      (Em "即") "没有效应, 是这个偏序中的最小元. 例如, " (Ref "sec:types-effect-simple") "中的效应类型" (&::= $phi* (alt $0 $1))
      "由" (&sube $0 $1) "排序, 并以0为最小元.")
   (P "在许多类型与效应系统中, 效应类型" $phi* "是原子效应的有穷集合" (en0 $F_1 $..h $F_n) ", 按集合包含排序. 空集" $empty
      "表示没有效应. 原子效应" $F "可以有多种形式:"
      (Ul (Li (B "效应的类别") ", 例如" (&::= $F (alt (Tt "div") $state $exnk (Tt "ctrl")))
              ". 这些效应刻画了部分性 (" (Code "div") "), 可变状态 (" :state "), 异常 (" :exn ") 或控制算子 ("
              (Code "ctrl") ") 的使用. 效应类型" (cur0 (&\; $state $exnk)) "表示一个既可以使用可变状态, 也可以使用异常的计算.")
          (Li (B "异常或用户定义效应的名字") ". 例如, 效应类型" (cur0 (&\; $E_1 $E_2)) "可以表示一个可能抛出名为" $E_1 "或" $E_2
              "的异常的表达式, 而不管这些异常名所携带的实参是什么.")
          (Li (B "名字与类型") ", 例如表示携带一个类型为" $tau "的实参的异常" $E "的" (app $E $tau) ", 或表示实参类型为" $sigma
              ", 结果类型为" $tau "的用户定义效应" $F "的" (app $F (&->> $sigma $tau)) ".")
          (Li (B "名字, 类型与区域") ", 用于可变状态的细粒度分析. 例如, Talpin和Jouvelot (1994) 使用原子效应" (appl (Tt "init") $rho $tau)
              ", " (appl (Tt "read") $rho $tau) "和" (appl (Tt "write") $rho $tau) "来追踪内存区域" $rho "中一个包含类型为" $tau
              "的值的引用的分配, 读取和赋值.")))
   (P (B "从包含到子类型. ")
      (Ref "sec:types-effect-simple") "中简单类型与效应系统的类型规则 (sub) 说的是, 纯的表达式总是可以被看作不纯的. 更一般地, 具有效应"
      $phi* "的表达式总是可以被看作具有更大的效应" (&supe (&prime $phi*) $phi*) ":"
      (MB (LRule "sub1" (Ty Γ (&: $e (TE $tau $phi*))) (&sube $phi* (&prime $phi*)) (Ty Γ (&: $e (TE $tau (&prime $phi*)))))))
   (P "正如" (Ref "sec:types-effect-simple") "结尾的例子所示, 这条类型规则不够灵活. 有时, 我们想" (Q "扩大")
      "函数的潜在效应, 例如在期待不纯函数的上下文中使用纯函数. 为此, 我们在值类型" $tau ", " $tau^ "之间引入一个" (Em "子类型")
      "关系" (&subty $tau $tau^) ", 并使用下面这条更强的规则:"
      (MB (LRule "sub" (Ty Γ (&: $e (TE $tau $phi*))) (&subty $tau $tau^) (&sube $phi* (&prime $phi*))
                 (Ty Γ (&: $e (TE $tau^ (&prime $phi*)))))))
   (P "子类型关系" $subty "定义为"
      (MB (split8 (Rule (&subty $tau $tau))
                  (Rule (&subty $sigma^ $sigma) (&sube $phi* (&prime $phi*)) (&subty $tau $tau^)
                        (&subty (EArr $sigma $phi* $tau) (EArr $sigma^ (&prime $phi*) $tau^))))))
   (P "注意实参类型中的" (Em "逆变") (&subty $sigma^ $sigma) ", 与之相对的是结果类型中的" (Em "协变") (&subty $tau $tau^) "以及潜在效应中的"
      (&sube $phi* (&prime $phi*)) ". 例如, 我们有"
      (MB (&subty (EArr $intk $0 $intk) (EArr $intk $1 $intk)))
      "因为纯函数可以被看作不纯的, 并且"
      (MB (&subty (EArr $intk $1 (@EArr $intk $0 $intk)) (EArr $intk $1 (@EArr $intk $1 $intk))))
      "因为返回纯函数的函数可以被看作返回不纯函数的函数, 但是"
      (MB (&subty (EArr (@EArr $intk $1 $intk) $1 $intk) (EArr (@EArr $intk $0 $intk) $1 $intk)))
      "因为以不纯函数为实参的函数可以被限制为只以纯函数为实参.")
   (P "使用 (sub) 规则, 现在可以把高阶函数" (&: (Tt "use_impure") (EArr (@EArr $intk $1 $intk) $1 $intk)) "应用于纯函数"
      (&: $f (EArr $intk $0 $intk)) ". 要么" $f "以超类型" (EArr $intk $1 $intk) "使用, 要么" :use_impure "以超类型"
      (EArr (@EArr $intk $0 $intk) $1 $intk) "使用.")
   (H3. "效应类型的行多态" #:id "sec:types-row-polymorphism")
   (P (B "子类型对于高阶函数的一个局限. ")
      "考虑一个数据结构上的内部迭代器, 例如列表的" :map "迭代器."
      (CodeB "let rec map f l =
    match l with [] -> [] | x :: l -> f x :: map f l"))
   (P :map "本身没有效应: " (Ap $map $f $l) "执行的效应就是" $f "执行的效应. 因此, 我们期望在" $f "是纯的时"
      (Ap $map $f) "被赋予纯函数类型, 否则被赋予不纯函数类型:"
      (MB (Tab "right left right"
               (list $map (&: $ (EArr (@EArr $sigma $0 $tau) $0 (@EArr (Ap $sigma $list) $0 (Ap $tau $list)))) (Lbl "i"))
               (list $map (&: $ (EArr (@EArr $sigma $1 $tau) $0 (@EArr (Ap $sigma $list) $1 (Ap $tau $list)))) (Lbl "ii")))))
   (P "然而, 这两个类型互不为对方的子类型, 并且它们的公共子类型"
      (EArr (@EArr $sigma $1 $tau) $0 (@EArr (Ap $sigma $list) $0 (Ap $tau $list)))
      "不是" :map "的有效类型. 因此, 我们需要" :map "定义的两个副本: 被赋予上面类型 (i) 的" (Code "map_pure")
      ", 以及被赋予上面类型 (ii) 的" (Code "map_impure") ".")
   (P (B "效应类型上的参数多态")
      "为这个问题提供了更好的解决办法. 我们可以向效应类型中加入效应类型变量" $rho ". 这些变量可以像" (Ref "sec:types-polymorphic-issues")
      "中的值类型变量" $alpha "一样被使用, 泛化和实例化. 特别地, 我们可以给" :map "函数一个高度多态的类型:"
      (MB (&: $map (Fa (: $alpha $beta $rho)
                             (EArr (@EArr $alpha $rho $beta) $0 (@EArr (Ap $alpha $list) $rho (Ap $beta $list)))))))
   (P "这个类型使" :map "函数不仅在被映射函数的实参类型" $alpha "和结果类型" $beta "上是通用的, 而且在其潜在效应" $rho
      "上也是通用的. 上面的类型 (i) 和 (ii) 都是这个多态类型的实例, 视情况取" (&= $alpha $sigma) ", " (&= $beta $tau) ", 以及"
      (&= $rho $0) "或" (&= $rho $1) ".")
   (P (B "参数多态与效应集合. ")
      "对于比" (Q "纯或不纯") "更丰富的效应类型, 例如" (Ref "sec:types-subtyping") "中描述的原子效应集合, 我们能否收获效应多态的好处? 例如考虑函数"
      (CodeB "let use f x = if x &lt; 0 then raise Error else f x"))
   (P "理想情况下, " (Ap $use $f $x) "的类型会说明这个表达式可能抛出" $f "可能抛出的任何异常, 外加" :Error
      "异常. 为此, 我们引入原子效应的可扩展集合" (&cup (en0 $F_1 $..h $F_n) $rho) ", 它表示效应" $F_1 ", " $..h ", " $F_n
      "外加来自效应变量" $rho "的所有效应. 于是, " :use "的期望类型将是:"
      (MB (&: $use (Fa (: $alpha $rho)
                             (EArr (@EArr $intk $rho $alpha) $0 (EArr $intk (&cup (cur0 $Error) $rho) $alpha))))))
   (P "可扩展集合有有趣的, 类似包含的性质. 通过实例化扩展变量" $rho ", 我们可以向集合中加入更多原子效应:")
   row-extend.svg
   (P "类似地, 通过实例化两个集合的扩展变量, 我们可以取它们的并:")
   row-union.svg
   (P "与" (Ref "sec:types-subtyping") "中在函数实参位置上逆变的子类型关系不同, 这种基于效应变量实例化的包含概念在所有位置上都是协变的. "
      "有些类型与效应系统, 例如" (Ref "sec:types-effects-row") "中的那个, 没有子类型规则, 而完全依赖效应变量实例化来表达包含.")
   (P (B "行与行多态. ")
      "类型的行由Wand (1987) 引入, 并由Rémy (1989) 进一步发展, 用来支持记录和对象的精确类型与类型推断. 它们为可扩展效应集合的思想提供了一种严格的表述. "
      "行的一个显著特征是, 它们不仅能表达这样一个集合中某个元素的存在, 还能表达它的不存在."
      (CTable (Row "行:" $phi* $::= $rho "行变量")
             (Row "" "" $\| $empty "空行")
             (Row "" "" $\| (RowE $F $pi $phi*) (Span $phi* "外加存在性为" $pi "的元素" $F))
             (Row "存在性:" $pi $::= $theta "存在性变量")
             (Row "" "" $\| $Abs "不存在")
             (Row "" "" $\| (Pre* $tau) (Span "以类型" $tau "存在"))))
   (P "行在" (Em "置换") "和" (Em "吸收") "的意义下被处理:"
      (MB (Tab "right left right"
               (list (&\; (&: $F_1 (_ $pi $1)) (&: $F_2 (_ $pi $2)) $phi*)
                     (: $= $F_2 $: (_ $pi $2) $\; $F_1 $: (_ $pi $1) $\; $phi*) (Mtext "(置换)"))
               (list (RowE $F $Abs $empty) (: $= $empty) (Mtext "(吸收)")))))
   (P "通过对行变量" $rho "使用一个种类系统, 我们可以确保行中从不包含重复的元素" $F ", 从而排除关于元素" $F
      "的矛盾信息的可能性, 并使合一是良定义的. 用行代替可扩展集合, 上面函数" :use "的类型是"
      (MB (&: $use (Fa (: $alpha $rho $theta)
                             (EArr (@EArr $intk (RowE $Error $theta $rho) $alpha) $0
                                   (EArr $intk (RowE $Error (Pre* $unitk) $rho) $alpha))))))
   (P "传给" :use "的函数" $f "可能有也可能没有" :Error "效应, 这由存在性变量" $theta "表达. 然而, " :use
      "的完全应用一定具有" :Error "效应, 这由" (Pre* $unitk) "存在性声明表达; 并且它具有其实参" $f "所具有的所有其他效应" $rho ".")
   (H3. "代数效应的一个多态类型与效应系统" #:id "sec:types-effects-row")
   (P "我们现在为" (Ref "sec:alg-lang-handlers") "中代数效应与处理器的小语言发展一个类型与效应系统. 这个系统旨在确保类型安全并防止"
      (Q "未处理效应") "错误. 它基于Hillerström和Lindley (2016), 把效应类型表示为行, 使用行多态但不使用子类型. 下面是语言的句法, 比"
      (Ref "sec:alg-lang-handlers") "中的稍作简化:"
      (CTable (Row "值:" $v $::= (alt $x $c (Lam $x $M)) "")
             (Row "计算:" (&cm $M $N) $::= (Ap $v $v^) "应用")
             (Row "" "" $\| (If $v $M $N) "条件")
             (Row "" "" $\| (Ap $val* $v) "平凡计算")
             (Row "" "" $\| (Do $x $M $N) "计算的顺序化")
             (Row "" "" $\| (Ap $perform* (app $F $v)) "执行效应")
             (Row "" "" $\| (With $H $M) "处理效应")
             (Row "处理器:" $H $::= (curb (Tab "left"
                                              (list (: (&-> (app $val* $x) (Sub* $M "val")) $\;))
                                              (list (: (&-> (EffOp0 $F_1 (&\; $x $k)) $M_1) $\;))
                                              (list $..v)
                                              (list (&-> (EffOp0 $F_n (&\; $x $k)) $M_n)))) "")))
   (P "下面是值类型和效应类型:"
      (CTable (Row "值类型:" (&cm $tau $sigma) $::= $alpha "变量")
             (Row "" "" $\| (alt $intk $boolk) "基本类型")
             (Row "" "" $\| (EArr $sigma $phi* $tau) "函数类型")
             (Row "" "" $\| (alt (Fa $alpha $tau) (Fa $rho $tau) (Fa $theta $tau)) "多态")
             (Row "效应类型:" $phi* $::= (alt $rho $empty (RowE $F $pi $phi*)) (Span "效应" $F "的行"))
             (Row "存在性类型:" $pi $::= (alt $theta $Abs (Pre* (&->> $sigma $tau))) "")))
   (P "效应类型中的记号" (&: $F (Pre* (&->> $sigma $tau))) "表示存在一个名为" $F "的效应, 它携带一个类型为" $sigma
      "的实参并产生一个类型为" $tau "的结果. 注意, 与" (Ref "sec:types-simple") "中不同, 这里没有效应值的可扩展数据类型" (Ap $tau $eff*)
      ". 效应" $F "只是名字, 不需要预先定义并给定一个固定的类型. 正是效应类型所携带的" (Pre* (&->> $sigma $tau))
      "信息确保了效应的执行者和处理者在类型上一致.")
   (Div #:attr* '((id "fig:types-handlers"))
        (P "值的类型: " (Ty Γ (&: $v $tau)))
        (MB (split8 (LRule "var" (&= (app Γ $x) $tau) (Ty Γ (&: $x $tau)))
                    (LRule "const" (&in $c (en0 $true $false)) (Ty Γ (&: $c $boolk)))
                    (LRule "abstr" (Ty Γ (&: $x $sigma) (&: $M (TE $tau $phi*))) (Ty Γ (&: (Lam $x $M) (EArr $sigma $phi* $tau))))))
        (P "计算的类型: " (Ty Γ (&: $M (TE $tau $phi*))))
        (MB (split8 (LRule "app" (Ty Γ (&: $v_1 (EArr $sigma $phi* $tau))) (Ty Γ (&: $v_2 $sigma)) (Ty Γ (&: (Ap $v_1 $v_2) (TE $tau $phi*))))
                    (LRule "cond" (Ty Γ (&: $v $boolk)) (Ty Γ (&: $M (TE $tau $phi*))) (Ty Γ (&: $N (TE $tau $phi*))) (Ty Γ (&: (If $v $M $N) (TE $tau $phi*))))))
        (MB (split8 (LRule "ret" (Ty Γ (&: $v $tau)) (Ty Γ (&: (Ap $val* $v) (TE $tau $phi*))))
                    (LRule "bind" (Ty Γ (&: $M (TE $sigma $phi*))) (Ty Γ (&: $x $sigma) (&: $N (TE $tau $phi*))) (Ty Γ (&: (Do $x $M $N) (TE $tau $phi*))))))
        (MB (split8 (LRule "perform" (Ty Γ (&: $v $sigma)) (Ty Γ (&: (Ap $perform* (app $F $v)) (TE $tau (@RowE $F (Pre* (&->> $sigma $tau)) $phi*)))))
                    (LRule "handle" (Ty Γ (&: $M (TE $sigma $psi))) (Ty Γ (&: $H (&rArr (TE $sigma $psi) (TE $tau $phi*))))
                           (Ty Γ (&: (With $H $M) (TE $tau $phi*))))))
        (P "另加: " $alpha ", " $rho ", " $theta "类型变量的泛化与实例化规则.")
        (P "处理器的类型: " (Ty Γ (&: $H (&rArr (TE $sigma $psi) (TE $tau $phi*)))))
        (MB (LRule "deep"
                   (Tab "center"
                        (list (&= $psi (&\; (&: $F_1 (Pre* (&->> (_ $sigma $1) (_ $tau $1)))) $..h (&: $F_n (Pre* (&->> (_ $sigma $n) (_ $tau $n)))) $omega)))
                        (list (&= $phi* (&\; (&: $F_1 (_ $pi $1)) $..h (&: $F_n (_ $pi $n)) $omega)))
                        (list (Ty Γ (&: $x $sigma) (&: (Sub* $M "val") (TE $tau $phi*))))
                        (list (: (Ty Γ (&: $x (_ $sigma $i)) (&: $k (EArr (_ $tau $i) $phi* $tau)) (&: $M_i (TE $tau $phi*)))
                                 (Side "对于" (&= $i (&cm $1 $..h $n))))))
                   (Ty Γ (&: (cur0 (&\; (&-> (app $val* $x) (Sub* $M "val")) (&-> (appl $F_1 $x $k) $M_1) $..h (&-> (appl $F_n $x $k) $M_n)))
                             (&rArr (TE $sigma $psi) (TE $tau $phi*))))))
        (Center "图13.2: 带代数效应与处理器的语言的一个类型与效应系统."))
   (P "图" (Href "#fig:types-handlers" "13.2") "列出了值, 计算和处理器的类型规则. 由于" (Q "值存在; 计算行事") " (P. Blain Levy), 值只有值类型 ("
      (Ty Γ (&: $v $tau)) "), 而计算既有值类型也有效应类型 (" (Ty Γ (&: $M (TE $tau $phi*))) "). 处理器的类型是值/效应类型的变换器 ("
      (Ty Γ (&: $H (&rArr (TE $sigma $psi) (TE $tau $phi*)))) ").")
   (P "值的规则不出所料. 在规则 (abstr) 中, 函数体" $M "的效应成为函数抽象" (Lam $x $M) "的潜在效应.")
   (P "一个值" $v "可以作为平凡计算" (Ap $val* $v) "使用, 具有我们所选择的任何效应类型" $phi* " (规则 (ret)). 通常, " $phi* "是"
      $empty "或一个效应变量" $rho ", 以表达没有效应, 但为了满足其他类型约束, 可能需要其他选择. 规则 (bind) 就是这样一个约束的例子: 同一个效应"
      $phi* "必须涵盖被" (Do $x $M $N) "顺序化的两个计算" $M "和" $N ".")
   (P "应用规则 (app) 和条件规则 (cond) 是" (Ref "sec:types-effect-simple") "中相应规则的更简单的版本. 第一条使用非平凡行类型的规则是执行效应的规则:"
      (MB (LRule "perform" (Ty Γ (&: $v $sigma)) (Ty Γ (&: (Ap $perform* (app $F $v)) (TE $tau (@RowE $F (Pre* (&->> $sigma $tau)) $phi*)))))))
   (P (Ap $perform* (app $F $v)) "的效应类型必须是非空的, 并且包含效应" $F ", 其存在性的类型为" (&->> $sigma $tau) ", 其中" $sigma
      "是实参" $v "的类型, 而" $tau "是" :perform "表达式结果的类型. 类型" $sigma "和" $tau "不是通过对" $F "的事先声明附加到"
      $F "上的: 不同的" (Ap $perform* $F) "表达式可以使用不同的类型.")
   (P "被处理的计算" (With $H $M) "的规则是直接的, 但处理器" $H "的规则则不然:"
      (MB (LRule "handle" (Ty Γ (&: $M (TE $sigma $psi))) (Ty Γ (&: $H (&rArr (TE $sigma $psi) (TE $tau $phi*))))
                 (Ty Γ (&: (With $H $M) (TE $tau $phi*))))))
   (P "处理器把一个值/效应类型" (TE $sigma $psi) "变换为另一个" (TE $tau $phi*) ". " (Q "之前") "的行 (" $psi ") 与" (Q "之后")
      "的行 (" $phi* ") 共享一个公共的后缀" $omega ", 它描述了除被处理的效应" $F_1 ", " $..h ", " $F_n "之外的效应. 效应" $F_i
      "必须在" $psi "中存在, 类型为" (&->> (_ $sigma $i) (_ $tau $i)) ", 而它在" $phi* "中可以具有我们所选择的任何存在性" (_ $pi $i)
      ". 如果处理器的各个情形" (Sub* $M "val") ", " $M_1 ", " $..h ", " $M_n "都不执行" $F_i ", 我们可以取" (&= (_ $pi $i) $Abs)
      ", 表示效应" $F_i "已被彻底处理.")
   (P "处理器的各个情形必须都具有同一个类型" (TE $tau $phi*) ". 值情形" (&-> (app $val* $x) (Sub* $M "val")) "在假设" (&: $x $sigma)
      "下定类型, 其中" $sigma "是被处理表达式的值类型. 每个效应情形" (&-> (appl $F_i $x $k) $M_i) "在假设" $x "具有类型" (_ $sigma $i)
      " (效应" $F_i "的实参类型), 并且" $k "具有类型" (EArr (_ $tau $i) $phi* $tau) " (" (Em "即") "一个期待类型为" (_ $tau $i)
      "的值的延续, " (_ $tau $i) "是" $F_i "的结果类型) 之下定类型.")
   (P "上面的类型是深处理器的类型. 对于浅处理器, 延续" $k "的类型将是" (EArr (_ $tau $i) $psi $sigma) "而不是" (EArr (_ $tau $i) $phi* $tau)
      ". 在浅的情形中, 延续不被处理器覆盖; 因此, 它的类型和效应就是被处理表达式的类型和效应" (TE $sigma $psi)
      ". 在深的情形中, 延续被处理; 因此, 它的类型和效应就是处理器的类型和效应" (TE $tau $phi*) ".")
   (P "Hillerström和Lindley (2016) 使用保持与进展论证证明了这个类型与效应系统的可靠性.")
   (H3. "行多态的局限与扩展" #:id "sec113")
   (P "行多态非常适合类型与效应系统. 它不仅为内部迭代器这样的通用高阶函数指派精确的类型, 还支持Hindley-Milner类型推断 (Milner, 1978)"
      -- "即在Haskell, OCaml, SML等语言中可以找到的基于合一的类型推断. 然而, Hindley-Milner类型推断与子类型不相容, "
      "要求所有包含都用行变量实例化来表达. 这带来了一些理论上和实践上的局限, 我们现在来讨论.")
   (P (B "效应类型的不精确. ")
      "行多态不考虑效应传播的方向. 这可能导致不精确的类型. 考虑:"
      (CodeB "g = λf: int –[ϕ]→ int. λb: bool.
      handle (if b then f 0 else perform E ())
      with { val(x) -> ret x; E(_, _) -> f 1 }"))
   (P "由于函数" :f "与执行效应" :E "在同一个条件表达式中被调用, " :f "的潜在效应" $phi* "必须承认" :E "的存在:"
      (MB (&= $phi* (RowE $E:monospace (Pre* (&->> $unitk $intk)) $psi)))
      "{译注: 原文此处写作" (Pre* (&->> $intk $intk)) ". " (Code "perform E ()") "的实参是" (Code "()") ", 结果用作" :int
      ", 所以应为" (Pre* (&->> $unitk $intk)) ".}")
   (P "然而, 在" :E "的处理器中的应用" (Ap $f:monospace $1) "具有效应" $phi* ", 整个" :handle $..h :with
      "表达式也是如此. 因此, 看起来效应" :E "总是可以逃出处理器, 即使在" :f "不执行" :E "时并非如此.")
   (P "我们可以给" :f "一个多态类型, 例如" (&= (_ $tau $1) (Fa $rho (EArr $intk $rho $intk))) "或"
      (&= (_ $tau $2) (Fa $theta (EArr $intk (RowE $E:monospace $theta $psi) $intk)))
      ". 在这种情形下, 处理器的效应类型将不再提到" :E "为存在, 但整个函数" :g "将只能应用于纯的函数" :f " (在"
      (_ $tau $1) "的情形中) 或不执行效应" :E "的函数 (在" (_ $tau $2) "的情形中). 不存在一个有效的" :g
      "的类型, 能说明它恰好具有与" :f "相同的效应, 无论这些效应是什么. "
      "{译注: 原文" (_ $tau $2) "的行写作" (RowE $E:monospace $theta $phi*) ", 但" $phi* "本身已经含有" :E
      ", 这样" :E "会在行中出现两次, 不符合行的良构条件. 这里已改为" (RowE $E:monospace $theta $psi) ".}")
   (P (B "效应类型的冗长. ")
      "行包含大量信息. 这使得它们难以阅读, 特别是在类型错误信息中. 在源代码中书写它们就更困难了. Hindley-Milner类型推断可以减轻这一负担, "
      "它能连同值类型一起自动推断出许多效应类型, 这样程序员就不必把它们写下来. 然而, 在数据类型定义和模块接口中, 类型仍然必须手工书写.")
   (P "在显示类型时, 可以省略那些不改变类型整体含义的效应类型. 例如, " (Fa $rho (EArr $sigma $rho $tau)) ", 其中" $rho
      "不出现在" $sigma "或" $tau "中, 可以显示为纯函数类型" (&-> $sigma $tau) ". 类似地, 行" (RowE $F $theta $phi*) ", 其中" $theta
      "被全称量化且不出现在其他地方, 可以显示为" $phi* ".")
   (P "在手工书写类型声明时, 普通的函数类型箭头" $-> "可以被读作纯函数类型:"
      (MB ((&split 1) (&: $f:monospace (&-> $sigma $tau)) $equiv
                      (&: $f:monospace (Fa $rho (EArr $sigma $rho $tau))))))
   (P "如果类型中有多个普通箭头, 让它们共享同一个行变量" $rho "通常是安全的, 如:"
      (MB (Tab "right left"
               (list (&: $f:monospace (&-> (@-> $sigma $boolk) (@-> $sigma $tau) (Ap $sigma $list) (Ap $tau $list))) $)
               (list $equiv (&: $f:monospace (Fa $rho (EArr (@EArr $sigma $rho $boolk) $rho $))))
               (list $ (Ind 3 (EArr (@EArr $sigma $rho $tau) $rho
                                    (EArr (Ap $sigma $list) $rho (Ap $tau $list))))))))
   (P "在少数情形中, 这种解读对于函数" :f "的实际实现可能过于严格. 例如, 如果实现从不调用它的" (&-> $sigma $boolk)
      "实参, 就可能出现这种情况. 在这种情形下, 可以在声明中显式地写出更精确的效应类型.")
   (P (B "关闭与重新打开行类型. ")
      "在" (Ref "sec:types-effects-row") "的系统中, 以一个可以被泛化的行变量" $rho "结尾的" (Q "开放") "行类型, 比以空行" $empty
      "结尾的" (Q "封闭") "行类型更灵活. 然而, 封闭的行类型更容易理解, 显示起来也更简单.")
   (P "Leijen (2017) 观察到, 对于函数的潜在效应, 可以在" (Q "开放") "和" (Q "封闭") "行类型之间进行转换. 关闭一个以变量" $rho
      "结尾的行, 可以先泛化" $rho ", 然后用" $empty "实例化它:"
      (MB (LRule "close"
                 (: (Ty Γ (&: $e (TE (EArr $sigma (&\; (&: $F_1 (_ $pi $1)) $..h (&: $F_n (_ $pi $n)) $rho) $tau) $phi*)))
                    (Side (&!in $rho (appl (It "FV") Γ $sigma $tau (_ $pi $1) $..h (_ $pi $n)))))
                 (Ty Γ (&: $e (TE (EArr $sigma (&\; (&: $F_1 (_ $pi $1)) $..h (&: $F_n (_ $pi $n)) $empty) $tau) $phi*)))))
      "{译注: 原文此规则的前提中漏掉了函数的实参类型" $sigma ". 另外, 原文的侧条件只要求" $rho "不在" (&cm $sigma $tau (_ $pi $1) $..h (_ $pi $n))
      "中自由出现; 既然这一步要先泛化" $rho ", 还需要" $rho "不在" Γ "中自由出现, 否则例如当" Γ "含有" (&: $f (EArr $intk $rho $intk))
      "时, 就能把" $f "自己的类型也关闭掉. 这里已在侧条件中补上" Γ ".}")
   (P "反过来, 我们可以加入下面的类型规则, 通过把最后的" $empty "替换为一个行变量" $rho ", 或更一般地替换为任意的行" $psi ", 来重新打开一个封闭的行:"
      (MB (LRule "open"
                 (Ty Γ (&: $e (TE (EArr $sigma (&\; (&: $F_1 (_ $pi $1)) $..h (&: $F_n (_ $pi $n)) $empty) $tau) $phi*)))
                 (Ty Γ (&: $e (TE (EArr $sigma (&\; (&: $F_1 (_ $pi $1)) $..h (&: $F_n (_ $pi $n)) $psi) $tau) $phi*))))))
   (P "Leijen (2017) 建议在为" :let "绑定定类型时使用规则 (close), 以在类型泛化之前移除尽可能多的行变量, 并在使用" :let
      "绑定的变量时使用规则 (open), 以重新获得开放行的灵活性.")
   (H3. "深入阅读" #:id "sec114")
   (P "类型与效应系统的更抽象的表述可以在Henglein等人 (2005) 中找到, 这是从类型系统的视角; 以及在Nielson等人 (1999) 中找到, 这是从静态分析的视角. "
      "Pottier和Rémy (2005) 是关于类型推断的参考文献, 其中包括一节关于行类型的内容.")
   (P "值限制在调和可变状态和控制算子与参数多态方面起着关键作用. 通过把它与子类型多态的思想相结合, 可以使它更灵活, 例如OCaml中使用的Garrigue (2004) 的放宽值限制. "
      "多态引用问题的早期解决办法包括追踪引用分配效应的类型与效应系统 (Talpin和Jouvelot, 1994), 但这些系统比值限制复杂得多.")
   (P "实验性语言Koka (" (Href "https://koka-lang.github.io/" "https://koka-lang.github.io")
      ") 使用一个带行多态的类型与效应系统来静态地控制代数效应 (Leijen, 2014; Leijen, 2017). 它可以说是当今可用的最先进, 最实用的类型与效应系统实现.")
   (P "Wadler和Thiemann (2003) 建立了简单效应系统与单子层次结构之间的对应. F*语言 (Swamy等人, 2016) 使用这样一个单子层次结构来为效应定类型.")
   (H2. "控制结构的Hoare逻辑" #:id "ch:hoare")
   (H3. "演绎验证回顾" #:id "sec116")
   (P "正如数学逻辑提供推理原则来证明数学定义的性质, 程序逻辑提供推理原则来证明程序的性质, 例如功能正确性. 这种基于逻辑的程序验证方法被称为"
      (Em "演绎验证") ".")
   (P "为了使用演绎验证, 程序必须先被标注上关于其状态的" (Em "逻辑断言") ", 例如"
      (Ul (Li (Em "前条件") ": 输入的预期性质;")
          (Li (Em "后条件") ": 输出的保证性质;")
          (Li "附加在循环或数据结构上的" (Em "不变式") ": 预期在每次循环迭代时或在数据结构的整个生存期内成立.")))
   (P "然后, 使用该编程语言的程序逻辑, 并借助自动或交互式定理证明, 我们可以证明前条件推出不变式和后条件.")
   (P "例如, 下面是一个C函数, 标注了用ACSL规范语言写成的逻辑断言:"
      (CodeB "/*@
  requires \\valid(a + (0..n-1));
  assigns  a[0..n-1];
  ensures  \\forall integer i; 0 &lt;= i &lt; n ==> a[i] == 0;
*/
void set_to_zero(int* a, size_t n) {
  for (size_t i = 0; i &lt; n; i++) {
    /*@ invariant \\forall integer j; 0 &lt;= j &lt; i ==> a[j] == 0 */
    a[i] = 0;
  }
}"))
   (P "前条件 (" (Code "requires") ") 说明传给" :set_to_zero "的参数" :a "必须指向一个大小至少为" :n
      "的有效数组. 后条件 (" (Code "ensures") ") 说明当" :set_to_zero "返回时, 数组" :a "的元素0到"
      (&- $n:monospace $1) "都包含值0. " (Code "assigns") "子句说明只有" :a "的这些元素被修改, 而不修改任何其他内存位置. 最后, 循环中的"
      (Code "invariant") "子句断言数组" :a "的前" :i "个元素已被设为0.")
   (H3. "Hoare逻辑: 结构化控制的一种程序逻辑" #:id "sec117")
   (P (B "从Turing到Floyd再到Hoare. ")
      "演绎验证最初是在表示为流程图 (控制流图, CFG) 并标注了逻辑断言的非结构化程序的背景下发展起来的. 这种方法最早出现在Turing (1949) 的一份早期通讯中, "
      "但这篇文字一直无人注意, 直到Morris和Jones (1984) 正式发表并评注了它. 同样的方法被Floyd (1967) 独立地重新发明并深入研究.")
   (P "然而, 程序逻辑的概念在Turing (1949) 和Floyd (1967) 中都没有出现. 相反, 它们关注的是演绎验证中程序逻辑之后的下一步: 从标注过的程序生成验证条件.")
   (P "作为演绎验证基础的程序逻辑出现在Hoare (1969) 的著名文章" (I "An Axiomatic Basis for Computer Programming")
      "中. Hoare考虑的不是流程图, 而是Algol风格的结构化程序. 这很重要, 因为程序逻辑与结构化控制是深深交织在一起的. "
      "不仅程序验证遵循程序的结构, 而且程序逻辑的规则也几乎与编程语言的控制结构一一对应, 正如本章其余部分所示.")
   (P (B "Hoare三元组. ")
      "与大多数程序逻辑一样, Hoare逻辑定义了命令" $c "与关于程序变量值的两个逻辑断言之间的三元关系: 前条件" $P "和后条件" $Q
      ". 这些关系被称为" (Q "Hoare三元组") ", 通常写作" (HS $P $c $Q) "或" (HT $P $c $Q) ".")
   (P (Q "强Hoare三元组") (HS $P $c $Q) "的意思是, 当命令" $c "在满足前条件" $P "的状态中开始时, 它总是无错误地终止, 并且其最终状态满足后条件" $Q ".")
   (P (Q "弱Hoare三元组") (HT $P $c $Q) "与之类似, 只是它不保证终止. 它的意思是, 当命令" $c "在满足前条件" $P
      "的状态中开始时, 它无错误地执行, 并且如果它终止, 其最终状态满足后条件" $Q ".")
   (Div #:attr* '((id "fig:hoare-weak"))
        (MB (split8 (LAx "skip" (HT $P $skip $P))
                    (LAx "assign" (HT (Subst $Q $x $e) (&:= $x $e) $Q))
                    (LRule "seq" (HT $P $s_1 $Q) (HT $Q $s_2 $R) (HT $P (&\; $s_1 $s_2) $R))))
        (MB (split8 (LRule "cond" (HT (&conj $P $b) $s_1 $Q) (HT (&conj $P (&neg $b)) $s_2 $Q) (HT $P (split2 $if $b $then $s_1 $else $s_2) $Q))
                    (LRule "while" (HT (&conj $P $b) $s $P) (HT $P (split2 $while $b $do $s) (&conj $P (&neg $b))))))
        (MB (LRule "consequence" (&=> $P $P^) (HT $P^ $s $Q^) (&=> $Q^ $Q) (HT $P $s $Q)))
        (Center "图14.1: IMP语言的弱Hoare逻辑规则."))
   (P (B "弱Hoare逻辑. ")
      "图" (Href "#fig:hoare-weak" "14.1") "展示了一个弱Hoare逻辑 (不保证终止的那种) 的规则. 这个逻辑适用于图"
      (Href "#fig:IMP-syntax" "6.1") "中的IMP语言.")
   (P "有两条公理, 分别对应于" :skip "和赋值语句. " :skip "不改变任何变量的值. 因此, 程序变量的任何在" :skip
      (Q "之前") "成立的性质" $P "在" (Q "之后") "也成立. 因此, 对所有" $P "有" (HT $P $skip $P) ".")
   (P "考虑一个赋值" (&:= $x $e) "以及一个后条件" $Q ". 后条件" $Q "不必对" $x "的所有可能的值都成立, 只需对刚刚赋给" $x "的值" $e
      "成立. 因此, " (Subst $Q $x $e) "必须在赋值" (Q "之前") "成立. 这就解释了 (assign) 公理" (HT (Subst $Q $x $e) (&:= $x $e) $Q) ". 例如,"
      (MB (HT (: $1 $<= (&+ $x $1) $< (Mn "10")) (&:= $x (&+ $x $1)) (: $1 $<= $x $< (Mn "10")))))
   (P "规则 (consequence) 允许我们调整命令" $s "的前条件和后条件. 我们可以把前条件" $P^ "替换为一个更强或等价的前条件" $P " (即"
      (&=> $P $P^) "), 并把后条件" $Q^ "替换为一个更弱或等价的后条件" $Q " (即" (&=> $Q^ $Q)
      "). 例如, 结合 (consequence) 和 (assign) 规则, 我们有"
      (MB (Rule (&==> (: $0 $<= $x $< $9) (: $1 $<= (&+ $x $1) $< (Mn "10")))
                (HT (: $1 $<= (&+ $x $1) $< (Mn "10")) (&:= $x (&+ $x $1)) (: $1 $<= $x $< (Mn "10")))
                (&==> (: $1 $<= $x $< (Mn "10")) (: $1 $<= $x $< (Mn "11")))
                (HT (: $0 $<= $x $< $9) (&:= $x (&+ $x $1)) (: $1 $<= $x $< (Mn "11"))))))
   (P "同样通过结合这两条规则, 我们可以证明Floyd的赋值规则:"
      (MB (HT $P (&:= $x $e) (Ex $x_0 (&conj (&= $x (Subst $e $x $x_0)) (Subst $P $x $x_0))))))
   (P "其余三条规则刻画了IMP的三种控制结构的本质: 顺序, 条件语句和" :while "循环."
      (MB (LRule "seq" (HT $P $s_1 $Q) (HT $Q $s_2 $R) (HT $P (&\; $s_1 $s_2) $R))))
   (P "断言" $Q "描述了" (&\; $s_1 $s_2) "执行期间的中间状态. 它充当" $s_1 "的后条件和" $s_2 "的前条件. " (&\; $s_1 $s_2) "的前条件与"
      $s_1 "的前条件相同. " $s_2 "的后条件与" (&\; $s_1 $s_2) "的后条件相同."
      (MB (LRule "cond" (HT (&conj $P $b) $s_1 $Q) (HT (&conj $P (&neg $b)) $s_2 $Q) (HT $P (split2 $if $b $then $s_1 $else $s_2) $Q))))
   (P "条件语句的两个分支" $s_1 "和" $s_2 "都必须保证后条件" $Q ". " (Q "then") "分支" $s_1 "除了前条件" $P "之外, 还可以假设条件"
      $b "为真, 因为如果" $b "为假, 它就不会被执行. 类似地, " (Q "else") "分支" $s_2 "除了" $P "之外还可以假设" $b "为假."
      (MB (LRule "while" (HT (&conj $P $b) $s $P) (HT $P (split2 $while $b $do $s) (&conj $P (&neg $b))))))
   (P :while "循环的前条件" $P "被用作循环不变式. 循环体" $s "可以假设" $P "在开始时成立, 并且循环条件" $b "为真. 然后它必须保证"
      $P "在" $s "结束时成立, 以便下一次迭代可以进行. 当循环退出时, 不变式" $P "成立且条件" $b "为假. 因此, 循环的后条件是" (&conj $P (&neg $b)) ".")
   (Div #:attr* '((id "fig:hoare-Euclid"))
        (let* ((a $a:monospace) (b $b:monospace) (q $q:monospace) (r $r:monospace)
               (inv (lambda (qq rr) (&conj (&= a (&+ (&d* b qq) rr)) (&<= $0 rr)))))
          (MB (Tab "left"
                   (list (&rArr (cur0 (&<= $0 a)) (cur0 (inv $0 a))))
                   (list (: (&:= r a) $\;))
                   (list (cur0 (inv $0 r)))
                   (list (: (&:= q $0) $\;))
                   (list (cur0 (inv q r)))
                   (list (split2 $while (&>= r b) $do))
                   (list (Ind 1 (pare (Tab "left"
                                           (list (: (cur0 (&conj (&= a (&+ (&d* b q) r)) (&<= $0 r) (&>= r b))) $rArr))
                                           (list (cur0 (&conj (&= a (&+ (&d* b (@+ q $1)) (@- r b))) (&<= $0 (&- r b)))))
                                           (list (: (&:= r (&- r b)) $\;))
                                           (list (cur0 (&conj (&= a (&+ (&d* b (@+ q $1)) r)) (&<= $0 r))))
                                           (list (&:= q (&+ q $1)))
                                           (list (cur0 (inv q r)))))))
                   (list (: (cur0 (&conj (&= a (&+ (&d* b q) r)) (&<= $0 r) (&< r b))) $rArr))
                   (list (cur0 (&conj (&= q (&/ a b)) (&= r (Mod a b))))))))
        (Center "图14.2: Euclid除法算法的演绎验证. " (: (&\; $s_1 (cur0 $Q)) $s_2) "表示" $Q "是" $s_1 "的后条件和" $s_2 "的前条件. "
                (&rArr (cur0 $P) (cur0 $P^)) "表示对推论规则的一次应用."))
   (P "图" (Href "#fig:hoare-Euclid" "14.2") "展示了在弱Hoare逻辑中验证下面这个Euclid除法算法的步骤:"
      (MB (Tab "left"
               (list (: (&\; (&:= $r:monospace $a:monospace) (&:= $q:monospace $0)) $\;))
               (list (split2 $while (&>= $r:monospace $b:monospace) $do (@\; (&:= $r:monospace (&- $r:monospace $b:monospace)) (&:= $q:monospace (&+ $q:monospace $1))))))))
   (P "假设开始时" (&>= $a:monospace $0) ", 这个验证表明执行结束时" (&= $q:monospace (&/ $a:monospace $b:monospace)) "且"
      (&= $r:monospace (Mod $a:monospace $b:monospace)) ". 注意, 我们证明的是部分正确性, 而不是终止性: 若" (&<= $b:monospace $0) ", 程序会无限循环.")
   (P (B "强Hoare逻辑. ")
      "图" (Href "#fig:hoare-strong" "14.3") "展示了强Hoare三元组" (HS $P $c $Q)
      "的规则, 这些三元组除了部分正确性之外还保证终止. 除了循环的规则, 这些规则与弱三元组的规则类似. 事实上, " :skip
      "和赋值语句总是终止, 而顺序和条件语句保持终止性. 只有循环会导致发散, 例如" (split2 $while $true $do $s) "."
      (MB (LRule "while" (Fa $alpha (HS (&conj $P $b (&= $e $alpha)) $s (&conj $P (: $0 $<= $e $< $alpha))))
                 (HS $P (split2 $while $b $do $s) (&conj $P (&neg $b))))))
   (P :while "循环的规则借助一个" (Em "变式") "表达式" $e "来确保终止, 它是一个在每次循环迭代中严格减小的非负整数表达式. "
      "对于某些复杂的循环, 需要多个按字典序排列的变式来证明终止.")
   (P $e "的减小是用一个" (Em "幽灵变量") $alpha "来表达的: 一个不可赋值的数学变量, 在前条件和后条件中具有相同的值. 因此, 在" $s
      "的前条件中有" (&= $e $alpha) "而在其后条件中有" (&< $e $alpha) ", 就意味着" $e "在" $s "的执行期间严格减小.")
   (P "例如, 如果" (Code "Ediv") "是图" (Href "#fig:hoare-Euclid" "14.2") "中的Euclid除法程序, 我们可以证明如下的强三元组:"
      (MB (HS (&conj (&>= $a:monospace $0) (&> $b:monospace $0)) (Tt "Ediv")
              (&conj (&= $q:monospace (&/ $a:monospace $b:monospace)) (&= $r:monospace (Mod $a:monospace $b:monospace))))))
   (P "循环变式是变量" :r ", 只要" (&> $b:monospace $0) ", 它在每次循环迭代时都严格减小.")
   (Div #:attr* '((id "fig:hoare-strong"))
        (MB (split8 (LAx "skip" (HS $P $skip $P))
                    (LAx "assign" (HS (Subst $Q $x $e) (&:= $x $e) $Q))
                    (LRule "seq" (HS $P $s_1 $Q) (HS $Q $s_2 $R) (HS $P (&\; $s_1 $s_2) $R))))
        (MB (split8 (LRule "cond" (HS (&conj $P $b) $s_1 $Q) (HS (&conj $P (&neg $b)) $s_2 $Q) (HS $P (split2 $if $b $then $s_1 $else $s_2) $Q))
                    (LRule "while" (Fa $alpha (HS (&conj $P $b (&= $e $alpha)) $s (&conj $P (: $0 $<= $e $< $alpha))))
                           (HS $P (split2 $while $b $do $s) (&conj $P (&neg $b))))))
        (MB (LRule "consequence" (&=> $P $P^) (HS $P^ $s $Q^) (&=> $Q^ $Q) (HS $P $s $Q)))
        (Center "图14.3: IMP语言的强Hoare逻辑规则"))
   (P (B "其他种类的循环. ")
      "我们可以为" :while "循环以外的其他类型的循环提供验证规则. 这些规则可以从Hoare逻辑的规则以及这些其他循环用" :while
      "循环的编码推导出来.")
   (P "例如, 下面是" :do $..h :while "循环的一条规则, 其中退出测试位于每次迭代的末尾:"
      (MB (Rule (HT $P $s $Q) (&=> (&conj $Q $b) $P) (HT $P (split2 $do $s $while $b) (&conj $Q (&neg $b)))))
      "它由" (split2 $do $s $while $b) "与" (&\; $s (split2 $while $b $do $s)) "的等价性得出.")
   (P "类似地, 我们可以为退出测试位于循环体中间的Ada风格循环推导出一条规则:"
      (MB (Rule (HT $P $s_1 $Q) (HT (&conj $Q (&neg $b)) $s_2 $P)
                (HT $P (split2 (kw "loop") (: $s_1 $\;) (kw "exit") (kw "when") (: $b $\;) $s_2 $end) (&conj $Q $b)))))
   (P "计数" :for "循环更有意思, 因为如果循环体总是终止, 它们就保证终止. 把"
      (MB (: (split2 $for (&= $i $ell) $to $h $do $s) (Side "定义为等价于") $quad
             (&\; (&:= $i $ell) (split2 $while (&<= $i $h) $do (@\; $s (&:= $i (&+ $i $1)))))))
      "我们可以为这个计数循环推导出如下的强Hoare三元组:"
      (MB (Rule (Txt $i "和" (app (It "FV") $h) "在" $s "中不被赋值")
                (HS (&conj $P (&<= $ell $i $h)) $s (Subst $P $i (&+ $i $1)))
                (HS (&conj (Subst $P $i $ell) (&<= $ell (&+ $h $1))) (split2 $for (&= $i $ell) $to $h $do $s) (Subst $P $i (&+ $h $1)))))
      "{译注: 原文此处 (以及下一句中) 的前条件写作" (&<= $ell (&- $h $1)) ". 当" (&= $ell (&+ $h $1)) "或" (&= $ell $h)
      "时循环结束时同样有" (&= $i (&+ $h $1)) ", 能保证这一点的最弱前条件应为" (&<= $ell (&+ $h $1)) ".}")
   (P "前条件" (&<= $ell (&+ $h $1)) "是确保结束时" (&= $i (&+ $h $1)) "的最弱前条件. 对" $s "的句法限制确保了在循环体" $s
      "的一次执行期间, " $i "和" $h "的自由变量都不被修改. 否则, 终止性可能受到损害, 例如"
      (split2 $for (&= $i $0) $to $0 $do (&:= $i (&- $i $1))) "或" (split2 $for (&= $i $0) $to $h $do (&:= $h (&+ $h $1))) ".")
   (P "我们可以不施加句法限制, 而是添加证明义务, 确保" $i "和" $h "在" $s "的开始和结束时具有相同的值:"
      (MB (Fa (: $alpha $beta)
             (HS (&conj $P (&<= $ell $i $h) (&= $h $alpha) (&= $i $beta)) $s
                 (&conj (Subst $P $i (&+ $i $1)) (&= $h $alpha) (&= $i $beta))))))
   (H3. "跳转的Hoare逻辑" #:id "sec:hoare-jumps")
   (P (B "在程序逻辑中处理" (Q "goto") ". ")
      "正如Hoare在他的开创性论文的结论中所写,")
   (Blockquote
    (P "真正造成困难的领域是标签与跳转, 指针, 以及名字参数. 使用了这些特性的程序的证明很可能会很繁复, 而这反映在底层公理的复杂性上也就不足为奇了. (Hoare, 1969)"))
   (P "一个明显的" (Q "真正的困难") "是, " :goto "跳转产生了Hoare逻辑的规则没有考虑到的控制流. 例如考虑"
      (MB (split2 $if $b $then (&: $L $s) $else (Ap $goto $L)))
      "命令" $s "不仅可以如规则 (conditional) 所断言的那样在" (&= $b $true) "时进入, 也可以在" (&= $b $false)
      "时进入, 因为在后一种情形中执行了到标签" $L "的跳转. 为了考虑到这一事实, 程序逻辑必须确保" $s "的前条件无论以何种方式进入都成立, "
      "无论是通过正常的执行流还是通过" (Ap $goto $L) ".")
   (P (B "Clint和Hoare的goto规则. ")
      "Clint和Hoare (1972) 为Algol风格的块作用域标签和" :goto "提出了如下规则:"
      (MB (LRule "label" (&entailL (HT $R (Ap $goto $L) $false) (HT $P $s_1 $R))
                 (&entailL (HT $R (Ap $goto $L) $false) (HT $R $s_2 $Q))
                 (HT $P (split2 $begin (&\; $s_1 (&: $L $s_2)) $end) $Q))))
   (P "记号" (&entailL $A $B) " (读作" (Q $A "蕴涵" $B) ") 对应于自然演绎中的假言判断: 在Hoare逻辑的规则之外再假设" $A ", 我们可以推导出" $B ".")
   (P "上面规则的前提说明, " $s_1 "和" $s_2 "是在额外的前提" (HT $R (Ap $goto $L) $false) "下验证的, 利用 (consequence) 规则, 从这个前提可以对任何断言"
      $X "推导出" (HT $R (Ap $goto $L) $X) ". 这确保了" $s_2 "的前条件" $R "无论" $s_2 "是在" $s_1 "结束后正常进入, 还是通过" $s_1 "或" $s_2
      "中的" (Ap $goto $L) "语句进入, 都成立.")
   (P "注意, " (Ap $goto $L) "语句没有公理. 关于一个" :goto "跳转唯一能推导出的三元组, 是那些由 (label) 规则引入的假言判断"
      (HT $R (Ap $goto $L) $false) "得出的三元组. {译注: 原文此处把规则称为 (scoped-label), 与上面规则的名字 (label) 不一致.}")
   (P (B "Clint和Hoare规则的问题. ")
      "O’Donnell (1982) 指出了Clint和Hoare (1972) 所提出方法的一些微妙之处. 首先, 在定义同名标签" $L "的嵌套块的情形中"
      (MB (split2 $begin $..h $begin $..h (&: $L $..h) $end $..h (: $L $:) $..h $end))
      "与" $L "相关联的" (Q "那个") "前条件是有歧义的:"
      (MB (&entailL (HT $R_1 (Ap $goto $L) $false) (@ (&entailL (HT $R_2 (Ap $goto $L) $false) $X))))
      "这个问题可以通过重命名其中一个标签" $L "来解决, 以确保标签名的新鲜性.")
   (P "其次, " (&entailL (HT $R (Ap $goto $L) $false) $A) "的逻辑处理是微妙的: 它必须被当作逻辑蕴涵, 而不是逻辑推出" (Q (HT $R (Ap $goto $L) $false) "在某个模型中推出" $A)
      ". 在后一种情形中, 由于" (HT $R (Ap $goto $L) $false) "不受Hoare逻辑的公理和规则的约束, 我们可以把它取为假. 那么推出就会平凡地成立, 我们就可以推导出不正确的Hoare三元组, 例如:"
      (MB (Rule (&==> (HT $false (Ap $goto $L) $false) (HT $true (Ap $goto $L) $false))
                (&==> (HT $false (Ap $goto $L) $false) (HT $false $skip $false))
                (split1 (Mtext "✘") (HT $true (split2 $begin (&\; (Ap $goto $L) (&: $L $skip)) $end) $false)))))
   (P "当被理解为推出" (&==> (HT $false (Ap $goto $L) $false) (HT $true (Ap $goto $L) $false))
      "时, 第一个前提可以被认为是真的, 但当被理解为逻辑蕴涵" (&entailL (HT $false (Ap $goto $L) $false) (HT $true (Ap $goto $L) $false))
      "时, 它不成立. 这是因为规则 (consequence) 不允许我们把一个" :false "前条件替换为一个" :true "前条件, 并且没有其他规则适用于这里.")
   (P (B "Arbib-Alagic-de Bruin方法. ")
      "看待" :goto "语句的另一种方式是, 把它看作除了到达命令末尾之外的另一种退出命令的方式. 如果有多种方式退出一个命令, 我们可以在验证中使用多个后条件, 每种退出方式一个.")
   (P "这种方法最早由Arbib和Alagic (1979) 提出, 并由de Bruin (1981) 进一步研究. "
      "{译注: 原文本段标题写作" (Q "de Bruijn") ", 而正文写作de Bruin; 这里的作者是Arie de Bruin, 标题已改正.} Hoare三元组变成四元组"
      (MB (HQ $P $s $Q $J))
      "其中" $J " (取自" (Q "jumps") ") 是一个从标签到断言的映射. 这个四元组的意思是" (Q "如果命令" $s "在满足" $P "的初始状态中开始并正常终止, 那么最终状态满足" $Q
                                                                                     "; 如果它通过执行一条" (Ap $goto $L) "语句提前终止, 那么那一点的状态满足" (app $J $L))
      ". 后条件" $J "可以像通常的后条件" $Q "一样被减弱."
      (MB (Rule (&=> $P $P^) (HQ $P^ $s $Q^ $J^) (&=> $Q^ $Q)
                (Fa $L (&=> (app $J^ $L) (app $J $L)))
                (HQ $P $s $Q $J))))
   (P "对于总是正常终止的命令, 后条件" $J "可以是假的:"
      (MB (split8 (HQ $P $skip $P (Lam $L $false)) (HQ (Subst $Q $x $e) (&:= $x $e) $Q (Lam $L $false)))))
   (P $J "在顺序的各个子命令之间共享 (条件语句和循环也类似):"
      (MB (Rule (HQ $P $s_1 $R $J) (HQ $R $s_2 $Q $J) (HQ $P (&\; $s_1 $s_2) $Q $J))))
   (P "一条" (Ap $goto $L) "语句的所有后条件都可以是假的, 除了" (app $J $L) ", 它就是" :goto "的前条件" $P ":"
      (MB (HQ $P (Ap $goto $L) $false (Lam $L^ (If (&= $L^ $L) $P $false)))))
   (P "在一个把标签" $L "关联到命令" $s_2 "的块中, 所有经由" (Ap $goto $L) "的退出都必须满足" $s_2 "的前条件" $R ":"
      (MB (Rule (&= $J^ (Lam $L^ (If (&= $L^ $L) $R (app $J $L^))))
                (HQ $P $s_1 $R $J^) (HQ $R $s_2 $Q $J^)
                (HQ $P (split2 $begin (&\; $s_1 (&: $L $s_2)) $end) $Q $J)))
      "{译注: 原文" $J^ "的else分支写作" (app $J $L) ", 这样对其他标签的退出都会得到" $L "的后条件. 应为" (app $J $L^) ", 这里已改正.}")
   (P (B "从循环中提前退出. ")
      "多个后条件的技巧也适用于从循环中的结构化提前退出, 例如" :break "语句. 在这种情形下, 我们可以使用四元组" (HQ $P $s $Q $B)
      ", 其中" $Q "是正常的后条件, " $B "是因" :break "语句而提前终止的后条件. 也许令人困惑的是, " $B "也是" :break "语句的前条件:"
      (MB (HQ $B $break* $false $B)))
   (P "由于" :break "语句从不正常终止, 正常的后条件可以取为" :false ". 下面是" :while "循环的规则:"
      (MB (Rule (HQ (&conj $P $b) $s $P $Q) (&=> (&conj $P (&neg $b)) $Q) (HQ $P (split2 $while $b $do $s) $Q $false))))
   (P "循环捕获循环体" $s "执行的" :break "语句, 把它们转换为循环的正常终止. 因此, 循环的" :break "后条件可以是"
      :false ", 而循环体的" :break "后条件就是循环的正常后条件" $Q ".")
   (P "我们可以扩展上面的规则, 使" :while "循环带有一个Python风格的" :else "子句, 它只在循环正常终止时执行, 而在" :break "时不执行:"
      (MB (Rule (HQ (&conj $P $b) $s $P $Q) (HQ (&conj $P (&neg $b)) $s^ $Q $B) (HQ $P (split2 $while $b $do $s $else $s^) $Q $B))))
   (P (B "提前退出的统一处理. ")
      "与其每加入一种退出命令的新方式就添加一个后条件, 我们可以使用单个后条件, 它是一个函数:"
      (MB (&: $Q (&\|-> (Mtext "退出类型") (Mtext "断言"))))
      "退出类型" $K "例如有"
      (CTable (Row $K $::= $norm "正常终止")
             (Row "" $\| (alt (Exit "break" $n) (Exit "continue" $n)) "多层循环退出")
             (Row "" $\| (Exit "return" $v) "函数返回")
             (Row "" $\| (Exit "goto" $L) "跳转")
             (Row "" $\| (Exit "exn" $E) "抛出异常")))
   (P "触发退出的命令的规则都具有相同的形状:"
      (MB (Tab "left left"
               (list (HT $P $skip (MapTo $norm $P)) (HT $P $break* (MapTo (Exit "break" $1) $P)))
               (list (HT $P (Ap $break* $n) (MapTo (Exit "break" $n) $P)) (HT $P (Ap $continue* $n) (MapTo (Exit "continue" $n) $P)))
               (list (HT $P (Ap $goto $L) (MapTo (Exit "goto" $L) $P)) (HT $P (Ap $raise* $E) (MapTo (Exit "exn" $E) $P)))))
      "我们把函数" (Lam $K^ (If (&= $K^ $K) $P $false)) "记作" (MapTo $K $P) ".")
   (P "每个控制结构处理一种或多种退出类型, 方法是对相应的后条件添加约束. 例如, 顺序处理正常终止:"
      (MB (Rule (HT $P $s_1 (&+ $Q (MapTo $norm $R))) (HT $R $s_2 $Q) (HT $P (&\; $s_1 $s_2) $Q)))
      "我们把函数" (Lam $K^ (If (&= $K^ $K) $P (app $Q $K^))) "记作" (&+ $Q (MapTo $K $P)) ".")
   (P "循环除了正常终止之外, 还处理" :break "和" :continue "退出:"
      (MB (Rule (&= $Q^
                    (&+ $Q (brac (Tab "left"
                                      (list (: (&\|-> $norm $P) $\;))
                                      (list (: (&\|-> (Exit "break" $1) (app $Q $norm)) $\;))
                                      (list (: (&\|-> (Exit "break" (&+ $n $1)) (app $Q (Exit "break" $n))) $\;))
                                      (list (: (&\|-> (Exit "continue" $1) $P) $\;))
                                      (list (&\|-> (Exit "continue" (&+ $n $1)) (app $Q (Exit "continue" $n))))))))
                (HT (&conj $P $b) $s $Q^) (&=> (&conj $P (&neg $b)) (app $Q $norm))
                (HT $P (split2 $while $b $do $s) $Q))))
   (P "标签" $L "的声明处理" (Exit "goto" $L) "退出:"
      (MB (Rule (HT $P $s_1 (&+ $Q (bra0 (&cm (&\|-> $norm $R) (&\|-> (Exit "goto" $L) $R)))))
                (HT $R $s_2 (&+ $Q (MapTo (Exit "goto" $L) $R)))
                (HT $P (split2 $begin (&\; $s_1 (&: $L $s_2)) $end) $Q))))
   (P "异常处理器处理" (Exit "exn" $E) "退出:"
      (MB (Rule (HT $P $s_1 (&+ $Q (MapTo (Exit "exn" $E) $R))) (HT $R $s_2 $Q)
                (HT $P (split2 $try* $s_1 (kw "catch") (&-> $E $s_2)) $Q))))
   (H3. "协程与协作式线程的Hoare逻辑" #:id "sec:hoare-coroutines")
   (P (B "向IMP添加协程. ")
      "Clint (1973) 考虑了非对称协程的如下表述:"
      (MB (split2 (kw "coroutine") (&= $p $s_1) $in* $s_2))
      "当消费者" $s_2 "执行" (Ap $call $p) "时, " $s_1 "的执行开始, 或者在" $s_1 "最近一次执行的" (Ap (kw "yield") $p)
      "之后恢复. 当生产者" $s_1 "执行" (Ap (kw "yield") $p) "时, " $s_2 "的执行在" $s_2 "最近一次执行的" (Ap $call $p)
      "之后恢复. 只要" $s_1 "或" $s_2 "之一终止, " :coroutine "命令就终止. " $s_1 "和" $s_2 "之间的值交换通过共享变量进行."
      (CodeB "var obs: int, c: int = 0, h: array [0..M] of int = { 0, ... }
coroutine p =
    begin
        while c &lt; N do
            h[obs] := h[obs] + 1;  c := c + 1;
            yield p
        done
    end
in
    ... obs = 12; call p; ...
    ... obs = 41; call p; ..."))
   (P "在上面的例子中, 协程" :p "维护所观察到的值" :obs "的一个直方图" :h ", 并在观察到" :N
      "个值之后立即停止. 这个协程的客户以不同的" :obs "值 (这里是12和41) 调用" :p ".")
   (P (B "Clint的协程规则. ")
      "我们为每个协程" $p "关联两个断言" $A_p "和" $B_p ":"
      (Ul (Li $A_p "是" (Ap $call $p) "的前条件, 因而也是" (Ap (kw "yield") $p) "的后条件, 因为" (Ap $call $p)
              "会重新启动一个停住的" (Ap (kw "yield") $p) "命令;")
          (Li $B_p "是" (Ap (kw "yield") $p) "的前条件, 因而也是" (Ap $call $p) "的后条件, 因为" (Ap (kw "yield") $p)
              "会重新启动一个停住的" (Ap $call $p) "命令.")))
   (P "Clint (1973) 为" :coroutine "构造提出了如下规则:"
      (MB (Rule (&entailL (HT $B_p (Ap (kw "yield") $p) $A_p) (HT $A_p $s_1 $Q))
                (&entailL (HT $A_p (Ap $call $p) $B_p) (HT $P $s_2 $Q))
                (HT $P (split2 (kw "coroutine") (&= $p $s_1) $in* $s_2) $Q))))
   (P "与Clint和Hoare的" :goto "规则 (" (Ref "sec:hoare-jumps") ") 一样, Clint的协程规则在前提中使用蕴涵" $vdash
      ": 生产者" $s_1 "的验证可以假设" (HT $B_p (Ap (kw "yield") $p) $A_p) ", 而消费者" $s_2 "的验证可以假设" (HT $A_p (Ap $call $p) $B_p) ".")
   (P $s_1 "和" $s_2 "都必须保证" :coroutine "语句的后条件" $Q ", 因为只要" $s_1 "或" $s_2 "终止, 后者就终止.")
   (P "生产者" $s_1 "的前条件是" $A_p ", 因为" $s_1 "在" $s_2 "第一次调用" $p "时开始, 所处的状态满足" $p "的前条件" $A_p
      ". 与之相对, 消费者" $s_2 "的前条件是" $P ", 即整个" :coroutine "语句的前条件, 因为" $s_2
      "立即开始执行. {译注: 原文这句话中两次把消费者写作" $s_1 ", 应为" $s_2 ".}")
   (P "下面是上述" (Q "直方图") "例子的验证概要:"
      (CodeB "coroutine p =
    begin { " (I "I") " ∧ 0 ≤ obs ≤ M }
        while c &lt; N do
            h[obs] := h[obs] + 1;  c := c + 1;
            { " (I "I") " } yield p { " (I "I") " ∧ 0 ≤ obs ≤ M }
        done
    end
in
    ... obs = 12; { " (I "I") " ∧ 0 ≤ obs ≤ M } call p; { " (I "I") " } ...
    ... obs = 41; { " (I "I") " ∧ 0 ≤ obs ≤ M } call p; { " (I "I") " } ...")
      "{译注: 原文这段概要中第二次调用写作" (Code "obs = 45") ", 与上面的程序 (" (Code "obs = 41") ") 不一致.}")
   (P "不变式" $I "说明观察次数" :c "不大于" :N ", 并且直方图之和为" :c ":"
      (MB (&≜ $I (&conj (&<= $c:monospace $N:monospace) (&= $c:monospace (sum (&= $i $0) $M:monospace (app $h:monospace $i))))))
      "{译注: 原文求和的上界写作" (&- $M:monospace $1) ". 由于数组" :h "的下标范围是" (Code "[0..M]") "且" (&<= $0 $obs $M:monospace)
      ", 上界应为" $M:monospace ".}")
   (P "每个" :call "语句的前条件" $A_p "是" (&conj $I (&<= $0 $obs $M:monospace)) ". 这确保了访问" (app $h:monospace $obs)
      "不越界. 后条件" $B_p "就是关联" :c "和" :h "的正确性不变式" $I ".")
   (P (B "向IMP添加协作式线程. ")
      "考虑下面的命令:"
      (MB (split2 (kw "run") (&par $s_1 $..c $s_n) $end))
      "命令" $s_1 ", " $..h ", " $s_n "的执行是交错的. 每个命令在准备好挂起自己并把控制转移给另一个命令时执行一条" :yield
      "语句. 两条" :yield "语句之间的执行是顺序的. 当所有命令" $s_i "都终止时, 命令" :run $..h :end "终止.")
   (P "下面是一个以这种风格编写的生产者-消费者模型的例子:")
   (CTable
    (Row :run (BigPar "(") (CodeB "while true do
   while full do
      yield;
   data := produce();
   full := true") (BigPar "&Verbar;") (CodeB "while true do
   while not full do
      yield;
   consume(data);
   full := false") (BigPar ")") :end))
   (P "两个线程通过一个邮箱传递值, 邮箱由共享变量" :data "和Boolean共享变量" :full "组成. " :full
      "变量指示" :data "变量是否包含一个有效的值. 起初, " :full "为" :false ". 生产者线程 (左边) 等待邮箱为空 ("
      (Em "即") :full "为" :false "), 然后把一个值写入" :data "并把邮箱标记为非空. 消费者线程 (右边) 等待邮箱非空. "
      "然后它取出并处理邮箱的内容 (" :data "), 并把邮箱标记为空.")
   (P (B "协作式线程的一条规则. ")
      "下面这条" :run $..h :end "构造的验证规则是Clint协程规则的一个对称化版本:"
      (MB (Rule (: (&entailL (HT $P (kw "yield") $P) (HT $P $s_i $Q)) (Side "对于" (&= $i (&cm $1 $..h $n))))
                (HT $P (split2 (kw "run") (&par $s_1 $..c $s_n) $end) $Q))))
   (P "前条件" $P "是在每次" (Q "上下文切换") "时成立的不变式: 当一条" :yield "语句使某个" $s_i "开始执行, 或使一个挂起的"
      :yield "恢复时. 它既充当" :yield "的前条件, 也充当其后条件. 由于执行可以从任何一个" $s_i "开始, 它们都以" $P
      "为前条件. 当最后一个运行的命令终止时, 执行终止. 由于这个命令可以是任何一个" $s_i ", 所有的" $s_i "都必须保证后条件" $Q ".")
   (P "下面是上述生产者-消费者例子的验证概要. 考虑被交换的值" $x "的一个性质" (app $R $x) ", 例如" (&= (app $R $x) (: $0 $<= $x $< (Mn "10")))
      ". 我们假设" :produce "和" :consume "函数分别确保和要求这个性质:"
      (MB (split8 (HT $true (&:= $x (app (Tt "produce") $)) (app $R $x)) (HT (app $R $x) (app (Tt "consume") $x) $true))))
   (P "两个协程的不变式" $P "是: 如果邮箱不为空, 那么它的内容满足" $R ":"
      (MB (&≜ $P (&==> (&= (Tt "full") $true) (app $R (Tt "data"))))))
   (P "我们可以使用如下的中间断言, 分别独立地验证生产者和消费者:")
   (CTable
    (Row (CodeB "while true do  { " (I "P") " }
   while full do
      { " (I "P") " } yield { " (I "P") " };
   data := produce(); { " (I "R") "(data) }
   full := true { " (I "P") " }")
         (BigPar "&Verbar;")
         (CodeB "while true do  { " (I "P") " }
   while not full do
      { " (I "P") " } yield { " (I "P") " };
   { full=true ∧ " (I "P") " } ⇒ { " (I "R") "(data) }
   consume(data);
   full := false  { " (I "P") " }")))
   (P "在生产者的验证中, 在把" :data "设为" :produce "返回的值并把" :full "设为" :true
      "之后, 不变式" $P "被重新建立, 因此我们可以再次迭代.")
   (P "在消费者的验证中, 当" (Code "while not full do") "循环终止时, 我们知道" :full "为" :true "并且不变式" $P
      "成立. 由此得出" (app $R (Tt "data")) "成立. 因此, 我们可以安全地把" :data "传给" :consume ". 在把" :full
      "设为" :false "之后, 不变式" $P "空洞地成立, 因此我们可以再次迭代.")
   (H3. "深入阅读" #:id "sec120")
   (P "Winskel (1993) 的第9章和第10章使用Hoare的公理化风格, 详细地介绍了Hoare逻辑. Nielson和Nielson (2007) 的第6章和第7章给出了Hoare逻辑的另一种表述, 它建立在IMP的操作语义之上.")
   (P "正如" (Ref "ch:seplog") "中将要描述的, 分离逻辑 (Reynolds, 2002) 扩展了Hoare逻辑, 使其能够推理堆分配数据这样的资源. 并发分离逻辑 (O’Hearn, 2007) 进一步加入了对共享内存并发的支持. "
      "这两种逻辑都能证明比Hoare逻辑更强的性质. 例如, 在" (Ref "sec:hoare-coroutines") "的生产者/消费者例子中, 我们可以证明由" :produce
      "函数分配的每个资源都被" :consume "函数释放, 这表明通信协议不会丢失任何生产出来的数据.")
   (P "过程和函数属于Hoare (1969) 提到的" (Q "[程序逻辑中] 真正造成困难的领域")
      "之一. 无参数, 非递归的过程很容易处理, 但递归以及各种参数传递语义 (以值, 以引用或以名字) 则具有挑战性. Apt (1981) 综述了这些问题以及人们为过程和函数提出的Hoare逻辑规则. "
      "Parkinson等人 (2006) 使用分离逻辑重新解释了这些问题, 并重新推导了Hoare逻辑规则.")
   (H2. "控制算子的分离逻辑" #:id "ch:seplog")
   (H3. "分离逻辑回顾" #:id "sec122")
   (P "分离逻辑由Reynolds (2002) 引入, 作为Hoare逻辑的一种扩展, 它更好地支持使用指针和动态内存分配的程序. 这类程序可能会遇到一些仅凭普通的Hoare逻辑难以排除的问题. "
      "例如, 别名 (指向同一个块的不同指针变量) 会导致通过一个指针变量进行的写入影响通过另一个指针变量进行的读取. 人们可能会忘记释放一个不再需要的动态分配的块, 造成内存泄漏. "
      "人们可能会在一个块被释放之后访问它, 造成未定义行为. 除了内存块之外, 许多其他类型的" (Em "资源")
      "也会出现类似的问题, 例如系统资源 (文件描述符等), 安全能力, 甚至某些类型的延续, 正如我们将在本章后面看到的.")
   (P "在Hoare逻辑中, 断言具有一个真值, 描述程序的可变变量的当前状态. 在分离逻辑中, 断言既有一个真值, 又有一个" (Em "足迹")
      ", 即一个资源的集合; 断言既描述这些资源的当前状态, 也描述这些资源由该断言唯一拥有这一事实. 这使得我们可以定义感知资源的逻辑联结词, 例如"
      (Em "分离合取") (&sep $A $B) ", 当断言" $A "和" $B "都成立并且它们的足迹不相交时, 它成立. 因此, 如果" $A "拥有的一个资源被修改, "
      $B "仍然有效, 因为" $B "拥有的资源保持未被修改.")
   (P "在资源是动态分配的内存块的情形下, 分离逻辑的断言是关于内存堆的谓词. 下面是常用的断言, 以及它们作为关于堆" $h
      "的谓词的形式定义. 我们用" (Ap $D $h) "表示" $h "的定义域, 即" $h "中有效位置的集合.")
   (CTable
    (Row (Pt $ell $us) (Span "位置" $ell "有效") (&= (Ap $D $h) (cur0 $ell)))
    (Row (Pt $ell $v) (Span "位置" $ell "包含" $v) (&conj (&= (Ap $D $h) (cur0 $ell)) (&= (app $h $ell) $v)))
    (Row $emp "堆为空" (&= (Ap $D $h) $empty))
    (Row (Pure $P) (Span "逻辑命题" $P "成立且堆为空") (&conj (&= (Ap $D $h) $empty) $P))
    (Row (&sep $A $B) "分离合取"
         (Ex (&cm $h_1 $h_2) (&conj (&= (&cap (Ap $D $h_1) (Ap $D $h_2)) $empty) (&= $h (&cup $h_1 $h_2)) (app $A $h_1) (app $B $h_2))))
    (Row (&wand $A $B) (Span "分离推出, 也称为" (Q "魔杖"))
         (Fa $h^ (&=> (&conj (&= (&cap (Ap $D $h) (Ap $D $h^)) $empty) (app $A $h^)) (app $B (&cup $h $h^))))))
   (P "例如, 考虑断言"
      (MB (Ex (split2 $n_1 $n_2) (&sep (Pt $ell_1 $n_1) (Pt $ell_2 $n_2) (Pure (&= (&+ $n_1 $n_2) (Mn "10"))))))
      "它说明" $ell_1 "和" $ell_2 "是有效位置, 包含某些整数" $n_1 ", " $n_2 ", 它们的和为10. 由于它使用了分离合取, 它还保证了"
      (&!= $ell_1 $ell_2) ", 即指针" $ell_1 "和" $ell_2 "之间没有别名. 因此, 如果我们将" $ell_1 "的内容加一, 就可以有把握地得出结论"
      (MB (Ex (split2 $n_1 $n_2) (&sep (Pt $ell_1 $n_1) (Pt $ell_2 $n_2) (Pure (&= (&+ $n_1 $n_2) (Mn "11"))))))
      "如果没有" (&!= $ell_1 $ell_2) "的保证, 这个结论就是无效的: 如果两个指针互为别名, 将" $ell_1 "的内容加一也会将" $ell_2
      "的内容加一, 得到的和是12.")
   (H3. "函数式-命令式语言的分离逻辑" #:id "sec123")
   (P (B "FUNREF语言. ")
      "图" (Href "#fig:seplog-funref" "15.1") "展示了FUNREF的抽象语法, 这是本章所使用的玩具语言. FUNREF是一种函数式语言, "
      "它也通过可以原地修改的引用来支持命令式编程, 类似于OCaml以及ML家族的其他语言. 引用通过四种操作来呈现:"
      (Ul (Li $alloc "创建一个新的, 未初始化的引用;")
          (Li (&:= $x $v) " (读作" (Q "将" $v "赋给" $x) ") 将值" $v "存入引用" $x ";")
          (Li (Deref $x) " (读作" (Q "解引用" $x) ") 读取并返回引用" $x "中包含的值;")
          (Li (Ap $free* $x) "释放引用" $x ".")))
   (P "注意, 分配是不初始化的, 并且释放是显式的, 就像在类C语言中那样, 而不同于类ML或类Java的语言.")
   (Div #:attr* '((id "fig:seplog-funref"))
        (CTable
         (Row "值:" $v $::= $c "常量")
         (Row "" "" $\| $ell "内存位置")
         (Row "" "" $\| $x "变量")
         (Row "" "" $\| (Lam $x $e) "函数抽象")
         (Row "" "" $\| (split2 $v_1 $op $v_2) "算术运算")
         (Row "计算:" $e $::= $v "平凡计算")
         (Row "" "" $\| (Let $x $e_1 $e_2) "计算的顺序化")
         (Row "" "" $\| (Ap $v_1 $v_2) "函数应用")
         (Row "" "" $\| (If $v $e_1 $e_2) "条件语句")
         (Row "" "" $\| $alloc "分配一个引用")
         (Row "" "" $\| (Deref $v) "解引用")
         (Row "" "" $\| (&:= $v_1 $v_2) "赋值")
         (Row "" "" $\| (Ap $free* $v) "释放"))
        (P "派生形式:"
           (MB (Tab "right left left" #:attr* '((columnspacing "0.8em 2em"))
                    (list (Lam $us $e) (: $= (Lam $x $e)) (Txt "其中" $x "不在" $e "中自由出现"))
                    (list (&\; $e_1 $e_2) (: $= (Let $x $e_1 $e_2)) (Txt "其中" $x "不在" $e_2 "中自由出现"))
                    (list (Ap $ref* $v) (: $= (Let $x $alloc (&\; (&:= $x $v) $x)))))))
        (Center "图15.1: FUNREF语言的表达式与可变引用."))
   (P "受计算lambda演算 (" (Ref "sec:monads-comput-lc") ") 的启发, FUNREF在句法上区分" (Em "值") ", 即纯的, 无效应的表达式, 和"
      (Em "计算") ", 即可以创建, 更新或释放引用的有效应的表达式. 绑定" (Let $x $e_1 $e_2) "将两个计算" $e_1 "和" $e_2
      "的执行顺序化. 如果" $e_2 "不使用" $e_1 "的值, 我们也写作" (&\; $e_1 $e_2) ".")
   (P "下面是一些FUNREF函数的例子:"
      (MB (Tab "right left"
               (list $incr (: $= (Lam $r (Let $x (Deref $r) (&:= $r (&+ $x $1))))))
               (list $swap (: $= (Lam $r_1 (Lam $r_2 (Let $x_1 (Deref $r_1) (Let $x_2 (Deref $r_2) (&\; (&:= $r_1 $x_2) (&:= $r_2 $x_1))))))))
               (list $tally (: $= (Lam $r_1 (Lam $r_2 (Let $x_2 (Deref $r_2) (&\; (&:= $r_2 $0) (Let $x_1 (Deref $r_1) (&:= $r_1 (&+ $x_1 $x_2)))))))))))
      :tally "函数是一个对其参数的别名敏感的函数的例子: 如果" (&!= $r_1 $r_2) ", 它将" $r_2 "的内容加到" $r_1
      "的内容上, 并将" $r_2 "设为0; 但如果" (&= $r_1 $r_2) ", 这个单元的内容保持不变. "
      "{译注: 原文说此时" $r_1 "和" $r_2 "都被设为0. 但按上面的定义, 设单元原来的内容为" $n ", 则" (&= $x_2 $n) ", 单元被置为0, 接着"
      (&= $x_1 $0) ", 最后单元被置为" (&= (&+ $0 $n) $n) ", 内容并没有改变. 若要得到0, 定义应先读出两个单元, 再写" $r_1 ", 最后写" $r_2 ".}")
   (P (B "一个分离逻辑. ")
      "图" (Href "#fig:seplog-logic" "15.2") "展示了FUNREF的一个分离逻辑的规则. 和在Hoare逻辑中一样, 这些规则定义了三元组" (HT $P $e $Q)
      ", 其中" $e "是一个计算, " $P "是它的前条件, " $Q "是它的后条件. 前条件" $P "是一个断言, 描述" $e "开始执行之前的状态. 后条件" $Q
      "是一个函数, 它把" $e "的值映射为一个断言, 该断言描述" $e "返回其值时的状态. " $P "与" $Q
      "之间的这种不对称使得我们除了规定一个计算的效应之外, 还可以规定它的值. 例如, 我们可以写"
      (MB (HT (Pure (&> $x $0)) (&- $x $1) (Lam $v (Pure (&conj (&= $v (&- $x $1)) (&>= $v $0)))))))
   (Div #:attr* '((id "fig:seplog-logic"))
        (MB (split8 rs:pure rs:let))
        (MB (split8 rs:fun rs:frame))
        (MB rs:cond)
        (MB (split8 rs:alloc rs:deref))
        (MB (split8 rs:assign rs:free))
        (MB rs:conseq)
        (Center "图15.2: FUNREF语言的分离逻辑规则."))
   (P "规则 (pure) 和 (let) 描述平凡计算与计算的顺序化:"
      (MB (split8 rs:pure rs:let)))
   (P "这两条规则类似于Hoare逻辑 (图" (Href "#fig:hoare-weak" "14.1") ") 的 (skip) 和 (assign) 规则."
      "{译注: (let) 在形状上更接近Hoare逻辑的 (seq) 规则, 下文也正是由它推导出 (seq); 不过它对" $e_2 "做的代换" (Subst $e_2 $x $v)
      "与 (assign) 中的" (Subst $Q $x $e) "相似, 原文大概是在这个意义上类比的.} "
      "特别地, 由规则 (let) 我们可以推导出一条关于顺序" (&\; $e_1 $e_2) "的规则."
      (MB rs:seq))
   (P "规则 (cond) 和 (consequence) 也与Hoare逻辑中的规则相似. 相反, 规则 (frame) 是分离逻辑所特有的:"
      (MB rs:frame))
   (P "这条规则利用了分离逻辑的一个关键性质: 如果" (HT $P $e $Q) "成立, 那么断言" $P "和" (Ap $Q $v) " (其中" $v "是" $e
      "的值) 描述了对表达式" $e "而言重要的所有位置; 任何不在" $P "或" (Ap $Q $v) "的足迹中的位置都对" $e
      "的求值没有影响, 并且在这次求值期间不会被修改. 因此, 如果前条件" (&sep $P $R) "成立, 初始堆中由" $R "描述的部分在" $e
      "的执行期间保持不变, " $R "在这次执行结束时仍然成立, 并且后条件" (&sep (Ap $Q $v) $R) "为真.")
   (P "四种对引用的操作被赋予所谓的" (Q "小") "规则"
      (MB (Tab "right left"
               (TR $emp $alloc (Lam $ell (Pt $ell $us)))
               (TR (Pt $ell $v) (Deref $ell) (Lam $r (&sep (Pure (&= $r $v)) (Pt $ell $v))))
               (TR (Pt $ell $us) (&:= $ell $v) (Lam $us (Pt $ell $v)))
               (TR (Pt $ell $us) (Ap $free* $ell) (Lam $us $emp))))
      "这里小的不是规则, 而是前条件和后条件的足迹. 例如, 赋值" (&:= $ell $v) "的规则是用只包含单个位置" $ell
      "的堆来陈述的, 赋值之后这个位置保证包含" $v ". 为了处理更大的堆, 我们只需将" (Q "小") "规则与框架规则结合起来, 得到如下的"
      (Q "大") "规则:"
      (MB (Tab "right left"
               (TR $P $alloc (Lam $ell (&sep (Pt $ell $us) $P)))
               (TR (&sep (Pt $ell $v) $P) (Deref $ell) (Lam $r (&sep (Pure (&= $r $v)) (Pt $ell $v) $P)))
               (TR (&sep (Pt $ell $us) $P) (&:= $ell $v) (Lam $us (&sep (Pt $ell $v) $P)))
               (TR (&sep (Pt $ell $us) $P) (Ap $free* $ell) (Lam $us $P)))))
   (P "利用这些规则以及图" (Href "#fig:seplog-logic" "15.2") "中的规则, 我们可以为上面展示的" (Code "incr") ", " (Code "swap")
      "和" :tally "函数证明如下的规范:"
      (MB (Tab "right left"
               (TR (Pt $ell $n) (Ap $incr $ell) (Lam $us (Pt $ell (&+ $n $1))))
               (TR (&sep (Pt $ell_1 $n_1) (Pt $ell_2 $n_2)) (Ap $swap $ell_1 $ell_2) (Lam $us (&sep (Pt $ell_1 $n_2) (Pt $ell_2 $n_1))))
               (TR (&sep (Pt $ell_1 $n_1) (Pt $ell_2 $n_2)) (Ap $tally $ell_1 $ell_2) (Lam $us (&sep (Pt $ell_1 (&+ $n_1 $n_2)) (Pt $ell_2 $0)))))))
   (H3. "callcc的分离逻辑" #:id "sec:seplog-callcc")
   (P "许多控制算子, 例如" :callcc "和不受限制的效应处理器, 使得一个原本只会运行一次的程序片段可以被执行多次, 或者根本不被执行. "
      "这极大地复杂化了这些控制算子的程序逻辑的设计. 下面是一个取自Timany和Birkedal (2019) 的例子:"
      (MB (Tab "left"
               (list (split2 $let (&= $x (Ap $ref* $0)) $in*))
               (list (split2 $let (&= $f $e) $in*))
               (list (&\; (Ap $incr $x) (Call $f) (Deref $x))))))
   (P "这里, " $e "是一个不提及" $x "并且返回一个从" :unit "到" :unit "的函数的表达式. 我们预期上面的例子总是返回1, 因为"
      $x "从0开始, 不受" $e "影响, 然后被加一一次, 不受调用" (Call $f) "影响, 最后被返回. 现在, 把" $e "替换为如下的表达式:"
      (MB (&= $e (Ap $callcc (@Lam $k (Lam $us (Ap $throw* $k (@Lam $us $unit*))))))))
   (P "由" :callcc "绑定的延续" $k "是" (Lam $f (&\; (Ap $incr $x) (Call $f) $..h)) ". 它从" (Ap $incr $x)
      "之前开始, 一直延伸到程序结束. 在" $e "完成之后, " $f "被绑定到" (Lam $us (Ap $throw* $k (@Lam $us $unit*)))
      ", 然后" (Ap $incr $x) "被执行一次, 然后" $f "被应用. 延续" $k "重新开始, 将" $f "绑定到" (Lam $us $unit*)
      "并第二次执行" (Ap $incr $x) ". 最后的" (Deref $x) "返回2.")
   (P "标准的分离逻辑无法解释" :callcc "的这种奇怪行为. 为了看清原因, 假设我们可以给" $f "一个前条件" $P "和一个后条件" $Q
      ", 使得" (HT $P (Call $f) (Lam $us $Q)) "成立. 由于" $x "在产生" $f "的表达式" $e "中不自由出现"
      "{译注: 原文此处写作" (Q "produced " $v) ", 应为笔误.}"
      ", 我们可以进一步假设绑定到" $x "的位置" $ell "不在" $P "和" $Q "的足迹中. 那么, 规则 (seq) 和 (frame) 使我们能够证明"
      (MB (Rule (Tab "center"
                     (list (HT (&sep $P (Pt $ell $0)) (Ap $incr $x) (Lam $us (&sep $P (Pt $ell $1)))))
                     (list (HT (&sep $P (Pt $ell $1)) (Call $f) (Lam $us (&sep $Q (Pt $ell $1)))))
                     (list (HT (&sep $Q (Pt $ell $1)) (Deref $x) (Lam $r (&sep $Q (Pt $ell $1) (Pure (&= $r $1)))))))
                (HT (&sep $P (Pt $ell $0)) (&\; (Ap $incr $x) (Call $f) (Deref $x)) (Lam $r (&sep $Q (Pt $ell $1) (Pure (&= $r $1))))))))
   (P "然而, 如果" $f "是上面用" :callcc "定义的函数, 后条件" (Pure (&= $r $1)) "并不成立. 正如这个例子所示, 将"
      :callcc "与分离逻辑的不受限制的规则结合起来是不可靠的.")
   (P "Timany和Birkedal (2019) 提出的变通办法是, 将 (let) 规则限制于不包含" :callcc "或" :throw
      "的表达式, 并使用整个程序的, 操作式风格的规则来推理" :callcc "和" :throw ". 更确切地说, 他们首先定义规则"
      (HH $P $p $Q) ", 这些规则适用于整个程序" $p ", 而不是" $p "的任意子表达式" $e ". 每条规则适用于把" $p "分解为"
      (Plug $C $e_1) "的一种分解, 其中" $C "是一个求值上下文, " $e_1 "是一个可归约的子表达式. 例如, 下面是" :let
      ", 条件语句, " :callcc "和" :throw "的规则:"
      (MB (split8 (Rule (&=> $P (Ap $Q $v)) (HH $P $v $Q))
                  (Rule (HH $P (Plug $C (Subst $e $x $v)) $Q) (HH $P (Plug $C (Let $x $v $e)) $Q))))
      (MB (split8 (Rule (HH $P (Plug $C $e_1) $Q) (HH $P (Plug $C (If $true $e_1 $e_2)) $Q))
                  (Rule (HH $P (Plug $C $e_2) $Q) (HH $P (Plug $C (If $false $e_1 $e_2)) $Q))))
      (MB (split8 (Rule (HH $P (Plug $C (Ap $v (@Ap $cont* $C))) $Q) (HH $P (Plug $C (Ap $callcc $v)) $Q))
                  (Rule (HH $P (Plug $C^ $v) $Q) (HH $P (Plug $C (Ap $throw* (@Ap $cont* $C^) $v)) $Q)))))
   (P "注意这些演绎规则与" (Ref "sec:control-semantics-callcc") "中" :callcc "的归约规则之间的相似性. 对于每条归约规则"
      (&-> $p $p^) ", 都有一条对应的演绎规则, 它说明" (Q "要证明" (HH $P $p $Q) ", 只需证明" (HH $P $p^ $Q))
      ". 这使我们能够通过对程序进行一种符号执行来推理程序的执行. 例如, 我们可以证明下面这个玩具程序求值为" (&+ $n $2) ":"
      (let ((post (Lam $x (Pure (&= $x (&+ $n $2))))))
        (MB (LRule "*"
                   (LRule "**"
                          (HH $emp (&+ $n $2) post)
                          (HH $emp (&+ (@+ (Ap $throw* (@Ap $cont* (@+ $hole $2)) $n) $4) $2) post))
                   (HH $emp (&+ (app $callcc (Lam $k (&+ (Ap $throw* $k $n) $4))) $2) post)))))
   (P "这里, (*) 使用了上下文为" (&= $C (&+ $hole $2)) "的" :callcc "规则, (**) 使用了上下文为"
      (&= $C (&+ (@+ $hole $4) $2)) "的" :throw "规则. "
      "{译注: 这是整个程序的推导, 所用的是上面的" (HH $P $p $Q) "规则, 原文却用单花括号排版, 这里已改为双花括号. 另外, (*) 的结论其实是"
      (HH $emp (&+ (Ap (@Lam $k (&+ (Ap $throw* $k $n) $4)) (@Ap $cont* (@+ $hole $2))) $2) (Lam $x (Pure (&= $x (&+ $n $2)))))
      ", 推导中省略了从它到 (**) 的结论的那一步β归约.}")
   (P "为了便于验证并恢复分离逻辑的一部分模块化推理能力, Timany和Birkedal (2019) 将局部三元组" (HT $P $e $Q)
      "定义为可以在任何上下文" $C "中使用的三元组. 更确切地说, 局部三元组是满足如下上下文规则的三元组"
      (MB (LRule "context" (HT $P $e $Q) (Fa $v (HH (Ap $Q $v) (Plug $C $v) $R)) (HH $P (Plug $C $e) $R))))
   (P "可以证明, 所有能由分离逻辑的通常规则 (图" (Href "#fig:seplog-logic" "15.2") "中展示的规则) 推导出的三元组都是局部三元组. "
      "这使我们能够使用标准的分离逻辑以及 (let) 和 (frame) 规则的全部能力, 正常地推理不使用" :callcc "或" :throw
      "的程序部分. 只有涉及" :callcc "和" :throw "的程序部分才需要整个程序的, 操作式的推理.")
   (H3. "线性无界延续的分离逻辑" #:id "sec:seplog-call1cc")
   (P "正如" (Ref "sec:seplog-callcc") "开头所示, " :callcc "以及其他控制算子使推理复杂化的一个原因是, 被捕获的延续可以执行多次. "
      "在Timany和Birkedal (2019) 的例子中,"
      (MB (split1 (split2 $let (&= $x (Ap $ref* $0)) $in* $let (&= $f $e) $in*) (&\; (Ap $incr $x) (Call $f) (Deref $x))))
      "表达式" $e "的延续运行了两次: 一次是在" $e "正常返回时, 另一次是在" $f "被应用, 从而由" $e "捕获的延续被调用时.")
   (P "正如本章其余部分所示, 被" (Em "线性地") " (恰好一次) 或" (Em "仿射地")
      " (至多一次) 使用的延续不会表现出这些问题, 并且可以在标准的分离逻辑中加以描述. 这些" (Em "单发延续")
      " (文献中这样称呼它们) 足以满足控制算子的许多应用, 例如异常的实现 (" (Ref "sec:control-callcc-examples") "), 协作式多线程 ("
      (Ref "sec:control-callcc-examples") "和" (Ref "sec:handlers-threads") "), 以及迭代器上的控制反转 ("
      (Ref "sec:control-delimited-examples") "和" (Ref "sec:handlers-control-inversion")
      "). 控制算子中延续被多次调用的用法只有那些实现回溯的用法 (" (Ref "sec:control-callcc-examples") "和"
      (Ref "sec:control-delimited-examples") "中的" :choose "与" (Code "assert") "例子) 或使用非确定性的用法 ("
      (Ref "sec:alg-free-monads") "中的" :flip "效应).")
   (P (B "call1cc算子")
      "是" :callcc "的一个" (Q "单发") "变体, 由Bruggeman等人 (1996) 引入. 它的用法看起来和" :callcc "的一样:"
      (MB (Ap $call1cc (@Lam $k $e)))
      "捕获当前延续, 并在" $e "的求值期间将其绑定到" $k ". 然而, " $k "必须恰好被使用一次. 从" $e "正常返回算作对" $k
      "的一次使用. 因此, " $e "有三种可能的行为:"
      (Ol (Li "它不重启" $k ", 而是带着一个值正常返回, 这算作对" $k "的一次使用;")
          (Li "它用" (Ap $throw* $k $v) "在某个值" $v "上重启" $k ", 这使得" :call1cc "以值" $v "返回;")
          (Li "它把" $k "保存在内存中, 允许" $k "以后被使用, 并重启另一个先前被捕获且尚未被调用的延续" $k^ ".")))
   (P "下面是行为1和2的一个例子, 其中延续被用作一个局部异常:"
      (MB (Lam $n (Ap $call1cc (@Lam $k (&- (@If (&< $n $0) $n (Ap $throw* $k $n)))))))
      "{译注: 原文此处的表达式漏掉了一个右括号.} "
      "若" (&< $n $0) ", " :call1cc "的主体正常返回" $n "的相反数 (行为1). 若" (&>= $n $0) ", 延续" $k "被应用于" $n
      ", 使得" :call1cc "返回" $n " (行为2).")
   (P "下面是行为3的一个例子. 这个例子实现了两个协程, 它们通过调用" :yield "函数把控制转移给另一个协程来交错执行."
      (MB (Tab "left"
               (list (split2 $let (&= (Ap $coroutine $f $g) $call1cc)))
               (list (Ind 1 (pare (Tab "left"
                                       (list (: $lambda $k_0 $.))
                                       (list (Ind 1 (split2 $let (&= $ready $alloc) $in*)))
                                       (list (Ind 1 (split2 $let (&= $yield (: $lambda $unit* $.)))))
                                       (list (Ind 2 (split1 (Ap $call1cc (@ (split1 (: $lambda $k $.) (split2 $let (&= $k^ (Deref $ready)) $in*)
                                                                             (&\; (&:= $ready $k) (Ap $throw* $k^ $unit*)))))
                                                         $in*)))
                                       (list (Ind 1 (split2 $let (&= $terminate (: $lambda $x $.)))))
                                       (list (Ind 2 (split1 (split2 $let (&= $k^ (Deref $ready)) $in*)
                                                         (&\; (Ap $discard $k^) (Ap $free* $ready) (Ap $throw* $k_0 $x)) $in*)))
                                       (list (Ind 1 (: (Ap $call1cc (@ (split1 (: $lambda $k $.)
                                                                               (&\; (&:= $ready $k) (split2 $let (&= $x (Ap $f $yield)) $in* (Ap $terminate $x))))))
                                                       $\;)))
                                       (list (Ind 1 (split2 $let (&= $x (Ap $g $yield)) $in* (Ap $terminate $x)))))))))))
   (P "两个协程是函数参数" $f "和" $g ", 它们以" :yield "函数为参数. 它们的类型是" (&-> (@-> $unitk $unitk) $unitk)
      ". 首先, 我们捕获一个退出延续" $k_0 ", 然后分配一个只有一个元素的就绪队列. 这个队列只是一个引用, 包含另一个协程 (当前没有在执行的那个) 中的一个延续. "
      :yield "函数捕获它的延续" $k ", 将其与" :ready "中包含的延续" $k^ "交换, 然后重启" $k^ ". "
      :terminate "函数在" $f "或" $g "终止时被调用. 它在调用退出延续" $k_0 "之前显式地丢弃" :ready
      "延续. 这与我们每个延续恰好使用一次的方针是一致的. 最后, " :ready "被初始化为一个将开始执行" (Ap $g $yield)
      "的延续, 然后" (Ap $f $yield) "被运行. 当" $f "或" $g "返回时, " :terminate "被调用, 整个" :coroutine "函数返回.")
   (P (B "延续的规范. ")
      "初步近似地说, 延续是一个永不返回的函数. 因此, 它有一个前条件, 即一个从值到断言的函数, 描述延续所需的资源并约束函数参数的值, 但它没有后条件. 我们写"
      (IsCont $k $P) "来表示" $k "是一个前条件为" $P "的延续. 注意, " $P "也是捕获了" $k "的那个" :call1cc
      "的后条件, 因为以值" $v "调用" $k "会使这个" :call1cc "返回" $v ".")
   (P "线性延续与函数之间的主要区别在于, 函数可以被调用多次或根本不被调用, 而线性延续必须恰好被使用一次. 因此, " (IsCont $k $P)
      "不是一个纯断言: 它有非空的足迹, 不能被复制或忽略."
      (MB (split1 $emp (Tab "center" (list $nlArr) (list $nrArr)) (IsCont $k $P)
                  (Tab "center" (list $nlArr) (list $nrArr)) (&sep (IsCont $k $P) (IsCont $k $P)))))
   (P "一个直观的理由是, 每个延续可以运行在它自己的栈上, 就像OCaml对效应处理器的实现那样 (见" (Ref "sec:effects-delimited-continuations")
      "). 因此, " (IsCont $k $P) "断言了对包含这个栈的内存区域的所有权.")
   (P "延续的规范有一个有趣的" (Q "框架") "性质. 考虑一个需要资源" (&sep (Ap $P $v) $R) "的延续" $k ". 只要缺少的资源" $R
      "是可用的并且可以被留出, 它就可以被看作需要更少的资源" (Ap $P $v) ":"
      (MB (&==> (&sep (IsCont $k (@Lam $v (&sep (Ap $P $v) $R))) $R) (IsCont $k $P)))
      "等价地, 这个性质可以写成" $iscont "的一个单调性性质:"
      (MB (&==> (@Fa $v (&wand (Ap $P $v) (Ap $P^ $v))) (&wand (IsCont $k $P^) (IsCont $k $P)))))
   (P (B "线性延续的规则. ")
      "利用" $iscont "断言, 我们可以为" :call1cc ", " :throw "和" (Code "discard") "算子给出如下的分离逻辑规则."
      (MB (split8 (HT (&sep (IsCont $k $P) (Ap $P $v)) (Ap $throw* $k $v) (Lam $us $false))
                  (HT (IsCont $k $P) (Ap $discard $k) (Lam $us $emp))))
      (MB (Rule (HT (&sep $P (IsCont $k $Q)) $e (Lam $v (&sep (Ap $Q $v) (IsCont $k $Q))))
                (HT $P (Ap $call1cc (@Lam $k $e)) $Q))))
   (P "为了让" (Ap $throw* $k $v) "安全地执行, " $k "必须是一个前条件为" $P "的有效延续, 并且" (Ap $P $v)
      "必须被满足. 因此, 前条件是" (&sep (IsCont $k $P) (Ap $P $v)) ". 由于" (Ap $throw* $k $v) "永远不会正常返回, 后条件是"
      (Lam $us $false) ", 根据推论规则, 它可以被替换为任何后条件" $Q ".")
   (P "对于" (Ap $call1cc (@Lam $k $e)) ", 主体" $e "可以假设" (&sep $P (IsCont $k $Q)) "作为前条件, 其中" $P "是" :call1cc
      "表达式的前条件, " $Q "是它的后条件. 事实上, 对" $k "的任何应用都会跳转到" :call1cc "表达式的返回点, 所以它必须保证后条件"
      $Q ". 如果" $e "以值" $v "正常终止, 它不仅必须保证后条件" (Ap $Q $v) ", 还必须保证" (IsCont $k $Q) "断言, 以此证明它根本没有使用" $k ".")
   (P (B "一个验证的例子. ")
      "我们现在概述上面的双协程例子的验证. 受" (Ref "sec:hoare-coroutines") "中协程与协作式线程的Hoare逻辑规则的启发, 我们假设一个不变式"
      $P "在每次" (Q "上下文切换") "时成立, 即当" $f "或" $g "执行一个" :yield "操作时. 事实证明, " $P "也必须是" $f "和" $g
      "的前条件, 而它们还必须共享一个后条件" $Q ". 因此, 我们假设" $f "和" $g "满足如下的契约:"
      (MB (Tab "right left"
               (list (Fa $R (HT (&sep $P $R) (Call $yield) (Lam $us (&sep $P $R))))
                     (: $vdash (HT (&sep $P $R) (Ap $f $yield) (Lam $v (&sep (Ap $Q $v) $R)))))
               (list (Fa $R (HT (&sep $P $R) (Call $yield) (Lam $us (&sep $P $R))))
                     (: $vdash (HT (&sep $P $R) (Ap $g $yield) (Lam $v (&sep (Ap $Q $v) $R))))))))
   (P "被全称量化的命题" $R "是" :yield "的实现的内部不变式. 我们现在用它来描述" :coroutine "函数内部的"
      :ready "引用和退出延续" $k_0 ". 为此, 我们取"
      (MB (&= $R (Ex $k (&sep (Pt $ready $k) (IsCont $k (@Lam $us (&sep $P $R))) (IsCont $k_0 $Q))))))
   (let ((pr (@Lam $us (&sep $P $R))))
     (P "注意" $R "是递归的: 在" :ready "中存储的延续" $k "可以被调用之前, 不仅用户不变式" $P "必须成立, 而且内部不变式" $R
        "必须已经通过在" :ready "中存储一个合适的延续" $k^ "而得到恢复. 这正是" :yield "所做的, 如以下验证概要所示:"
        (MB (Tab "left"
                 (list (split2 $let (&= $yield (: $lambda $unit* $.))))
                 (list (cur0 (&sep $P $R)))
                 (list (Ind 1 $call1cc))
                 (list (Ind 1 (pare (Tab "left"
                                         (list (: $lambda $k $.))
                                         (list (cur0 (&sep $P $R (IsCont $k pr))))
                                         (list (Ind 1 (split2 $let (&= $k^ (Deref $ready)) $in*)))
                                         (list (curb (Tab "left"
                                                          (list (&sep $P (Pt $ready $k^) (IsCont $k^ pr)))
                                                          (list (Ind 1 $sep (&sep (IsCont $k pr) (IsCont $k_0 $Q)))))))
                                         (list (Ind 1 (&:= $ready $k) $\;))
                                         (list (curb (Tab "left"
                                                          (list (&sep $P (Pt $ready $k) (IsCont $k^ pr)))
                                                          (list (Ind 1 $sep (&sep (IsCont $k pr) (IsCont $k_0 $Q)))))))
                                         (list (split1 $rArr (cur0 (&sep $P $R (IsCont $k^ pr)))))
                                         (list (Ind 1 (Ap $throw* $k^ $unit*)))))))
                 (list (cur0 (&sep $P $R)))))))
   (P "因此我们有"
      (MB (HT (&sep $P $R) (Call $yield) (Lam $us (&sep $P $R))))
      "根据" $f "的规范, 这推出"
      (MB (HT (&sep $P $R) (Ap $f $yield) (Lam $v (&sep (Ap $Q $v) $R))))
      "对" $g "也同理. 我们还可以证明"
      (MB (HT (&sep (Ap $Q $v) $R) (Ap $terminate $v) (Lam $us $false)))
      "由" :yield "和" :terminate "的这些规范, 可以得出"
      (let ((pr (@Lam $us (&sep $P $R))))
        (MB (Tab "left"
                 (list (cur0 (&sep $P (IsCont $k_0 $Q) (Pt $ready $us))))
                 (list $call1cc)
                 (list (: (pare (Tab "left"
                                     (list (: $lambda $k $.))
                                     (list (cur0 (&sep $P (IsCont $k_0 $Q) (Pt $ready $us) (IsCont $k pr))))
                                     (list (Ind 1 (&:= $ready $k) $\;))
                                     (list (cur0 (&sep $P $R)))
                                     (list (Ind 1 (split2 $let (&= $x (Ap $f $yield)) $in*)))
                                     (list (cur0 (&sep (Ap $Q $x) $R)))
                                     (list (Ind 1 (Ap $terminate $x)))))
                          $\;))
                 (list (cur0 (&sep $P $R)))
                 (list (split2 $let (&= $x (Ap $g $yield)) $in*))
                 (list (cur0 (&sep (Ap $Q $x) $R)))
                 (list (Ap $terminate $x))))))
   (P "这就完成了" :coroutine "函数的验证. {译注: 原文的验证概要中写作" (Ap $f $yield $unit*) "和" (Ap $g $yield $unit*)
      ", 与上面的代码以及" $f "的类型" (&-> (@-> $unitk $unitk) $unitk) "不符, 这里已删去多余的" (Code "()") ".}")
   (H3. "带线性延续的效应处理器的分离逻辑" #:id "sec:seplog-handlers")
   (P "效应处理器 (" (Ref "ch:using-effects") ") 在若干方面不同于" :callcc ". 特别地, 处理器接收定界延续, 而" :callcc
      "捕获无界延续. 然而, 当使用程序逻辑推理效应处理器时, 同样会出现代码片段被重复执行的问题. 考虑用于非确定性的" :Flip
      "效应 (" (Ref "sec:alg-free-monads") "):"
      (MB (Tab "left"
               (list $handle*)
               (list (Ind 1 (split2 $let (&= $b (Ap $perform* $Flip)) $in* (Ap $incr $x))))
               (list $with*)
               (list (Ind 1 (&-> (app $val* $x) $x)))
               (list (Ind 1 (&-> (appl $Flip $us $k) (&\; (Ap $continue* $k $false) (Ap $continue* $k $true))))))))
   (P "在这个例子中, " (Ap $perform* $Flip) "返回两次: 一次带着值" :false ", 一次带着值" :true ". 这导致"
      (Ap $incr $x) "被执行两次. 分离逻辑的标准 (let) 规则没有考虑到这一点.")
   (P "然而, 我们可以限制处理器捕获的延续是线性的, 即恰好被使用一次. 这正是OCaml所做的 (见" (Ref "sec:effects-delimited-continuations")
      "). 在这种情况下, 我们可以使用分离逻辑的不受限制的 (let) 和 (frame) 规则来推理效应处理器. 这正是de Vilhena和Pottier (2021) 的Hazel逻辑所做的.")
   (P (B "效应协议. ")
      "为了支持模块化验证, de Vilhena和Pottier (2021) 引入了" (Em "效应协议")
      "的概念, 它充当执行效应的代码片段与处理效应的代码片段之间的契约. 协议" Ψ "的语法如下:")
   (CTable
    (Row Ψ $::= $bottom "没有效应")
    (Row "" $\| (Proto (Vec $x) (@Ap $F $v) $P (Vec $y) $w $Q) (Span "效应" $F "的协议"))
    (Row "" $\| (&+ Ψ_1 Ψ_2) "两个协议的并"))
   (P "协议" $bottom "说明不能执行任何效应. 协议" (&+ Ψ_1 Ψ_2) "说明可以执行" Ψ_1 "或" Ψ_2 "允许的任何效应. 协议"
      (Proto (Vec $x) (@Ap $F $v) $P (Vec $y) $w $Q) "说明, 对于" (Vec $x) "的所有选择, 只要前条件" $P "成立, 程序就可以以参数值"
      $v "执行效应" $F "; 然后, 对于" (Vec $y) "的某个选择, " $F "的结果值" $w "将满足后条件" $Q ". 这里, " $P "和" $Q
      "是分离逻辑的断言, " (Vec $x) "和" (Vec $y) "是可以出现在" $v ", " $P "和" $Q "中的数学变量的集合.")
   (P "例如, 下面是一个行为类似异常的" :Abort "效应的协议: " (Ap $perform* $Abort) "永不返回, 并且" :Abort
      "的处理器丢弃被捕获的延续."
      (MB (Proto $ (@Ap $Abort $unit*) $true $y $y $false))
      "后条件" :false "表明这个效应永不返回.")
   (P "下面是一个模拟计数器递增的" :Next "效应的协议:"
      (MB (Proto $n (@Ap $Next $unit*) (Ap $Count $n) $ $n (Ap $Count (@+ $n $1))))
      "抽象断言" (Ap $Count $n) "记录计数器的当前值. 如果计数器被实现为单个内存位置" $ell ", 我们可以取"
      (MB (&≜ (Ap $Count $n) (Pt $ell $n)))
      "然而, 涉及多个内存位置的更复杂的实现也是可能的, 并且可以隐藏在适当的" $Count "谓词中. 根据该契约, " :Next
      "可以在任何对于某个" $n "的值满足" (Ap $Count $n) "的状态中执行, 并且" (Ap $perform* $Next) "在一个满足"
      (Ap $Count (@+ $n $1)) "的状态中返回值" $n ".")
   (P "我们可以用一个将计数器设为0的" (Code "Reset") "效应来扩展" :Next "协议:"
      (MB (Tab "right left"
               (list $ (Proto $n (@Ap $Next $unit*) (Ap $Count $n) $ $n (Ap $Count (@+ $n $1))))
               (list $+ (Proto $n (@Ap $Reset $unit*) (Ap $Count $n) $ $unit* (Ap $Count $0))))))
   (P (B "分离逻辑. ")
      "这个分离逻辑定义了四元组" (HP $P $e Ψ $Q) ", 其中" $e "是一个表达式, " $P "是它的前条件, " $Q "是它的正常后条件, 描述"
      $e "正常返回的情形, 而" Ψ "是一个效应协议, 描述允许" $e "执行的效应. 注意它与" (Ref "sec:hoare-jumps") "中" :goto
      "跳转的Hoare逻辑的相似性: Arbib-Alagic-de Bruin方法"
      "{译注: 原文此处写作de Bruijn, 应为de Bruin, 见" (Ref "sec:hoare-jumps") "的译注.}"
      "使用四元组" (HQ $P $s $Q $J) ", 其中" $Q "是正常后条件, " $J "是规定" $s "可以执行的跳转的" (Q "goto协议") ".")
   (P "图" (Href "#fig:seplog-logic" "15.2") "中的分离逻辑规则可以直接地扩展到四元组. 后条件" Ψ
      "要么被忽略, 要么被分配到各个子计算上, 如 (pure) 和 (let) 规则所示:"
      (MB (LRule "pure" (&=> $P (Ap $Q $v)) (HP $P $v Ψ $Q)))
      (MB (LRule "let" (HP $P $e_1 Ψ $R) (Fa $v (HP (Ap $R $v) (Subst $e_2 $x $v) Ψ $Q)) (HP $P (Let $x $e_1 $e_2) Ψ $Q))))
   (P "(consequence) 规则允许我们削弱两个后条件" Ψ "和" $Q ":"
      (MB (LRule "consequence" (&=> $P $P^) (HP $P^ $e Ψ^ $Q^) (Fa $v (&=> (Ap $Q^ $v) (Ap $Q $v))) (&sqsube Ψ^ Ψ)
                 (HP $P $e Ψ $Q))))
   (P "关系" (&sqsube Ψ^ Ψ) "的意思是" Ψ "比" Ψ^ "更宽容: 任何被" Ψ^ "允许的效应也被" Ψ
      "允许, 且其协议相同或更严格. (精确的定义见de Vilhena和Pottier (2021).)")
   (P (B "执行效应. ")
      :perform "构造的规则是:"
      (MB (LRule "perform" (&=> $P (Allows Ψ (@Ap $F $v) $Q)) (HP $P (Ap $perform* (@Ap $F $v)) Ψ $Q))))
   (P "这里, " (Allows Ψ (@Ap $F $v) $Q) "代表以参数" $v "执行效应" $F "并确保效应返回时" $Q
      "成立所必需的条件. 这个条件由如下方程定义:"
      (MB (Tab "right left"
               (list (Allows $bottom (@Ap $F $v) $Q) (: $= $false))
               (list (Allows (&+ Ψ_1 Ψ_2) (@Ap $F $v) $Q)
                     (: $= (Allows Ψ_1 (@Ap $F $v) $Q) $disj (Allows Ψ_2 (@Ap $F $v) $Q)))
               (list (split2 (Proto (Vec $x) (@Ap $F $v^) $A (Vec $y) $w $B) $allows (@Ap $F $v) (cur0 $Q))
                     (: $= (Ex (Vec $x)
                            (&sep (Pure (&= $v^ $v)) $A (@Fa (Vec $y) (&wand $B (app $Q $w))))))))))
   (P "上面最后一种情形读作: 如果我们选择" (Vec $x) "使得效应的实际参数" $v "与契约的形式参数" $v^ "相等, 那么" $F "的前条件" $A
      "必须成立, 并且对于满足" $F "的后条件" $B "的任何" (Vec $y) "的选择, 后条件" (app $Q $w) "成立.")
   (P "前两种情形是直接的: 契约" $bottom "不允许执行任何效应, 而契约" (&+ Ψ_1 Ψ_2) "允许" Ψ_1 "或" Ψ_2 "所允许的任何效应.")
   (P (B "延续的规范. ")
      "和" (Ref "sec:seplog-call1cc") "中一样, 我们引入特殊的断言" (IsCont $k $P Ψ $Q) "来规定被效应处理器捕获的延续" $k
      ". 这些延续是定界的, 因此它们既有一个前条件" $P ", 描述它们可以被应用于的值, 又有两个后条件: " $Q ", 描述它们可以返回的值, 以及"
      Ψ ", 描述它们可以执行的效应. 在这方面, 定界延续类似于函数. 然而, 函数可以被应用多次, 而我们的定界延续是线性的, 必须恰好被应用一次. 因此, "
      (IsCont $k $P Ψ $Q) "谓词是不可复制的. 此外, 它关于" $P "是单调的:"
      (MB (&==> (@Fa $v (&wand (Ap $P $v) (Ap $P^ $v))) (&wand (IsCont $k $P^ Ψ $Q) (IsCont $k $P Ψ $Q)))))
   (P "对定界延续的两种操作是重启延续的" :continue "和丢弃延续的" :discontinue ". 它们的规则很简单:"
      (MB (Tab "right left"
               (list (cur0 (&sep (IsCont $k $P Ψ $Q) (Ap $P $v))) (split1 (Ap $continue* $k $v) (PQ Ψ $Q)))
               (list (cur0 (IsCont $k $P Ψ $Q)) (split1 (Ap $discontinue $k) (PQ $bottom (Lam $us $emp)))))))
   (P (B "处理效应. ")
      "我们使用与" (Ref "sec:effects-semantics") "中相同的效应处理器表示: " (Handle $e $e_ret $e_eff) "使用" $e_eff "处理" $e
      "执行的效应, 并使用" $e_ret "处理" $e "的返回值. 我们假设浅处理语义. 这个构造的分离逻辑规则是:"
      (MB (Rule (HP $P $e Ψ $Q) (split2 $ishandler (PQ Ψ $Q) (tu0 $e_ret $e_eff) (PQ Ψ^ $Q^))
                (HP $P (Handle $e $e_ret $e_eff) Ψ^ $Q^))))
   (P "正如处理器描述了如何把" $e "的结果 (返回值和效应) 变换为一个不同的结果, " $ishandler "谓词描述了如何把" $e "的后条件"
      (PQ Ψ $Q) "变换为处理器的后条件" (PQ Ψ^ $Q^) ".")
   (P "如果" $e "正常终止, 它的值" $v "满足" $Q ", 并且" (Ap $e_ret $v) "被执行. 因此, 这个计算必须满足"
      (MB (HP (app $Q $v) (Ap $e_ret $v) Ψ^ $Q^)))
   (P "如果" $e "通过以参数" $v "和延续" $k "执行一个效应" $F "而终止, 那么" (Ap $e_eff (@Ap $F $v) $k)
      "被执行, 并且对于某个前条件" $R ", 它必须满足"
      (MB (HP $R (Ap $e_eff (@Ap $F $v) $k) Ψ^ $Q^)))
   (P $R "能对值" $v ", 延续" $k "以及" $e_eff "可以使用的资源保证些什么? 我们可以在" Ψ "中搜索与" $F
      "相关联的协议, 并为被执行的效应" (Ap $F $v) "导出一个前条件" $A "和一个后条件" $B ". 然后, 在处理器" (Ap $e_eff (@Ap $F $v) $k)
      "中, 我们可以假设" $A "成立, 并且" $k "是一个前条件为" $B ", 后条件为" (PQ Ψ $Q) "的延续. (这些后条件与被处理的表达式" $e
      "的后条件相同, 因为我们考虑的是浅处理器, 它在延续运行时不起作用.)"
      (MB (&= $R (&sep $A (IsCont $k $B Ψ $Q)))))
   (P "另一种更简洁的做法是, de Vilhena和Pottier (2021) 把" $v "和" $k "刻画为协议" Ψ "在" (Code "allows") "谓词的意义上允许"
      $F "使用的任何参数值和任何延续. 这导出了" (Ap $e_eff (@Ap $F $v) $k) "的如下前条件:"
      (MB (&= $R (Allows Ψ (@Ap $F $v) (Lam $x (IsCont $k (@Lam $y (Pure (&= $y $x))) Ψ $Q))))))
   (P "这可以读作: 对于协议" Ψ "所允许的对" (Ap $F $v) "的任何响应" $x ", 我们可以假设延续" $k "可以被应用于" $x
      ", 并且随后将满足后条件" (PQ Ψ $Q) ".")
   (P "综上所述, 我们有"
      (MB (Tab "left"
               (list (split1 (split2 $ishandler (PQ Ψ $Q) (tu0 $e_ret $e_eff) (PQ Ψ^ $Q^)) $≜))
               (list (Ind 2 (@Fa $v (HP (app $Q $v) (Ap $e_ret $v) Ψ^ $Q^))))
               (list (Ind 2 (split1 $conj
                                  (pare (Fa (&cm $v $k)
                                            (Tab "left"
                                                 (list (cur0 (Allows Ψ (@Ap $F $v) (Lam $x (IsCont $k (@Lam $y (Pure (&= $y $x))) Ψ $Q)))))
                                                 (list (Ind 1 (Ap $e_eff (@Ap $F $v) $k)))
                                                 (list (Ind 1 (PQ Ψ^ $Q^))))))))))))
   (P "{译注: 原文定义中此处写作" (Ap $e_eff $k $v) ", 与前文的" (Ap $e_eff (@Ap $F $v) $k) "不一致, 应为笔误.} "
      "这个" $ishandler "的定义对应于效应处理的浅语义. 对应于深处理器的定义, 见de Vilhena和Pottier (2021).")
   (H3. "深入阅读" #:id "sec127")
   (P "O’Hearn (2019) 概述了分离逻辑及其一些应用. 除了推理指针程序和线性延续之外, 它还有许多用途. 特别地, 它对并发的扩展, 即并发分离逻辑 (O’Hearn, 2007), "
      "是推理非协作式多线程和共享内存并行的一个必不可少的工具.")
   (P "效应处理器和其他控制算子的程序逻辑是一个活跃的研究领域. 我们着重讨论了线性 (单发) 延续的情形, 因为它更简单, 而且相应的规则类似于"
      :goto "跳转的规则 (对于无界延续) 和函数应用的规则 (对于定界延续). Delbianco和Nanevski (2013) 为带有一般 (多发) 延续的"
      :callcc "发展了一个Hoare逻辑. de Vilhena (2022, 第6章) 的Maze分离逻辑适用于带有一般 (多发) 延续的效应处理器, 代价是一条受限的框架规则. "
      "它通过用效应对" :callcc "进行编码来支持对" :callcc "的推理. van Rooij和Krebbers (2025) 对带有仿射 (单发) 或一般 (多发) "
      "延续的效应处理器给出了统一的处理, 他们使用一个子结构类型系统来追踪仿射效应.")
   (P "本章提到的控制算子的程序逻辑 (Timany和Birkedal, 2019; de Vilhena和Pottier, 2021; de Vilhena, 2022; van Rooij和Krebbers, 2025) "
      "都是使用分离逻辑的Iris框架 (Jung等人, 2018) 开发的, 并使用Rocq证明助手进行了机械化验证.")
   ))
