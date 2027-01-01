#lang reader "lang.rkt"
(provide (all-defined-out))
(require "lisp.rkt" "planner.rkt" "blocks.rkt" "words.rkt" "programmar.rkt" "semantics.rkt")
;the semantics of clauses: SMCL, and the time reference (section 4.2.8)
(define (the-robot n) (list (object-oss n '(:SHRDLU))))
(define (role-sm c role)
  ;the meanings of the element that plays a role in the clause
  (define n (or (prop c role) (let ((k (kid c role))) (and k (eq? (node-unit k) 'NG) k))))
  (cond ((not n) #f)
        ((eq? (node-unit n) 'NG) (if (prop c role) (prop n 'BASE (node-sm n)) (node-sm n)))
        (else (node-sm n))))
;somebody or something that is not mentioned: is it supported?
(define (unknown-oss c)
  (list (struct-copy oss (new-oss c) (det '(NS INDEF UNKNOWN)))))
;---- time ----
;<span> ::= (<start> <end>), a limit is a number or NIL
(define (tense-of c)
  ;the infinitive has the time of the clause above it: before you started to clean it off
  (if (isq c 'TO) (tense-of (clause-of (node-up c))) (own-tense c)))
(define (own-tense c)
  (define vg (unit-kid c 'VG))
  (define q (qaux-of c))
  (define (has? f) (or (isq vg f) (isq q f)))
  (if (or (has? 'PAST) (isq vg 'PERFECT)) 'PAST 'PRES))
(define (explicit-span c)
  (define bound (findf (lambda (k) (isq k 'BOUND)) (node-kids c)))
  (define then (findf (lambda (k) (eq? (node-word k) 'THEN)) (node-kids c)))
  (cond (bound (prop bound 'SPAN))
        (then (or (turn-tss (last-turn)) '(() ())))
        (else #f)))
(define (time-span c)
  ;two successive questions about the past are about the same time
  (or (explicit-span c) (and (top-clause? c) (turn-tss (last-turn))) '(() ())))
(define (top-clause? c) (isq c 'MAJOR))
(define (time-of c pred)
  (cond
    ((eq? (tense-of c) 'PAST)
     (define vg (unit-kid c 'VG))
     `(TSS (PAST) ,(if (or (state? pred) (isq vg 'PROGRESSIVE)) 'T '()) . ,(time-span c)))
    (else #f)))
;---- SMCL ----
;put the time into a relation, and a variable for the event if it is a past action
(define (timed rel plaus choices c neg)
  (define tss (time-of c (car rel)))
  (define event (and tss (not (state? (car rel))) (var->pattern (fresh-name 'EV))))
  (define rel1 (if tss (subst rel (list (cons '*TIME tss))) rel))
  (rss (if event `(,(car rel1) ,event . ,(cdr rel1)) rel1) neg plaus choices event '() tss))
(define (combine . l*)
  ;all ways to choose one meaning of each element, without contradictions
  (filter values
          (for/list ((l (apply cartesian-product l*)))
            (let iter ((l l) (choices '()) (plaus 0) (r '()))
              (cond ((null? l) (list (reverse r) plaus (remove-duplicates choices)))
                    ((not (car l)) (iter (cdr l) choices plaus (cons #f r)))
                    (else
                     (define-values (c p)
                       (match (car l)
                         ((? oss? o) (values (oss-choices o) (oss-plaus o)))
                         ((? rss? o) (values (rss-choices o) (rss-plaus o)))
                         ((? template? o) (values (template-choices o) (template-plaus o)))))
                     (and (compatible? c choices)
                          (iter (cdr l) (append choices c) (+ plaus p) (cons (car l) r)))))))))
(define (verb-meaning c class)
  (define v (main-verb c))
  (define prt (findf (lambda (k) (isq k 'PRT)) (node-kids c)))
  (define root (root-of (node-word v)))
  (define w (if prt (string->symbol (format "~a-~a" root (node-word prt))) root))
  (define def (smntc w 'VB))
  (cond ((and def (assq class def)) => cadr) (else #f)))
(define-specialist (SMCL)
  (define c current)
  (define vg (unit-kid c 'VG))
  (define neg (or (isq vg 'NEG) (isq (qaux-of c) 'NEG)))
  (define subject
    (or (role-sm c 'SUBJ)
        (and (or (isq c 'IMPERATIVE) (isq c 'TO)) (the-robot c))))
  (define v (main-verb c))
  (define verb (and v (root-of (node-word v))))
  (define l
    (cond
      ((isq c 'THERE)
       (define tss (time-of c '#LOC))
       (map (lambda (o)
              (define o1 (if tss (struct-copy oss o (goals (subst (oss-goals o) (list (cons '*TIME tss))))) o))
              (rss `(#THERE ,o1) neg (oss-plaus o) (oss-choices o) #f '() tss))
            subject))
      ((isq c 'DO)
       ;the event meant by IT is that of the last question, by THAT the one just described
       (define w (node-word (kid c 'EVENTP)))
       (define t (last-turn))
       (define e (if (eq? w 'THAT) (or (turn-answer-event t) (turn-event t)) (turn-event t)))
       (if e (list (rss `(#DO ,e) neg 0 '() e '() #f)) '()))
      ((isq c 'PASV)
       (define agent (or (role-sm c 'AGENT) (unknown-oss c)))
       (action c (list agent subject) 'TRANS neg))
      ((eq? verb 'TELL)
       ;what was told is a command: an event that has no other reason
       (for*/list ((r (node-sm (kid c 'OBJ2))) #:when (rss-event r))
         (struct-copy rss r (extra `((EQ (GET ,(rss-event r) (QUOTE WHY)) (QUOTE COMMAND)))))))
      ((memq verb '(START BEGIN))
       (define k (kid c 'OBJ1))
       (if k
           (map (lambda (r) (struct-copy rss r (relation `(#START . ,(rss-relation r))))) (node-sm k))
           (list (rss '(#BEGIN) neg 0 '() #f '() #f))))
      ((isq c 'TRANS2)
       (map (lambda (o) (rss `(#CALL ,o ,(prop c 'NEWWORD)) neg (oss-plaus o) (oss-choices o) #f '() #f)) (role-sm c 'OBJ1)))
      ((isq c 'TRANSL)
       (define place (kid c 'LOBJ))
       (parameterize ((preposition (node-word (kid place 'PREP))))
         (action c (list subject (role-sm c 'OBJ1) (node-sm (unit-kid place 'NG))) 'TRANSL neg)))
      ((isq c 'ITRNSL) (from-templates c subject (node-sm (kid c 'LOBJ)) neg))
      ((isq c 'TRANS) (action c (list subject (role-sm c 'OBJ1)) 'TRANS neg))
      ((isq c 'BE)
       (define k (kid c 'COMP))
       (cond
         ((prop c 'COMP)
          => (lambda (q)
               (for*/list ((x (combine subject (node-sm q))))
                 (match-define (list (list s f) plaus choices) x)
                 ;what color is the block, but also which pyramid is the tallest
                 (if (memq '#COLOR (oss-markers f))
                     (timed `(#COLOR ,s ,f *TIME) plaus choices c neg)
                     (rss `(#EQUAL ,f ,s) neg plaus choices #f '() #f)))))
         ((eq? (node-unit k) 'NG)
          (for*/list ((x (combine subject (node-sm k))))
            (match-define (list (list s o) plaus choices) x)
            (rss `(#EQUAL ,s ,o) neg plaus choices #f '() #f)))
         (else (from-templates c subject (node-sm k) neg))))
      (else '())))
  (set-node-sm! c l)
  (cond
    ((isq c 'BOUND) (find-span! c))
    ;a question that makes no sense still has an answer: can the table pick up blocks?
    ((and (null? l) (isq c 'YES-NO) (isq (qaux-of c) 'MODAL)) (fq! c 'ABSURD) #t)
    (else (pair? l))))
(define (from-templates c subject template* neg)
  (for*/list ((x (combine subject template*)))
    (match-define (list (list s t) plaus choices) x)
    (define rel (subst (template-relation t) (list (cons '*** s))))
    (match rel
      ;not as wide as: less wide than
      (`(#ASMUCH ,m ,a ,b) #:when neg (timed `(#MORE ,m ,b ,a) plaus choices c #f))
      (_ (timed rel plaus choices c neg)))))
(define (action c sm* class neg)
  (define def (verb-meaning c class))
  (if (not def)
      '()
      (for*/list ((x (apply combine sm*))
                  (m (parameterize ((arguments (car x))) (meaning def))))
        (timed (car m) (+ (cadr x) (cadr m)) (caddr x) c neg))))
;---- the time of a bound clause: before you put the green one on the little cube ----
(define (find-span! c)
  (define binder (node-word (kid c 'BINDER)))
  (define span
    (for/or ((r (sort (node-sm c) > #:key rss-plaus)))
      (match (rss-relation r)
        ('(#BEGIN) '(0 0))
        (_
         (define e (find-event r))
         (and e
              (let ((s (getp e 'START)))
                (list s (if (eq? (car (rss-relation r)) '#START) s (getp e 'END)))))))))
  (and span
       (let ((s (car span)) (e (cadr span)))
         (prop! c 'SPAN
                (case binder
                  ((BEFORE) (list '() s))
                  ((AFTER) (list e '()))
                  ((SINCE) (list e (now)))
                  (else (list s e))))
         #t)))
;the event described by a relation, or #f; its side effects (events that were not stored
;but deduced) are kept
(define (find-event r)
  (define e (rss-event r))
  (cond
    ((not e) #f)
    ((not (prefixed? e)) e)
    (else
     (define r1 (if (eq? (car (rss-relation r)) '#START) (struct-copy rss r (relation (cdr (rss-relation r)))) r))
     (define-values (vars goals) (relate r1 #f))
     (planner `(THPROG ,vars ,@(map finalize goals) ,(string->symbol (format "$?~a" (variable-name e))))))))
