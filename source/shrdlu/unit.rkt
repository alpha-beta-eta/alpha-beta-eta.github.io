#lang reader "lang.rkt"
(require "lisp.rkt" "planner.rkt" "blocks.rkt" "words.rkt" "programmar.rkt" "semantics.rkt" "clause.rkt" "answer.rkt" "main.rkt" rackunit racket/runtime-path)
(define-runtime-path unit-here ".")
;---- PLANNER: the examples of section 3.3 ----
(void (add-fact! '(HUMAN TURING))
      (add-fact! '(HUMAN SOCRATES))
      (add-fact! '(GREEK SOCRATES)))
(add-theorem! 'FALLIBLE '(THCONSE (X) (FALLIBLE $?X) (THGOAL (HUMAN $?X))))
(check-false (planner '(THGOAL (FALLIBLE TURING))))
(check-not-false (planner '(THGOAL (FALLIBLE TURING) (THTBF THTRUE))))
(check-equal? (planner '(THPROG (X) (THGOAL (FALLIBLE $?X) (THTBF THTRUE)) (THGOAL (GREEK $?X)))) '(GREEK SOCRATES))
(check-equal? (planner '(THFIND ALL $?X (X) (THGOAL (HUMAN $?X)))) '(TURING SOCRATES))
(check-false (planner '(THFIND 3 $?X (X) (THGOAL (HUMAN $?X)))))
;failure undoes assertions
(check-false (planner '(THAND (THASSERT (GREEK TURING)) (THFAIL))))
(check-false (planner '(THGOAL (GREEK TURING))))
;running out of steps is reported, and undoes everything too
(add-theorem! 'LOOP '(THCONSE () (LOOP) (THASSERT (GREEK TURING)) (THGOAL (LOOP) (THUSE LOOP))))
(define-values (loop-result loop-message)
  (let ((err (open-output-string)))
    (define r (parameterize ((max-steps 1000) (current-error-port err)) (planner '(THGOAL (LOOP) (THUSE LOOP)))))
    (values r (get-output-string err))))
(check-false loop-result)
(check-regexp-match "out of steps" loop-message)
(check-false (planner '(THGOAL (GREEK TURING))))
;---- facts survive writing and reading ----
(reset-shrdlu!)
(define (round-trip x)
  (define out (open-output-string))
  (write x out)
  (read (open-input-string (get-output-string out))))
(check-equal? (round-trip (facts)) (facts))
;---- noun groups: figures 57, 58, 64, 65, 66 ----
(define (run s)
  (define out '())
  (define n (understand-sentence s (lambda (x) (set! out (append out (list x)))) (lambda (n) 1)))
  (values n (string-join out " ")))
(define (description s)
  (define-values (n _) (run s))
  (for*/first ((c (kids n)) #:when (node-unit c) (r (node-sm c)) #:when (rss? r))
    (map finalize (oss-goals (cadr (rss-relation r))))))
(define-syntax-rule (figure s goal ...)
  (check-equal? (description s) '(goal ...) s))
(figure "is there a red cube?"
  (THGOAL (#IS $?X1 #BLOCK)) (THGOAL (#COLOR $?X1 #RED)) (#EQDIM $?X1))
(figure "is there a red cube which supports three pyramids but is not contained in a box?"
  (THGOAL (#IS $?X1 #BLOCK)) (THGOAL (#COLOR $?X1 #RED)) (#EQDIM $?X1)
  (THFIND 3 $?X2 (X2) (THGOAL (#IS $?X2 #PYRAMID)) (THGOAL (#SUPPORT $?X1 $?X2)))
  (THNOT (THPROG (X3) (THGOAL (#IS $?X3 #BOX)) (THGOAL (#CONTAIN $?X3 $?X1)))))
(figure "is there a red cube which supports a pyramid?"
  (THGOAL (#IS $?X1 #BLOCK)) (THGOAL (#COLOR $?X1 #RED)) (#EQDIM $?X1)
  (THGOAL (#IS $?X2 #PYRAMID)) (THGOAL (#SUPPORT $?X1 $?X2)))
(figure "is there a red cube which supports the red pyramid?"
  (THGOAL (#IS $?X1 #BLOCK)) (THGOAL (#COLOR $?X1 #RED)) (#EQDIM $?X1)
  (THGOAL (#SUPPORT $?X1 :B5)))
(figure "is there a block which supports at most two pyramids?"
  (THGOAL (#IS $?X1 #BLOCK))
  (THFIND (0 3 ()) $?X2 (X2) (THGOAL (#IS $?X2 #PYRAMID)) (THGOAL (#SUPPORT $?X1 $?X2))))
(figure "is there a block which supports no pyramids?"
  (THGOAL (#IS $?X1 #BLOCK))
  (THNOT (THPROG (X2) (THGOAL (#IS $?X2 #PYRAMID)) (THGOAL (#SUPPORT $?X1 $?X2)))))
(figure "is there a block which supports every pyramid?"
  (THGOAL (#IS $?X1 #BLOCK))
  (THNOT (THPROG (X2) (THGOAL (#IS $?X2 #PYRAMID)) (THNOT (THGOAL (#SUPPORT $?X1 $?X2))))))
;---- sentences that are not in the book ----
(define (check-dialogue . l)
  (reset-shrdlu!)
  (let iter ((l l))
    (unless (null? l)
      (define-values (_ answer) (run (car l)))
      (check-equal? (string-trim answer) (cadr l) (car l))
      (iter (cddr l)))))
(check-dialogue
 "what is in the box?" "THE BLUE PYRAMID."
 "does a pyramid support a block?" "NO."
 "how many pyramids are there?" "THREE OF THEM."
 "which pyramid is the tallest?" "THE RED ONE."
 "is the red pyramid supported by a green cube?" "YES, A LARGE GREEN ONE."
 "is the red pyramid contained in the box?" "NO."
 "put the green pyramid in the box." "OK."
 "what does the box contain?" "THE GREEN PYRAMID AND THE BLUE PYRAMID."
 "what did the box contain before you put the green pyramid in the box?" "THE BLUE PYRAMID."
 "stack up two green cubes and the red cube." "OK."
 "is the red cube on a green cube?" "YES, A LARGE GREEN ONE."
 "put all blocks in the box." "I CAN'T."
 "can you pick up the box?" "NO."
 "i like no red blocks." "I UNDERSTAND."
 "do i like the red cube?" "NO."
 "the" "I DON'T UNDERSTAND.")
;---- FINDSPACE ----
;with the initial scene: free floor around a point, a point inside an object, the limits
(reset-shrdlu!)
(check-equal? (grow '(900 200 0) '(0 0) '(1200 1200) ':B1) '((600 0) (1200 570)))
(check-false (grow '(450 50 0) '(0 0) '(1200 1200) ':B1))
(check-equal? (grow '(50 50 500) '(0 0) '(1200 1200) ':B1) '((0 0) (1200 1200)))
;on a block the center is tried first
(check-equal? (car (spaces ':B1 (size-of ':B2) ':B2)) '(100 100 100))
;it is not free on :B3, because of the red pyramid
(check-false (member '(450 50 200) (spaces ':B3 (size-of ':B1) ':B1)))
;---- after each command of the dialogue the objects do not overlap, whatever the seed ----
(define dialogue (call-with-input-file (build-path unit-here "dialogue.sexp") (lambda (in) (for/list ((x (in-port read in))) x))))
(for ((i 20))
  (parameterize ((seed i)) (reset-shrdlu!))
  (for ((d dialogue))
    (define before (gval 'PLAN))
    (parameterize ((current-error-port (open-output-nowhere)))
      (understand-sentence (cadr d) void (lambda (n) (string->number (cadddr d)))))
    (when (pair? (new-motions before))
      (for ((x (remq ':BOX placed)))
        (check-true (clear? (place-of x) (size-of x) x) (format "~a after ~s, seed ~a" x (cadr d) i))))))
