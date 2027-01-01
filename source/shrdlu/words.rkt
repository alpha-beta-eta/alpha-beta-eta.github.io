#lang reader "lang.rkt"
(provide (all-defined-out))
(require "lisp.rkt" racket/runtime-path)
;the dictionary and the analysis of word endings (section 2.3.12, figure 48)
(define-runtime-path words-here ".")
(define vowels '(#\A #\E #\I #\O #\U))
(define (known? w) (pair? (getp w 'WORD)))
(define (features-of w) (getp w 'WORD))
;<entry of WORD1> ::= (<root> (<feature to add> ...) (<feature to remove> ...))
(define (define-word! w features smntc [root w])
  (putp! w features 'WORD)
  (when smntc (putp! w smntc 'SMNTC))
  (putp! w root 'ROOT))
(define (root-of w) (getp w 'ROOT w))
(define (load-dictionary . path*)
  (define form* (append-map read-forms path*))
  ;the irregular forms of WORD1 need the features of their roots
  (for ((x form*) #:when (eq? (cadr x) 'WORD))
    (for ((e (cddr x))) (define-word! (car e) (cadr e) #f)))
  (for ((x form*) #:unless (eq? (cadr x) 'WORD))
    (match x
      (`(DEFLIST WORD1 . ,l)
       (for ((e l))
         (match e
           (`(,w (,root ,add ,remove))
            (define-word! w (append (remove* remove (features-of root)) add) #f root)))))
      (`(DEFLIST SMNTC . ,l) (for ((e l)) (putp! (car e) (cadr e) 'SMNTC)))
      ;words that count as one: (<word> ...) -> <combination>
      (`(DEFLIST COMBINATION . ,l)
       (for ((e l)) (putp! (caar e) (cons e (getp (caar e) 'COMBINATION)) 'COMBINATION))))))
(define (smntc w class)
  ;the program that defines the word in this class
  (cond ((or (assq class (getp w 'SMNTC)) (assq class (getp (root-of w) 'SMNTC))) => cadr)
        (else #f)))
;the candidates for the root of a word with the given ending taken off
(define (roots w ending)
  (define s (symbol->string w))
  (define n (- (string-length s) (string-length ending)))
  (cond
    ((or (< n 2) (not (string-suffix? s ending))) '())
    (else
     (define b (substring s 0 n))
     (define last (string-ref b (- n 1)))
     (define (sym x) (string->symbol x))
     (append
      (list (sym b) (sym (string-append b "E")))
      (if (char=? last (string-ref b (- n 2))) (list (sym (substring b 0 (- n 1)))) '())
      (if (char=? last #\I) (list (sym (string-append (substring b 0 (- n 1)) "Y"))) '())
      ;PYRAMIDES is not a word, but BOXES is
      '()))))
;<rule> ::= (<ending> <feature the root must have> (<feature to add> ...) (<feature to remove> ...))
(define ending*
  '(("S" NOUN (NPL) (NS VB INF TRANS ITRNS)) ("ES" NOUN (NPL) (NS VB INF TRANS ITRNS))
    ("S" VB (VB V3PS PRES) (INF NOUN NS PAST)) ("ES" VB (VB V3PS PRES) (INF NOUN NS PAST))
    ("ING" VB (VB ING) (INF NOUN NS PAST))
    ("ED" VB (VB PAST EN) (INF NOUN NS))
    ("ER" ADJ (ADJ COMPAR) ()) ("EST" ADJ (ADJ SUP) ())))
;the features a word has by its endings: #f if it cannot be analyzed
(define (analyze! w)
  (define s (symbol->string w))
  (cond
    ((known? w) #t)
    ((string-suffix? s "'S")
     (define root (string->symbol (substring s 0 (- (string-length s) 2))))
     (and (analyze! root)
          (begin (define-word! w (remove-duplicates (append '(POSS) (remove* '(VB INF TRANS ITRNS PRT) (features-of root)))) #f (root-of root)) #t)))
    (else
     (define l
       (for*/list ((r ending*) (root (roots w (car r)))
                   #:when (and (known? root) (eq? root (root-of root)) (memq (cadr r) (features-of root))))
         (cons root (remove-duplicates (append (caddr r) (remove* (cadddr r) (features-of root)))))))
     (cond ((null? l) #f)
           (else
            (define-word! w (remove-duplicates (append-map cdr (filter (lambda (x) (eq? (car x) (caar l))) l))) #f (caar l))
            #t)))))
;<token> ::= <word> | |,| | (QUOTED <word>)
;returns the tokens, or (unknown <word>)
(define (tokenize str)
  (define text
    (list->string
     (append-map (lambda (c) (case c ((#\.  #\? #\!) (list #\space)) ((#\,) (list #\space #\, #\space)) (else (list (char-upcase c)))))
                 (string->list str))))
  (let iter ((w* (string-split text)) (r '()))
    (cond
      ((null? w*) (reverse r))
      (else
       (define w (car w*))
       (cond
         ((and (> (string-length w) 2) (char=? (string-ref w 0) #\") (char=? (string-ref w (- (string-length w) 1)) #\"))
          (iter (cdr w*) (cons (list 'QUOTED (string->symbol (substring w 1 (- (string-length w) 1)))) r)))
         (else
          (define x (string->symbol w))
          (if (or (eq? x '|,|) (analyze! x)) (iter (cdr w*) (cons x r)) (list 'unknown x))))))))
(define (load-words!)
  (load-dictionary (build-path words-here "dictionary-book.lisp") (build-path words-here "dictionary.lisp")))
