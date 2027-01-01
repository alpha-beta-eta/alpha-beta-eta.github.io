#lang racket
(provide (all-defined-out)
         (all-from-out "planner_defs.rkt"))
(require (except-in "planner_defs.rkt" Fig Indent)
         (only-in racket/match (match rkt-match)))
;every part requires only this file
;section headings: (Ch "3" "标题") (Sec "4.1" "标题") (SSec "4.1.2" "标题"), (SecRef "4.1.2"), see planner_defs.rkt
;unnumbered lettered headings: (Sub "A" "句法")
(define (Sub letter . html*)
  (apply H4 letter ". " html*))
(define (Indent . html*)
  (keyword-apply Div '(#:attr*) '(((style "margin-left: 2em"))) html*))
;the single-spaced paragraphs of the thesis, used there for emphasis
(define (EP . html*)
  (Div #:attr* '((style "margin: 1em 0 1em 1em; padding-left: 0.8em; border-left: 3px solid #999"))
       (apply P html*)))
;figures: (Fg "22" content "标题" ...), (FigRef "22") prints 图22
(define (Fg n content . caption*)
  (Div #:attr* `((id ,(string-append "fig-" n)) (style "margin: 1em 0"))
       content
       (apply Center (B (string-append "图" n)) " " caption*)))
(define (FigRef n)
  (Span "图" (A n #:attr* `((href ,(string-append "#fig-" n))))))
;(Framed html ...) is a box around the listing of a figure
(define (Framed . html*)
  (keyword-apply Div '(#:attr*)
                 '(((style "border: 1px solid black; padding: 0.3em 1em; width: fit-content; margin: auto")))
                 html*))
;citations: (Cite "Winograd 1969"), (Cite "Halliday 1961" "Halliday 1967")
(define (bib-id key)
  (string-append "bib-" (regexp-replace* #px"[^a-z0-9]+" (string-downcase key) "-")))
(define (Cite . key*)
  (apply Span "["
         (append (add-between
                  (map (lambda (key) (A key #:attr* `((href ,(string-append "#" (bib-id key)))))) key*)
                  "; ")
                 '("]"))))
(define (Bib key . html*)
  (keyword-apply Li '(#:attr*) `(((id ,(bib-id key)))) (B (string-append "[" key "]")) " " html*))
;numbered example sentences
;(Exs ("s1" "Did you like the show?") ("s2" (U "With what") " did you erase it?") ...)
;(ExRef "s3") prints s3
(define (Ex1 n . html*)
  (Tr (Td #:attr* `((id ,(string-append "ex-" n)) (style "padding-right: 1em; vertical-align: top"))
          (string-append "(" n ")"))
      (apply Td html*)))
(define-syntax-rule (Exs (n html ...) ...)
  (Table #:attr* '((style "margin: 0.5em 0 0.5em 2em")) (Ex1 n html ...) ...))
(define (ExRef n)
  (A n #:attr* `((href ,(string-append "#ex-" n)))))
;the dialog: (Say "1" "pick up a big red block." "拿起一块大的红色积木.")
;(Ans "OK." "好的.") (Note "说明" ...)
(define (Say n en zh)
  (Div #:attr* `((id ,(string-append "say-" n)) (style "margin: 1em 0 0.3em 0"))
       (B n ". ") (C en) (Br) zh))
(define (Ans en zh)
  (Div #:attr* '((style "margin: 0.3em 0 0.3em 2em")) (C en) (Br) zh))
(define (Note . html*)
  (keyword-apply Div '(#:attr*)
                 '(((style "margin: 0.3em 0 0.3em 6em; font-size: 90%"))) html*))

;text measures of :code
(define cw 7.2)
(define (tw str) (* cw (string-length str)))

;parsing trees: a tree is "word" or ("LABEL" tree ...)
;(PTree '("SENTENCE" ("NP" ("DETERMINER" "the") ("NOUN" "giraffe")) ("VP" ...)))
;#:level is the distance between levels, #:gap the one between neighbours
(define (ptree-svg tree #:level [dy 48] #:gap [gap 14])
  (define (label t) (if (string? t) t (car t)))
  (define (sub* t) (if (string? t) '() (cdr t)))
  (define (width t)
    (max (tw (label t))
         (let ((w* (map width (sub* t))))
           (+ (apply + w*) (* gap (max 0 (- (length w*) 1)))))))
  (define (depth t) (+ 1 (apply max 0 (map depth (sub* t)))))
  ;returns the x of the root and the pictures
  (define (place t x y)
    (define w (width t))
    (define s* (sub* t))
    (define inner (+ (apply + (map width s*)) (* gap (max 0 (- (length s*) 1)))))
    (define-values (x* svg* end)
      (for/fold ((x* '()) (svg* '()) (left (+ x (/ (- w inner) 2)))) ((s s*))
        (define-values (cx s-svg*) (place s left (+ y dy)))
        (values (cons cx x*) (append svg* s-svg*) (+ left (width s) gap))))
    (define cx (if (null? x*) (+ x (/ w 2)) (/ (+ (car x*) (last x*)) 2)))
    (values cx
            (append (list (:code cx y (label t) #:anchor "middle"))
                    (map (lambda (x1) (:seg cx (+ y 9) x1 (- (+ y dy) 9))) x*)
                    svg*)))
  (define-values (cx svg*) (place tree 6 14))
  (values (+ 12 (width tree)) (+ 28 (* dy (- (depth tree) 1))) svg*))
(define (PTree tree #:level [dy 48] #:gap [gap 14] #:scale [scale 1])
  (define-values (w h svg*) (ptree-svg tree #:level dy #:gap gap))
  (apply diagram #:scale scale w h svg*))

;system networks
;node ::= "NAME" | ("NAME" sys)          a feature, possibly the entry condition of a system
;sys  ::= (or node ...)                  a system: exclusive choice, drawn with a vertical bar
;      |  (and sys ...)                  simultaneous systems, drawn with a bracket
;      |  (named "VOICE" sys)            a system with a name above the line leading into it
;(Net '("CLAUSE" (or ("MAJOR" (or "DECLARATIVE" "IMPERATIVE" ("QUESTION" (or "YES-NO" "WH-")))) "SEC")))
;the root may also be a sys
;#:extra is a procedure; it gets (at "NAME" [k]) = (cons x y), the right end of the k-th (from 0) occurrence
;of the feature NAME, and returns a list of svg (use :seg, :code and net-at for joined entry conditions)
;#:right and #:below enlarge the picture to make room for it
(define rh 21)
(define (net-rows t)
  (rkt-match t
    ((? string?) 1)
    (`(or . ,n*) (apply + (map net-rows n*)))
    (`(and . ,s*) (+ (apply + (map net-rows s*)) (* 0.5 (- (length s*) 1))))
    (`(named ,_ ,s) (max 2 (net-rows s)))
    (`(,(? string?) ,s) (net-rows s))))
;draws t with its top left corner at (x, y); returns the y of the entry, the right border,
;the association list of the ends of features and the pictures
(define (net-draw t x y #:line [line 22])
  (define h (* rh (net-rows t)))
  (define (stack t* x gap)
    (let iter ((t* t*) (y y) (ey* '()) (r x) (e* '()) (svg* '()))
      (if (null? t*)
          (values (reverse ey*) r e* svg*)
          (let-values (((ey r1 e1* svg1*) (net-draw (car t*) x y #:line line)))
            (iter (cdr t*) (+ y (* rh (net-rows (car t*))) gap)
                  (cons ey ey*) (max r r1) (append e* e1*) (append svg* svg1*))))))
  (rkt-match t
    ((? string?)
     (define cy (+ y (/ rh 2)))
     (values cy (+ x 4 (tw t)) (list (cons t (cons (+ x 6 (tw t)) cy)))
             (list (:code (+ x 4) cy t))))
    (`(or . ,n*)
     (define-values (ey* r e* svg*) (stack n* x 0))
     (values (/ (+ (car ey*) (last ey*)) 2) r e*
             (cons (:seg x (- (car ey*) 8) x (+ (last ey*) 8)) svg*)))
    (`(and . ,s*)
     (define-values (ey* r e* svg*) (stack s* (+ x line) (* 0.5 rh)))
     (define y1 (- (car ey*) 12))
     (define y2 (+ (last ey*) 12))
     (values (/ (+ y1 y2) 2) r e*
             (append (list (:path (format "M ~a ~a Q ~a ~a ~a ~a L ~a ~a Q ~a ~a ~a ~a"
                                          (n2s (+ x 10)) (n2s y1) (n2s x) (n2s y1) (n2s x) (n2s (+ y1 10))
                                          (n2s x) (n2s (- y2 10))
                                          (n2s x) (n2s y2) (n2s (+ x 10)) (n2s y2))))
                     (map (lambda (ey) (:seg (+ x 6) ey (+ x line) ey)) ey*)
                     svg*)))
    (`(named ,name ,s)
     (define w (+ 8 (tw name)))
     (define-values (ey r e* svg*) (net-draw s (+ x w) y #:line line))
     (values ey r e*
             (append (list (:code (+ x 2) (- ey 9) name) (:seg x ey (+ x w) ey)) svg*)))
    (`(,name ,s)
     (define x1 (+ x 7 (tw name)))
     (define-values (ey r e* svg*) (net-draw s (+ x1 line) y #:line line))
     (values ey r (cons (cons name (cons (- x1 1) ey)) e*)
             (append (list (:code (+ x 4) ey name) (:seg x1 ey (+ x1 line) ey)) svg*)))))
;the pictures of a network whose top left corner is (x, y)
(define (net-at x y t #:line [line 22])
  (define-values (ey r e* svg*) (net-draw t x y #:line line))
  svg*)
;the y of the entry of that network
(define (net-entry y t)
  (define-values (ey r e* svg*) (net-draw t 0 y))
  ey)
(define (Net t #:extra [extra #f] #:right [right 0] #:below [below 0] #:scale [scale 1] #:line [line 22])
  (define-values (ey r e* svg*) (net-draw t 6 4 #:line line))
  (define (at name [k 0])
    (define l (filter (lambda (e) (equal? (car e) name)) e*))
    (if (< k (length l))
        (cdr (list-ref l k))
        (error 'Net "no occurrence ~a of ~s" k name)))
  (apply diagram #:scale scale
         (+ r 10 right) (+ (* rh (net-rows t)) 8 below)
         (append svg* (if extra (extra at) '()))))
