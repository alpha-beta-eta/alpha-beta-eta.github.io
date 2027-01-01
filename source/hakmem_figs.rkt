#lang racket
;the figures of HAKMEM which can be computed, drawn again
(provide fig1a fig1b fig3a fig3b fig4 fig5 fig6a fig6b fig7 fig8 fig9)
(require SMathML (only-in racket/match (match rkt-match)))
(define (A* . kv)
  (let loop ((kv kv))
    (if (null? kv)
        '()
        (cons (list (car kv) (~a (cadr kv))) (loop (cddr kv))))))
(define (num x)
  (define y (/ (round (* 10 (exact->inexact x))) 10))
  (if (integer? y) (~a (inexact->exact y)) (~a y)))
(define (canvas x y w h width . svg*)
  `(svg ,(append (A* 'viewBox (string-join (map num (list x y w h)) " ") 'width width)
                 (A* 'fill "none" 'stroke "currentColor" 'stroke-width 1.5
                     'stroke-linejoin "round"
                     'style "display: block; margin: 1em auto; max-width: 100%; height: auto;"))
        . ,svg*))
;points are complex numbers, the imaginary axis points up
(define (path pt* #:attr* [attr* '()])
  (define (xy p) (format "~a ~a" (num (real-part p)) (num (- (imag-part p)))))
  `(path ((d ,(string-append "M" (string-join (map xy pt*) "L"))) . ,attr*)))
(define (dot p radius . kv)
  `(circle ,(append (A* 'cx (num (real-part p)) 'cy (num (- (imag-part p))) 'r radius)
                    (apply A* kv))))
(define (label p str #:anchor [anchor "middle"] #:size [size 14])
  `(text ,(A* 'x (num (real-part p)) 'y (num (- (imag-part p)))
              'text-anchor anchor 'dominant-baseline "central" 'font-size size
              'fill "currentColor" 'stroke "none")
         ,str))
;the value of the bits of n in radix b
(define (radix b n)
  (if (= n 0)
      0
      (+ (remainder n 2) (* b (radix b (quotient n 2))))))
(define (between a b)
  (for/list ([n (in-range a (+ b 1))]) n))
;figure 1
(define fig1a
  (let* ((k 30)
         (pt* (map (lambda (n) (* k (radix -1+i n))) (between 0 127))))
    (canvas -170 -340 400 530 400
            (path pt*)
            (dot 0 7)
            (dot (last pt*) 5 'fill "currentColor"))))
(define (on-segment? p a b)
  (define u (- b a))
  (define v (- p a))
  (define w (* v (conjugate u)))
  (and (not (= p a)) (not (= p b)) (= 0 (imag-part w))
       (< 0 (real-part w) (sqr (magnitude u)))))
(define fig1b
  (let* ((k 30)
         (v* (map (lambda (n) (radix 1+i n)) (between 0 128)))
         (scale (lambda (v) (* k v)))
         ;segments covering other points are dashed
         (dashed? (lambda (a b) (ormap (lambda (p) (on-segment? p a b)) v*)))
         (seg* (map cons (drop-right v* 1) (cdr v*)))
         (run* (let loop ((seg* seg*) (run '()) (result '()))
                 (define (flush) (if (null? run) result (cons (reverse run) result)))
                 (cond ((null? seg*) (reverse (flush)))
                       ((dashed? (caar seg*) (cdar seg*)) (loop (cdr seg*) '() (flush)))
                       ((null? run)
                        (loop (cdr seg*) (list (cdar seg*) (caar seg*)) result))
                       (else (loop (cdr seg*) (cons (cdar seg*) run) result))))))
    (canvas -310 -170 560 540 560
            `(g () . ,(map (lambda (run) (path (map scale run))) run*))
            `(g ((stroke-dasharray "8 6"))
                . ,(for/list ([s seg*] #:when (dashed? (car s) (cdr s)))
                     (path (list (scale (car s)) (scale (cdr s))))))
            (path (map (lambda (v) (scale (- 0+1i v))) (take v* 33))
                  #:attr* '((stroke-dasharray "2 3")))
            (dot 0 7)
            (dot (* k 0+1/2i) 4)
            (dot (* k 0+1i) 4 'fill "currentColor"))))
;figure 3, the squares are placed one by one in the highest gap, from the left
(define (place width size*)
  ;a skyline is a list of (x width y)
  (define (merge sky)
    (rkt-match sky
      (`((,x ,w ,y) (,_ ,w2 ,y2) . ,rest)
       #:when (= y y2)
       (merge `((,x ,(+ w w2) ,y) . ,rest)))
      ((cons s rest) (cons s (merge rest)))
      ('() '())))
  (let loop ((sky `((0 ,width 0))) (size* size*) (result '()))
    (if (null? size*)
        (reverse result)
        (let* ((s (car size*))
               (gap (argmin caddr sky))
               (x (car gap)) (w (cadr gap)) (y (caddr gap)))
          (unless (<= s w) (error 'place "~s does not fit" s))
          (loop (merge
                 (append-map
                  (lambda (g)
                    (cond ((not (eq? g gap)) (list g))
                          ((= s w) `((,x ,s ,(+ y s))))
                          (else `((,x ,s ,(+ y s)) (,(+ x s) ,(- w s) ,y)))))
                  sky))
                (cdr size*)
                (cons (list x y s) result))))))
;a callout is (size dx dy), its label stands beside the small square
(define (callout k q offset)
  (match-define (list x y s) q)
  (define-values (cx cy) (values (* k (+ x (/ s 2))) (* k (+ y (/ s 2)))))
  (define-values (dx dy) (values (car offset) (cadr offset)))
  (define end (make-rectangular (+ cx (* 0.6 dx)) (- (+ cy (* 0.6 dy)))))
  `(g ()
      ,(path (list (make-rectangular cx (- cy)) end) #:attr* '((stroke-width "0.8")))
      ,(label (make-rectangular (+ cx dx) (- (+ cy dy))) (~a s) #:size 11)))
(define (squares width height size* k font [callout* '()])
  (apply canvas -2 -2 (+ 4 (* k width)) (+ 4 (* k height)) (round (* k width))
         (append-map
          (lambda (q)
            (match-define (list x y s) q)
            (define str (~a s))
            (define size (min font (* 0.8 k s) (/ (* 1.7 k s) (string-length str))))
            (list `(rect ,(A* 'x (num (* k x)) 'y (num (* k y))
                              'width (num (* k s)) 'height (num (* k s))))
                  (if (assv s callout*)
                      (callout k q (cdr (assv s callout*)))
                      (label (make-rectangular (* k (+ x (/ s 2))) (- (* k (+ y (/ s 2)))))
                             str #:size (num size)))))
          (place width size*))))
(define fig3a
  (squares 175 175
           '(55 39 81 16 9 14 4 5 3 1 20 56 18 38 30 51 64 31 29 8 43 2 35 33)
           3.4 16 '((4 -14 1) (3 -5 17) (1 9 14) (2 14 10))))
(define fig3b
  (squares 752225 884808
           '(265588 226609 260028 38979 154211 33419 120792 172655 189335 115232
                    74103 156873 107396 51863 55533 168985 180668 82770 49477 113452
                    97898 127247 63975 63272 283140 249217 29349 219868)
           0.0008 16 '((38979 -34 -26) (33419 36 -24) (29349 -34 26))))
;figure 4
(define (polylines . line*)
  `(g () . ,(map (lambda (l)
                   (path (map (lambda (p) (make-rectangular (car p) (- (cadr p)))) l)))
                 line*)))
(define fig4
  (canvas 0 0 620 330 620
          `(g ((stroke-width "2.2") (transform "translate(2 -75) scale(0.68)"))
              ,(polylines
                '((57 196) (282 125) (457 283) (408 511) (186 582) (3 421) (57 196))
                '((44 254) (293 228))
                '((282 125) (321 491))
                '((308 361) (442 347))
                '((3 421) (408 511))))
          `(g ((stroke-width "2.2") (transform "translate(300 -410) scale(0.68)"))
              ,(polylines
                '((58 645) (452 645) (452 1026) (58 1026) (58 645))
                '((198 645) (145 813))
                '((58 787) (452 914) (220 964) (58 787))
                '((220 964) (200 1026))))))
;figure 5, every line joins two points of a triangular lattice
(define (board x y line*)
  (define k 30)
  (define (pt a b)
    (make-rectangular (+ x (* k (+ a (/ b 2)))) (- (+ y (* k b (sqrt 3) 1/2)))))
  `(g () . ,(map (lambda (l)
                   (match-define (list a b c d) l)
                   (path (list (pt a b) (pt c d))))
                 line*)))
(define fig5
  (canvas
   0 0 640 590 640
   (board 50 10
          '((-2 3 -1 3) (-2 4 0 4) (-2 8 -1 8) (-1 2 1 2) (-1 6 0 6) (0 0 5 0) (0 5 1 5)
            (1 3 2 3) (2 2 3 2) (3 1 4 1) (-2 2 -2 8) (-1 5 -1 6) (0 0 0 1) (0 3 0 5) (0 6 0 7)
            (1 1 1 3) (1 4 1 6) (2 0 2 2) (2 4 2 5) (3 1 3 3) (4 0 4 1) (5 0 5 2) (-1 6 -2 7)
            (0 0 -2 2) (0 1 -1 2) (0 2 -1 3) (0 4 -1 5) (1 2 0 3) (2 0 1 1) (3 2 1 4) (5 1 2 4)
            (5 2 -1 8)))
   (board 400 30
          '((-6 6 0 6) (-4 4 -3 4) (-4 5 -3 5) (-2 3 0 3) (-2 5 0 5) (0 0 6 0) (0 1 1 1)
            (0 2 2 2) (1 4 2 4) (2 1 3 1) (2 3 3 3) (-4 5 -4 6) (-3 4 -3 5) (-2 2 -2 3)
            (-2 4 -2 5) (0 3 0 4) (1 0 1 1) (1 3 1 4) (2 0 2 1) (3 1 3 2) (-1 3 -3 5) (0 0 -6 6)
            (0 1 -2 3) (0 4 -2 6) (1 1 0 2) (1 2 0 3) (1 4 0 5) (3 1 1 3) (5 0 2 3) (6 0 0 6)))
   (board 150 260
          '((0 0 9 0) (0 2 1 2) (0 3 1 3) (0 4 9 4) (1 1 3 1) (2 2 5 2) (6 2 8 2) (6 3 7 3)
            (8 1 9 1) (0 0 0 4) (2 3 2 4) (3 1 3 2) (4 0 4 1) (4 2 4 3) (5 1 5 2) (6 1 6 2)
            (7 0 7 2) (8 1 8 4) (9 0 9 4) (2 0 1 1) (2 1 1 2) (2 2 1 3) (4 1 2 3) (4 3 3 4)
            (6 0 5 1) (6 1 5 2) (6 2 4 4) (6 3 5 4) (8 2 7 3)))
   (board 210 430
          '((-4 4 7 4) (-1 1 0 1) (0 0 7 0) (0 3 2 3) (1 1 2 1) (1 2 4 2) (3 3 4 3) (5 1 6 1)
            (5 2 7 2) (5 3 6 3) (-1 3 -1 4) (0 1 0 3) (2 0 2 1) (2 2 2 3) (3 1 3 3) (5 0 5 1)
            (6 1 6 2) (7 0 7 4) (0 0 -4 4) (0 1 -3 4) (1 1 -1 3) (2 1 1 2) (2 3 1 4) (4 0 3 1)
            (5 1 4 2) (5 2 3 4) (6 2 5 3) (6 3 5 4)))))
;figure 6
(define (image f radius n)
  (for/list ([j (in-range (+ n 1))])
    (f (make-polar radius (/ (* 2 pi j) n)))))
(define ((series exponent* k) z)
  (* k (apply + (map (lambda (e) (/ (expt z e) e)) exponent*))))
(define (circles f radius* x y w h)
  (apply canvas x y w h w
         (map (lambda (radius)
                (path (image f radius (if (= radius 1) 2400 240))
                      #:attr* '((stroke-width "1.2"))))
              radius*)))
(define fig6a
  (circles (series '(1 2 6 24 120 720) 150) '(1/2 3/4 7/8 1) -170 -270 440 540))
(define fig6b
  (circles (series '(1 2 4 8 16 32 64 128 256) 140)
           (map (lambda (j) (/ j 8)) (between 1 8)) -215 -255 520 510))
;figure 7, consecutive values are joined alternately by lines and arcs
(define fig7
  (let* ((k 18)
         (v* (map (lambda (n) (radix -2 n)) (between 0 31)))
         (joint
          (lambda (a b n)
            (define y 150)
            (define-values (x0 x1) (values (* k a) (* k b)))
            (define rx (abs (/ (- x1 x0) 2)))
            (define ry (* rx (if (> rx 100) 0.55 0.75)))
            (if (odd? n)
                ;values go down after 1, 3, ... by an arc above, go up by an arc below
                `(path ((d ,(format "M~a ~aA~a ~a 0 0 0 ~a ~a" (num x0) y (num rx) (num ry)
                                    (num x1) y))))
                `(path ((d ,(format "M~a ~aL~a ~a" (num x0) y (num x1) y))))))))
    (canvas -200 30 600 230 600
            `(g () . ,(for/list ([a (take v* 31)] [b (take (cdr v*) 31)] [n (in-naturals)])
                        (joint a b n)))
            `(path ((d ,(format "M~a 150C~a 80 120 45 -20 40" (* k 11) (* k 10)))))
            `(path ((d "M-20 40C-80 38 -140 42 -190 55") (stroke-dasharray "10 8")))
            `(g () . ,(map (lambda (v) (label (make-rectangular (* k v) -163) (~a v) #:size 12))
                           '(-10 -5 0 1 5 10 15 20))))))
;figure 8
(define (c-curve order)
  ;the directions of the segments, in units of 45 degrees
  (let loop ((order order) (d 0))
    (if (= order 0)
        (list d)
        (append (loop (- order 1) (+ d 1)) (loop (- order 1) (- d 1))))))
(define (c-path order size x y)
  ;the curve is drawn with its ends on a vertical line
  (define unit (vector "1 0" "1 -1" "0 -1" "-1 -1" "-1 0" "-1 1" "0 1" "1 1"))
  (define (step d)
    (string-append "l" (vector-ref unit (modulo (+ d 2) 8))))
  (define span (expt 2 (ceiling (/ order 2))))
  (define s (/ size span))
  `(path ((d ,(string-append "M0 0" (string-append* (map step (c-curve order)))))
          (transform ,(format "translate(~a ~a) scale(~a)" x y (exact->inexact s)))
          (stroke-width "1") (vector-effect "non-scaling-stroke"))))
(define fig8
  (canvas 0 0 620 440 620
          `(g ((stroke-width "0.6"))
              ,(c-path 12 200 225 320)
              ,(c-path 13 200 500 320))))
;figure 9, the algorithm of item 177
(define (octant R)
  (let loop ((F 0) (Y 0) (X R) (result '()))
    (define r^ (cons (cons X Y) result))
    (cond ((< Y (- X 1))
           (let* ((F (+ F (* 2 Y) 1)) (Y (+ Y 1)))
             (if (>= F X)
                 (loop (+ F (* -2 X) 1) Y (- X 1) r^)
                 (loop F Y X r^))))
          (else (reverse r^)))))
(define (circle-points R)
  (define one (octant R))
  (define two (map (lambda (p) (cons (cdr p) (car p))) (reverse one)))
  (define quadrant
    (map (lambda (p) (make-rectangular (car p) (cdr p))) (append one two)))
  (remove-adjacent
   (append quadrant
           (map (lambda (z) (* z +i)) quadrant)
           (map (lambda (z) (* z -1)) quadrant)
           (map (lambda (z) (* z -i)) quadrant))))
;drop repeated points and the inner points of straight runs
(define (remove-adjacent z*)
  (define a* (reverse (foldl (lambda (z r) (if (and (pair? r) (= z (car r))) r (cons z r)))
                             '() z*)))
  (reverse
   (foldl (lambda (z r)
            (if (and (pair? r) (pair? (cdr r))
                     (let ((u (- (car r) (cadr r))) (v (- z (car r))))
                       (define w (* v (conjugate u)))
                       (and (= 0 (imag-part w)) (> (real-part w) 0))))
                (cons z (cdr r))
                (cons z r)))
          '() a*)))
(define fig9
  (let ((k 5))
    (apply canvas -290 -575 580 580 560
           (map (lambda (R)
                  (path (map (lambda (z) (* k (+ z (* R +i)))) (circle-points R))
                        #:attr* '((stroke-width "1.6"))))
                (between 1 57)))))
