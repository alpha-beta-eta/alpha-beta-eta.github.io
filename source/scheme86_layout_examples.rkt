#lang racket
(provide (all-defined-out))
(require "scheme86_layout.rkt" (only-in SMathML emitXml replace?))
;an upright DIP package with n pins, pin 1 at the origin
(define (upright-dip n)
  (define half (/ n 2))
  (make-structure
   'upright-dip
   (lambda ()
     (add-component! 'outline (box (make-point 50 (- 50 (* 100 half))) 200 (* 100 half)))
     (for ((i (in-range 1 (+ n 1))))
       (define left? (<= i half))
       (define y (* -100 (if left? (- i 1) (- n i))))
       (add-component! (string->symbol (format "pin~a" i))
                       (plated-hole (make-point (if left? 0 300) y)))
       (add-component! (string->symbol (format "label~a" i))
                       (label (make-point (if left? 75 225) y) (number->string i)))))))
;with a bypass capacitor between power (the last pin) and ground (the last pin on the left)
(define (bypassed-ud n)
  (define ground (* -100 (- (/ n 2) 1)))
  (make-structure
   'bypassed-ud
   (lambda ()
     (add-component! 'chip ((upright-dip n) (make-point 0 0)))
     (add-component! 'c- (plated-hole (make-point 100 120)))
     (add-component! 'c+ (plated-hole (make-point 200 120)))
     (add-component! 'power
       (component-connect (@ (c+)) (make-point 300 120) (make-point 300 0)))
     (add-component! 'ground
       (solder-connect (@ (c-)) (make-point 100 ground) (make-point 0 ground))))))
;the example of the memo, word for word; only the package is abstracted
(define (make-two-chips bypassed-ud-24)
  (define-structure two-chips
    ;; Place first chip, call it U001
    (add-component! 'U001
      (bypassed-ud-24 (make-point 0 0)))
    ;; Place U002 one chip spacing on the right of U001
    (add-component! 'U002
      (bypassed-ud-24 (+point (@ (U001 chip pin20))
                      (make-point *chip-spacing* 0))))
    ;; Ground certain pins
    (add-component! 'ground-pins
      ;; Ground things on the solder side of the board. PIN10 is chip ground
      (all-of (solder-connect (@ (U001 chip pin8))
                              (@ (U001 chip pin10)))
      (solder-connect (@ (U002 chip pin11))
                              (@ (U002 chip pin10)))))
    ;; Route pin 13 to top of the chip, on component side
    (add-component! 'enable
      ;; Notice use of Scheme language features
      (let ((from (@ (U001 chip pin13)))
    (end (@ (U001 chip pin20))))
        ;; We clear the pin itself by 1 minimum clearance in the X-direction
        (component-connect from (pad-clear 1 0 from)
                   (pad-clear 1 1 end))))
    ;; End DEFINE-STRUCTURE
    )
  two-chips)
(define two-chips-24 (make-two-chips (bypassed-ud 24)))
(define two-chips-20 (make-two-chips (bypassed-ud 20)))
;our own example: a row of chips sharing a bus, made by iteration
(define (chip-row count)
  (define chip (bypassed-ud 20))
  (define pitch 500)
  (make-structure
   'chip-row
   (lambda ()
     (for ((k (in-range count)))
       (add-component! (string->symbol (format "U~a" k)) (chip (make-point (* k pitch) 0))))
     (for ((i (in-range 9)))
       (define y (- (* -100 i) 50))
       (add-component! (string->symbol (format "bus~a" i))
         (apply all-of
                (component-connect (make-point -100 y) (make-point (+ (* pitch (- count 1)) 400) y))
                (for/list ((k (in-range count)))
                  (component-connect (make-point (* k pitch) (* -100 i))
                                     (make-point (* k pitch) y)))))))))
(define chip-row-8 (chip-row 8))
(module+ main
  (define dir "scheme86_layout_out")
  (make-directory* dir)
  (define (out name structure #:scale [scale 0.5] #:rotate [r 0])
    (define i (structure (make-point 0 0) #:rotate r))
    (parameterize ((replace? #t))
      (emitXml (layout->svg i #:scale scale) (build-path dir (string-append name ".svg"))))
    (with-output-to-file (build-path dir (string-append name ".cif"))
      (lambda () (display (layout->cif i))) #:exists 'replace)
    (printf "~a\n" name)
    (for ((net (in-list (nets i))))
      (printf "  ~a\n" (string-join (map (lambda (p) (string-join (map ~a p) ".")) net)))))
  (out "two_chips_24" two-chips-24)
  (out "two_chips_20" two-chips-20)
  (out "two_chips_20_rotated" two-chips-20 #:rotate 1)
  (out "chip_row" chip-row-8 #:scale 0.3))
(module+ test
  (require rackunit)
  (define here (make-point 0 0))
  (define (position structure path)
    (loc ((structure here) 'inferiors) path))
  ;symbolic locations
  (check-equal? (position two-chips-20 '(U002 chip pin1)) (make-point 500 0))
  (check-equal? (position two-chips-24 '(U002 chip pin1)) (make-point 500 -400))
  ;a structure is instantiated like a primitive: the coordinates follow the rotation
  (define-structure turned
    (add-component! 'a ((bypassed-ud 20) (make-point 10 20) #:rotate 1))
    (add-component! 'b (plated-hole (@ (a chip pin20)))))
  (check-equal? (position turned '(b)) (make-point 10 320))
  ;a name must be defined before it is referred to
  (check-exn #rx"no later" (lambda () (define-structure s (add-component! 'x (plated-hole (@ (later))))) s))
  ;a new definition does not reach the structures already evaluated
  (define-structure cell (add-component! 'p (plated-hole (make-point 1 0))))
  (define (evaluate-user)
    (define-structure user
      (add-component! 'c (cell here))
      (add-component! 'q (plated-hole (@ (c p)))))
    user)
  (define user (evaluate-user))
  (set! cell (make-structure 'cell (lambda () (add-component! 'p (plated-hole (make-point 2 0))))))
  (check-equal? (position user '(q)) (make-point 1 0))
  (check-equal? (position (evaluate-user) '(q)) (make-point 2 0))
  ;every bus wire reaches the same pin of all the chips, and nothing else
  (define bus-nets (nets (chip-row-8 here)))
  (for ((i (in-range 1 10)))
    (define pin (string->symbol (format "pin~a" i)))
    (check-not-false
     (member (for/list ((k (in-range 8))) (list (string->symbol (format "U~a" k)) 'chip pin))
             bus-nets)))
  ;rotation does not change the nets
  (check-equal? (nets (two-chips-20 here)) (nets (two-chips-20 here #:rotate 1))))
