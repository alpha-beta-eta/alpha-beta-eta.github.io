#lang racket
(provide (all-defined-out))
(require SMathML)
(define dark-red "#8b1a1a")
(define arrow-head-red
  (Marker
   #:attr*
   `((id "arrow-head-red")
     (viewbox "0 0 10 10")
     (refX "5")
     (refY "5")
     (markerWidth "6")
     (markerHeight "6")
     (orient "auto-start-reverse"))
   (Path #:attr* `((d "M 0 2 L 6 5 L 0 8 z") (fill ,dark-red) (stroke ,dark-red)))))
(define (diagram width height . svg*)
  (keyword-apply
   Svg
   '(#:attr*)
   `(((width ,(n2s width))
      (height ,(n2s height))
      (stroke "black")
      (style "display: block; margin: auto;")))
   (Defs arrow-head arrow-head-red)
   svg*))
(define (:math x y #:w [w 60] #:h [h 30] #:color [color #f] . x*)
  `(foreignObject ((x ,(n2s (- x (/ w 2))))
                   (y ,(n2s (- y (/ h 2))))
                   (width ,(n2s w))
                   (height ,(n2s h)))
                  (div ((style ,(string-append
                                 "display: flex; align-items: center; height: 100%; "
                                 "white-space: nowrap; justify-content: center"
                                 (if color (string-append "; color: " color) ""))))
                       . ,x*)))
(define (normal u)
  (vec (- (vec-y u)) (vec-x u)))
(define (colorize x color)
  (if color
      (set-attr* x 'stroke color 'marker-end "url(#arrow-head-red)")
      x))
(define (:edge from to #:gap [gap 18] #:start-gap [start-gap gap] #:end-gap [end-gap gap]
               #:shift [shift 0] #:dash? [dash? #f] #:color [color #f])
  (define u (vec-normalize (pt- to from)))
  (define s (vec* shift (normal u)))
  (define line
    (:arrow (pt+ (pt+ from s) (vec* start-gap u))
            (pt+ (pt+ to s) (vec* (- end-gap) u))))
  (colorize (if dash? (set-attr* line 'stroke-dasharray "4 3") line) color))
(define (:2cell from to #:color [color #f])
  (define u (vec-normalize (pt- to from)))
  (define n (normal u))
  (define end (pt+ to (vec* -3 u)))
  (define (shifted p k) (pt+ p (vec* k n)))
  (define (side k) (:line (shifted from k) (shifted end k)))
  (define tip1 (pt+ (shifted to 5) (vec* -6 u)))
  (define tip2 (pt+ (shifted to -5) (vec* -6 u)))
  (define g
    (G (side 1.5)
       (side -1.5)
       `(polyline ((points ,(format "~a,~a ~a,~a ~a,~a"
                                    (n2s (pt-x tip1)) (n2s (pt-y tip1))
                                    (n2s (pt-x to)) (n2s (pt-y to))
                                    (n2s (pt-x tip2)) (n2s (pt-y tip2))))
                   (fill "none")))))
  (if color (set-attr* g 'stroke color) g))
(define (:path #:color [color #f] . p*)
  (colorize
   `(polyline ((points ,(string-join
                         (map (lambda (p) (format "~a,~a" (n2s (pt-x p)) (n2s (pt-y p)))) p*)))
               (fill "none")
               (marker-end "url(#arrow-head)")))
   color))
