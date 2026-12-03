#lang racket


(define forest
  (for/vector ([line (call-with-input-file "input.txt" port->lines)])
    (for/vector ([c line]) (equal? c #\#))))


(define (check-square forest start-x start-y dx dy)
  (define width (vector-length (vector-ref forest start-y)))
  (define height (vector-length forest))
  (and (<= 0 (- start-x dy) (+ start-x dx) (- width 1))
       (<= (+ start-y dy dx) (- height 1))
       (vector-ref (vector-ref forest (+ start-y dy)) (+ start-x dx))
       (vector-ref (vector-ref forest (+ start-y dx)) (- start-x dy))
       (vector-ref (vector-ref forest (+ start-y dy dx)) (+ start-x dx (- dy)))))


(define (count-squares-single forest start-x start-y rotate?)
  (define max-dx (- (vector-length (vector-ref forest start-y)) start-x))
  (define max-dy (if rotate? (- (vector-length forest) start-y) 1))
  (for*/sum ([dx (in-range 1 max-dx)]
             [dy (in-range 0 max-dy)])
    (if (check-square forest start-x start-y dx dy) 1 0)))


(define (count-squares forest rotate?)
  (for*/sum ([start-y (in-range (vector-length forest))]
             [start-x (in-range (vector-length (vector-ref forest start-y)))]
             #:when (vector-ref (vector-ref forest start-y) start-x))
    (count-squares-single forest start-x start-y rotate?)))


(define (part1 forest) (count-squares forest #f))
(define (part2 forest) (count-squares forest #t))


(displayln (part1 forest))
(displayln (part2 forest))
