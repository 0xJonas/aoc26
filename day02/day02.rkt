#lang racket


(define (parse input)
  (for/list ([c input])
    (case c
      [(#\r) 0]
      [(#\o) 1]
      [(#\y) 2]
      [(#\g) 3]
      [(#\b) 4]
      [(#\v) 5])))


(define program
  (parse (string-trim (call-with-input-file "input.txt" port->string))))


(define (part1 program)
  (let lp ([waypoint 0]
           [dist 0]
           [program program])
    (if (empty? program)
        dist
        (let* ([new-waypoint (car program)]
               [dist-step (if (= waypoint new-waypoint)
                              6
                              (remainder (+ new-waypoint 6 (- waypoint)) 6))])
          (lp new-waypoint (+ dist dist-step) (cdr program))))))


(define (part2 program)
  (define histogram
    (vector->list
     (for/fold ([histogram (make-vector 6 0)])
               ([p program])
       (vector-set/copy histogram p (+ 1 (vector-ref histogram p))))))

  (let lp ([dist (* 6 (car histogram))]
           [h (reverse (cdr histogram))]
           [prev-waypoint 6]
           [current-index 5])
    (cond
      [(empty? h) dist]
      [(zero? (car h)) (lp dist (cdr h) prev-waypoint (- current-index 1))]
      [else (lp (+ dist
                   (* 6 (- (car h) 1))
                   (- 6 (- prev-waypoint current-index)))
                (cdr h) current-index (- current-index 1))])))


(displayln (part1 program))
(displayln (part2 program))
