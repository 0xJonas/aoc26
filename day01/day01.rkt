#lang racket


(define ids (map string->number (call-with-input-file "input.txt" port->lines)))


(define (sorted-histogram ids less-than)
  (define ids-histogram
    (for/fold ([histogram (make-immutable-hash)]) ([id ids])
      (hash-set histogram id (+ 1 (hash-ref histogram id 0)))))
  (sort (hash->list ids-histogram) less-than #:key cdr))


(define (part1 ids)
  (apply * (map car (take (sorted-histogram ids >) 3))))


(define (part2 ids)
  (apply * (map car (take (sorted-histogram ids <) 3))))


(displayln (part1 ids))
(displayln (part2 ids))
