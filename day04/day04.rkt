#lang racket


(define barcodes (call-with-input-file "input.txt" port->lines))


(define (min-instructions code)
  (define (check-length n)
    (let lp ([fixed (make-vector n #\?)]
             [start 0])
      (if (<= (string-length code) start)
          #t
          (let ([section (substring code start (min (string-length code) (+ start n)))])
            (if (for/and ([f fixed] [c section]) (or (eq? f #\?) (eq? c #\?) (eq? f c)))
                (lp (for/vector ([f fixed] [c section]) (if (eq? c #\?) f c)) (+ start n))
                #f)))))

  (findf check-length (build-list (string-length code) add1)))


(define (part1 barcodes)
  (for/sum ([code barcodes])
    (min-instructions code)))


(define (part2 barcodes)
  (min-instructions (apply string-append barcodes)))


(displayln (part1 barcodes))
(displayln (part2 barcodes))
