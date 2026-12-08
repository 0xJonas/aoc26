#lang racket


(define-values (pw-seed pw-start pw-length)
  (let ([lines (call-with-input-file "input.txt" port->lines)])
    (values (substring (first lines) 6)
            (- (string->number (substring (second lines) 16)) 1)
            (string->number (substring (third lines) 17)))))


(define (char-at-index pw-seed idx)
  (define seed-len (string-length pw-seed))
  (if (< idx seed-len)
      (string-ref pw-seed idx)
      (let* ([step (inexact->exact
                    (ceiling (/ (- (sqrt (+ 1 (* 8 (- idx seed-len -1)))) 1) 2)))]
             [length-at-step (+ (* (/ step 2) (+ step 1)) seed-len)]
             [new-idx (+ (- length-at-step idx 1) (- step 1))])
        (char-at-index pw-seed new-idx))))


(define (part1 pw-seed pw-start pw-length)
  (list->string (for/list ([idx (in-range pw-start (+ pw-start pw-length))])
                  (char-at-index pw-seed idx))))


(define (part2 pw-seed pw-start pw-length)
  (list->string (for/list ([idx (in-range pw-start (+ pw-start pw-length))])
                  (char-at-index pw-seed (+ idx 100000000000000)))))


(displayln (part1 pw-seed pw-start pw-length))
(displayln (part2 pw-seed pw-start pw-length))
