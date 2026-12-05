#lang racket

(require racket/set)


(define (dec->oct n)
  (define-values (q r) (quotient/remainder n 8))
  (if (> q 0)
      (+ (* (dec->oct q) 10) r)
      r))


(define (replace-digits n from to)
  (define-values (q r) (quotient/remainder n 10))
  (define new-digit (if (= r from) to r))
  (if (> q 0)
      (+ (* (replace-digits q from to) 10) new-digit)
      new-digit))


(define (button-fn label)
  (cond
    [(eq? (string-ref label 0) #\*)
     (let ([factor (string->number (substring label 1))])
       (lambda (n) (* n factor)))]
    [(eq? (string-ref label 0) #\/)
     (let ([factor (string->number (substring label 1))])
       (lambda (n) (exact-truncate (/ n factor))))]
    [(and (= (string-length label) 4) (equal? (substring label 1 3) "->"))
     (let ([from (string->number (substring label 0 1))]
           [to (string->number (substring label 3 4))])
       (lambda (n) (replace-digits n from to)))]
    [(equal? label "bksp") (lambda (n) (exact-truncate (/ n 10)))]
    [(equal? label "oct") dec->oct]
    [else
     (let ([digit (string->number label)])
       (lambda (n) (+ (* n 10) digit)))]))


(define (apply-buttons numbers buttons presses)
  (define new-numbers
    (remove-duplicates (for*/list ([n numbers] [fn buttons]) (fn n))))
  (if (> presses 1)
      (apply-buttons new-numbers buttons (- presses 1))
      new-numbers))


(define (parse-buttons str)
  (for/list ([b (string-split str)])
    (button-fn (substring b 1 (- (string-length b) 1)))))


(define buttons (parse-buttons (call-with-input-file "input.txt" port->string)))


(define (part1 buttons) (apply + (apply-buttons (list 0) buttons 3)))


(define (part2 buttons)
  (let lp ([complete (set)]
           [queue (set 0)])
    (if (set-empty? queue)
        (apply + (set->list complete))
        (let ([new-numbers (for/list ([fn buttons]) (fn (set-first queue)))]
              [valid-new-number? (lambda (n) (not (or (>= n 10000) (set-member? complete n) (set-member? queue n))))])
          (lp (set-add complete (set-first queue))
              (set-union (for/set ([n new-numbers] #:when (valid-new-number? n)) n)
                         (set-rest queue)))))))


(displayln (part1 buttons))
(displayln (part2 buttons))
