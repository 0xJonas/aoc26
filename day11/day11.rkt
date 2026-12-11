#lang racket


(struct inst (type amt cond cond-amt))


(define add-regexp #rx"acc = acc \\+ (-?[0-9]+)")
(define sub-regexp #rx"acc = (-?[0-9]+) - acc")
(define lt-regex #rx"if acc < (-?[0-9]+)")
(define gt-regex #rx"if acc > (-?[0-9]+)")


(define (parse-instruction line)
  (define type/amt
    (or
     (let ([match (regexp-match add-regexp line)])
       (and match
            (cons 'add (string->number (second match)))))
     (let ([match (regexp-match sub-regexp line)])
       (and match
            (cons 'sub (string->number (second match)))))))

  (define cond/cond-amt
    (or
     (let ([match (regexp-match lt-regex line)])
       (and match
            (cons 'lt (string->number (second match)))))
     (let ([match (regexp-match gt-regex line)])
       (and match
            (cons 'gt (string->number (second match)))))
     (cons #f #f)))

  (inst (car type/amt) (cdr type/amt) (car cond/cond-amt) (cdr cond/cond-amt)))


(define instructions (map parse-instruction (call-with-input-file "input.txt" port->lines)))


(define (check-condition inst acc)
  (if (and (inst-cond inst))
      (case (inst-cond inst)
        [(lt) (< acc (inst-cond-amt inst))]
        [(gt) (> acc (inst-cond-amt inst))])
      #t))


(define (run-instruction inst acc)
  (if (check-condition inst acc)
      (case (inst-type inst)
        [(add) (+ acc (inst-amt inst))]
        [(sub) (- (inst-amt inst)acc)])
      acc))


(define (inverse-instruction inst range)
  (define (inv-single acc)
    (case (inst-type inst)
      [(add) (- acc (inst-amt inst))]
      [(sub) (- (inst-amt inst) acc)]))

  (define a (inv-single (car range)))
  (define b (inv-single (cdr range)))
  (define res-range (cons (min a b) (max a b)))
  (if (inst-cond inst)
      (case (inst-cond inst)
        [(lt) (filter values
                      (list (and (< (car res-range) (inst-cond-amt inst))
                                 (cons (car res-range) (min (cdr res-range) (- (inst-cond-amt inst) 1))))
                            (and (>= (cdr range) (inst-cond-amt inst))
                                 (cons (max (car range) (inst-cond-amt inst)) (cdr range)))))]
        [(gt) (filter values
                      (list (and (> (cdr res-range) (inst-cond-amt inst))
                                 (cons (max (car res-range) (+ (inst-cond-amt inst) 1)) (cdr res-range)))
                            (and (<= (car range) (inst-cond-amt inst))
                                 (cons (car range) (min (cdr range) (inst-cond-amt inst))))))])
      (list res-range)))


(define (merge-ranges ranges)
  (define sorted (sort ranges < #:key car))
  (for/fold ([merged '()]) ([r sorted])
    (if (and (not (empty? merged)) (>= (+ (cdar merged) 1) (car r)))
        (cons (cons (caar merged) (max (cdar merged) (cdr r)))
              (cdr merged))
        (cons r merged))))


(define (part1 instructions)
  (foldl run-instruction 412 instructions))


(define (part2 instructions)
  (define ranges
    (for/fold ([ranges '((2026 . 2026))])
              ([inst (reverse instructions)])
      (let ([new-ranges (apply append (for/list ([r ranges]) (inverse-instruction inst r)))])
        (merge-ranges new-ranges))))

  (for/sum ([r ranges]) (+ (- (cdr r) (car r)) 1)))


(displayln (part1 instructions))
(displayln (part2 instructions))
