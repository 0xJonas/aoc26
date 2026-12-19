#lang racket


(define is-at-regexp #rx"^([A-Z]+) is at ([0-9]+),([0-9]+)")
(define is-from-regexp #rx"^([A-Z]+) is ([-+][0-9]+),([-+][0-9]+) from ([A-Z]+)")
(define is-between-regexp #rx"^([A-Z]+) is between ([A-Z]+) and ([A-Z]+)")


(define (parse-instruction line)
  (or
   (let ([res (regexp-match is-at-regexp line)])
     (and res
          (let ([target (string->symbol (second res))]
                [x (string->number (third res))]
                [y (string->number (fourth res))])
            (cons (cons x y) (list (list* target 1 1))))))
   (let ([res (regexp-match is-from-regexp line)])
     (and res
          (let ([target (string->symbol (second res))]
                [dx (string->number (third res))]
                [dy (string->number (fourth res))]
                [source (string->symbol (fifth res))])
            (cons (cons dx dy)
                  (sort
                   (list (list* target 1 1) (list* source -1 -1))
                   symbol<? #:key car)))))
   (let ([res (regexp-match is-between-regexp line)])
     (and res
          (let ([target (string->symbol (second res))]
                [a (string->symbol (third res))]
                [b (string->symbol (fourth res))])
            (cons '(0 . 0)
                  (sort
                   (list (list* target -1 -1) (list* a 1/2 1/2) (list* b 1/2 1/2))
                   symbol<? #:key car)))))))


(define equations (map parse-instruction (call-with-input-file "input.txt" port->lines)))


(define (pair+ . pairs) (cons (apply + (map car pairs)) (apply + (map cdr pairs))))
(define (pair- . pairs) (cons (apply - (map car pairs)) (apply - (map cdr pairs))))
(define (pair* . pairs) (cons (apply * (map car pairs)) (apply * (map cdr pairs))))
(define (pair/ . pairs) (cons (apply / (map car pairs)) (apply / (map cdr pairs))))


(define (subtract-equations eq1 eq2 factor)
  (define sum (pair- (car eq1) (pair* factor (car eq2))))
  (define terms-1 (cdr eq1))
  (define terms-2 (cdr eq2))
  (define common-terms
    (for*/list ([t1 terms-1] [t2 terms-2] #:when (eq? (car t1) (car t2)))
      (cons (car t1) (pair- (cdr t1) (pair* factor (cdr t2))))))
  (define only-1
    (for/list ([t1 terms-1]
               #:when (not (memf (lambda (tc) (eq? (car t1) (car tc))) common-terms)))
      t1))
  (define only-2
    (for/list ([t2 terms-2]
               #:when (not (memf (lambda (tc) (eq? (car t2) (car tc))) common-terms)))
      (cons (car t2) (pair* (pair- (cdr t2)) factor))))
  (cons sum
        (filter
         (lambda (term) (not (and (zero? (cadr term)) (zero? (cddr term)))))
         (sort (append common-terms only-1 only-2)
               symbol<? #:key car))))


(define (solve1 equations)
  (define sorted (sort equations symbol<? #:key caadr))
  (define base (first sorted))
  (define partial
    (for/list ([eq (cdr sorted)])
      (if (eq? (caadr eq) (caadr base))
          (let ([factor (pair/ (cdadr eq) (cdadr base))])
            (subtract-equations eq base factor))
          eq)))

  (if (empty? (cdr partial))
      (cons base partial)
      (cons base (solve1 partial))))


(define (solve2 equations)
  (define (solve-single eq known)
    (define lhs (car eq))
    (define factor (cdadr eq))
    (define values (for/list ([term (cddr eq)]) (hash-ref known (car term) #f)))
    (and (for/and ([v values]) v)
         (let ([rhs (for/fold
                     ([sum '(0 . 0)]) ([v values] [term (cddr eq)])
                      (pair+ sum (pair* (cdr term) v)))])
           (pair/ (pair- lhs rhs) factor))))

  (define rev-equations (reverse equations))

  (let lp ([rev-equations rev-equations]
           [solution (hasheq)])
    (if (empty? rev-equations)
        solution
        (let* ([eq (first rev-equations)]
               [name (caadr eq)]
               [value (solve-single eq solution)])
          (lp (cdr rev-equations)
              (if value
                  (hash-set solution name value)
                  solution))))))


(define locations (solve2 (solve1 equations)))


(define (part1 locations)
  (define loc (hash-ref locations 'SHOVEL))
  (format "~a,~a" (car loc) (cdr loc)))


(define (part2 locations)
  (define loc (hash-ref locations 'X))
  (format "~a,~a" (car loc) (cdr loc)))


(displayln (part1 locations))
(displayln (part2 locations))
