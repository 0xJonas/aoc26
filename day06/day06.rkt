#lang racket


(define (parse-connections line connections)
  (define-values (from-str to-str) (apply values (string-split line "-")))
  (define from (string->number from-str))
  (define to (map string->number (string-split to-str ",")))

  (define (add-connection connections from to)
    (define tmp (hash-set connections from (cons to (hash-ref connections from '()))))
    (hash-set tmp to (cons from (hash-ref tmp to '()))))

  (for/fold ([connections connections]) ([t to])
    (add-connection connections from t)))


(define connections (foldl parse-connections (make-immutable-hasheq) (call-with-input-file "input.txt" port->lines)))


(define (construct-grid _connections)
  ; Mutable copy of input
  (define connections (make-hasheq (hash->list _connections)))
  (define side-length (sqrt (hash-count connections)))
  (define grid (make-vector (hash-count connections) #f))

  ; Start with the first corner and put it in the top-left
  (define start (findf (lambda (p) (<= (length (cdr p)) 2)) (hash->list connections)))
  (vector-set! grid 0 (car start))
  (hash-remove! connections (car start))

  ; Arbitrarily set the two neighbors
  (vector-set! grid 1 (cadr start))
  (hash-remove! connections (cadr start))
  (vector-set! grid side-length (caddr start))
  (hash-remove! connections (caddr start))

  (define (value-fits? connections known-neighbors)
    (for/and ([n known-neighbors]) (memq n connections)))

  ; Find the value of a cell based on its neighbors. The value must be possible to deduce at this point.
  (define (find-cell idx)
    (define-values (y x) (quotient/remainder idx side-length))
    (define neighbors
      (filter-map values (list (and (> x 0) (- idx 1))
                               (and (< x (- side-length 1)) (+ idx 1))
                               (and (> y 0) (- idx side-length))
                               (and (< y (- side-length 1)) (+ idx side-length)))))
    (define neighbor-cells (for/list ([n neighbors] #:when (vector-ref grid n)) (vector-ref grid n)))
    (car
     (findf (lambda (p) (value-fits? (cdr p) neighbor-cells)) (hash->list connections))))

  (let ([cell (find-cell (+ side-length 1))])
    (vector-set! grid (+ side-length 1) cell)
    (hash-remove! connections cell))

  ; Iteratively expand grid from the top-left.
  (for ([ring (in-range 2 side-length)])
    ; The order of indices guarantees that the value for each index is deducible.
    (define indices (append (build-list ring (lambda (i) (+ (* i side-length) ring)))
                            (build-list (+ ring 1) (lambda (i) (+ (* ring side-length) i)))))
    (for ([idx indices])
      (define cell (find-cell idx))
      (vector-set! grid idx cell)
      (hash-remove! connections cell)))
  grid)


(define grid (construct-grid connections))


; Does not work for all matrices. Because of this, we solve the transform as two 3x4 matrices,
; instead of a single 6x7.
(define (solve-matrix matrix)
  (define (subtract-row matrix first-row)
    (for/list ([row matrix])
      (let ([factor (/ (car row) (car first-row))])
        (for/list ([e row] [f first-row]) (- e (* f factor))))))

  (if (<= (length matrix) 1)
      (list (/ (cadar matrix) (caar matrix)))
      (let* ([first-row (car matrix)]
             [subtracted (subtract-row (cdr matrix) first-row)]
             [submatrix (map cdr subtracted)]
             [subsolution (solve-matrix submatrix)]
             [s (/ (- (last first-row)
                      (for/sum ([s subsolution] [r (cdr first-row)]) (* s r)))
                   (first first-row))])
        (cons s subsolution))))


(define (find-transform grid)
  (define side-length (sqrt (vector-length grid)))

  (define-values (y1 x1) (quotient/remainder (vector-member 1 grid) side-length))
  (define-values (y2 x2) (quotient/remainder (vector-member 2 grid) side-length))
  (define-values (y3 x3) (quotient/remainder (vector-member 3 grid) side-length))

  (values
   (solve-matrix (list (list x1 y1 1 47)
                       (list x2 y2 1 29)
                       (list x3 y3 1 56)))
   (solve-matrix (list (list x1 y1 1 30)
                       (list x2 y2 1 59)
                       (list x3 y3 1 35)))))


(define (part1 grid)
  (define side-length (sqrt (vector-length grid)))
  (define radius (/ (- side-length 1) 2))
  (vector-ref grid (+ (* radius side-length) radius)))


(define (part2 grid)
  (define-values (x-transform y-transform) (find-transform grid))
  (define side-length (sqrt (vector-length grid)))
  (define idx (vector-member 2026 grid))
  (define-values (y x) (quotient/remainder idx side-length))
  (format "~a,~a"
          (for/sum ([a (list x y 1)] [t x-transform]) (* a t))
          (for/sum ([a (list x y 1)] [t y-transform]) (* a t))))


(displayln (part1 grid))
(displayln (part2 grid))
