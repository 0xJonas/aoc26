#lang racket

(require racket/hash)


(struct room (rec mun w h))


(define (parse-room block)
  (define letter (string-ref block 6))
  (define maps (cdr (string-split block "\n\n")))
  (define w (string-find (first maps) "\n"))
  (define rec (for/vector ([c (first maps)] #:when (not (eq? c #\newline))) c))
  (define mun (for/vector ([c (second maps)] #:when (not (eq? c #\newline))) (eq? c #\#)))
  (define h (/ (vector-length rec) w))
  (cons letter (room rec mun w h)))


(define rooms
  (let ([input (call-with-input-file "input.txt" port->string)])
    (make-hasheq
     (for/list ([block (string-split input "\n\n\n")])
       (parse-room block)))))


(define (find-room-traversals-mun room)
  (define walls (room-mun room))
  (define w (room-w room))
  (define h (room-h room))
  (define exits
    (append
     (for/list ([idx (in-range 0 w)] #:when (not (vector-ref walls idx))) idx)
     (for/list ([idx (in-range 0 (vector-length walls) w)] #:when (not (vector-ref walls idx))) idx)
     (for/list ([idx (in-range (* (- h 1) w) (vector-length walls))] #:when (not (vector-ref walls idx))) idx)
     (for/list ([idx (in-range (- w 1) (vector-length walls) w)] #:when (not (vector-ref walls idx))) idx)))

  (define (get-neighbors idx)
    (define-values (y x) (quotient/remainder idx w))
    (filter (lambda (idx) (and idx (not (vector-ref walls idx))))
            (list (and (> x 0) (- idx 1))
                  (and (< x (- w 1)) (+ idx 1))
                  (and (> y 0) (- idx w))
                  (and (< y (- h 1)) (+ idx w)))))

  (define (traversals-from start)
    (define dist (make-vector (* w h) #f))
    (vector-set! dist start 0)

    (let lp ([queue (list start)])
      (if (empty? queue)
          (for/list ([e exits] #:when (and (not (eq? e start)) (vector-ref dist e)))
            (list start e (vector-ref dist e)))
          (let* ([current (car queue)]
                 [current-dist (vector-ref dist current)]
                 [neighbors (get-neighbors current)]
                 [larger-neighbors
                  (for/list ([n neighbors]
                             #:when (or (not (vector-ref dist n)) (> (vector-ref dist n) (+ current-dist 1))))
                    n)])
            (for ([n larger-neighbors]) (vector-set! dist n (+ current-dist 1)))
            (lp (append (cdr queue) larger-neighbors))))))

  (apply append (map traversals-from exits)))


(define (edge-for-endpoint cur-idx w h)
  (cond
    [(< cur-idx w) 'top]
    [(zero? (remainder cur-idx w)) 'left]
    [(>= cur-idx (- (* w h) w)) 'bottom]
    [(= (remainder cur-idx w) (- w 1)) 'right]
    [else #f]))


(define (find-room-traversals-rec room cur-traversals expansion)
  (define cells (room-rec room))
  (define base-w (room-w room))
  (define cur-w (expt base-w (+ expansion 1)))
  (define base-h (room-h room))
  (define cur-h (expt base-h (+ expansion 1)))

  (define (traversals-from-edge r edge)
    (for/list ([t (hash-ref cur-traversals r)] #:when (eq? (edge-for-endpoint (first t) cur-w cur-h) edge)) t))

  (define (expand cell cell-idx)
    (define-values (cy cx) (quotient/remainder cell base-w))
    (define-values (y x) (quotient/remainder cell-idx cur-w))
    (+ (* (+ (* cy cur-h) y) cur-w base-w) (* cx cur-w) x))

  (define exits
    (append
     (for*/list ([x (in-range 0 base-w)]
                 [t (traversals-from-edge (vector-ref cells x) 'top)])
       (cons x (first t)))
     (for*/list ([y (in-range 0 base-h)]
                 [t (traversals-from-edge (vector-ref cells (* y base-w)) 'left)])
       (cons (* y base-w) (first t)))
     (for*/list ([x (in-range 0 base-w)]
                 [t (traversals-from-edge (vector-ref cells (+ x (* (- base-w 1) base-w))) 'bottom)])
       (cons (+ (* (- base-w 1) base-w) x) (first t)))
     (for*/list ([y (in-range 0 base-h)]
                 [t (traversals-from-edge (vector-ref cells (+ (* y base-w) base-w -1)) 'right)])
       (cons (+ base-w -1 (* y base-w)) (first t)))))

  ; ptraversal: traversal without source (source is implied from context)
  ; ((cell . cell-idx) . dist)
  (define (ptraversals-from pos)
    (define cell (car pos))
    (define cell-idx (cdr pos))
    (for/list ([t (hash-ref cur-traversals (vector-ref cells cell))] #:when (= (first t) cell-idx))
      (cons (cons cell (second t)) (third t))))

  (define (next-ptraversals trav)
    (define cell (caar trav))
    (define-values (cy cx) (quotient/remainder cell base-w))
    (define cell-idx (cdar trav))
    (define edge (edge-for-endpoint cell-idx cur-w cur-h))
    (define-values (next-cell next-cell-idx)
      (case edge
        [(top) (values (and (> cy 0) (- cell base-w)) (+ cell-idx (* (- cur-w 1) cur-w)))]
        [(left) (values (and (> cx 0) (- cell 1)) (+ cell-idx (- cur-w 1)))]
        [(bottom) (values (and (< cy (- base-h 1)) (+ cell base-w)) (- cell-idx (* (- cur-w 1) cur-w)))]
        [(right) (values (and (< cx (- base-w 1)) (+ cell 1)) (- cell-idx (- cur-w 1)))]))
    (if next-cell
        (let ([traversals (ptraversals-from (cons next-cell next-cell-idx))])
          (for/list ([t traversals])
            (cons (car t) (+ (cdr trav) 1 (cdr t)))))
        '()))

  (define (all-traversals-from from-pos)
    (define from (expand (car from-pos) (cdr from-pos)))
    (let lp ([frontier (ptraversals-from from-pos)]
             [ptraversals (hash from-pos 0)])
      (if (empty? frontier)
          (for/list ([(pos dist) ptraversals]
                     #:when (and (edge-for-endpoint (expand (car pos) (cdr pos)) (* cur-w base-w) (* cur-h base-h))
                                 (not (equal? pos from-pos))))
            (list from (expand (car pos) (cdr pos)) dist))
          (let* ([next (next-ptraversals (car frontier))]
                 [improvements
                  (for/list ([n next] #:when (or (not (hash-has-key? ptraversals (car n)))
                                                 (> (cdr (hash-ref ptraversals (car n))) (cdr n))))
                    n)])
            (lp (append (cdr frontier) improvements) (hash-union ptraversals (make-hash improvements) #:combine (lambda (_ v) v)))))))

  (remove-duplicates (apply append (map all-traversals-from exits))))


(define traversals (make-hasheq (for/list ([(id r) rooms])
                                  (cons id (find-room-traversals-mun r)))))


(define traversals-expanded
  (for/fold ([traversals traversals]) ([expansion (in-range 0 9)])
    (make-hasheq (for/list ([(id r) rooms]) (cons id (find-room-traversals-rec r traversals expansion))))))


(define (part1)
  (define T-traversals (hash-ref traversals-expanded #\T))
  (define room-T (hash-ref rooms #\T))
  (define w-final (expt (room-w room-T) 10))
  (define h-final (expt (room-h room-T) 10))
  (apply min (filter-map (lambda (t) (and (eq? (edge-for-endpoint (first t) w-final h-final) 'left)
                                          (eq? (edge-for-endpoint (second t) w-final h-final) 'right)
                                          (third t)))
                         T-traversals)))


(displayln (part1))
