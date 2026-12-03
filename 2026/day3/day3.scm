(use-modules (srfi srfi-1) (srfi srfi-26)
             (ice-9 textual-ports) (ice-9 format)
             (ice-9 pretty-print) (ice-9 arrays))

(define (%read-input)
  (let ([line (get-line (current-input-port))])
    (if (eof-object? line)
        '()
        (cons (map (cut char=? <> #\#) (string->list line))
              (%read-input)))))

(define (read-input)
  (list->array 2 (%read-input)))


(define (trees-at-points? input p1 p2 p3 p4)
  (cond
   [(not (apply array-in-bounds? input p1)) #f]
   [(not (apply array-in-bounds? input p2)) #f]
   [(not (apply array-in-bounds? input p3)) #f]
   [(not (apply array-in-bounds? input p4)) #f]
   [(not (apply array-ref input p1)) #f]
   [(not (apply array-ref input p2)) #f]
   [(not (apply array-ref input p3)) #f]
   [(not (apply array-ref input p4)) #f]
   [else #t]))


(define (part1-point-generator height width y x)
  (append-map
   (λ (side)
     (let ([xl x]
           [yu y]
           [xr (+ x side -1)]
           [yd (+ y side -1)])
       (list
        (list
         (list yu xl)
         (list yu xr)
         (list yd xl)
         (list yd xr)))))
   (iota (- width x) 2)))

(define (part2-point-generator height width y x)
  (append-map
   (λ (dy)
     (append-map
      (λ (dx)
        (if (eq? (+ dx dy) 0)
            '()
            (list
             (list
              (list y x)
              (list (+ y dy) (+ x dx))
              (list (+ y dy dx) (+ x dx (- dy)))
              (list (+ y dx) (- x dy))))))
      (iota width 1)))
   (iota height)))


(define (part-common point-generator input)
  (let* ([dims (array-dimensions input)]
         [width (cadr dims)]
         [height (car dims)])
    (fold
     (λ (y prev)
       (+ prev
          (fold
           (λ (x prev)
             (+ prev
                (if (array-ref input y x)
                    (fold
                     (λ (points prev)
                       (+ prev
                          (if (apply trees-at-points? input points) 1 0)))
                     0
                     (point-generator height width y x))
                    0)))
           0
           (iota width))))
     0
     (iota height))))


(define (part1 input)
  (part-common part1-point-generator input))

(define (part2 input)
  (part-common part2-point-generator input))


(let ([input (read-input)])
  (format #t "Part 1: ~a~%" (part1 input))
  (format #t "Part 2: ~a~%" (part2 input)))
