(use-modules (srfi srfi-1) (srfi srfi-69) (rnrs sorting) (ice-9 textual-ports) (ice-9 format))

(define (read-input)
  (string->list (get-line (current-input-port))))


(define +chr->idx-alist+
  '((#\r . 0)
    (#\o . 1)
    (#\y . 2)
    (#\g . 3)
    (#\b . 4)
    (#\v . 5)))

(define (chr-dist a b)
  (let* ([ia (assoc-ref +chr->idx-alist+ a)]
         [ib (assoc-ref +chr->idx-alist+ b)]
         [dst (modulo (- ib ia) 6)])
    (if (eq? dst 0) 6 dst)))

(define (part1 input)
  (let next ([cur #\r]
             [sum 0]
             [rest input])
    (if (null? rest)
        sum
        (next (car rest) (+ sum (chr-dist cur (car rest))) (cdr rest)))))


(define (occurences input)
  (let next ([lst input]
             [ht (make-hash-table)])
    (if (null? lst)
        ht
        (begin
          (hash-table-update!/default ht (car lst) 1+ 0)
          (next (cdr lst) ht)))))

(define (cdr> a b)
  (> (cdr a) (cdr b)))

(define (best-letter for ht)
  (caar
   (list-sort
    cdr>
    (map
     (λ (x)
       (if (eq? (hash-table-ref/default ht x 0) 0)
           (cons x -1)
           (cons x (chr-dist for x))))
     '(#\r #\o #\y #\g #\b #\v)))))


(define (part2 input)
  (let ([occur (occurences input)]
        [len (length input)])
    (let next ([cur #\r]
               [sum 0]
               [left len])
      (if (eq? left 0)
          sum
          (let ([best (best-letter cur occur)])
            (hash-table-update! occur best 1-)
            (next best (+ sum (chr-dist cur best)) (1- left)))))))


(let ([input (read-input)])
  (format #t "Part 1: ~a~%" (part1 input))
  (format #t "Part 2: ~a~%" (part2 input)))
