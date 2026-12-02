(use-modules (srfi srfi-1) (srfi srfi-69) (rnrs sorting) (ice-9 textual-ports) (ice-9 format))

(define (read-input)
  (let ([line (get-line (current-input-port))])
    (if (eof-object? line)
        '()
        (cons (string->number line)
              (read-input)))))


(define (cdr> a b)
  (> (cdr a) (cdr b)))

(define (cdr< a b)
  (< (cdr a) (cdr b)))


(define (part-common cmp input)
  (let next ([lst input]
             [ht (make-hash-table)])
    (if (null? lst)
        (apply * (map car (take (list-sort cmp (hash-table->alist ht)) 3)))
        (begin
          (hash-table-update!/default ht (car lst) 1+ 0)
          (next (cdr lst) ht)))))


(define (part1 input)
  (part-common cdr> input))

(define (part2 input)
  (part-common cdr< input))


(let ([input (read-input)])
  (format #t "Part 1: ~a~%" (part1 input))
  (format #t "Part 2: ~a~%" (part2 input)))
