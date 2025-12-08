(use-modules (srfi srfi-1) (srfi srfi-26) (srfi srfi-69)
             (ice-9 textual-ports) (ice-9 format)
             (ice-9 pretty-print) (ice-9 arrays))

(define (read-input)
  (let ([line (get-line (current-input-port))])
    (if (eof-object? line)
        '()
        (cons (map string->number (string-split line #\,))
              (read-input)))))

(define (all-unordered-pairs lst)
  (let next ([out '()]
             [a lst]
             [b (cdr lst)])
    (cond
     [(null? a) out]
     [(null? b) (next out (cdr a) (if (null? (cdr a)) '() (cddr a)))]
     [else
      (next (cons (list (car a)
                        (car b))
                  out)
            a (cdr b))])))


(define (distance pair)
  (let ([a (car pair)]
        [b (cadr pair)])
    (+ (expt (- (car a)   (car b))   2)
       (expt (- (cadr a)  (cadr b))  2)
       (expt (- (caddr a) (caddr b)) 2))))

(define (distance< . pairs)
  (apply < (map distance pairs)))


(define (color-circuit colors-ht counts-ht old new)
  (hash-table-walk
   colors-ht
   (lambda (k v)
     (if (equal? v old)
         (begin
           (hash-table-set! colors-ht k new)
           (hash-table-update! counts-ht new 1+)
           (hash-table-update! counts-ht old 1-))))))

(define (connect-boxes colors-ht counts-ht pair)
  (let ([l (hash-table-ref colors-ht (car pair))]
        [r (hash-table-ref colors-ht (cadr pair))])
    (if (not (equal? l r))
        (color-circuit colors-ht counts-ht l r))))

(define (tally-colors counts-ht)
  (map cdr (hash-table->alist counts-ht)))

(define (solve-parts input)
  (let* ([pairs (sort (all-unordered-pairs input) distance<)]
         [colors-ht (make-hash-table)]
         [counts-ht (make-hash-table)]
         [n-boxes (length input)])
    (for-each (lambda (i k)
                (hash-table-set! colors-ht k i)
                (hash-table-set! counts-ht i 1))
              (iota (length input))
              input)

    (for-each (lambda (pair) (connect-boxes colors-ht counts-ht pair)) (take pairs n-boxes))

    (format #t "Part 1: ~a~%" (apply * (take (sort (hash-table-values counts-ht) >) 3)))

    (let next ([prev '()]
               [rest (drop pairs n-boxes)])
      (if (equal? (list n-boxes 0) (sort (delete-duplicates (hash-table-values counts-ht)) >))
          (format #t "Part 2: ~a~%" (* (caar prev) (caadr prev)))
          (begin
            (connect-boxes colors-ht counts-ht (car rest))
            (next (car rest) (cdr rest)))))))

(solve-parts (read-input))
