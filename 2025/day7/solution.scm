(use-modules (srfi srfi-1) (srfi srfi-26) (srfi srfi-69)
             (ice-9 textual-ports) (ice-9 format)
             (ice-9 pretty-print) (ice-9 arrays))

(define (%read-input)
  (let ([line (get-line (current-input-port))])
    (if (eof-object? line)
        '()
        (cons (string->list line)
              (%read-input)))))

(define (read-input)
  (list->array 2 (%read-input)))


(define (part-1 input)
  (let next ([y 1]
             [total '0])
    (if (eq? y (car (array-dimensions input)))
        total
        (next
         (1+ y)
         (+ total
            (let next ([x 0]
                       [total '0])
              (if (eq? x (cadr (array-dimensions input)))
                  total
                  (let ([above (array-ref input (1- y) x)]
                        [at    (array-ref input y      x)])
                    (cond
                     [(and (or (eq? above #\S)
                               (eq? above #\|))
                           (eq? at #\^))
                      (array-set! input #\| y (1- x))
                      (array-set! input #\| y (1+ x))
                      (next (1+ x) (1+ total))]
                     [(or (eq? above #\S)
                          (eq? above #\|))
                      (array-set! input #\| y x)
                      (next (1+ x) total)]
                     [else (next (1+ x) total)])))))))))


(define (array-ref-or-default input default . idx)
  (if (apply array-in-bounds? input idx)
      (apply array-ref input idx)
      default))

(define (%part-2-walk ht input y x)
  (let ([left  (array-ref-or-default input #\. y (1- x))]
        [at    (array-ref            input     y     x)]
        [right (array-ref-or-default input #\. y (1+ x))]
        [ht-entry (hash-table-ref/default ht (list y x) #f)])
    (let ([value
           (cond
            [ht-entry ht-entry]
            [     (eq? #\S at)  1]
            [(not (eq? #\| at)) 0]
            [else
             (+ (if (eq? #\^ left)  (%part-2-walk ht input (1- y) (1- x)) 0)
                (if (eq? #\^ right) (%part-2-walk ht input (1- y) (1+ x)) 0)
                (if (eq? #\| at)    (%part-2-walk ht input (1- y)     x)  0))])])
      (hash-table-set! ht (list y x) value)
      value)))

(define (part-2 input)
  (let ([y (1- (car (array-dimensions input)))]
        [ht (make-hash-table)])
    (apply
     + (map
        (lambda (x)
          (if (eq? #\| (array-ref input y x))
              (%part-2-walk ht input y x)
              0))
        (iota (cadr (array-dimensions input)))))))


(let ([input (read-input)])
  (format #t "Part 1: ~a~%" (part-1 input))
  (format #t "Part 2: ~a~%" (part-2 input)))
