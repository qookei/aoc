(use-modules (srfi srfi-1) (ice-9 textual-ports) (ice-9 format))

(define (read-input)
  (let ([line (get-line (current-input-port))])
    (if (eof-object? line)
        '()
        (cons line
              (read-input)))))


(define (color-at line k)
  (if (>= k (string-length line))
      #\?
      (string-ref line k)))

(define (color-eq? a b)
  (if (or (eq? a #\?) (eq? b #\?))
      #t
      (eq? a b)))


(define (valid-cost? line cost)
  (let* ([len (string-length line)]
         [steps (euclidean/ len cost)])
    ;; Cost of N implies the pattern repeats every N characters
    ;; => line[0] == line[N] == line[2N]
    ;; && line[1] == line[N + 1] == line[2N + 1]
    ;; && ...
    ;; Out of bounds is treated as ?, and ? is treated as equal to any color

    (let next ([i 0])
      (let ([indices (map (λ (x) (+ i (* x cost))) (iota (1+ steps)))])
        (cond
         [(eq? i len) #t]
         [(every (λ (x) (color-eq? (color-at line i)
                                   (color-at line x)))
                 indices)
          (next (1+ i))]
         [else #f])))))


(define (cost line)
  (let ([len (string-length line)])
    (let next ([cand (iota len 1)])
      (cond
       [(null? cand) (error #f "no valid cost")]
       [(valid-cost? line (car cand)) (car cand)]
       [else (next (cdr cand))]))))


(define (part1 input)
  (fold (λ (line prev) (+ prev (cost line))) 0 input))

(define (part2 input)
  (cost (string-concatenate input)))


(let ([input (read-input)])
  (format #t "Part 1: ~a~%" (part1 input))
  (format #t "Part 2: ~a~%" (part2 input)))
