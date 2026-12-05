(use-modules (srfi srfi-1) (srfi srfi-11) (srfi srfi-69) (ice-9 textual-ports) (ice-9 format) (ice-9 peg) (ice-9 match) (ice-9 string-fun))


(define-peg-string-patterns
  "buttons <- button* !.
button <- SPC? (digit / times / divide / swap / octal / backspace) SPC?
digit <-- LBR DIGIT RBR
times <-- LBR STAR DIGIT RBR
divide <-- LBR SLASH DIGIT RBR
swap <-- LBR DIGIT ARROW DIGIT RBR
octal <-- LBR OCT RBR
backspace <-- LBR BKSP RBR
LBR < '['
RBR < ']'
DIGIT <- [0-9]
STAR < '*'
SLASH < '/'
ARROW < '->'
OCT < 'oct'
BKSP < 'bksp'
SPC < ' '")

(define (read-input)
  (peg:tree (match-pattern buttons (get-line (current-input-port)))))


(define (button-press screen button)
  (match button
    [('digit d) (+ (* screen 10) (string->number d))]
    [('times by) (* screen (string->number by))]
    [('divide by) (euclidean/ screen (string->number by))]
    [('swap v) (string->number (string-replace-substring (number->string screen) (string-take v 1) (string-drop v 1)))]
    ['octal (string->number (format #f "~o" screen))]
    ['backspace (euclidean/ screen 10)]))


(define (button-sequence seq)
  (fold
   (λ (button prev)
     (button-press prev button))
   0
   seq))

(define (make-button-sequence buttons index)
  (let ([len (length buttons)])
    (let next ([seq '()] [index index])
      (let-values ([(rest cur) (euclidean/ index (1+ len))])
        (if (eq? index 0)
            (reverse seq)
            (next
             (if (eq? cur 0)
                 seq
                 (cons (list-ref buttons (1- cur)) seq))
             rest))))))


(define (part1 input)
  (let* ([len (length input)]
         [ncombs (expt (1+ len) 3)]
         [ht (make-hash-table)])
    (let next [(cur 0)]
      (if (eq? cur ncombs)
          (hash-table-fold
           ht
           (λ (key _ prev)
             (+ key prev))
           0)
          (begin
            (hash-table-set! ht (button-sequence (make-button-sequence input cur)) #t)
            (next (1+ cur)))))))


(define (p2-step input ht cur button)
  (hash-table-set! ht cur #t)
  (let ([next (button-press cur button)])
    (if (or (hash-table-ref/default ht next #f)
            (>= next 10000))
        #f
        (for-each
         (λ (button) (p2-step input ht next button))
         input))))

(define (part2 input)
  (let* ([ht (make-hash-table)])
    (for-each
     (λ (button) (p2-step input ht 0 button))
     input)
    (hash-table-fold
     ht
     (λ (key _ prev)
       (+ key prev))
     0)))


(let ([input (read-input)])
  (format #t "Part 1: ~a~%" (part1 input))
  (format #t "Part 2: ~a~%" (part2 input)))
