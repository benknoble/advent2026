#lang racket/base

(module+ main
  (require racket/port)
  (define xs (port->lines (current-input-port)))
  (part1 xs)
  (part2 xs))

(require racket/set
         racket/string
         qi)

(define (part1 xs)
  (for/sum ([x (in-list xs)])
    (minimum-instructions x)))

(define (part2 xs)
  (minimum-instructions (string-append* xs)))

(define (minimum-instructions x)
  (define n
    (~> (x)
        string->list sep set
        (set-remove #\?)
        set-count))
  (define N (string-length x))
  (cond
    ;; all question marks => 1
    [(zero? n) 1]
    [else
     (for/or ([i (in-inclusive-range n N)])
       (define pat (substring x 0 i))
       ;; If we split the leftovers into their own check, we might allow a
       ;; pattern ? to match more than one character, which is no bueno.
       ;; Instead, pad the string to make an even cycle and check all the chunks
       ;; at once.
       (define leftover-length (modulo N i))
       (define fill-length (- i leftover-length))
       (define x* (string-append x (make-string fill-length #\?)))
       (and ;; pat matches for the cycle length
            (cycle-matches? pat x* i (+ N fill-length))
            ;; result
            i))]))

(define (cycle-matches? p x i N)
  (define substrs
    (for/list ([j (in-range i N i)])
      (string->list (substring x j (+ j i)))))
  (or (null? substrs)
      ;; line up the pattern and each substring of the same length in a table, then
      ;; collapse and check the columns
      (apply andmap
             (λ (p . xs)
               (define s (apply set xs))
               (define s-? (set-remove s #\?))
               (cond
                 ;; exactly one character
                 [(= (set-count s) 1) (c-matches? p (set-first s))]
                 ;; exactly one character *and* ?
                 [(= (set-count s-?) 1) (c-matches? p (set-first s-?))]
                 ;; more than one character
                 [else #f]))
             (string->list p)
             substrs)))

(define (c-matches? p x)
  (or (equal? p x)
      (equal? p #\?)
      (equal? x #\?)))
