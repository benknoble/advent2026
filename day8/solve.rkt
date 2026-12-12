#lang racket/base

(module+ main
  (define input (parse (current-input-port)))
  (part1 input)
  (part2 input))

(require racket/match
         racket/port
         memoize)

(struct params [seed start length] #:transparent)

(define (part1 input)
  (password-string input))

(define (part2 input)
  (match input
    [(params seed start length)
     (password-string (params seed (+ start #e1e14) length))]))

(define/match (password-string _p)
  [{(params seed start length)}
   (list->string
    (for/list ([i (in-range start (+ start length))])
      (password-character-at seed i)))])

;; n is 1-based
(define/memo (password-character-at seed n)
  ;; idea: find which step(s) each letter in the output segment came from, then
  ;; backtrack to those smaller problems (recursing)
  (define N (string-length seed))
  (cond
    [(<= n N) (string-ref seed (sub1 n))]
    [else
     ;; map "n" to "x[i]", where:
     ;; • x is satisfies T(x-1) < n - N ≤ T(x);
     ;; • i is n - N - T(x-1).
     ;; That is, x is which step or iteration of the password scheme produced
     ;; the n-th character, and i is the index of the n-th character within that
     ;; step's output.
     ;;
     ;; From there, compute n*, which is x + (x - i) = 2x-i: the much smaller
     ;; position in the password that this step copied from. But since we know
     ;; some facts about i, we can reduce this to
     ;;    N - n + (x^2 + 3x)/2
     ;; which only requires knowing the step number x.
     ;;
     ;; A worked example:
     ;;   Input: seed = abcde, n = 10.
     ;;   10 comes from step 3, 2nd character ("3[2]" in our notation).
     ;;   3[2] = 4, which is the letter d.
     ;;
     ;;   If n = 12, we instead use 4[1] = 7; recurring, 7 comes from 2[1] = 3,
     ;;   which is the letter c.
     ;;
     ;;   And for n = 60, we get 10[10] = 10, which we've already computed (d).
     (define x (find-n-steps N n))
     (define n* (+ N (- n) (* 1/2 (+ (* x x) (* 3 x)))))
     (password-character-at seed n*)]))

;; in many ways, this is an "inverse triangular number"
(define (find-n-steps initial-length position-to-reach)
  ;; i counts iterations; at each iteration, we add i+1 characters
  (let go ([i 0]
           [accumulated initial-length])
    (if (>= accumulated position-to-reach)
        i
        (go (add1 i) (+ 1 i accumulated)))))

;; triangular numbers: Σi, i ∈ {1…n}
;; (define (T n)
;;   (/ (* n (add1 n))
;;      2))

(define (parse in)
  (match-define
    (list _ (app symbol->string seed)
          _ _ start
          _ _ length)
    (port->list read in))
  (params seed start length))
