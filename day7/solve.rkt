#lang racket/base

(module+ main
  (define clues (parse (current-input-port)))
  (part1 clues))

(require racket/match)

(define (part1 clues)
  (match-define-values {pos _}
    (search "SHOVEL" clues))
  pos)

;; recorded positions
(struct at [x y] #:transparent)
(struct from [dx dy other] #:transparent)
(struct between [one other] #:transparent)

(define (search key clues)
  (match (hash-ref clues key)
    [(at x y) (values (at x y) clues)]
    [(from dx dy other)
     (match-define-values {(at x y) clues*}
       (search other clues))
     (values (at (+ x dx) (+ y dy)) clues*)]
    [(between one other)
     (match-define-values {(at onex oney) clues*}
       (search one clues))
     (match-define-values {(at otherx othery) clues**}
       (search other clues*))
     (values (at (/ (+ onex otherx) 2)
                 (/ (+ oney othery) 2))
             clues**)]))

(define (parse in)
  (for/hash ([line (in-lines in)])
    (match line
      ;; all exact coordinates are positive, thankfully
      [(regexp #px"^(\\w+) is at (\\d+),(\\d+)$"
               (list _ key (app string->number x) (app string->number y)))
       (values key (at x y))]
      [(regexp #px"^(\\w+) is ([+-]\\d+),([+-]\\d+) from (\\w+)$"
               (list _ key (app string->number dx) (app string->number dy) other))
       (values key (from dx dy other))]
      [(regexp #px"^(\\w+) is between (\\w+) and (\\w+)$"
               (list _ key one other))
       (values key (between one other))])))
