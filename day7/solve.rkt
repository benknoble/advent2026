#lang racket/base

(module+ main
  (define clues (parse (current-input-port)))
  (part1 clues))

(require racket/function
         racket/match
         racket/set)

(define (part1 clues)
  (match-define-values {pos _}
    (search "SHOVEL" clues))
  pos)

;; recorded positions
(struct at [x y] #:transparent)
(struct from [dx dy other] #:transparent)
(struct between [one other] #:transparent)

;; (-> key (hash/c key (setof clue)) (setof key)
;;     (values (or/c #f at?) (hash/c key (setof clue))))
;; Returns the position P of key *and* a new clues mapping with clues[key]=P.
;; The "searching" set helps us bail when trying to resolve one clue would
;; recursively implicate itself.
(define (search key clues [searching (set key)])
  (let loop ([clues clues]
             [key-clues (hash-ref clues key (set))])
    (cond
      [(set-empty? key-clues)
       (values #f clues)]
      [else
       (match (set-first key-clues)
         [(at x y) (values (at x y) clues)]
         [(from dx dy other)
          (define-values {pos clues*}
            (search other clues (set-add searching other)))
          (match pos
            [#f (loop clues* (set-rest key-clues))]
            [(at x y) (define pos (at (+ x dx) (+ y dy)))
                      (values pos (hash-set clues* key (set pos)))])]
         [(between one other)
          (define-values {one-pos clues*}
            (search one clues (set-union searching (set one other))))
          (match one-pos
            [#f (loop clues* (set-rest key-clues))]
            [(at onex oney)
             (define-values {other-pos clues**}
               (search other clues* (set-add searching other)))
             (match other-pos
               [#f (loop clues** (set-rest key-clues))]
               [(at otherx othery)
                (define pos (at (/ (+ onex otherx) 2)
                                (/ (+ oney othery) 2)))
                (values pos (hash-set clues** key pos))])])])])))

(define (parse in)
  (define (update-clues clues key clue)
    (hash-update clues key (curryr set-add clue) (set)))
  ;; Also, I noticed that some clues make some nodes identical:
  ;;   X is x,y from A
  ;;   Y is x,y from A
  ;;   => X = Y
  ;; or
  ;;   X is x,y from A
  ;;   X is x,y from B
  ;;   => A = B
  ;; or
  ;;   X is between A and B
  ;;   Y is between A and B [can be reversed: between B and A]
  ;;   => X = Y
  (for/fold ([clues (hash)])
            ([line (in-lines in)])
    (match line
      ;; all exact coordinates are positive, thankfully
      [(regexp #px"^(\\w+) is at (\\d+),(\\d+)$"
               (list _ key (app string->number x) (app string->number y)))
       (update-clues clues key (at x y))]
      [(regexp #px"^(\\w+) is ([+-]\\d+),([+-]\\d+) from (\\w+)$"
               (list _ key (app string->number dx) (app string->number dy) other))
       (update-clues clues key (from dx dy other))]
      [(regexp #px"^(\\w+) is between (\\w+) and (\\w+)$"
               (list _ key one other))
       (update-clues clues key (between one other))])))
