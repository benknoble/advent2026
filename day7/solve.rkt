#lang racket/base

(module+ main
  (define clues (parse (current-input-port)))
  (define eqs (find-equal-clues clues))
  (part1 clues eqs)
  ;; (search "FFQC" clues)
  (part2 clues eqs))

(require racket/function
         racket/match
         racket/set
         qi)

(define (part1 clues eqs)
  (match-define-values {pos _}
    (search "SHOVEL" clues eqs))
  pos)

(define (part2 clues eqs)
  (match-define-values {pos _}
    (search "X" clues eqs))
  pos)

;; recorded positions
(struct at [x y] #:transparent)
(struct from [dx dy other] #:transparent)
(struct between [one other] #:transparent)

;; (-> key (hash/c key (setof clue)) (hash/c key (setof key)) (setof key)
;;     (values (or/c #f at?) (hash/c key (setof clue))))
;; Returns the position P of key *and* a new clues mapping with clues[key]=P.
;; The "searching" set helps us bail when trying to resolve one clue would
;; recursively implicate itself.
(define (search key clues equivalent [searching (set key)])
  ;; iterate each possible clue for the key, stopping once one yields the
  ;; position or we run out (and try a different strategy then)
  (eprintln `(search ,key))
  (let loop ([clues clues]
             [key-clues (hash-ref clues key (set))])
    (cond
      [(set-empty? key-clues)
       ;; Need to pin it down some other way:
       (match (hash-ref equivalent key #f)
         [(? (flow (and set? (not set-empty?))) equivalent-keys)
          (eprintln `(trying equivalent keys for ,key : ,(set->list equivalent-keys)))
          ;; 1. Try equivalent keys, and mark them all if we find one.
          (let loop ([clues clues]
                     [eq equivalent-keys])
            (cond
              [(set-empty? eq) (values #f clues)]
              [else
               (define new-key (set-first eq))
               ;; don't keep considering already considered clues, or we get
               ;; stuck in a loop
               (define eq* (hash-set equivalent key (set-rest eq)))
               (match/values (search new-key clues eq* (set-add searching new-key))
                 [{(at x y) clues*}
                  (eprintln `(key ,key at ,x ,y))
                  (values (at x y)
                          (for/fold ([clues clues*])
                                    ([eq-key (in-set equivalent-keys)])
                            (hash-set clues eq-key (at x y))))]
                 [{_ clues*} (loop clues* (set-rest eq))])]))]
         [(or #f (? set-empty?))
          ;; 2. Gather "reverse clues" about it. That is, find clues that mention
          ;;    key on the RHS that are not currently in the search tree.
          #;#; ;; currently we just, uh, error out here
          (define reverse-clues
            (for/hash ([(other clue) (in-hash clues)]
                       #:when (and (not (set-member? searching other))
                                   (clue-rhs-contains-key? clue key)))
              (values other clue)))
          (error `(todo key ,key))
          (eprintln `(no clues or equivalents for ,key))
          (values #f clues)])]
      [else
       (match (set-first key-clues)
         [(at x y)
          (eprintln `(key ,key at ,x ,y))
          (values (at x y) clues)]
         [(from dx dy other)
          (define-values {pos clues*}
            (search other clues equivalent (set-add searching other)))
          (match pos
            [#f (loop clues* (set-rest key-clues))]
            [(at x y) (define pos (at (+ x dx) (+ y dy)))
                      (eprintln `(key ,key ,pos))
                      (values pos (hash-set clues* key (set pos)))])]
         [(between one other)
          (define-values {one-pos clues*}
            (search one clues equivalent (set-union searching (set one other))))
          (match one-pos
            [#f (loop clues* (set-rest key-clues))]
            [(at onex oney)
             (define-values {other-pos clues**}
               (search other clues* equivalent (set-add searching other)))
             (match other-pos
               [#f (loop clues** (set-rest key-clues))]
               [(at otherx othery)
                (define pos (at (/ (+ onex otherx) 2)
                                (/ (+ oney othery) 2)))
                (eprintln `(key ,key ,pos))
                (values pos (hash-set clues** key pos))])])])])))

(define (clue-rhs-contains-key? clue key)
  (match clue
    [(from _ _ (== key)) #t]
    [(or (between (== key) _)
         (between _ (== key))) #t]
    [_ #f]))

(define (parse in)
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
       (update-hash-set clues key (at x y))]
      [(regexp #px"^(\\w+) is ([+-]\\d+),([+-]\\d+) from (\\w+)$"
               (list _ key (app string->number dx) (app string->number dy) other))
       (update-hash-set clues key (from dx dy other))]
      [(regexp #px"^(\\w+) is between (\\w+) and (\\w+)$"
               (list _ key one other))
       (update-hash-set clues key (between one other))])))

(define (find-equal-clues clues)
  (for*/fold ([eq (hash)])
             ([(key key-clues) (in-hash clues)]
              [key-clue (in-set key-clues)])
    (define search-other-clues
      (for*/fold ([eq eq])
                 ([(other other-clues) (in-hash (hash-remove clues key))]
                  [other-clue (in-set other-clues)]
                  #:when (clue-equivalent? key-clue other-clue))
        (~> {eq}
            (update-hash-set key other)
            (update-hash-set other key))))
    ;; search *same* clues (case 2)
    (for/fold ([eq search-other-clues])
              ([key-clue* (in-set (set-remove key-clues key-clue))])
      (match* {key-clue key-clue*}
        [{(from x y A) (from x y B)}
         (~> {eq}
             (update-hash-set A B)
             (update-hash-set B A))]
        [{_ _} eq]))))

;; only handles cases 1 and 3 above
(define (clue-equivalent? c1 c2)
  (or (equal? c1 c2)
      (match* {c1 c2}
        [{(between one other) (between other one)} #t]
        [{_ _} #f])))

(define (update-hash-set h k v)
  (hash-update h k (curryr set-add v) (set)))

(define (eprintln v)
  (println v (current-error-port)))
