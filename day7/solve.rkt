#lang racket/base

(module+ main
  (define clues (parse (current-input-port)))
  (part1 clues)
  (part2 clues))

(require racket/function
         racket/match
         racket/set
         math/matrix)

(define (part1 clues)
  (match-define-values {pos _}
    (search "SHOVEL" clues))
  pos)

;; recorded positions
(struct at [x y] #:transparent)
(struct from [dx dy other] #:transparent)
(struct between [one other] #:transparent)

;; (-> key (hash/c key (setof clue))
;;     (values (or/c #f at?) (hash/c key (setof clue))))
;; Returns the position P of key *and* a new clues mapping with clues[key]=P.
(define (search key clues)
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
            (search other clues))
          (match pos
            [#f (loop clues* (set-rest key-clues))]
            [(at x y) (define pos (at (+ x dx) (+ y dy)))
                      (values pos (hash-set clues* key (set pos)))])]
         [(between one other)
          (define-values {one-pos clues*}
            (search one clues))
          (match one-pos
            [#f (loop clues* (set-rest key-clues))]
            [(at onex oney)
             (define-values {other-pos clues**}
               (search other clues*))
             (match other-pos
               [#f (loop clues** (set-rest key-clues))]
               [(at otherx othery)
                (define pos (at (/ (+ onex otherx) 2)
                                (/ (+ oney othery) 2)))
                (values pos (hash-set clues** key pos))])])])])))

(define (part2 clues)
  (match-define (linear-equation A X B)
    (make-linear-equation clues))
  ;; no matrix-solve: A is not square
  (define solution (matrix-row-echelon (matrix-augment (list A B)) #t #t))
  (define j (hash-ref X "X"))
  (define row
    (for/first ([row (in-list (matrix-rows solution))]
                #:when (= (matrix-ref row 0 j) 1))
      row))
  ;; last 2 are the "B" matrix coordinates
  (define L (matrix-num-cols row))
  (at (matrix-ref row 0 (- L 2))
      (matrix-ref row 0 (- L 1))))

;; AX = B
;; in our case, x is a matrix of 2 variables (columns): x and y coordinates
;; A : matrix MxN
;; X : records which key is which row in the x matrix (effectively Nx2)
;; B : matrix Mx2
(struct linear-equation [A X B])

(define (make-linear-equation clues)
  (define X
    ;; sorting not strictly required, but might be helpful when debugging or
    ;; visualizing
    (for/hash ([(k i) (in-indexed (sort (set->list (find-all-variables clues)) string<?))])
      (values k i)))
  (define N (hash-count X))
  (define equations
    (for*/list ([(k cs) (in-hash clues)]
                [c (in-set cs)])
      (make-equation k c X N)))
  (define A (list*->matrix (map car equations)))
  (define B (list*->matrix (map cadr equations)))
  (linear-equation A X B))

;; one row of A, B in AX=B
(define (make-equation k c X N)
  (define k-X (hash-ref X k))
  (match c
    [(at x y)
     ;; K = (x,y)
     (list (for/list ([i (in-range N)])
             (if (= i k-X) 1 0))
           (list x y))]
    [(from x y other)
     ;; K - other = (x,y)
     (define other-X (hash-ref X other))
     (list (for/list ([i (in-range N)])
             (cond
               [(= i k-X) 1]
               [(= i other-X) -1]
               [else 0]))
           (list x y))]
    [(between one other)
     ;; K = (one + other)/2 ⇔ 2K - one - other = 0
     (define one-X (hash-ref X one))
     (define other-X (hash-ref X other))
     (list (for/list ([i (in-range N)])
             (cond
               [(= i k-X) 2]
               [(or (= i one-X) (= i other-X)) -1]
               [else 0]))
           (list 0 0))]))

(define (find-all-variables clues)
  (apply set-union
         (list->set (hash-keys clues))
         (for*/list ([cs (in-hash-values clues)]
                     [c (in-set cs)])
           (match c
             [(at _ _) (set)]
             [(from _ _ o) (set o)]
             [(between one other)
              (set one other)]))))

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
