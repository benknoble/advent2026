#lang racket/base

(module+ main
  (require racket/cmdline)
  (command-line
   #:once-each
   [("--debug") "Debug board solver" (debug #t)])
  (define b (parse (current-input-port)))
  (part1 b)
  (part2 b))

(require #;racket/list ;; see commented out argmin
         racket/match
         racket/set
         racket/string
         (for-syntax racket/base
                     racket/syntax)
         syntax/parse/define)

(define debug (make-parameter #f values 'debug))

(define pos make-rectangular)
(define (pos->row+col p)
  (values (real-part p) (imag-part p)))

;; a trace is either #\F, #\7, #\L, #\J, #\|, #\-, or a wall (#\#) or damaged trace (#\.)
(struct board [width height pos->trace damaged-locations])

(define (part1 b)
  (match-define-values {b* _} (fill-traces b))
  (board-cost b*))

(define (fill-traces b)
  (debug-board! b 'fill-traces)
  (let loop ([b b] [last-changed-ps #f] [all-changed-ps null])
    (define to-check
      (if last-changed-ps
          (neighbors-of-changed-traces b last-changed-ps)
          (board-damaged-locations b)))
    (define-values {b* last-changed-ps*}
      (fill-traces-step b to-check))
    (debug-board! b* 'fill-traces)
    (if (null? last-changed-ps*)
        (values b* all-changed-ps)
        (loop b* last-changed-ps* (append last-changed-ps* all-changed-ps)))))

(define (fill-traces-step b check)
  (for/fold ([b b]
             [changed-ps null])
            ([p (in-set check)])
    (define n (board-neighbors b p))
    ;; TODO we've already computed the neighbors n. If n contained the
    ;; _positions_ and not just the traces, we could yield the neighbor points
    ;; instead of the changed points. Then the outer loop above would just have
    ;; to check the trace on the new board, but it makes the neighbors struct a
    ;; bit bigger.
    (cond
      [(connected-horizontal? n) (values (board-set b p #\-) (cons p changed-ps))]
      [(connected-vertical? n)   (values (board-set b p #\|) (cons p changed-ps))]
      [(connected-F? n)          (values (board-set b p #\F) (cons p changed-ps))]
      [(connected-7? n)          (values (board-set b p #\7) (cons p changed-ps))]
      [(connected-L? n)          (values (board-set b p #\L) (cons p changed-ps))]
      [(connected-J? n)          (values (board-set b p #\J) (cons p changed-ps))]
      [else                      (values b changed-ps)])))

(define (connected-horizontal? n)
  (or (and (goes-right? (left n))
           (goes-left? (right n)))
      ;; at least one horizontal neighbor and no vertical neighbors are
      ;; connected
      (and (blocked-up? (up n))
           (blocked-down? (down n))
           (not (blocked-left? (left n)))
           (not (blocked-right? (right n))))))

(define (connected-vertical? n)
  (or (and (goes-up? (down n))
           (goes-down? (up n)))
      ;; at least one vertical neighbor and no horizontal neighbors are
      ;; connected
      (and (blocked-left? (left n))
           (blocked-right? (right n))
           (not (blocked-down? (down n)))
           (not (blocked-up? (up n))))))

(define (connected-F? n)
  (or (and (goes-left? (right n))
           (goes-up? (down n)))
      (and (blocked-left? (left n))
           (blocked-up? (up n))
           (not (blocked-right? (right n)))
           (not (blocked-down? (down n))))))

(define (connected-7? n)
  (or (and (goes-right? (left n))
           (goes-up? (down n)))
      (and (blocked-right? (right n))
           (blocked-up? (up n))
           (not (blocked-left? (left n)))
           (not (blocked-down? (down n))))))

(define (connected-L? n)
  (or (and (goes-left? (right n))
           (goes-down? (up n)))
      (and (blocked-left? (left n))
           (blocked-down? (down n))
           (not (blocked-right? (right n)))
           (not (blocked-up? (up n))))))

(define (connected-J? n)
  (or (and (goes-right? (left n))
           (goes-down? (up n)))
      (and (blocked-right? (right n))
           (blocked-down? (down n))
           (not (blocked-left? (left n)))
           (not (blocked-up? (up n))))))

;; The following use not-open? to avoid being too eager when the corresponding
;; side is unplaced, since (for example)
;;
;;    (not (goes-right? #\.)) => #t
;;
;; but we don't really learn if we can constrain placement from that. Note that
;; negating (for example) blocked-left? turns into
;;
;;    (or (equal? #\. t) (goes-right? t))
;;
;; so we don't need to check goes-right? when we check (not blocked-left?), but
;; we do still need to check the simple cases in the corner connections above.
(define (blocked-left? t)
  (and (not-open? t)
       (not (goes-right? t))))

(define (blocked-right? t)
  (and (not-open? t)
       (not (goes-left? t))))

(define (blocked-up? t)
  (and (not-open? t)
       (not (goes-down? t))))

(define (blocked-down? t)
  (and (not-open? t)
       (not (goes-up? t))))

(define-syntax-parse-rule (define-goes dir:id)
  #:with f (format-id #'dir "goes-~a?" #'dir)
  #:with the-set (format-id #'dir "goes-~a" #'dir)
  (begin
    (define the-list (set->list the-set))
    (define (f t) (member t the-list))))

(define-syntax-parse-rule (define-goes* dir:id ...)
  (begin (define-goes dir) ...))

(define goes-left (set #\- #\7 #\J))
(define goes-right (set #\- #\F #\L))
(define goes-up (set #\| #\L #\J))
(define goes-down (set #\| #\F #\7))
(define-goes* left right up down)

(define (not-open? t)
  (not (equal? #\. t)))

(define (part2 b)
  (board-cost (guess-remaining-traces b)))

(define (guess-remaining-traces b)
  ;; ignore changed positions this time; we need *all* the candidates to start
  ;; with, since passing the neighbors of changed traces skips recomputing
  ;; candidates at some positions.
  (match-define-values {b0 _} (fill-traces b))
  (define cs (collect-candidates b0))
  (define N
    (for/sum ([t (in-hash-values (board-pos->trace b))]
              #:unless (equal? t #\#))
      1))
  (let loop ([b b0] [cs cs])
    (cond
      [(zero? (hash-count cs)) b]
      [else
       (debug-msg! `(candidate-sizes ,(sort (map set-count (hash-values cs)) <)))
       ;; pick a small candidate set
       (match-define (cons pos choices)
         ;; While argmin is computationally a bit cheaper, it ends up picking
         ;; somewhat random starting points when we run out of steam; it turns
         ;; out to be a *lot* faster to proceed along the cantor diagonal, as
         ;; that picks nearby points more often and thus derives contradictions
         ;; from the previous choice faster.
         #;(argmin (λ (c) (set-count (cdr c)))
                   (hash->list cs))
         (min< (hash->list cs)
               (match-lambda**
                 [{(cons pos1 (app set-count N1)) (cons pos2 (app set-count N2))}
                  (if (= N1 N2)
                      (< (cantor pos1) (cantor pos2))
                      (< N1 N2))])))
       (debug-msg! `(small-set ,pos ,choices))
       (define cs-without-pos (hash-remove cs pos))
       (let try-choice ([choices choices])
         (cond
           [(set-empty? choices) #f]
           [else
            (define choice (set-first choices))
            (define choices* (set-rest choices))
            (define-values {b* changed-traces}
              (let ([b* (board-set b pos choice)])
                (debug-board! b* `(guess-remaining-traces @ ,pos = ,choice))
                ;; with fill-traces, we spent too much time exploring the board
                ;; before looking for invalid sections; iterate one position at
                ;; a time instead
                #;(fill-traces b*)
                (values b* (list pos))))
            ;; update candidates: the result cs* only contains keys for damaged
            ;; traces in b* (but the only candidates we should consider are
            ;; neighbors of things that just changed)
            (define cs*
              (collect-candidates b*
                                  cs-without-pos
                                  (neighbors-of-changed-traces b* changed-traces)))
            (debug-msg! (hash-count cs*))
            (cond
              ;; if any updated candidate set in a damaged location is empty,
              ;; then we have a contradiction; try again
              [(for/or ([c (in-hash-values cs*)])
                 (set-empty? c))
               (debug-msg! 'empty-candidate-set!)
               ;; this might not be strictly necessary, as (loop b* cs*) will
               ;; find an empty set with its argmin and return #f…
               (try-choice choices*)]
              ;; if b* contains a completed circuit that is a disconnected
              ;; component, then we have an invalid board; try again
              [(board-invalid? b* #:to-fill N #:changed changed-traces) (try-choice choices*)]
              ;; if continuing the search finds a board, return it
              [(loop b* cs*) => values]
              ;; otherwise, we gave up for some other reason
              [else (try-choice choices*)])]))])))

(define (collect-candidates b [candidates (hash)] [n-of-changed (set)])
  (for/hash ([pos (in-set (board-damaged-locations b))])
    (define pos-base-candidates (hash-ref candidates pos base-candidates))
    (values pos
            ;; only recompute candidates if a neighbor changed
            (if (set-member? n-of-changed pos)
                (collect-candidates-1 b pos pos-base-candidates)
                pos-base-candidates))))

(define base-candidates (set #\F #\7 #\L #\J #\| #\-))
(define (collect-candidates-1 b p [base base-candidates])
  (define n (board-neighbors b p))
  (let* ([c base]
         [c (cond
              [(blocked-left?  (left n))  (set-subtract c goes-left)]
              [(not-open?      (left n))  (set-subtract c (set-subtract base-candidates goes-left))]
              [else c])]
         [c (cond
              [(blocked-right? (right n)) (set-subtract c goes-right)]
              [(not-open?      (right n)) (set-subtract c (set-subtract base-candidates goes-right))]
              [else c])]
         [c (cond
              [(blocked-up?    (up n))    (set-subtract c goes-up)]
              [(not-open?      (up n))    (set-subtract c (set-subtract base-candidates goes-up))]
              [else c])]
         [c (cond
              [(blocked-down?  (down n))  (set-subtract c goes-down)]
              [(not-open?      (down n))  (set-subtract c (set-subtract base-candidates goes-down))]
              [else c])])
    c))

;; TODO since we take only one step at a time now, we might be re-walking the
;; same traces many times, so we could take some extra memory to avoid that?
(define (board-invalid? b #:to-fill N #:changed positions)
  ;; we only have to explore the areas changed since "old-b"
  (let try-next-position ([ps positions])
    (cond
      [(set-empty? ps) #f]
      [else
       (define p (set-first ps))
       (define ps* (set-rest ps))
       ;; Follow p until we must stop or we return to the beginning. Drop any seen
       ;; positions from ps before trying the next position so that we can skip any
       ;; duplicates.
       (let trace ([cur p] [dir #f] [seen 1] [ps ps*])
         (define t (board-ref b cur))
         (define-values {make-cur* dir*} (move-to-next-position t dir))
         (cond
           ;; Something broke when filling traces! we were forced to place a bad
           ;; trace. For exmaple, given the following (small) slice:
           ;;
           ;;     F7F7
           ;;     .LJL
           ;;     ...F
           ;;     L7LJ
           ;;
           ;; fill-traces is forced to fill an impossible board. One such
           ;; possibility is like this:
           ;;
           ;;     F7F7
           ;;     |LJL
           ;;     |-7F
           ;;     L7LJ
           ;;
           ;; which we'll hit when we try to trace the path. Reject that ASAP.
           [(not dir*)
            (debug-board! b `(invalid connection @ ,p))
            #t]
           [else
            (define cur* (make-cur* cur))
            (define ps* (set-remove ps cur*))
            (cond
              ;; Wrapped around: did we see enough traces? If not, invalid. Otherwise,
              ;; keep looking.
              [(equal? cur* p)
               (when (< seen N)
                 (debug-board! b `(invalid cycle @ ,p)))
               (or (< seen N) (try-next-position ps*))]
              ;; Ran out of room: keep looking.
              [(equal? #\. (board-ref b cur*)) (try-next-position ps*)]
              ;; Keep tracing.
              [else (trace cur* dir* (add1 seen) ps*)])]))])))

(define/match (move-to-next-position _t _dir)
  ;; starting direction
  [{(or #\F #\L #\-) #f} (values pos-right 'left)]
  [{(or #\7 #\J) #f} (values pos-left 'right)]
  [{#\| #f} (values pos-up 'down)]
  ;; came in from the left
  [{#\- 'left} (values pos-right 'left)]
  [{#\7 'left} (values pos-down 'up)]
  [{#\J 'left} (values pos-up 'down)]
  ;; came in from the right
  [{#\- 'right} (values pos-left 'right)]
  [{#\F 'right} (values pos-down 'up)]
  [{#\L 'right} (values pos-up 'down)]
  ;; came in from above
  [{#\| 'up} (values pos-down 'up)]
  [{#\L 'up} (values pos-right 'left)]
  [{#\J 'up} (values pos-left 'right)]
  ;; came in from below
  [{#\| 'down} (values pos-up 'down)]
  [{#\F 'down} (values pos-right 'left)]
  [{#\7 'down} (values pos-left 'right)]
  ;; anything else is a broken board, reject
  [{_ _} (values values #f)])

(define (neighbors-of-changed-traces b changed)
  (for*/set ([p changed]
             [f (in-list (list pos-left pos-right pos-up pos-down))]
             #:do [(define p* (f p))]
             #:when (equal? (board-ref b p*) #\.))
    p*))

(define (debug-board! b [msg #f])
  (when (debug)
    (match-define (board w h _ _) b)
    (define s
      (string-join
       (for/list ([row (in-inclusive-range 0 h)])
         (list->string
          (for/list ([col (in-inclusive-range 0 w)])
            (match (board-ref b (pos row col))
              [#\- #\─]
              [#\| #\│]
              [#\F #\┌]
              [#\7 #\┐]
              [#\L #\└]
              [#\J #\┘]
              [#\# #\█]
              [#\. #\□]))))
       "\n"))
    (parameterize ([current-output-port (current-error-port)])
      (when msg (displayln msg))
      (displayln s)
      (newline))))

(define-syntax-parse-rule (debug-msg! msg:expr)
  (when (debug)
    (println msg (current-error-port))))

(define (board-cost b)
  (match-define (board w h _ _) b)
  (for*/sum ([row (in-inclusive-range 0 h)]
             [col (in-inclusive-range 0 w)])
    (define p (pos row col))
    (define t (board-ref b p))
    (if t (trace-cost p t) 0)))

(define (board-ref b p)
  (hash-ref (board-pos->trace b) p #f))

(define (board-set b p t)
  (match-define (board w h p->t d) b)
  ;; we never (board-set b p #\.), so I'm not going to handle that case
  (define d*
    (match (board-ref b p)
      [#\. (set-remove d p)]
      [_ d]))
  (board w h (hash-set p->t p t) d*))

(struct neighbors [left right up down])
(define left neighbors-left)
(define right neighbors-right)
(define up neighbors-up)
(define down neighbors-down)

(define (board-neighbors b p)
  (neighbors (board-ref b (pos-left p))
             (board-ref b (pos-right p))
             (board-ref b (pos-up p))
             (board-ref b (pos-down p))))

(define (trace-cost p t)
  (define-values {row col} (pos->row+col p))
  (* (+ 1 row (* 1000 col))
     (match t
       [#\| 2]
       [#\- 3]
       [#\F 5]
       [#\7 7]
       [#\L 11]
       [#\J 13]
       [(or #\# #\.) 0])))

(define (make-pos-dir drow dcol)
  (λ (p)
    (+ p (pos drow dcol))))

(define pos-left (make-pos-dir 0 -1))
(define pos-right (make-pos-dir 0 1))
(define pos-up (make-pos-dir -1 0))
(define pos-down (make-pos-dir 1 0))

(define (cantor pos)
  (define-values {row col} (pos->row+col pos))
  (let ([sum (+ row col)])
    (+ col (* 1/2 sum (add1 sum)))))

(define (parse in)
  (for*/fold ([pos->trace (hash)] [d (set)]
              [w 0] [h 0]
              #:result (board w h pos->trace d))
             ([(line row) (in-indexed (in-lines in))]
              [(trace col) (in-indexed line)])
    (define p (pos row col))
    (values (hash-set pos->trace p trace)
            (if (equal? trace #\.) (set-add d p) d)
            row col)))

;; more efficient than "car over sort": single pass, less memory
(define (min< xs <)
  (for/fold ([min (car xs)])
            ([x (in-list (cdr xs))])
    (if (< x min) x min)))
