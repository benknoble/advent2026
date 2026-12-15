#lang racket/base

(module+ main
  (require racket/cmdline)
  (command-line
   #:once-each
   [("--debug") "Debug board solver" (debug #t)])
  (define b (parse (current-input-port)))
  (part1 b))

(require racket/match
         racket/set
         racket/string
         qi)

(define debug (make-parameter #f values 'debug))

(struct pos [row col] #:transparent)
;; a trace is either #\F, #\7, #\L, #\J, #\|, #\-, or a wall (#\#) or damaged trace (#\.)
(struct board [width height pos->trace damaged-locations])

(define (part1 b)
  (board-cost (fill-traces b)))

(define (fill-traces b)
  (let loop ([b b])
    (when (debug)
      (displayln (debug-board b))
      (displayln "--------------------"))
    (define b* (fill-traces-step b))
    (if (equal? (board-pos->trace b)
                (board-pos->trace b*))
        b*
        (loop b*))))

(define (fill-traces-step b)
  (for/fold ([b b])
            ([p (in-set (board-damaged-locations b))])
    (define n (board-neighbors b p))
    (cond
      [(connected-horizontal? n) (board-set b p #\-)]
      [(connected-vertical? n) (board-set b p #\|)]
      [(connected-F? n) (board-set b p #\F)]
      [(connected-7? n) (board-set b p #\7)]
      [(connected-L? n) (board-set b p #\L)]
      [(connected-J? n) (board-set b p #\J)]
      [else b])))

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
;;    (and (not (blocked? t))
;;         (or (equal? #\. t)
;;             (goes-right? t)))
;;
;; so we don't need to check goes-right? when we check (not blocked-left?), but
;; we do still need to check the simple cases in the corner connections above.
(define (blocked-left? t)
  (or (blocked? t)
      (and (not-open? t)
           (not (goes-right? t)))))

(define (blocked-right? t)
  (or (blocked? t)
      (and (not-open? t)
           (not (goes-left? t)))))

(define (blocked-up? t)
  (or (blocked? t)
      (and (not-open? t)
           (not (goes-down? t)))))

(define (blocked-down? t)
  (or (blocked? t)
      (and (not-open? t)
           (not (goes-up? t)))))

(define (goes-right? t)
  (set-member? (set #\- #\F #\L) t))

(define (goes-left? t)
  (set-member? (set #\- #\7 #\J) t))

(define (goes-up? t)
  (set-member? (set #\| #\L #\J) t))

(define (goes-down? t)
  (set-member? (set #\| #\F #\7) t))

(define (blocked? t)
  (set-member? (set #f #\#) t))

(define (not-open? t)
  (not (equal? #\. t)))

(define (debug-board b)
  (match-define (board w h _ _) b)
  (string-join
   (for/list ([row (in-inclusive-range 0 h)])
     (list->string
      (for/list ([col (in-inclusive-range 0 w)])
        (board-ref b (pos row col)))))
   "\n"))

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

(define (board-neighbors b p)
  (match-define (pos row col) p)
  (make-hash
   (append
    (for/list ([dx '(-1 1)]
               #:do [(define p* (pos row (+ dx col)))
                     (define t (board-ref b p*))]
               #:when t)
      (cons (match dx [-1 'left] [1 'right]) t))
    (for/list ([dy '(-1 1)]
               #:do [(define p* (pos (+ dy row) col))
                     (define t (board-ref b p*))]
               #:when t)
      (cons (match dy [-1 'up] [1 'down]) t)))))

(define-flow left (hash-ref 'left #f))
(define-flow right (hash-ref 'right #f))
(define-flow up (hash-ref 'up #f))
(define-flow down (hash-ref 'down #f))

(define (trace-cost p t)
  (match-define (pos row col) p)
  (* (+ 1 row (* 1000 col))
     (match t
       [#\| 2]
       [#\- 3]
       [#\F 5]
       [#\7 7]
       [#\L 11]
       [#\J 13]
       [(or #\# #\.) 0])))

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

#;#;
(define (hash-set-add h k v)
  (hash-update h k (flow (set-add v)) (set)))

(define (hash-set-remove h k v)
  (hash-update h k (flow (set-remove v)) (set)))
