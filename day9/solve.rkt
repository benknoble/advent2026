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
