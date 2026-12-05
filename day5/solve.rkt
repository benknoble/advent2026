#lang racket/base

(module+ main
  (define bs (parse (current-input-port)))
  (part1 bs)
  (part2 bs))

(require racket/match
         racket/port
         racket/sequence
         racket/set
         racket/string)

;; a button is a procedure (-> natural? natural?)

(define ((make-append A) n)
  (+ A (* n 10)))

(define ((make-mult A) n)
  (* A n))

(define ((make-div A) n)
  (quotient n A))

(define (make-sub A B)
  (let ([A (number->string A)]
        [B (number->string B)])
    (λ (n)
      (string->number
       (string-replace
        (number->string n)
        A B)))))

(define ((make-oct) n)
  (string->number (number->string n 8)))

(define ((make-bksp) n)
  (quotient n 10))

(define (part1 bs)
  (define ns
    (for/set ([f (sequence-compose-product bs 3)])
      (f 0)))
  (for/sum ([n (in-set ns)])
    n))

;; not efficient like a BFS (n is an exponent in the size of the search space)
;; n: >= 1
(define (sequence-compose-product fs n)
  (for/fold ([s (in-list fs)]
             [prev (in-list fs)]
             #:result s)
            ([_i (in-range (sub1 n))])
    (define next
      (apply sequence-append
             (map (λ (f)
                    (sequence-map (λ (o) (compose1 f o)) prev))
                  fs)))
    (values (sequence-append s next)
            next)))

(define (part2 bs)
  (define limit 9999)
  (let loop ([seen (set 0)]
             [q (set 0)])
    (cond
      [(set-empty? q) (for/sum ([n (in-set seen)]) n)]
      [else
       (define next
         (for*/set ([x (in-set q)]
                    [b (in-list bs)]
                    [bx (in-value (b x))]
                    #:unless (or (> bx limit)
                                 (set-member? seen bx)))
           bx))
       (loop (set-union seen next)
             next)])))

(define (parse in)
  (map parse-button (port->list read in)))

(define (parse-button x)
  (match (car x)
    [(? number? x) (make-append x)]
    [(? symbol? (app symbol->string x))
     (match x
       [(regexp #px"^\\*(\\d)$" (list _ A)) (make-mult (string->number A))]
       [(regexp #px"^/(\\d)$" (list _ A)) (make-div (string->number A))]
       [(regexp #px"^(\\d)->(\\d)$" (list _ A B)) (make-sub (string->number A) (string->number B))]
       ["oct" (make-oct)]
       ["bksp" (make-bksp)])]))
