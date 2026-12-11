#lang racket/base

(module+ main
  (define v (read-input (current-input-port)))
  (part1 v)
  (part2 v))

;; -> (vectorof exact-integer?)
;; Each item corresponds to a row; each integer marks the column bits containing
;; a tree. We don't reverse the line, so least significant bit is the *leftmost*
;; column. For example:
;;
;; .#..# => #b10010
;; ..... => #b00000
;; ..... => #b00000
;; .#..# => #b10010
;; ..... => #b00000
;;
;; becomes #(18 0 0 18 0) (not #(9 0 0 9 0), which is the lsb=rightmost value).
(define (read-input in)
  (for/vector ([line (in-lines in)])
    (for/fold ([n 0])
              ([char (in-string line)]
               [pos (in-naturals)])
      (case char
        [(#\#) (bitwise-ior n (arithmetic-shift 1 pos))]
        [else n]))))

(define (part1 v)
  ;; assume input is square
  (define N (vector-length v))
  (for/sum ([row (in-vector v)]
            [y (in-naturals)])
    (for*/sum ([x (in-range N)]
               #:do [(define start-mask (arithmetic-shift 1 x))]
               ;; mask grows down and to the right without going past N
               [mask-width (in-range 1 (- N (max x y)))])
      ;; masks are row masks, so extend x by width
      (define mask (bitwise-ior start-mask (arithmetic-shift 1 (+ x mask-width))))
      ;; search another row (extending y by width)
      (define row2 (vector-ref v (+ y mask-width)))
      (if (= mask (bitwise-and mask row row2))
          1
          0))))

(define (part2 v)
  ;; assume input is square
  (define N (vector-length v))
  (+ (part1 v)
     (for/sum ([row (in-vector v)]
               [y (in-naturals)])
       (for/sum ([x (in-range N)]
                 #:unless (zero? (bitwise-and row (arithmetic-shift 1 x))))
         ;; θ = {θx, θy} describes an angle from top-left of square to top-right
         (for*/sum ([angle-x (in-range 1 N)]
                    [angle-y (in-range 1 N)]
                    #:do [(define xs (list x (+ x angle-x) (+ x angle-x (- angle-y)) (- x angle-y)))
                          (define ys (list y (+ y angle-y) (+ y angle-x    angle-y)  (+ y angle-x)))]
                    #:when (for/and ([x (in-list xs)]
                                     [y (in-list ys)])
                             (and (< -1 x N) (< -1 y N))))
           (if (for/and ([x (in-list xs)]
                         [y (in-list ys)])
                 (not (zero? (bitwise-and (vector-ref v y)
                                          (arithmetic-shift 1 x)))))
               1
               0))))))
