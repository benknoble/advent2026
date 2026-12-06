#lang racket/base

(module+ main
  (define g (parse (current-input-port)))
  (graphviz g #:output (current-output-port)))

(require racket/match
         graph)

(define (parse in)
  (undirected-graph
   (for*/list ([line (in-lines in)]
               #:do [(match-define (list start end-str) (regexp-split #rx"-" line))
                     (define ends (regexp-split #rx"," end-str))]
               [end (in-list ends)])
     (list start end))))
