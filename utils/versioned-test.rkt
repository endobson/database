#lang racket/base

(require
  "versioned.rkt")

(define cell (make-versioned 'v0 #:num-versions 3))

(versioned-get-value cell)
(versioned-set-value! cell 'v1)
(versioned-set-value! cell 'v2)

(versioned-get-value cell #:version 0)
(versioned-get-value cell #:version 1)
(versioned-get-value cell #:version 2)
(versioned-get-value cell)


(versioned-set-value! cell 'v3)
(versioned-set-value! cell 'v4)

(versioned-get-value cell #:version 0)
(versioned-get-value cell #:version 1)
(versioned-get-value cell #:version 2)
(versioned-get-value cell #:version 3)
(versioned-get-value cell #:version 4)
(versioned-get-value cell)
