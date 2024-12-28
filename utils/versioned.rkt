#lang racket/base

(require
  data/mvar
  racket/match)

(provide
  make-versioned
  versioned-get-value
  versioned-set-value!)

; make-versioned : A -> (Versioned A)
; get-current-version : Versioned A -> Version
; get-value : Versioned A -> Maybe Version -> A
; set-value! : (Versioned A) -> A -> Version

(struct exposed (thread))
(struct internal (entries [current #:mutable] num-versions))

(struct req (resp))
(struct get-value-req req (version))
(struct update-value-req req (val version))

(define (make-versioned val #:num-versions [num-versions #f])
  (define t
    (thread
      (lambda ()
        (define state (internal (make-hash (list (cons 0 val))) 0 num-versions))
        (let loop ()
          (match-define (internal entries cur-version num-versions) state)
          (match (thread-receive)
            [(get-value-req resp req-version)
             (define version (or req-version cur-version))
             (mvar-put! resp (hash-ref entries version #f))]
            [(update-value-req resp val version)
             (cond
               [(and version (not (equal? version cur-version)))
                (mvar-put! resp #f)]
               [else
                (define next-version (add1 cur-version))
                (set-internal-current! state next-version)
                (hash-set! entries next-version val)
                (when num-versions
                  (hash-remove! entries (- next-version num-versions)))
                (mvar-put! resp next-version)])])
          (loop)))))
  (exposed t))


(define (versioned-get-value v #:version [version #f])
  (define res (make-mvar))
  (thread-send (exposed-thread v) (get-value-req res version))
  (mvar-peek res))

(define (versioned-set-value! ver val)
  (define res (make-mvar))
  (thread-send (exposed-thread ver) (update-value-req res val #f))
  (mvar-peek res))

