#lang racket/base

(require
  data/mvar
  racket/contract
  racket/list
  racket/match)

(provide
  make-event-stream
  make-broadcaster)

; (define (make-broadcaster init)
;   (define current (box (cons init (mvar))))
; 
;   (define (shift-current!)
;     (define current-node (unbox current))
;     (define next-node (unbox (cdr current-node)))
;     (when next-node
;       (unless (box-cas! current current-node next-node)
;         (shift-current!))))
; 
;   (define (add-value v)
;     (define new-node (cons v (box #f)))
;     (let loop ([node (unbox current)])
;       (define next (cdr current-node))
;       (define next-node (unbox next))
;       (if next-node
;           (loop next-node)
;           (let ([success (box-cas! next #f new-node)])
;             (shift-current!)))))
; 
; 
;   (define (get-updates)
; 
; 
; 
; 
;   (values
;     (lambda (next)
;       (define next-box (box (cons next #f)))
;       (let loop
;         (define tip (unbox cunn
      

(define (event-stream/c c)
  (evt/c c (recursive-contract (event-stream/c c))))


(define (make-event-stream chan)
  (define mv (make-mvar))
  (thread
    (lambda ()
      (let loop ([mv mv])
        (define v (sync chan))
        (define mv-next (make-mvar))
        (mvar-put! mv (list v mv-next))
        (loop mv-next))))
  (define (wrap mv)
    (wrap-evt (mvar-peek-evt mv)
      (match-lambda [(list v mv-next) (values v (wrap mv-next))])))
  (wrap mv))


(define (make-broadcaster es)
  (define current (box es))
  (define wb (make-weak-box current))
  (define executor (make-will-executor))
  (will-register executor current void)
  (thread
    (lambda ()
      (let loop ([es es])
        (sync
          (handle-evt es
            (lambda (_ es2)
              (define current (weak-box-value wb))
              (set-box! current es2)
              (loop es2)))
          (handle-evt executor
            (lambda (_) (will-execute executor)))))))


  (lambda () (unbox current)))

(define (event-stream->list es)
  (sync/timeout
    (lambda () empty)
    (handle-evt es
      (lambda (v es) (cons v (event-stream->list es))))))





;(struct event-stream (evt)
;  #:property prop:evt 1)
;
;(define (event-strea




;; make-broadcaster : () -> (values BroadcasterW BroadcasterR)
;; broadcaster-write : BroadcasterW Value -> Void
;; broadcaster-listen : BroadcasterR -> BroadcasterEvent
;; (sync BroadcasterEvent) : Value
;; 
;;

