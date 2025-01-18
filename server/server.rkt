#lang racket
(require 
  base64
  "../utils/broadcast-stream.rkt"
  "../utils/vim-msgpack.rkt"
  racket/unix-socket
  web-server/servlet
  web-server/safety-limits
  web-server/servlet-env

  (prefix-in proc-dispatch web-server/dispatchers/dispatch-pathprocedure))

(define pipe-path (getenv "VIM_PIPE"))
(unless pipe-path
  (raise-user-error 'pipe-path "VIM_PIPE is not set"))

(define-values
  (in-port out-port) (unix-socket-connect pipe-path))



(write-value '(0 100 "nvim_buf_attach" (0 #t ())) out-port)
(flush-output out-port)

(define buf (make-bytes 4096))


(define (make-line-buffer)
  (define contents empty)
  (define (update n1 n2 lines)
    (if (= -1 n2) 
        (set! contents lines)
        (let-values ([(split-head split-tail) (split-at contents n2)])
          (set! contents (append (take split-head n1) lines split-tail)))))
  (define (get-contents)
    (string-join contents "\n" #:after-last "\n"))
  (values update get-contents))

(define-values (update-buffer get-buffer) (make-line-buffer))


(define (handle-response m)
  (match m
    [`(2 "nvim_buf_lines_event" ,(list (vector 'ext 0 _) tick l1 l2 data #f))
      (update-buffer l1 l2 data)]
    [`(2 "nvim_buf_changedtick_event" ,_)
     (void)]
    [`(2 "nvim_buf_detach_event" ,_)
     (void)]
    [`(1 100 nil #t)
     (void)]
    [_
     (error 'handle-response "Unknown response: ~v" m)]))


(define broadcast
  (let ([chan (make-channel)])
    (thread
      (lambda ()
        (let loop ()
          ;(displayln "Reading")
          (define buf-amt (read-bytes-avail! buf in-port))
          (unless (eof-object? buf-amt)
            ;(printf "Done reading ~a bytes~n" buf-amt)
            (call-with-input-bytes (subbytes buf 0 buf-amt)
              (lambda (p)
                (let loop2 ()
                  (define message (read-value p #:eof-allowed? #t))
                  (unless (eof-object? message)
                    ;(print message)
                    ;(newline)
                    (handle-response message)
                    (channel-put chan (get-buffer))
                    (loop2)))))
            (loop)))))
    (make-broadcaster (make-event-stream chan))))

 
(define (updates-handler req)
  (response/output
    #:code 200
    #:mime-type #"text/event-stream"
    (lambda (port)
      (let loop ([es (broadcast)])
        (define-values (v es-next) (sync es))
        (write-string (format "data:~a~n~n" (base64-encode v)) port)
        (loop es-next)))))

(define (view-handler req name)
  (response/full
    200 #f (current-seconds) #"text/plain" '()
    (list (string->bytes/utf-8 (get-buffer)))
    ))


(define (eval-handler req name)
  (define ns (make-base-namespace))
  (define code (get-buffer))
  (define p (open-input-string code))
  (define output
    (with-output-to-bytes
      (lambda ()
        (let loop ()
          (define stx (read-syntax 'buffer p))
          (unless (eof-object? stx)
           (eval stx ns)
           (loop))))))


  (response/full
    200 #f (current-seconds) #"text/plain" '()
    (list output)
    ))


(define dispatcher
  (dispatch-case
    [("updates.rkt") updates-handler]
    [("view" (string-arg)) view-handler]
    [("eval" (string-arg)) eval-handler]))
 

(serve/servlet 
  dispatcher
  #:servlet-regexp #rx""
  #:extra-files-paths (list (build-path "htdocs"))
  #:safety-limits 
    (make-safety-limits
      #:response-send-timeout +inf.0)
  #:command-line? #t)



