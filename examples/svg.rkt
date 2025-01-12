#lang racket
(require 
  web-server/safety-limits
  web-server/servlet
  web-server/servlet-env
  xml)


(define (svg-example req)
  (response/full
    200 #f (current-seconds) #"image/svg+xml" 
    '()
    (list
      (string->bytes/utf-8
        (xexpr->string
          '(svg ((height "500") (width "500") (xmlns "http://www.w3.org/2000/svg"))
             (text ((x "10") (y "40")) "foo")
             (text ((x "10") (y "80")) "foo")
             (text ((x "10") (y "120")) "foo")
             (text ((x "10") (y "160")) "foo")
             (text ((x "10") (y "200")) "foo")
             (rect ((x "50") (y "40") (width "50") (height "50")))

             ))))))




(serve/servlet 
  svg-example
  #:servlet-regexp #rx""
  #:safety-limits 
    (make-safety-limits
      #:response-send-timeout +inf.0)
  #:command-line? #t)
