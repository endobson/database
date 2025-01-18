#lang racket/base

(require
  racket/port
  racket/list
  racket/string
  racket/match)

(provide (all-defined-out))

(define (write-value v p)
  (match v
    [#f (write-byte #xC2 p)]
    [#t (write-byte #xC3 p)]
    ['nil (write-byte #xC0 p)]
    [(? exact-integer? v)
     (cond
       [(<= 0 v 127)
        (write-byte v p)]
       [else 'write-value "Integer out of range"])]
    [(? list? l)
     (define len (length l))
     (cond
       [(< len 16)
        (write-byte (+ #x90 len) p)]
       [(< len (expt 2 16))
        (write-byte #xdc p)
        (write-bytes (integer->integer-bytes len 2 #f #t))]
       [else
        (error 'write-value "Too long list")])
     (for ([v l])
       (write-value v p))]
    [(? string? s)
     (define len (string-length s))
     (cond
       [(< len 32)
        (write-byte (+ #xa0 len) p)]
       [else
         (error 'write-value "Too long string")])
     (write-string s p)]
    [(? hash? h)
     (define size (hash-count h))
     (cond
       [(< size 16)
        (write-byte (+ #x80 size))]
       [else
         (error 'write-value "Too long map")])
     (for ([(k v) h])
       (write-value k p)
       (write-value v p))]
    ))


(define (read-value p #:eof-allowed? [eof-allowed? #f])
  (define b (read-byte p))
  (cond
    [(eof-object? b) (if eof-allowed? b (error 'read-value "Unexpected EOF."))]
    [(<= 0 b 127) b]
    [(<= #xE0 b) (- b 256)]
    [(= (bitwise-and #xF0 b) #x90)
     (define len (bitwise-and #x0F b))
     (for/list ([i len])
       (read-value p))]
    [(= b #xC0) 'nil]
    [(= b #xC2) #f]
    [(= b #xC3) #t]
    [(= b #xCC) 
     (define data (read-bytes 1 p))
     (integer-bytes->integer data #f #t)]
    [(= b #xCD) 
     (define data (read-bytes 2 p))
     (integer-bytes->integer data #f #t)]
    [(= (bitwise-and #xE0 b) #xA0)
     (define len (bitwise-and #x1F b))
     (bytes->string/utf-8 (read-bytes len p))]
    [(= b #xD9) 
     (define len (read-byte p))
     (bytes->string/utf-8 (read-bytes len p))]
    [(= b #xD9) 
     (define len (read-byte p))
     (bytes->string/utf-8 (read-bytes len p))]
    [(= b #xDC) 
     (define len (integer-bytes->integer (read-bytes 2 p) #f #t))
     (for/list ([i len])
       (read-value p))]
    [(= b #xD4) 
     (define type (read-byte p))
     (define data (read-bytes 1 p))
     (vector 'ext type data)]
    [else
     (error 'read-value "Unknown start byte: ~a" b)]))
