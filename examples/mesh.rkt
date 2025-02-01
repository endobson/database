#lang racket/base

(require racket/match)

(provide (all-defined-out))

(struct point (x y z))
(struct displacement (x y z))
(struct color (r g b a))

;; vertex
(struct triangle-point (location normal color))
(struct triangle (p1 p2 p3))
(struct quad (p1 p2 p3 p4))
(struct tri-mesh (triangles))

(define (flatten-scene scene)
  (define (rec scene acc)
    (match scene
      [(tri-mesh tris) (append tris acc)]
      [(list) acc]
      [(cons scene scenes)
       (rec scene (rec scenes acc))]))
  (tri-mesh (rec scene null)))


(define (point-components p)
  (match-define (point x y z) p)
  (list x y z))

(define (displacement-components dir)
  (match-define (displacement x y z) dir)
  (list x y z))

(define (color-components c)
  (match-define (color r g b a) c)
  (list r g b a))


(define (triangle-points t)
  (match-define (triangle p1 p2 p3) t)
  (list p1 p2 p3))
