(library (demo scene)
  (export frame!)
  (import (rnrs) (demo raylib) (only (capy reload) define-persistent))

  (define background (color 32 26 38))
  (define ball-color (color 255 140 66))
  (define text-color (color 235 235 245))

  (define title "Hello, World!")
  (define ball-count 120)
  (define radius 18)
  (define speed 1.0)
  (define square? #t)


  (define-record-type ball
    (fields (mutable x) (mutable y) (mutable vx) (mutable vy)))

  (define (new-ball i)
    (make-ball (+ 60 (mod (* i 137) 680)) (+ 60 (mod (* i 89) 330))
      (+ 1.5 (mod i 4)) (+ 1.0 (mod (* i 3) 5))))

  (define-persistent balls '())
  (define-persistent frames 0)

  (define (resize list i n)
    (cond
      [(= i n) '()]
      [(null? list) (cons (new-ball i) (resize list (+ i 1) n))]
      [else (cons (car list) (resize (cdr list) (+ i 1) n))]))

  (define (move! b width height)
    (let ([x (+ (ball-x b) (* speed (ball-vx b)))]
          [y (+ (ball-y b) (* speed (ball-vy b)))])
      (when (or (< x radius) (> x (- width radius)))
        (ball-vx-set! b (- (ball-vx b))))
      (when (or (< y radius) (> y (- height radius)))
        (ball-vy-set! b (- (ball-vy b))))
      (ball-x-set! b (max radius (min x (- width radius))))
      (ball-y-set! b (max radius (min y (- height radius))))))

  (define (draw b)
    (if square?
      (draw-rectangle (- (ball-x b) radius) (- (ball-y b) radius)
        (* 2 radius) (* 2 radius) ball-color)
      (draw-circle (ball-x b) (ball-y b) radius ball-color)))

  (define (frame! width height)
    (set! balls (resize balls 0 ball-count))
    (set! frames (+ frames 1))
    (clear-background background)
    (for-each
      (lambda (b)
        (move! b width height)
        (draw b))
      balls)
    (draw-text title 16 14 20 text-color)
    (draw-text (string-append "frame count" (number->string frames)) 16 (- height 30) 20
      text-color)))
