;;; A window that keeps running while `demo/scene.sls` is edited. From the top of the tree:
;;;
;;;   ./stage-2/capy --watch -L examples/hot-reload examples/hot-reload/main.scm
;;;
;;; CAPY_DEMO_FRAMES=n stops after n frames, and saves the last one in the file
;;; CAPY_DEMO_SHOT names.

(import (rnrs) (only (capy) getenv print-condition) (only (capy reload) reload-point)
  (only (core thread) pin main-worker) (demo raylib) (demo scene))

(define width 800)
(define height 450)

(define limit
  (let ([n (getenv "CAPY_DEMO_FRAMES")])
    (and n (string->number n))))

;; Windows belong to the main thread of the process.
(pin (main-worker))

(init-window width height "Capy hot reload")
(set-target-fps 60)

(let loop ([n 1] [failing? #f])
  ;; changed files are applied here, between two frames
  (reload-point)
  (begin-drawing)
  (let ([failed?
          ;; a scene that raises is reported once, and runs again after the next edit
          (guard (c [#t
                      (unless failing?
                        (print-condition c (current-error-port))
                        (flush-output-port (current-error-port)))
                      #t])
            (frame! width height)
            #f)])
    (end-drawing)
    (cond
      [(and limit (>= n limit))
        (let ([shot (getenv "CAPY_DEMO_SHOT")])
          (when shot (take-screenshot shot)))]
      [(not (window-should-close?)) (loop (+ n 1) failed?)])))

(close-window)
