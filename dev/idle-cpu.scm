(import (rnrs) (capy concurrency) (core thread))
(define mode (caddr (command-line)))
(define (is? s) (string=? mode s))
(cond
  [(is? "pinned") (pin (main-worker))]
  [(is? "blocked")
   (let ([ch (make-channel 0)])
     (do ([i 0 (+ i 1)]) ((= i 4)) (go (lambda () (channel-recv ch)))))]
  [(is? "sleepers")
   (do ([i 0 (+ i 1)]) ((= i 4)) (go (lambda () (let loop () (sleep 0.05) (loop)))))]
  [(is? "timeout")
   (let ([ch (make-channel 0)])
     (go (lambda () (let loop () (channel-recv/timeout ch 0.05) (loop)))))]
  [else (display "modes: pinned blocked sleepers timeout\n")])
(sleep (if (> (length (command-line)) 3) (string->number (cadddr (command-line))) 6))
