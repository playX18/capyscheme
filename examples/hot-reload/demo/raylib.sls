;;; The few raylib functions the demo needs.

(library (demo raylib)
  (export init-window window-should-close? close-window set-target-fps
    begin-drawing end-drawing clear-background draw-circle draw-rectangle draw-text
    key-pressed? take-screenshot color)
  (import (rnrs) (only (capy) getenv) (core foreign) (core foreign-library))

  ;; Homebrew's directories are not searched by the system loader. RAYLIB names another file.
  (define raylib
    (load-foreign-library
      (or (getenv "RAYLIB")
        (let loop ([paths '("/opt/homebrew/lib/libraylib.dylib"
                             "/usr/local/lib/libraylib.dylib")])
          (cond
            [(null? paths) "libraylib"]
            [(file-exists? (car paths)) (car paths)]
            [else (loop (cdr paths))])))))

  (define-syntax define-c
    (syntax-rules ()
      [(_ name c-name result argument ...)
        (define name
          (foreign-library-function raylib c-name
            #:return result
            #:arguments (list argument ...)))]))

  ;; `Color`, a struct of four bytes passed by value.
  (define rgba (list uint8 uint8 uint8 uint8))

  (define (color r g b) (u8-list->bytevector (list r g b 255)))

  (define-c %init-window "InitWindow" void int int '*)
  (define-c %window-should-close "WindowShouldClose" uint8)
  (define-c close-window "CloseWindow" void)
  (define-c set-target-fps "SetTargetFPS" void int)
  (define-c begin-drawing "BeginDrawing" void)
  (define-c end-drawing "EndDrawing" void)
  (define-c clear-background "ClearBackground" void rgba)
  (define-c %draw-circle "DrawCircle" void int int float rgba)
  (define-c %draw-rectangle "DrawRectangle" void int int int int rgba)
  (define-c %draw-text "DrawText" void '* int int int rgba)
  (define-c %key-pressed "IsKeyPressed" uint8 int)
  (define-c %take-screenshot "TakeScreenshot" void '*)

  (define (pixel n) (exact (round n)))

  (define (init-window width height title)
    (%init-window width height (string->pointer title)))
  (define (window-should-close?) (not (zero? (%window-should-close))))
  (define (draw-circle x y radius c)
    (%draw-circle (pixel x) (pixel y) (inexact radius) c))
  (define (draw-rectangle x y width height c)
    (%draw-rectangle (pixel x) (pixel y) (pixel width) (pixel height) c))
  (define (draw-text text x y size c)
    (%draw-text (string->pointer text) (pixel x) (pixel y) (pixel size) c))
  (define (key-pressed? key) (not (zero? (%key-pressed key))))
  (define (take-screenshot file) (%take-screenshot (string->pointer file))))
