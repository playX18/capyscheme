;;; Images: RGBA8 with straight alpha, rows from the top in `image-data`, pixel (x, y) at
;;; 4 (y width + x), red first; colors are #xRRGGBBAA. PNG, BMP and Netpbm files:
;;;   (define img (make-image 320 200 #:color #x000000FF))
;;;   (write-image (image-scale (read-image "photo.png") 64 64) "out.png")
;;; `decode-image`/`encode-image` work on bytes; format procedures: png->image, image->png,
;;; bmp->image, image->bmp, pnm->image, image->ppm, image->pgm. Bad files: `image-format-error?`.

(library (capy image)
  (export make-image image? image-width image-height image-data
    image-copy bytevector->image image->bytevector
    rgba color-red color-green color-blue color-alpha
    image-ref image-set! image-rgba image-set-rgba!
    image-fill! image-blit! image-crop image-scale image-flip
    png->image image->png bmp->image image->bmp pnm->image image->ppm image->pgm
    decode-image encode-image read-image write-image
    &image-format-error image-format-error?)
  (import (except (rnrs) define)
    (rename (only (core kw) new-define) (new-define define))
    (capy image base)
    (capy image png)
    (capy image pnm)
    (capy image bmp))

  ;; The format is recognized by the first bytes.
  (define (decode-image bv)
    (unless (bytevector? bv) (assertion-violation 'decode-image "expected a bytevector" bv))
    (cond
      [(png-bytes? bv) (png->image bv)]
      [(bmp-bytes? bv) (bmp->image bv)]
      [(pnm-bytes? bv) (pnm->image bv)]
      [else (image-format-error 'decode-image "not a PNG, BMP or Netpbm image")]))

  ;; FORMAT: png, bmp, ppm or pgm. #:level is the PNG level.
  (define (encode-image img format #:level [level 6])
    (case format
      [(png) (image->png img #:level level)]
      [(bmp) (image->bmp img)]
      [(ppm) (image->ppm img)]
      [(pgm) (image->pgm img)]
      [else (assertion-violation 'encode-image "the format must be png, bmp, ppm or pgm" format)]))

  (define (read-file path)
    (call-with-port (open-file-input-port path) get-bytevector-all))

  ;; The image in the file at PATH.
  (define (read-image path)
    (let ([bv (read-file path)])
      (if (eof-object? bv)
        (image-format-error 'read-image "the file is empty" path)
        (decode-image bv))))

  (define (extension path)
    (let loop ([i (- (string-length path) 1)])
      (cond
        [(< i 0) ""]
        [(char=? (string-ref path i) #\.) (string-downcase (substring path (+ i 1) (string-length path)))]
        [(char=? (string-ref path i) #\/) ""]
        [else (loop (- i 1))])))

  ;; Replaces the file. #:format is png, bmp, ppm or pgm, by default from the extension.
  ;;   (write-image img "out" #:format 'png #:level 9)
  (define (write-image img path #:format [format #f] #:level [level 6])
    (let ([format (or format
                      (let ([ext (extension path)])
                        (cond
                          [(string=? ext "png") 'png]
                          [(string=? ext "bmp") 'bmp]
                          [(member ext '("ppm" "pnm")) 'ppm]
                          [(string=? ext "pgm") 'pgm]
                          [else (assertion-violation 'write-image
                                  "cannot tell the format from the file name: pass #:format" path)])))])
      (let ([bytes (encode-image img format #:level level)])
        (when (file-exists? path) (delete-file path))
        (call-with-port (open-file-output-port path)
          (lambda (port) (put-bytevector port bytes)))))))
