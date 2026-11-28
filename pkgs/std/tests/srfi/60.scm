;;; Ported from the old SRFI 60 smoke test, with the SRFI 60 examples.
(import (rnrs) (srfi 64) (srfi 60))

(test-begin "srfi 60")

(test-group "logical operations"
  (test-equal "logand" 8 (logand #b1100 #b1010))
  (test-equal "logand-3" 0 (logand #b1100 #b1010 #b0110))
  (test-equal "logior" 14 (logior #b1100 #b1010))
  (test-equal "logxor" 6 (logxor #b1100 #b1010))
  (test-equal "lognot" -9 (lognot 8))
  (test-equal "lognot-neg" 5 (lognot -6))
  (test-equal "bitwise-if" 10 (bitwise-if #b1100 #b1010 #b0110))
  (test-equal "bitwise-merge" 10 (bitwise-merge #b1100 #b1010 #b0110))
  (test-equal "logtest-f" #f (logtest #b0100 #b1011))
  (test-equal "logtest-t" #t (logtest #b0100 #b0111))
  (test-equal "any-bits" #t (any-bits-set? 1 3))
  (test-equal "bitwise-aliases" '(8 14 6 -9)
    (list (bitwise-and #b1100 #b1010) (bitwise-ior #b1100 #b1010)
          (bitwise-xor #b1100 #b1010) (bitwise-not 8))))

(test-group "counting and lengths"
  (test-equal "logcount" 4 (logcount #b10101010))
  (test-equal "logcount-0" 0 (logcount 0))
  (test-equal "logcount-neg" 1 (logcount -2))
  (test-equal "bit-count-alias" 4 (bit-count #b10101010))
  (test-equal "integer-length" 8 (integer-length #b10101010))
  (test-equal "integer-length-0" 0 (integer-length 0))
  (test-equal "integer-length-neg" 3 (integer-length -8))
  (test-equal "first-set-bit" 3 (first-set-bit 8))
  (test-equal "first-set-bit-0" -1 (first-set-bit 0)))

(test-group "bit fields and shifts"
  (test-equal "logbit-t" #t (logbit? 2 #b1101))
  (test-equal "logbit-f" #f (logbit? 1 #b1101))
  (test-equal "logbit-neg" #t (logbit? 5 -1))
  (test-equal "bit-set-alias" #t (bit-set? 0 1))
  (test-equal "copy-bit-set" #b1101 (copy-bit 2 #b1001 #t))
  (test-equal "copy-bit-clear" #b1001 (copy-bit 2 #b1101 #f))
  (test-equal "bit-field" #b101 (bit-field #b110101 2 5))
  (test-equal "copy-bit-field" #b100011 (copy-bit-field #b111111 #b000 2 5))
  (test-equal "ash-left" 20 (ash 5 2))
  (test-equal "ash-right" 2 (ash 5 -1))
  (test-equal "ash-right-neg" -3 (ash -5 -1))
  (test-equal "arithmetic-shift" 20 (arithmetic-shift 5 2))
  (test-equal "rotate" #b11010 (rotate-bit-field #b01101 1 0 5))
  (test-equal "reverse" #b10110 (reverse-bit-field #b01101 0 5)))

(test-group "lists of bits"
  (test-equal "integer->list" '(#t #t #f) (integer->list 6))
  (test-equal "integer->list-len" '(#f #t #t #f) (integer->list 6 4))
  (test-equal "list->integer" 6 (list->integer '(#t #t #f)))
  (test-equal "booleans->integer" 6 (booleans->integer #t #t #f)))

(test-end "srfi 60")
