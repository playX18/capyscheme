;;; SRFI 143 tests, ported from the smoke test that came with the old port, in SRFI 64 form.
(import (scheme base) (scheme char) (scheme file) (scheme write) (srfi 64) (srfi 143))

(test-begin "srfi 143")

(test-assert "compare" (and (fx<? 1 2) (fx=? 3 3) (fx>=? 4 4 3)))
(test-assert "arith" (and (= (fx+ 2 3) 5) (= (fx- 10 4) 6) (= (fx* 3 4) 12)
                    (= (fxneg 5) -5) (= (fxabs -5) 5) (= (fxsquare 4) 16)))
(test-assert "div" (and (= (fxquotient 13 4) 3) (= (fxremainder 13 4) 1)))
(test-assert "sqrt" (= (fxsqrt 17) 4))
(test-assert "carry"
  (let-values (((s c) (fx+/carry 1 2 3))) (and (= s 6) (= c 0))))
(test-assert "carry-overflow"
  (let-values (((s c) (fx+/carry fx-greatest 1 0)))
    (and (fixnum? s) (= (+ (* c (expt 2 fx-width)) s) (+ fx-greatest 1)))))
(test-assert "bitwise"
  (and (= (fxand #b1100 #b1010) #b1000)
       (= (fxior #b1100 #b1010) #b1110)
       (= (fxxor #b1100 #b1010) #b0110)
       (= (fxnot 0) -1)))
(test-assert "shift"
  (and (= (fxarithmetic-shift-left 1 4) 16)
       (= (fxarithmetic-shift-right 17 2) 4)
       (= (fxarithmetic-shift 1 -1) 0)))
(test-assert "bits"
  (and (= (fxbit-count #b10111) 4)
       (= (fxlength #b10111) 5)
       (fxbit-set? 2 #b10100)
       (not (fxbit-set? 1 #b10100))
       (= (fxfirst-set-bit #b10100) 2)
       (= (fxfirst-set-bit 0) -1)
       (= (fxbit-field #b110110 1 4) #b011)
       (= (fxcopy-bit 1 #b1000 1) #b1010)))
(test-assert "if" (= (fxif #b1100 #b1010 #b0101) #b1001))
(test-assert "rotate" (= (fxbit-field-rotate #b0001 1 0 4) #b0010))
(test-assert "reverse" (= (fxbit-field-reverse #b1101 0 4) #b1011))
(test-assert "minmax" (and (= (fxmax 1 5 3) 5) (= (fxmin 1 5 3) 1)))
(test-assert "preds" (and (fxzero? 0) (fxpositive? 1) (fxnegative? -1) (fxodd? 3) (fxeven? 4)))

(test-end "srfi 143")
