;;; Tests for SRFI 166 (monadic formatting). The old port had no test file, so these cases
;;; are written from the SRFI's examples and from the documented behaviour of each formatter.
(import (scheme base) (srfi 64) (srfi 166))

(test-begin "srfi 166")

(test-group "show and output"
  (test-equal "Hello world\n" (show #f "Hello " "world" nl))
  (test-equal "42" (show #f (displayed 42)))
  (test-equal "\"abc\"" (show #f (written "abc")))
  (test-equal "(1 \"a\" #\\b)" (show #f (written-simply '(1 "a" #\b))))
  (test-equal "abc" (show #f "a" "b" "c"))
  (test-equal "" (show #f))
  (test-equal "     x" (show #f (space-to 5) "x"))
  (test-equal "ABC" (show #f (upcased "abc"))))

(test-group "writing to a port"
  (let ((port (open-output-string)))
    (show port "to " "port")
    (test-equal "to port" (get-output-string port))))

(test-group "numbers"
  (test-equal "ff" (show #f (numeric 255 16)))
  (test-equal "101" (show #f (with ((radix 2)) (numeric 5))))
  (test-equal "1,234,567" (show #f (numeric/comma 1234567))))

(test-group "padding and trimming"
  (test-equal "   ab" (show #f (padded 5 "ab")))
  (test-equal "ab   " (show #f (padded/right 5 "ab")))
  (test-equal "  ab  " (show #f (padded/both 6 "ab")))
  (test-equal "*****ab" (show #f (with ((pad-char #\*)) (padded 7 "ab"))))
  (test-equal "abc" (show #f (trimmed/right 3 "abcdef")))
  (test-equal "abc" (show #f (fitted/right 3 "abcdef")))
  (test-equal "ab " (show #f (fitted/right 3 "ab"))))

(test-group "joining"
  (test-equal "1, 2, 3" (show #f (joined displayed '(1 2 3) ", ")))
  (test-equal "-1-2" (show #f (joined/prefix displayed '(1 2) "-"))))

(test-group "terminal width"
  (test-equal 3 (string-terminal-width "abc"))
  (test-equal 0 (string-terminal-width "")))

(test-end "srfi 166")
