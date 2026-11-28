;;; SRFI 112 tests: every inquiry answers a non-empty string.
(import (rnrs) (srfi 64) (srfi 112))

(test-begin "srfi 112")

(define (non-empty-string? x) (and (string? x) (> (string-length x) 0)))

(test-equal "CapyScheme" (implementation-name))
(test-assert (non-empty-string? (implementation-version)))
(test-assert (member (cpu-architecture) '("aarch64" "x86_64" "riscv64" "arm" "x86")))
(test-assert (non-empty-string? (machine-name)))
(test-assert (member (os-name) '("Darwin" "Linux" "FreeBSD" "NetBSD" "OpenBSD")))
(test-assert (non-empty-string? (os-version)))

(test-end "srfi 112")
