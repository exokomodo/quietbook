;;; QuietBook — the cartridge entrypoint. Everything happens in (quietbook shell).
(import (scheme base)
        (quietbook shell))

(define shell #f)

(define (km-init) (set! shell (shell-init)))
(define (km-update dt) (shell-update! shell dt))
(define (km-draw) (shell-draw shell))
