#lang racket/base
(require
  racket/file
  rackunit
  setup/parallel-build)

(check-exn exn:fail:contract? (λ () (parallel-compile ".")))
(check-exn exn:fail:contract? (λ () (parallel-compile-files (list) #:worker-count 2.5)))
(check-exn exn:fail:contract? (λ () (parallel-compile-files (list) #:handler 5)))

(define temporary-directory (make-temporary-file "parallel-build~a" 'directory))
(check-false (parallel-compile-files (list temporary-directory)))
(check-false (parallel-compile-files (list (build-path temporary-directory "new-directory" ".."))))
(delete-directory/files temporary-directory)

;; A break stops the build even if a worker's compile-time code ignores breaks
(let ()
  (define dir (make-temporary-file "parallel-build~a" 'directory))
  (define f (build-path dir "ignores-break.rkt"))
  (call-with-output-file f
    (λ (o) (write '(module ignores-break racket/base
                     (require (for-syntax racket/base))
                     (begin-for-syntax
                       (let loop ()
                         (with-handlers ([exn:break? void]) (sync never-evt))
                         (loop))))
                  o)))
  (define t (thread (λ () (parallel-compile-files (list f) #:worker-count 1))))
  (sleep 2)
  (break-thread t)
  (check-not-false (sync/timeout 30 t))
  (delete-directory/files dir))
