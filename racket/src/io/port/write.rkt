#lang racket/base
(require racket/fixnum
         "../common/class.rkt"
         "../common/internal-error.rkt"
         "../host/thread.rkt"
         "port.rkt"
         "output-port.rkt"
         "lock.rkt"
         "count.rkt"
         "check.rkt")

(provide write-some-bytes)

(define (write-some-bytes who out bstr start end
                          #:copy-bstr? [copy-bstr? #t]
                          #:buffer-ok? [buffer-ok? #f]
                          #:zero-ok? [zero-ok? #f]
                          #:enable-break? [enable-break? #f])
  (let try-again ([out out] [extra-count-outs null])
    (port-lock out)
    (cond
      [(and buffer-ok? (fx= start end))
       (check-not-closed who out)
       (port-unlock out)
       0]
      [else
       (define buffer (core-port-buffer out))
       (define buf-pos (direct-pos buffer))
       (define buf-end (direct-end buffer))
       (cond
         [(and buffer-ok? (buf-pos . fx< . buf-end))
          ;; Copy bytes directly to buffer
          (define v (fxmin (fx- buf-end buf-pos) (fx- end start)))
          (bytes-copy! (direct-bstr buffer) buf-pos bstr start (fx+ start v))
          (set-direct-pos! buffer (fx+ buf-pos v))
          (when (or (pair? extra-count-outs) (core-port-count out))
            (port-count-all! out extra-count-outs v bstr start))
          (port-unlock out)
          v]
         [else
          (check-not-closed who out)
          (define write-out (method core-output-port out write-out))
          (cond
            [(procedure? write-out)
             ;; An empty write is a flush request, and it must not block if `zero-ok?`
             (define flush? (fx= start end))
             (define nonbuffer/nonblock? (if flush? zero-ok? (not buffer-ok?)))
             (define v (write-out out bstr start end nonbuffer/nonblock? enable-break? copy-bstr? #f))
             (let result-loop ([v v])
               (cond
                 [(not v)
                  (port-unlock out)
                  (if zero-ok?
                      0
                      (try-again out extra-count-outs))]
                 [(and flush? (eqv? v 0))
                  (port-unlock out)
                  0]
                 [(exact-positive-integer? v)
                  (port-count-all! out extra-count-outs v bstr start)
                  (port-unlock out)
                  v]
                 [(evt? v)
                  (port-unlock out)
                  (cond
                    [zero-ok? 0]
                    [else
                     (define new-v (if enable-break?
                                       (sync/enable-break v)
                                       (sync v)))
                     (port-lock out)
                     (result-loop new-v)])]
                 [else
                  (port-unlock out)
                  (internal-error (format "write-some-bytes: weird result ~s for ~s ~s ~s at ~s" v bstr start end out))]))]
            [else
             (port-unlock out)
             (try-again (->core-output-port write-out) (cons out extra-count-outs))])])])))
