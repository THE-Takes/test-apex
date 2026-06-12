#lang racket/gui
;; 前進し続けてBOTとの交戦シーンを撮影
(require "../game.rkt")
(define f (start-game #:name "確認用" #:bots 6))
(define canvas (car (send f get-children)))
(define (press k) (send canvas on-char (new key-event% [key-code k])))
(define (mouse-down)
  (send canvas on-event (new mouse-event% [event-type 'left-down])))

(define (release k)
  (define e (new key-event% [key-code 'release]))
  (send e set-key-release-code k)
  (send canvas on-char e))
(define n 0)
(press #\w)
(mouse-down)
(new timer% [interval 1000]
     [notify-callback
      (λ ()
        (set! n (add1 n))
        ;; 2秒ごとに少し旋回して索敵
        (when (even? n)
          (press 'left)
          (new timer% [interval 400] [just-once? #t]
               [notify-callback
                (λ () (release 'left))]))
        (send canvas snapshot (format "/tmp/apex-b~a.png" n))
        (when (= n 12)
          (send f show #f)
          (displayln "done")
          (exit 0)))])
