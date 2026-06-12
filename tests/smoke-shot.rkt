#lang racket/gui
(require "../game.rkt")
(define f (start-game #:name "確認用" #:bots 4))
(new timer% [interval 3000] [just-once? #t]
     [notify-callback
      (λ ()
        (define canvas (car (send f get-children)))
        (send canvas snapshot "/tmp/apex-view.png")
        (send f show #f)
        (displayln "snapshot saved")
        (exit 0))])
