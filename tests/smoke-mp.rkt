#lang racket/gui
;; ホストとクライアントを同時に起動して5秒間対戦状態を動かす
(require "../game.rkt" "../net.rkt")
(define h (start-host "ホスト"))
(define c (start-client "127.0.0.1" "クライアント"))
(printf "クライアントID: ~a\n" (netctx-my-id c))
(define fh (start-game #:net h #:name "ホスト" #:bots 2))
(define fc (start-game #:net c #:name "クライアント"))
(new timer% [interval 5000] [just-once? #t]
     [notify-callback
      (λ ()
        (send fh show #f) (send fc show #f)
        (net-stop! c) (net-stop! h)
        (displayln "スモークテスト(対戦): 5秒間エラーなしで動作")
        (exit 0))])
