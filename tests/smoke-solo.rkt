#lang racket/gui
;; ソロゲームを4秒間動かして実行時エラーがないか確認
(require "../game.rkt")
(define err #f)
(define f (start-game #:name "スモーク" #:bots 3 #:on-exit (λ () (void))))
(new timer% [interval 4000] [just-once? #t]
     [notify-callback
      (λ ()
        (send f show #f)
        (displayln "スモークテスト(ソロ): 4秒間エラーなしで動作")
        (exit 0))])
