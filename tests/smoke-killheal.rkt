#lang racket/gui
;; キル報酬 (全回復 / 一時シールド) の動作確認
(require "../game.rkt" "../net.rkt" racket/match)
(define h (start-host "h"))
(define c (start-client "127.0.0.1" "fake"))
(define f (start-game #:net h #:name "ホスト"))
(define canvas (car (send f get-children)))
(define (snap name) (send canvas snapshot (format "/tmp/apex-kh-~a.png" name)))
;; 偽クライアントは応答処理だけ捨てる
(void (thread (λ () (let loop () (net-poll! c) (sleep 0.1) (loop)))))
;; 1.0s: 30ダメージ与える → シールド50→20
(new timer% [interval 1000] [just-once? #t]
     [notify-callback (λ () (net-send! c '(hit 0 30 1)))])
(new timer% [interval 1400] [just-once? #t]
     [notify-callback (λ () (snap "damaged"))])
;; 1.8s: キル通知 → 全回復するはず
(new timer% [interval 1800] [just-once? #t]
     [notify-callback (λ () (net-send! c '(kill 0 1)))])
(new timer% [interval 2200] [just-once? #t]
     [notify-callback (λ () (snap "healed"))])
;; 2.6s: MAX状態で再キル → 一時シールド+50
(new timer% [interval 2600] [just-once? #t]
     [notify-callback (λ () (net-send! c '(kill 0 1)))])
(new timer% [interval 3000] [just-once? #t]
     [notify-callback (λ () (snap "overshield"))])
;; 3.4s: 60ダメージ → 一時50を全部消費+シールド10だけ削れ、HP無傷のはず
(new timer% [interval 3400] [just-once? #t]
     [notify-callback (λ () (net-send! c '(hit 0 60 1)))])
(new timer% [interval 3800] [just-once? #t]
     [notify-callback
      (λ ()
        (snap "after-hit")
        (send f show #f)
        (net-stop! c) (net-stop! h)
        (displayln "killheal test done")
        (exit 0))])
