#lang racket/gui
;; 合成キーイベントでプレイヤーを操作し、スプライト描画とエイムアシストを確認
(require "../game.rkt")
(define f (start-game #:name "確認用" #:bots 4))
(define canvas (car (send f get-children)))
(define (press k)   (send canvas on-char (new key-event% [key-code k])))
(define (release k) (send canvas on-char (new key-event% [key-code 'release]
                                              [key-release-code k])))
(define n 0)
;; 左旋回しながら射撃し続け、1秒ごとにスナップショット
(press 'left)
(press #\space)
(new timer% [interval 1000]
     [notify-callback
      (λ ()
        (set! n (add1 n))
        (send canvas snapshot (format "/tmp/apex-drive~a.png" n))
        (when (= n 7)
          (send f show #f)
          (displayln "drive test done")
          (exit 0)))])
