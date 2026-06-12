#lang racket/gui
;; ホストの目の前に偽プレイヤーを置いて人型スプライト描画を確認
(require "../game.rkt" "../net.rkt" racket/match)
(define h (start-host "ホスト"))
(define c (start-client "127.0.0.1" "ニンゲン"))
(define f (start-game #:net h #:name "ホスト"))
(define canvas (car (send f get-children)))
;; ホストの st を受けて、その正面3タイルに自分を配置し続ける
(void
 (thread
  (λ ()
    (let loop ()
      (for ([m (net-poll! c)])
        (match m
          [(list 'net-from 0 (list 'st 0 _ x y a _ ...))
           (net-send! c (list 'st 1 "ニンゲン"
                              (+ x (* 3.0 (cos a))) (+ y (* 3.0 (sin a)))
                              (+ a 3.14159) #t 80 30 0 0 0))]
          [_ (void)]))
      (sleep 0.05)
      (loop)))))
(define n 0)
(new timer% [interval 800]
     [notify-callback
      (λ ()
        (set! n (add1 n))
        (send canvas snapshot (format "/tmp/apex-h~a.png" n))
        (when (= n 4)
          (send f show #f)
          (net-stop! c) (net-stop! h)
          (displayln "sprite test done")
          (exit 0)))])
