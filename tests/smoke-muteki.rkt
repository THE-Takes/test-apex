#lang racket/gui
;; MUTEKIコマンド + 人型スプライトの確認
(require "../game.rkt")
(define f (start-game #:name "確認用" #:bots 5))
(define canvas (car (send f get-children)))
(define (press k)   (send canvas on-char (new key-event% [key-code k])))
(define (release k)
  (define e (new key-event% [key-code 'release]))
  (send e set-key-release-code k)
  (send canvas on-char e))
(define (tap k) (press k) (release k))
;; 隠しコマンド入力
(for ([k '(#\m #\u #\t #\e #\k #\i)]) (tap k))
;; 前進+射撃しながら撮影
(press #\w)
(press #\space)
(define n 0)
(new timer% [interval 1000]
     [notify-callback
      (λ ()
        (set! n (add1 n))
        (when (even? n)
          (press 'left)
          (new timer% [interval 350] [just-once? #t]
               [notify-callback (λ () (release 'left))]))
        (send canvas snapshot (format "/tmp/apex-m~a.png" n))
        (when (= n 10)
          (send f show #f)
          (displayln "muteki test done")
          (exit 0)))])
