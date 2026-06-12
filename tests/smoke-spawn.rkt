#lang racket/gui
;; 複数人マッチ開始時にスポーンが重複しないことを確認
(require "../game.rkt" "../net.rkt" racket/match)
(define h (start-host "h"))
(define c1 (start-client "127.0.0.1" "c1"))
(define c2 (start-client "127.0.0.1" "c2"))
(define probe (start-client "127.0.0.1" "probe"))
(define fh (start-game #:net h #:name "H"))
(define f1 (start-game #:net c1 #:name "C1"))
(define f2 (start-game #:net c2 #:name "C2"))
(define pos (make-hash))
(void
 (thread
  (λ ()
    (let loop ()
      (for ([m (net-poll! probe)])
        (match m
          [(list 'net-from 0 (list 'st id _ x y _ ...))
           (unless (hash-has-key? pos id)
             (hash-set! pos id (cons x y)))]
          [_ (void)]))
      (sleep 0.05)
      (loop)))))
(new timer% [interval 3000] [just-once? #t]
     [notify-callback
      (λ ()
        (printf "初期位置: ~a\n" (sort (hash->list pos) < #:key car))
        (define ps (for/list ([i '(0 1 2)]) (hash-ref pos i #f)))
        (define ok
          (and (andmap values ps)
               (for*/and ([a ps] [b ps] #:unless (eq? a b))
                 (> (+ (abs (- (car a) (car b)))
                       (abs (- (cdr a) (cdr b))))
                    5.0))))
        (for ([f (list fh f1 f2)]) (send f show #f))
        (displayln (if ok "スポーン分離: OK" "NG: スポーンが重複している"))
        (exit (if ok 0 1)))])
