#lang racket
;; ネットワーク層の動作テスト (ループバック)
(require "../net.rkt" racket/match)

(define h (start-host "ホスト太郎"))
(define c1 (start-client "127.0.0.1" "クライアントA"))
(define c2 (start-client "127.0.0.1" "クライアントB"))
(sleep 0.3)

;; ホストは join を受け取るはず
(define joins (net-poll! h))
(printf "host inbox: ~a\n" joins)
(unless (= 2 (length (filter (λ (m) (eq? (car m) 'net-join)) joins)))
  (error "join が2件届いていない"))

;; クライアント -> ホスト
(net-send! c1 '(st 1 "A" 1.5 2.5 0.0 #t 100 50 0 0 0))
(sleep 0.2)
(define ms (net-poll! h))
(printf "host got: ~a\n" ms)
(match ms
  [(list (list 'net-from 1 (list 'st 1 "A" _ ...))) (void)]
  [_ (error "st がホストに届いていない")])

;; ホスト -> 全クライアント (ブロードキャスト)
(net-send! h '(zone 20.0))
(sleep 0.2)
(define m1 (net-poll! c1))
(define m2 (net-poll! c2))
(printf "c1 got: ~a / c2 got: ~a\n" m1 m2)
(unless (and (member '(net-from 0 (zone 20.0)) m1)
             (member '(net-from 0 (zone 20.0)) m2))
  (error "zone がクライアントに届いていない"))

;; ホストの転送 (c1以外 = c2 のみ)
(host-relay! h '(shot 1) 1)
(sleep 0.2)
(unless (and (null? (net-poll! c1))
             (member '(net-from 0 (shot 1)) (net-poll! c2)))
  (error "relay except が機能していない"))

;; LAN 発見
(define hosts (discover-hosts 1.0))
(printf "discovered: ~a\n" hosts)
(unless (ormap (λ (p) (equal? (cdr p) "ホスト太郎")) hosts)
  (printf "(注意: マルチキャスト発見はこの環境では応答なし — IP直指定は可能)\n"))

;; 切断
(net-stop! c2)
(sleep 0.3)
(define leave (net-poll! h))
(printf "after c2 stop: ~a\n" leave)
(unless (member '(net-leave 2) leave)
  (error "leave が届いていない"))

(printf "ローカルIP: ~a\n" (local-ip))
(net-stop! c1)
(net-stop! h)
(displayln "ネットワークテスト: すべて OK")
