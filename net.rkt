#lang racket
;; net.rkt — ローカル通信システム
;;   ・TCP によるホスト/クライアント型のゲーム通信 (S式を1行ずつ送受信)
;;   ・UDP マルチキャストによる LAN 上のホスト自動発見
(require racket/tcp racket/udp racket/async-channel racket/match)

(provide start-host start-client
         net-send! host-relay! net-poll! net-stop!
         discover-hosts local-ip
         netctx? netctx-role netctx-my-id)

(define GAME-PORT 27315)
(define DISC-PORT 27316)
(define MCAST-ADDR "239.255.73.99")

;; role      : 'host または 'client
;; my-id     : ホスト=0 / クライアントはホストから割り当て
;; inbox     : ゲームループが net-poll! で読む受信キュー
;;             ('net-join id name) ('net-leave id) ('net-from id msg)
;; clients   : ホストのみ。id -> 出力ポート
;; cout      : クライアントのみ。ホストへの出力ポート
(struct netctx (role [my-id #:mutable] inbox clients sem cout cust))

(define (write-msg ctx out msg)
  (call-with-semaphore
   (netctx-sem ctx)
   (λ ()
     (with-handlers ([exn:fail? (λ (e) #f)])
       (write msg out)
       (newline out)
       (flush-output out)
       #t))))

(define (safe-read in)
  (with-handlers ([exn:fail? (λ (e) eof)])
    (read in)))

;; ---------------- ホスト ----------------

(define (start-host player-name)
  (define cust (make-custodian))
  (parameterize ([current-custodian cust])
    (define listener (tcp-listen GAME-PORT 8 #t #f))
    (define inbox (make-async-channel))
    (define ctx (netctx 'host 0 inbox (make-hash) (make-semaphore 1) #f cust))
    (define next-id (box 1))
    (start-discovery-responder player-name)
    (thread
     (λ ()
       (let loop ()
         (define-values (in out) (tcp-accept listener))
         (thread (λ () (serve-client ctx next-id in out)))
         (loop))))
    ctx))

(define (serve-client ctx next-id in out)
  (define hello (safe-read in))
  (match hello
    [(list 'hello name)
     (define id
       (call-with-semaphore (netctx-sem ctx)
                            (λ ()
                              (define i (unbox next-id))
                              (set-box! next-id (add1 i))
                              i)))
     (write-msg ctx out (list 'welcome id))
     (hash-set! (netctx-clients ctx) id out)
     (async-channel-put (netctx-inbox ctx) (list 'net-join id name))
     (let loop ()
       (define m (safe-read in))
       (cond
         [(eof-object? m)
          (hash-remove! (netctx-clients ctx) id)
          (async-channel-put (netctx-inbox ctx) (list 'net-leave id))]
         [else
          (async-channel-put (netctx-inbox ctx) (list 'net-from id m))
          (loop)]))]
    [_
     (with-handlers ([exn:fail? void])
       (close-input-port in)
       (close-output-port out))]))

;; ---------------- クライアント ----------------

(define (start-client host player-name)
  (define cust (make-custodian))
  (parameterize ([current-custodian cust])
    (define-values (in out)
      (with-handlers ([exn:fail?
                       (λ (e)
                         (custodian-shutdown-all cust)
                         (error 'start-client
                                "ホスト ~a に接続できませんでした: ~a"
                                host (exn-message e)))])
        (tcp-connect host GAME-PORT)))
    (define inbox (make-async-channel))
    (define ctx (netctx 'client #f inbox #f (make-semaphore 1) out cust))
    (write-msg ctx out (list 'hello player-name))
    ;; welcome をタイムアウト付きで待つ
    (define ch (make-channel))
    (thread (λ () (channel-put ch (safe-read in))))
    (define w (sync/timeout 5 ch))
    (match w
      [(list 'welcome id)
       (set-netctx-my-id! ctx id)
       (thread
        (λ ()
          (let loop ()
            (define m (safe-read in))
            (cond
              [(eof-object? m)
               (async-channel-put inbox (list 'net-leave 0))]
              [else
               (async-channel-put inbox (list 'net-from 0 m))
               (loop)]))))
       ctx]
      [_
       (custodian-shutdown-all cust)
       (error 'start-client "ホストからの応答がありませんでした")])))

;; ---------------- 送受信 API ----------------

;; ホスト: 全クライアントへ送信 / クライアント: ホストへ送信
(define (net-send! ctx msg)
  (when ctx
    (if (eq? (netctx-role ctx) 'host)
        (host-relay! ctx msg #f)
        (write-msg ctx (netctx-cout ctx) msg))))

;; ホスト専用: except 以外の全クライアントへ転送
(define (host-relay! ctx msg except)
  (when (and ctx (eq? (netctx-role ctx) 'host))
    (for ([p (hash->list (netctx-clients ctx))])
      (unless (equal? (car p) except)
        (write-msg ctx (cdr p) msg)))))

;; 受信キューを全部取り出す
(define (net-poll! ctx)
  (if ctx
      (let loop ([acc '()])
        (define m (async-channel-try-get (netctx-inbox ctx)))
        (if m (loop (cons m acc)) (reverse acc)))
      '()))

(define (net-stop! ctx)
  (when ctx
    (custodian-shutdown-all (netctx-cust ctx))))

;; ---------------- LAN ホスト発見 ----------------

;; ホスト側: "APEX?" に "APEX!<名前>" で応答するスレッド
(define (start-discovery-responder name)
  (with-handlers ([exn:fail? (λ (e) #f)])
    (define s (udp-open-socket))
    (udp-bind! s #f DISC-PORT #t)
    (with-handlers ([exn:fail? void])
      (udp-multicast-join-group! s MCAST-ADDR #f))
    (define buf (make-bytes 256))
    (thread
     (λ ()
       (let loop ()
         (define-values (n host port) (udp-receive! s buf))
         (when (and (>= n 5) (bytes=? (subbytes buf 0 5) #"APEX?"))
           (with-handlers ([exn:fail? void])
             (udp-send-to s host port
                          (bytes-append #"APEX!" (string->bytes/utf-8 name)))))
         (loop))))))

;; 自分の /24 サブネットのブロードキャストアドレス (例: 192.168.1.255)
(define (subnet-broadcast)
  (with-handlers ([exn:fail? (λ (e) #f)])
    (define ip (local-ip))
    (match (string-split ip ".")
      [(list a b c _) (string-join (list a b c "255") ".")]
      [_ #f])))

;; クライアント側: LAN にいるホストの一覧 ((ip . 名前) ...) を返す
(define (discover-hosts [wait-sec 1.2])
  (with-handlers ([exn:fail? (λ (e) '())])
    (define s (udp-open-socket))
    (udp-bind! s #f 0)
    (for ([addr (filter values
                        (list MCAST-ADDR "255.255.255.255"
                              (subnet-broadcast) "127.0.0.1"))])
      (with-handlers ([exn:fail? void])
        (udp-send-to s addr DISC-PORT #"APEX?")))
    (define buf (make-bytes 256))
    (define deadline (+ (current-inexact-milliseconds) (* wait-sec 1000)))
    (define result
      (let loop ([acc '()])
        (define left (/ (- deadline (current-inexact-milliseconds)) 1000.0))
        (cond
          [(<= left 0) (reverse acc)]
          [else
           (define r (sync/timeout left (udp-receive!-evt s buf)))
           (cond
             [(not r) (loop acc)]
             [else
              (match-define (list n host port) r)
              (if (and (>= n 5) (bytes=? (subbytes buf 0 5) #"APEX!"))
                  (loop (cons (cons host
                                    (bytes->string/utf-8 (subbytes buf 5 n)))
                              acc))
                  (loop acc))])])))
    (udp-close s)
    (remove-duplicates result #:key car)))

;; 自分の LAN 上の IP アドレス (ホストが友達に教える用)
(define (local-ip)
  (with-handlers ([exn:fail? (λ (e) "不明")])
    (define s (udp-open-socket))
    (udp-connect! s "8.8.8.8" 53)
    (define-values (la lp ra rp) (udp-addresses s #t))
    (udp-close s)
    la))
