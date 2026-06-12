#lang racket/gui
;; main.rkt — メニュー画面 (エントリポイント)
;;   実行: racket main.rkt
(require "game.rkt" "net.rkt")

(define frame (new frame% [label "Apex Racket Legends"] [width 480]))

(define panel
  (new vertical-panel% [parent frame]
       [border 18] [spacing 8] [alignment '(center top)]))

(new message% [parent panel] [label "Apex Racket Legends"]
     [font (make-font #:size 24 #:weight 'bold)])
(new message% [parent panel] [label "Racket製 ローカル対戦FPS — キーボード視点操作 & エイムアシスト搭載"])

(define name-field
  (new text-field% [parent panel] [label "プレイヤー名"]
       [init-value (format "レジェンド~a" (random 1000))]))

(define bots-slider
  (new slider% [parent panel] [label "BOTの数 (ソロ/ホスト時)"]
       [min-value 0] [max-value 6] [init-value 3]))

(define (pname)
  (define s (string-trim (send name-field get-value)))
  (if (string=? s "") "名無しレジェンド" s))

(define (launch ctx)
  (send frame show #f)
  (start-game #:net ctx
              #:name (pname)
              #:bots (if (or (not ctx) (eq? (netctx-role ctx) 'host))
                         (send bots-slider get-value)
                         0)
              #:on-exit (λ () (send frame show #t))))

(define (try thunk)
  (with-handlers ([exn:fail?
                   (λ (e)
                     (message-box "エラー" (exn-message e) frame '(ok stop)))])
    (thunk)))

(new button% [parent panel] [label "ソロ練習 (BOT戦)"] [min-width 260]
     [callback (λ _ (launch #f))])

(new button% [parent panel] [label "ホストになる (LAN対戦)"] [min-width 260]
     [callback (λ _ (try (λ () (launch (start-host (pname))))))])

(new button% [parent panel] [label "LANのホストを探して参加"] [min-width 260]
     [callback
      (λ _
        (try
         (λ ()
           (define hosts (discover-hosts))
           (cond
             [(null? hosts)
              (message-box "見つかりません"
                           "LAN上にホストが見つかりませんでした。\nホスト側でゲームを開始しているか確認するか、\n「IPを指定して参加」を試してください。"
                           frame)]
             [else
              (define labels
                (for/list ([h hosts]) (format "~a (~a)" (cdr h) (car h))))
              (define idx
                (get-choices-from-user "ホストを選択" "参加するホスト:"
                                       labels frame))
              (when (and idx (not (null? idx)))
                (launch (start-client (car (list-ref hosts (first idx)))
                                      (pname))))]))))])

(new button% [parent panel] [label "IPを指定して参加"] [min-width 260]
     [callback
      (λ _
        (try
         (λ ()
           (define ip (get-text-from-user "参加" "ホストのIPアドレス:"
                                          frame "192.168."))
           (when (and ip (not (string=? (string-trim ip) "")))
             (launch (start-client (string-trim ip) (pname)))))))])

(new message% [parent panel]
     [label "操作: WASD移動 / ←→↑↓視点 / Space射撃 / 詳細は README.md"])
(new message% [parent panel]
     [label (format "あなたのIP: ~a (ホスト時に友達へ伝える用)" (local-ip))])

(send frame show #t)
