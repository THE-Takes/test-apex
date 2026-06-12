#lang racket/gui
;; game.rkt — Apex Racket Legends ゲーム本体
;;   レイキャスティングによる疑似3D描画 / キーボード視点操作 / エイムアシスト
;;   武器・シールド・BOT・LAN対戦
(require racket/math racket/match
         "maps.rkt" "net.rkt" "mouselock.rkt")

(provide start-game)

;; ---------------- 定数 ----------------
(define VIEW-W 960)
(define VIEW-H 540)
(define COLW 2)                          ; 1レイあたりの描画幅(px)
(define NCOLS (quotient VIEW-W COLW))
(define FOV (degrees->radians 72))
(define HALF-FOV (/ FOV 2))
(define TICK-MS 33)
(define WALL-SCALE (* VIEW-H 1.15))
(define KILL-TARGET 10)                  ; この数キルしたらチャンピオン
(define MAX-HP 100)
(define MAX-SH 50)
(define MAX-CELLS 9)                     ; 回復セルの所持上限
(define CELL-REGEN-MS 15000.0)           ; 回復セルが増える間隔
(define JUMP-V 2.6)                      ; ジャンプ初速 (タイル/秒)
(define GRAVITY 9.0)                     ; 重力加速度 (タイル/秒^2)
(define MOUSE-SENS 0.0032)               ; マウス感度 (rad/px)
(define MOUSE-PITCH-SENS 0.7)            ; マウスの上下視点感度 (px/px)
(define RECENTER-MARGIN 90)              ; この距離まで端に近づいたら中央へワープ

;; 武器: 名前 ダメージ 発射間隔ms 装弾数 リロードms 拡散rad
(struct wpn (name dmg interval mag reload spread) #:transparent)
(define WEAPONS
  (vector (wpn "R-301 カービン" 13 110 18 1700 0.014)
          (wpn "ウィングマン"   45 520  6 2100 0.022)))

(define (now-ms) (current-inexact-milliseconds))

(define (norm-ang a)
  (cond [(> a pi)     (norm-ang (- a (* 2 pi)))]
        [(< a (- pi)) (norm-ang (+ a (* 2 pi)))]
        [else a]))

(define (dist2 x1 y1 x2 y2)
  (let ([dx (- x2 x1)] [dy (- y2 y1)])
    (+ (* dx dx) (* dy dy))))
(define (dist x1 y1 x2 y2)
  (sqrt (dist2 x1 y1 x2 y2)))

;; DDA レイキャスト: (values レイ方向距離 side)  side: 0=縦壁 1=横壁
(define (cast-ray x y a)
  (define dx (cos a))
  (define dy (sin a))
  (define ddx (if (< (abs dx) 1e-9) 1e30 (abs (/ 1.0 dx))))
  (define ddy (if (< (abs dy) 1e-9) 1e30 (abs (/ 1.0 dy))))
  (define mx0 (exact-floor x))
  (define my0 (exact-floor y))
  (define stx (if (< dx 0) -1 1))
  (define sty (if (< dy 0) -1 1))
  (define sdx0 (if (< dx 0) (* (- x mx0) ddx) (* (- (+ mx0 1) x) ddx)))
  (define sdy0 (if (< dy 0) (* (- y my0) ddy) (* (- (+ my0 1) y) ddy)))
  (let loop ([mx mx0] [my my0] [sdx sdx0] [sdy sdy0] [n 0])
    (cond
      [(> n 90) (values 60.0 0)]
      [(< sdx sdy)
       (define nmx (+ mx stx))
       (if (wall? nmx my)
           (values (max 0.02 sdx) 0)
           (loop nmx my (+ sdx ddx) sdy (add1 n)))]
      [else
       (define nmy (+ my sty))
       (if (wall? mx nmy)
           (values (max 0.02 sdy) 1)
           (loop mx nmy sdx (+ sdy ddy) (add1 n)))])))

;; 2点間に壁がないか
(define (los? x1 y1 x2 y2)
  (define d (dist x1 y1 x2 y2))
  (define-values (wd _side) (cast-ray x1 y1 (atan (- y2 y1) (- x2 x1))))
  (> wd (- d 0.05)))

;; ---------------- 色 ----------------
(define (col r g b) (make-object color% r g b))

(define PCOLORS
  (vector (col 235  90  90) (col  90 170 240) (col  95 205 125) (col 235 205  80)
          (col 205 115 235) (col  95 215 215) (col 240 145  65) (col 165 165 245)))
(define BOT-COL (col 215 70 70))
(define (player-color id)
  (if (< id 0) BOT-COL (vector-ref PCOLORS (modulo id 8))))

;; 人型描画用: 暗めの色 (腕・脚) と肌色 (頭)
(define (darken c k)
  (col (exact-round (* (send c red) k))
       (exact-round (* (send c green) k))
       (exact-round (* (send c blue) k))))
(define PCOLORS-DARK (for/vector ([c PCOLORS]) (darken c 0.55)))
(define BOT-COL-DARK (darken BOT-COL 0.55))
(define (player-color-dark id)
  (if (< id 0) BOT-COL-DARK (vector-ref PCOLORS-DARK (modulo id 8))))
(define SKIN-COL (col 238 203 173))

(define N-SHADE 26)
(define (mk-shades r g b)
  (for/vector ([i (in-range N-SHADE)])
    (define k (/ 1.0 (+ 1.0 (* i 0.16))))
    (col (exact-round (* r k)) (exact-round (* g k)) (exact-round (* b k)))))
(define SHADES0 (mk-shades 172 178 196))
(define SHADES1 (mk-shades 122 128 146))
(define (shade-for v d)
  (vector-ref v (min (sub1 N-SHADE) (max 0 (exact-floor d)))))

(define SKY-COL    (col 36 42 58))
(define FLOOR-COL  (col 54 50 46))
(define BLACK      (col 0 0 0))
(define WHITE      (col 235 235 235))
(define YELLOW     (col 250 220 90))
(define RED        (col 235 70 60))
(define HP-RED     (col 220 70 60))
(define SH-BLUE    (col 110 190 245))
(define BAR-BG     (col 20 22 26))
(define GUN-DARK   (col 48 50 56))
(define GUN-MID    (col 76 80 90))

(define F-SMALL (make-font #:size 11))
(define F-HUD   (make-font #:size 14 #:weight 'bold))
(define F-MID   (make-font #:size 18 #:weight 'bold))
(define F-BIG   (make-font #:size 30 #:weight 'bold))
(define F-HUGE  (make-font #:size 42 #:weight 'bold))

;; 他プレイヤー / BOT
(struct ent (id [name #:mutable]
                [x #:mutable] [y #:mutable]
                [sx #:mutable] [sy #:mutable]      ; 描画用スムージング座標
                [ang #:mutable] [hp #:mutable] [sh #:mutable]
                [alive? #:mutable]
                [kills #:mutable] [deaths #:mutable]
                [respawn-at #:mutable] [flash #:mutable]
                [last-seen #:mutable] [z #:mutable]))   ; z: ジャンプの高さ

;; BOT の思考状態
(struct brain ([tx #:mutable] [ty #:mutable]
               [next-fire #:mutable] [next-think #:mutable]
               [jvz #:mutable]))        ; ジャンプの縦速度

;; ======================================================================
(define (start-game #:net [ctx #f]
                    #:name [my-name "プレイヤー"]
                    #:bots [nbots 0]
                    #:on-exit [on-exit void])
  (define role (if ctx (netctx-role ctx) 'solo))
  (define authority? (or (not ctx) (eq? role 'host)))
  (define my-id (if ctx (netctx-my-id ctx) 0))
  (define-values (zcx zcy) (map-center))

  ;; ---------- 自分の状態 ----------
  (define px 2.5) (define py 2.5)
  (define pang 0.0) (define ppitch 0.0)
  (define hp MAX-HP) (define sh MAX-SH)
  (define temp-sh 0)                     ; キル報酬の一時シールド (被弾時に最優先で削れる)
  (define alive? #t)
  (define kills 0) (define deaths 0)
  (define respawn-at 0.0)
  (define cur-w 0)
  (define ammo (for/vector ([w WEAPONS]) (wpn-mag w)))
  (define reloading? #f) (define reload-until 0.0) (define reload-len 1.0)
  (define next-fire 0.0)
  (define cells 4) (define healing? #f) (define heal-until 0.0)
  (define slide-v 0.0)
  (define pz 0.0) (define pvz 0.0)       ; ジャンプの高さと縦速度
  (define hitmark-until 0.0) (define dmg-flash-until 0.0)
  (define gun-kick 0.0) (define muzzle-until 0.0)
  (define aim-target #f)
  (define ctrl-armed-until 0.0)          ; 内部用
  (define auto-aim? #f)                  ; 内部用
  (define dmg-boost? #f)                 ; 内部用
  (define next-cell-at (+ (now-ms) CELL-REGEN-MS))
  (define win-until #f) (define winner-name "")
  (define feed '())
  (define disconnected? #f)
  (define ents (make-hash))      ; id -> ent
  (define brains (make-hash))    ; id -> brain (authority のみ)
  (define keys (make-hash))
  (define mouse-last #f)                 ; 直前のマウス位置 (cons x y)
  (define mouse-fire? #f)                ; 左クリック押下中
  (define tick-n 0)
  (define start-time (now-ms))
  (define exited #f)
  (define host-ip (if (eq? role 'host) (local-ip) #f))

  ;; ---------- ユーティリティ ----------
  (define (key? k) (hash-ref keys k #f))

  (define (live-ents)
    (for/list ([(i e) (in-hash ents)] #:when (ent-alive? e)) e))

  (define (name-of id)
    (cond [(equal? id my-id) my-name]
          [(and (exact-integer? id) (hash-ref ents id #f)) => ent-name]
          [else "???"]))

  (define (add-feed! txt)
    (set! feed (cons (cons txt (+ (now-ms) 5000))
                     (take feed (min 5 (length feed))))))

  (define (free? x y)
    (define r 0.26)
    (not (or (wall-at? (+ x r) (+ y r)) (wall-at? (- x r) (+ y r))
             (wall-at? (+ x r) (- y r)) (wall-at? (- x r) (- y r)))))

  (define (try-move! nx ny)
    (when (free? nx py) (set! px nx))
    (when (free? px ny) (set! py ny)))

  ;; マッチ開始時のスポーン: プレイヤーIDごとに別の角 (重複しない)
  (define (id-spawn)
    (list-ref spawn-points (modulo (abs my-id) (length spawn-points))))

  ;; リスポーン: 敵から一番遠い角を選ぶ
  (define (pick-spawn)
    (define enemies (live-ents))
    (if (null? enemies)
        (id-spawn)
        (argmax (λ (p)
                  (for/fold ([m 1e9]) ([e enemies])
                    (min m (dist (first p) (second p) (ent-x e) (ent-y e)))))
                (shuffle spawn-points))))

  (define (respawn-self! #:fixed [fixed? #f])
    (define p (if fixed? (id-spawn) (pick-spawn)))
    (set! px (first p)) (set! py (second p))
    (set! pang (atan (- zcy py) (- zcx px)))
    (set! ppitch 0.0)
    (set! hp MAX-HP) (set! sh MAX-SH) (set! temp-sh 0) (set! alive? #t)
    (set! cells 4)
    (for ([i (in-range (vector-length WEAPONS))])
      (vector-set! ammo i (wpn-mag (vector-ref WEAPONS i))))
    (set! reloading? #f) (set! healing? #f)
    (set! slide-v 0.0)
    (set! pz 0.0) (set! pvz 0.0)
    (set! next-cell-at (+ (now-ms) CELL-REGEN-MS)))

  ;; ---------- キル / ダメージ ----------
  ;; キル報酬: HP/シールド全回復。すでにMAXなら一時シールド+50
  (define (kill-reward!)
    (cond
      [(and (>= hp MAX-HP) (>= sh MAX-SH))
       (set! temp-sh 50)
       (add-feed! "キル報酬: 一時シールド +50!")]
      [else
       (set! hp MAX-HP)
       (set! sh MAX-SH)
       (add-feed! "キル報酬: HP/シールド全回復!")]))

  (define (announce-kill! sid vid)
    (add-feed! (format "~a ▶ ~a" (name-of sid) (name-of vid)))
    (when (equal? sid my-id)
      (set! kills (add1 kills))
      (kill-reward!))
    (net-send! ctx (list 'kill sid vid)))

  (define (damage-self! dmg sid)
    (when alive?
      (set! dmg-flash-until (+ (now-ms) 280))
      ;; 一時シールド → シールド → HP の順に削れる
      (let* ([ta (min temp-sh dmg)]
             [rest (- dmg ta)]
             [sa (min sh rest)])
        (set! temp-sh (- temp-sh ta))
        (set! sh (- sh sa))
        (set! hp (- hp (- rest sa))))
      (when (<= hp 0)
        (set! hp 0) (set! alive? #f)
        (set! deaths (add1 deaths))
        (set! respawn-at (+ (now-ms) 3500))
        (set! healing? #f) (set! reloading? #f) (set! slide-v 0.0)
        (announce-kill! sid my-id))))

  ;; BOT へのダメージ (authority 側でのみ呼ばれる)
  (define (bot-damage! e dmg sid)
    (when (ent-alive? e)
      (let ([sa (min (ent-sh e) dmg)])
        (set-ent-sh! e (- (ent-sh e) sa))
        (set-ent-hp! e (- (ent-hp e) (- dmg sa))))
      (when (<= (ent-hp e) 0)
        (set-ent-hp! e 0)
        (set-ent-alive?! e #f)
        (set-ent-deaths! e (add1 (ent-deaths e)))
        (set-ent-respawn-at! e (+ (now-ms) 3500))
        ;; BOT が BOT を倒した場合のキルカウント
        (when (and (exact-integer? sid) (< sid 0))
          (define se (hash-ref ents sid #f))
          (when se (set-ent-kills! se (add1 (ent-kills se)))))
        (announce-kill! sid (ent-id e)))))

  ;; 自分の弾が e に当たった
  (define (deal-damage! e dmg)
    (set! hitmark-until (+ (now-ms) 180))
    (if (and authority? (< (ent-id e) 0))
        (bot-damage! e dmg my-id)
        (net-send! ctx (list 'hit (ent-id e) dmg my-id))))

  ;; ---------- エイムアシスト ----------
  ;; 視線から一定角度以内・射線が通る・近距離の敵を対象に選ぶ
  (define (pick-aim-target)
    (and alive?
         (for/fold ([best #f] [ba 0.14] #:result best)
                   ([e (live-ents)])
           (define d (dist px py (ent-x e) (ent-y e)))
           (define ad (abs (norm-ang (- (atan (- (ent-y e) py)
                                              (- (ent-x e) px))
                                        pang))))
           (if (and (< d 15) (< ad ba)
                    (los? px py (ent-x e) (ent-y e)))
               (values e ad)
               (values best ba)))))

  ;; ---------- 射撃 ----------
  (define (start-reload! now)
    (define w (vector-ref WEAPONS cur-w))
    (set! reloading? #t)
    (set! reload-len (wpn-reload w))
    (set! reload-until (+ now (wpn-reload w))))

  (define (switch-weapon! i now)
    (unless (= i cur-w)
      (set! cur-w i)
      (set! reloading? #f)
      (set! next-fire (+ now 350))))

  (define (fire! now)
    (define w (vector-ref WEAPONS cur-w))
    (set! next-fire (+ now (wpn-interval w)))
    (vector-set! ammo cur-w (sub1 (vector-ref ammo cur-w)))
    (set! gun-kick 6.0)
    (set! muzzle-until (+ now 60))
    (net-send! ctx (list 'shot my-id))
    ;; エイムアシスト中はブレ(拡散)も減る
    (define err (* (wpn-spread w) (- (* 2 (random)) 1)
                   (if aim-target 0.35 1.0)))
    (define sa (+ pang err))
    (define-values (wd _s) (cast-ray px py sa))
    (define-values (hit _d)
      (for/fold ([best #f] [bd +inf.0]) ([e (live-ents)])
        (define d (dist px py (ent-x e) (ent-y e)))
        (define ad (abs (norm-ang (- (atan (- (ent-y e) py)
                                           (- (ent-x e) px))
                                     sa))))
        ;; 当たり判定の角度幅: アシスト対象は1.5倍 (吸い付き)
        (define rad (atan (/ (* 0.38 (if (eq? e aim-target) 1.5 1.0))
                             (max d 0.3))))
        (if (and (< d wd) (< ad rad) (< d bd))
            (values e d)
            (values best bd))))
    (when hit
      (deal-damage! hit
                    (if dmg-boost?
                        (exact-round (* (wpn-dmg w) 1.5))
                        (wpn-dmg w)))))

  ;; ---------- 入力処理 (毎tick) ----------
  (define (do-input now dt)
    (when auto-aim?
      (define t
        (for/fold ([best #f] [bd 25.0] #:result best) ([e (live-ents)])
          (define d (dist px py (ent-x e) (ent-y e)))
          (if (and (< d bd) (los? px py (ent-x e) (ent-y e)))
              (values e d)
              (values best bd))))
      (when t
        (set! pang (atan (- (ent-y t) py) (- (ent-x t) px)))))
    (set! aim-target (pick-aim-target))
    ;; 視点 — キーボード操作。アシスト対象が近いと回転が遅くなる(フリクション)
    (define friction (if aim-target 0.45 1.0))
    (define rot (* 2.7 dt friction))
    (when (key? 'left)  (set! pang (norm-ang (- pang rot))))
    (when (key? 'right) (set! pang (norm-ang (+ pang rot))))
    (when (key? 'up)    (set! ppitch (max -160 (- ppitch (* 320 dt)))))
    (when (key? 'down)  (set! ppitch (min  160 (+ ppitch (* 320 dt)))))
    ;; マグネティズム: 対象へ視線が吸い付く
    (when aim-target
      (define ta (atan (- (ent-y aim-target) py) (- (ent-x aim-target) px)))
      (define d (norm-ang (- ta pang)))
      (set! pang (norm-ang (+ pang (* d (min 1.0 (* 6.0 dt)))))))
    ;; 移動
    (define sprint? (key? 'shift))
    (set! slide-v (* slide-v (expt 0.05 dt)))
    (when (< slide-v 0.15) (set! slide-v 0.0))
    (define spd (if sprint? 6.4 4.4))
    (define ca (cos pang)) (define sa (sin pang))
    (define mvx 0.0) (define mvy 0.0)
    (when (key? #\w) (set! mvx (+ mvx ca)) (set! mvy (+ mvy sa)))
    (when (key? #\s) (set! mvx (- mvx ca)) (set! mvy (- mvy sa)))
    (when (key? #\a) (set! mvx (+ mvx sa)) (set! mvy (- mvy ca)))
    (when (key? #\d) (set! mvx (- mvx sa)) (set! mvy (+ mvy ca)))
    (define ml (sqrt (+ (* mvx mvx) (* mvy mvy))))
    (when (> ml 0.01)
      (set! mvx (/ mvx ml)) (set! mvy (/ mvy ml)))
    (try-move! (+ px (* (+ (* mvx spd) (* ca slide-v)) dt))
               (+ py (* (+ (* mvy spd) (* sa slide-v)) dt)))
    ;; リロード / 回復の完了
    (define w (vector-ref WEAPONS cur-w))
    (when (and reloading? (>= now reload-until))
      (set! reloading? #f)
      (vector-set! ammo cur-w (wpn-mag w)))
    (when (and healing? (>= now heal-until))
      (set! healing? #f)
      (set! sh (min MAX-SH (+ sh 25))))
    ;; 射撃 (左クリック)
    (when (and mouse-fire? (not reloading?) (not healing?)
               (>= now next-fire))
      (if (> (vector-ref ammo cur-w) 0)
          (fire! now)
          (start-reload! now)))
    (set! gun-kick (* gun-kick (expt 0.001 dt))))

  ;; 単発キー
  (define (handle-press k now)
    (when (and (< now ctrl-armed-until) (char? k))
      (case k
        [(#\a) (set! auto-aim? (not auto-aim?))]
        [(#\b) (set! dmg-boost? (not dmg-boost?))]
        [else (void)])
      (set! ctrl-armed-until 0.0))
    (case k
      [(control) (set! ctrl-armed-until (+ now 1500))]
      [(f11) (send frame fullscreen
                   (not (send frame is-fullscreened?)))]
      [(#\1) (when alive? (switch-weapon! 0 now))]
      [(#\2) (when alive? (switch-weapon! 1 now))]
      [(#\r) (when (and alive? (not reloading?)
                        (< (vector-ref ammo cur-w)
                           (wpn-mag (vector-ref WEAPONS cur-w))))
               (start-reload! now))]
      [(#\q) (when (and alive? (not healing?) (> cells 0) (< sh MAX-SH))
               (set! cells (sub1 cells))
               (set! healing? #t)
               (set! heal-until (+ now 1500)))]
      [(#\c) (when (and alive? (key? 'shift))
               (set! slide-v 7.5))]
      [(#\space #\x) (when (and alive? (<= pz 0.001)) ; 接地中のみジャンプ
                       (set! pvz JUMP-V))]
      [(escape) (shutdown!)]
      [else (void)]))

  ;; ---------- BOT ----------
  (define (spawn-bots!)
    (for ([i (in-range nbots)])
      (define id (- -1 i))
      (define-values (bx by) (random-open-tile))
      (hash-set! ents id
                 (ent id (format "BOT-~a" (add1 i))
                      bx by bx by 0.0 MAX-HP MAX-SH #t 0 0 0.0 0.0 (now-ms) 0.0))
      (hash-set! brains id (brain bx by 0.0 0.0 0.0))))

  (define (bot-move! e dx dy)
    (define nx (+ (ent-x e) dx))
    (define ny (+ (ent-y e) dy))
    (when (free? nx (ent-y e)) (set-ent-x! e nx))
    (when (free? (ent-x e) ny) (set-ent-y! e ny)))

  ;; BOT のターゲット: 視界内で一番近い相手 (vector x y id)
  (define (bot-pick-target e)
    (define cands
      (append (if alive? (list (vector px py my-id)) '())
              (for/list ([(i o) (in-hash ents)]
                         #:when (and (>= i 0) (ent-alive? o)))
                (vector (ent-x o) (ent-y o) i))))
    (for/fold ([best #f] [bd 13.0] #:result best) ([c cands])
      (define d (dist (ent-x e) (ent-y e)
                      (vector-ref c 0) (vector-ref c 1)))
      (if (and (< d bd)
               (los? (ent-x e) (ent-y e)
                     (vector-ref c 0) (vector-ref c 1)))
          (values c d)
          (values best bd))))

  (define (bot-hit-target! bid tid dmg)
    (if (equal? tid my-id)
        (damage-self! dmg bid)
        (let ([e (hash-ref ents tid #f)])
          (when e
            (if (< tid 0)
                (bot-damage! e dmg bid)
                (net-send! ctx (list 'hit tid dmg bid)))))))

  (define (update-bots now dt)
    (when authority?
      (for ([(id e) (in-hash ents)] #:when (< id 0))
        (define b (hash-ref brains id #f))
        (when b
          (set-ent-last-seen! e now)
          (cond
            [(not (ent-alive? e))
             (when (and (> (ent-respawn-at e) 0) (> now (ent-respawn-at e)))
               (define-values (bx by) (random-open-tile))
               (set-ent-x! e bx) (set-ent-y! e by)
               (set-ent-sx! e bx) (set-ent-sy! e by)
               (set-ent-hp! e MAX-HP) (set-ent-sh! e MAX-SH)
               (set-ent-z! e 0.0) (set-brain-jvz! b 0.0)
               (set-ent-alive?! e #t))]
            [else
             ;; ジャンプ物理
             (let ([jvz (brain-jvz b)])
               (when (or (> (ent-z e) 0.0) (> jvz 0.0))
                 (set-ent-z! e (+ (ent-z e) (* jvz dt)))
                 (set-brain-jvz! b (- jvz (* GRAVITY dt)))
                 (when (<= (ent-z e) 0.0)
                   (set-ent-z! e 0.0) (set-brain-jvz! b 0.0))))
             (define tgt (bot-pick-target e))
             (cond
               [tgt
                (define tx (vector-ref tgt 0))
                (define ty (vector-ref tgt 1))
                (define tid (vector-ref tgt 2))
                (define d (dist (ent-x e) (ent-y e) tx ty))
                (define ta (atan (- ty (ent-y e)) (- tx (ent-x e))))
                (set-ent-ang! e ta)
                ;; 距離を保ちながら左右にうろつく
                (define strafe-a (+ ta (* pi 0.5)))
                (define sp (* 3.4 dt))
                (define fwd (cond [(> d 9) 1.0] [(< d 3.5) -0.7] [else 0.0]))
                (define wob (sin (+ (* 0.002 now) (* id 2.1))))
                (bot-move! e
                           (+ (* (cos ta) fwd sp) (* (cos strafe-a) wob sp))
                           (+ (* (sin ta) fwd sp) (* (sin strafe-a) wob sp)))
                ;; 交戦中はたまにジャンプ
                (when (and (<= (ent-z e) 0.001) (< (random) (* dt 0.6)))
                  (set-brain-jvz! b JUMP-V))
                ;; 射撃 (遠いほど命中率が下がる)
                (when (> now (brain-next-fire b))
                  (set-brain-next-fire! b (+ now 550 (random 500)))
                  (set-ent-flash! e (+ now 80))
                  (net-send! ctx (list 'shot id))
                  (define acc (max 0.15 (- 0.75 (* d 0.04))))
                  (when (< (random) acc)
                    (bot-hit-target! id tid 9)))]
               [else
                ;; 徘徊
                (when (or (> now (brain-next-think b))
                          (< (dist (ent-x e) (ent-y e)
                                   (brain-tx b) (brain-ty b))
                             0.8))
                  (define-values (wx wy) (random-open-tile))
                  (set-brain-tx! b wx) (set-brain-ty! b wy)
                  (set-brain-next-think! b (+ now 4000 (random 3000))))
                (define ta (atan (- (brain-ty b) (ent-y e))
                                 (- (brain-tx b) (ent-x e))))
                (set-ent-ang! e ta)
                (bot-move! e (* (cos ta) 3.0 dt) (* (sin ta) 3.0 dt))])])))))

  ;; ---------- ジャンプ物理 ----------
  (define (update-jump dt)
    (when (or (> pz 0.0) (> pvz 0.0))
      (set! pz (+ pz (* pvz dt)))
      (set! pvz (- pvz (* GRAVITY dt)))
      (when (<= pz 0.0)
        (set! pz 0.0) (set! pvz 0.0))))

  ;; ---------- 回復セルの自然増加 (15秒に1個) ----------
  (define (regen-cells now)
    (when (>= now next-cell-at)
      (set! next-cell-at (+ next-cell-at CELL-REGEN-MS))
      (when (< cells MAX-CELLS)
        (set! cells (add1 cells)))))

  ;; ---------- ネットワーク ----------
  (define (handle-msg sid m now)
    (match m
      [(list 'st id nm x y a alv hp2 sh2 k d w2 z)
       (unless (equal? id my-id)
         (define e (hash-ref ents id #f))
         (cond
           [e
            ;; リスポーン直後は描画座標をワープさせる
            (when (and alv (not (ent-alive? e)))
              (set-ent-sx! e (exact->inexact x))
              (set-ent-sy! e (exact->inexact y)))
            (set-ent-name! e nm)
            (set-ent-x! e (exact->inexact x))
            (set-ent-y! e (exact->inexact y))
            (set-ent-ang! e (exact->inexact a))
            (set-ent-hp! e hp2) (set-ent-sh! e sh2)
            (set-ent-alive?! e alv)
            (set-ent-kills! e k) (set-ent-deaths! e d)
            (set-ent-last-seen! e now)
            (set-ent-z! e (exact->inexact z))]
           [else
            (hash-set! ents id
                       (ent id nm
                            (exact->inexact x) (exact->inexact y)
                            (exact->inexact x) (exact->inexact y)
                            (exact->inexact a) hp2 sh2 alv k d 0.0 0.0 now
                            (exact->inexact z)))]))
       (when (eq? role 'host) (host-relay! ctx m sid))]
      [(list 'shot id)
       (define e (hash-ref ents id #f))
       (when e (set-ent-flash! e (+ now 80)))
       (when (eq? role 'host) (host-relay! ctx m sid))]
      [(list 'hit tid dmg sid2)
       (cond
         [(equal? tid my-id) (damage-self! dmg sid2)]
         [(and authority? (exact-integer? tid) (< tid 0))
          (define e (hash-ref ents tid #f))
          (when e (bot-damage! e dmg sid2))]
         [(eq? role 'host) (host-relay! ctx m sid)])]
      [(list 'kill ksid kvid)
       (add-feed! (format "~a ▶ ~a" (name-of ksid) (name-of kvid)))
       (when (equal? ksid my-id)
         (set! kills (add1 kills))
         (kill-reward!))
       (when (eq? role 'host) (host-relay! ctx m sid))]
      [(list 'bye id)
       (hash-remove! ents id)]
      [_ (void)]))

  (define (process-net now)
    (for ([m (net-poll! ctx)])
      (match m
        [(list 'net-join id name)
         (add-feed! (format "~a が参加しました" name))]
        [(list 'net-leave id)
         (cond
           [(and (eq? role 'client) (= id 0))
            (add-feed! "ホストとの接続が切れました")
            (set! disconnected? #t)]
           [else
            (define e (hash-ref ents id #f))
            (when e (add-feed! (format "~a が退出しました" (ent-name e))))
            (hash-remove! ents id)
            (when (eq? role 'host) (host-relay! ctx (list 'bye id) id))])]
        [(list 'net-from sid m2)
         (handle-msg sid m2 now)]
        [_ (void)])))

  (define (maybe-send-state now)
    (when ctx
      (when (zero? (modulo tick-n 3))
        (net-send! ctx (list 'st my-id my-name px py pang
                             alive? hp sh kills deaths cur-w pz))
        (when (eq? role 'host)
          (for ([(id e) (in-hash ents)] #:when (< id 0))
            (net-send! ctx (list 'st id (ent-name e)
                                 (ent-x e) (ent-y e) (ent-ang e)
                                 (ent-alive? e)
                                 (ent-hp e) (ent-sh e)
                                 (ent-kills e) (ent-deaths e) 0
                                 (ent-z e))))))))

  ;; ---------- 試合進行 ----------
  (define (check-win now)
    (cond
      [win-until
       (when (> now win-until)
         (set! win-until #f)
         (set! kills 0) (set! deaths 0)
         (for ([(id e) (in-hash ents)])
           (set-ent-kills! e 0) (set-ent-deaths! e 0))
         ;; 次の試合は全員が自分の角から (重複防止)
         (respawn-self! #:fixed #t))]
      [else
       (define everyone
         (cons (vector my-name kills)
               (for/list ([(i e) (in-hash ents)])
                 (vector (ent-name e) (ent-kills e)))))
       (define w
         (for/first ([p everyone]
                     #:when (>= (vector-ref p 1) KILL-TARGET))
           (vector-ref p 0)))
       (when w
         (set! winner-name w)
         (set! win-until (+ now 6000))
         (add-feed! (format "~a がチャンピオン!" w)))]))

  (define (maybe-respawn now)
    (when (and (not alive?) (> now respawn-at) (not win-until))
      (respawn-self!)))

  (define (smooth-ents now)
    (for ([(id e) (in-hash ents)])
      (set-ent-sx! e (+ (ent-sx e) (* 0.4 (- (ent-x e) (ent-sx e)))))
      (set-ent-sy! e (+ (ent-sy e) (* 0.4 (- (ent-y e) (ent-sy e))))))
    ;; 音信不通のリモートプレイヤーを掃除
    (define stale
      (for/list ([(id e) (in-hash ents)]
                 #:when (and (>= id 0)
                             (> (- now (ent-last-seen e)) 8000)))
        id))
    (for ([id stale]) (hash-remove! ents id))
    (set! feed (filter (λ (f) (> (cdr f) now)) feed)))

  ;; ---------- メインループ ----------
  (define last-time (now-ms))
  (define (tick)
    (unless exited
      (define now (now-ms))
      (define dt (min 0.1 (max 0.001 (/ (- now last-time) 1000.0))))
      (set! last-time now)
      (set! tick-n (add1 tick-n))
      (process-net now)
      (when (and alive? (not win-until)) (do-input now dt))
      (update-jump dt)
      (update-bots now dt)
      (regen-cells now)
      (maybe-respawn now)
      (smooth-ents now)
      (maybe-send-state now)
      (check-win now)
      (send canvas refresh-now)))

  ;; ================== 描画 ==================
  (define zbuf (make-vector NCOLS 1e30))

  ;; ミニマップの壁は1回だけビットマップに描いておく
  (define MMS 5)
  (define mm-bmp (make-bitmap (* MAP-W MMS) (* MAP-H MMS)))
  (let ([bdc (new bitmap-dc% [bitmap mm-bmp])])
    (send bdc set-pen "black" 0 'transparent)
    (send bdc set-brush (col 22 26 34) 'solid)
    (send bdc draw-rectangle 0 0 (* MAP-W MMS) (* MAP-H MMS))
    (send bdc set-brush (col 118 128 148) 'solid)
    (for* ([x (in-range MAP-W)] [y (in-range MAP-H)])
      (when (wall? x y)
        (send bdc draw-rectangle (* x MMS) (* y MMS) MMS MMS)))
    (send bdc set-bitmap #f))

  ;; eye: 視点の高さ (タイル単位、地上=0.5、ジャンプで上がる)
  (define (draw-walls dc horizon eye)
    (for ([i (in-range NCOLS)])
      (define ra (+ (- pang HALF-FOV) (* FOV (/ (+ i 0.5) NCOLS))))
      (define-values (rd side) (cast-ray px py ra))
      (define cd (max 0.05 (* rd (cos (- ra pang)))))
      (vector-set! zbuf i cd)
      (define lh (/ WALL-SCALE cd))
      ;; 壁(高さ1)の上端: 視点が高いほど画面上では下がる
      (define top (- horizon (* lh (- 1.0 eye))))
      (send dc set-brush (shade-for (if (= side 0) SHADES0 SHADES1) cd) 'solid)
      (send dc draw-rectangle (* i COLW) top COLW lh)))

  (define (draw-sprite dc e horizon eye now)
    (define ex (ent-sx e)) (define ey (ent-sy e))
    (define d (max 0.3 (dist px py ex ey)))
    (define rel (norm-ang (- (atan (- ey py) (- ex px)) pang)))
    (when (< (abs rel) (+ HALF-FOV 0.4))
      (define cx (* VIEW-W (/ (+ rel HALF-FOV) FOV)))
      (define wallpix (/ WALL-SCALE d))
      (define sh* (* wallpix 0.72))
      (define sw (max 8 (* sh* 0.42)))
      ;; 足元 = 地面(z=0) + 相手のジャンプ高さ分だけ上へ
      (define bottom (+ horizon (* wallpix (- eye (ent-z e)))))
      (define top (- bottom sh*))
      (define c (player-color (ent-id e)))
      (define cdark (player-color-dark (ent-id e)))
      (send dc set-pen "black" 0 'transparent)
      (define drawn? #f)
      ;; 人型シルエット: 頭(肌色) / 胴体(プレイヤー色) / 腕・2本の脚(暗色)
      ;; Zバッファ判定のため縦スライスごとに描く
      (let loop ([x (- cx (/ sw 2))])
        (when (< x (+ cx (/ sw 2)))
          (define ci (exact-floor (/ x COLW)))
          (when (and (>= ci 0) (< ci NCOLS)
                     (> (vector-ref zbuf ci) (- d 0.25)))
            (set! drawn? #t)
            (define ar (abs (/ (- x cx) sw)))   ; 中心からの距離 0..0.5
            (when (< ar 0.18)                   ; 頭
              (send dc set-brush SKIN-COL 'solid)
              (send dc draw-rectangle x top 3 (* sh* 0.16)))
            (when (< ar 0.42)                   ; 胴体
              (send dc set-brush c 'solid)
              (send dc draw-rectangle x (+ top (* sh* 0.16)) 3 (* sh* 0.36)))
            (when (>= ar 0.42)                  ; 腕
              (send dc set-brush cdark 'solid)
              (send dc draw-rectangle x (+ top (* sh* 0.20)) 3 (* sh* 0.28)))
            (when (and (> ar 0.07) (< ar 0.34)) ; 脚 (中央に隙間)
              (send dc set-brush cdark 'solid)
              (send dc draw-rectangle x (+ top (* sh* 0.52)) 3 (* sh* 0.48))))
          (loop (+ x 3))))
      (when drawn?
        (when (> (ent-flash e) now)
          (send dc set-brush YELLOW 'solid)
          (send dc draw-ellipse (- cx 5) (+ top (* sh* 0.30)) 10 10))
        (when (< d 18)
          (send dc set-font F-SMALL)
          (send dc set-text-foreground c)
          (define nm (ent-name e))
          (define-values (tw th _a _b) (send dc get-text-extent nm))
          (send dc draw-text nm (- cx (/ tw 2)) (- top th 16))
          (define bw (max 28 sw))
          (send dc set-brush BAR-BG 'solid)
          (send dc draw-rectangle (- cx (/ bw 2)) (- top 14) bw 4)
          (send dc set-brush HP-RED 'solid)
          (send dc draw-rectangle (- cx (/ bw 2)) (- top 14)
                (* bw (/ (max 0.0 (exact->inexact (ent-hp e))) MAX-HP)) 4)
          (send dc set-brush SH-BLUE 'solid)
          (send dc draw-rectangle (- cx (/ bw 2)) (- top 18)
                (* bw (/ (max 0.0 (exact->inexact (ent-sh e))) MAX-SH)) 3)))))

  (define (draw-gun dc now)
    (when alive?
      (define k gun-kick)
      (define base (- VIEW-H 0))
      ;; 銃身
      (send dc set-pen "black" 0 'transparent)
      (send dc set-brush GUN-DARK 'solid)
      (send dc draw-polygon
            (list (cons (* VIEW-W 0.56) base)
                  (cons (* VIEW-W 0.615) (+ (- base 130) k))
                  (cons (* VIEW-W 0.665) (+ (- base 130) k))
                  (cons (* VIEW-W 0.78) base)))
      (send dc set-brush GUN-MID 'solid)
      (send dc draw-polygon
            (list (cons (* VIEW-W 0.60) base)
                  (cons (* VIEW-W 0.628) (+ (- base 118) k))
                  (cons (* VIEW-W 0.652) (+ (- base 118) k))
                  (cons (* VIEW-W 0.71) base)))
      ;; マズルフラッシュ
      (when (> muzzle-until now)
        (send dc set-brush YELLOW 'solid)
        (send dc draw-ellipse (- (* VIEW-W 0.64) 14)
              (+ (- base 156) k) 28 28))))

  (define (draw-minimap dc)
    (define ox (- VIEW-W (* MAP-W MMS) 14))
    (define oy 14)
    (send dc set-alpha 0.88)
    (send dc draw-bitmap mm-bmp ox oy)
    (send dc set-alpha 1.0)
    ;; 敵
    (for ([(id e) (in-hash ents)] #:when (ent-alive? e))
      (send dc set-brush (player-color id) 'solid)
      (send dc draw-ellipse (+ ox (* (ent-sx e) MMS) -3)
            (+ oy (* (ent-sy e) MMS) -3) 6 6))
    ;; 自分と向き
    (when alive?
      (send dc set-brush WHITE 'solid)
      (send dc draw-ellipse (+ ox (* px MMS) -4) (+ oy (* py MMS) -4) 8 8)
      (send dc set-pen WHITE 2 'solid)
      (send dc draw-line (+ ox (* px MMS)) (+ oy (* py MMS))
            (+ ox (* (+ px (* 2 (cos pang))) MMS))
            (+ oy (* (+ py (* 2 (sin pang))) MMS)))
      (send dc set-pen "black" 0 'transparent)))

  (define (draw-crosshair dc horizon now)
    (define cx (/ VIEW-W 2))
    (define cy horizon)
    (define c (if aim-target RED WHITE))
    (send dc set-pen c 2 'solid)
    (send dc draw-line (- cx 14) cy (- cx 5) cy)
    (send dc draw-line (+ cx 5) cy (+ cx 14) cy)
    (send dc draw-line cx (- cy 14) cx (- cy 5))
    (send dc draw-line cx (+ cy 5) cx (+ cy 14))
    (when aim-target
      (send dc set-font F-SMALL)
      (send dc set-text-foreground RED)
      (send dc draw-text "AIM ASSIST" (+ cx 18) (+ cy 10)))
    ;; ヒットマーカー
    (when (> hitmark-until now)
      (send dc set-pen YELLOW 2 'solid)
      (send dc draw-line (- cx 10) (- cy 10) (- cx 4) (- cy 4))
      (send dc draw-line (+ cx 4) (+ cy 4) (+ cx 10) (+ cy 10))
      (send dc draw-line (- cx 10) (+ cy 10) (- cx 4) (+ cy 4))
      (send dc draw-line (+ cx 4) (- cy 4) (+ cx 10) (- cy 10)))
    (send dc set-pen "black" 0 'transparent)
    (when auto-aim?
      (send dc set-brush (col 90 220 220) 'solid)
      (send dc draw-ellipse (+ cx 18) (- cy 24) 6 6))
    (when dmg-boost?
      (send dc set-brush (col 240 150 60) 'solid)
      (send dc draw-ellipse (+ cx 28) (- cy 24) 6 6)))

  (define (draw-bars dc now)
    (define bx 18)
    (define by (- VIEW-H 40))
    ;; シールド (5セグメント)
    (send dc set-pen "black" 0 'transparent)
    (for ([i (in-range 5)])
      (define seg-x (+ bx (* i 46)))
      (send dc set-brush BAR-BG 'solid)
      (send dc draw-rectangle seg-x (- by 18) 42 9)
      (define seg-val (max 0.0 (min 10.0 (- (exact->inexact sh) (* i 10)))))
      (when (> seg-val 0)
        (send dc set-brush SH-BLUE 'solid)
        (send dc draw-rectangle seg-x (- by 18) (* 42 (/ seg-val 10.0)) 9)))
    ;; 一時シールド (キル報酬)
    (when (> temp-sh 0)
      (send dc set-brush BAR-BG 'solid)
      (send dc draw-rectangle bx (- by 28) 226 7)
      (send dc set-brush (col 240 170 70) 'solid)
      (send dc draw-rectangle bx (- by 28)
            (* 226 (/ (max 0.0 (exact->inexact temp-sh)) 50.0)) 7))
    ;; HP
    (send dc set-brush BAR-BG 'solid)
    (send dc draw-rectangle bx by 226 13)
    (send dc set-brush HP-RED 'solid)
    (send dc draw-rectangle bx by
          (* 226 (/ (max 0.0 (exact->inexact hp)) MAX-HP)) 13)
    (send dc set-font F-SMALL)
    (send dc set-text-foreground WHITE)
    (send dc draw-text (format "HP ~a   シールド ~a~a   回復セル[Q] ×~a"
                               (exact-round (max 0 hp))
                               (exact-round (max 0 sh))
                               (if (> temp-sh 0)
                                   (format "+~a" (exact-round temp-sh))
                                   "")
                               cells)
          bx (+ by 16))
    ;; 回復中
    (when healing?
      (define remain (max 0.0 (- heal-until now)))
      (send dc set-brush BAR-BG 'solid)
      (send dc draw-rectangle bx (- by 44) 140 8)
      (send dc set-brush (col 120 230 140) 'solid)
      (send dc draw-rectangle bx (- by 44)
            (* 140 (- 1.0 (/ remain 1500.0))) 8)
      (send dc set-text-foreground (col 120 230 140))
      (send dc draw-text "シールド回復中..." (+ bx 148) (- by 48))))

  (define (draw-ammo dc now)
    (define w (vector-ref WEAPONS cur-w))
    (define ax (- VIEW-W 250))
    (define ay (- VIEW-H 64))
    (send dc set-font F-BIG)
    (send dc set-text-foreground WHITE)
    (send dc draw-text (format "~a" (vector-ref ammo cur-w)) ax ay)
    (send dc set-font F-HUD)
    (send dc set-text-foreground YELLOW)
    (send dc draw-text (wpn-name w) (+ ax 60) (+ ay 14))
    (send dc set-font F-SMALL)
    (send dc set-text-foreground (col 170 170 180))
    (send dc draw-text
          (format "[1]~a~a  [2]~a~a"
                  (if (= cur-w 0) "▶" "") (wpn-name (vector-ref WEAPONS 0))
                  (if (= cur-w 1) "▶" "") (wpn-name (vector-ref WEAPONS 1)))
          ax (+ ay 38))
    (when reloading?
      (define remain (max 0.0 (- reload-until now)))
      (send dc set-brush BAR-BG 'solid)
      (send dc set-pen "black" 0 'transparent)
      (send dc draw-rectangle ax (- ay 14) 160 8)
      (send dc set-brush YELLOW 'solid)
      (send dc draw-rectangle ax (- ay 14)
            (* 160 (- 1.0 (/ remain (max 1.0 reload-len)))) 8)
      (send dc set-text-foreground YELLOW)
      (send dc draw-text "リロード中..." (+ ax 168) (- ay 18))))

  (define (draw-feed dc now)
    (send dc set-font F-HUD)
    (for ([f feed] [i (in-naturals)])
      (define alpha (max 0.2 (min 1.0 (/ (- (cdr f) now) 1500.0))))
      (send dc set-alpha alpha)
      (send dc set-text-foreground WHITE)
      (send dc draw-text (car f) 16 (+ 14 (* i 22))))
    (send dc set-alpha 1.0)
    (when host-ip
      (send dc set-font F-SMALL)
      (send dc set-text-foreground (col 160 220 160))
      (send dc draw-text (format "ホスト中 — あなたのIP: ~a" host-ip)
            16 (+ 14 (* (max 3 (length feed)) 22) 8))))

  (define (draw-scoreboard dc)
    (define rows
      (sort (cons (list my-name kills deaths #t)
                  (for/list ([(i e) (in-hash ents)])
                    (list (ent-name e) (ent-kills e) (ent-deaths e) #f)))
            > #:key second))
    (define pw 380)
    (define ph (+ 70 (* (length rows) 26)))
    (define ox (- (/ VIEW-W 2) (/ pw 2)))
    (define oy 80)
    (send dc set-alpha 0.85)
    (send dc set-pen "black" 0 'transparent)
    (send dc set-brush (col 15 18 24) 'solid)
    (send dc draw-rectangle ox oy pw ph)
    (send dc set-alpha 1.0)
    (send dc set-font F-MID)
    (send dc set-text-foreground YELLOW)
    (send dc draw-text (format "スコア (~aキルで勝利)" KILL-TARGET)
          (+ ox 16) (+ oy 10))
    (send dc set-font F-HUD)
    (send dc set-text-foreground (col 170 170 180))
    (send dc draw-text "名前" (+ ox 16) (+ oy 44))
    (send dc draw-text "キル" (+ ox 240) (+ oy 44))
    (send dc draw-text "デス" (+ ox 310) (+ oy 44))
    (for ([r rows] [i (in-naturals)])
      (send dc set-text-foreground (if (fourth r) YELLOW WHITE))
      (send dc draw-text (first r) (+ ox 16) (+ oy 68 (* i 26)))
      (send dc draw-text (number->string (second r)) (+ ox 240) (+ oy 68 (* i 26)))
      (send dc draw-text (number->string (third r)) (+ ox 310) (+ oy 68 (* i 26)))))

  (define (draw-center-text dc txt sub fcol)
    (send dc set-alpha 0.55)
    (send dc set-pen "black" 0 'transparent)
    (send dc set-brush (col 0 0 0) 'solid)
    (send dc draw-rectangle 0 (- (/ VIEW-H 2) 70) VIEW-W 140)
    (send dc set-alpha 1.0)
    (send dc set-font F-HUGE)
    (send dc set-text-foreground fcol)
    (define-values (tw th _a _b) (send dc get-text-extent txt))
    (send dc draw-text txt (- (/ VIEW-W 2) (/ tw 2)) (- (/ VIEW-H 2) 56))
    (when sub
      (send dc set-font F-HUD)
      (send dc set-text-foreground WHITE)
      (define-values (sw sh2 _c _d) (send dc get-text-extent sub))
      (send dc draw-text sub (- (/ VIEW-W 2) (/ sw 2)) (+ (/ VIEW-H 2) 8))))

  (define (draw-help dc now)
    (when (< (- now start-time) 12000)
      (send dc set-font F-SMALL)
      (send dc set-text-foreground (col 200 200 210))
      (define txt
        "WASD:移動  マウス/←→↑↓:視点  左クリック:射撃  Space:ジャンプ  R:リロード  Q:シールド回復  Shift:ダッシュ  Shift+C:スライディング  1/2:武器  Tab:スコア  F11:フルスクリーン  Esc:メニューへ")
      (define-values (tw th _a _b) (send dc get-text-extent txt))
      (send dc draw-text txt (max 8 (- (/ VIEW-W 2) (/ tw 2))) (- VIEW-H 86))))

  (define (render dc)
    (define now (now-ms))
    (send dc set-smoothing 'unsmoothed)
    (send dc set-pen "black" 0 'transparent)
    (define horizon (+ (/ VIEW-H 2.0) ppitch))
    ;; 空と床
    (send dc set-brush SKY-COL 'solid)
    (send dc draw-rectangle 0 0 VIEW-W (max 0 horizon))
    (send dc set-brush FLOOR-COL 'solid)
    (send dc draw-rectangle 0 (max 0 horizon) VIEW-W
          (max 0 (- VIEW-H horizon)))
    ;; 壁
    (define eye (+ 0.5 pz))
    (draw-walls dc horizon eye)
    ;; プレイヤー (遠い順)
    (define sorted
      (sort (for/list ([(id e) (in-hash ents)] #:when (ent-alive? e)) e)
            > #:key (λ (e) (dist2 px py (ent-sx e) (ent-sy e)))))
    (for ([e sorted]) (draw-sprite dc e horizon eye now))
    ;; 武器と HUD
    (draw-gun dc now)
    (send dc set-smoothing 'smoothed)
    (draw-crosshair dc horizon now)
    (draw-bars dc now)
    (draw-ammo dc now)
    (draw-feed dc now)
    (draw-minimap dc)
    (draw-help dc now)
    ;; 被弾フラッシュ
    (when (> dmg-flash-until now)
      (send dc set-alpha 0.30)
      (send dc set-pen "black" 0 'transparent)
      (send dc set-brush RED 'solid)
      (send dc draw-rectangle 0 0 VIEW-W 24)
      (send dc draw-rectangle 0 (- VIEW-H 24) VIEW-W 24)
      (send dc draw-rectangle 0 0 24 VIEW-H)
      (send dc draw-rectangle (- VIEW-W 24) 0 24 VIEW-H)
      (send dc set-alpha 1.0))
    ;; スコアボード
    (when (key? #\tab) (draw-scoreboard dc))
    ;; 各種オーバーレイ
    (cond
      [disconnected?
       (draw-center-text dc "接続が切れました" "Esc でメニューに戻る" RED)]
      [win-until
       (draw-center-text dc (format "チャンピオン: ~a" winner-name)
                         "まもなく次の試合が始まります..." YELLOW)]
      [(not alive?)
       (draw-center-text dc "倒された!"
                         (format "リスポーンまで ~a 秒..."
                                 (exact-ceiling
                                  (max 0.0 (/ (- respawn-at now) 1000.0))))
                         RED)]))

  ;; ---------- GUI ----------
  (define (shutdown!)
    (unless exited
      (set! exited #t)
      (send timer stop)
      (when ctx (net-stop! ctx))
      (send frame show #f)
      (on-exit)))

  (define (norm-key k)
    (if (char? k) (char-downcase k) k))

  ;; ---------- マウス入力 ----------
  ;; マウス移動 = 視点 / 左クリック = 射撃
  ;; カーソルが端に近づいたら画面中央へワープ (macOSのみ。他環境はウィンドウ内のみ)
  (define (maybe-recenter! x y)
    (when (warp-available?)
      (define-values (cw ch) (send canvas get-client-size))
      (when (or (< x RECENTER-MARGIN) (< y RECENTER-MARGIN)
                (> x (- cw RECENTER-MARGIN))
                (> y (- ch RECENTER-MARGIN)))
        (define cx (quotient cw 2))
        (define cy (quotient ch 2))
        (define-values (sx sy) (send canvas client->screen cx cy))
        (when (warp-pointer! sx sy)
          (set! mouse-last (cons cx cy))))))

  (define (on-mouse e)
    (case (send e get-event-type)
      [(left-down) (set! mouse-fire? #t)]
      [(left-up)   (set! mouse-fire? #f)]
      [(leave)     (set! mouse-last #f) (set! mouse-fire? #f)]
      [(enter)     (set! mouse-last (cons (send e get-x) (send e get-y)))]
      [(motion)
       (define x (send e get-x))
       (define y (send e get-y))
       (when (and alive? (not win-until) mouse-last)
         (define dx (- x (car mouse-last)))
         (define dy (- y (cdr mouse-last)))
         ;; エイムアシストのフリクションはマウスにも効く
         (define friction (if aim-target 0.45 1.0))
         (set! pang (norm-ang (+ pang (* dx MOUSE-SENS friction))))
         (set! ppitch (max -160.0 (min 160.0
                                       (+ ppitch (* dy MOUSE-PITCH-SENS))))))
       (set! mouse-last (cons x y))
       (maybe-recenter! x y)]
      [else (void)]))

  (define (on-key e)
    (define kc (send e get-key-code))
    (cond
      [(memq kc '(wheel-up wheel-down wheel-left wheel-right)) (void)]
      [(eq? kc 'release)
       (hash-remove! keys (norm-key (send e get-key-release-code)))]
      [else
       (define k (norm-key kc))
       (unless (hash-ref keys k #f)
         (handle-press k (now-ms)))
       (hash-set! keys k #t)]))

  (define frame
    (new (class frame%
           (super-new)
           (define/augment (on-close) (shutdown!)))
         [label (format "Apex Racket Legends — ~a (~a)"
                        my-name
                        (case role
                          [(solo) "ソロ練習"]
                          [(host) "ホスト"]
                          [else "クライアント"]))]
         [width VIEW-W] [height VIEW-H]))

  (define canvas
    (new (class canvas%
           (super-new)
           (define/override (on-char e) (on-key e))
           (define/override (on-event e) (on-mouse e))
           ;; デバッグ用: 現在の画面をPNGに書き出す
           (define/public (snapshot path)
             (define bmp (make-bitmap VIEW-W VIEW-H))
             (define bdc (new bitmap-dc% [bitmap bmp]))
             (render bdc)
             (send bdc set-bitmap #f)
             (send bmp save-file path 'png)))
         [parent frame]
         [min-width VIEW-W] [min-height VIEW-H]
         ;; フルスクリーン等でキャンバスが大きいときは
         ;; 論理解像度 (960×540) をレターボックス付きで拡大描画する
         [paint-callback
          (λ (c dc)
            (define-values (cw ch) (send c get-client-size))
            (cond
              [(and (= cw VIEW-W) (= ch VIEW-H)) (render dc)]
              [else
               (define s (min (/ cw VIEW-W) (/ ch VIEW-H)))
               (send dc set-pen "black" 0 'transparent)
               (send dc set-brush BLACK 'solid)
               (send dc draw-rectangle 0 0 cw ch)
               (define saved (send dc get-transformation))
               (send dc translate
                     (/ (- cw (* s VIEW-W)) 2)
                     (/ (- ch (* s VIEW-H)) 2))
               (send dc scale s s)
               (render dc)
               (send dc set-transformation saved)]))]))

  (define timer (new timer% [notify-callback tick] [interval TICK-MS]))

  ;; ---------- 開始 ----------
  (respawn-self! #:fixed #t)
  (when (and authority? (> nbots 0)) (spawn-bots!))
  (send frame show #t)
  (send canvas focus)
  ;; ゲーム中はカーソルを隠す (クロスヘアが照準)
  (send canvas set-cursor (make-object cursor% 'blank))
  frame)
