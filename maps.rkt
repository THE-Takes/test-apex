#lang racket
;; maps.rkt — アリーナマップの定義
(require racket/math)

(provide MAP-W MAP-H wall? wall-at? spawn-points map-center random-open-tile)

(define MAP-W 32)
(define MAP-H 24)

(define grid (make-bytes (* MAP-W MAP-H) 0))

(define (set-wall! x y)
  (bytes-set! grid (+ x (* y MAP-W)) 1))

(define (fill! x y w h)
  (for* ([i (in-range x (+ x w))]
         [j (in-range y (+ y h))])
    (set-wall! i j)))

;; 外周
(fill! 0 0 MAP-W 1)
(fill! 0 (- MAP-H 1) MAP-W 1)
(fill! 0 0 1 MAP-H)
(fill! (- MAP-W 1) 0 1 MAP-H)

;; 中央の建物 (右側が開口部のコの字)
(fill! 13 10 6 1)
(fill! 13 13 6 1)
(fill! 13 11 1 2)

;; 四隅の部屋風の壁
(fill! 5 5 4 1)   (fill! 5 5 1 3)
(fill! 23 5 4 1)  (fill! 26 5 1 3)
(fill! 5 18 4 1)  (fill! 5 16 1 3)
(fill! 23 18 4 1) (fill! 26 16 1 3)

;; 通路の柱
(fill! 10 8 2 2)  (fill! 20 8 2 2)
(fill! 10 14 2 2) (fill! 20 14 2 2)

;; 横長の遮蔽物
(fill! 3 11 4 1)  (fill! 25 11 4 1)
(fill! 15 4 2 3)  (fill! 15 17 2 3)

;; タイル座標が壁かどうか (範囲外は壁扱い)
(define (wall? x y)
  (or (< x 0) (< y 0) (>= x MAP-W) (>= y MAP-H)
      (= 1 (bytes-ref grid (+ x (* y MAP-W))))))

;; 実数座標が壁かどうか
(define (wall-at? fx fy)
  (wall? (exact-floor fx) (exact-floor fy)))

;; スポーン地点 (タイル中心の実数座標)
(define spawn-points
  '((2.5 2.5) (29.5 2.5) (2.5 21.5) (29.5 21.5)
    (16.5 2.5) (16.5 21.5) (2.5 12.5) (29.5 12.5)))

(define (map-center)
  (values (/ MAP-W 2.0) (/ MAP-H 2.0)))

;; ランダムな空きタイルの中心座標
(define (random-open-tile)
  (define x (+ 1 (random (- MAP-W 2))))
  (define y (+ 1 (random (- MAP-H 2))))
  (if (wall? x y)
      (random-open-tile)
      (values (+ x 0.5) (+ y 0.5))))

(module+ main
  ;; 簡易表示テスト
  (for ([y (in-range MAP-H)])
    (displayln
     (list->string
      (for/list ([x (in-range MAP-W)])
        (if (wall? x y) #\# #\.)))))
  (for ([p spawn-points])
    (when (wall-at? (first p) (second p))
      (error 'maps "スポーン地点が壁の中: ~a" p)))
  (displayln "spawn ok"))
