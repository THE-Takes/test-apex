#lang racket
;; maps.rkt — アリーナマップの定義 (28×28 の正方形)
(require racket/math)

(provide MAP-W MAP-H wall? wall-at? spawn-points map-center random-open-tile)

(define MAP-W 28)
(define MAP-H 28)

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
(fill! 11 12 6 1)
(fill! 11 15 6 1)
(fill! 11 13 1 2)

;; 四隅の部屋風の壁
(fill! 5 5 4 1)   (fill! 5 5 1 3)
(fill! 19 5 4 1)  (fill! 22 5 1 3)
(fill! 5 22 4 1)  (fill! 5 20 1 3)
(fill! 19 22 4 1) (fill! 22 20 1 3)

;; 通路の柱
(fill! 9 8 2 2)   (fill! 17 8 2 2)
(fill! 9 18 2 2)  (fill! 17 18 2 2)

;; 遮蔽物
(fill! 3 13 4 1)  (fill! 21 13 4 1)
(fill! 13 3 2 3)  (fill! 13 22 2 3)

;; タイル座標が壁かどうか (範囲外は壁扱い)
(define (wall? x y)
  (or (< x 0) (< y 0) (>= x MAP-W) (>= y MAP-H)
      (= 1 (bytes-ref grid (+ x (* y MAP-W))))))

;; 実数座標が壁かどうか
(define (wall-at? fx fy)
  (wall? (exact-floor fx) (exact-floor fy)))

;; スポーン地点 = マップの四隅 (リスポーンは敵から最も遠い角が選ばれる)
(define spawn-points
  '((2.5 2.5) (25.5 2.5) (2.5 25.5) (25.5 25.5)))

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
  (unless (= MAP-W MAP-H)
    (error 'maps "マップが正方形ではない: ~a×~a" MAP-W MAP-H))
  (for ([y (in-range MAP-H)])
    (displayln
     (list->string
      (for/list ([x (in-range MAP-W)])
        (if (wall? x y) #\# #\.)))))
  (for ([p spawn-points])
    (when (wall-at? (first p) (second p))
      (error 'maps "スポーン地点が壁の中: ~a" p)))
  (displayln "spawn ok / square ok"))
