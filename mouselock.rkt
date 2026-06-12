#lang racket
;; mouselock.rkt — マウスカーソルを画面座標へワープさせる (macOS / Windows)
;;   FPSのマウス視点操作で、カーソルが画面端に達して動かせなくなるのを防ぐ。
;;   - macOS  : CoreGraphics の CGWarpMouseCursorPosition
;;   - Windows: user32.dll の SetCursorPos
;;   どちらも使えない環境では warp-available? が #f になり、
;;   ウィンドウ内のみの相対移動にフォールバックする。
(require ffi/unsafe)

(provide warp-available? warp-pointer!)

(define os (system-type 'os))

;; ---------------- macOS ----------------
(define cg-lib
  (and (eq? os 'macosx)
       (with-handlers ([exn:fail? (λ (e) #f)])
         (ffi-lib
          "/System/Library/Frameworks/CoreGraphics.framework/CoreGraphics"))))

(define-cstruct _CGPoint ([x _double] [y _double]))

(define mac-warp
  (and cg-lib
       (get-ffi-obj "CGWarpMouseCursorPosition" cg-lib
                    (_fun _CGPoint -> _int32)
                    (λ () #f))))

;; ワープ直後のマウスイベント抑制 (既定~0.25秒) を無効化する。
;; 非推奨APIだが現行 macOS でも有効。無ければ無視。
(define suppress-fn
  (and cg-lib
       (get-ffi-obj "CGSetLocalEventsSuppressionInterval" cg-lib
                    (_fun _double -> _int32)
                    (λ () #f))))
(when suppress-fn
  (void (suppress-fn 0.0)))

;; ---------------- Windows ----------------
(define user32-lib
  (and (eq? os 'windows)
       (with-handlers ([exn:fail? (λ (e) #f)])
         (ffi-lib "user32"))))

(define win-warp
  (and user32-lib
       (get-ffi-obj "SetCursorPos" user32-lib
                    (_fun _int _int -> _bool)
                    (λ () #f))))

;; ---------------- 共通 API ----------------
(define (warp-available?)
  (or (and mac-warp #t) (and win-warp #t)))

;; グローバル画面座標 (メインディスプレイ左上原点・y下向き) へカーソルを移動
(define (warp-pointer! x y)
  (cond
    [mac-warp
     (void (mac-warp (make-CGPoint (exact->inexact x) (exact->inexact y))))
     #t]
    [win-warp
     (void (win-warp (exact-round x) (exact-round y)))
     #t]
    [else #f]))
