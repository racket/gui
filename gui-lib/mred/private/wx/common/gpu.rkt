#lang racket/base

;;;
;;; GPU Rendering for Canvases, Platform-Independent Part
;;;

;; When racket/draw uses Skia, a canvas can keep its backing store on the GPU and present it to
;; the screen with a native GPU API. A canvas requests that with the 'gpu style, and the
;; `PLT_DRAW_GPU` environment variable can request it for every canvas. A request falls back
;; to ordinary rendering if Skia is not in use, if the platform has no GPU support, or if the
;; GPU is unavailable.
;;
;; Setting `PLT_DRAW_GPU` to "software" requests the GPU for every canvas and also allows a GPU
;; API's software implementation to stand in for missing hardware, where the platform has one.
;; That's useful for testing, but it's normally slower than ordinary rendering.
;;
;; A platform's GPU module (such as "../cocoa/gpu.rkt") creates one shared GPU state with
;; `make-shared-gpu-getter`, where the state holds a Skia GPU context (see
;; racket/draw/private/gpu-bitmap) and the native objects that the platform needs to present
;; to a window. The platform module also implements presenting a GPU bitmap to a canvas's
;; window. Everything else is here, so that all platforms decide and create bitmaps the same
;; way:
;;
;;  * A canvas uses the GPU if `canvas-gpu-context` returns a context, which it keeps.
;;
;;  * Every GPU bitmap for a canvas, both its backing store and the bitmaps that its
;;    `make-bitmap` method creates, is made with `make-canvas-gpu-bitmap`, so that all of them
;;    draw the same way.

(require racket/class
         (only-in racket/draw/private/cairo-dispatch skia-in-use?)
         racket/draw/private/gpu-bitmap)

(provide (protect-out gpu-requested?
                      software-gpu-allowed?
                      (struct-out shared-gpu)
                      make-shared-gpu-getter
                      canvas-gpu-context
                      make-canvas-gpu-bitmap))

(define gpu-setting (getenv "PLT_DRAW_GPU"))

(define all-canvases-gpu?
  (and gpu-setting (not (member gpu-setting '("" "0" "no")))))

;; A platform's GPU API can be implemented in software. A platform module should treat that case
;; as the GPU being unavailable, unless the environment variable specifically allows it, which is
;; useful for testing.
(define software-gpu-allowed?
  (equal? gpu-setting "software"))

;; Reports whether a canvas with `style` asks to use the GPU
(define (gpu-requested? style)
  (or all-canvases-gpu?
      (and (memq 'gpu style) #t)))

;; A Skia GPU context and the platform's native objects for it
(struct shared-gpu (context native))

;; Returns a procedure that returns the shared GPU state, or #f if it is unavailable. The state
;; is created by `create` on the first call, which returns a `shared-gpu` or #f; if creation
;; fails, the failure is logged once, and later calls return #f. Nothing in the state is ever
;; released, since GPU bitmaps can live as long as the process.
(define (make-shared-gpu-getter api-name create)
  (define state #f) ; #f = not yet tried, 'unavailable, or a `shared-gpu`
  (lambda ()
    (unless state
      (set! state
            (or (with-handlers ([exn:fail? (lambda (exn)
                                             (log-error "canvas GPU rendering with ~a unavailable: ~a"
                                                        api-name
                                                        (exn-message exn))
                                             #f)])
                  (define g (create))
                  (unless g
                    (log-error "canvas GPU rendering with ~a unavailable" api-name))
                  g)
                'unavailable)))
    (and (shared-gpu? state) state)))

;; Returns the GPU context for a new canvas, or #f if the canvas should not use the GPU.
;; A platform passes #f for `supported?` when the canvas's other styles or its kind rule out
;; the GPU, such as a 'gl canvas.
(define (canvas-gpu-context style supported? get-shared-gpu)
  (and skia-in-use?
       supported?
       (gpu-requested? style)
       (let ([g (get-shared-gpu)])
         (and g (shared-gpu-context g)))))

;; Makes a bitmap whose storage is on the GPU for a canvas that uses `context`, or returns #f
;; if the bitmap cannot be created
(define (make-canvas-gpu-bitmap context w h alpha? backing-scale)
  (define bm (make-object gpu-bitmap% (max 1 w) (max 1 h) alpha? backing-scale context))
  (and (send bm ok?) bm))
