#lang racket/base

;;;
;;; GPU Rendering for Canvases on macOS
;;;

;; Implements the platform part of GPU canvases (see "../common/gpu.rkt") with Metal: a GPU
;; canvas shows its backing store through a `CAMetalLayer`.
;;
;; All GPU canvases share one Metal device, command queue, and Skia GPU context.

(require ffi/unsafe
         ffi/unsafe/objc
         racket/class
         racket/draw/private/gpu-bitmap
         "utils.rkt"
         "types.rkt"
         "../common/gpu.rkt"
         "../../lock.rkt")

(provide (protect-out get-shared-gpu
                      configure-gpu-layer
                      present-gpu-bitmap
                      hide-gpu-layer))

;; The native part of the shared state is a Metal device and command queue, which are retained
;; (from creation)
(struct metal (device queue))

(define get-shared-gpu
  (make-shared-gpu-getter
   "Metal"
   (lambda ()
     (define metal-lib (ffi-lib "/System/Library/Frameworks/Metal.framework/Metal"))
     (define create-device (get-ffi-obj "MTLCreateSystemDefaultDevice" metal-lib
                                        (_fun -> _id)))
     (define device (create-device))
     (define queue (and device (tell device newCommandQueue)))
     (define ctx (and queue (make-metal-gpu-context device queue)))
     (and ctx (shared-gpu ctx (metal device queue))))))

(define (get-metal) (shared-gpu-native (get-shared-gpu)))

(import-class CAMetalLayer)

(define-cstruct _CGSize ([width _CGFloat] [height _CGFloat]))

;; Configures a GPU canvas's view, which must be layer-backed. Its content is shown by a
;; `CAMetalLayer` that covers the view, as a sublayer of the view's own layer. (A view whose
;; backing layer is a `CAMetalLayer` does not get `updateLayer`.)
(define (configure-gpu-layer view transparent?)
  ;; Redraw (by `updateLayer`) when the view needs display
  (tellv view setLayerContentsRedrawPolicy: #:type _NSInteger 1) ; ...OnSetNeedsDisplay
  (define layer (tell CAMetalLayer layer))
  (tellv (tell view layer) addSublayer: layer)
  (tellv layer setFrame: #:type _NSRect (tell #:type _NSRect view bounds))
  ;; Follow the view's size: kCALayerWidthSizable | kCALayerHeightSizable
  (tellv layer setAutoresizingMask: #:type _uint 18)
  (tellv layer setDevice: (metal-device (get-metal)))
  (tellv layer setOpaque: #:type _BOOL (not transparent?))
  (tellv layer setPixelFormat: #:type _NSUInteger 80) ; MTLPixelFormatBGRA8Unorm
  ;; Present with the window's Core Animation transaction, which keeps the canvas in step with
  ;; the rest of the window and paces presentation like non-GPU drawing
  (tellv layer setPresentsWithTransaction: #:type _BOOL #t))

;; Racket colors are device colors, so the layer's pixels are tagged with the color space of
;; the window or else the main display, which avoids color matching, the same as drawing a
;; bitmap to the window in non-GPU mode (see "image.rkt")
(define (sync-color-space! view layer)
  (define ns-cs (let ([win (tell view window)])
                  (and win (tell win colorSpace))))
  (define cs (or (and ns-cs (tell #:type _pointer ns-cs CGColorSpace))
                 (begin
                   (unless main-display-color-space
                     (set! main-display-color-space (CGDisplayCopyColorSpace (CGMainDisplayID))))
                   main-display-color-space)))
  (define old (tell #:type _pointer layer colorspace))
  (unless (and old cs (CFEqual old cs))
    (tellv layer setColorspace: #:type _pointer cs)))

(define main-display-color-space #f)

(define cg-lib (ffi-lib "/System/Library/Frameworks/CoreGraphics.framework/CoreGraphics"))
(define CGMainDisplayID (get-ffi-obj "CGMainDisplayID" cg-lib (_fun -> _uint32)))
(define CGDisplayCopyColorSpace (get-ffi-obj "CGDisplayCopyColorSpace" cg-lib
                                             (_fun _uint32 -> _pointer)))
(define CFEqual (get-ffi-obj "CFEqual" #f (_fun _pointer _pointer -> _bool)))

;; Shows a GPU bitmap in a view's `CAMetalLayer`. The drawable has the bitmap's pixel size, and
;; the layer scales it to the view's size, which is the same size when the bitmap covers the
;; view at the layer's scale.
(define (present-gpu-bitmap view bm)
  (atomically
   (with-autorelease
    (define layer (gpu-layer view))
    (define s (and (bm . is-a? . gpu-bitmap%)
                   (send bm get-gsurface)))
    (when s
      (define pw (send bm get-width))
      (define ph (send bm get-height))
      (define sc (send bm get-backing-scale))
      (define w (inexact->exact (ceiling (* pw sc))))
      (define h (inexact->exact (ceiling (* ph sc))))
      (define size (tell #:type _CGSize layer drawableSize))
      (unless (and (= (CGSize-width size) w) (= (CGSize-height size) h))
        (tellv layer setDrawableSize: #:type _CGSize (make-CGSize w h)))
      (unless (= sc (tell #:type _CGFloat layer contentsScale))
        (tellv layer setContentsScale: #:type _CGFloat sc))
      (sync-color-space! view layer)
      (when (tell #:type _BOOL layer isHidden)
        (tellv layer setHidden: #:type _BOOL #f))
      (define drawable (tell layer nextDrawable))
      (when drawable
        (define texture (tell drawable texture))
        (when (gpu-bitmap-present-to-metal-texture bm texture
                                                   (tell #:type _NSUInteger texture width)
                                                   (tell #:type _NSUInteger texture height))
          ;; With `presentsWithTransaction`, the drawable is presented after the drawing is
          ;; scheduled on the GPU, and the presentation takes effect with the current
          ;; transaction
          (define command (tell (metal-queue (get-metal)) commandBuffer))
          (tellv command commit)
          (tellv command waitUntilScheduled)
          (tellv drawable present)))))))

;; Hides the layer of a GPU canvas that has nothing to show, so that the window shows through,
;; as for a non-GPU canvas that draws nothing
(define (hide-gpu-layer view)
  (atomically
   (tellv (gpu-layer view) setHidden: #:type _BOOL #t)))

(define (gpu-layer view)
  (tell (tell (tell view layer) sublayers) objectAtIndex: #:type _NSUInteger 0))
