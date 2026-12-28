#lang racket/base
(require racket/class
         racket/math
         racket/draw/private/local
         racket/draw/private/dc
         racket/draw/unsafe/cairo
         (only-in racket/draw/private/cairo-dispatch
                  skia-in-use? create-document-cr finish-document-cr
                  [cairo_destroy d:cairo_destroy]
                  [cairo_show_page d:cairo_show_page])
         racket/draw/private/bitmap
         racket/draw/private/bitmap-dc
         racket/draw/private/record-dc
         racket/draw/private/ps-setup
         ffi/unsafe
         ffi/unsafe/objc
         "../../lock.rkt"
         "dc.rkt"
         "frame.rkt"
         "cg.rkt"
         "utils.rkt"
         "types.rkt"
         "queue.rkt")

(provide 
 (protect-out printer-dc%
              show-print-setup))

(import-class NSPrintOperation NSView NSGraphicsContext
              NSPrintInfo NSDictionary NSPageLayout
              NSNumber)

(define _CGPDFDocumentRef (_cpointer 'CGPDFDocumentRef))
(define _CGPDFPageRef (_cpointer 'CGPDFPageRef))
(define _CGDataProviderRef (_cpointer 'CGDataProviderRef))
(define _CFDataRef (_cpointer 'CFDataRef))
(define-cf CFDataCreate (_fun _pointer _bytes _long -> _CFDataRef))
(define-cf CFRelease (_fun _pointer -> _void))
(define-appserv CGDataProviderCreateWithCFData (_fun _CFDataRef -> _CGDataProviderRef))
(define-appserv CGDataProviderRelease (_fun _CGDataProviderRef -> _void))
(define-appserv CGPDFDocumentCreateWithProvider (_fun _CGDataProviderRef
                                                      -> (_or-null _CGPDFDocumentRef)))
(define-appserv CGPDFDocumentRelease (_fun _CGPDFDocumentRef -> _void))
(define-appserv CGPDFDocumentGetPage (_fun _CGPDFDocumentRef _size -> (_or-null _CGPDFPageRef)))
(define-appserv CGContextDrawPDFPage (_fun _CGContextRef _CGPDFPageRef -> _void))

;; Converts PDF bytes to a CoreGraphics PDF document, or #f
(define (bytes->pdf-document bstr)
  (define data (CFDataCreate #f bstr (bytes-length bstr)))
  (define provider (CGDataProviderCreateWithCFData data))
  (CFRelease data)
  (begin0
    (CGPDFDocumentCreateWithProvider provider)
    (CGDataProviderRelease provider)))

(define NSPortraitOrientation  0)
(define NSLandscapeOrientation 1)

(define-cocoa NSPrintScalingFactor _id)

(define-objc-class PrinterView NSView
  [wxb]
  [-a _BOOL (knowsPageRange: [_NSRange-pointer rng])
      (set-NSRange-location! rng 1)
      (set-NSRange-length! rng (let ([wx (->wx wxb)])
                                 (if wx
                                     (send wx get-page-count)
                                     0)))
      #t]
  [-a _NSRect (rectForPage: [_NSInteger n])
      (let ([wx (->wx wxb)])
        (if wx
            (send wx get-rect-for-page n)
            (make-NSRect (make-NSPoint 0 0)
                         (make-NSSize 10 10))))]
  [-a _void (beginPageInRect: [_NSRect aRect] atPlacement: [_NSPoint location])
      (let ([wx (->wx wxb)])
        (when wx
          (send wx start-page-at aRect)))
      (super-tell #:type _void beginPageInRect: #:type _NSRect aRect atPlacement:  #:type _NSPoint location)]
  [-a _void (drawPageBorderWithSize: [_NSSize size])
      (let ([wx (->wx wxb)])
        (when wx
          (send wx draw-print-page self size)))])

(define (make-print-info [prev #f])
  (as-objc-allocation-with-retain
   (tell (tell NSPrintInfo alloc)
         initWithDictionary:
         (if prev
             (tell prev dictionary)
             (tell NSDictionary dictionary)))))

(define (get-scaling-factor print-info)
  ;; 10.6 only:
  #;
  (tell #:type _CGFloat print-info scalingFactor)
  (atomically
   (with-autorelease
    (tell #:type _double
          (tell (tell print-info dictionary) 
                objectForKey: NSPrintScalingFactor)
          doubleValue))))

(define (install-pss-to-print-info pss print-info)
  (tellv print-info setOrientation: #:type _int (if (eq? (send pss get-orientation) 'landscape)
                                                    NSLandscapeOrientation
                                                    NSPortraitOrientation))
  (let ([scale (let ([x (box 0)]
                     [y (box 0)])
                 (send pss get-scaling x y)
                 (unbox y))])
    ;; 10.6 only:
    #;
    (tellv print-info setScalingFactor: #:type _CGFloat scale)
    (atomically
     (with-autorelease
      (tellv (tell print-info dictionary) 
             setObject: (tell NSNumber numberWithDouble: #:type _double scale)
             forKey: NSPrintScalingFactor)))))

(define NSOkButton 1)

(define (show-print-setup parent)
  (promote-to-gui!)
  (force-global-flush-resume)
  (let* ([pss (current-ps-setup)]
         [print-info (let ([pi (send pss get-native)])
                       (or pi
                           (let ([pi (make-print-info)])
                             (send pss set-native pi make-print-info)
                             pi)))])
    (install-pss-to-print-info pss print-info)
    (if (atomically
         (let ([front (get-front)])
           (begin0
            (= (tell #:type _NSInteger (tell NSPageLayout pageLayout) runModalWithPrintInfo: print-info)
               NSOkButton)
            (when front
              (tellv (send front get-cocoa-window) makeKeyAndOrderFront: #f)))))
        (begin
          (let ([o (tell #:type _int print-info orientation)])
            (send pss set-orientation (if (= o NSLandscapeOrientation)
                                          'landscape
                                          'portrait)))
          (let ([s (get-scaling-factor print-info)])
            (send pss set-scaling s s))
          #t)
        #f)))

(define printer-dc%
  (class (record-dc-mixin (dc-mixin bitmap-dc-backend%))
    (init [parent #f])

    ;; With Skia, pages are replayed into a PDF document that is drawn to the printer, so
    ;; the bitmap is used only for measuring
    (super-make-object (if skia-in-use?
                           (make-object bitmap% 1 1)
                           (make-object quartz-bitmap% 1 1)))

    (inherit get-recorded-command
             reset-recording)

    (define pages null)
    (define/override (end-page)
      (set! pages (cons (get-recorded-command) pages))
      (reset-recording))

    (define print-info (or (let-values ([(pi copier)
                                         (send (current-ps-setup)
                                               get-native-copy)])
                             pi)
                           (make-print-info)))
      
    (install-pss-to-print-info (current-ps-setup) print-info)

    (define-values (page-width page-height page-scaling)
      (let ([s (NSRect-size (tell #:type _NSRect print-info imageablePageBounds))]
            [scaling (get-scaling-factor print-info)])
        (values (NSSize-width s)
                (NSSize-height s)
                scaling)))

    (define/override (get-size)
      (values (/ page-width page-scaling) (/ page-height page-scaling)))

    (define/override (get-device-scale)
      (values page-scaling page-scaling))

    (define current-page 0)

    (define/public (get-page-count) (length pages))
    (define/public (get-rect-for-page i)
      (make-NSRect (make-NSPoint 0 (* (sub1 i) page-height))
                   (make-NSSize page-width page-height)))
    (define/public (start-page-at r)
      (set! current-page (inexact->exact (round (/ (NSPoint-y (NSRect-origin r)) page-height)))))
    (define/public (draw-print-page view-cocoa s)
      (let ([f (tell #:type _NSRect view-cocoa frame)])
        (tellv view-cocoa lockFocus)

        (let ([cg (tell #:type _CGContextRef (tell NSGraphicsContext currentContext) graphicsPort)]
              [s (tell #:type _NSSize print-info paperSize)]
              [b (tell #:type _NSRect print-info imageablePageBounds)])
          (CGContextTranslateCTM cg 0 (/ (NSSize-height s) page-scaling))
          (CGContextScaleCTM cg 1 -1)
          (CGContextTranslateCTM cg 
                                 (/ (NSPoint-x (NSRect-origin b)) page-scaling)
                                 (/ (- (NSSize-height s)
                                       (+ (NSPoint-y (NSRect-origin b))
                                          (NSSize-height (NSRect-size b))))
                                    page-scaling))
          (define w (inexact->exact (ceiling (/ page-width page-scaling))))
          (define h (inexact->exact (ceiling (/ page-height page-scaling))))
          (define doc (get-pdf-document w h))
          (define page (and doc (CGPDFDocumentGetPage doc (add1 current-page))))
          (cond
            [page
             ;; The context's y-axis points down, while a PDF page's points up
             (CGContextClipToRect cg (make-NSRect (make-NSPoint 0 0) (make-NSSize w h)))
             (CGContextTranslateCTM cg 0 h)
             (CGContextScaleCTM cg 1 -1)
             (CGContextDrawPDFPage cg page)]
            [else
             ;; Without Skia, or if its PDF document could not be created, replay the page
             ;; with Cairo
             (let* ([surface (cairo_quartz_surface_create_for_cg_context cg w h)]
                    [cr (cairo_create surface)])
               (cairo_surface_destroy surface)
               (send (make-page-dc cr) replay-page current-page)
               (cairo_destroy cr))]))

        (tellv view-cocoa unlockFocus)))

    (define/private (make-page-dc cr)
      (make-object (dc-mixin
                    (class default-dc-backend%
                      (define/override (get-cr) cr)
                      (define/public (replay-page i)
                        ((list-ref (reverse pages) i) this))
                      (super-new)))))

    ;; With Skia, all pages are replayed once into a PDF document, which is kept until
    ;; printing ends; 'none means that no document could be created
    (define pdf-doc #f)
    (define/private (get-pdf-document w h)
      (unless pdf-doc
        (set! pdf-doc
              (or (and skia-in-use?
                       (let ([cr (create-document-cr 'pdf w h)])
                         (and cr
                              (let ([dc (make-page-dc cr)])
                                (for ([i (in-range (length pages))])
                                  (send dc replay-page i)
                                  (d:cairo_show_page cr))
                                (define bstr (finish-document-cr cr))
                                (d:cairo_destroy cr)
                                (bytes->pdf-document bstr)))))
                  'none)))
      (and (not (eq? pdf-doc 'none)) pdf-doc))

    (define/override (end-doc)
      (promote-to-gui!)
      (force-global-flush-resume)

      (define view-cocoa (as-objc-allocation-with-retain
                          (tell (tell PrinterView alloc) 
                                initWithFrame: #:type _NSRect (make-NSRect
                                                               (make-NSPoint 0 0)
                                                               (make-NSSize 10 10)))))
      (define op-cocoa (as-objc-allocation-with-retain
                        (tell NSPrintOperation printOperationWithView: view-cocoa
                              printInfo: print-info)))

      (set-ivar! view-cocoa wxb (->wxb this))

      (atomically
       (let ([front (get-front)])
         (tellv op-cocoa runOperation)
         (when pdf-doc
           (unless (eq? pdf-doc 'none) (CGPDFDocumentRelease pdf-doc))
           (set! pdf-doc #f))
         (when front
           (tellv (send front get-cocoa-window) makeKeyAndOrderFront: #f)))))))
