#lang racket/base

;;;
;;; GPU Rendering for Canvases with Gtk
;;;

;; Implements the platform part of GPU canvases (see "../common/gpu.rkt") with OpenGL. All GPU
;; canvases share one GL context and one Skia GPU context.
;;
;; A canvas shows its backing store as part of Gtk's drawing, from the canvas widget's "draw"
;; signal, instead of through a native subwindow of its own. So, clipping, stacking, and
;; transparency work the same as for a canvas that draws with the CPU. The way that a GPU
;; rendering gets into Gtk's drawing depends on the window system, and it uses the same GL
;; binding as "gl-context.rkt":
;;
;;  * Wayland, using EGL: The backing store is drawn to a texture, and the texture is made
;;    available as an `EGLImage` to a GL context that is created by GDK for the canvas's
;;    window. GDK then draws the texture as it composes the window, which GDK does with GL
;;    after a GL context has been created for the window. An `EGLImage` is needed because GDK's
;;    GL contexts share textures only within a top-level window.
;;
;;  * X11, using GLX: The backing store is drawn to an X pixmap, and Cairo has the X server draw
;;    the pixmap to the window. The pixmap has an alpha channel, so its visual does not have to
;;    match the window's.
;;
;; An intermediate texture or pixmap is a "target", and each canvas keeps one for as long as its
;; window stays the same and the canvas stays the same size.

(require ffi/unsafe
         ffi/unsafe/atomic
         ffi/unsafe/define
         racket/class
         racket/draw/private/gpu-bitmap
         racket/draw/unsafe/cairo
         "utils.rkt"
         "types.rkt"
         "window.rkt"
         "queue.rkt"
         "x11.rkt"
         "gl-context.rkt"
         "../common/gpu.rkt")

(provide (protect-out get-shared-gpu
                      present-gpu-bitmap
                      release-gpu-target))

;; The native part of the shared state: how to use a target, where `draw-to-target` and
;; `show-target` are called with the arguments of `present-gpu-bitmap`
(struct gl (make-target     ; GdkWindow w h -> target
            draw-to-target  ; target bitmap -> boolean
            show-target     ; target bitmap cairo_t GdkWindow scale -> void
            free-target))   ; target -> void

(struct target (w h         ; in pixels
                native      ; `egl-target` or `glx-target`
                [live? #:mutable]))

(define get-shared-gpu
  (make-shared-gpu-getter
   "OpenGL"
   (lambda ()
     (call-as-atomic
      (lambda ()
        (if wayland?
            (make-egl-shared-gpu)
            (make-glx-shared-gpu)))))))

;; ----------------------------------------
;; GL functions

(define (get-gl-address name)
  (if wayland?
      (eglGetProcAddress name)
      (glXGetProcAddressARB name)))

;; GL functions are found on demand, since they are needed only if a canvas uses the GPU
(define-syntax-rule (define-gl id type)
  (define id
    (let ([proc #f])
      (lambda args
        (unless proc
          (set! proc (cast (or (get-gl-address (symbol->string 'id))
                               (error 'id "not available"))
                           _pointer
                           type)))
        (apply proc args)))))

(define-gl glGetString (_fun _uint -> _string/latin-1))
(define-gl glGetError (_fun -> _uint))
(define-gl glFinish (_fun -> _void))
(define-gl glGetIntegerv (_fun _uint (v : (_ptr o _int atomic-interior)) -> _void -> v))
(define-gl glGenTextures (_fun (_int = 1) (v : (_ptr o _uint atomic-interior)) -> _void -> v))
(define-gl glBindTexture (_fun _uint _uint -> _void))
(define-gl glTexParameteri (_fun _uint _uint _int -> _void))
(define-gl glTexImage2D (_fun _uint _int _int _int _int _int _uint _uint _pointer -> _void))
(define-gl glDeleteTextures (_fun (_int = 1) (_ptr i _uint atomic-interior) -> _void))
(define-gl glBindBuffer (_fun _uint _uint -> _void))
(define-gl glGenFramebuffers (_fun (_int = 1) (v : (_ptr o _uint atomic-interior)) -> _void -> v))
(define-gl glBindFramebuffer (_fun _uint _uint -> _void))
(define-gl glFramebufferTexture2D (_fun _uint _uint _uint _uint _int -> _void))
(define-gl glCheckFramebufferStatus (_fun _uint -> _uint))
(define-gl glDeleteFramebuffers (_fun (_int = 1) (_ptr i _uint atomic-interior) -> _void))
(define-gl glEGLImageTargetTexture2DOES (_fun _uint _pointer -> _void))

(define GL_RENDERER #x1F01)
(define GL_NO_ERROR 0)
(define GL_TEXTURE #x1702) ; used by GDK to identify a kind of source
(define GL_TEXTURE_2D #x0DE1)
(define GL_TEXTURE_BINDING_2D #x8069)
(define GL_TEXTURE_MAG_FILTER #x2800)
(define GL_TEXTURE_MIN_FILTER #x2801)
(define GL_NEAREST #x2600)
(define GL_RGBA #x1908)
(define GL_RGBA8 #x8058)
(define GL_UNSIGNED_BYTE #x1401)
(define GL_PIXEL_UNPACK_BUFFER #x88EC)
(define GL_PIXEL_UNPACK_BUFFER_BINDING #x88EF)
(define GL_FRAMEBUFFER #x8D40)
(define GL_FRAMEBUFFER_BINDING #x8CA6)
(define GL_COLOR_ATTACHMENT0 #x8CE0)
(define GL_FRAMEBUFFER_COMPLETE #x8CD5)

;; A GL implementation that runs on the CPU is slower than Skia's own CPU rendering, so it does
;; not count as a GPU unless it is specifically allowed. The shared GL context must be current.
(define (check-renderer)
  (define renderer (or (glGetString GL_RENDERER) "unknown"))
  (when (and (regexp-match? #rx"(?i:llvmpipe|softpipe|swrast|software|swiftshader)" renderer)
             (not software-gpu-allowed?))
    (error (format (string-append "OpenGL is implemented in software (~a);"
                                  " set PLT_DRAW_GPU to \"software\" to use it, anyway")
                   renderer))))

;; Returns the result of `thunk`, calling `activate` before and its result (if any) after; see
;; `make-gl-gpu-context` for the protocol
(define (call-activated activate thunk)
  (define restore (activate))
  (dynamic-wind
   void
   thunk
   (lambda () (when restore (restore)))))

;; ----------------------------------------
;; Wayland, using EGL

(define _GdkGLContext (_cpointer/null 'GdkGLContext))

(define-gdk gdk_window_create_gl_context (_fun _GdkWindow (_pointer = #f) -> _GdkGLContext)
  #:make-fail make-not-available)
(define-gdk gdk_gl_context_realize (_fun _GdkGLContext (_pointer = #f) -> _gboolean)
  #:make-fail make-not-available)
(define-gdk gdk_gl_context_make_current (_fun _GdkGLContext -> _void)
  #:make-fail make-not-available)
(define-gdk gdk_gl_context_clear_current (_fun -> _void)
  #:make-fail make-not-available)
(define-gdk gdk_cairo_draw_from_gl (_fun _cairo_t _GdkWindow
                                         _int _int ; texture and its kind
                                         _int      ; scale
                                         _int _int _int _int
                                         -> _void)
  #:make-fail make-not-available)

(define-gtk gtk_window_new (_fun _int -> _GtkWidget))
(define-gtk gtk_widget_realize (_fun _GtkWidget -> _void))
(define-gtk gtk_widget_destroy (_fun _GtkWidget -> _void))

(define EGL_GL_TEXTURE_2D_KHR #x30B1)

(struct egl-target (texture fbo  ; in the shared context
                    image        ; `EGLImage` for the texture
                    gdk-context  ; GDK's context for the canvas's window
                    gdk-texture)); the image as a texture in GDK's context

(define (make-egl-shared-gpu)
  ;; Create a window, which is never shown, to check that GDK can draw with GL and to find the
  ;; `EGLDisplay` that it uses
  (define top (gtk_window_new 0))
  (gtk_widget_realize top)
  (dynamic-wind
   void
   (lambda ()
     (define display
       (call-with-gdk-context (create-gdk-context (widget-window top))
                              #:unref? #t
                              eglGetCurrentDisplay))
     (unless display (error "GDK does not use EGL"))
     (unless (eglBindAPI EGL_OPENGL_API) (error "EGL does not support OpenGL"))
     ;; No surface is ever used with the context, so the choice of configuration is not important
     (define config (or (eglChooseConfig display
                                         (list EGL_RENDERABLE_TYPE EGL_OPENGL_BIT
                                               EGL_RED_SIZE 8
                                               EGL_GREEN_SIZE 8
                                               EGL_BLUE_SIZE 8
                                               EGL_NONE))
                        (error "no suitable EGL configuration")))
     (define context (or (for/or ([attribs (in-list
                                            (list
                                             (list EGL_CONTEXT_MAJOR_VERSION 3
                                                   EGL_CONTEXT_MINOR_VERSION 3
                                                   EGL_CONTEXT_OPENGL_PROFILE_MASK
                                                   EGL_CONTEXT_OPENGL_CORE_PROFILE_BIT
                                                   EGL_NONE)
                                             (list EGL_NONE)))])
                           (eglCreateContext display config #f attribs))
                         (error "could not create an EGL context")))

     (define (activate)
       (cond
         [(let ([c (eglGetCurrentContext)]) (and c (ptr-equal? c context))) #f]
         [else
          (define restore (save-egl-current display))
          (unless (eglMakeCurrent display #f #f context)
            (error "could not use EGL context without a surface"))
          restore]))

     (call-activated activate check-renderer)

     (define native
       (gl (lambda (win w h) (make-egl-target display context activate win w h))
           (lambda (t bm)
             (call-activated
              activate
              (lambda ()
                (begin0
                  (gpu-bitmap-present-to-gl-framebuffer bm (egl-target-fbo (target-native t))
                                                        (target-w t) (target-h t))
                  ;; GDK's context must see completed drawing
                  (glFinish)))))
           show-egl-target
           (lambda (t) (free-egl-target t display activate))))

     ;; Make sure that a target works before any canvas relies on it
     (free-target! native (make-target native (widget-window top) 1 1))

     (define ctx (make-gl-gpu-context activate #:get-proc-address eglGetProcAddress))
     (when ctx
       ;; GDK will use GL to draw windows
       (set-gtk-iteration-wrapper! (make-isolate-gdk-gl display)))
     (and ctx (shared-gpu ctx native)))
   (lambda ()
     (gtk_widget_destroy top))))

;; Returns a procedure to restore the current EGL state
(define (save-egl-current display)
  (define old-context (eglGetCurrentContext))
  (cond
    [old-context
     (define old-display (eglGetCurrentDisplay))
     (define old-draw (eglGetCurrentSurface EGL_DRAW))
     (define old-read (eglGetCurrentSurface EGL_READ))
     (lambda () (void (eglMakeCurrent old-display old-draw old-read old-context)))]
    [else
     (lambda () (void (eglMakeCurrent display #f #f #f)))]))

;; GDK tracks the context that it has made current, and it doesn't know when another context
;; is made current with EGL directly, as for a `gl-context<%>`. Meanwhile, a Racket thread that
;; is using a `gl-context<%>` can be swapped out while GDK handles events and draws windows. So,
;; arrange for GDK to never have a current context outside of its event handling, and restore any
;; other context afterward.
(define ((make-isolate-gdk-gl display) iterate)
  (define restore (and (eglGetCurrentContext)
                       (save-egl-current display)))
  (begin0
    (iterate)
    (gdk_gl_context_clear_current)
    (when restore (restore))))

;; Returns a context that the caller must `g_object_unref`
(define (create-gdk-context win)
  (define c (or (gdk_window_create_gl_context win)
                (error "GDK could not create a GL context")))
  (unless (gdk_gl_context_realize c)
    (g_object_unref c)
    (error "GDK could not realize a GL context"))
  c)

(define (call-with-gdk-context c thunk #:unref? [unref? #f])
  (define restore (save-egl-current (eglGetCurrentDisplay)))
  (dynamic-wind
   (lambda ()
     ;; Clear first in case GDK's idea of the current context is out of date
     (gdk_gl_context_clear_current)
     (gdk_gl_context_make_current c))
   thunk
   (lambda ()
     (gdk_gl_context_clear_current)
     (when unref? (g_object_unref c))
     (restore))))

(define-values (eglCreateImageKHR eglDestroyImageKHR)
  (let ([get (lambda (name type)
               (define proc #f)
               (lambda args
                 (unless proc
                   (set! proc (cast (or (eglGetProcAddress name)
                                        (error (string->symbol name) "not available"))
                                    _pointer type)))
                 (apply proc args)))])
    (values (get "eglCreateImageKHR" (_fun _pointer _pointer _uint _intptr (_pointer = #f)
                                           -> _pointer))
            (get "eglDestroyImageKHR" (_fun _pointer _pointer -> _bool)))))

(define (make-egl-target display context activate win w h)
  (define gdk-context (create-gdk-context win))
  (define-values (texture fbo image)
    (call-activated
     activate
     (lambda ()
       ;; Skia expects its GL bindings to be left alone
       (define old-texture (glGetIntegerv GL_TEXTURE_BINDING_2D))
       (define old-buffer (glGetIntegerv GL_PIXEL_UNPACK_BUFFER_BINDING))
       (define old-fbo (glGetIntegerv GL_FRAMEBUFFER_BINDING))
       (define texture (glGenTextures))
       (glBindTexture GL_TEXTURE_2D texture)
       (glBindBuffer GL_PIXEL_UNPACK_BUFFER 0)
       (glTexImage2D GL_TEXTURE_2D 0 GL_RGBA8 w h 0 GL_RGBA GL_UNSIGNED_BYTE #f)
       (set-nearest-filter!)
       (define fbo (glGenFramebuffers))
       (glBindFramebuffer GL_FRAMEBUFFER fbo)
       (glFramebufferTexture2D GL_FRAMEBUFFER GL_COLOR_ATTACHMENT0 GL_TEXTURE_2D texture 0)
       (define ok? (= GL_FRAMEBUFFER_COMPLETE (glCheckFramebufferStatus GL_FRAMEBUFFER)))
       (glBindFramebuffer GL_FRAMEBUFFER old-fbo)
       (glBindBuffer GL_PIXEL_UNPACK_BUFFER old-buffer)
       (glBindTexture GL_TEXTURE_2D old-texture)
       (define image (and ok?
                          (eglCreateImageKHR display context EGL_GL_TEXTURE_2D_KHR texture)))
       (unless image
         (glDeleteFramebuffers fbo)
         (glDeleteTextures texture))
       (values texture fbo image))))
  (define gdk-texture
    (and image
         (call-with-gdk-context
          gdk-context
          (lambda ()
            (let loop () (unless (= GL_NO_ERROR (glGetError)) (loop)))
            (define texture (glGenTextures))
            (glBindTexture GL_TEXTURE_2D texture)
            (glEGLImageTargetTexture2DOES GL_TEXTURE_2D image)
            (define ok? (= GL_NO_ERROR (glGetError)))
            (set-nearest-filter!)
            (glBindTexture GL_TEXTURE_2D 0)
            (unless ok? (glDeleteTextures texture))
            (and ok? texture)))))
  (unless gdk-texture
    (when image
      (call-activated
       activate
       (lambda ()
         (eglDestroyImageKHR display image)
         (glDeleteFramebuffers fbo)
         (glDeleteTextures texture))))
    (g_object_unref gdk-context)
    (error "could not share a texture with GDK"))
  (egl-target texture fbo image gdk-context gdk-texture))

(define (set-nearest-filter!)
  (glTexParameteri GL_TEXTURE_2D GL_TEXTURE_MIN_FILTER GL_NEAREST)
  (glTexParameteri GL_TEXTURE_2D GL_TEXTURE_MAG_FILTER GL_NEAREST))

(define (show-egl-target t bm cr win scale)
  ;; GDK's record of the current context can be out of date
  (gdk_gl_context_clear_current)
  (gdk_cairo_draw_from_gl cr win
                          (egl-target-gdk-texture (target-native t)) GL_TEXTURE
                          scale
                          0 0 (target-w t) (target-h t)))

(define (free-egl-target t display activate)
  (define n (target-native t))
  (call-with-gdk-context (egl-target-gdk-context n)
                         #:unref? #t
                         (lambda () (glDeleteTextures (egl-target-gdk-texture n))))
  (call-activated
   activate
   (lambda ()
     (eglDestroyImageKHR display (egl-target-image n))
     (glDeleteFramebuffers (egl-target-fbo n))
     (glDeleteTextures (egl-target-texture n)))))

;; ----------------------------------------
;; X11, using GLX

(define-gdk gdk_error_trap_push (_fun -> _void))
(define-gdk gdk_error_trap_pop (_fun -> _int))

(struct glx-target (pixmap glx-pixmap cairo-surface))

(define (make-glx-shared-gpu)
  (define xdisplay (gdk_x11_display_get_xdisplay (gdk_display_get_default)))
  (define screen (gdk_screen_get_default))
  (define root (gdk_x11_window_get_xid (gdk_screen_get_root_window screen)))
  (define config (or (choose-glx-argb-pixmap-config xdisplay
                                                    (gdk_x11_screen_get_screen_number screen))
                     (error "no suitable GLX configuration")))
  (define visual (XVisualInfo-visual (glXGetVisualFromFBConfig xdisplay config)))

  (define (make w h)
    (define pixmap (XCreatePixmap xdisplay root w h 32))
    (define glx-pixmap (glXCreatePixmap xdisplay config (cast pixmap _Pixmap _ulong) #f))
    (glx-target pixmap glx-pixmap
                (cairo_xlib_surface_create xdisplay (cast pixmap _Pixmap _ulong) visual w h)))

  ;; An X error would normally end the process
  (gdk_error_trap_push)
  (define-values (context activate)
    (with-handlers ([void (lambda (exn)
                            (gdk_error_trap_pop)
                            (raise exn))])
      (define context (or (glx-create-context xdisplay config)
                          (error "could not create a GLX context")))
      ;; GLX in general requires a drawable to make a context current
      (define unused (glx-target-glx-pixmap (make 1 1)))
      (define (activate [drawable unused])
        (cond
          [(let ([c (glXGetCurrentContext)]) (and c (ptr-equal? c context))) #f]
          [else
           (define restore (save-glx-current xdisplay))
           (unless (glXMakeCurrent xdisplay drawable context)
             (error "could not use GLX context"))
           restore]))
      (call-activated activate check-renderer)
      (values context activate)))
  (unless (zero? (gdk_error_trap_pop))
    (error "X error while creating a GLX context"))

  (define ctx (make-gl-gpu-context activate #:get-proc-address glXGetProcAddressARB))
  (and ctx
       (shared-gpu
        ctx
        (gl (lambda (win w h) (make w h))
            (lambda (t bm)
              (define n (target-native t))
              (cairo_surface_flush (glx-target-cairo-surface n))
              (call-activated
               (lambda () (activate (glx-target-glx-pixmap n)))
               (lambda ()
                 (begin0
                   (gpu-bitmap-present-to-gl-framebuffer bm 0 (target-w t) (target-h t))
                   ;; The X server must see completed drawing
                   (glFinish)))))
            show-glx-target
            (lambda (t)
              (define n (target-native t))
              (cairo_surface_destroy (glx-target-cairo-surface n))
              (glXDestroyPixmap xdisplay (glx-target-glx-pixmap n))
              (XFreePixmap xdisplay (glx-target-pixmap n)))))))

(define (save-glx-current xdisplay)
  (define old-context (glXGetCurrentContext))
  (cond
    [old-context
     (define old-display (glXGetCurrentDisplay))
     (define old-draw (glXGetCurrentDrawable))
     (define old-read (glXGetCurrentReadDrawable))
     (lambda () (void (glXMakeContextCurrent old-display old-draw old-read old-context)))]
    [else
     (lambda () (void (glXMakeCurrent xdisplay 0 #f)))]))

(define (show-glx-target t bm cr win scale)
  (define s (glx-target-cairo-surface (target-native t)))
  (define sc (exact->inexact (/ 1 scale)))
  (cairo_surface_mark_dirty s)
  (cairo_save cr)
  (cairo_scale cr sc sc)
  (cairo_set_source_surface cr s 0.0 0.0)
  (cairo_paint cr)
  (cairo_restore cr))

;; ----------------------------------------
;; Canvas targets

(define (get-native) (shared-gpu-native (get-shared-gpu)))

(define (make-target native win w h)
  (define t (target w h ((gl-make-target native) win w h) #t))
  ;; Normally, a canvas releases its target explicitly
  (register-finalizer t (lambda (t) (call-as-atomic (lambda () (free-target! native t)))))
  t)

(define (free-target! native t)
  (when (target-live? t)
    (set-target-live?! t #f)
    ((gl-free-target native) t)))

(define present-failed? #f)

;; Draws a GPU bitmap to `cr`, which is for drawing to the widget `gtk`, and returns the target to
;; supply as `old-t` for the next call for the same widget. Returns #f, with nothing drawn, if the
;; bitmap cannot be drawn using the GPU. Must be called in atomic mode, and doesn't raise an
;; exception.
(define (present-gpu-bitmap gtk cr bm old-t)
  (define scale (gtk_widget_get_scale_factor gtk))
  (define bm-scale (send bm get-backing-scale))
  (define w (inexact->exact (ceiling (* (send bm get-width) bm-scale))))
  (define h (inexact->exact (ceiling (* (send bm get-height) bm-scale))))
  (define native (get-native))
  (define win (widget-window gtk))
  (define t #f)
  (with-handlers ([exn:fail? (lambda (exn)
                               (unless present-failed?
                                 (set! present-failed? #t)
                                 (log-error "canvas GPU rendering could not be shown directly: ~a"
                                            (exn-message exn)))
                               (release-gpu-target (or t old-t))
                               #f)])
    (set! t (cond
              [(and old-t (target-live? old-t) (= w (target-w old-t)) (= h (target-h old-t)))
               old-t]
              [else
               (release-gpu-target old-t)
               (make-target native win w h)]))
    (cond
      [((gl-draw-to-target native) t bm)
       ((gl-show-target native) t bm cr win scale)
       t]
      [else (error "drawing to intermediate target failed")])))

;; Must be called when the widget's window changes or is destroyed; `t` can be #f
(define (release-gpu-target t)
  (when t
    (call-as-atomic (lambda () (free-target! (get-native) t)))))
