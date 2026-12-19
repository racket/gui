#lang racket/base

;;;
;;; GPU Rendering for Canvases on Windows
;;;

;; Implements the platform part of GPU canvases (see "../common/gpu.rkt") with Direct3D 12: a
;; GPU canvas shows its backing store through a DXGI swap chain.
;;
;; All GPU canvases share one Direct3D device, command queue, and Skia GPU context.
;;
;; A swap chain that works with Direct3D 12 can be attached directly to a window, but then GDI
;; drawing to the window is never visible again. Instead, a canvas's swap chain is the content
;; of a DirectComposition visual. The visual covers the window's GDI content, but it's
;; underneath any child windows, and the GDI content shows again if the visual is hidden.
;;
;; The Direct3D, DXGI, and DirectComposition APIs are COM interfaces, and only a few methods are
;; needed, so each method is called directly through its position in the interface's table.

(require ffi/unsafe
         ffi/unsafe/atomic
         racket/class
         racket/draw/private/gpu-bitmap
         racket/draw/private/gsurface
         "types.rkt"
         "../common/gpu.rkt"
         "../../lock.rkt")

(provide (protect-out get-shared-gpu
                      gpu-presentable?
                      make-gpu-presenter
                      present-gpu-bitmap
                      hide-gpu-presenter))

;;;
;;; COM
;;;

(define (check-hresult who hr)
  (when (negative? hr)
    (error who "failed with HRESULT 0x~a"
           (number->string (bitwise-and hr #xFFFFFFFF) 16))))

;; Defines a procedure for the method at index `slot` in an interface's table, where the tail of a
;; `_fun` type describes arguments after the object itself. Objects of the same class share a
;; table, so the foreign procedure is remembered for the most recent table entry.
(define-syntax-rule (define-method name slot type ...)
  (define name
    (let ([_method (_wfun _pointer type ...)]
          [address #f]
          [proc #f])
      (lambda (obj . args)
        (define a (ptr-ref (ptr-ref obj _pointer) _intptr slot))
        (unless (eqv? a address)
          (set! proc (cast a _intptr _method))
          (set! address a))
        (apply proc obj args)))))

;; Like `define-method`, but for a method that returns an HRESULT, which is checked
(define-syntax-rule (define-checked-method name slot type ...)
  (define-method name slot type ... -> (hr : _int32) -> (check-hresult 'name hr)))

;; Like `define-checked-method`, but returns an object via a last argument
(define-syntax-rule (define-creation-method name slot type ...)
  (define-method name slot type ... (obj : (_ptr o _pointer)) -> (hr : _int32)
    -> (begin (check-hresult 'name hr) obj)))

;; Interface IDs, in memory order
(define IID_IDXGIFactory4 (bytes #x02 #xea #xc6 #x1b #x36 #xef #x4f #x46
                                 #xbf #x0c #x21 #xca #x39 #xe5 #x16 #x8a))
(define IID_IDXGIAdapter1 (bytes #x61 #x8f #x03 #x29 #x39 #x38 #x26 #x46
                                 #x91 #xfd #x08 #x68 #x79 #x01 #x1a #x05))
(define IID_IDXGISwapChain3 (bytes #xdb #x9b #xd9 #x94 #xf8 #xf1 #xb0 #x4a
                                   #xb2 #x36 #x7d #xa0 #x17 #x0e #xda #xb1))
(define IID_ID3D12Device (bytes #xf1 #x19 #x98 #x18 #xb6 #x1d #x57 #x4b
                                #xbe #x54 #x18 #x21 #x33 #x9b #x85 #xf7))
(define IID_ID3D12CommandQueue (bytes #xa6 #x70 #xc8 #x0e #x7e #x5d #x22 #x4c
                                      #x8c #xfc #x5b #xaa #xe0 #x76 #x16 #xed))
(define IID_ID3D12CommandAllocator (bytes #xe4 #xde #x02 #x61 #x59 #xaf #x09 #x4b
                                          #xb9 #x99 #xb4 #x4d #x73 #xf0 #x9b #x24))
(define IID_ID3D12GraphicsCommandList (bytes #x0f #x0d #x16 #x5b #x1b #xac #x85 #x41
                                             #x8b #xa8 #xb3 #xae #x42 #xa5 #xa4 #x55))
(define IID_ID3D12Fence (bytes #xcf #x3d #x75 #x0a #xd8 #xc4 #x91 #x4b
                               #xad #xf6 #xbe #x5a #x60 #xd9 #x5a #x76))
(define IID_ID3D12Resource (bytes #xbe #x42 #x64 #x69 #x2e #xa7 #x59 #x40
                                  #xbc #x79 #x5b #x5c #x98 #x04 #x0f #xad))
(define IID_IDCompositionDevice (bytes #x3a #xa9 #x7e #xc3 #xaa #xe7 #x0d #x45
                                       #xb1 #x6f #x97 #x46 #xcb #x04 #x07 #xf3))

(define-cstruct _DXGI_SWAP_CHAIN_DESC1
  ([Width _uint32]
   [Height _uint32]
   [Format _int32]
   [Stereo _BOOL]
   [SampleCount _uint32]
   [SampleQuality _uint32]
   [BufferUsage _uint32]
   [BufferCount _uint32]
   [Scaling _int32]
   [SwapEffect _int32]
   [AlphaMode _int32]
   [Flags _uint32]))

(define-cstruct _D3D12_COMMAND_QUEUE_DESC
  ([Type _int32]
   [Priority _int32]
   [Flags _int32]
   [NodeMask _uint32]))

;; With the "transition" variant of the union
(define-cstruct _D3D12_RESOURCE_BARRIER
  ([Type _int32]
   [Flags _int32]
   [pResource _pointer]
   [Subresource _uint32]
   [StateBefore _int32]
   [StateAfter _int32]))

;; IUnknown
(define-creation-method QueryInterface 0 _bytes)
(define-method Release 2 -> _uint32)

;; IDXGIFactory4
(define-method EnumAdapters1 12 _uint32 (obj : (_ptr o _pointer)) -> (hr : _int32)
  -> (and (not (negative? hr)) obj))
(define-creation-method CreateSwapChainForComposition 24 _pointer _DXGI_SWAP_CHAIN_DESC1-pointer _pointer)
(define-creation-method EnumWarpAdapter 27 _bytes)

;; IDXGIAdapter1
(define-checked-method GetDesc1 10 _pointer)

;; IDXGISwapChain3
(define-checked-method Present 8 _uint32 _uint32)
(define-creation-method GetBuffer 9 _uint32 _bytes)
(define-checked-method ResizeBuffers 13 _uint32 _uint32 _uint32 _int32 _uint32)
(define-method GetCurrentBackBufferIndex 36 -> _uint32)

;; ID3D12Device
(define-creation-method CreateCommandQueue 8 _D3D12_COMMAND_QUEUE_DESC-pointer _bytes)
(define-creation-method CreateCommandAllocator 9 _int32 _bytes)
(define-creation-method CreateCommandList 12 _uint32 _int32 _pointer _pointer _bytes)
(define-creation-method CreateFence 36 _uint64 _int32 _bytes)
(define-method GetDeviceRemovedReason 37 -> _int32)

;; ID3D12CommandQueue
(define-method ExecuteCommandLists 10 _uint32 (_ptr i _pointer) -> _void)
(define-checked-method Signal 14 _pointer _uint64)

;; ID3D12GraphicsCommandList
(define-checked-method Close 9)
(define-method ResourceBarrier 26 _uint32 _D3D12_RESOURCE_BARRIER-pointer -> _void)

;; ID3D12Fence
(define-method GetCompletedValue 8 -> _uint64)
(define-checked-method SetEventOnCompletion 9 _uint64 _pointer)

;; IDCompositionDevice
(define-checked-method Commit 3)
(define-creation-method CreateTargetForHwnd 6 _HWND _BOOL)
(define-creation-method CreateVisual 7)

;; IDCompositionTarget
(define-checked-method SetRoot 3 _pointer)

;; IDCompositionVisual
(define-checked-method SetContent 15 _pointer)

(define DXGI_ADAPTER_DESC1-size 312) ; upper bound that covers 32-bit mode
(define DXGI_ADAPTER_DESC1-VendorId-offset 256)
(define DXGI_ADAPTER_DESC1-DeviceId-offset 260)
(define DXGI_ADAPTER_DESC1-Flags-offset (+ 256 16 (* 3 (ctype-sizeof _intptr)) 8))
(define DXGI_ADAPTER_FLAG_SOFTWARE 2)

(define DXGI_FORMAT_UNKNOWN 0)
(define DXGI_FORMAT_B8G8R8A8_UNORM 87)
(define DXGI_USAGE_RENDER_TARGET_OUTPUT #x20)
(define DXGI_SCALING_STRETCH 0) ; required for composition, but nothing is scaled
(define DXGI_SWAP_EFFECT_FLIP_DISCARD 4)
(define DXGI_ALPHA_MODE_PREMULTIPLIED 1)
(define DXGI_ALPHA_MODE_IGNORE 3)

(define D3D_FEATURE_LEVEL_11_0 #xb000)
(define D3D12_COMMAND_LIST_TYPE_DIRECT 0)
(define D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES #xFFFFFFFF)
(define D3D12_RESOURCE_STATE_PRESENT 0)
(define D3D12_RESOURCE_STATE_RENDER_TARGET 4)

;;;
;;; Shared State
;;;

;; The native part of the shared state, which is never released. The fence's value increases with
;; each presentation, and it's used to detect when the GPU has finished with a presentation.
(struct d3d12 (device queue factory composition fence [last-value #:mutable]))

(define get-shared-gpu/even-if-removed
  (make-shared-gpu-getter
   "Direct3D 12"
   (lambda ()
     (define dxgi-lib (ffi-lib "dxgi.dll"))
     (define d3d12-lib (ffi-lib "d3d12.dll"))
     (define dcomp-lib (ffi-lib "dcomp.dll"))
     (define CreateDXGIFactory1
       (get-ffi-obj "CreateDXGIFactory1" dxgi-lib
                    (_wfun _bytes (obj : (_ptr o _pointer)) -> (hr : _int32)
                           -> (begin (check-hresult 'CreateDXGIFactory1 hr) obj))))
     ;; Returns #f on failure
     (define D3D12CreateDevice
       (get-ffi-obj "D3D12CreateDevice" d3d12-lib
                    (_wfun _pointer _int32 _bytes (obj : (_ptr o _pointer)) -> (hr : _int32)
                           -> (and (not (negative? hr)) obj))))
     (define DCompositionCreateDevice
       (get-ffi-obj "DCompositionCreateDevice" dcomp-lib
                    (_wfun _pointer _bytes (obj : (_ptr o _pointer)) -> (hr : _int32)
                           -> (begin (check-hresult 'DCompositionCreateDevice hr) obj))))
     (define factory (CreateDXGIFactory1 IID_IDXGIFactory4))

     (define (try-adapter adapter)
       (define device (D3D12CreateDevice adapter D3D_FEATURE_LEVEL_11_0 IID_ID3D12Device))
       (unless device (Release adapter))
       (values (and device adapter) device))

     ;; Adapters are ordered so that the one for the main display is first
     (define-values (adapter device)
       (let loop ([i 0])
         (define adapter (EnumAdapters1 factory i))
         (cond
           [(not adapter)
            (if software-gpu-allowed?
                (try-adapter (EnumWarpAdapter factory IID_IDXGIAdapter1))
                (values #f #f))]
           [(software-adapter? adapter)
            (Release adapter)
            (loop (add1 i))]
           [else
            (define-values (a device) (try-adapter adapter))
            (if device
                (values a device)
                (loop (add1 i)))])))
     (unless device
       (error "no graphics hardware with Direct3D 12 support"))

     (define queue (CreateCommandQueue device
                                       (make-D3D12_COMMAND_QUEUE_DESC D3D12_COMMAND_LIST_TYPE_DIRECT 0 0 0)
                                       IID_ID3D12CommandQueue))
     (define fence (CreateFence device 0 0 IID_ID3D12Fence))
     (define composition (DCompositionCreateDevice #f IID_IDCompositionDevice))
     (define ctx (make-direct3d-gpu-context adapter device queue))
     (and ctx (shared-gpu ctx (d3d12 device queue factory composition fence 0))))))

;; The "Microsoft Basic Render Driver" is a software implementation. It is normally flagged as
;; software, but when a machine has no graphics hardware, then it can also be listed as the main
;; display's adapter without a flag, so recognize it by its IDs, too.
(define (software-adapter? adapter)
  (define desc (malloc DXGI_ADAPTER_DESC1-size 'atomic-interior))
  (GetDesc1 adapter desc)
  (define (get offset) (ptr-ref desc _uint32 'abs offset))
  (or (not (zero? (bitwise-and (get DXGI_ADAPTER_DESC1-Flags-offset) DXGI_ADAPTER_FLAG_SOFTWARE)))
      (and (= (get DXGI_ADAPTER_DESC1-VendorId-offset) #x1414)
           (= (get DXGI_ADAPTER_DESC1-DeviceId-offset) #x8c))))

;; A device can be "removed" while Racket is running, such as when a graphics driver is updated
;; or reset. Canvases that were using the device fall back to non-GPU drawing when presenting
;; fails, and new canvases do not use the GPU.
(define (get-shared-gpu)
  (define g (get-shared-gpu/even-if-removed))
  (and g
       (not (negative? (GetDeviceRemovedReason (d3d12-device (shared-gpu-native g)))))
       g))

(define (get-d3d12) (shared-gpu-native (get-shared-gpu/even-if-removed)))
(define (get-context) (shared-gpu-context (get-shared-gpu/even-if-removed)))

;; Adds a fence value to the queue that is reached after all work so far
(define (signal-fence! d)
  (define v (add1 (d3d12-last-value d)))
  (set-d3d12-last-value! d v)
  (Signal (d3d12-queue d) (d3d12-fence d) v)
  v)

;; If the device is removed, then all fence values are treated as reached
(define (wait-fence d v)
  (define fence (d3d12-fence d))
  (unless (>= (GetCompletedValue fence) v)
    ;; Providing no event means that the call blocks
    (SetEventOnCompletion fence v #f)))

;;;
;;; Presenting to a Window
;;;

;; The state for showing GPU bitmaps in a canvas's window. Objects are created as needed on the
;; first presentation.
(struct presenter (hwnd
                   [target #:mutable]      ; composition target for the window
                   [visual #:mutable]
                   [swap-chain #:mutable]
                   [buffers #:mutable]     ; list of `buffer`s
                   [width #:mutable]       ; size of buffers in pixels
                   [height #:mutable]
                   [shown? #:mutable])     ; whether the visual's content is the swap chain
  #:authentic)

;; A buffer of a swap chain with a command list that prepares the buffer for presentation after
;; Skia has drawn to it. The commands are always the same, so they are recorded just once.
(struct buffer (resource
                allocator
                commands
                [fence-value #:mutable])   ; reached when the GPU is done with the buffer
  #:authentic)

;; Two buffers are the minimum, but a third allows presenting again without waiting for the
;; screen to refresh
(define BUFFER-COUNT 3)

(define (make-gpu-presenter hwnd)
  (define p (presenter hwnd #f #f #f '() 0 0 #f))
  ;; A window is destroyed sometime after its canvas is unreachable, so release objects for the
  ;; window in the same way
  (register-finalizer p (lambda (p)
                          (start-atomic)
                          (with-handlers ([exn:fail? log-failure])
                            (release-presenter! p))
                          (end-atomic)))
  p)

(define (log-failure exn)
  (log-error "canvas GPU rendering with Direct3D 12 failed: ~a" (exn-message exn)))

(define (gpu-presentable? bm)
  (and (bm . is-a? . gpu-bitmap%)
       (send bm get-gsurface)
       #t))

;; Shows a GPU bitmap in a window. The swap chain has the bitmap's pixel size. If the bitmap has
;; an alpha channel, then it's composited with the window's own content; all bitmaps presented to
;; a window must be the same in that respect. Returns #f if
;; presenting fails, in which case the presenter should not be used again, except to hide it.
(define (present-gpu-bitmap p bm)
  (atomically
   (with-handlers ([exn:fail? (lambda (exn)
                                (log-failure exn)
                                #f)])
     (define d (get-d3d12))
     (define s (send bm get-gsurface))
     (define w (gsurface-width s))
     (define h (gsurface-height s))
     (cond
       [(not (presenter-swap-chain p))
        (create-swap-chain! p d w h (gsurface-alpha? s))]
       [(not (and (= w (presenter-width p))
                  (= h (presenter-height p))))
        (resize-swap-chain! p d w h)])
     (define swap-chain (presenter-swap-chain p))
     (define b (list-ref (presenter-buffers p) (GetCurrentBackBufferIndex swap-chain)))
     ;; The command list cannot be used again until its previous use is complete; waiting also
     ;; limits the amount of work that is queued for the GPU
     (wait-fence d (buffer-fence-value b))
     (unless (gpu-bitmap-present-to-direct3d-resource bm (buffer-resource b) w h)
       (error "could not draw to window"))
     (ExecuteCommandLists (d3d12-queue d) 1 (buffer-commands b))
     ;; Don't wait for the screen to refresh; a presentation replaces any previous one that has
     ;; not been shown, yet, and composition avoids tearing
     (Present swap-chain 0 0)
     (set-buffer-fence-value! b (signal-fence! d))
     (unless (presenter-shown? p)
       (show-content! p d swap-chain))
     #t)))

;; Hides presented content, if any, so that the window's own content shows
(define (hide-gpu-presenter p)
  (atomically
   (when (presenter-shown? p)
     (with-handlers ([exn:fail? log-failure])
       (show-content! p (get-d3d12) #f)))))

(define (show-content! p d swap-chain)
  (SetContent (presenter-visual p) swap-chain)
  (Commit (d3d12-composition d))
  (set-presenter-shown?! p (and swap-chain #t)))

(define (create-swap-chain! p d w h alpha?)
  (define composition (d3d12-composition d))
  (set-presenter-target! p (CreateTargetForHwnd composition (presenter-hwnd p) #f))
  (set-presenter-visual! p (CreateVisual composition))
  (SetRoot (presenter-target p) (presenter-visual p))
  (define sc1 (CreateSwapChainForComposition
               (d3d12-factory d)
               (d3d12-queue d)
               (make-DXGI_SWAP_CHAIN_DESC1 w h
                                           DXGI_FORMAT_B8G8R8A8_UNORM
                                           #f
                                           1 0
                                           DXGI_USAGE_RENDER_TARGET_OUTPUT
                                           BUFFER-COUNT
                                           DXGI_SCALING_STRETCH
                                           DXGI_SWAP_EFFECT_FLIP_DISCARD
                                           (if alpha?
                                               DXGI_ALPHA_MODE_PREMULTIPLIED
                                               DXGI_ALPHA_MODE_IGNORE)
                                           0)
               #f))
  (set-presenter-swap-chain! p (QueryInterface sc1 IID_IDXGISwapChain3))
  (Release sc1)
  (get-buffers! p d w h))

(define (resize-swap-chain! p d w h)
  (release-buffers! p d)
  (ResizeBuffers (presenter-swap-chain p) 0 w h DXGI_FORMAT_UNKNOWN 0)
  (get-buffers! p d w h))

(define (get-buffers! p d w h)
  (define device (d3d12-device d))
  (for ([i (in-range BUFFER-COUNT)])
    (define resource (GetBuffer (presenter-swap-chain p) i IID_ID3D12Resource))
    (define allocator (CreateCommandAllocator device D3D12_COMMAND_LIST_TYPE_DIRECT
                                              IID_ID3D12CommandAllocator))
    (define commands (CreateCommandList device 0 D3D12_COMMAND_LIST_TYPE_DIRECT
                                        allocator #f IID_ID3D12GraphicsCommandList))
    (ResourceBarrier commands 1 (make-D3D12_RESOURCE_BARRIER
                                 0 0 resource
                                 D3D12_RESOURCE_BARRIER_ALL_SUBRESOURCES
                                 D3D12_RESOURCE_STATE_RENDER_TARGET
                                 D3D12_RESOURCE_STATE_PRESENT))
    (Close commands)
    (set-presenter-buffers! p (append (presenter-buffers p)
                                      (list (buffer resource allocator commands 0)))))
  (set-presenter-width! p w)
  (set-presenter-height! p h))

;; Releases all references to a swap chain's buffers, including Skia's references, which is
;; required before resizing
(define (release-buffers! p d)
  (define buffers (presenter-buffers p))
  (unless (null? buffers)
    (set-presenter-buffers! p '())
    (gpu-context-finish (get-context))
    (for ([b (in-list buffers)])
      (wait-fence d (buffer-fence-value b)))
    (for ([b (in-list buffers)])
      (Release (buffer-commands b))
      (Release (buffer-allocator b))
      (Release (buffer-resource b)))))

(define (release-presenter! p)
  (define-syntax-rule (release! get set)
    (let ([obj (get p)])
      (when obj
        (set p #f)
        (Release obj))))
  (release-buffers! p (get-d3d12))
  (release! presenter-target set-presenter-target!)
  (release! presenter-visual set-presenter-visual!)
  (release! presenter-swap-chain set-presenter-swap-chain!))
