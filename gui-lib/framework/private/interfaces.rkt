#lang racket/base
(require racket/class
         racket/gui/base
         "gen-standard-menus.rkt")

(provide editor:basic<%>
         editor:keymap<%>
         text:basic<%>
         frame:basic<%>
         frame:standard-menus<%>
         frame:info<%>
         frame:text-info<%>
         text:ascii-art-enlarge-boxes<%>
         do-draw-single-line
         draw-separator
         get-fully-computed-finite-decimal-string)

;; for use in the number-snip% test suite
(define-local-member-name get-fully-computed-finite-decimal-string)

(define-local-member-name draw-separator do-draw-single-line)

(define editor:basic<%>
  (interface (editor<%>)
    has-focus?
    local-edit-sequence?
    run-after-edit-sequence
    get-top-level-window
    save-file-out-of-date?
    save-file/gui-error
    load-file/gui-error
    revert/gui-error
    on-close
    can-close?
    close
    get-filename/untitled-name
    
    get-pos/text
    get-pos/text-dc-location))

(define editor:keymap<%>
  (interface (editor:basic<%>)
    get-keymaps))


(define text:ascii-art-enlarge-boxes<%>
  (interface ()
    set-ascii-art-enlarge
    get-ascii-art-enlarge))

(define text:basic<%>  
  (interface (editor:basic<%> (class->interface text%))
    highlight-range
    unhighlight-range
    unhighlight-ranges
    unhighlight-ranges/key
    get-highlighted-ranges
    get-styles-fixed
    get-fixed-style
    set-styles-fixed
    move/copy-to-edit
    initial-autowrap-bitmap
    get-port-name
    port-name-matches?
    after-set-port-unsaved-name
    set-port-unsaved-name
    get-start-of-line
    invalidate-bitmap-cache-for-scrolling))

(define frame:basic<%>
  (interface ((class->interface frame%))
    get-area-container%
    get-area-container
    get-menu-bar%
    make-root-area-container
    close
    editing-this-file?
    get-all-open-files
    get-filename
    make-visible))

(generate-standard-menus-interface-code)

(define frame:info<%>
  (interface (frame:basic<%>)
    determine-width
    lock-status-changed
    update-info
    set-info-canvas
    get-info-canvas
    get-info-editor
    get-info-panel
    show-info
    hide-info
    is-info-hidden?))

(define frame:text-info<%>
  (interface (frame:info<%>)
    set-macro-recording
    overwrite-status-changed
    anchor-status-changed
    editor-position-changed
    use-file-text-mode-changed
    add-line-number-menu-items))