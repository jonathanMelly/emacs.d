;; straight.el => prevent package.el loading packages prior init file loading
(setq package-enable-at-startup nil)

;; X resources = the X Window System way to configure apps from outside
;; (~/.Xresources on Linux: "Emacs.font: ...", "Emacs.<face>.attributeForeground: ...").
;; Emacs reads them at EVERY frame creation, for frame params (font, colors,
;; geometry, menu/tool bar) and for every face attribute. On Windows they are
;; emulated by the registry (HKCU then HKLM \Software\GNU\Emacs): ~1000 faces
;; x several attributes = thousands of registry reads = 1.3-1.5s per frame.
;; Skipping it: ~50ms per frame (measured).
;; Consequence: registry values, -xrm options and ~/.Xresources are ignored.
;; Nothing lost here: neither registry key exists (checked 2026-09) and all
;; fonts/colors come from init.el and the theme. If such settings are ever
;; needed, put them in `default-frame-alist' / `set-face-attribute' instead.
;; Environment defaults (HOME...) that emacs.exe may read from that same key
;; are read by C startup code, before Lisp: not affected.
;; Must stay in early-init: set before the first frame is created.
(setq inhibit-x-resources t)

;; GC. With the default threshold (800KB) this heap collected every few
;; seconds at ~80ms each (734 GCs = 58s measured on one session): visible
;; hitches while typing/scrolling and in frame animations. No GC during
;; startup, then 64MB, and collect while idle or when Emacs loses focus so
;; the (still ~80ms) collections land when nobody is looking.
(setq gc-cons-threshold most-positive-fixnum)
(add-hook 'emacs-startup-hook
          (lambda () (setq gc-cons-threshold (* 64 1024 1024))))
(run-with-idle-timer 10 t #'garbage-collect)
(add-function :after after-focus-change-function
              (lambda ()
                (unless (seq-some #'frame-focus-state (frame-list))
                  (garbage-collect))))
