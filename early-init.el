;; straight.el => prevent package.el loading packages prior init file loading
(setq package-enable-at-startup nil)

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
